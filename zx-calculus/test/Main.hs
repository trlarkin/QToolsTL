module Main (main) where

import Data.Either (isLeft)
import Data.List (nub)
import QTools.Common.Matrix (approxEq, fromLists)
import Test.QuickCheck hiding (output)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)
import ZX.Circuit
import ZX.Condition
import ZX.Circuit.Convert (fromCircuit)
import ZX.Circuit.Matrix (circuitMatrix, circuitMatrixAt)
import ZX.Circuit.Parser
import ZX.Diagram
import Data.IORef
import Data.List (isInfixOf, sort, subsequences)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import ZX.Interact
import ZX.Layout
import ZX.Parse (parseAngle)
import ZX.Phase
import ZX.Render.Labels (overlaps)
import ZX.Render.Svg
import ZX.Render.Text (drawText, renderText)
import ZX.Render.Tikz (renderTikz)
import ZX.Repl
import ZX.Rewrite
import ZX.Rewrite.Text
import qualified ZX.Session as S
import ZX.Scalar
import ZX.Semantics (diagramMatrixAt)

main :: IO ()
main = defaultMain $ testGroup "zx-calculus"
  [ testGroup "rules"
      ([ testProperty (name ++ " keeps the matrix") (soundRule name) | name <- ruleNames ]
      ++ [ testProperty "any accepted move keeps the matrix, whatever ids it names" soundOnAnyMove
         , testCase "invalid moves are refused" refusals
         , testCase "Hopf and pi-copy scalars" knownScalars
         , testProperty "actions change nothing but what they say" actionsTidy
         , testCase "pi/2 spiders become a Hadamard" eulerExamples ])
  , testGroup "circuits"
      [ testProperty "conversion gives the circuit's unitary" conversion
      , testCase "each gate alone" eachGate
      , testCase "Bell circuit" bell
      , testProperty "states, measurements and corrections convert, for every outcome" openConversion
      , testCase "teleportation" teleports
      , testCase "each gate under a condition" eachGateIf
      , testCase "T gate by injection, proved with the rules" injection
      , testCase "each state and measurement" kets
      , testCase "qubits and results are used in order" circuitErrors ]
  , testGroup "session"
      [ testProperty "rules survive printing and reading" rewriteRoundTrip
      , testProperty "circuits survive printing and reading" circuitRoundTrip
      , testProperty "a saved derivation loads to the same diagram" savedRoundTrip
      , testProperty "undo and redo are inverse" undoRedo
      , testProperty "layout covers every node, apart, and keeps old ones still" layoutStable
      , testProperty "tidy straightens a circuit" tidyCircuit
      , testProperty "tidy places every node, apart" tidyCovers
      , testProperty "every picture can be drawn" pictures
      , testProperty "labels never cover each other or a spider" labelsClear
      , testProperty "terminal labels are all readable" terminalLabels
      , testProperty "spiders are pushed apart" roomMade ]
  , testGroup "repl"
      [ testCase "two CNOTs cancel" replCancel
      , testCase "teleportation" replTeleport
      , testCase "unsaved steps and files are not lost silently" replGuards
      , testCase "an edited derivation with a bad step is refused" replTampered
      , testCase "display setting" replDisplay
      , testCase "pictures show the scalar" scalarShown ]
  , testGroup "interaction"
      [ testProperty "sliding only offers valid changes" slideSound
      , testProperty "circling only offers valid changes" groupSound
      , testCase "fuse, pass through, copy pi, cross a Hadamard, get stuck" slideCases
      , testCase "simplify a group, and reverse a bialgebra" groupCases
      , testCase "rules split by semicolons are one step" stepsTogether ]
  , testGroup "parser"
      [ testCase "short form and OpenQASM agree" parserForms
      , testCase "errors" parserErrors
      , testProperty "angles survive printing and reading" angleRoundTrip ]
  ]

-- Rules ---------------------------------------------------------------------

ruleNames :: [String]
ruleNames =
  [ "Fuse", "Unfuse", "RemoveIdentity", "InsertIdentity", "ColourChange", "CopyZero", "GatherZeros"
  , "Bialgebra", "GatherBialgebra", "PiCopy", "GatherPi", "Euler", "GatherEuler", "RemoveScalar"
  , "Hopf", "AddPair", "RemoveLoop", "CopyState", "GatherStates", "SwapState" ]

ruleName :: Rewrite -> String
ruleName r = concat . take 1 . words $ case r of { Rule x -> show x; Action x -> show x }

same :: Diagram -> Diagram -> Bool
same a b = and [ approxEq (diagramMatrixAt o a) (diagramMatrixAt o b)
               | o <- map Set.fromList (subsequences testBits) ]

-- | The measurement results in random diagrams.
testBits :: [Bit]
testBits = [Bit "a", Bit "b"]

-- | Random diagrams on which the rule applies, so no case is vacuous.
soundRule :: String -> Property
soundRule name = forAllBlind pick $ \(d, r) ->
  counterexample (show d ++ "\n" ++ show r) $ case apply r d of
    Left e   -> counterexample ("refused: " ++ show e) False
    Right d' -> counterexample (show d') (checkDiagram d' === Right () .&&. same d d')
  where
    pick = do
      d <- genDiagram >>= if name `elem` ["GatherBialgebra", "GatherPi", "GatherZeros", "GatherStates", "GatherEuler"] then spread else pure
      moves <- (\free -> validRewrites d ++ free ++ gathers d) <$> freeMoves d
      case filter (\r -> ruleName r == name && not (isLeft (apply r d))) moves of
        [] -> pick
        rs -> (,) d <$> elements rs

-- | Apply a rule that a gathering rule can reverse, if there is one.
spread :: Diagram -> Gen Diagram
spread d = case [d' | r <- validRewrites d ++ [Rule (Euler e Z) | (e, _) <- edges d]
                    , ruleName r `elem` ["Bialgebra", "PiCopy", "CopyState", "Euler"], Right d' <- [apply r d]] of
  [] -> pure d
  ds -> elements ds

-- | The rules that 'validRewrites' leaves out.
freeMoves :: Diagram -> Gen [Rewrite]
freeMoves d = do
  unfuses <- mapM unfuse [n | (n, Spider _ _) <- nodes d]
  pure ([Rule (f e c) | (e, _) <- edges d, c <- [Z, X], f <- [InsertIdentity, Euler]]
        ++ [Rule (CopyZero e) | (e, _) <- edges d] ++ unfuses)
  where unfuse n = (\es -> Rule . Unfuse n es) <$> sublistOf [e | (e, Edge a b _) <- incident n d, a /= b] <*> genPhase

-- | Every way to try a reverse rule, on groups of up to four spiders.
gathers :: Diagram -> [Rewrite]
gathers d = candidates
  where candidates = [Rule (GatherBialgebra ns) | ns <- groups, length ns > 1] ++ map (Action . GatherStates) groups
               ++ [Rule (GatherZeros ns p) | ns <- groups, p <- [zeroPhase, phase (piTimes (1 / 4))]]
               ++ [Rule (GatherPi n e) | n <- spiders, (e, _) <- incident n d]
               ++ [Action (AddPair a b) | a <- spiders, b <- spiders]
        spiders = [n | (n, Spider _ _) <- nodes d]
        groups = [ns | ns <- subsequences spiders, length ns <= 4, not (null ns)]

-- | Moves with arbitrary ids: most are refused, and none may be unsound.
soundOnAnyMove :: Property
soundOnAnyMove = withNumTests 3000 $ forAll genDiagram $ \d -> forAll genMove $ \r ->
  case apply r d of
    Left _   -> label "refused" True
    Right d' -> label "accepted" (checkDiagram d' === Right () .&&. same d d')
  where
    node = mkNodeId <$> chooseInt (0, 9)
    edge = mkEdgeId <$> chooseInt (0, 9)
    genMove = anyRewrite node edge genPhase

-- | Any rule or action, with ids and phases from these generators.
anyRewrite :: Gen NodeId -> Gen EdgeId -> Gen Phase -> Gen Rewrite
anyRewrite node edge angles = oneof
  [ Rule <$> oneof
      [ Fuse <$> edge, Unfuse <$> node <*> resize 3 (listOf edge) <*> angles
      , RemoveIdentity <$> node, InsertIdentity <$> edge <*> colour, ColourChange <$> node
      , CopyZero <$> edge, GatherZeros <$> group <*> angles
      , Bialgebra <$> edge, GatherBialgebra <$> group, PiCopy <$> node <*> edge, GatherPi <$> node <*> edge
      , Euler <$> edge <*> colour, GatherEuler <$> node, RemoveScalar <$> node ]
  , Action <$> oneof
      [ Hopf <$> edge <*> edge, AddPair <$> node <*> node, RemoveLoop <$> edge
      , CopyState <$> edge, GatherStates <$> group, SwapState <$> node ] ]
  where colour = elements [Z, X]
        group = resize 4 (listOf1 node)

genCondition :: [Bit] -> Gen Condition
genCondition bits = sized' (2 :: Int)
  where sized' k | k == 0 = Is <$> elements bits
                 | otherwise = let c = sized' (k - 1)
                               in oneof [Is <$> elements bits, Not <$> c, And <$> c <*> c, Or <$> c <*> c, Xor <$> c <*> c]

genPhase :: Gen Phase
genPhase = (<>) <$> angles <*> frequency [(3, pure zeroPhase), (1, flip phaseIf (piTimes 1) <$> genCondition testBits), (1, phaseIf <$> genCondition testBits <*> genAngle)]
 where
 angles = frequency
  [ (4, pure zeroPhase), (3, pure piPhase)
  , (2, phase . piTimes . (/ 4) . fromIntegral <$> chooseInt (0, 7))
  , (1, phase . radians . (/ 10) . fromIntegral <$> chooseInt (-50, 50)) ]

genDiagram :: Gen Diagram
genDiagram = do
  nIn <- chooseInt (0, 2)
  nOut <- chooseInt (0, 2)
  nSpiders <- chooseInt (1, 5)
  spiders <- vectorOf nSpiders (Spider <$> elements [Z, X] <*> genPhase)
  let place = chooseInt (0, nSpiders - 1)
      kind = frequency [(3, pure Plain), (1, pure Hadamard)]
      boundary = map Input [0 .. nIn - 1] ++ map Output [0 .. nOut - 1]
  legs <- mapM (\i -> (,,) i <$> place <*> kind) [nSpiders .. nSpiders + length boundary - 1]
  inner <- resize 7 (listOf ((,,) <$> place <*> place <*> kind))
  either error pure (build (spiders ++ boundary) (legs ++ inner))

mk :: [Node] -> [(Int, Int, EdgeKind)] -> Diagram
mk ns = either error id . build ns

refusals :: Assertion
refusals = do
  let z = Spider Z zeroPhase
      x = Spider X zeroPhase
      zt = Spider Z (phase (piTimes (1 / 4)))
      e = mkEdgeId
      n = mkNodeId
      no what r d = assertBool what (isLeft (apply r d))
  no "fuse different colours" (Rule $ Fuse (e 0)) (mk [z, x] [(0, 1, Plain)])
  no "fuse along a Hadamard edge" (Rule $ Fuse (e 0)) (mk [z, z] [(0, 1, Hadamard)])
  no "fuse with an input" (Rule $ Fuse (e 0)) (mk [z, Input 0] [(0, 1, Plain)])
  no "fuse along a missing edge" (Rule $ Fuse (e 9)) (mk [z] [])
  no "remove a spider with a phase" (Rule $ RemoveIdentity (n 0))
    (mk [zt, Input 0, Output 0] [(0, 1, Plain), (0, 2, Plain)])
  no "remove a three-legged spider" (Rule $ RemoveIdentity (n 0))
    (mk [z, Input 0, Output 0, Output 1] [(0, 1, Plain), (0, 2, Plain), (0, 3, Plain)])
  no "Hopf on one colour" (Action $ Hopf (e 0) (e 1)) (mk [z, z] [(0, 1, Plain), (0, 1, Plain)])
  no "Hopf with one edge twice" (Action $ Hopf (e 0) (e 0)) (mk [z, x] [(0, 1, Plain)])
  no "bialgebra with a phase" (Rule $ Bialgebra (e 0)) (mk [zt, x] [(0, 1, Plain)])
  no "copy a T state" (Action $ CopyState (e 0)) (mk [zt, x, z] [(0, 1, Plain), (1, 2, Plain)])
  no "recolour an output" (Rule $ ColourChange (n 1)) (mk [z, Output 0] [(0, 1, Plain)])

knownScalars :: Assertion
knownScalars = do
  let t = phase (piTimes (1 / 4))
      d = mk [Input 0, Spider X piPhase, Spider Z t, Output 0]
             [(0, 1, Plain), (1, 2, Plain), (2, 3, Plain)]
  case apply (Rule (PiCopy (mkNodeId 1) (mkEdgeId 1))) d of
    Left e   -> assertFailure (show e)
    Right d' -> do
      lookupNode (mkNodeId 2) d' @?= Just (Spider Z (phase (piTimes (-1 / 4))))
      assertBool "same matrix" (same d d')
  let h = mk [Spider Z zeroPhase, Spider X zeroPhase] [(0, 1, Plain), (0, 1, Plain)]
  either (assertFailure . show) (assertBool "Hopf" . same h) (apply (Action (Hopf (mkEdgeId 0) (mkEdgeId 1))) h)

-- | An action's base rules add spiders and edges on the way. None may be left.
actionsTidy :: Property
actionsTidy = forAllBlind genDiagram $ \d ->
  let same' r es' = case apply (Action r) d of
        Left _   -> property True
        Right d' -> counterexample (show (d, r, d')) (nodeIds d' === nodeIds d .&&. length (edges d') === es')
      nodeIds = map fst . nodes
      count = length (edges d)
      spiders = [n | (n, Spider _ _) <- nodes d]
  in conjoin ([same' (Hopf e f) (count - 2) | (e, _) <- edges d, (f, _) <- edges d, e < f]
           ++ [same' (RemoveLoop e) (count - 1) | (e, _) <- edges d]
           ++ [same' (AddPair a b) (count + 2) | a <- spiders, b <- spiders])

-- | Both ways of writing a Hadamard with pi/2 spiders, scalars included.
eulerExamples :: Assertion
eulerExamples = do
  let quarter k = Spider Z (phase (piTimes (k / 2)))
      hadamard = mk [Input 0, Output 0] [(0, 1, Hadamard)]
      hanging = mk [Input 0, Output 0, quarter 1, Spider X zeroPhase, quarter 1, quarter (-1)]
                   [(0, 2, Plain), (2, 3, Plain), (3, 4, Plain), (4, 1, Plain), (3, 5, Plain)]
      finish d = case validRewrites d of
        rs | r : _ <- [x | x@(Rule (GatherEuler _)) <- rs] -> apply r d
           | r : _ <- [x | x@(Rule (Fuse _)) <- rs]        -> apply r d >>= finish
        _ -> Left (RuleError "stuck")
  assertBool "same matrix" (same hanging hadamard)
  case apply (Action (SwapState (mkNodeId 5))) hanging >>= finish of
    Left e  -> assertFailure (show e)
    Right d -> do
      map snd (nodes d) @?= [Input 0, Output 0]
      map (edgeKind . snd) (edges d) @?= [Hadamard]
      scalar d @?= mempty

-- Circuits --------------------------------------------------------------------

genAngle :: Gen Angle
genAngle = Angle <$> part 8 <*> oneof [pure 0, part 10]
  where part k = (/ k) . fromIntegral <$> chooseInt (-30, 30)

genCircuit :: Gen Circuit
genCircuit = do
  n <- chooseInt (1, 3)
  Circuit n <$> resize 8 (listOf (gate n))
  where
    gate n = do
      qs <- shuffle [0 .. n - 1]
      t <- genAngle
      elements (gatesOn t qs)

gatesOn :: Angle -> [Int] -> [Gate]
gatesOn t qs = concat
  [ [g | a : _ <- [qs], g <- [H a, PauliX a, PauliY a, PauliZ a, P t a, Rz t a, Rx t a]]
  , [g | a : b : _ <- [qs], g <- [CX a b, CZ a b, Swap a b]]
  , [CCX a b c | [a, b, c] <- [qs]] ]

-- | A circuit that also prepares, measures and corrects qubits. The first list
-- is the qubits in use, the second the results so far.
genOpenCircuit :: Gen Circuit
genOpenCircuit = do
  n <- chooseInt (1, 3)
  ins <- sublistOf [0 .. n - 1]
  let first = [q | q <- [0 .. n - 1], q `notElem` ins]
  start <- vectorOf (length first) ket
  steps <- chooseInt (0, 10)
  Circuit n . (zipWith Init start first ++) <$> go n steps [0 .. n - 1] []
  where
    ket = elements [minBound .. maxBound]
    go :: Int -> Int -> [Int] -> [Bit] -> Gen [Gate]
    go _ 0 _ _ = pure []
    go n k live known = do
      qs <- shuffle live
      t <- genAngle
      s <- ket
      basis <- elements [ZBasis, XBasis]
      let new = Bit ("m" ++ show (length known))
      g <- frequency $
        [ (6, elements (gatesOn t qs)) | not (null live) ]
        ++ [ (2, elements [Measure basis q new, Project s q]) | q : _ <- [qs] , length known < 3 ]
        ++ [ (3, If <$> genCondition known <*> elements (gatesOn t qs)) | not (null live), not (null known) ]
        ++ [ (3, elements [Init s q | q <- dead]) | let dead = [q | q <- [0 .. n - 1], q `notElem` live], not (null dead) ]
      let (live', known') = case g of
            Measure _ q b -> (filter (/= q) live, b : known)
            Project _ q   -> (filter (/= q) live, known)
            Init _ q      -> (q : live, known)
            _             -> (live, known)
      if null live && n == 0 then pure [] else (g :) <$> go n (k - 1) live' known'

converts :: Circuit -> Bool
converts c = case fromCircuit c of
  Left _  -> False
  Right d -> and [approxEq (circuitMatrixAt o c) (diagramMatrixAt o d) | o <- outcomes c]

openConversion :: Property
openConversion = withNumTests 500 $ forAll genOpenCircuit $ \c ->
  classify (not (null (circuitBits c))) "has a measurement" $
  classify (any isCorrection (gates c)) "has a correction" (converts c)
  where isCorrection g = case g of { If _ _ -> True; _ -> False }

teleportation :: String
teleportation = "init 1; init 2; h 1; cx 1 2; cx 0 1; h 0; measure 0 -> a; measure 1 -> b; x 2 if b; z 2 if a"

-- | Half the identity for each outcome, so each has probability 1/4. Without
-- the corrections only a = b = 0 works.
teleports :: Assertion
teleports = do
  c <- either assertFailure pure (parseCircuit teleportation)
  let plain = c { gates = take 8 (gates c) }
      half = fromLists [[0.5, 0], [0, 0.5]]
  (circuitInputs c, circuitOutputs c) @?= ([0], [2])
  map (\o -> approxEq half (circuitMatrixAt o c)) (outcomes c) @?= [True, True, True, True]
  map (\o -> approxEq half (circuitMatrixAt o plain)) (outcomes c) @?= [True, False, False, False]
  assertBool "diagram" (converts c && converts plain)

-- | Every gate, for every outcome of two measurements.
eachGateIf :: Assertion
eachGateIf = mapM_ check [(c, g) | c <- conditions, g <- nub (gatesOn (Angle (7 / 3) (3 / 10)) [2, 0, 1])]
  where
    a = Is (Bit "a")
    b = Is (Bit "b")
    conditions = [a, Not a, And a b, Or a b, Xor a b]
    check (c, g) = assertBool (show (c, g)) (converts (Circuit 5
      [Init Plus 3, Init Plus 4, Measure ZBasis 3 (Bit "a"), Measure ZBasis 4 (Bit "b"), If c g]))

-- | A T gate from a T state, a measurement and a conditional S.
injection :: Assertion
injection = do
  let source = "init 1 |+>; t 1; cx 0 1; measure 1 -> a; s 0 if a"
      simpler (Rule (ColourChange _)) = False
      simpler (Rule (Bialgebra _)) = False
      simpler (Action (SwapState _)) = False
      simpler _ = True
      finish d = case filter simpler (validRewrites d) of
        r : _ -> either (error . show) finish (apply r d)
        []    -> d
  c <- either assertFailure pure (parseCircuit source)
  assertBool "converts" (converts c)
  d <- finish <$> either assertFailure pure (fromCircuit c)
  [x | (_, x@(Spider _ _)) <- nodes d] @?= [Spider Z (phase (piTimes (1 / 4)))]
  scalar d @?= sqrt2Pow (-1) <> phaseScalar (phaseIf (Is (Bit "a")) (piTimes (1 / 4)))

-- | Each state and measurement against its vector.
kets :: Assertion
kets = do
  let r = 1 / sqrt 2
      vectors = [("|0>", [1, 0]), ("|1>", [0, 1]), ("|+>", [r, r]), ("|->", [r, -r])]
  mapM_ (\(k, v) -> matches ("init 0 " ++ k) Set.empty (map pure v)) vectors
  mapM_ (\(k, v) -> matches ("project 0 <" ++ take 1 (drop 1 k) ++ "|") Set.empty [v]) vectors
  mapM_ (\(src, o, v) -> matches src (Set.fromList o) [v])
    [ ("measure 0 -> a", [], [1, 0]), ("measure 0 -> a", [Bit "a"], [0, 1])
    , ("measurex 0 -> a", [], [r, r]), ("measurex 0 -> a", [Bit "a"], [r, -r]) ]
  where
    matches src o want = do
      c <- either assertFailure pure (parseCircuit src)
      assertBool src (approxEq (fromLists want) (circuitMatrixAt o c) && converts c)

circuitErrors :: Assertion
circuitErrors = mapM_ check
  [ ("measure 0 -> a; h 0", "after it was measured"), ("h 0; init 0", "still in use")
  , ("x 0 if a", "before a is measured"), ("measure 0 -> a; measure 1 -> a", "both called a")
  , ("measure 0 -> a; cx 0 1", "after it was measured") ]
  where check (src, want) = case parseCircuit src >>= fromCircuit of
          Left e | want `isInfixOf` e -> pure ()
          other -> assertFailure (show src ++ " gave " ++ show other)

conversion :: Property
conversion = forAll genCircuit converts

eachGate :: Assertion
eachGate = mapM_ (\g -> assertBool (show g) (converts (Circuit 3 [g])))
                 (nub (concatMap (gatesOn (Angle (7 / 3) (3 / 10))) [[0, 1, 2], [2, 0, 1], [1, 2, 0]]))

bell :: Assertion
bell = do
  c <- either assertFailure pure (parseCircuit "h 0; cx 0 1")
  let s = 1 / sqrt 2
      expected = fromLists [[s, 0, s, 0], [0, s, 0, s], [0, s, 0, -s], [s, 0, -s, 0]]
  assertBool "circuit" (approxEq expected (circuitMatrix c))
  assertBool "diagram" (converts c)

-- Parser ----------------------------------------------------------------------

parserForms :: Assertion
parserForms = do
  let short = "h 0; cx 0 1 # entangle\nrz(3*pi/4) 1\nrx(-0.3) 0; ccx 0,1,2; tdg 2"
      qasm = unlines
        [ "OPENQASM 2.0;", "include \"qelib1.inc\";", "qreg q[3];", "h q[0];"
        , "cx q[0], q[1]; // entangle", "rz(3*pi/4) q[1];", "rx(-0.3) q[0];"
        , "ccx q[0],q[1],q[2];", "tdg q[2];" ]
      want = Circuit 3 [ H 0, CX 0 1, Rz (piTimes (3 / 4)) 1, Rx (radians (-3 / 10)) 0
                       , CCX 0 1 2, P (piTimes (-1 / 4)) 2 ]
  parseCircuit short @?= Right want
  parseCircuit qasm @?= Right want
  parseCircuit "qubits 4; h 0" @?= Right (Circuit 4 [H 0])
  parseCircuit "" @?= Right (Circuit 0 [])

parserErrors :: Assertion
parserErrors = mapM_ check
  [ ("h 0\nfoo 1", "line 2, column"), ("foo 1", "unexpected gate \"foo\""), ("cx 0", "expected \",\" or qubit")
  , ("cx 1 1", "uses a qubit twice"), ("rz 0", "expected \"(\""), ("h(pi) 0", "expected qubit")
  , ("h 0 1", "expected end of statement"), ("rz(pi*pi) 0", "the angle must be")
  , ("rz(1/0) 0", "the angle must be"), ("rz(pi/4 0", "column 9"), ("h 9999999999", "too large")
  , ("qreg q[2]; h q[2]", "there is no qubit 2"), ("qreg q[2]; h r[0]", "unknown register")
  , ("qubits 2; h 2", "there is no qubit 2"), ("measure 0", "to name the result"), ("measure 0 -> n2", "unexpected")
  , ("measure 0 -> a; init 0 if a", "cannot depend"), ("measure 0 -> a; h 1 if b and", "expected"), ("init 0 |2>", "expected 0, 1, + or -") ]
  where check (src, want) = case parseCircuit src of
          Left e | want `isInfixOf` e -> pure ()
          other -> assertFailure (show src ++ " gave " ++ show other)

angleRoundTrip :: Property
angleRoundTrip = forAll genAngle $ \a -> parseAngle (showAngle a) === Right a

-- Session ---------------------------------------------------------------------

genAnyRewrite :: Gen Rewrite
genAnyRewrite = anyRewrite node edge ((<>) <$> (phase <$> genAngle) <*> genPhase)
  where node = mkNodeId <$> chooseInt (0, 99)
        edge = mkEdgeId <$> chooseInt (0, 99)

rewriteRoundTrip :: Property
rewriteRoundTrip = forAll genAnyRewrite $ \r -> parseRewrite (renderRewrite r) === Right r

circuitRoundTrip :: Property
circuitRoundTrip = forAll (oneof [genCircuit, genOpenCircuit]) $ \c -> parseCircuit (renderCircuit c) === Right c

-- | A circuit with a few random valid steps.
genSession :: Gen S.Session
genSession = do
  c <- oneof [genCircuit, genOpenCircuit]
  steps <- chooseInt (0, 6)
  go steps (either error id (S.start c))
  where
    go :: Int -> S.Session -> Gen S.Session
    go 0 s = pure s
    go k s = do
      free <- freeMoves (S.current s)
      let good r = either (const False) ((<= 25) . length . nodes) (apply r (S.current s))
      case filter good (validRewrites (S.current s) ++ free) of
        [] -> pure s
        rs -> elements rs >>= \r -> go (k - 1) (either (error . show) id (S.rewrite r s))

savedRoundTrip :: Property
savedRoundTrip = forAllBlind genSession $ \s -> counterexample (S.render s) $
  fmap S.current (S.parse (S.render s)) === Right (S.current s)

undoRedo :: Property
undoRedo = forAllBlind genSession $ \s -> case S.undo s of
  Nothing -> S.history s === []
  Just s' -> length (S.history s') === length (S.history s) - 1
             .&&. fmap S.current (S.redo s') === Just (S.current s)
             .&&. fmap S.history (S.redo s') === Just (S.history s)

-- | Tidy turns any picture of a circuit back into one where every edge runs
-- along a wire or straight across, however much the picture was changed.
tidyCircuit :: Property
tidyCircuit = forAllShow (genCircuit `suchThat` (not . any swaps . gates)) renderCircuit $ \c ->
  forAll (vectorOf 60 ((,) <$> choose (0, 6) <*> choose (0, 3))) $ \mess ->
    let s0 = either error id (S.start c)
        ids = map fst (nodes (S.current s0))
        tidied = S.tidy s0
        messy = S.tidy (foldr (uncurry S.moveNode) s0 (zip ids mess))
    in label' (sloped messy) $ counterexample (show (S.places tidied)) (sloped tidied === 0)
  where
    swaps g = case g of { Swap _ _ -> True; _ -> False }
    label' k = classify (k == 0) "straight again after a mess"

-- | Edges that are neither level nor upright.
sloped :: S.Session -> Int
sloped s = length [() | (_, Edge a b _) <- edges (S.current s), let { (x, y) = S.places s M.! a; (u, v) = S.places s M.! b }
                      , abs (x - u) > 0.01, abs (y - v) > 0.01]

-- | Tidy on diagrams in the middle of a derivation.
tidyCovers :: Property
tidyCovers = forAllBlind genSession $ \s ->
  let ps = S.places (S.tidy s)
      pts = M.elems ps
  in counterexample (show ps) $ conjoin
       [ M.keys ps === map fst (nodes (S.current s))
       , property (and [max (abs (a - c)) (abs (b - e)) > 0.9 | (i, (a, b)) <- zip [0 :: Int ..] pts, (c, e) <- drop (i + 1) pts]) ]

layoutStable :: Property
layoutStable = forAllBlind genSession $ \s ->
  let ps = S.places s
      pts = M.elems ps
      apart = and [ (a - c) ^ (2 :: Int) + (b - e) ^ (2 :: Int) > 0.15
                  | (i, (a, b)) <- zip [0 :: Int ..] pts, (c, e) <- drop (i + 1) pts ]
      still = case S.undo s of
        Nothing -> True
        Just s' -> and (M.elems (M.intersectionWith (==) ps (S.places s')))
      covers l = M.keys l == map fst (nodes (S.current s))
  in counterexample (show ps) (covers ps && covers (layout (S.current s)) && apart && still)

pictures :: Property
pictures = forAll genDiagram $ \d ->
  let ps = layout d
      finite x = not (any (`isInfixOf` x) ["NaN", "Infinity"])
  in finite (renderSvg ps d) && finite (renderTikz ps d)
     && length (maybe "" id (drawText ps d)) >= 0 && not (null (renderText d))

-- REPL ------------------------------------------------------------------------

-- | Run lines against files in memory; give each output and the final files.
play :: [(FilePath, String)] -> [String] -> IO ([String], M.Map FilePath String)
play disk ls = do
  ref <- newIORef (M.fromList disk)
  let files = Files
        { readText = \f -> maybe (Left "no such file") Right . M.lookup f <$> readIORef ref
        , writeText = \f t -> Right <$> modifyIORef ref (M.insert f t)
        , exists = \f -> M.member f <$> readIORef ref }
      go _ [] = pure []
      go r (x : xs) = do
        reply <- runLine files r x
        (output reply :) <$> if finished reply then pure ["<quit>"] else go (state reply) xs
  outs <- go initial ls
  (,) outs <$> readIORef ref

has :: String -> String -> Assertion
has part whole = assertBool ("expected " ++ show part ++ " in:\n" ++ whole) (part `isInfixOf` whole)

replCancel :: Assertion
replCancel = do
  (outs, disk) <- play [] [ "set display off", "circuit cx 0 1; cx 0 1", "moves", "do 1", "do 1"
                          , "fuse e4", "hopf e2 e5", "unid n2", "unid n3", "check", "history", "save d.zx" ]
  has "fuse e3" (outs !! 2)
  has "Type moves first" (outs !! 4)
  has "Equal" (outs !! 9)
  has "5.   unid n3" (outs !! 10)
  (later, _) <- play (M.toList disk) ["load d.zx", "matrix", "undo 9", "redo 5", "undo x"]
  has "scalar  1" (later !! 0)
  has "in 0" (later !! 0)
  (later !! 1) @?= "1  0  0  0\n0  1  0  0\n0  0  1  0\n0  0  0  1"
  has "undo 5" (later !! 2)
  has "redo 5" (later !! 3)
  has "expected" (later !! 4)

-- | The whole proof: teleportation is a wire, for every outcome.
replTeleport :: Assertion
replTeleport = do
  (outs, _) <- play [] ["set display off", "circuit " ++ teleportation, "check", "matrix"]
  (later, _) <- play [] (["set display off", "circuit " ++ teleportation] ++ proof ++ ["show", "check"])
  has "all 4 measurement outcomes" (outs !! 2)
  has "a=1 b=0\n0.500" (outs !! 3)
  -- One wire, from the input to the output, times 1/2.
  last (init later) `endsWith` "n0   in 0          e13--n11\nn11  out 0         e13--n0\nscalar  sqrt(2)^(-2)"
  has "all 4 measurement outcomes" (last later)
  where
    proof = [ "colour n1", "fuse e0", "fuse e1", "unid n1", "fuse e8", "fuse e7", "colour n7", "fuse e6"
            , "fuse e11", "unid n2", "fuse e12", "unid n5" ]
    endsWith whole part = assertBool whole (drop (length whole - length part) whole == part)

replGuards :: Assertion
replGuards = do
  (outs, disk) <- play [("a.zx", "mine")]
    ["circuit h 0", "id e0 z", "quit", "help", "quit", "save a.zx", "show", "save a.zx", "save a.zx", "quit"]
  has "unsaved" (outs !! 2)
  has "unsaved" (outs !! 4)
  has "already exists" (outs !! 5)
  has "already exists" (outs !! 7)
  has "Wrote" (outs !! 8)
  drop 10 outs @?= ["<quit>"]
  assertBool "saved" (M.lookup "a.zx" disk /= Just "mine")
  (twice, _) <- play [] ["circuit h 0", "id e0 z", "circuit x 0", "circuit x 0", "quit"]
  has "unsaved" (twice !! 2)
  has "X(pi)" (twice !! 3)
  drop 5 twice @?= ["<quit>"]

replTampered :: Assertion
replTampered = do
  (outs, _) <- play [ ("bad.zx", "# ZX derivation\ncircuit cx 0 1\nfuse e2\n")
                    , ("c.qasm", "OPENQASM 2.0;\nqreg q[1];\nh q[0];\n") ]
                    ["load bad.zx", "show", "load c.qasm", "load none"]
  has "line 3" (outs !! 0)
  has "Start with a circuit" (outs !! 1)
  has "e0~~n1" (outs !! 2)
  has "no such file" (outs !! 3)

scalarShown :: Assertion
scalarShown = do
  let turn = phase (piTimes (1 / 4))
  map (prettyScalar . sqrt2Pow) [0, 1, 2, 3, -1, -2, -3] @?= ["1", "√2", "2", "2√2", "1/√2", "1/2", "1/(2√2)"]
  prettyScalar (sqrt2Pow (-1) <> phaseScalar (bitPhase (Bit "a") <> turn)) @?= "1/√2 · exp(i(aπ+π/4))"
  (_, disk) <- play [] ["circuit " ++ teleportation, "export t.svg", "export t.tex", "circuit h 0", "export h.svg"]
  has ">scalar = 1/2<" (disk M.! "t.svg")
  has "scalar $=\\frac{1}{2}$" (disk M.! "t.tex")
  has ">scalar = 1<" (disk M.! "h.svg")

replDisplay :: Assertion
replDisplay = do
  (outs, disk) <- play []
    ["circuit cx 0 1", ":set display svg", "colour n2", "set display tikz", "set display pdf", "export p.png", "export p.tex"]
  has "n2 Z---" (outs !! 0)
  has "zx-view" (outs !! 2)
  has "tikzpicture" (outs !! 3)
  has "expected text, svg, tikz or off" (outs !! 4)
  has "must end in" (outs !! 5)
  has "<svg" (disk M.! "zx-view.svg")
  assertBool "tikz file" (M.member "p.tex" disk)

-- Sliding and circling ----------------------------------------------------------

begin :: String -> S.Session
begin c = either error id (parseCircuit c >>= S.start)

slideTo :: Int -> (Double, Double) -> S.Session -> Slide
slideTo n p s = slide (S.current s) (S.places s) (mkNodeId n) p

-- | Wherever a spider is dragged, what is offered is valid and can be drawn.
slideSound :: Property
slideSound = forAllBlind genSession $ \s ->
  let ps = S.places s
      spots = [((x1 + t * (x2 - x1)), (y1 + t * (y2 - y1))) | (x1, y1) <- M.elems ps, (x2, y2) <- M.elems ps, t <- [0, 0.4, 1, 1.4]]
  in not (null (nodes (S.current s))) ==> forAll (elements [n | (n, _) <- nodes (S.current s)]) $ \n -> forAll (elements spots) $ \p ->
    let sl = slide (S.current s) ps n p
        later = preview n sl s
    in counterexample (show sl) $ case effect sl of
      Change _ rs qs -> label "change" $ length (S.history later) === length (S.history s) + 1
        .&&. counterexample (show rs) (S.history later === S.history s ++ [rs])
        .&&. all ((`elem` map fst (nodes (S.current later))) . fst) qs
        .&&. (length (nodes (S.current s)) > 14 || same (S.current s) (S.current later))
      _ -> label "no change" $ S.current later === S.current s

groupSound :: Property
groupSound = forAll genDiagram $ \d0 -> forAll (spread d0) $ \d ->
  forAll (sublistOf (map fst (nodes d))) $ \ns -> conjoin
    [ counterexample (what ++ show rs) $ case foldl (\acc r -> acc >>= apply r) (Right d) rs of
        Left e   -> counterexample (show e) False
        Right d' -> property (same d d')
    | (what, rs) <- groupMoves d ns ]

slideCases :: Assertion
slideCases = do
  let expect what want s n p = case effect (slideTo n p s) of
        Change _ rs _ -> renderStep rs @?= want
        other -> assertFailure (what ++ ": " ++ show other)
      stuck what part s n p = case effect (slideTo n p s) of
        Stuck why -> has part why
        other -> assertFailure (what ++ ": " ++ show other)
      wire = begin "p(pi/4) 0; p(pi/2) 0"               -- n1 at x = 1, n2 at x = 2
      cnots = begin "qubits 3; cx 0 1; cx 0 2"          -- n3 and n5 are the controls
      pushX = begin "z 1; cx 0 1; h 1"
      blocked = begin "t 1; cx 0 1"
      hadamard = begin "t 0; h 0; p(pi) 0"
  effect (slideTo 1 (1.3, 0.4) wire) @?= Rest
  fst (spot (slideTo 1 (1.3, 0.4) wire)) `near` 1.3
  snd (spot (slideTo 1 (1.3, 0.4) wire)) `near` 0
  expect "fuse" "fuse e1" wire 1 (2, 0)
  expect "phases commute" "fuse e1; unfuse n1 e2 pi/4" wire 1 (2.6, 0)
  -- The control of the first CNOT goes past the second and keeps its target.
  expect "controls commute" "fuse e3; unfuse n3 e2 e6 0" cnots 3 (2.5, 0)
  -- A Z phase of pi through the target: it lands on both other legs.
  expect "pi copy" "pi n2 e2" pushX 2 (2.6, 1)
  stuck "T through a target" "no rule takes" blocked 2 (2.6, 1)
  expect "through a Hadamard" "colour n1" hadamard 1 (1.65, 0)
  stuck "the end of a wire" "end of the wire" wire 2 (3, 0)
  stuck "an input" "do not slide" wire 0 (1, 0)
  where near a b = assertBool (show a ++ " is not near " ++ show b) (abs (a - b :: Double) < 0.05)

groupCases :: Assertion
groupCases = do
  let s = begin "cx 0 1; cx 0 1"
      ns = map mkNodeId [2, 3, 4, 5]
      ring = [(0.5, -0.5), (2.5, -0.5), (2.5, 1.5), (0.5, 1.5)]
  sort (inside (S.places s) ring) @?= ns
  case groupMoves (S.current s) ns of
    (("simplify the group", rs) : _) -> case S.rewriteAll rs s of
      Right s' -> do
        length (nodes (S.current s')) @?= 4
        length (S.history s') @?= 1
        fmap (length . nodes . S.current) (S.undo s') @?= Just 8
      Left e -> assertFailure (show e)
    other -> assertFailure (show other)
  -- Bialgebra, then circle the result to get back.
  let b = begin "cx 0 1; cx 1 0; h 0"
      spreadOut = either (error . show) id (S.rewrite (Rule (Bialgebra (mkEdgeId 2))) b)
      four = [n | (n, _) <- nodes (S.current spreadOut), n `notElem` map fst (nodes (S.current b))]
      back = [rs | (what, rs) <- groupMoves (S.current spreadOut) four, "in reverse" `isInfixOf` what]
  length back @?= 1

stepsTogether :: Assertion
stepsTogether = do
  (outs, disk) <- play [] [ "circuit cx 0 1; cx 0 1", "fuse e3; fuse e4", "undo", "redo", "history"
                          , "fuse e3; hopf e2 e5", "save a.zx", "load a.zx", "history" ]
  has "undo 1" (outs !! 2)
  outs !! 4 @?= "1.   fuse e3; fuse e4"
  has "Not valid" (outs !! 5)
  has "fuse e3; fuse e4" (disk M.! "a.zx")
  outs !! 8 @?= "1.   fuse e3; fuse e4"

-- Labels --------------------------------------------------------------------------

-- | On random diagrams, squeezed so that labels have to compete for space.
labelsClear :: Property
labelsClear = forAll genDiagram $ \d -> forAll (choose (0.2, 1)) $ \squeeze ->
  let ps = M.map (\(x, y) -> (x * squeeze, y * squeeze)) (layout d)
      (spiders, texts) = svgBoxes (Look (fitFrame ps) M.empty Nothing [] 1) ps d
      clashes = [ (s, t) | (i, (s, a)) <- zip [0 :: Int ..] texts, (t, b) <- drop (i + 1) texts, overlaps a b ]
             ++ [ (s, "a spider") | (s, a) <- texts, any (overlaps a) spiders ]
  in clashes === []

terminalLabels :: Property
terminalLabels = forAllBlind genSession $ \s ->
  case drawText (S.places s) (S.current s) of
    Nothing -> property True
    Just t  -> let found = words (map (\c -> if c `elem` "-|.:+\\/" then ' ' else c) t)
               in conjoin [counterexample (show n ++ " in\n" ++ t) (show n `elem` found) | (n, _) <- nodes (S.current s)]

roomMade :: Property
roomMade = forAll (listOf1 ((,) <$> choose (0, 3) <*> choose (0, 2))) $ \pts ->
  let after' = M.elems (makeRoom (M.fromList (zip (map mkNodeId [0 ..]) (take 12 pts))))
  in counterexample (show after') $ and
       [ abs (a - c) >= 0.43 || abs (b - e) >= 0.33 | (i, (a, b)) <- zip [0 :: Int ..] after', (c, e) <- drop (i + 1) after' ]
