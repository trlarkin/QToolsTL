module Main (main) where

import Data.Either (isLeft)
import Data.List (nub)
import QTools.Common.Matrix (approxEq, fromLists)
import Test.QuickCheck hiding (output)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)
import ZX.Circuit
import ZX.Circuit.Convert (fromCircuit)
import ZX.Circuit.Matrix (circuitMatrix)
import ZX.Circuit.Parser
import ZX.Diagram
import Data.IORef
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import ZX.Layout
import ZX.Parse (parseAngle)
import ZX.Phase
import ZX.Render.Svg (renderSvg)
import ZX.Render.Text (drawText, renderText)
import ZX.Render.Tikz (renderTikz)
import ZX.Repl
import ZX.Rewrite
import ZX.Rewrite.Text
import qualified ZX.Session as S
import ZX.Semantics (diagramMatrix)

main :: IO ()
main = defaultMain $ testGroup "zx-calculus"
  [ testGroup "rules"
      ([ testProperty (name ++ " keeps the matrix") (soundRule name) | name <- ruleNames ]
      ++ [ testProperty "any accepted move keeps the matrix, whatever ids it names" soundOnAnyMove
         , testCase "invalid moves are refused" refusals
         , testCase "Hopf and pi-copy scalars" knownScalars ])
  , testGroup "circuits"
      [ testProperty "conversion gives the circuit's unitary" conversion
      , testCase "each gate alone" eachGate
      , testCase "Bell circuit" bell ]
  , testGroup "session"
      [ testProperty "rules survive printing and reading" rewriteRoundTrip
      , testProperty "circuits survive printing and reading" circuitRoundTrip
      , testProperty "a saved derivation loads to the same diagram" savedRoundTrip
      , testProperty "undo and redo are inverse" undoRedo
      , testProperty "layout covers every node, apart, and keeps old ones still" layoutStable
      , testProperty "every picture can be drawn" pictures ]
  , testGroup "repl"
      [ testCase "two CNOTs cancel" replCancel
      , testCase "unsaved steps and files are not lost silently" replGuards
      , testCase "an edited derivation with a bad step is refused" replTampered
      , testCase "display setting" replDisplay ]
  , testGroup "parser"
      [ testCase "short form and OpenQASM agree" parserForms
      , testCase "errors" parserErrors
      , testProperty "angles survive printing and reading" angleRoundTrip ]
  ]

-- Rules ---------------------------------------------------------------------

ruleNames :: [String]
ruleNames = [ "Fuse", "Unfuse", "RemoveIdentity", "InsertIdentity", "RemoveLoop"
            , "ColourChange", "PiCopy", "CopyState", "Bialgebra", "Hopf" ]

ruleName :: Rewrite -> String
ruleName = head' . words . show where head' = concat . take 1

same :: Diagram -> Diagram -> Bool
same a b = approxEq (diagramMatrix a) (diagramMatrix b)

-- | Random diagrams on which the rule applies, so no case is vacuous.
soundRule :: String -> Property
soundRule name = forAllBlind pick $ \(d, r) ->
  counterexample (show d ++ "\n" ++ show r) $ case apply r d of
    Left e   -> counterexample ("refused: " ++ show e) False
    Right d' -> counterexample (show d') (checkDiagram d' === Right () .&&. same d d')
  where
    pick = do
      d <- genDiagram
      moves <- (validRewrites d ++) <$> freeMoves d
      case filter ((== name) . ruleName) moves of
        [] -> pick
        rs -> (,) d <$> elements rs

-- | The two rules that 'validRewrites' leaves out.
freeMoves :: Diagram -> Gen [Rewrite]
freeMoves d = do
  unfuses <- mapM unfuse [n | (n, Spider _ _) <- nodes d]
  pure ([InsertIdentity e c | (e, _) <- edges d, c <- [Z, X]] ++ unfuses)
  where unfuse n = Unfuse n <$> sublistOf [e | (e, Edge a b _) <- incident n d, a /= b] <*> genPhase

-- | Moves with arbitrary ids: most are refused, and none may be unsound.
soundOnAnyMove :: Property
soundOnAnyMove = withNumTests 3000 $ forAll genDiagram $ \d -> forAll genMove $ \r ->
  case apply r d of
    Left _   -> label "refused" True
    Right d' -> label "accepted" (checkDiagram d' === Right () .&&. same d d')
  where
    node = mkNodeId <$> chooseInt (0, 9)
    edge = mkEdgeId <$> chooseInt (0, 9)
    genMove = oneof
      [ Fuse <$> edge, Unfuse <$> node <*> resize 3 (listOf edge) <*> genPhase
      , RemoveIdentity <$> node, InsertIdentity <$> edge <*> elements [Z, X]
      , RemoveLoop <$> edge, ColourChange <$> node, PiCopy <$> node <*> edge
      , CopyState <$> edge, Bialgebra <$> edge, Hopf <$> edge <*> edge ]

genPhase :: Gen Phase
genPhase = frequency
  [ (4, pure zeroPhase), (3, pure piPhase)
  , (2, phase . piTimes . (/ 4) . fromIntegral <$> chooseInt (0, 7))
  , (1, phase . radians . (/ 10) . fromIntegral <$> chooseInt (-50, 50)) ]

genDiagram :: Gen Diagram
genDiagram = do
  nIn <- chooseInt (0, 2)
  nOut <- chooseInt (0, 2)
  nSpiders <- chooseInt (1, 5)
  spiders <- vectorOf nSpiders (Spider <$> elements [Z, X] <*> genPhase)
  let spot = chooseInt (0, nSpiders - 1)
      kind = frequency [(3, pure Plain), (1, pure Hadamard)]
      boundary = map Input [0 .. nIn - 1] ++ map Output [0 .. nOut - 1]
  legs <- mapM (\i -> (,,) i <$> spot <*> kind) [nSpiders .. nSpiders + length boundary - 1]
  inner <- resize 7 (listOf ((,,) <$> spot <*> spot <*> kind))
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
  no "fuse different colours" (Fuse (e 0)) (mk [z, x] [(0, 1, Plain)])
  no "fuse along a Hadamard edge" (Fuse (e 0)) (mk [z, z] [(0, 1, Hadamard)])
  no "fuse with an input" (Fuse (e 0)) (mk [z, Input 0] [(0, 1, Plain)])
  no "fuse along a missing edge" (Fuse (e 9)) (mk [z] [])
  no "remove a spider with a phase" (RemoveIdentity (n 0))
    (mk [zt, Input 0, Output 0] [(0, 1, Plain), (0, 2, Plain)])
  no "remove a three-legged spider" (RemoveIdentity (n 0))
    (mk [z, Input 0, Output 0, Output 1] [(0, 1, Plain), (0, 2, Plain), (0, 3, Plain)])
  no "Hopf on one colour" (Hopf (e 0) (e 1)) (mk [z, z] [(0, 1, Plain), (0, 1, Plain)])
  no "Hopf with one edge twice" (Hopf (e 0) (e 0)) (mk [z, x] [(0, 1, Plain)])
  no "bialgebra with a phase" (Bialgebra (e 0)) (mk [zt, x] [(0, 1, Plain)])
  no "copy a T state" (CopyState (e 0)) (mk [zt, x, z] [(0, 1, Plain), (1, 2, Plain)])
  no "recolour an output" (ColourChange (n 1)) (mk [z, Output 0] [(0, 1, Plain)])

knownScalars :: Assertion
knownScalars = do
  let t = phase (piTimes (1 / 4))
      d = mk [Input 0, Spider X piPhase, Spider Z t, Output 0]
             [(0, 1, Plain), (1, 2, Plain), (2, 3, Plain)]
  case apply (PiCopy (mkNodeId 1) (mkEdgeId 1)) d of
    Left e   -> assertFailure (show e)
    Right d' -> do
      lookupNode (mkNodeId 2) d' @?= Just (Spider Z (phase (piTimes (-1 / 4))))
      assertBool "same matrix" (same d d')
  let h = mk [Spider Z zeroPhase, Spider X zeroPhase] [(0, 1, Plain), (0, 1, Plain)]
  either (assertFailure . show) (assertBool "Hopf" . same h) (apply (Hopf (mkEdgeId 0) (mkEdgeId 1)) h)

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

converts :: Circuit -> Bool
converts c = either (const False) (approxEq (circuitMatrix c) . diagramMatrix) (fromCircuit c)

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
  , ("qubits 2; h 2", "there is no qubit 2"), ("measure q[0] -> c[0]", "unexpected gate \"measure\"") ]
  where check (src, want) = case parseCircuit src of
          Left e | want `isInfixOf` e -> pure ()
          other -> assertFailure (show src ++ " gave " ++ show other)

angleRoundTrip :: Property
angleRoundTrip = forAll genAngle $ \a -> parseAngle (showAngle a) === Right a

-- Session ---------------------------------------------------------------------

genAnyRewrite :: Gen Rewrite
genAnyRewrite = oneof
  [ Fuse <$> edge, Unfuse <$> node <*> resize 3 (listOf edge) <*> (phase <$> genAngle)
  , RemoveIdentity <$> node, InsertIdentity <$> edge <*> elements [Z, X]
  , RemoveLoop <$> edge, ColourChange <$> node, PiCopy <$> node <*> edge
  , CopyState <$> edge, Bialgebra <$> edge, Hopf <$> edge <*> edge ]
  where node = mkNodeId <$> chooseInt (0, 99)
        edge = mkEdgeId <$> chooseInt (0, 99)

rewriteRoundTrip :: Property
rewriteRoundTrip = forAll genAnyRewrite $ \r -> parseRewrite (renderRewrite r) === Right r

circuitRoundTrip :: Property
circuitRoundTrip = forAll genCircuit $ \c -> parseCircuit (renderCircuit c) === Right c

-- | A circuit with a few random valid steps.
genSession :: Gen S.Session
genSession = do
  c <- genCircuit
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
