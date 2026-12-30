module Main (main) where

import Data.Either (isLeft)
import Data.List (isPrefixOf, nub)
import QTools.Common.Matrix (approxEq, fromLists)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)
import ZX.Circuit
import ZX.Circuit.Convert (fromCircuit)
import ZX.Circuit.Matrix (circuitMatrix)
import ZX.Circuit.Parser
import ZX.Diagram
import ZX.Phase
import ZX.Rewrite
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
  [ ("h 0\nfoo 1", "line 2: unknown gate"), ("cx 0", "line 1: cx needs 2")
  , ("cx 1 1", "line 1:"), ("rz 0", "line 1: rz needs an angle"), ("h(pi) 0", "line 1: h takes no")
  , ("rz(pi*pi) 0", "line 1: the angle"), ("rz(1/0) 0", "line 1: the angle")
  , ("qreg q[2]; h q[2]", "line 1:"), ("qreg q[2]; h r[0]", "line 1: unknown register")
  , ("measure q[0] -> c[0]", "line 1:") ]
  where check (src, want) = case parseCircuit src of
          Left e | want `isPrefixOf` e -> pure ()
          other -> assertFailure (show src ++ " gave " ++ show other)

angleRoundTrip :: Property
angleRoundTrip = forAll genAngle $ \a -> parseAngle (showAngle a) === Right a
