-- | Circuits to ZX diagrams, with exact scalars.
module ZX.Circuit.Convert (fromCircuit, fromCircuitPlaced) where

import qualified Data.Map.Strict as M
import ZX.Circuit
import ZX.Condition (Condition (And))
import ZX.Diagram (checkDiagram)
import ZX.Diagram.Internal
import ZX.Layout (Layout)
import ZX.Phase
import ZX.Scalar

-- | One qubit's wire: its open end, and whether a Hadamard is waiting to go on
-- its next edge.
data Wire = Wire { end :: NodeId, pending :: EdgeKind }

data State = State
  { diagram :: Diagram
  , wires   :: M.Map Int Wire
  , columns :: M.Map Int Int   -- ^ each qubit's next free column in the drawing
  , places  :: Layout }

fromCircuit :: Circuit -> Either String Diagram
fromCircuit = fmap fst . fromCircuitPlaced

-- | Also place the nodes as in the circuit: qubits are rows, time runs right.
fromCircuitPlaced :: Circuit -> Either String (Diagram, Layout)
fromCircuitPlaced circ@(Circuit n gs) = do
  checkCircuit circ
  let blank = State emptyDiagram M.empty (M.fromList [(q, 0) | q <- [0 .. n - 1]]) M.empty
      start = foldl addInput blank (zip [0 ..] (circuitInputs circ))
      wired = foldl (flip gate) start gs
      lastColumn = maximum (1 : M.elems (columns wired))
      done = foldl (addOutput lastColumn) wired (zip [0 ..] (circuitOutputs circ))
  checkDiagram (diagram done)
  pure (diagram done, places done)
  where
    -- Boundary nodes count the open wires, so they can differ from the qubit.
    addInput st (i, q) = begin (Input i) q st
    addOutput c st (i, q) =
      let (v, d) = addNode (Output i) (diagram st)
          w = wires st M.! q
      in st { diagram = addEdge (end w) v (pending w) d, places = place v c q (places st) }

place :: NodeId -> Int -> Int -> Layout -> Layout
place v c q = M.insert v (fromIntegral c, fromIntegral q)

-- | Start a qubit's wire at a new node.
begin :: Node -> Int -> State -> State
begin x q st = State d (M.insert q (Wire v Plain) (wires st)) (M.insert q (c + 1) (columns st))
                     (place v c q (places st))
  where (v, d) = addNode x (diagram st)
        c = columns st M.! q

gate :: Gate -> State -> State
gate g st = case g of
  H q       -> st { wires = M.adjust (\w -> w { pending = joinKinds Hadamard (pending w) }) q (wires st) }
  PauliX q  -> spider X piPhase q st
  PauliZ q  -> spider Z piPhase q st
  -- Ŷ = i X̂ Ẑ
  PauliY q  -> scaled (piTimes (1 / 2)) (spider X piPhase q (spider Z piPhase q st))
  P t q     -> spider Z (phase t) q st
  Rz t q    -> scaled (scaleAngle (-1 / 2) t) (spider Z (phase t) q st)
  Rx t q    -> scaled (scaleAngle (-1 / 2) t) (spider X (phase t) q st)
  CX a b    -> link Plain (Z, a) (X, b) st
  CZ a b    -> link Hadamard (Z, a) (Z, b) st
  Swap a b  -> let w = wires (align a b st)
               in st { wires = M.insert a (w M.! b) (M.insert b (w M.! a) w) }
  CCX a b c -> foldl (flip gate) st (toffoli a b c)
  -- A one-legged spider is √2 times a state or its adjoint.
  Init k q  -> half (begin (uncurry Spider (ketSpider k)) q st)
  Project k q -> half (uncurry spider (ketSpider k) q st)
  Measure b q r -> half (spider (case b of { ZBasis -> X; XBasis -> Z }) (bitPhase r) q st)
  If c g'   -> gateIf c g' st
  where half st' = st' { diagram = multiply (sqrt2Pow (-1)) (diagram st') }
        scaled t st' = st' { diagram = multiply (phaseScalar (phase t)) (diagram st') }

-- | A gate that depends on measurements. The diagram is the same for every
-- outcome, so the gate is written with phases that are 0 when it is off. What
-- is left then cancels.
gateIf :: Condition -> Gate -> State -> State
gateIf c g st = case g of
  P t q    -> spider Z (on t) q st
  Rz t q   -> scaled (scaleAngle (-1 / 2) t) (spider Z (on t) q st)
  Rx t q   -> scaled (scaleAngle (-1 / 2) t) (spider X (on t) q st)
  PauliX q -> spider X (on (piTimes 1)) q st
  PauliZ q -> spider Z (on (piTimes 1)) q st
  PauliY q -> scaled quarter (spider X (on (piTimes 1)) q (spider Z (on (piTimes 1)) q st))
  -- The Euler decomposition
  H q      -> scaled (piTimes (-1 / 4)) (spider Z (on quarter) q (spider X (on quarter) q (spider Z (on quarter) q st)))
  -- xy = (x + y − (x xor y))/2
  CZ a b   -> gates' [when' (P quarter a), when' (P quarter b), CX a b, when' (P (piTimes (-1 / 2)) b), CX a b]
  CX a b   -> gates' [H b, when' (CZ a b), H b]
  Swap a b -> gates' [CX a b, when' (CX b a), CX a b]
  -- Without its T gates, this circuit cancels to nothing.
  CCX a b t -> gates' [case x of { P _ _ -> when' x; _ -> x } | x <- toffoli a b t]
  If c' g' -> gateIf (And c c') g' st
  Init _ _    -> refused
  Project _ _ -> refused
  Measure {}  -> refused
  where
    on = phaseIf c
    quarter = piTimes (1 / 2)
    when' = If c
    gates' = foldl (flip gate) st
    scaled t st' = st' { diagram = multiply (phaseScalar (on t)) (diagram st') }
    refused = error "checkCircuit refuses this"

ketSpider :: Ket -> (Colour, Phase)
ketSpider k = case k of
  Zero -> (X, zeroPhase); One   -> (X, piPhase)
  Plus -> (Z, zeroPhase); Minus -> (Z, piPhase)

-- | Add a spider to a wire.
spider :: Colour -> Phase -> Int -> State -> State
spider c p q st = State (addEdge (end w) v (pending w) d)
                        (M.insert q (Wire v Plain) (wires st))
                        (M.insert q (c' + 1) (columns st))
                        (place v c' q (places st))
  where (v, d) = addNode (Spider c p) (diagram st)
        w = wires st M.! q
        c' = columns st M.! q

-- | Give two qubits, and those between them, the same next column, so that a
-- vertical edge does not cross a spider.
align :: Int -> Int -> State -> State
align a b st = st { columns = M.mapWithKey (\q k -> if within q then c else k) (columns st) }
  where within q = q >= min a b && q <= max a b
        c = maximum [k | (q, k) <- M.toList (columns st), within q]

-- | A two-qubit gate: a phase-0 spider on each wire, joined by an edge. The
-- bare diagram is 1/√2 times the unitary.
link :: EdgeKind -> (Colour, Int) -> (Colour, Int) -> State -> State
link k (ca, a) (cb, b) st0 = align a b st
  { diagram = multiply (sqrt2Pow 1) (addEdge (endOf a) (endOf b) k (diagram st)) }
  where st = spider cb zeroPhase b (spider ca zeroPhase a (align a b st0))
        endOf q = end (wires st M.! q)

-- | The standard Clifford+T circuit (Nielsen and Chuang, Fig. 4.9).
toffoli :: Int -> Int -> Int -> [Gate]
toffoli a b c =
  [ H c, CX b c, t' c, CX a c, t c, CX b c, t' c, CX a c, t b, t c, H c
  , CX a b, t a, t' b, CX a b ]
  where t  = P (piTimes (1 / 4))
        t' = P (piTimes (-1 / 4))
