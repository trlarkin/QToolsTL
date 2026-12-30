-- | Circuits to ZX diagrams, with exact scalars.
module ZX.Circuit.Convert (fromCircuit) where

import qualified Data.Map.Strict as M
import ZX.Circuit
import ZX.Diagram (checkDiagram)
import ZX.Diagram.Internal
import ZX.Phase
import ZX.Scalar

-- | The open end of each qubit's wire, and whether a Hadamard is waiting to
-- go on its next edge.
type Wires = M.Map Int (NodeId, EdgeKind)

fromCircuit :: Circuit -> Either String Diagram
fromCircuit circ@(Circuit n gs) = do
  checkCircuit circ
  let start = foldl addInput (emptyDiagram, M.empty) [0 .. n - 1]
      (wired, wires) = foldl (flip gate) start gs
      d = foldl (addOutput wires) wired [0 .. n - 1]
  checkDiagram d
  pure d
  where
    addInput (d, w) q = let (v, d') = addNode (Input q) d in (d', M.insert q (v, Plain) w)
    addOutput w d q = let (v, d') = addNode (Output q) d
                          (end, k) = w M.! q
                      in addEdge end v k d'

type State = (Diagram, Wires)

gate :: Gate -> State -> State
gate g st = case g of
  H q       -> fmap (M.adjust (fmap (joinKinds Hadamard)) q) st
  PauliX q  -> spider X piPhase q st
  PauliZ q  -> spider Z piPhase q st
  -- Ŷ = i X̂ Ẑ
  PauliY q  -> scaled (piTimes (1 / 2)) (spider X piPhase q (spider Z piPhase q st))
  P t q     -> spider Z (phase t) q st
  Rz t q    -> scaled (scaleAngle (-1 / 2) t) (spider Z (phase t) q st)
  Rx t q    -> scaled (scaleAngle (-1 / 2) t) (spider X (phase t) q st)
  CX a b    -> link Plain (Z, a) (X, b) st
  CZ a b    -> link Hadamard (Z, a) (Z, b) st
  Swap a b  -> let (d, w) = st in (d, M.insert a (w M.! b) (M.insert b (w M.! a) w))
  CCX a b c -> foldl (flip gate) st (toffoli a b c)
  where scaled t (d, w) = (multiply (phaseScalar (phase t)) d, w)

-- | Add a spider to a wire.
spider :: Colour -> Phase -> Int -> State -> State
spider c p q (d, w) = (addEdge end v k d', M.insert q (v, Plain) w)
  where (v, d') = addNode (Spider c p) d
        (end, k) = w M.! q

-- | A two-qubit gate: a phase-0 spider on each wire, joined by an edge. The
-- bare diagram is 1/√2 times the unitary.
link :: EdgeKind -> (Colour, Int) -> (Colour, Int) -> State -> State
link k (ca, a) (cb, b) st = (multiply (sqrt2Pow 1) (addEdge (end a) (end b) k d), w)
  where (d, w) = spider cb zeroPhase b (spider ca zeroPhase a st)
        end q = fst (w M.! q)

-- | The standard Clifford+T circuit (Nielsen and Chuang, Fig. 4.9).
toffoli :: Int -> Int -> Int -> [Gate]
toffoli a b c =
  [ H c, CX b c, t' c, CX a c, t c, CX b c, t' c, CX a c, t b, t c, H c
  , CX a b, t a, t' b, CX a b ]
  where t  = P (piTimes (1 / 4))
        t' = P (piTimes (-1 / 4))
