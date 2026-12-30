-- | The matrix of a circuit, straight from the gate definitions. It does not
-- use ZX, so it can check the conversion.
module ZX.Circuit.Matrix (circuitMatrix, circuitMatrixAt) where

import Data.Bits (complementBit, shiftL, testBit)
import Data.Complex (Complex ((:+)), cis)
import Data.List (elemIndex, insert)
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import QTools.Common.Matrix
import ZX.Circuit
import ZX.Phase (Bit, Outcome, angleToDouble)

-- | Open outputs index rows and open inputs index columns; the lowest qubit is
-- the leftmost tensor factor. Any measurement results count as 0.
circuitMatrix :: Circuit -> Matrix
circuitMatrix = circuitMatrixAt S.empty

-- | The matrix for these measurement results. It is not normalised: its
-- squared size on a state is the probability of the results.
circuitMatrixAt :: Outcome -> Circuit -> Matrix
circuitMatrixAt ones c = snd (foldl step (ins, identity (2 ^ length ins)) (gates c))
  where
    ins = circuitInputs c
    value b = S.member b ones
    step (live, m) g = case g of
      Init k q      -> let live' = insert q live
                       in (live', at live' q (column k) `mul` m)
      Project k q   -> close k q
      Measure b q a -> close (result b (value a)) q
      _             -> (live, gateMatrix value live g `mul` m)
      where close k q = (filter (/= q) live, at live q (transpose (column k)) `mul` m)
    at live q m = let k = position live q
                  in identity (2 ^ k) `kron` m `kron` identity (2 ^ (length live - 1 - k))
    result b one = case (b, one) of
      (ZBasis, False) -> Zero; (ZBasis, True) -> One
      (XBasis, False) -> Plus; (XBasis, True) -> Minus
    -- These are real, so the adjoint is the transpose.
    column k = fromLists $ case k of
      Zero -> [[1], [0]]; One   -> [[0], [1]]
      Plus -> [[r], [r]]; Minus -> [[r], [-r]]
    transpose m = matrix (cols m) (rows m) (flip (entry m))
    r = 1 / sqrt 2

-- | Where a qubit is among the live ones. 'checkCircuit' makes sure it is.
position :: [Int] -> Int -> Int
position live q = fromMaybe (error ("qubit " ++ show q ++ " is not in use")) (elemIndex q live)

-- | A gate on the live qubits.
gateMatrix :: (Bit -> Bool) -> [Int] -> Gate -> Matrix
gateMatrix value live g = case g of
  H q      -> single q (fromLists [[s, s], [s, -s]])
  PauliX q -> single q (fromLists [[0, 1], [1, 0]])
  PauliY q -> single q (fromLists [[0, -i], [i, 0]])
  PauliZ q -> single q (fromLists [[1, 0], [0, -1]])
  P t q    -> single q (fromLists [[1, 0], [0, cis (angleToDouble t)]])
  Rz t q   -> let h = angleToDouble t / 2 in single q (fromLists [[cis (-h), 0], [0, cis h]])
  Rx t q   -> let h = angleToDouble t / 2
                  c = cos h :+ 0
                  m = 0 :+ negate (sin h)
              in single q (fromLists [[c, m], [m, c]])
  CX a b    -> permute (\k -> if on a k then flipQ b k else k)
  CZ a b    -> matrix dim dim (\r c -> if r /= c then 0 else if on a c && on b c then -1 else 1)
  Swap a b  -> permute (\k -> if on a k /= on b k then flipQ a (flipQ b k) else k)
  CCX a b c -> permute (\k -> if on a k && on b k then flipQ c k else k)
  IfX b q   -> if value b then gateMatrix value live (PauliX q) else identity dim
  IfZ b q   -> if value b then gateMatrix value live (PauliZ q) else identity dim
  Init _ _    -> notAGate
  Project _ _ -> notAGate
  Measure {}  -> notAGate
  where
    notAGate = error "circuitMatrixAt handles states and measurements"
    n = length live
    at = position live
    dim = 1 `shiftL` n
    s = 1 / sqrt 2
    i = 0 :+ 1
    single q m = identity (2 ^ at q) `kron` m `kron` identity (2 ^ (n - 1 - at q))
    on q k = testBit (k :: Int) (n - 1 - at q)
    flipQ q k = complementBit k (n - 1 - at q)
    permute f = matrix dim dim (\r c -> if r == f c then 1 else 0)
