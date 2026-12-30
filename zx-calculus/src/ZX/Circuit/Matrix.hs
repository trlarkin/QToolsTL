-- | The unitary of a circuit, straight from the gate definitions. It does not
-- use ZX, so it can check the conversion.
module ZX.Circuit.Matrix (circuitMatrix) where

import Data.Bits (complementBit, shiftL, testBit)
import Data.Complex (Complex ((:+)), cis)
import QTools.Common.Matrix
import ZX.Circuit
import ZX.Phase (angleToDouble)

-- | Qubit 0 is the leftmost tensor factor.
circuitMatrix :: Circuit -> Matrix
circuitMatrix (Circuit n gs) = foldl (\acc g -> gateMatrix n g `mul` acc) (identity (2 ^ n)) gs

gateMatrix :: Int -> Gate -> Matrix
gateMatrix n g = case g of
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
  where
    dim = 1 `shiftL` n
    s = 1 / sqrt 2
    i = 0 :+ 1
    single q m = identity (2 ^ q) `kron` m `kron` identity (2 ^ (n - 1 - q))
    on q k = testBit (k :: Int) (n - 1 - q)
    flipQ q k = complementBit k (n - 1 - q)
    permute f = matrix dim dim (\r c -> if r == f c then 1 else 0)
