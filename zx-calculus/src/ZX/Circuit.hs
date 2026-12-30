-- | Quantum circuits. Qubits count from 0.
module ZX.Circuit (Circuit (..), Gate (..), gateQubits, checkCircuit) where

import Control.Monad (forM_, when)
import Data.List (nub)
import ZX.Phase (Angle)

data Circuit = Circuit { qubitCount :: Int, gates :: [Gate] }
  deriving (Eq, Show)

data Gate
  = H Int
  | PauliX Int | PauliY Int | PauliZ Int
  | P Angle Int    -- ^ diag(1, exp(iθ)). S and T are P(π\/2) and P(π\/4).
  | Rz Angle Int   -- ^ exp(−iθẐ\/2)
  | Rx Angle Int   -- ^ exp(−iθX̂\/2)
  | CX Int Int     -- ^ control, target
  | CZ Int Int
  | Swap Int Int
  | CCX Int Int Int -- ^ control, control, target
  deriving (Eq, Show)

gateQubits :: Gate -> [Int]
gateQubits g = case g of
  H q -> [q]; PauliX q -> [q]; PauliY q -> [q]; PauliZ q -> [q]
  P _ q -> [q]; Rz _ q -> [q]; Rx _ q -> [q]
  CX a b -> [a, b]; CZ a b -> [a, b]; Swap a b -> [a, b]
  CCX a b c -> [a, b, c]

checkCircuit :: Circuit -> Either String ()
checkCircuit (Circuit n gs) = forM_ gs $ \g -> do
  let qs = gateQubits g
  when (nub qs /= qs) $ Left (show g ++ " uses a qubit twice")
  forM_ qs $ \q -> when (q < 0 || q >= n) $
    Left (show g ++ " uses qubit " ++ show q ++ ", but the circuit has " ++ show n)
