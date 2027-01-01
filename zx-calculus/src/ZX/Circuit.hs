-- | Quantum circuits. Qubits count from 0.
--
-- A qubit is an open input unless the first thing done to it is 'Init', and an
-- open output unless the last is 'Measure' or 'Project'.
module ZX.Circuit
  ( Circuit (..), Gate (..), Ket (..), Basis (..), gateQubits, isGate, checkCircuit
  , circuitInputs, circuitOutputs, circuitBits, outcomes, isUnitary
  ) where

import Control.Monad (foldM_, forM_, when)
import Data.List (nub, subsequences)
import qualified Data.Set as S
import ZX.Condition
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
  | Init Ket Int    -- ^ Start a qubit in this state.
  | Project Ket Int -- ^ End a qubit with this result, as in postselection.
  | Measure Basis Int Bit -- ^ End a qubit, and name the result.
  | If Condition Gate -- ^ Any gate but the three above, if the condition holds.
  deriving (Eq, Show)

-- | |0⟩, |1⟩, |+⟩ and |−⟩.
data Ket = Zero | One | Plus | Minus deriving (Eq, Show, Enum, Bounded)

-- | In 'XBasis', result 0 is |+⟩ and 1 is |−⟩.
data Basis = ZBasis | XBasis deriving (Eq, Show, Enum, Bounded)

gateQubits :: Gate -> [Int]
gateQubits g = case g of
  H q -> [q]; PauliX q -> [q]; PauliY q -> [q]; PauliZ q -> [q]
  P _ q -> [q]; Rz _ q -> [q]; Rx _ q -> [q]
  CX a b -> [a, b]; CZ a b -> [a, b]; Swap a b -> [a, b]
  CCX a b c -> [a, b, c]
  Init _ q -> [q]; Project _ q -> [q]; Measure _ q _ -> [q]
  If _ g' -> gateQubits g'

starts, ends :: Gate -> Bool
starts g = case g of { Init _ _ -> True; _ -> False }
ends g = case g of { Project _ _ -> True; Measure {} -> True; _ -> False }

-- | Not a state or a measurement.
isGate :: Gate -> Bool
isGate g = not (starts g || ends g)

-- | Qubits with an open input, or an open output, in order.
circuitInputs, circuitOutputs :: Circuit -> [Int]
circuitInputs (Circuit n gs) = [q | q <- [0 .. n - 1], not (any starts (take 1 (on q gs)))]
circuitOutputs (Circuit n gs) = [q | q <- [0 .. n - 1], not (any ends (take 1 (on q (reverse gs))))]

on :: Int -> [Gate] -> [Gate]
on q = filter ((q `elem`) . gateQubits)

-- | The measurement results, in the order they are measured.
circuitBits :: Circuit -> [Bit]
circuitBits c = [b | Measure _ _ b <- gates c]

-- | Every combination of measurement results, starting with all 0.
outcomes :: Circuit -> [Outcome]
outcomes = map S.fromList . subsequences . circuitBits

-- | No states, measurements or corrections.
isUnitary :: Circuit -> Bool
isUnitary c = null [() | g <- gates c, starts g || ends g]

checkCircuit :: Circuit -> Either String ()
checkCircuit c@(Circuit n gs) = do
  forM_ gs $ \g -> do
    when (misplaced g) $ Left (show g ++ ": only a gate can depend on a measurement")
    let qs = gateQubits g
    when (nub qs /= qs) $ Left (show g ++ " uses a qubit twice")
    forM_ qs $ \q -> when (q < 0 || q >= n) $
      Left (show g ++ " uses qubit " ++ show q ++ ", but the circuit has " ++ show n)
  foldM_ step (S.fromList (circuitInputs c), S.empty) gs
  where
    misplaced g = case g of { If _ g' -> not (isGate g') || misplaced g'; _ -> False }
    step (live, known) g = do
      forM_ (gateQubits g) $ \q -> case (starts g, S.member q live) of
        (True, True)   -> Left ("init " ++ show q ++ ": qubit " ++ show q ++ " is still in use; measure it first")
        (False, False) -> Left ("qubit " ++ show q ++ " is used after it was measured; start it again with init " ++ show q)
        _              -> Right ()
      forM_ (conditionsOn g) $ \b -> when (S.notMember b known) $
        Left ("a gate depends on " ++ show b ++ " before " ++ show b ++ " is measured")
      forM_ (writes g) $ \b -> when (S.member b known) $
        Left ("two measurements are both called " ++ show b)
      let qs = S.fromList (gateQubits g)
          live' | starts g  = S.union live qs
                | ends g    = S.difference live qs
                | otherwise = live
      pure (live', S.union known (S.fromList (writes g)))
    conditionsOn g = case g of { If k g' -> conditionBits k ++ conditionsOn g'; _ -> [] }
    writes g = case g of { Measure _ _ b -> [b]; _ -> [] }
