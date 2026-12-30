-- | The matrix of a diagram, by tensor contraction. This is how the rules are
-- tested, so it shares no code with "ZX.Rewrite".
module ZX.Semantics (diagramMatrix, diagramMatrixAt) where

import Data.Array (Array, listArray, (!))
import Data.Bits (shiftL, testBit, (.|.))
import Data.Complex (Complex)
import Data.List (minimumBy, nub, partition, union)
import Data.Ord (comparing)
import QTools.Common.Matrix (Matrix, matrix)
import ZX.Diagram
import qualified Data.Set as S
import ZX.Phase (Outcome, phaseFactor)
import ZX.Scalar (scalarValue)

-- | A function of some bits. The first variable is the lowest index bit.
data Factor = Factor [NodeId] (Array Int (Complex Double))

tabulate :: [NodeId] -> ((NodeId -> Bool) -> Complex Double) -> Factor
tabulate vs f = Factor vs (listArray (0, size - 1) [f (bitOf i) | i <- [0 .. size - 1]])
  where
    size = 1 `shiftL` length vs :: Int
    bitOf i v = or [testBit i k | (k, w) <- zip [0 ..] vs, w == v]

value :: Factor -> (NodeId -> Bool) -> Complex Double
value (Factor vs t) env = t ! foldr (.|.) 0 [1 `shiftL` k | (k, v) <- zip [0 ..] vs, env v]

variables :: Factor -> [NodeId]
variables (Factor vs _) = vs

-- | Outputs index rows and inputs index columns; qubit 0 is the leftmost
-- tensor factor. The cost grows with the width of the diagram, so keep it to
-- small ones. Any measurement results count as 0.
diagramMatrix :: Diagram -> Matrix
diagramMatrix = diagramMatrixAt S.empty

-- | The matrix for these measurement results.
diagramMatrixAt :: Outcome -> Diagram -> Matrix
diagramMatrixAt ones d = matrix (2 ^ length outs) (2 ^ length ins) $ \r c ->
  let env = (`lookup` (zip outs (bitsOf (length outs) r) ++ zip ins (bitsOf (length ins) c)))
  in scalarValue ones (scalar d) * product [value f (maybe False id . env) | f <- open]
  where
    ins = inputs d
    outs = outputs d
    bitsOf n i = [testBit i k | k <- [n - 1, n - 2 .. 0]]
    open = eliminate [n | (n, Spider _ _) <- nodes d] (map spiderF spiders ++ map (edgeF . snd) (edges d))
    spiders = [(n, p) | (n, Spider _ p) <- nodes d]

    -- Each spider is one bit in its own basis.
    spiderF (n, p) = tabulate [n] (\b -> if b n then phaseFactor ones p else 1)

    -- Going between bases, like a Hadamard edge, costs one Ĥ.
    edgeF (Edge a b k) = tabulate (nub [a, b]) $ \bit ->
      if odd (length (filter id [k == Hadamard, isX a, isX b]))
        then (if bit a && bit b then -1 else 1) / sqrt 2
        else (if bit a == bit b then 1 else 0)
    isX n = case lookupNode n d of
      Just (Spider X _) -> True
      _                 -> False

-- | Sum out the variables, cheapest first.
eliminate :: [NodeId] -> [Factor] -> [Factor]
eliminate [] fs = fs
eliminate vs fs = eliminate (filter (/= v) vs) (summed : rest)
  where
    scope u = filter (/= u) (foldr (union . variables) [] (filter ((u `elem`) . variables) fs))
    v = minimumBy (comparing (length . scope)) vs
    (touching, rest) = partition ((v `elem`) . variables) fs
    summed = tabulate (scope v) $ \env ->
      sum [product [value f (\u -> if u == v then b else env u) | f <- touching] | b <- [False, True]]
