-- | Small dense complex matrices, for checking results on a few qubits.
module QTools.Common.Matrix
  ( Matrix
  , rows, cols, entry
  , matrix, fromLists, toLists
  , identity, mul, kron, scale
  , approxEq, pretty
  ) where

import Data.Array (Array, bounds, elems, listArray, (!))
import Data.Complex (Complex ((:+)), magnitude)
import Data.List (intercalate)
import Text.Printf (printf)

newtype Matrix = Matrix (Array (Int, Int) (Complex Double))

instance Show Matrix where
  show = unlines . map (unwords . map show) . toLists

rows, cols :: Matrix -> Int
rows (Matrix a) = fst (snd (bounds a)) + 1
cols (Matrix a) = snd (snd (bounds a)) + 1

entry :: Matrix -> Int -> Int -> Complex Double
entry (Matrix a) i j = a ! (i, j)

-- | @matrix r c f@ has entry @f i j@ in row @i@, column @j@ (from 0).
matrix :: Int -> Int -> (Int -> Int -> Complex Double) -> Matrix
matrix r c f = Matrix (listArray ((0, 0), (r - 1, c - 1))
                                 [f i j | i <- [0 .. r - 1], j <- [0 .. c - 1]])

-- | Rows must be non-empty and of equal length.
fromLists :: [[Complex Double]] -> Matrix
fromLists xs = case xs of
  (y : _) | not (null y), all ((== length y) . length) xs ->
    Matrix (listArray ((0, 0), (length xs - 1, length y - 1)) (concat xs))
  _ -> error "Matrix.fromLists: rows must be non-empty and of equal length"

toLists :: Matrix -> [[Complex Double]]
toLists m = [[entry m i j | j <- [0 .. cols m - 1]] | i <- [0 .. rows m - 1]]

identity :: Int -> Matrix
identity n = matrix n n (\i j -> if i == j then 1 else 0)

mul :: Matrix -> Matrix -> Matrix
mul a b
  | cols a /= rows b = error "Matrix.mul: inner dimensions differ"
  | otherwise = matrix (rows a) (cols b) $ \i j ->
      sum [entry a i k * entry b k j | k <- [0 .. cols a - 1]]

kron :: Matrix -> Matrix -> Matrix
kron a b = matrix (rows a * rows b) (cols a * cols b) $ \i j ->
  let (i1, i2) = i `divMod` rows b
      (j1, j2) = j `divMod` cols b
  in entry a i1 j1 * entry b i2 j2

scale :: Complex Double -> Matrix -> Matrix
scale k (Matrix a) = Matrix (fmap (k *) a)

-- | Entrywise equality, to a tolerance relative to the largest entry.
-- No global phase or scale is ignored.
approxEq :: Matrix -> Matrix -> Bool
approxEq a@(Matrix x) b@(Matrix y) =
  rows a == rows b && cols a == cols b
    && and (zipWith (\p q -> magnitude (p - q) <= 1e-9 * size) (elems x) (elems y))
  where size = maximum (1 : map magnitude (elems x ++ elems y))

-- | Aligned columns, rounded to three decimals.
pretty :: Matrix -> String
pretty m = intercalate "\n" (map (intercalate "  " . map pad) cells)
  where
    cells = map (map cell) (toLists m)
    width = maximum (map length (concat cells))
    pad s = replicate (width - length s) ' ' ++ s
    cell (a :+ b)
      | small b   = number a
      | small a   = number b ++ "i"
      | otherwise = number a ++ (if b < 0 then "-" else "+") ++ number (abs b) ++ "i"
    small x = abs x < 0.0005
    number :: Double -> String
    number x | small x = "0"
             | small (x - fromIntegral (round x :: Integer)) = show (round x :: Integer)
             | otherwise = printf "%.3f" x
