{-# LANGUAGE AllowAmbiguousTypes     #-}
{-# LANGUAGE ConstraintKinds         #-}
{-# LANGUAGE DataKinds               #-}
{-# LANGUAGE FlexibleContexts        #-}
{-# LANGUAGE FlexibleInstances       #-}
{-# LANGUAGE KindSignatures          #-}
{-# LANGUAGE NoStarIsType            #-}
{-# LANGUAGE ScopedTypeVariables     #-}
{-# LANGUAGE TypeApplications        #-}
{-# LANGUAGE TypeFamilies            #-}
{-# LANGUAGE TypeOperators           #-}
{-# LANGUAGE UndecidableInstances    #-}
{-# LANGUAGE UndecidableSuperClasses #-}

-- | The Wigner–Eckart theorem with ranks at the type level.
--
--   ⟨J' m'| T̂^(K)_q |J m⟩ = (-1)^(J'-m') ( J'  K  J ) ⟨J' ‖ T̂^(K) ‖ J⟩
--                                         ( -m' q  m )
--                         = geometric m' q m  ×  reducedME
--
--   * A rank is a TYPE of kind 'Rank':   J 2 (J = 2),  JH 3 (J = 3/2)
--   * A component is a VALUE of type 'Comp j'; only valid m for j exist.
--   * An operator is a TYPE (Dipole, AngMom, …) carrying its rank K.
--
--   Run:   runghc WignerEckartTyped.hs          (GHC ≥ 9.2, base only)
--   Play:  ghci WignerEckartTyped.hs
--     > wignerEckart @Dipole (comp @(Pl 3) :: Comp (J 3)) (comp @(Pl 1)) (comp @(Pl 2) :: Comp (J 2))
--     > comps @(JH 3)
--     > compFrom @(J 2) 3          -- Nothing: m = 3 is not in J = 2
--     > comp @(Pl 3) :: Comp (J 2) -- compile-time error
--
--   Everything is in one file, so the 'Comp' constructor is visible here.
--   To make 'comp', 'compFrom' and 'comps' the only ways in, move the
--   library part to its own module and export 'Comp' without (..).
module Main (main) where

import Control.Monad (forM_)
import Data.Kind (Constraint)
import Data.Proxy (Proxy (..))
import Data.Ratio (denominator, numerator, (%))
import Data.Type.Bool (If)
import Data.Type.Equality (type (==))
import GHC.TypeLits
  (ErrorMessage (..), KnownNat, Mod, Nat, TypeError, natVal, type (*), type (-), type (<=?))
import Text.Printf (printf)

------------------------------------------------------------------------
-- Ranks: a kind, so  j :: Rank  is a type-level label
------------------------------------------------------------------------

-- | A rank stored as 2J, so half-integers are exact.
data Rank = Twice Nat

type J  (n :: Nat) = 'Twice (2 * n)   -- J n  : J = n
type JH (n :: Nat) = 'Twice n         -- JH n : J = n/2   (n odd)

-- | A value whose type names a rank and nothing else (a singleton).
data RankOf (j :: Rank) = RankOf

class KnownRank (j :: Rank) where
  twice :: RankOf j -> Int            -- 2J at runtime

instance KnownNat n => KnownRank ('Twice n) where
  twice _ = fromInteger (natVal (Proxy :: Proxy n))

------------------------------------------------------------------------
-- Type-level projections (only for compile-time checked literals)
------------------------------------------------------------------------

data Sign = Plus | Minus
data Proj = TwiceP Sign Nat           -- ±2m

type Pl  (n :: Nat) = 'TwiceP 'Plus  (2 * n)   -- m = +n
type Mi  (n :: Nat) = 'TwiceP 'Minus (2 * n)   -- m = −n
type PlH (n :: Nat) = 'TwiceP 'Plus  n         -- m = +n/2
type MiH (n :: Nat) = 'TwiceP 'Minus n         -- m = −n/2

class KnownProj (m :: Proj) where
  projVal :: Proxy m -> Int

instance KnownNat n => KnownProj ('TwiceP 'Plus n) where
  projVal _ = fromInteger (natVal (Proxy :: Proxy n))

instance KnownNat n => KnownProj ('TwiceP 'Minus n) where
  projVal _ = negate (fromInteger (natVal (Proxy :: Proxy n)))

-- | m belongs to j:  |m| ≤ J  and  J − m an integer.
type family ValidIn (j :: Rank) (m :: Proj) :: Constraint where
  ValidIn ('Twice tj) ('TwiceP s tm) =
    If (tm <=? tj)
       (If (Mod (tj - tm) 2 == 0)
           (() :: Constraint)
           (TypeError ('Text "J − m is not an integer (labels doubled): 2J = "
                       ':<>: 'ShowType tj ':<>: 'Text ", 2|m| = " ':<>: 'ShowType tm)))
       (TypeError ('Text "|m| > J (labels doubled): 2|m| = "
                   ':<>: 'ShowType tm ':<>: 'Text " exceeds 2J = " ':<>: 'ShowType tj))

------------------------------------------------------------------------
-- Components: a Comp j only ever holds an m valid for j
------------------------------------------------------------------------

newtype Comp (j :: Rank) = Comp Int   -- 2m

-- | Compile-time checked:  comp @(Pl 1) :: Comp (J 2)
comp :: forall m j. (KnownProj m, ValidIn j m) => Comp j
comp = Comp (projVal (Proxy :: Proxy m))

-- | Runtime checked, for m values that come from data.
compFrom :: forall j. KnownRank j => Rational -> Maybe (Comp j)
compFrom x
  | denominator (2 * x) == 1, abs tm <= tj, even (tj - tm) = Just (Comp tm)
  | otherwise = Nothing
  where
    tm = fromInteger (numerator (2 * x))
    tj = twice (RankOf @j)

-- | All components m = −J, …, J.
comps :: forall j. KnownRank j => [Comp j]
comps = [Comp tm | tm <- [negate tj, 2 - tj .. tj]]
  where tj = twice (RankOf @j)

projOf :: Comp j -> Rational
projOf (Comp tm) = toInteger tm % 2

instance KnownRank j => Show (Comp j) where
  show (Comp tm) = "|" ++ showHalf (twice (RankOf @j)) ++ ", " ++ showHalf tm ++ "⟩"

showHalf :: Int -> String
showHalf n
  | even n    = show (n `div` 2)
  | otherwise = show n ++ "/2"

------------------------------------------------------------------------
-- Tensor operators: each one is a type that knows its rank
------------------------------------------------------------------------

class KnownRank (OpRank op) => TensorOp op where
  type OpRank op :: Rank
  -- | ⟨J' ‖ T̂ ‖ J⟩ — takes ranks only, never components.
  reducedME :: (KnownRank j', KnownRank j) => RankOf j' -> RankOf j -> Double

-- | Ĵ:  ⟨J' ‖ Ĵ ‖ J⟩ = δ_{J'J} √(J(J+1)(2J+1))
data AngMom
instance TensorOp AngMom where
  type OpRank AngMom = J 1
  reducedME r' r
    | twice r' /= twice r = 0
    | otherwise = let x = fromIntegral (twice r) / 2 in sqrt (x * (x + 1) * (2 * x + 1))

-- | Electric dipole with unit reduced element (relative strengths).
data Dipole
instance TensorOp Dipole where
  type OpRank Dipole = J 1
  reducedME _ _ = 1

-- | A rank-2 tensor (e.g. electric quadrupole) with unit reduced element.
data Quadrupole
instance TensorOp Quadrupole where
  type OpRank Quadrupole = J 2
  reducedME _ _ = 1

------------------------------------------------------------------------
-- The theorem
------------------------------------------------------------------------

-- | Geometric factor (-1)^(J'-m') (J' K J; -m' q m): depends on labels only.
geometric :: forall j' k j. (KnownRank j', KnownRank k, KnownRank j)
          => Comp j' -> Comp k -> Comp j -> Double
geometric (Comp tm') (Comp tq) (Comp tm) =
  sign * threeJ (tj', negate tm') (tk, tq) (tj, tm)
  where
    tj'  = twice (RankOf @j')
    tk   = twice (RankOf @k)
    tj   = twice (RankOf @j)
    sign = if even ((tj' - tm') `div` 2) then 1 else -1

-- | ⟨J' m'| T̂^(K)_q |J m⟩ for the operator named by @op.
--   q must be a component of that operator's rank.
wignerEckart :: forall op j' j. (TensorOp op, KnownRank j', KnownRank j)
             => Comp j' -> Comp (OpRank op) -> Comp j -> Double
wignerEckart m' q m = geometric m' q m * reducedME @op (RankOf @j') (RankOf @j)

-- | The same, written with (j :: Rank, Comp j) pairs.
wignerEckartPairs :: forall op j' j. (TensorOp op, KnownRank j', KnownRank j)
                  => (RankOf j', Comp j') -> (RankOf (OpRank op), Comp (OpRank op))
                  -> (RankOf j, Comp j) -> Double
wignerEckartPairs (_, m') (_, q) (_, m) = wignerEckart @op m' q m

------------------------------------------------------------------------
-- Wigner 3j symbol (Racah formula; exact rationals, one sqrt at the end)
------------------------------------------------------------------------

-- | ( j1 j2 j3 ; m1 m2 m3 ), every label doubled. 0 if a rule fails.
threeJ :: (Int, Int) -> (Int, Int) -> (Int, Int) -> Double
threeJ (a, x) (b, y) (c, z)
  | x + y + z /= 0                        = 0
  | not (all ok [(a, x), (b, y), (c, z)]) = 0
  | odd (a + b + c)                       = 0
  | c > a + b || c < abs (a - b)          = 0
  | otherwise = fromRational (fromInteger sgn * total) * sqrt (fromRational radicand)
  where
    ok (j, m) = abs m <= j && even (j - m)
    h n = n `div` 2
    f :: Int -> Integer
    f n = product [1 .. toInteger n]
    triangle = (f (h (a + b - c)) * f (h (a - b + c)) * f (h (b + c - a)))
             % f (h (a + b + c) + 1)
    radicand = triangle * fromInteger (product
      (map f [h (a + x), h (a - x), h (b + y), h (b - y), h (c + z), h (c - z)]))
    sgn :: Integer
    sgn = if even (h (a - b - z)) then 1 else -1
    t1 = h (c - b + x)
    t2 = h (c - a - y)
    t3 = h (a + b - c)
    t4 = h (a - x)
    t5 = h (b + y)
    total = sum
      [ (if even k then 1 else -1)
          % (f k * f (t1 + k) * f (t2 + k) * f (t3 - k) * f (t4 - k) * f (t5 - k))
      | k <- [maximum [0, negate t1, negate t2] .. minimum [t3, t4, t5]] ]

------------------------------------------------------------------------
-- Checks and examples
------------------------------------------------------------------------

-- | Ĵ_q computed directly from ladder operators (Condon–Shortley).
directJ :: forall j. KnownRank j => Comp j -> Comp (J 1) -> Comp j -> Double
directJ (Comp tm') (Comp tq) (Comp tm)
  | tm' /= tm + tq = 0
  | tq == 0        = mm
  | tq == 2        = negate (sqrt ((jj - mm) * (jj + mm + 1) / 2))
  | otherwise      = sqrt ((jj + mm) * (jj - mm + 1) / 2)
  where
    jj = fromIntegral (twice (RankOf @j)) / 2
    mm = fromIntegral tm / 2

-- | Wigner–Eckart for Ĵ agrees with the ladder-operator formulas on irrep j.
checkAngMom :: forall j. KnownRank j => Bool
checkAngMom = and
  [ abs (wignerEckart @AngMom s' q s - directJ s' q s) < 1e-12
  | s <- comps @j, s' <- comps @j, q <- comps @(J 1) ]

-- | Σ_{m',q} |geometric|² = 1/(2J+1) for every m (needs the triangle rule).
sumRule :: forall op j' j. (TensorOp op, KnownRank j', KnownRank j) => Bool
sumRule = and
  [ abs (total s - 1 / fromIntegral (twice (RankOf @j) + 1)) < 1e-12 | s <- comps @j ]
  where
    total s = sum [ geometric s' q s ^ (2 :: Int)
                  | s' <- comps @j', q <- comps @(OpRank op) ]

check :: String -> Bool -> IO ()
check name ok = putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)

main :: IO ()
main = do
  putStrLn "── Checks ───────────────────────────────────────────"
  check "Ĵ via Wigner–Eckart = ladder formulas, J = 1/2"  (checkAngMom @(JH 1))
  check "Ĵ via Wigner–Eckart = ladder formulas, J = 2"    (checkAngMom @(J 2))
  check "Ĵ via Wigner–Eckart = ladder formulas, J = 7/2"  (checkAngMom @(JH 7))
  check "sum rule, dipole,     J = 2   → J' = 3"         (sumRule @Dipole @(J 3) @(J 2))
  check "sum rule, dipole,     J = 1/2 → J' = 3/2"       (sumRule @Dipole @(JH 3) @(JH 1))
  check "sum rule, quadrupole, J = 2   → J' = 3"         (sumRule @Quadrupole @(J 3) @(J 2))

  putStrLn "\n── A single matrix element ──────────────────────────"
  let m' = comp @(Pl 3) :: Comp (J 3)     -- |F'=3, m'=3⟩
      q  = comp @(Pl 1) :: Comp (J 1)     -- σ⁺
      m  = comp @(Pl 2) :: Comp (J 2)     -- |F=2,  m=2⟩
  printf "⟨3,3| d_+1 |2,2⟩ = %.6f   (exact √(1/7) = %.6f)\n"
    (wignerEckart @Dipole m' q m) (sqrt (1 / 7) :: Double)
  printf "pair form         = %.6f\n"
    (wignerEckartPairs @Dipole (RankOf, m') (RankOf, q) (RankOf, m))

  putStrLn "\n── ⁸⁷Rb D2, F=2 → F'=3: |⟨F'm'|d_q|Fm⟩|² / |⟨F'‖d‖F⟩|² ──"
  putStrLn "  m       q=-1      q=0       q=+1"
  forM_ (comps @(J 2)) $ \s -> do
    let strength k = sum [ wignerEckart @Dipole s' k s ^ (2 :: Int) | s' <- comps @(J 3) ]
    printf "  %+-6.0f" (fromRational (projOf s) :: Double)
    forM_ (comps @(J 1)) $ \k -> printf "  %.5f " (strength k)
    putStrLn ""

-- Each of these is rejected by the type checker (uncomment to see):
--
-- bad1 = comp @(Pl 3) :: Comp (J 2)
--   -- |m| > J (labels doubled): 2|m| = 6 exceeds 2J = 4
--
-- bad2 = comp @(PlH 1) :: Comp (J 2)
--   -- J − m is not an integer (labels doubled): 2J = 4, 2|m| = 1
--
-- bad3 = wignerEckart @Dipole (comp @(Pl 3) :: Comp (J 3))
--                             (comp @(Pl 0) :: Comp (J 2))   -- dipole needs a Comp (J 1)
--                             (comp @(Pl 2) :: Comp (J 2))
--   -- Couldn't match type ‘'Twice 4’ with ‘'Twice 2’
--
-- bad4 = reducedME @Dipole (comp @(Pl 0) :: Comp (J 1)) RankOf
--   -- Couldn't match expected type ‘RankOf …’ with actual type ‘Comp …’
--   -- (reduced matrix elements only accept ranks)
