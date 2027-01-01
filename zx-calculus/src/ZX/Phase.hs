-- | Exact angles and spider phases.
--
-- An angle is @a·π + b@ radians with @a@ and @b@ rational. Because π is
-- irrational this form is unique, so equality is exact for angles like
-- @3π/4@ and for decimals like @0.3@.
--
-- A phase can also depend on measurement results: @aπ@ is 0 or π, depending on
-- the unknown bit @a@.
module ZX.Phase
  ( Angle (..), piTimes, radians, scaleAngle, showAngle, angleToDouble
  , Phase, phase, phaseIf, bitPhase, multiplying, negatePhase, phaseTerms, zeroPhase, piPhase
  , isZero, isPi, isPauli, flips, phaseFactor, prettyPhase
  , Bit (..), Outcome
  ) where

import Data.Complex (Complex, cis)
import Data.Fixed (mod')
import Data.List (intercalate)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Ratio (denominator, numerator)
import qualified Data.Set as S
import ZX.Condition

-- | Not reduced modulo 2π: Rz(2π) = −1, so gates need the full angle.
data Angle = Angle { piPart :: Rational, radPart :: Rational }
  deriving (Eq, Ord)

instance Show Angle where show = showAngle

instance Semigroup Angle where Angle a b <> Angle c d = Angle (a + c) (b + d)
instance Monoid Angle where mempty = Angle 0 0

piTimes, radians :: Rational -> Angle
piTimes a = Angle a 0
radians = Angle 0

scaleAngle :: Rational -> Angle -> Angle
scaleAngle k (Angle a b) = Angle (k * a) (k * b)

angleToDouble :: Angle -> Double
angleToDouble (Angle a b) = fromRational a * pi + fromRational b

-- | Text that "ZX.Circuit.Parser" reads back to the same angle.
showAngle :: Angle -> String
showAngle (Angle a b)
  | b == 0    = piText
  | a == 0    = frac b
  | b < 0     = piText ++ "-" ++ frac (negate b)
  | otherwise = piText ++ "+" ++ frac b
  where
    frac r | denominator r == 1 = show (numerator r)
           | otherwise = show (numerator r) ++ "/" ++ show (denominator r)
    piText
      | a == 0    = "0"
      | otherwise = coeff (numerator a) ++ over (denominator a)
    coeff 1    = "pi"
    coeff (-1) = "-pi"
    coeff n    = show n ++ "*pi"
    over 1 = ""
    over d = "/" ++ show d

-- | An angle modulo 2π that can depend on measurement results: a polynomial
-- in the bits, as in @a*pi/2+pi/4@ or @a*b*pi@. Each coefficient is reduced
-- modulo 2π and never 0, and no bit is squared, so two phases are equal
-- exactly when they agree for every outcome.
newtype Phase = Phase (M.Map (S.Set Bit) Angle) deriving (Eq, Ord)

-- | "ZX.Parse" reads this back.
instance Show Phase where
  show = showTerms (\bs a -> concatMap ((++ "*") . show) bs ++ factor a) showAngle
    where factor a = if isSum a then "(" ++ showAngle a ++ ")" else showAngle a

instance Semigroup Phase where Phase p <> Phase q = normal (M.unionWith (<>) p q)
instance Monoid Phase where mempty = Phase M.empty

normal :: M.Map (S.Set Bit) Angle -> Phase
normal = Phase . M.filter (/= mempty) . M.map (\(Angle a b) -> Angle (a `mod'` 2) b)

phase :: Angle -> Phase
phase = normal . M.singleton S.empty

-- | This angle if the condition holds, else 0.
phaseIf :: Condition -> Angle -> Phase
phaseIf c a = polynomial c `multiplying` phase a

-- | π if the bit is 1, else 0.
bitPhase :: Bit -> Phase
bitPhase b = phaseIf (Is b) (piTimes 1)

-- | An integer times an angle modulo 2π is well defined, so this is too.
multiplying :: Poly -> Phase -> Phase
multiplying p (Phase q) = mconcat
  [ normal (M.singleton (S.union s t) (scaleAngle (fromInteger k) a)) | (s, k) <- M.toList p, (t, a) <- M.toList q ]

negatePhase :: Phase -> Phase
negatePhase = multiplying (constant (-1))

-- | The bits and coefficient of each term, with the constant last.
phaseTerms :: Phase -> [([Bit], Angle)]
phaseTerms (Phase p) = [(S.toList s, a) | (s, a) <- M.toList p, not (S.null s)]
                    ++ [([], a) | Just a <- [M.lookup S.empty p]]

zeroPhase, piPhase :: Phase
zeroPhase = mempty
piPhase = phase (piTimes 1)

isZero, isPi, isPauli :: Phase -> Bool
isZero = (== zeroPhase)
isPi = (== piPhase)
-- | 0 or π for every outcome.
isPauli = isJust . flips

-- | For a phase that is 0 or π for every outcome, 1 where it is π.
flips :: Phase -> Maybe Poly
flips (Phase p)
  | all (== piTimes 1) (M.elems p) = Just (foldr (xor . monomial) (constant 0) (M.keys p))
  | otherwise = Nothing
  where monomial s = M.singleton s 1
        xor x y = x `plus` y `plus` times (constant (-2)) (times x y)

-- | exp(iα), given the measurement results.
phaseFactor :: Outcome -> Phase -> Complex Double
phaseFactor ones (Phase p) = cis (sum [angleToDouble a | (s, a) <- M.toList p, s `S.isSubsetOf` ones])

-- | For pictures: @3*pi/4@ as 3π/4, and @3*a*b*pi/4@ as 3abπ/4.
prettyPhase :: Phase -> String
prettyPhase = showTerms term (spell . showAngle)
  where
    term bs a
      | radPart a /= 0 = names ++ "·(" ++ spell (showAngle a) ++ ")"
      | otherwise = intercalate dot ([show k | k /= 1] ++ [names]) ++ dot ++ "π" ++ (if n == 1 then "" else "/" ++ show n)
      where (k, n) = (numerator (piPart a), denominator (piPart a))
            short = all ((== 1) . length . show) bs
            dot = if short then "" else "·"
            names = intercalate dot (map show bs)
    spell ('*' : 'p' : 'i' : r) = 'π' : spell r
    spell ('p' : 'i' : r)       = 'π' : spell r
    spell (c : r)               = c : spell r
    spell []                    = []

-- | Given how to show a term with bits, and the constant.
showTerms :: ([Bit] -> Angle -> String) -> (Angle -> String) -> Phase -> String
showTerms term number p = case phaseTerms p of
  [] -> "0"
  ts -> foldl1 join [if null bs then number a else term bs a | (bs, a) <- ts]
  where join x y = x ++ (if take 1 y == "-" then "" else "+") ++ y

-- | Whether the text of an angle needs brackets inside a product.
isSum :: Angle -> Bool
isSum (Angle a b) = b < 0 || (a /= 0 && b /= 0)
