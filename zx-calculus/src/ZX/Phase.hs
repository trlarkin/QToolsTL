-- | Exact angles and spider phases.
--
-- An angle is @a·π + b@ radians with @a@ and @b@ rational. Because π is
-- irrational this form is unique, so equality is exact for angles like
-- @3π/4@ and for decimals like @0.3@.
--
-- A phase can also contain measurement results: @aπ@ is 0 or π, depending on
-- the unknown bit @a@.
module ZX.Phase
  ( Angle (..), piTimes, radians, scaleAngle, showAngle, angleToDouble
  , Phase, phase, bitPhase, negatePhase, phaseParts, zeroPhase, piPhase
  , isZero, isPi, isPauli, phaseFactor, prettyPhase
  , Bit (..), Outcome
  ) where

import Data.Complex (Complex, cis)
import Data.Fixed (mod')
import Data.List (intercalate)
import qualified Data.Set as S
import Data.Ratio (denominator, numerator)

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

-- | The name of a measurement result, which is 0 or 1.
newtype Bit = Bit String deriving (Eq, Ord)

instance Show Bit where show (Bit b) = b

-- | One result for every measurement: the bits that are 1.
type Outcome = S.Set Bit

-- | An angle modulo 2π, plus π for each of the bits, as carried by a spider.
data Phase = Phase Angle (S.Set Bit) deriving (Eq, Ord)

-- | Bits come first, as in @a*pi+pi/4@. "ZX.Parse" reads this back.
instance Show Phase where show = showPhaseWith "*pi" showAngle

-- | A bit that appears twice contributes 2π or 0, so it cancels.
instance Semigroup Phase where
  Phase a s <> Phase b t = Phase (reduce (a <> b)) (S.difference (S.union s t) (S.intersection s t))
instance Monoid Phase where mempty = zeroPhase

phase :: Angle -> Phase
phase a = Phase (reduce a) S.empty

reduce :: Angle -> Angle
reduce (Angle a b) = Angle (a `mod'` 2) b

-- | π if the bit is 1, else 0.
bitPhase :: Bit -> Phase
bitPhase = Phase mempty . S.singleton

-- | −aπ is aπ modulo 2π, so only the angle changes.
negatePhase :: Phase -> Phase
negatePhase (Phase a s) = Phase (reduce (scaleAngle (-1) a)) s

-- | The bits, and the angle without them.
phaseParts :: Phase -> ([Bit], Angle)
phaseParts (Phase a s) = (S.toList s, a)

zeroPhase, piPhase :: Phase
zeroPhase = phase mempty
piPhase = phase (piTimes 1)

isZero, isPi, isPauli :: Phase -> Bool
isZero = (== zeroPhase)
isPi = (== piPhase)
-- | 0 or π for every outcome.
isPauli (Phase a _) = a `elem` [mempty, piTimes 1]

-- | exp(iα), given the measurement results.
phaseFactor :: Outcome -> Phase -> Complex Double
phaseFactor ones (Phase a s) = (if odd (S.size (S.intersection ones s)) then negate else id) (cis (angleToDouble a))

-- | For pictures: @3*pi/4@ as 3π/4.
prettyPhase :: Phase -> String
prettyPhase = showPhaseWith "π" (go . showAngle)
  where go ('*' : 'p' : 'i' : r) = 'π' : go r
        go ('p' : 'i' : r)       = 'π' : go r
        go (c : r)               = c : go r
        go []                    = []

-- | Given how to end a bit's term and how to show an angle.
showPhaseWith :: String -> (Angle -> String) -> Phase -> String
showPhaseWith times angleText (Phase a s)
  | S.null s  = angleText a
  | a == mempty = bits
  | otherwise = bits ++ (if take 1 (angleText a) == "-" then "" else "+") ++ angleText a
  where bits = intercalate "+" [b ++ times | Bit b <- S.toList s]
