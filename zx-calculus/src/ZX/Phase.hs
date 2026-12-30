-- | Exact angles and spider phases.
--
-- An angle is @a·π + b@ radians with @a@ and @b@ rational. Because π is
-- irrational this form is unique, so equality is exact for angles like
-- @3π/4@ and for decimals like @0.3@.
module ZX.Phase
  ( Angle (..), piTimes, radians, scaleAngle, showAngle, angleToDouble
  , Phase, phase, phaseAngle, zeroPhase, piPhase, isZero, isPi, phaseFactor, prettyPhase, negatePhase
  ) where

import Data.Complex (Complex, cis)
import Data.Fixed (mod')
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

-- | An angle modulo 2π, as carried by a spider.
newtype Phase = Phase Angle deriving (Eq, Ord)

instance Show Phase where show (Phase a) = showAngle a
instance Semigroup Phase where Phase a <> Phase b = phase (a <> b)
instance Monoid Phase where mempty = zeroPhase

phase :: Angle -> Phase
phase (Angle a b) = Phase (Angle (a `mod'` 2) b)

phaseAngle :: Phase -> Angle
phaseAngle (Phase a) = a

negatePhase :: Phase -> Phase
negatePhase (Phase a) = phase (scaleAngle (-1) a)

zeroPhase, piPhase :: Phase
zeroPhase = Phase mempty
piPhase = Phase (piTimes 1)

isZero, isPi :: Phase -> Bool
isZero = (== zeroPhase)
isPi = (== piPhase)

-- | exp(iα)
phaseFactor :: Phase -> Complex Double
phaseFactor (Phase a) = cis (angleToDouble a)

-- | For pictures: @3*pi/4@ as 3π/4.
prettyPhase :: Phase -> String
prettyPhase = go . show
  where go ('*' : 'p' : 'i' : r) = 'π' : go r
        go ('p' : 'i' : r)       = 'π' : go r
        go (c : r)               = c : go r
        go []                    = []
