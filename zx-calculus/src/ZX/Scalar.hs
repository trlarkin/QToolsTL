-- | The exact number in front of a diagram: √2^k · exp(iφ).
-- Every rule in "ZX.Rewrite" changes the scalar by a factor of this form.
module ZX.Scalar (Scalar (..), sqrt2Pow, phaseScalar, scalarValue) where

import Data.Complex (Complex ((:+)))
import ZX.Phase

data Scalar = Scalar { sqrt2Power :: Int, scalarPhase :: Phase }
  deriving (Eq, Show)

instance Semigroup Scalar where Scalar a p <> Scalar b q = Scalar (a + b) (p <> q)
instance Monoid Scalar where mempty = Scalar 0 mempty

sqrt2Pow :: Int -> Scalar
sqrt2Pow k = Scalar k mempty

phaseScalar :: Phase -> Scalar
phaseScalar = Scalar 0

-- | Given the measurement results.
scalarValue :: Outcome -> Scalar -> Complex Double
scalarValue ones (Scalar k p) = ((2 ** (fromIntegral k / 2)) :+ 0) * phaseFactor ones p
