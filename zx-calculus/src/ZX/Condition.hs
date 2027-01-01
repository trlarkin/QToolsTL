-- | Measurement results, and conditions on them such as @a and not b@.
module ZX.Condition
  ( Bit (..), Outcome, Condition (..), conditionBits, holds
  , Poly, constant, variable, plus, times, polynomial
  ) where

import Data.List (nub)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

-- | The name of a measurement result, which is 0 or 1.
newtype Bit = Bit String deriving (Eq, Ord)

instance Show Bit where show (Bit b) = b

-- | One result for every measurement: the bits that are 1.
type Outcome = S.Set Bit

data Condition
  = Is Bit   -- ^ this result is 1
  | Not Condition
  | And Condition Condition
  | Or Condition Condition
  | Xor Condition Condition
  deriving (Eq, Show)

conditionBits :: Condition -> [Bit]
conditionBits = nub . go
  where go c = case c of
          Is b -> [b]; Not x -> go x
          And x y -> go x ++ go y; Or x y -> go x ++ go y; Xor x y -> go x ++ go y

holds :: (Bit -> Bool) -> Condition -> Bool
holds value c = case c of
  Is b -> value b
  Not x -> not (holds value x)
  And x y -> holds value x && holds value y
  Or x y -> holds value x || holds value y
  Xor x y -> holds value x /= holds value y

-- | A polynomial in bits with integer coefficients, by product of bits. No
-- bit is ever squared, because a² = a. So each function of the bits has
-- exactly one polynomial, and comparing polynomials compares functions.
type Poly = M.Map (S.Set Bit) Integer

constant :: Integer -> Poly
constant k = M.fromList [(S.empty, k) | k /= 0]

variable :: Bit -> Poly
variable b = M.singleton (S.singleton b) 1

plus, times :: Poly -> Poly -> Poly
plus p q = M.filter (/= 0) (M.unionWith (+) p q)
times p q = M.filter (/= 0) (M.fromListWith (+)
  [(S.union s t, j * k) | (s, j) <- M.toList p, (t, k) <- M.toList q])

-- | 1 where the condition holds, and 0 elsewhere. For example, @a xor b@ is
-- a + b − 2ab.
polynomial :: Condition -> Poly
polynomial c = case c of
  Is b    -> variable b
  Not x   -> constant 1 `plus` minus (polynomial x)
  And x y -> polynomial x `times` polynomial y
  Or x y  -> polynomial (Not (And (Not x) (Not y)))
  Xor x y -> let { p = polynomial x; q = polynomial y }
             in p `plus` q `plus` times (constant (-2)) (times p q)
  where minus = times (constant (-1))
