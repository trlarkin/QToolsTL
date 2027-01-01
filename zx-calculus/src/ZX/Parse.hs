-- | Parsec pieces shared by the circuit, rewrite and command parsers.
module ZX.Parse
  ( Parser, runParse
  , blanks, comment, lexeme, symbol, word, identifier, natural
  , parens, brackets, angle, parseAngle, bit, phaseText, keyword, condition, renderCondition
  ) where

import Data.Char (isDigit, toLower)
import Data.List (intercalate)
import Data.Ratio ((%))
import Text.Parsec
import Text.Parsec.Error (errorMessages, showErrorMessages)
import Text.Parsec.Expr
import ZX.Condition (Condition (..))
import ZX.Phase

-- | @u@ is the Parsec user state.
type Parser u = Parsec String u

-- | Skip leading blanks, then parse. Errors take one line and give the column,
-- and the line too if there are several.
runParse :: Parser u a -> u -> String -> Either String a
runParse p u src = either (Left . oneLine) Right (runParser (blanks *> p) u "" src)
  where
    oneLine e = (if '\n' `elem` src then "line " ++ show (sourceLine (errorPos e)) ++ ", " else "") ++ "column "
      ++ show (sourceColumn (errorPos e)) ++ ": " ++ intercalate "; " (filter (not . null) (lines (messages e)))
    messages = showErrorMessages "or" "cannot read this" "expected" "unexpected" "end of input" . errorMessages

-- | Spaces within a line. New lines matter, so they are not skipped.
blanks :: Parser u ()
blanks = skipMany (oneOf " \t\r")

-- | From @#@ or @//@ to the end of the line.
comment :: Parser u ()
comment = (() <$ (char '#' <|> try (char '/' <* char '/'))) *> skipMany (noneOf "\n") <?> "comment"

lexeme :: Parser u a -> Parser u a
lexeme p = p <* blanks

symbol :: Char -> Parser u Char
symbol = lexeme . char

-- | Letters and digits, in lower case.
word :: Parser u String
word = map toLower <$> lexeme ((:) <$> letter <*> many (quiet alphaNum))

identifier :: Parser u String
identifier = lexeme ((:) <$> letter <*> many (quiet (alphaNum <|> char '_')))

digits :: Parser u String
digits = (:) <$> digit <*> many (quiet digit)

-- | Leave out of error messages: nobody needs "expected digit" after a number.
quiet :: Parser u a -> Parser u a
quiet p = p <?> ""

natural :: Parser u Int
natural = lexeme (do
  ds <- digits
  -- Longer numbers could overflow.
  if length ds > 9 then fail "this number is too large" else pure (read ds)) <?> "number"

parens, brackets :: Parser u a -> Parser u a
parens = between (symbol '(') (symbol ')')
brackets = between (symbol '[') (symbol ']')

-- | Read an angle such as @3*pi/4@, @-pi@ or @0.3@ (radians), exactly.
parseAngle :: String -> Either String Angle
parseAngle = runParse (angle <* eof) ()

-- | The name of a measurement result. Names that read as something else in a
-- command, such as @pi@, @n2@ or @e3@, are refused.
bit :: Parser u Bit
bit = lexeme (try (do
  b <- (:) <$> letter <*> many (quiet alphaNum)
  let reserved = map toLower b `elem` ["pi", "if", "and", "or", "xor", "not", "π"]
        || (take 1 (map toLower b) `elem` ["n", "e"] && not (null (drop 1 b)) && all isDigit (drop 1 b))
  if reserved then unexpected (show b) else pure (Bit b))) <?> "name for a measurement result"

-- | A phase such as @a*pi/2+a*b*pi+pi/4@, with any measurement results first.
phaseText :: Parser u Phase
phaseText = do
  terms <- many (try term <* optional (symbol '+'))
  rest <- (if null terms then id else option mempty) (phase <$> angle)
  pure (mconcat terms <> rest)
  where
    term = do
      bits <- many1 (try (bit <* symbol '*'))
      a <- arithmetic False
      pure (phaseIf (foldr1 And (map Is bits)) a)

-- | A condition such as @a and not (b xor c)@. "not" binds tightest, then
-- "and", then "xor", then "or".
condition :: Parser u Condition
condition = buildExpressionParser table (parens condition <|> Is <$> bit) <?> "condition"
  where
    table = [[Prefix (Not <$ keyword "not")], [joined "and" And], [joined "xor" Xor], [joined "or" Or]]
    joined k f = Infix (f <$ keyword k) AssocLeft

-- | 'condition' reads this back unchanged.
renderCondition :: Condition -> String
renderCondition c = case c of
  Is b    -> show b
  Not x   -> "not " ++ inner x
  And x y -> inner x ++ " and " ++ inner y
  Or x y  -> inner x ++ " or " ++ inner y
  Xor x y -> inner x ++ " xor " ++ inner y
  where inner x = case x of { Is b -> show b; _ -> "(" ++ renderCondition x ++ ")" }

-- | This word and no other.
keyword :: String -> Parser u ()
keyword k = try (word >>= \w -> if w == k then pure () else parserZero) <?> ""

piSign :: Parser u ()
piSign = lexeme (() <$ char 'π' <|> () <$ try (string "pi" <* notFollowedBy alphaNum))

-- | Arithmetic on numbers and pi, as long as the result is a·π + b.
angle :: Parser u Angle
angle = arithmetic True

-- | Without sums, for use inside a product: @pi/4@, but @(pi/4+1)@ in brackets.
arithmetic :: Bool -> Parser u Angle
arithmetic sums = expression sums >>= maybe (fail "the angle must be a number plus a multiple of pi") pure

expression :: Bool -> Parser u (Maybe Angle)
expression sums = buildExpressionParser table term <?> "angle"
  where
    table = [ [Prefix (fmap (scaleAngle (-1)) <$ symbol '-')]
            , [Infix (times <$ symbol '*') AssocLeft, Infix (over <$ slash) AssocLeft] ]
         ++ [ [Infix (lift2 (<>) <$ symbol '+') AssocLeft
              , Infix (lift2 (\a b -> a <> scaleAngle (-1) b) <$ symbol '-') AssocLeft] | sums ]
    slash = try (symbol '/' <* notFollowedBy (char '/'))
    term = parens (expression True)
       <|> Just (piTimes 1) <$ piSign
       <|> Just . radians <$> decimal
    lift2 f a b = f <$> a <*> b
    times a b = do
      x <- a
      y <- b
      case (x, y) of
        (Angle 0 k, _) -> Just (scaleAngle k y)
        (_, Angle 0 k) -> Just (scaleAngle k x)
        _              -> Nothing
    over a b = do
      x <- a
      y <- b
      case y of
        Angle 0 k | k /= 0 -> Just (scaleAngle (1 / k) x)
        _                  -> Nothing

decimal :: Parser u Rational
decimal = lexeme (withWhole <|> value "" <$> (char '.' *> digits)) <?> "number"
  where
    withWhole = do
      whole <- digits
      value whole <$> option "" (quiet (char '.') *> many (quiet digit))
    value whole frac = read ('0' : whole ++ frac) % 10 ^ length frac
