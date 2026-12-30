-- | Read circuits from text: a short form for typing, and the matching part
-- of OpenQASM 2.
--
-- > h 0; cx 0 1; rz(pi/4) 1
-- > qreg q[2]; h q[0]; cx q[0],q[1];
--
-- Statements end with a semicolon or a new line. Comments start with @//@ or
-- @#@. Use @qubits 3@ or @qreg q[3]@ to fix the number of qubits; otherwise
-- it is the highest one used, plus one.
module ZX.Circuit.Parser (parseCircuit, parseAngle) where

import Control.Monad (foldM, unless, when)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, toLower)
import Data.List (isPrefixOf)
import Data.Ratio ((%))
import Text.ParserCombinators.ReadP
import ZX.Circuit
import ZX.Phase

parseCircuit :: String -> Either String Circuit
parseCircuit src = do
  (size, reversed) <- foldM step (Nothing, []) (statements src)
  let gs = reverse reversed
      used = 1 + maximum (-1 : concatMap gateQubits (map snd gs))
      n = maybe used snd size
  mapM_ (\(l, g) -> at l (checkCircuit (Circuit n [g]))) gs
  pure (Circuit n (map snd gs))
  where
    step acc@(size, gs) (l, s) = at l $ do
      stmt <- statement s
      case stmt of
        Skip -> pure acc
        Declare name k
          | Just _ <- size -> Left "the number of qubits is already set"
          | otherwise      -> pure (Just (name, k), gs)
        Apply regs g -> do
          let known = maybe Nothing fst size
          when (any (\r -> Just r /= known) regs) $
            Left ("unknown register in \"" ++ s ++ "\"; declare it with qreg")
          pure (size, (l, g) : gs)
    at l = either (Left . (("line " ++ show (l :: Int) ++ ": ") ++)) Right

-- | Statements with their line numbers.
statements :: String -> [(Int, String)]
statements src =
  [ (l, s) | (l, line) <- zip [1 ..] (lines src)
           , s <- map trim (splitOn ';' (stripComment line)), not (null s) ]
  where
    stripComment s | null s || "//" `isPrefixOf` s || "#" `isPrefixOf` s = ""
    stripComment (c : cs) = c : stripComment cs
    stripComment [] = ""
    trim = f . f where f = reverse . dropWhile isSpace
    splitOn c s = case break (== c) s of
      (a, _ : rest) -> a : splitOn c rest
      (a, [])       -> [a]

data Statement
  = Skip
  | Declare (Maybe String) Int
  | Apply [String] Gate   -- ^ with the register names it used

statement :: String -> Either String Statement
statement s = case word of
  "openqasm" -> Right Skip
  "include"  -> Right Skip
  "barrier"  -> Right Skip
  "qubits"   -> full "expected: qubits 3" (Declare Nothing <$> (skipSpaces *> int))
  "qreg"     -> full "expected: qreg q[3]" (uncurry (Declare . Just) <$> (skipSpaces *> indexed))
  _          -> do
    (angle, qs) <- full ("cannot read \"" ++ s ++ "\"") arguments
    g <- gateNamed word angle (map snd qs)
    pure (Apply [r | (Just r, _) <- qs] g)
  where
    (name, rest) = span isAlphaNum s
    word = map toLower name
    full msg p = maybe (Left msg) Right (runAll p rest)

runAll :: ReadP a -> String -> Maybe a
runAll p s = case [x | (x, "") <- readP_to_S (p <* skipSpaces <* eof) s] of
  (x : _) -> Just x
  []      -> Nothing

arguments :: ReadP (Maybe (Maybe Angle), [(Maybe String, Int)])
arguments = do
  angle <- option Nothing (Just <$> (skipSpaces *> between (char '(') (tok ')') expression))
  qs <- skipSpaces *> sepBy qubit separator
  pure (angle, qs)
  where
    separator = (skipSpaces *> char ',' *> skipSpaces) <++ (munch1 isSpace *> pure ())
    qubit = ((,) Nothing <$> int) +++ ((\(r, i) -> (Just r, i)) <$> indexed)

indexed :: ReadP (String, Int)
indexed = do
  c <- satisfy isAlpha
  cs <- munch (\x -> isAlphaNum x || x == '_')
  i <- between (tok '[') (tok ']') (skipSpaces *> int)
  pure (c : cs, i)

int :: ReadP Int
int = do
  ds <- munch1 isDigit
  -- Longer numbers could overflow, and no circuit here needs them.
  if length ds > 9 then pfail else pure (read ds)

tok :: Char -> ReadP Char
tok c = skipSpaces *> char c

gateNamed :: String -> Maybe (Maybe Angle) -> [Int] -> Either String Gate
gateNamed name angle qs = case lookup name fixed of
  Just f -> do
    when (angle /= Nothing) $ Left (name ++ " takes no angle")
    f
  Nothing -> case lookup name rotations of
    Just g -> case angle of
      Nothing        -> Left (name ++ " needs an angle, as in " ++ name ++ "(pi/4) 0")
      Just Nothing   -> Left "the angle must be a number plus a multiple of pi"
      Just (Just t)  -> one (g t)
    Nothing -> Left ("unknown gate \"" ++ name ++ "\"")
  where
    quarter k = P (piTimes (k % 4))
    fixed =
      [ ("h", one H), ("x", one PauliX), ("y", one PauliY), ("z", one PauliZ)
      , ("s", one (quarter 2)), ("sdg", one (quarter (-2)))
      , ("t", one (quarter 1)), ("tdg", one (quarter (-1)))
      , ("cx", two CX), ("cnot", two CX), ("cz", two CZ), ("swap", two Swap)
      , ("ccx", three CCX), ("toffoli", three CCX) ]
    rotations = [("rz", Rz), ("rx", Rx), ("p", P), ("u1", P)]
    one f   = case qs of { [a] -> Right (f a); _ -> count' 1 }
    two f   = case qs of { [a, b] -> Right (f a b); _ -> count' 2 }
    three f = case qs of { [a, b, c] -> Right (f a b c); _ -> count' (3 :: Int) }
    count' :: Int -> Either String a
    count' k = Left (name ++ " needs " ++ show k ++ " qubit(s), but got " ++ show (length qs))

-- | Read an angle such as @3*pi/4@, @-pi@ or @0.3@ (radians), exactly.
parseAngle :: String -> Either String Angle
parseAngle s = case runAll expression s of
  Just (Just a) -> Right a
  _             -> Left ("cannot read the angle \"" ++ s ++ "\"")

-- | Arithmetic on a·π + b. The result is 'Nothing' if it leaves that form.
expression :: ReadP (Maybe Angle)
expression = chainl1 term (op '+' (lift2 (<>)) +++ op '-' (lift2 (\a b -> a <> scaleAngle (-1) b)))
  where
    term = chainl1 factor (op '*' times +++ op '/' over)
    factor = skipSpaces *> ((fmap (scaleAngle (-1)) <$> (char '-' *> factor)) +++ atom)
    atom = (Just (piTimes 1) <$ (string "pi" +++ string "π"))
       +++ (Just . radians <$> decimal)
       +++ between (char '(') (tok ')') expression
    op c f = f <$ tok c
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

decimal :: ReadP Rational
decimal = do
  whole <- munch isDigit
  frac <- option "" (char '.' *> munch isDigit)
  unless (not (null (whole ++ frac))) pfail
  pure (read ('0' : whole ++ frac) % 10 ^ length frac)
