-- | Read circuits from text: a short form for typing, and the matching part
-- of OpenQASM 2.
--
-- > h 0; cx 0 1; rz(pi/4) 1
-- > qreg q[2]; h q[0]; cx q[0],q[1];
--
-- > init 1 |+>; measure 0 -> a; x 1 if a
--
-- Statements end with a semicolon or a new line. Comments start with @//@ or
-- @#@. Use @qubits 3@ or @qreg q[3]@ before the gates to fix the number of
-- qubits; otherwise it is the highest one used, plus one.
module ZX.Circuit.Parser
  ( parseCircuit, renderCircuit
  , Register, noRegister, circuitBy, separator, lineEnd
  ) where

import Control.Monad (when)
import Data.List (intercalate, nub)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Text.Parsec
import ZX.Circuit
import ZX.Parse
import ZX.Phase

parseCircuit :: String -> Either String Circuit
parseCircuit = runParse (circuitBy separator <* eof) noRegister

-- | What the text has declared: a register name, if any, and the qubit count.
type Register = Maybe (Maybe String, Int)

noRegister :: Register
noRegister = Nothing

-- | Between statements.
separator :: Parser u ()
separator = semicolon <|> lineEnd

semicolon :: Parser u ()
semicolon = () <$ symbol ';'

-- | A new line, with the comment before it if there is one.
lineEnd :: Parser u ()
lineEnd = comment <|> (() <$ (newline *> blanks))

-- | A circuit whose statements are split by the given parser.
circuitBy :: Parser Register () -> Parser Register Circuit
circuitBy split = do
  putState noRegister
  skipMany split
  gs <- catMaybes <$> sepEndBy (statement <* end) (skipMany1 split)
  declared <- getState
  let used = 1 + maximum (-1 : concatMap gateQubits gs)
  pure (Circuit (maybe used snd declared) gs)
  where end = lookAhead (separator <|> eof) <?> "end of statement"

-- | 'Nothing' for a statement that is not a gate.
statement :: Parser Register (Maybe Gate)
statement = do
  name <- word <?> "gate"
  case name of
    "openqasm" -> Nothing <$ skipMany (noneOf ";\n")
    "include"  -> Nothing <$ skipMany (noneOf ";\n")
    "barrier"  -> Nothing <$ skipMany (noneOf ";\n")
    "qubits"   -> Nothing <$ (natural >>= declare Nothing)
    "qreg"     -> Nothing <$ (do r <- identifier; n <- brackets natural; declare (Just r) n)
    _ -> case M.lookup name gateParsers of
      Nothing -> unexpected ("gate \"" ++ name ++ "\"")
      Just p  -> do
        g <- p
        let qs = gateQubits g
        when (nub qs /= qs) $ fail (name ++ " uses a qubit twice")
        Just <$> (keyword "if" *> (bit >>= conditional g) <|> pure g)
  where
    keyword k = try (word >>= \w -> if w == k then pure () else parserZero) <?> ""
    conditional g b = case g of
      PauliX q -> pure (IfX b q)
      PauliZ q -> pure (IfZ b q)
      _        -> fail "only x and z can depend on a measurement"
    declare r n = do
      old <- getState
      when (old /= Nothing) $ fail "the number of qubits is already set"
      putState (Just (r, n))

gateParsers :: M.Map String (Parser Register Gate)
gateParsers = M.fromList
  [ ("h", one H), ("x", one PauliX), ("y", one PauliY), ("z", one PauliZ)
  , ("s", one (turn (1 / 2))), ("sdg", one (turn (-1 / 2)))
  , ("t", one (turn (1 / 4))), ("tdg", one (turn (-1 / 4)))
  , ("p", rotation P), ("u1", rotation P), ("rz", rotation Rz), ("rx", rotation Rx)
  , ("cx", two CX), ("cnot", two CX), ("cz", two CZ), ("swap", two Swap)
  , ("ccx", three CCX), ("toffoli", three CCX)
  , ("init", flip Init <$> qubit <*> option Zero (between (char '|') (symbol '>') ket))
  , ("project", flip Project <$> qubit <*> between (char '<') (symbol '|') ket)
  , ("measure", measure ZBasis), ("measurex", measure XBasis) ]
  where
    turn = P . piTimes
    ket = choice [k <$ char c | (k, c) <- kets] <?> "0, 1, + or -"
    measure b = Measure b <$> qubit <*> (try (string "->") *> blanks *> bit <?> "\"-> a\", to name the result")
    one f = f <$> qubit
    two f = f <$> qubit <*> next
    three f = f <$> qubit <*> next <*> next
    next = optional (symbol ',') *> qubit
    rotation f = f <$> parens angle <*> qubit

kets :: [(Ket, Char)]
kets = [(Zero, '0'), (One, '1'), (Plus, '+'), (Minus, '-')]

-- | @0@, or @q[0]@ when the register @q@ is declared.
qubit :: Parser Register Int
qubit = (do
  declared <- getState
  q <- natural <|> do
    r <- identifier
    when (Just (Just r) /= fmap fst declared) $
      fail ("unknown register \"" ++ r ++ "\"; declare it with qreg")
    brackets natural
  case declared of
    Just (_, n) | q >= n -> fail ("there is no qubit " ++ show q ++ "; the circuit has " ++ show n)
    _ -> pure q) <?> "qubit"

-- | One line in the short form, which 'parseCircuit' reads back unchanged.
renderCircuit :: Circuit -> String
renderCircuit (Circuit n gs) = intercalate "; " (("qubits " ++ show n) : map one gs)
  where
    one g = unwords (name g : map show (gateQubits g)) ++ after g
    after g = case g of
      Init k _      -> " |" ++ ket k ++ ">"
      Project k _   -> " <" ++ ket k ++ "|"
      Measure _ _ b -> " -> " ++ show b
      IfX b _       -> " if " ++ show b
      IfZ b _       -> " if " ++ show b
      _             -> ""
    ket k = [c | (k', c) <- kets, k' == k]
    name g = case g of
      H _ -> "h"; PauliX _ -> "x"; PauliY _ -> "y"; PauliZ _ -> "z"
      P t _ -> "p(" ++ showAngle t ++ ")"
      Rz t _ -> "rz(" ++ showAngle t ++ ")"
      Rx t _ -> "rx(" ++ showAngle t ++ ")"
      CX _ _ -> "cx"; CZ _ _ -> "cz"; Swap _ _ -> "swap"; CCX {} -> "ccx"
      Init _ _ -> "init"; Project _ _ -> "project"
      Measure ZBasis _ _ -> "measure"; Measure XBasis _ _ -> "measurex"
      IfX _ _ -> "x"; IfZ _ _ -> "z"
