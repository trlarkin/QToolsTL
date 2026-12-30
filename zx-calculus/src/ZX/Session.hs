-- | A derivation in progress: a circuit, its diagram, and the rewrites done
-- so far. The REPL uses it, and any other interface can.
module ZX.Session
  ( Session, start, circuit, current, places, tidy
  , rewrite, undo, redo, history
  , render, parse
  ) where

import Control.Monad (foldM)
import qualified Data.Map.Strict as M
import Text.Parsec hiding (parse)
import ZX.Circuit
import ZX.Circuit.Convert (fromCircuitPlaced)
import ZX.Circuit.Parser
import ZX.Diagram
import ZX.Layout
import ZX.Parse
import ZX.Rewrite
import ZX.Rewrite.Text

data Stage = Stage { stageDiagram :: Diagram, stagePlaces :: Layout }

data Session = Session
  { circuit :: Circuit
  , now     :: Stage
  , past    :: [(Rewrite, Stage)]   -- ^ each rewrite with the stage before it, newest first
  , future  :: [(Rewrite, Stage)]   -- ^ undone rewrites with the stage after them
  }

start :: Circuit -> Either String Session
start c = do
  (d, ps) <- fromCircuitPlaced c
  pure (Session c (Stage d ps) [] [])

current :: Session -> Diagram
current = stageDiagram . now

-- | Where to draw the current diagram.
places :: Session -> Layout
places = stagePlaces . now

-- | Lay the current diagram out afresh.
tidy :: Session -> Session
tidy s = s { now = (now s) { stagePlaces = layout (current s) } }

rewrite :: Rewrite -> Session -> Either RuleError Session
rewrite r s = do
  d <- apply r (current s)
  pure s { now = Stage d (relayout (places s) d), past = (r, now s) : past s, future = [] }

undo, redo :: Session -> Maybe Session
undo s = case past s of
  []               -> Nothing
  (r, before) : ps -> Just s { now = before, past = ps, future = (r, now s) : future s }
redo s = case future s of
  []              -> Nothing
  (r, after) : fs -> Just s { now = after, past = (r, now s) : past s, future = fs }

-- | Oldest first.
history :: Session -> [Rewrite]
history = reverse . map fst . past

-- | The derivation as text: the circuit, then one rewrite per line.
render :: Session -> String
render s = unlines ("# ZX derivation" : ("circuit " ++ renderCircuit (circuit s)) : map renderRewrite (history s))

-- | Read a derivation, applying every step again, or read a plain circuit.
-- A step that is not valid is an error, so an edited file cannot cheat.
parse :: String -> Either String Session
parse src = do
  (c, steps) <- runParse (skipMany lineEnd *> (derivation <|> plainCircuit) <* eof) noRegister src
  s <- start c
  foldM step s steps
  where
    plainCircuit = (\c -> (c, [])) <$> circuitBy separator
    derivation = do
      _ <- try (word >>= \w -> if w == "circuit" then pure () else parserZero)
      c <- circuitBy (() <$ symbol ';')
      skipMany lineEnd
      (,) c <$> sepEndBy ((,) <$> (sourceLine <$> getPosition) <*> rule) (skipMany1 lineEnd)
    rule = do
      name <- word <?> "rule"
      M.findWithDefault (unexpected ("rule \"" ++ name ++ "\"")) name ruleParsers
    step s (l, r) = either (\e -> Left ("line " ++ show l ++ ": " ++ renderRewrite r
                                       ++ " is not valid: " ++ show e)) Right (rewrite r s)
