-- | A derivation in progress: a circuit, its diagram, and the rewrites done
-- so far. The REPL uses it, and any other interface can.
module ZX.Session
  ( Session, start, circuit, current, places, tidy, moveNode, spaceOut
  , rewrite, rewriteAll, undo, redo, history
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
import ZX.Layout.Circuit
import ZX.Parse
import ZX.Rewrite
import ZX.Rewrite.Text

data Stage = Stage { stageDiagram :: Diagram, stagePlaces :: Layout }

data Session = Session
  { circuit :: Circuit
  , now     :: Stage
  , past    :: [([Rewrite], Stage)]   -- ^ each step with the stage before it, newest first
  , future  :: [([Rewrite], Stage)]   -- ^ undone steps with the stage after them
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

-- | Lay the current diagram out as a circuit.
tidy :: Session -> Session
tidy s = s { now = (now s) { stagePlaces = circuitLayout (places s) (current s) } }

-- | Change where a node is drawn. The diagram stays the same, so this is not
-- a step in the history.
moveNode :: NodeId -> Point -> Session -> Session
moveNode n p s = s { now = (now s) { stagePlaces = M.adjust (const p) n (places s) } }

-- | Push apart nodes that cover each other.
spaceOut :: Session -> Session
spaceOut s = s { now = (now s) { stagePlaces = makeRoom (places s) } }

rewrite :: Rewrite -> Session -> Either RuleError Session
rewrite r = rewriteAll [r]

-- | Several rewrites as one step of the history. All of them happen, or none.
rewriteAll :: [Rewrite] -> Session -> Either RuleError Session
rewriteAll rs s = do
  after <- foldM one (now s) rs
  pure s { now = after, past = (rs, now s) : past s, future = [] }
  where one (Stage d ps) r = (\d' -> Stage d' (relayout ps d')) <$> apply r d

undo, redo :: Session -> Maybe Session
undo s = case past s of
  []               -> Nothing
  (r, before) : ps -> Just s { now = before, past = ps, future = (r, now s) : future s }
redo s = case future s of
  []              -> Nothing
  (r, after) : fs -> Just s { now = after, past = (r, now s) : past s, future = fs }

-- | Oldest first.
history :: Session -> [[Rewrite]]
history = reverse . map fst . past

-- | The derivation as text: the circuit, then one step per line.
render :: Session -> String
render s = unlines ("# ZX derivation" : ("circuit " ++ renderCircuit (circuit s)) : map renderStep (history s))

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
      (,) c <$> sepEndBy ((,) <$> (sourceLine <$> getPosition) <*> rulesP) (skipMany1 lineEnd)
    step s (l, r) = either (\e -> Left ("line " ++ show l ++ ": " ++ renderStep r
                                       ++ " is not valid: " ++ show e)) Right (rewriteAll r s)
