-- | Actions made of base rules. An action never edits a diagram itself:
-- 'derive' only names the rules from "ZX.Rules" that do the work, in order. So
-- a mistake here can make an action fail, but it cannot make a diagram wrong.
module ZX.Actions (Action (..), derive) where

import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict hiding (state)
import Data.List (nub)
import ZX.Diagram
import ZX.Phase
import ZX.Rules

data Action
  = Hopf EdgeId EdgeId
    -- ^ Remove two parallel plain edges between a Z and an X; factor 1/2.
  | AddPair NodeId NodeId
    -- ^ 'Hopf' in reverse: join a Z and an X with two plain edges.
  | RemoveLoop EdgeId
    -- ^ Remove a self-loop. A Hadamard loop adds π and a factor 1/√2.
  | CopyState EdgeId
    -- ^ Copy a one-legged 0 or π spider through a spider of the other colour.
    -- The π may be a measurement result aπ, if the other phase is 0 or π.
  | GatherStates [NodeId]
    -- ^ 'CopyState' in reverse: equal one-legged 0 or π spiders become one,
    -- joined to a phase-0 spider of the other colour.
  | SwapState NodeId
    -- ^ A one-legged ±π\/2 spider becomes a ∓π\/2 spider of the other colour,
    -- with factor exp(±iπ\/4).
  deriving (Eq, Ord, Show)

-- | The base rules that carry out an action on this diagram.
derive :: Action -> Diagram -> Either RuleError [Rule]
derive action d = reverse . snd <$> execStateT (perform action) (d, [])

-- | The diagram so far, and the rules used, newest first.
type Plan = StateT (Diagram, [Rule]) (Either RuleError)

perform :: Action -> Plan ()
perform action = case action of

  -- Turn the pair of edges into the square of a bialgebra, by putting an X and
  -- a Z on one of them. The square's two spare legs are phase-0 states. After
  -- the bialgebra in reverse, these copy through and cut the last edge.
  Hopf e f -> do
    Edge a b k <- edge e
    Edge a' b' k' <- edge f
    require (e /= f) "the two edges must be different"
    require ((a, b) == (a', b') || (a, b) == (b', a')) "the two edges must be parallel"
    require (k == Plain && k' == Plain) "both edges must be plain"
    (ca, _) <- spider a
    (cb, _) <- spider b
    require (ca /= cb) "the two spiders must have different colours"
    (a1, legA) <- split a [e, f] zeroPhase
    (b1, legB) <- split b [e, f] zeroPhase
    x <- one =<< creating (InsertIdentity f cb)
    z <- one =<< creating . (`InsertIdentity` ca) =<< between x b1
    (_, legX) <- split x [] zeroPhase
    (_, legZ) <- split z [] zeroPhase
    hubs <- creating (GatherBialgebra [a1, z, x, b1])
    link <- case hubs of
      [p, q] -> between p q
      _      -> stop "the bialgebra did not give two spiders"
    mapM_ (step . CopyZero) [legZ, legX, link]
    mapM_ (step . Fuse) [legA, legB]

  -- The same steps backwards.
  AddPair a b -> do
    (ca, _) <- spider a
    (cb, _) <- spider b
    require (ca /= cb) "the two spiders must have different colours"
    (endA, legA) <- split a [] zeroPhase
    (endB, legB) <- split b [] zeroPhase
    (stateZ, hubX) <- gather [endA] zeroPhase
    (end, link) <- split hubX [] zeroPhase
    (stateX, _) <- gather [endB, end] zeroPhase
    legZ <- leg stateZ
    legX <- leg stateX
    step (Bialgebra link)
    mapM_ (step . Fuse) [legA, legB]
    mapM_ (\l -> fuse l >>= step . RemoveIdentity) [legZ, legX]

  -- Put a spider of the other colour on the loop, or let the Euler rule do it.
  -- Then the loop is a pair of parallel edges.
  RemoveLoop e -> do
    Edge n n' k <- edge e
    require (n == n') (show e ++ " is not a self-loop")
    (c, _) <- spider n
    other <- case k of
      Plain -> one =<< creating (InsertIdentity e (opposite c))
      Hadamard -> do
        new <- creating (Euler e c)
        colours <- mapM (fmap fst . spider) new
        mapM_ (\m -> between n m >>= step . Fuse) [m | (m, c') <- zip new colours, c' == c]
        one [m | (m, c') <- zip new colours, c' /= c]
    pair <- joining n other
    case pair of
      [f, g] -> perform (Hopf f g)
      _      -> stop "the loop did not give two edges"
    step (RemoveScalar other)

  -- Split a π state into a 0 state and a π. Push the π through, copy the 0
  -- state, and fuse them again on every leg.
  CopyState e -> do
    Edge a b k <- edge e
    require (k == Plain) (show e ++ " is a Hadamard edge; this needs a plain one")
    require (a /= b) (show e ++ " is a self-loop")
    (ca, pa) <- spider a
    (cb, pb) <- spider b
    require (ca /= cb) "the two spiders must have different colours"
    legsA <- look (degree a)
    legsB <- look (degree b)
    let candidates = [(n, p) | (n, p, legs) <- [(a, pa, legsA), (b, pb, legsB)], legs == 1, isPauli p]
    case candidates of
      [] -> stop "one end must be a one-legged spider with phase 0 or pi"
      _ | any (isZero . snd) candidates -> step (CopyZero e)
      ((n, p) : _) -> do
        (flipper, link) <- split n [e] p
        let m = if n == a then b else a
        flippers <- creating (PiCopy flipper e)
        legs <- mapM (between m) flippers
        step (CopyZero link)
        mapM_ (step . Fuse) legs

  GatherStates ns -> do
    require (not (null ns) && nub ns == ns) "give each spider once"
    found <- mapM spider ns
    p <- case nub found of
      [(_, p)] -> pure p
      _        -> stop "the spiders must have the same colour and phase"
    require (isPauli p) "the phase must be 0 or pi"
    if isZero p then step (GatherZeros ns zeroPhase) else do
      mapM_ (\n -> leg n >>= \e -> split n [e] p) ns
      (state, hub) <- gather ns zeroPhase
      e <- leg state
      step (GatherPi hub e)
      step (Fuse e)

  -- Change the colour, which leaves a Hadamard edge, and open that edge up with
  -- the Euler rule. Two of its three spiders are then absorbed.
  SwapState n -> do
    (c, p) <- spider n
    e <- leg n
    Edge _ _ k <- edge e
    require (k == Plain) (show e ++ " is a Hadamard edge; change the colour of " ++ show n ++ " instead")
    let quarter = phase (piTimes (1 / 2))
    case () of
      _ | p == negatePhase quarter -> do
            step (ColourChange n)
            step (Euler e (opposite c))
            zero <- leg n >>= fuse
            inner <- leg zero
            Edge s t _ <- edge inner
            outer <- one =<< look (\d -> [f | (f, _) <- incident (if s == zero then t else s) d, f /= inner])
            step (CopyZero inner)
            step (Fuse outer)
        | p == quarter -> do
            _ <- split n [e] quarter
            (state, middle) <- gather [n] quarter
            link <- leg state
            _ <- split state [link] quarter
            step (GatherEuler middle)
            step (ColourChange state)
        | otherwise -> stop (show n ++ " has phase " ++ show p ++ ", not pi/2 or -pi/2")

-- Helpers -----------------------------------------------------------------------

stop :: String -> Plan a
stop = lift . Left . RuleError

require :: Bool -> String -> Plan ()
require ok = unless ok . stop

look :: (Diagram -> a) -> Plan a
look f = gets (f . fst)

step :: Rule -> Plan ()
step r = do
  (d, rs) <- get
  d' <- lift (applyRule r d)
  put (d', r : rs)

-- | Apply a rule and give the nodes it adds, oldest first.
creating :: Rule -> Plan [NodeId]
creating r = do
  before <- look nextNodeId
  step r
  look (filter (>= before) . map fst . nodes)

one :: [a] -> Plan a
one xs = case xs of
  [x] -> pure x
  _   -> stop ("expected one spider or edge here, not " ++ show (length xs))

edge :: EdgeId -> Plan Edge
edge e = look (lookupEdge e) >>= maybe (stop ("there is no edge " ++ show e)) pure

spider :: NodeId -> Plan (Colour, Phase)
spider n = look (lookupNode n) >>= \x -> case x of
  Just (Spider c p) -> pure (c, p)
  Nothing           -> stop ("there is no node " ++ show n)
  _                 -> stop (show n ++ " is an input or output, not a spider")

joining :: NodeId -> NodeId -> Plan [EdgeId]
joining a b = look (\d -> [e | (e, Edge s t _) <- incident a d, (s, t) `elem` [(a, b), (b, a)]])

between :: NodeId -> NodeId -> Plan EdgeId
between a b = joining a b >>= one

-- | The only leg of a spider.
leg :: NodeId -> Plan EdgeId
leg n = look (incident n) >>= \legs -> case legs of
  [(e, Edge a b _)] | a /= b -> pure e
  _ -> stop (show n ++ " must have exactly one leg")

-- | Unfuse, giving the new spider and the edge to it.
split :: NodeId -> [EdgeId] -> Phase -> Plan (NodeId, EdgeId)
split n es p = do
  new <- one =<< creating (Unfuse n es p)
  (,) new <$> between n new

-- | Fuse, giving the spider that is left.
fuse :: EdgeId -> Plan NodeId
fuse e = do
  Edge a b _ <- edge e
  min a b <$ step (Fuse e)

-- | Gather zeros, giving the new state and the spider it is joined to.
gather :: [NodeId] -> Phase -> Plan (NodeId, NodeId)
gather ns p = creating (GatherZeros ns p) >>= \new -> case new of
  [hub, state] -> pure (state, hub)
  _            -> stop "gathering did not give two spiders"
