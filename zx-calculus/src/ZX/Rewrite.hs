-- | The rewrite rules. 'apply' is the only way to change a diagram, and it
-- refuses a rule whose conditions do not hold. Every rule is an exact
-- equation, scalar included.
--
-- In the equations, Z(α) is |0…0⟩⟨0…0| + exp(iα)|1…1⟩⟨1…1|, X(α) is the same
-- in the |±⟩ basis, and a Hadamard edge is the unitary Ĥ.
module ZX.Rewrite (Rewrite (..), RuleError (..), apply, validRewrites) where

import Control.Monad (unless, when)
import Data.List (nub)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as M
import ZX.Diagram.Internal
import ZX.Phase
import ZX.Scalar

data Rewrite
  = Fuse EdgeId
    -- ^ Merge two spiders of one colour along a plain edge; phases add.
  | Unfuse NodeId [EdgeId] Phase
    -- ^ Split off a spider that takes these edges and this much phase.
  | RemoveIdentity NodeId
    -- ^ Remove a phase-0 spider with two legs.
  | InsertIdentity EdgeId Colour
    -- ^ Put a phase-0 spider on an edge.
  | RemoveLoop EdgeId
    -- ^ Remove a self-loop. A Hadamard loop adds π and a factor 1/√2.
  | ColourChange NodeId
    -- ^ Swap Z and X, and toggle the Hadamard on each leg.
  | PiCopy NodeId EdgeId
    -- ^ Push a two-legged π spider along this plain edge, through a spider of
    -- the other colour. That spider's phase α becomes −α, with factor exp(iα).
  | CopyState EdgeId
    -- ^ Copy a one-legged 0 or π spider through a spider of the other colour.
    -- Here and in 'PiCopy' the π may be a measurement result aπ, if the other
    -- spider's phase is 0 or π.
  | Bialgebra EdgeId
    -- ^ Z(0) and X(0) joined by one plain edge become a complete bipartite graph.
  | Hopf EdgeId EdgeId
    -- ^ Remove two parallel plain edges between a Z and an X; factor 1/2.
  | GatherBialgebra [NodeId]
    -- ^ 'Bialgebra' in reverse: a complete bipartite graph of phase-0 Z and X
    -- spiders, each with one more leg, becomes one Z and one X.
  | GatherPi NodeId EdgeId
    -- ^ 'PiCopy' in reverse: every leg of this spider but the given one has a
    -- π spider of the other colour. Replace them with one π on the given leg.
  | GatherStates [NodeId]
    -- ^ 'CopyState' in reverse: equal one-legged 0 or π spiders become one,
    -- joined to a phase-0 spider of the other colour.
  | AddPair NodeId NodeId
    -- ^ 'Hopf' in reverse: join a Z and an X with two plain edges.
  deriving (Eq, Ord, Show)

newtype RuleError = RuleError String deriving (Eq)
instance Show RuleError where show (RuleError s) = s

type Result = Either RuleError

refuse :: String -> Result a
refuse = Left . RuleError

require :: Bool -> String -> Result ()
require ok = unless ok . refuse

getEdge :: EdgeId -> Diagram -> Result Edge
getEdge e = maybe (refuse ("there is no edge " ++ show e)) Right . M.lookup e . edgeMap

getSpider :: NodeId -> Diagram -> Result (Colour, Phase)
getSpider n d = case M.lookup n (nodeMap d) of
  Nothing           -> refuse ("there is no node " ++ show n)
  Just (Spider c p) -> Right (c, p)
  Just _            -> refuse (show n ++ " is an input or output, not a spider")

noLoops :: NodeId -> Diagram -> Result ()
noLoops n d = when (any (isLoop . snd) (incident n d)) $
  refuse (show n ++ " has a self-loop; remove it first")

plain :: EdgeId -> Edge -> Result ()
plain e x = require (edgeKind x == Plain) (show e ++ " is a Hadamard edge; this rule needs a plain one")

-- | Edges at a node, apart from the given one.
otherLegs :: NodeId -> EdgeId -> Diagram -> [(EdgeId, Edge)]
otherLegs n e d = [p | p@(e', _) <- incident n d, e' /= e]

-- | Put a new spider on the @n@ end of an edge, and drop that end from @n@.
capLeg :: NodeId -> Node -> Diagram -> (EdgeId, Edge) -> (NodeId, Diagram)
capLeg n x d (e, _) = (new, adjustEdge (moveEnd n new) e d')
  where (new, d') = addNode x d

capLegs :: NodeId -> Node -> [(EdgeId, Edge)] -> Diagram -> ([NodeId], Diagram)
capLegs n x legs d0 = foldr step ([], d0) legs
  where step leg (ns, d) = let (new, d') = capLeg n x d leg in (new : ns, d')

-- | The factor from moving a spider of phase p, which is 0 or π for every
-- outcome, through one of phase q: 1 if p is 0, and exp(iq) if p is π. When p
-- depends on a measurement this is a 'Scalar' only for q = 0 and q = π. Then
-- −q = q, so q itself does not change.
pauliFactor :: Phase -> Phase -> Result Scalar
pauliFactor p q
  | isZero p || isZero q = pure mempty
  | isPi p    = pure (phaseScalar q)
  | isPi q    = pure (phaseScalar p)
  | otherwise = refuse ("phase " ++ show p ++ " depends on a measurement, so it can only pass a spider of phase 0 or pi, not " ++ show q)

apply :: Rewrite -> Diagram -> Either RuleError Diagram
apply rule d = case rule of

  Fuse e -> do
    x@(Edge a b _) <- getEdge e d
    require (a /= b) (show e ++ " is a self-loop, not an edge between two spiders")
    (ca, pa) <- getSpider a d
    (cb, pb) <- getSpider b d
    require (ca == cb) "only spiders of the same colour fuse"
    plain e x
    let (keep, gone) = (min a b, max a b)
        d' = setNode keep (Spider ca (pa <> pb)) (deleteNode gone (deleteEdge e d))
    pure d' { edgeMap = M.map (moveEnd gone keep) (edgeMap d') }

  Unfuse n es p -> do
    (c, q) <- getSpider n d
    require (nub es == es) "an edge is listed twice"
    let legs = incident n d
    mapM_ (\e -> case lookup e legs of
             Nothing -> refuse (show e ++ " is not a leg of " ++ show n)
             Just x  -> require (not (isLoop x)) (show e ++ " is a self-loop; remove it first")) es
    let (new, d1) = addNode (Spider c p) d
        rest = q <> negatePhase p
        d2 = foldr (adjustEdge (moveEnd n new)) (setNode n (Spider c rest) d1) es
    pure (addEdge n new Plain d2)

  RemoveIdentity n -> do
    (_, p) <- getSpider n d
    require (isZero p) (show n ++ " has phase " ++ show p ++ ", not 0")
    noLoops n d
    case incident n d of
      [(e1, x1), (e2, x2)] -> pure
        . addEdge (otherEnd n x1) (otherEnd n x2) (joinKinds (edgeKind x1) (edgeKind x2))
        . deleteNode n . deleteEdge e1 $ deleteEdge e2 d
      legs -> refuse (show n ++ " has " ++ show (length legs) ++ " legs, not 2")

  InsertIdentity e c -> do
    Edge a b k <- getEdge e d
    let (new, d') = addNode (Spider c zeroPhase) (deleteEdge e d)
    pure (addEdge new b k (addEdge a new Plain d'))

  RemoveLoop e -> do
    x <- getEdge e d
    require (isLoop x) (show e ++ " is not a self-loop")
    let n = edgeFrom x
    (c, p) <- getSpider n d
    pure $ case edgeKind x of
      Plain    -> deleteEdge e d
      Hadamard -> multiply (sqrt2Pow (-1)) (setNode n (Spider c (p <> piPhase)) (deleteEdge e d))

  ColourChange n -> do
    (c, p) <- getSpider n d
    -- A self-loop is toggled at both ends, so it does not change.
    let toggle x = x { edgeKind = joinKinds Hadamard (edgeKind x) }
        legs = [e | (e, x) <- incident n d, not (isLoop x)]
    pure (foldr (adjustEdge toggle) (setNode n (Spider (opposite c) p) d) legs)

  PiCopy n e -> do
    x <- getEdge e d
    (c, p) <- getSpider n d
    require (isPauli p && not (isZero p)) (show n ++ " has phase " ++ show p ++ ", not pi")
    noLoops n d
    require (edgeFrom x == n || edgeTo x == n) (show e ++ " is not a leg of " ++ show n)
    plain e x
    let m = otherEnd n x
    (cm, pm) <- getSpider m d
    require (cm /= c) "the pi spider must meet a spider of the other colour"
    noLoops m d
    factor <- pauliFactor p pm
    back <- case otherLegs n e d of
      [(e', x')] -> do
        require (otherEnd n x' /= m) "both legs of the pi spider go to the same spider"
        pure e'
      _ -> refuse (show n ++ " must have exactly 2 legs")
    let (new, d1) = capLegs m (Spider c p) (otherLegs m e d) d
        d2 = foldr (\a -> addEdge m a Plain) d1 new
    pure . multiply factor . setNode m (Spider cm (if isPi p then negatePhase pm else pm))
         . deleteNode n . adjustEdge (moveEnd n m) back $ deleteEdge e d2

  CopyState e -> do
    x@(Edge a b _) <- getEdge e d
    plain e x
    require (a /= b) (show e ++ " is a self-loop")
    (ca, pa) <- getSpider a d
    (cb, pb) <- getSpider b d
    require (ca /= cb) "the two spiders must have different colours"
    let isState n p = degree n d == 1 && isPauli p
        copy n c p m q = do
          noLoops m d
          factor <- pauliFactor p q
          let legs = otherLegs m e d
              (_, d') = capLegs m (Spider c p) legs d
          pure . multiply (sqrt2Pow (1 - length legs))
               . multiply factor
               . deleteNode n . deleteNode m $ deleteEdge e d'
    if isState a pa then copy a ca pa b pb
      else if isState b pb then copy b cb pb a pa
      else refuse "one end must be a one-legged spider with phase 0 or pi"

  Bialgebra e -> do
    x@(Edge a b _) <- getEdge e d
    plain e x
    require (a /= b) (show e ++ " is a self-loop")
    (ca, pa) <- getSpider a d
    (cb, pb) <- getSpider b d
    require (ca /= cb) "the two spiders must have different colours"
    require (isZero pa && isZero pb) "both spiders must have phase 0"
    noLoops a d
    noLoops b d
    let legsA = otherLegs a e d
        legsB = otherLegs b e d
    require (all ((/= b) . otherEnd a . snd) legsA) "the spiders must share exactly one edge"
    let (newA, d1) = capLegs a (Spider cb zeroPhase) legsA d
        (newB, d2) = capLegs b (Spider ca zeroPhase) legsB d1
        d3 = foldr (\(p, q) -> addEdge p q Plain) d2 [(p, q) | p <- newA, q <- newB]
    pure . multiply (sqrt2Pow ((length legsA - 1) * (length legsB - 1)))
         . deleteNode a . deleteNode b $ deleteEdge e d3

  Hopf e f -> do
    x@(Edge a b _) <- getEdge e d
    y@(Edge a' b' _) <- getEdge f d
    require (e /= f) "the two edges must be different"
    require ((a, b) == (a', b') || (a, b) == (b', a')) "the two edges must be parallel"
    plain e x
    plain f y
    (ca, _) <- getSpider a d
    (cb, _) <- getSpider b d
    require (ca /= cb) "the two spiders must have different colours"
    pure (multiply (sqrt2Pow (-2)) (deleteEdge e (deleteEdge f d)))

  GatherBialgebra ns -> do
    require (nub ns == ns) "a spider is listed twice"
    found <- mapM (`getSpider` d) ns
    require (all (isZero . snd) found) "every spider must have phase 0"
    mapM_ (`noLoops` d) ns
    let zs = [n | (n, (Z, _)) <- zip ns found]
        xs = [n | (n, (X, _)) <- zip ns found]
    require (not (null zs) && not (null xs)) "the group needs both Z and X spiders"
    let inside = [(e, x) | (e, x) <- M.toList (edgeMap d), edgeFrom x `elem` ns, edgeTo x `elem` ns]
        joins z x = [k | (_, Edge a b k) <- inside, (a, b) `elem` [(z, x), (x, z)]]
    require (all (== [Plain]) [joins z x | z <- zs, x <- xs])
      "every Z must be joined to every X by one plain edge"
    require (length inside == length zs * length xs) "two spiders of one colour are joined"
    let outer n = [e | (e, _) <- incident n d, e `notElem` map fst inside]
    outers <- mapM (\n -> case outer n of
      [e] -> pure (n, e)
      es  -> refuse (show n ++ " has " ++ show (length es) ++ " legs out of the group, not 1")) ns
    let (z, d1) = addNode (Spider Z zeroPhase) d
        (x, d2) = addNode (Spider X zeroPhase) d1
        -- The X spiders came from legs of the Z, and the other way round.
        move (n, e) = adjustEdge (moveEnd n (if n `elem` xs then z else x)) e
        d3 = foldr move d2 outers
        d4 = foldr deleteNode (foldr (deleteEdge . fst) d3 inside) ns
    pure . multiply (sqrt2Pow (negate ((length zs - 1) * (length xs - 1)))) $ addEdge z x Plain d4

  GatherPi m e -> do
    (c, p) <- getSpider m d
    noLoops m d
    require (e `elem` map fst (incident m d)) (show e ++ " is not a leg of " ++ show m)
    let legs = otherLegs m e d
    found <- mapM (\(f, x) -> do
      let n = otherEnd m x
      plain f x
      (c', q) <- getSpider n d
      require (c' /= c && isPauli q && not (isZero q)) (show n ++ " is not a pi spider of the other colour")
      case otherLegs n f d of
        [(g, y)] | otherEnd n y /= m -> pure ((n, f, g), q)
        _ -> refuse (show n ++ " must have one leg to " ++ show m ++ " and one leg elsewhere")) legs
    require (length (nub (map snd found)) <= 1) "the pi spiders must all have the same phase"
    let pis = map fst found
        q = case found of { ((_, a) : _) -> a; [] -> piPhase }
        names = [n | (n, _, _) <- pis]
    factor <- pauliFactor q p
    require (all (\(_, _, g) -> all (`notElem` names) [otherEnd n y | (n, _, _) <- pis, (g', y) <- incident n d, g' == g]) pis)
      "two of the pi spiders are joined to each other"
    let strip (n, f, g) = deleteNode n . adjustEdge (moveEnd n m) g . deleteEdge f
        d1 = foldr strip d pis
        (new, d2) = addNode (Spider (opposite c) q) d1
    pure . multiply factor . addEdge m new Plain . setNode m (Spider c (if isPi q then negatePhase p else p))
         $ adjustEdge (moveEnd m new) e d2

  GatherStates ns -> do
    require (not (null ns) && nub ns == ns) "give each spider once"
    found <- mapM (`getSpider` d) ns
    require (length (nub found) == 1) "the spiders must have the same colour and phase"
    let (c, p) = case found of { (f : _) -> f; [] -> (Z, zeroPhase) }
    require (isPauli p) "the phase must be 0 or pi"
    legs <- mapM (\n -> case incident n d of
      [(e, x)] | not (isLoop x), otherEnd n x `notElem` ns -> pure (n, e)
      _ -> refuse (show n ++ " must have one leg, to outside the group")) ns
    let (m, d1) = addNode (Spider (opposite c) zeroPhase) d
        (s, d2) = addNode (Spider c p) d1
        d3 = foldr (\(n, e) -> deleteNode n . adjustEdge (moveEnd n m) e) d2 legs
    pure . multiply (sqrt2Pow (length ns - 1)) $ addEdge s m Plain d3

  AddPair a b -> do
    (ca, _) <- getSpider a d
    (cb, _) <- getSpider b d
    require (ca /= cb) "the two spiders must have different colours"
    pure . multiply (sqrt2Pow 2) . addEdge a b Plain $ addEdge a b Plain d

-- | Every rule that applies now, except those that fit almost anywhere
-- ('InsertIdentity', 'Unfuse', 'AddPair') and the other reverse rules, which
-- need a group to be picked out. "ZX.Interact" offers those.
validRewrites :: Diagram -> [Rewrite]
validRewrites d = filter ok candidates
  where
    ok r = isJust (either (const Nothing) Just (apply r d))
    es = M.keys (edgeMap d)
    spiders = [n | (n, Spider _ _) <- M.toList (nodeMap d)]
    candidates = concat
      [ map Fuse es, map RemoveLoop es, map RemoveIdentity spiders
      , [Hopf e f | (e, x) <- M.toList (edgeMap d), (f, y) <- incident (edgeFrom x) d
                  , e < f, otherEnd (edgeFrom x) y == edgeTo x]
      , map CopyState es
      , [PiCopy n e | n <- spiders, (e, _) <- incident n d]
      , map Bialgebra es, map ColourChange spiders ]
