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
  | Bialgebra EdgeId
    -- ^ Z(0) and X(0) joined by one plain edge become a complete bipartite graph.
  | Hopf EdgeId EdgeId
    -- ^ Remove two parallel plain edges between a Z and an X; factor 1/2.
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
        rest = phase (phaseAngle q <> scaleAngle (-1) (phaseAngle p))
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
    require (isPi p) (show n ++ " has phase " ++ show p ++ ", not pi")
    noLoops n d
    require (edgeFrom x == n || edgeTo x == n) (show e ++ " is not a leg of " ++ show n)
    plain e x
    let m = otherEnd n x
    (cm, pm) <- getSpider m d
    require (cm /= c) "the pi spider must meet a spider of the other colour"
    noLoops m d
    back <- case otherLegs n e d of
      [(e', x')] -> do
        require (otherEnd n x' /= m) "both legs of the pi spider go to the same spider"
        pure e'
      _ -> refuse (show n ++ " must have exactly 2 legs")
    let negated = phase (scaleAngle (-1) (phaseAngle pm))
        (new, d1) = capLegs m (Spider c piPhase) (otherLegs m e d) d
        d2 = foldr (\a -> addEdge m a Plain) d1 new
    pure . multiply (phaseScalar pm) . setNode m (Spider cm negated)
         . deleteNode n . adjustEdge (moveEnd n m) back $ deleteEdge e d2

  CopyState e -> do
    x@(Edge a b _) <- getEdge e d
    plain e x
    require (a /= b) (show e ++ " is a self-loop")
    (ca, pa) <- getSpider a d
    (cb, pb) <- getSpider b d
    require (ca /= cb) "the two spiders must have different colours"
    let isState n p = degree n d == 1 && (isZero p || isPi p)
        copy n c p m q = do
          noLoops m d
          let legs = otherLegs m e d
              (_, d') = capLegs m (Spider c p) legs d
          pure . multiply (sqrt2Pow (1 - length legs))
               . multiply (if isPi p then phaseScalar q else mempty)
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

-- | Every rule that applies now, except 'InsertIdentity' (it fits every edge)
-- and 'Unfuse' (any split and any phase will do).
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
