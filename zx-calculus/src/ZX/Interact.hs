-- | What sliding, passing through and circling mean, without any display code.
-- Points are in layout units.
module ZX.Interact
  ( Selection (..), movesAt
  , Slide (..), Effect (..), slide, preview
  , groupMoves, inside
  , nodeAt, edgeAt
  ) where

import Data.List (nub, partition, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import ZX.Diagram
import ZX.Layout
import ZX.Phase
import ZX.Rewrite
import ZX.Rewrite.Text (sentence, touched)
import ZX.Session (Session, moveNode, rewriteAll)

data Selection = OnNode NodeId | OnEdge EdgeId deriving (Eq, Show)

-- | The rules that apply to a node or an edge.
movesAt :: Diagram -> Selection -> [Rewrite]
movesAt d s = case s of
  OnNode n -> filter ((n `elem`) . touched d) (validRewrites d)
  OnEdge e -> filter ((e `elem`) . edgesOf) (validRewrites d)
              ++ [InsertIdentity e c | Just _ <- [lookupEdge e d], c <- [Z, X]]
  where
    edgesOf r = case r of
      Fuse e -> [e]; RemoveLoop e -> [e]; CopyState e -> [e]; Bialgebra e -> [e]
      PiCopy _ e -> [e]; Hopf e f -> [e, f]
      _ -> []

-- Sliding ---------------------------------------------------------------------

-- | A spider being dragged along the lines it lies on.
data Slide = Slide { spot :: Point, effect :: Effect } deriving (Eq, Show)

data Effect
  = Rest                -- ^ only its place on the line changes
  | Stuck String        -- ^ something is in the way, and why no rule helps
  | Change String [Rewrite] [(NodeId, Point)]
    -- ^ what happens, the rules that do it, and where to put nodes afterwards
  deriving (Eq, Show)

-- | Where a held node goes when the pointer is at a point. The node stays on
-- its edges. Past the middle of a Hadamard edge a two-legged spider changes
-- colour, on top of a neighbour it fuses, and beyond one it passes through.
slide :: Diagram -> Layout -> NodeId -> Point -> Slide
slide d ps n p = case nearest of
  _ | not (isSpider n) -> Slide start (Stuck "inputs and outputs do not slide")
  Nothing -> Slide start (Stuck (show n ++ " has no edge to slide along"))
  Just (_, OnLine e m t q)
    | apart q start < 0.06 -> Slide start Rest
    | apart q (at m) < 0.28 -> onTop e m
    | crosses e t, Right (pre, _) <- unhadamard e -> Slide q (Change ("change the colour of " ++ show n) pre [(n, q)])
    | otherwise -> Slide q Rest
  Just (_, Beyond e m f q) -> through e m f q
  where
    isSpider v = case lookupNode v d of { Just (Spider _ _) -> True; _ -> False }
    at v = M.findWithDefault (0, 0) v ps
    start = at n
    bend = bends ps d
    legs v = [(e, x) | (e, x) <- incident v d, edgeFrom x /= edgeTo x]
    far v x = if edgeFrom x == v then edgeTo x else edgeFrom x

    -- Points along an edge, walking away from a node.
    path v (e, x) = [(i / 40, q) | (i, q) <- zip [0 .. 40 :: Double] (if edgeFrom x == v then line else reverse line)]
      where line = curvePoints ps bend 40 (e, x)

    nearest = listToMaybe (sortOn fst (concatMap onEdge (legs n)))
    onEdge (e, x) =
      let m = far n x
          own = [(apart p q, OnLine e m t q) | (t, q) <- path n (e, x)]
          onward = [ (apart p q + 0.04, Beyond e m (Just f) q)
                   | (f, y) <- legs m, f /= e, far m y /= n, (t, q) <- path m (f, y), t > 0, apart q (at m) > 0.3 ]
          -- Straight on, for a neighbour with nowhere else to go.
          (dx, dy) = at m `minus` start
          len = max 0.01 (apart (at m) start)
          ahead = [ (apart p q + 0.05, Beyond e m Nothing q)
                  | null onward, k <- [0.35, 0.4 .. 1], let q = at m `plus` (k * dx / len, k * dy / len) ]
      in own ++ onward ++ ahead

    crosses e t = t > 0.5 && maybe False ((== Hadamard) . edgeKind) (lookupEdge e d)

    -- A two-legged spider can carry a Hadamard on its edge to its other side.
    unhadamard e = case lookupEdge e d of
      Just x | edgeKind x == Hadamard, length (legs n) == 2, degree n d == 2
        -> either (Left . show) (\d' -> Right ([ColourChange n], d')) (apply (ColourChange n) d)
      _ -> Right ([], d)

    before m = let (x1, y1) = at m
                   k = 0.36 / max 0.36 (apart start (at m))
               in (x1 + k * (fst start - x1), y1 + k * (snd start - y1))
    stuck m why = Slide (before m) (Stuck why)

    onTop _ m | not (isSpider m) = stuck m (show m ++ " is the end of the wire")
    onTop e m = case unhadamard e >>= \(pre, d1) -> (,) (pre ++ [Fuse e]) <$> tryAll [Fuse e] d1 of
      Right (rs, _) -> Slide (at m) (Change ("fuse " ++ show n ++ " and " ++ show m) rs [(min n m, at m)])
      Left why -> case effect (through e m (listToMaybe [f | (f, y) <- legs m, f /= e, far m y /= n]) (at m)) of
        Change what _ _ -> Slide (before m) (Stuck ("keep going to " ++ what))
        _ -> stuck m why

    through e m f q = case unhadamard e >>= \(pre, d1) -> fmap (addFirst pre) (pass d1 e m f q) of
      Left why -> stuck m why
      Right (what, rs, places') -> case tryAll rs d of
        Left why -> stuck m why
        Right _  -> Slide q (Change what rs places')
    addFirst pre (what, rs, qs) = (what, pre ++ rs, qs)

    -- The rules that take the held spider past a neighbour, onto its leg f.
    pass d1 e m f q = case (lookupNode n d1, lookupNode m d1, lookupEdge e d1) of
      (Just (Spider c a), Just (Spider c' b), Just x)
        | edgeKind x == Hadamard -> Left ("the Hadamard on " ++ show e ++ " is in the way")
        | two, isZero a, Just g <- f, all ((/= m) . far n . snd) back ->
            Right ("move " ++ show n ++ " past " ++ show m, [RemoveIdentity n, InsertIdentity g c], [(nextNodeId d1, q)])
        | c == c', Just g <- f -> Right
            ( "pass " ++ both ++ ", which commute"
            , [Fuse e, Unfuse (min n m) (map fst extras ++ [g]) a]
            , [(min n m, at m), (nextNodeId d1, q)] )
        | c == c' -> Left (show m ++ " has no other leg to move onto")
        | two, isFlip a -> Right (piText a n m, [PiCopy n e], [])
        | degree m d1 == 2, isFlip b -> Right (piText b m n, [PiCopy m e], [])
        | isState n a || isState m b -> Right ("copy the state through", [CopyState e], [])
        | isZero a, isZero b -> Right ("pass " ++ both ++ " by bialgebra", [Bialgebra e], [])
        | otherwise -> Left ("no rule takes " ++ phased c a ++ " through " ++ phased c' b)
      _ -> Left (show m ++ " is the end of the wire")
      where
        two = degree n d1 == 2
        both = show n ++ " through " ++ show m
        isState v a = degree v d1 == 1 && isPauli a
        -- π, or a measurement result such as aπ.
        isFlip a = isPauli a && not (isZero a)
        piText a v w = "copy " ++ show a ++ " from " ++ show v ++ " onto the other legs of " ++ show w ++ ", and negate its phase"
        phased c a = show c ++ "(" ++ show a ++ ")"
        others = filter ((/= e) . fst) (legs n)
        -- The leg that points most directly away from the motion stays behind.
        (back, extras) = splitAt 1 (sortOn (along . far n . snd) others)
        along v = let (ux, uy) = at m `minus` start
                      (vx, vy) = at v `minus` start
                  in (ux * vx + uy * vy) / max 0.01 (apart (at v) start)

data Near = OnLine EdgeId NodeId Double Point | Beyond EdgeId NodeId (Maybe EdgeId) Point

tryAll :: [Rewrite] -> Diagram -> Either String Diagram
tryAll rs d = either (Left . show) Right (foldl (\acc r -> acc >>= apply r) (Right d) rs)

-- | The session as it would be if the pointer were let go now.
preview :: NodeId -> Slide -> Session -> Session
preview n s session = case effect s of
  Change _ rs qs -> either (const session) (\s' -> foldr (uncurry moveNode) s' qs) (rewriteAll rs session)
  _              -> moveNode n (spot s) session

-- Groups ------------------------------------------------------------------------

-- | The nodes inside a loop drawn with the pointer.
inside :: Layout -> [Point] -> [NodeId]
inside ps loop = [n | (n, p) <- M.toList ps, odd (length (filter (crossing p) sides))]
  where
    sides = zip loop (drop 1 loop ++ take 1 loop)
    crossing (x, y) ((x1, y1), (x2, y2)) =
      (y1 > y) /= (y2 > y) && x < x1 + (y - y1) / (y2 - y1) * (x2 - x1)

-- | What the rules can do with a group, most useful first. Each entry is one
-- step, and only uses spiders in the group.
groupMoves :: Diagram -> [NodeId] -> [(String, [Rewrite])]
groupMoves d group = nubOn snd (concat
  [ whole "simplify the group" (exhaust simplifying)
  , whole "fuse everything that fuses" (exhaust isFuse)
  , [ (sentence' "use bialgebra in reverse", rs) | Just rs <- [reverseBialgebra] ]
  , [ (sentence d r, [r]) | r <- gathered, works [r] ]
  , [ (sentence d r, [r]) | r <- validRewrites d, within d r, not (isColour r) ]
  , whole ("change all colours") [ColourChange n | n <- spiders]
  , [ (sentence d r, [r]) | [a, b] <- [spiders], let r = AddPair a b, works [r] ] ])
  where
    sentence' what = what ++ " on " ++ unwords (map show spiders)
    spiders = [n | n <- sort (nub group), Just (Spider _ _) <- [lookupNode n d]]
    works rs = either (const False) (const True) (tryAll rs d)
    whole what rs = [(what, rs) | length rs > 1, works rs]
    isColour r = case r of { ColourChange _ -> True; _ -> False }
    isFuse r = case r of { Fuse _ -> True; _ -> False }
    simplifying r = case r of
      Fuse _ -> True; RemoveLoop _ -> True; Hopf _ _ -> True; RemoveIdentity _ -> True
      _ -> False
    within d' r = all (`elem` spiders) (touched d' r)
    -- Each of these rules removes a node or an edge, so this ends.
    exhaust ok = go d
      where go d' = case [(r, d'') | r <- validRewrites d', ok r, within d' r, Right d'' <- [apply r d']] of
              ((r, d'') : _) -> r : go d''
              [] -> []

    gathered = GatherStates spiders : concat
      [ [GatherPi n e | (e, x) <- incident n d
                      , all (`elem` spiders) [v | (f, y) <- incident n d, f /= e, v <- [edgeFrom y, edgeTo y]]
                      , edgeFrom x /= edgeTo x, degree n d > 1 ]
      | n <- spiders ]

    -- First split off phases and spare legs, so that each spider has phase 0
    -- and exactly one leg out of the group.
    reverseBialgebra
      | null zs || null xs || length spiders < 3 || not (works rs) = Nothing
      | otherwise = Just rs
      where
        (zs, xs) = partition isZ spiders
        isZ n = case lookupNode n d of { Just (Spider Z _) -> True; _ -> False }
        rs = concatMap prepare spiders ++ [GatherBialgebra spiders]
        prepare n = case lookupNode n d of
          Just (Spider _ a) | not (isZero a) || length out /= 1 -> [Unfuse n out a]
          _ -> []
          where out = [e | (e, Edge a' b' _) <- incident n d, not (all (`elem` spiders) [a', b'])]

nubOn :: Eq b => (a -> b) -> [a] -> [a]
nubOn f = go []
  where go _ [] = []
        go seen (x : xs) | f x `elem` seen = go seen xs
                         | otherwise = x : go (f x : seen) xs

-- Finding things ----------------------------------------------------------------

nodeAt :: Layout -> Point -> Maybe NodeId
nodeAt ps p = fst <$> listToMaybe (sortOn snd [(n, r) | (n, q) <- M.toList ps, let r = apart p q, r < 0.27])

-- | The edge that passes close to a point. Self-loops are drawn above a node.
edgeAt :: Layout -> Diagram -> Point -> Maybe EdgeId
edgeAt ps d p = fst <$> listToMaybe (sortOn snd [(e, r) | (e, x) <- edges d, let r = gap e x, r < 0.12])
  where
    bend = bends ps d
    gap e x@(Edge a b _)
      | a == b    = abs (apart p (M.findWithDefault (0, 0) a ps `minus` (0, 0.2)) - 0.2)
      | otherwise = minimum (map (apart p) (curvePoints ps bend 60 (e, x)))

-- | Evenly spaced in the curve's parameter, from 'edgeFrom' to 'edgeTo'.
curvePoints :: Layout -> M.Map EdgeId Bend -> Int -> (EdgeId, Edge) -> [Point]
curvePoints ps bend k (e, x@(Edge a b _)) = [curve (fromIntegral i / fromIntegral k) | i <- [0 .. k]]
  where
    (x1, y1) = M.findWithDefault (0, 0) a ps
    (x2, y2) = M.findWithDefault (0, 0) b ps
    (cx, cy) = control ps (fromMaybe 0 (M.lookup e bend)) x
    curve t = ( (1 - t) * (1 - t) * x1 + 2 * t * (1 - t) * cx + t * t * x2
              , (1 - t) * (1 - t) * y1 + 2 * t * (1 - t) * cy + t * t * y2 )

plus, minus :: Point -> Point -> Point
plus (a, b) (c, d) = (a + c, b + d)
minus (a, b) (c, d) = (a - c, b - d)

apart :: Point -> Point -> Double
apart p q = let (x, y) = p `minus` q in sqrt (x * x + y * y)
