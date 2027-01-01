-- | Draw a diagram to look like a circuit: wires run straight from left to
-- right, and the edges between wires stand upright.
--
-- A 'Wires' says which edges lie along wires. 'arranged' places every node for
-- a given choice, and 'circuitLayout' looks for the choice that looks best.
module ZX.Layout.Circuit (circuitLayout) where

import Data.List (inits, insertBy, minimumBy, sortOn, unfoldr)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Ord (comparing)
import qualified Data.Set as S
import ZX.Diagram.Internal
import ZX.Layout

-- | The next node along the wire, for each node that has one. Nothing comes
-- before an input or after an output, and no wire is a loop.
type Wires = M.Map NodeId NodeId

-- | The search starts from where the nodes are now, and also from positions
-- that depend on nothing but the diagram.
circuitLayout :: Layout -> Diagram -> Layout
circuitLayout old d = snd (minimumBy (comparing fst) (map (improve d budget) starts))
  where
    starts = [wiresFrom old d | M.keysSet (nodeMap d) `S.isSubsetOf` M.keysSet old] ++ [wiresFrom (spread d) d]
    -- Enough for diagrams of this size, and quick for larger ones.
    budget = max 30 (min 600 (3000000 `div` (1 + M.size (nodeMap d) + M.size (edgeMap d)) ^ (2 :: Int)))

-- The search --------------------------------------------------------------------

-- | Try changing one edge at a time and keep what looks better, until nothing
-- does or the budget runs out.
improve :: Diagram -> Int -> Wires -> (Double, Layout)
improve d budget0 w0 = go budget0 w0 (look w0) (changes w0)
  where
    look w = let ps = arranged d w in (cost d w ps, ps)
    go _ _ best [] = best
    go budget w best (w' : rest)
      | budget <= 0 = best
      | fst new < fst best - 0.001 = go (budget - 1) w' new (changes w')
      | otherwise = go (budget - 1) w best rest
      where new = look w'
    changes w = mapMaybe (\(a, b) -> lay a b w) (S.toList links) ++ mapMaybe (`turned` w) (M.keys w)
    links = S.fromList (concat [[(a, b), (b, a)] | Edge a b _ <- M.elems (edgeMap d), a /= b])
    linked a b = S.member (a, b) links

    -- Put the edge from a to b along a wire. If that cuts two wires whose loose
    -- ends are linked too, join those, so the wires swap tails.
    lay a b w
      | M.lookup a w == Just b || isOutput a || isInput b = Nothing
      | otherwise = check (case (M.lookup a w, before b w) of
          (Just c, Just e) | linked e c, c /= b, e /= a -> M.insert e c cut
          _ -> cut)
      where cut = M.insert a b (M.filter (/= b) w)
    check w = if loops w then Nothing else Just w

    -- Run a whole wire the other way, if it has no input or output.
    turned a w
      | isJust (before a w) || any (\n -> isInput n || isOutput n) path = Nothing
      | otherwise = Just (M.union (M.fromList (zip (drop 1 path) path)) (foldr M.delete w path))
      where path = follow w a
    before b w = lookup b [(y, x) | (x, y) <- M.toList w]
    isInput n = case M.lookup n (nodeMap d) of { Just (Input _) -> True; _ -> False }
    isOutput n = case M.lookup n (nodeMap d) of { Just (Output _) -> True; _ -> False }

loops :: Wires -> Bool
loops w = S.size (S.fromList (concatMap (follow w) firsts)) /= S.size (S.union (M.keysSet w) ends)
  where ends = S.fromList (M.elems w)
        firsts = [n | n <- M.keys w, S.notMember n ends]

-- | A node and everything after it on its wire.
follow :: Wires -> NodeId -> [NodeId]
follow w n = n : unfoldr (\x -> (\y -> (y, y)) <$> M.lookup x w) n

-- | Lower looks more like a circuit.
cost :: Diagram -> Wires -> Layout -> Double
cost d w ps = sum (map edge (M.elems (edgeMap d))) + 0.5 * width + 10 * height + 8 * loose
  where
    width = maximum (0 : map fst (M.elems ps))
    height = maximum (0 : map snd (M.elems ps))
    -- A wire should end at an input, an output, a state or a measurement, and
    -- not at a spider that other edges lead on from.
    loose = sum [1 | Edge a b _ <- M.elems (edgeMap d), a /= b, not (along a b)
                   , n <- [a, b], stops n ] :: Double
    stops n = spider n && (M.notMember n w || S.notMember n entered)
              || not (spider n) && M.notMember n w && S.notMember n entered
    entered = S.fromList (M.elems w)
    spider n = case M.lookup n (nodeMap d) of { Just (Spider _ _) -> True; _ -> False }
    along a b = M.lookup a w == Just b || M.lookup b w == Just a
    edge (Edge a b _)
      | a == b = 0
      | along a b = 8 * dy
      | dx < 0.01 = 0.5 * dy + (if covers then 12 else 0)
      | otherwise = 6 + dx + dy + (if covers then 4 else 0)
      where
        (p, q) = (ps M.! a, ps M.! b)
        (dx, dy) = (abs (fst p - fst q), abs (snd p - snd q))
        covers = or [distance p q r < 0.3 | (n, r) <- M.toList ps, n /= a, n /= b]

-- Where to start ------------------------------------------------------------------

-- | Read wires off a picture: the flattest edges first.
wiresFrom :: Layout -> Diagram -> Wires
wiresFrom ps d = foldl' add M.empty (sortOn steepness candidates)
  where
    candidates = [ if x a <= x b then (a, b) else (b, a) | Edge a b _ <- M.elems (edgeMap d), a /= b, abs (x a - x b) > 0.001 ]
    x n = fst (ps M.! n)
    steepness (a, b) = let (p, q) = (ps M.! a, ps M.! b)
                       in (abs (snd p - snd q) / abs (fst p - fst q), abs (fst p - fst q))
    add w (a, b)
      | M.member a w || b `elem` M.elems w || wrongWay a b = w
      | otherwise = M.insert a b w
    wrongWay a b = case (nodeMap d M.! a, nodeMap d M.! b) of
      (Output _, _) -> True
      (_, Input _)  -> True
      _             -> False

-- | Inputs on the left, outputs on the right, and every spider at the middle of
-- its neighbours.
spread :: Diagram -> Layout
spread d = iterate relax start !! 60
  where
    start = M.mapWithKey first (nodeMap d)
    first (NodeId i) x = case x of
      Input q    -> (0, fromIntegral q)
      Output q   -> (10, fromIntegral q)
      -- Not all in one place, so that parts without inputs spread out too.
      Spider _ _ -> (5 + 0.01 * fromIntegral (i `mod` 97), 0.01 * fromIntegral (i `mod` 89))
    neighbours = M.fromListWith (++) (concat [[(a, [b]), (b, [a])] | Edge a b _ <- M.elems (edgeMap d), a /= b])
    relax ps = M.mapWithKey (\n p -> case (nodeMap d M.! n, M.lookup n neighbours) of
      (Spider _ _, Just ns) -> let qs = map (ps M.!) ns; k = fromIntegral (length qs)
                               in (sum (map fst qs) / k, sum (map snd qs) / k)
      _ -> p) ps

-- Placing the nodes -----------------------------------------------------------------

-- | Place every node, given the wires: a row for each wire, then the columns
-- from left to right, as in drawing a circuit.
arranged :: Diagram -> Wires -> Layout
arranged d w = M.mapWithKey (\n c -> (fromIntegral c, fromIntegral (level n))) columns
  where
    paths = [follow w n | n <- M.keys (nodeMap d), S.notMember n later]
    later = S.fromList (M.elems w)
    cross = M.fromListWith (++) (concat
      [ [(a, [b]), (b, [a])] | Edge a b _ <- M.elems (edgeMap d), a /= b, M.lookup a w /= Just b, M.lookup b w /= Just a ])
    crossing n = M.findWithDefault [] n cross
    input path = case M.lookup (head' path) (nodeMap d) of { Just (Input q) -> Just q; _ -> Nothing }
    output path = case M.lookup (last path) (nodeMap d) of { Just (Output q) -> Just q; _ -> Nothing }
    head' = foldr const (error "a wire has a node")

    -- Wires with an input or output go in order. Each other wire goes where its
    -- edges to the wires already there are shortest.
    ordered = foldl' insertFree
      (foldr (insertBy (comparing rank)) [] [p | p <- paths, isJust (rank p)])
      (sortOn (negate . length . concatMap crossing) [p | p <- paths, isNothing (rank p)])
    rank p = case input p of
      Just q  -> Just (q, 0 :: Int)
      Nothing -> (\q -> (q, 1)) <$> output p
    insertFree rows p = snd (minimumBy (comparing fst)
      [ ((reach (before ++ [p] ++ after), negate i), before ++ [p] ++ after)
      | i <- [0 .. length rows], let (before, after) = splitAt i rows ])
      where
        reach rs = let at = rowsOf rs
                   in sum [abs (r - s) | (n, r) <- M.toList at, m <- crossing n, Just s <- [M.lookup m at]]
    rowsOf rs = M.fromList [(n, i) | (i, p) <- zip [0 :: Int ..] rs, n <- p]
    rowOf = rowsOf ordered
    row n = rowOf M.! n

    -- Columns. The next node of each wire waits until the nodes it is linked to
    -- are next on theirs, so that the links can stand upright.
    columns = finish (go (map spiders ordered) M.empty M.empty)
    spiders = filter (\n -> case nodeMap d M.! n of { Spider _ _ -> True; _ -> False })
    go :: [[NodeId]] -> M.Map NodeId Int -> M.Map Int [(Int, Int)] -> M.Map NodeId Int
    go waiting done taken
      | null fronts = done
      | otherwise = go (map (dropWhile (`S.member` group)) waiting)
                       (M.union done (M.fromSet (const column) group))
                       (M.insertWith (++) column [(top, bottom)] taken)
      where
        fronts = [n | n : _ <- waiting]
        front = S.fromList fronts
        unplaced = [m | m <- concat waiting]
        unplacedSet = S.fromList unplaced
        (_, group) = minimumBy (comparing fst) [ (pending g, g) | n <- fronts, let g = together front n ]
        -- Waiting is no use for a link to a node that itself waits for this group,
        -- or that is next already and had no room in it.
        pending g = (length (filter worthWaiting missing), length missing)
          where worthWaiting m = S.notMember m front && S.disjoint g (waitsFor m)
                missing = [m | n <- S.toList g, m <- crossing n, S.member m unplacedSet, S.notMember m g]
        waitsFor m = closure S.empty (earlier m)
        closure seen [] = seen
        closure seen (n : queue)
          | S.member n seen = closure seen queue
          | otherwise = closure (S.insert n seen) ([m | m <- crossing n, S.member m unplacedSet] ++ earlier n ++ queue)
        earlier n = M.findWithDefault [] n ahead
        ahead = M.fromList (concat [zip ns (map reverse (inits ns)) | ns <- waiting])
        rs = map row (S.toList group)
        (top, bottom) = (minimum rs, maximum rs)
        earliest = 1 + maximum (0 : [c | (n, c) <- M.toList done, row n `elem` rs])
        column = head' [c | c <- [earliest ..], all (\(t, b) -> b < top || bottom < t) (M.findWithDefault [] c taken)]

    -- The linked nodes that can share a column, without an edge through a node.
    together front n0 = grow (S.singleton n0) [n0]
      where
        grow g [] = g
        grow g (n : queue) =
          let g' = foldl' (\s m -> if S.member m front && S.notMember m s && clear (S.insert m s) then S.insert m s else s) g (crossing n)
          in grow g' (queue ++ S.toList (S.difference g' g))
        clear g = and [ not (between (row a) (row b) (row c)) | a <- S.toList g, b <- crossing a, S.member b g, c <- S.toList g ]
        between a b c = min a b < c && c < max a b

    finish cs = M.union cs (M.mapMaybe boundary (nodeMap d))
      where right = 1 + maximum (0 : M.elems cs)
            boundary x = case x of { Input _ -> Just 0; Output _ -> Just (max 2 right); Spider _ _ -> Nothing }

    -- An output whose wire starts as another qubit goes to its own row, if that
    -- is in use.
    ownRow = M.fromList ([ (last p, row (head' p'))
      | p <- ordered, Just r <- [output p], Just q <- [input p], q /= r, p' <- ordered, input p' == Just r ])
    -- Neighbouring rows become one where they do not overlap, such as a
    -- measurement and a new state after it.
    level n = merged M.! M.findWithDefault (row n) n ownRow
    extents = M.fromListWith (\(a, b) (c, e) -> (min a c, max b e))
      [(M.findWithDefault (row n) n ownRow, (c, c)) | (n, c) <- M.toList columns]
    merged = M.fromList (place 0 [] (M.toList extents))
    place _ _ [] = []
    place i open ((r, x) : rest)
      | not (null open), all (apart x) open = (r, i) : place i (x : open) rest
      | otherwise = let i' = if null open then i else i + 1 in (r, i' :: Int) : place i' [x] rest
    apart (a, b) (c, e) = b < c || e < a
