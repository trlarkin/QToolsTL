-- | Where to draw each node. A layout never affects what a diagram means.
module ZX.Layout (Point, Layout, layout, relayout, Bend, bends, control, curvePoints, clearSpot, makeRoom, distance) where

import Data.List (sortOn)
import qualified Data.Map.Strict as M
import ZX.Diagram.Internal

-- | x runs from inputs to outputs, y runs down. One unit is one wire spacing.
type Point = (Double, Double)
type Layout = M.Map NodeId Point

-- | A layout from nothing but the diagram.
layout :: Diagram -> Layout
layout = relayout M.empty

-- | Lay out a diagram after a change. Nodes that are still there stay where
-- they were, so the picture does not jump; new ones go between their
-- neighbours.
relayout :: Layout -> Diagram -> Layout
relayout old d = foldl settle fixed (M.toList relaxed)
  where
    kept = M.intersection old (nodeMap d)
    width = maximum (sqrt (fromIntegral (M.size (nodeMap d))) + 2 : map fst (M.elems kept))
    boundary = M.fromList [(n, p) | (n, x) <- M.toList (nodeMap d), Just p <- [edgeOfPage x]]
    edgeOfPage x = case x of
      Input q    -> Just (0, fromIntegral q)
      Output q   -> Just (width, fromIntegral q)
      Spider _ _ -> Nothing
    fixed = M.union kept boundary
    new = [n | n <- M.keys (nodeMap d), M.notMember n fixed]
    neighbours = M.fromListWith (++) (concat
      [[(a, [b]), (b, [a])] | Edge a b _ <- M.elems (edgeMap d), a /= b])
    middle = case M.elems fixed of
      [] -> (width / 2, 0)
      ps -> mean ps
    relaxed = iterate relax (M.fromList [(n, middle) | n <- new]) !! 40
    relax ps = M.mapWithKey (\n p -> maybe p (target ps) (M.lookup n neighbours)) ps
    -- A spider that took over one leg of removed spiders goes halfway from
    -- where they were to the other end of that leg.
    target ps ns = case [p | Just p <- map (`M.lookup` fixed) ns] of
      [p] | not (M.null removed) -> mean [p, mean (M.elems removed)]
      _ -> mean [M.findWithDefault middle m (M.union fixed ps) | m <- ns]
    removed = M.difference old (nodeMap d)
    settle placed (n, p) = M.insert n (freeSpot room (M.elems placed) p) placed
      -- A spider put on an edge may sit close to its neighbours; others need room.
      where room = if length (M.findWithDefault [] n neighbours) <= 2 then (0.5, 0.4) else (0.55, 0.4)

mean :: [Point] -> Point
mean ps = (sum (map fst ps) / k, sum (map snd ps) / k)
  where k = fromIntegral (length ps)

-- | The nearest point, on a fine grid of offsets, that is clear of the others.
freeSpot :: (Double, Double) -> [Point] -> Point -> Point
freeSpot (roomX, roomY) taken (x, y) = head' [p | o <- offsets, let p = (x + fst o, y + snd o), all (clear p) taken]
  where
    clear (a, b) (c, e) = ((a - c) / roomX) ^ (2 :: Int) + ((b - e) / roomY) ^ (2 :: Int) >= 1
    head' ps = case ps of { (p : _) -> p; [] -> (x, y) }
    reach = 2 * fromIntegral (length taken) + 2 :: Double
    offsets = concat [sortOn size (ring r) | r <- [0, 0.35 .. reach]]
    size (a, b) = a * a + b * b
    ring r | r == 0 = [(0, 0)]
           | otherwise = [(i, j) | i <- [-r, 0, r], j <- [r, -r, 0], (i, j) /= (0, 0)]

-- | How far an edge bows out from a straight line, in units, to the left of
-- the direction it runs in. Self-loops have no bend.
type Bend = Double

-- | Keep parallel edges apart, and lead edges around nodes in their way.
bends :: Layout -> Diagram -> M.Map EdgeId Bend
bends ps d = M.fromList (concatMap spread (M.elems groups))
  where
    groups = M.fromListWith (flip (++))
      [((min a b, max a b), [(e, a <= b)]) | (e, Edge a b _) <- M.toList (edgeMap d), a /= b]
    spread es@((e, _) : _) =
      let base = around (edgeMap d M.! e)
          k = length es
          slots | k == 1 = [base]
                | base /= 0 = [base + signum base * 0.35 * fromIntegral i | i <- [0 .. k - 1]]
                | otherwise = [0.5 * (fromIntegral i - fromIntegral (k - 1) / 2) | i <- [0 .. k - 1]]
      in [(e', if forward then s else negate s) | ((e', forward), s) <- zip es slots]
    spread [] = []
    -- The smallest bend that leads the edge clear of other nodes, or else the
    -- one that leads it furthest from them.
    around (Edge a b k)
      | and [distance (ps M.! a) (ps M.! b) p >= 0.3 | p <- others] = 0
      | otherwise = case [x | (x, c) <- tried, c >= 0.3] of
          x : _ -> x
          []    -> fst (foldr1 (\s t -> if snd s >= snd t then s else t) tried)
      where
        others = [p | (n, p) <- M.toList ps, n /= a, n /= b]
        edge = Edge (min a b) (max a b) k
        tried = [(x, clearance x) | x <- 0 : concat [[size, -size] | size <- [0.25, 0.5, 0.75]]]
        clearance x = minimum [ sqrt ((u - p) ^ (2 :: Int) + (v - q) ^ (2 :: Int))
          | (u, v) <- curvePoints ps (M.singleton e0 x) 24 (e0, edge), (p, q) <- others ]
        e0 = EdgeId 0

-- | The control point of the quadratic curve for an edge with this bend. The
-- middle of such a curve is half as far out as its control point.
control :: Layout -> Bend -> Edge -> Point
control ps out (Edge a b _) = ((x1 + x2) / 2 + k * (y2 - y1), (y1 + y2) / 2 - k * (x2 - x1))
  where
    (x1, y1) = M.findWithDefault (0, 0) a ps
    (x2, y2) = M.findWithDefault (0, 0) b ps
    k = 2 * out / max 0.01 (sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int)))

-- | Evenly spaced in the curve's parameter, from 'edgeFrom' to 'edgeTo'.
curvePoints :: Layout -> M.Map EdgeId Bend -> Int -> (EdgeId, Edge) -> [Point]
curvePoints ps bend k (e, x@(Edge a b _)) = [curve (fromIntegral i / fromIntegral k) | i <- [0 .. k]]
  where
    (x1, y1) = M.findWithDefault (0, 0) a ps
    (x2, y2) = M.findWithDefault (0, 0) b ps
    (cx, cy) = control ps (M.findWithDefault 0 e bend) x
    curve t = ( (1 - t) * (1 - t) * x1 + 2 * t * (1 - t) * cx + t * t * x2
              , (1 - t) * (1 - t) * y1 + 2 * t * (1 - t) * cy + t * t * y2 )

-- | The nearest place to a point where a node is clear of the others.
clearSpot :: Layout -> Point -> Point
clearSpot ps = freeSpot (0.5, 0.4) (M.elems ps)

-- | Push nodes apart where one covers another. Everything further right moves
-- along, so straight wires stay straight.
makeRoom :: Layout -> Layout
makeRoom = go (200 :: Int)
  where
    go 0 ps = ps
    go k ps = case [(p, q) | (i, p) <- zip [0 :: Int ..] pts, q <- drop (i + 1) pts, close p q] of
      []         -> ps
      (p, q) : _ -> go (k - 1) (if abs (fst p - fst q) > 0.02 then widen p q ps else heighten p q ps)
      where pts = M.elems ps
    close (a, b) (c, e) = abs (a - c) < roomX - 0.001 && abs (b - e) < roomY - 0.001
    roomX = 0.44
    roomY = 0.34
    widen p q = let (l, r) = (min (fst p) (fst q), max (fst p) (fst q))
                in M.map (\(x, y) -> if x >= r then (x + roomX - (r - l), y) else (x, y))
    heighten p q ps
      | snd p == snd q = nudge q ps
      | otherwise = let (t, b) = (min (snd p) (snd q), max (snd p) (snd q))
                    in M.map (\(x, y) -> if y >= b then (x, y + roomY - (b - t)) else (x, y)) ps
    -- Exactly on top of each other: move one of them.
    nudge q ps = case [n | (n, p) <- M.toList ps, p == q] of
      (_ : n : _) -> M.insert n (freeSpot (0.5, 0.4) (M.elems (M.delete n ps)) q) ps
      _           -> M.map (\(x, y) -> if x > fst q then (x + roomX, y) else (x, y))
                       (M.map (\p -> if p == q then (fst p + 0.001, snd p) else p) ps)

-- | Distance from a point to a segment.
distance :: Point -> Point -> Point -> Double
distance (ax, ay) (bx, by) (px, py) = sqrt ((px - qx) ^ two + (py - qy) ^ two)
  where
    two = 2 :: Int
    len = (bx - ax) ^ two + (by - ay) ^ two
    t | len == 0 = 0
      | otherwise = max 0 (min 1 (((px - ax) * (bx - ax) + (py - ay) * (by - ay)) / len))
    (qx, qy) = (ax + t * (bx - ax), ay + t * (by - ay))
