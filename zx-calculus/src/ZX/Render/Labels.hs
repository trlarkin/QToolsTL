-- | Put labels where they cover neither each other nor a spider. Lines are
-- avoided too when there is room, but that is not promised.
module ZX.Render.Labels (Box (..), overlaps, Label (..), Placed (..), placeLabels, beside) where

import Data.List (minimumBy)
import Data.Ord (comparing)
import ZX.Layout (Point)

data Box = Box { centre :: Point, width, height :: Double } deriving (Eq, Show)

overlaps :: Box -> Box -> Bool
overlaps (Box (x1, y1) w1 h1) (Box (x2, y2) w2 h2) =
  2 * abs (x1 - x2) < w1 + w2 && 2 * abs (y1 - y2) < h1 + h2

data Label k = Label
  { key    :: k
  , size   :: (Double, Double)
  , anchor :: Point     -- ^ what it names
  , tries  :: [Point]   -- ^ good centres, best first
  }

data Placed k = Placed
  { name  :: k
  , box   :: Box
  , apart :: Bool   -- ^ away from every good place, so it needs a line to its anchor
  , from  :: Point
  }

-- | Place labels in order, given the area to stay in, the boxes to keep clear
-- of, and points along the lines. The result never overlaps: if no good place
-- is free, the search goes outwards until one is, even out of the area.
placeLabels :: Box -> [Box] -> [Point] -> [Label k] -> [Placed k]
placeLabels area blocks line = go blocks
  where
    go _ [] = []
    go taken (l : ls) = let p = put taken l in p : go (box p : taken) ls

    put taken l
      | (b : _) <- filter ((== 0) . covered) good = Placed (key l) b False (anchor l)
      | not (null good) = Placed (key l) (minimumBy (comparing covered) good) False (anchor l)
      | otherwise = Placed (key l) (firstOf (filter contained near ++ concatMap ring [1 ..])) True (anchor l)
      where
        at p = uncurry (Box p) (size l)
        free b = not (any (overlaps b) taken)
        good = [b | b <- map at (tries l), contained b, free b]
        near = concatMap ring [1 .. 25 :: Double]
        step = snd (size l) * 0.8
        ring r = [ b | k <- [0 .. 15 :: Double]
                     , let { t = k * pi / 8; (x, y) = anchor l
                           ; b = at (x + r * step * cos t, y + r * step * sin t) }, free b ]
        firstOf bs = case bs of { (b : _) -> b; [] -> at (anchor l) }

    covered (Box (x, y) w h) = length [() | (a, b) <- line, 2 * abs (a - x) < w, 2 * abs (b - y) < h]
    contained (Box (x, y) w h) =
      abs (x - fst (centre area)) + w / 2 <= width area / 2 && abs (y - snd (centre area)) + h / 2 <= height area / 2

-- | The centre of a box of the second size that touches one of the first size
-- at a point, in this direction, with a gap.
beside :: Point -> (Double, Double) -> (Double, Double) -> Double -> Point -> Point
beside (x, y) (w1, h1) (w2, h2) gap (dx, dy) = (x + dx * k, y + dy * k)
  where
    halfW = (w1 + w2) / 2 + gap
    halfH = (h1 + h2) / 2 + gap
    k = min (if abs dx < 1e-9 then 1e9 else halfW / abs dx) (if abs dy < 1e-9 then 1e9 else halfH / abs dy)
