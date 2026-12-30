-- | A diagram as a list of nodes and legs, for the terminal.
module ZX.Render.Text (renderText, drawText, renderNode, renderScalar) where

import Data.List (dropWhileEnd, intercalate)
import qualified Data.Map.Strict as M
import ZX.Diagram
import ZX.Layout
import ZX.Phase
import ZX.Render.Labels hiding (height, width)
import ZX.Scalar

-- | One line per node. @--@ is a plain edge and @~~@ is a Hadamard edge.
renderText :: Diagram -> String
renderText d = intercalate "\n" (map line (nodes d) ++ ["scalar  " ++ renderScalar (scalar d)])
  where
    line (n, x) = pad 5 (show n) ++ pad 14 (renderNode x) ++ intercalate "  " (map (leg n) (incident n d))
    leg n (e, Edge a b k) = show e ++ (if k == Plain then "--" else "~~")
                                   ++ (if a == b then "self" else show (if a == n then b else a))
    pad k s = s ++ replicate (max 1 (k - length s)) ' '

-- | A character drawing. Hadamard edges are dotted, and an @o@ marks a node
-- with a self-loop. 'Nothing' if it would be over 110 columns wide.
drawText :: Layout -> Diagram -> Maybe String
drawText ps d = case [s | not (null (nodes d)), unit <- [17, 15, 13, 11], Just s <- [drawAt unit ps d]] of
  (s : _) -> Just s
  []      -> Nothing

-- | With this many columns to one unit of the layout.
drawAt :: Double -> Layout -> Diagram -> Maybe String
drawAt unit ps d
  | width > 110 = Nothing
  | otherwise = Just (intercalate "\n" [dropWhileEnd (== ' ') [cell r c | c <- [0 .. width - 1]] | r <- [0 .. height]])
  where
    xs = map fst (M.elems ps)
    ys = map snd (M.elems ps)
    scale (x, y) = ((x - minimum xs) * unit + 5, (y - minimum ys) * 4 + 1) :: Point
    at n = scale (M.findWithDefault (0, 0) n ps)
    -- Each label keeps to its node, or moves a little if another is there.
    placed = placeLabels (Box (0, 0) 1e6 1e6) [] []
      [ Label (label n v) (fromIntegral (length s + 1), 1) p
          [(fst p + dx, snd p + dy) | dy <- [0, 1, -1], dx <- 0 : concat [[k, -k] | k <- [1 .. 6]]]
      | (n, v) <- nodes d
      , let { s = label n v; (x, y) = at n
            ; p = (fromIntegral (round x - length s `div` 2 :: Int) + fromIntegral (length s) / 2, fromIntegral (round y :: Int)) } ]
    raw = [ (round (snd c), round (fst c - fromIntegral (length s) / 2), s)
          | q <- placed, let { c = centre (box q); s = name q } ] :: [(Int, Int, String)]
    -- Moving a label can take it over the top or left border.
    shiftX = max 0 (negate (minimum [c | (_, c, _) <- raw]))
    shiftY = max 0 (negate (minimum [r | (r, _, _) <- raw]))
    labels = [(r + shiftY, c + shiftX, s) | (r, c, s) <- raw]
    width = maximum [c + length s | (_, c, s) <- labels] + 1
    height = maximum (maximum [r | (r, _, _) <- labels] : [r | (r, _) <- M.keys lineCells])
    label n v = show n ++ " " ++ short v
             ++ (if any (\(_, Edge a b _) -> a == b) (incident n d) then "o" else "")
    short v = case v of
      Spider c p -> show c ++ (if isZero p then "" else "(" ++ prettyPhase p ++ ")")
      _          -> filter (/= ' ') (renderNode v)
    cell r c = M.findWithDefault (M.findWithDefault ' ' (r, c) lineCells) (r, c) labelCells
    labelCells = M.fromList [((r, c + i), ch) | (r, c, s) <- labels, (i, ch) <- zip [0 ..] s]
    bend = bends ps d
    lineCells = M.mapKeys (\(r, c) -> (r + shiftY, c + shiftX)) $ M.fromListWith crossing (concat
      [ stroke k (map (curve (at a) (scale (control ps (M.findWithDefault 0 e bend) x)) (at b)) [i / 200 | i <- [0 .. 200]])
      | (e, x@(Edge a b k)) <- edges d, a /= b ]) :: M.Map (Int, Int) Char
    crossing new old = if new == old then old else '+'
    curve (x1, y1) (cx, cy) (x2, y2) t =
      ( (1 - t) * (1 - t) * x1 + 2 * t * (1 - t) * cx + t * t * x2
      , (1 - t) * (1 - t) * y1 + 2 * t * (1 - t) * cy + t * t * y2 ) :: Point
    -- One character per cell that a curve passes, by its slope there.
    stroke k pts = M.toList (M.fromListWith (\_ old -> old)
      [ ((round y, round x), mark k (x' - x) (y' - y)) | ((x, y), (x', y')) <- zip pts (drop 1 pts) ])
    mark k dx dy
      | abs dy < 0.12 * abs dx = if k == Plain then '-' else '.'
      | abs dx < 0.5 * abs dy  = if k == Plain then '|' else ':'
      | k == Hadamard          = '.'
      | dx * dy > 0            = '\\'
      | otherwise              = '/'

renderNode :: Node -> String
renderNode x = case x of
  Input q    -> "in " ++ show q
  Output q   -> "out " ++ show q
  Spider c p -> show c ++ "(" ++ show p ++ ")"

renderScalar :: Scalar -> String
renderScalar (Scalar k p) = case (k, isZero p) of
  (0, True)  -> "1"
  (0, False) -> phaseText
  (_, True)  -> root
  _          -> root ++ " * " ++ phaseText
  where root = "sqrt(2)^" ++ (if k < 0 then "(" ++ show k ++ ")" else show k)
        phaseText = "exp(i*(" ++ show p ++ "))"
