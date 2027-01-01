-- | A diagram as an SVG picture: Z green, X red, Hadamard edges blue and
-- dashed. Nodes and edges carry the ids that the commands use.
module ZX.Render.Svg
  ( renderSvg
  , Frame (..), fitFrame, unit
  , Mark (..), Look (..), renderSvgWith, svgBoxes
  ) where

import qualified Data.Map.Strict as M
import Text.Printf (printf)
import ZX.Diagram
import ZX.Layout
import ZX.Phase
import ZX.Render.Labels hiding (height, width)
import ZX.Scalar (prettyScalar)

-- | The whole diagram, with its scalar underneath.
renderSvg :: Layout -> Diagram -> String
renderSvg ps d = concat
  [ printf "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %.0f %.0f\" width=\"%.0f\" height=\"%.0f\">\n<rect width=\"100%%\" height=\"100%%\" fill=\"#ffffff\"/>\n" w h w h
  , renderSvgWith (Look whole M.empty Nothing [] 1) ps d
  , printf "<text class=\"scalar\" x=\"16\" y=\"%.0f\" font-family=\"sans-serif\" font-size=\"14\" fill=\"#111111\">%s</text>\n</svg>\n" (h - 14) caption ]
  where
    whole = fitFrame ps
    caption = "scalar = " ++ prettyScalar (scalar d)
    -- The scalar has a strip of its own, so it cannot cover the diagram.
    w = max (frameWidth whole * unit) (9 * fromIntegral (length caption) + 32)
    h = frameHeight whole * unit + 30

-- | The part of the layout to show, in layout units.
data Frame = Frame { left, top, frameWidth, frameHeight :: Double } deriving (Eq, Show)

-- | Everything, with a margin.
fitFrame :: Layout -> Frame
fitFrame ps = Frame (minimum xs - m) (minimum ys - m)
                    (maximum xs - minimum xs + 2 * m) (maximum ys - minimum ys + 2 * m)
  where m = 60 / unit
        xs = 0 : map fst (M.elems ps)
        ys = 0 : map snd (M.elems ps)

-- | Pixels to one layout unit.
unit :: Double
unit = 115

data Mark = Selected | Accepts | Refuses deriving (Eq, Show)

data Look = Look { frame :: Frame, nodeMarks :: M.Map NodeId Mark, selectedEdge :: Maybe EdgeId
                 , lasso :: [Point]   -- ^ a loop being drawn
                 , zoom :: Double     -- ^ size on the page, 1 for normal
                 }

renderSvgWith :: Look -> Layout -> Diagram -> String
renderSvgWith look ps d = unlines $
  [ printf "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %.0f %.0f\" width=\"%.0f\" height=\"%.0f\" font-family=\"sans-serif\" text-anchor=\"middle\">" w h (zoom look * w) (zoom look * h)
  , "<rect width=\"100%\" height=\"100%\" fill=\"#ffffff\"/>" ]
  ++ map edgeLine (edges d) ++ map node (nodes d) ++ map drawLabel (labelsOf look ps d) ++ loop ++ ["</svg>"]
  where
    w = frameWidth (frame look) * unit
    h = frameHeight (frame look) * unit
    at n = scale (M.findWithDefault (0, 0) n ps)
    scale = toPixels look
    bend = bends ps d

    loop = [ printf "<path d=\"M%s Z\" fill=\"#d97706\" fill-opacity=\"0.12\" stroke=\"#d97706\" stroke-width=\"2\" stroke-dasharray=\"4 4\"/>" (unwords (map corner (lasso look)))
           | not (null (lasso look)) ]
    corner p = let (x, y) = scale p in printf "%.0f %.0f" x y :: String

    controlOf e x = scale (control ps (M.findWithDefault 0 e bend) x)

    edgeLine :: (EdgeId, Edge) -> String
    edgeLine (e, x@(Edge a b k))
      | a == b = printf "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"%.1f\" fill=\"none\" %s/>" x1 (y1 - loopRadius e a) (loopRadius e a) (stroke e k)
      | otherwise = printf "<path d=\"M%.1f %.1f Q%.1f %.1f %.1f %.1f\" fill=\"none\" %s/>" x1 y1 cx cy x2 y2 (stroke e k)
      where (x1, y1) = at a
            (x2, y2) = at b
            (cx, cy) = controlOf e x
    stroke :: EdgeId -> EdgeKind -> String
    stroke e k = case k of
      Plain    -> printf "stroke=\"%s\" stroke-width=\"%s\"" (colour "#333333") (thick "2")
      Hadamard -> printf "stroke=\"%s\" stroke-width=\"%s\" stroke-dasharray=\"7 4\"" (colour "#1f6feb") (thick "2.5")
      where chosen = selectedEdge look == Just e
            colour c = if chosen then "#d97706" else c :: String
            thick t = if chosen then "5" else t :: String

    ring n x y rx = case M.lookup n (nodeMarks look) of
      Nothing -> ""
      Just m  -> printf "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"44\" rx=\"22\" fill=\"none\" stroke=\"%s\" stroke-width=\"4\"/>"
                   (x - rx - 6) (y - 22) (2 * rx + 12) (markColour m)
    markColour :: Mark -> String
    markColour m = case m of { Selected -> "#d97706"; Accepts -> "#16a34a"; Refuses -> "#dc2626" }

    -- Several loops on one node are nested.
    loopRadius = loopSize d

    node (n, v) = case v of
      Input _    -> dot ++ ring n x y 8
      Output _   -> dot ++ ring n x y 8
      Spider c p ->
        let rx = pillRadius p
            fill = case c of { Z -> "#b7e4c0"; X -> "#f2a19b" } :: String
        in printf "<rect data-node=\"%s\" x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"32\" rx=\"16\" fill=\"%s\" stroke=\"#333333\" stroke-width=\"1.5\"/>" (show n) (x - rx) (y - 16) (2 * rx) fill
           ++ (if fitsInside p then write "phase" x y 13 "#111111" (phaseText p) else "") ++ ring n x y rx
      where (x, y) = at n
            dot = printf "<circle data-node=\"%s\" cx=\"%.1f\" cy=\"%.1f\" r=\"3.5\" fill=\"#333333\"/>" (show n) x y

    drawLabel p = pointer ++ write "label" x y (fontOf k) (case k of { EdgeName _ -> "#777777"; NodeName _ -> "#777777"; _ -> "#111111" }) (labelText d k)
      where
        k = name p
        (x, y) = centre (box p)
        (ax, ay) = from p
        pointer | apart p = printf "<path d=\"M%.1f %.1f L%.1f %.1f\" stroke=\"#bbbbbb\" stroke-width=\"1\"/>" ax ay x y
                | otherwise = "" :: String

    -- Centred on a point.
    write :: String -> Double -> Double -> Int -> String -> String -> String
    write _ _ _ _ _ "" = ""
    write kind x y points colour s =
      printf "<text class=\"%s\" x=\"%.1f\" y=\"%.1f\" font-size=\"%d\" stroke=\"#ffffff\" stroke-width=\"%d\" paint-order=\"stroke\" fill=\"%s\">%s</text>" kind x (y + 0.36 * fromIntegral points) points (if points < 13 then 3 else 0 :: Int) colour s

-- Labels ------------------------------------------------------------------------

data LabelKey = PhaseOf NodeId | WireEnd NodeId | NodeName NodeId | EdgeName EdgeId deriving (Eq, Show)

labelText :: Diagram -> LabelKey -> String
labelText d k = case k of
  EdgeName e -> show e
  NodeName n -> show n
  WireEnd n  -> case lookupNode n d of
    Just (Input q)  -> "in " ++ show q
    Just (Output q) -> "out " ++ show q
    _               -> ""
  PhaseOf n  -> case lookupNode n d of
    Just (Spider _ p) -> phaseText p
    _                 -> ""

fontOf :: LabelKey -> Int
fontOf k = case k of { EdgeName _ -> 11; NodeName _ -> 11; _ -> 13 }

phaseText :: Phase -> String
phaseText p = if isZero p then "" else prettyPhase p

-- | A longer phase goes next to its spider, so that spiders stay small.
fitsInside :: Phase -> Bool
fitsInside p = length (phaseText p) <= 4

pillRadius :: Phase -> Double
pillRadius p | fitsInside p = max 16 (4.2 * fromIntegral (length (phaseText p)) + 6)
             | otherwise = 16

toPixels :: Look -> Point -> Point
toPixels look (x, y) = ((x - left (frame look)) * unit, (y - top (frame look)) * unit)

-- | Several loops on one node are nested.
loopSize :: Diagram -> EdgeId -> NodeId -> Double
loopSize d e a = 22 + 7 * fromIntegral (length [() | (f, Edge p q _) <- incident a d, p == q, f < e])

nodeBox :: Look -> Layout -> (NodeId, Node) -> Box
nodeBox look ps (n, v) = case v of
  Spider _ p -> Box at (2 * pillRadius p + 4) 36
  _          -> Box at 9 9
  where at = toPixels look (M.findWithDefault (0, 0) n ps)

labelsOf :: Look -> Layout -> Diagram -> [Placed LabelKey]
labelsOf look ps d = placeLabels area (map (nodeBox look ps) (nodes d)) (concat (M.elems lines'))
  ([around (PhaseOf n) b [(0, -1), (0, 1), (1, -1), (-1, -1), (1, 1), (-1, 1)]
     | (v@(n, Spider _ p), b) <- boxed, fst v == n, not (fitsInside p)]
   ++ [around (WireEnd n) b (if isInput v then [(-1, 0), (0, -1), (0, 1)] else [(1, 0), (0, -1), (0, 1)])
     | ((n, v), b) <- boxed, isEnd v]
   ++ [around (NodeName n) b [(0.8, 1), (-0.8, 1), (0.8, -1), (-0.8, -1), (0, 1), (0, -1), (1, 0), (-1, 0)]
     | ((n, Spider _ _), b) <- boxed]
   ++ map edgeLabel (edges d))
  where
    boxed = [(v, nodeBox look ps v) | v <- nodes d]
    isEnd v = case v of { Spider _ _ -> False; _ -> True }
    isInput v = case v of { Input _ -> True; _ -> False }
    w = frameWidth (frame look) * unit
    h = frameHeight (frame look) * unit
    area = Box (w / 2, h / 2) w h
    sizeOf k = let points = fromIntegral (fontOf k) in (0.64 * points * fromIntegral (length (labelText d k)) + 3, points + 2)
    around k (Box p bw bh) dirs = Label k (sizeOf k) p [beside p (bw, bh) (sizeOf k) 1 dir | dir <- dirs]

    bend = bends ps d
    lines' = M.fromList [(e, pointsOf (e, x)) | (e, x) <- edges d]
    pointsOf (e, x@(Edge a b _))
      | a == b = let { (cx, cy) = toPixels look (M.findWithDefault (0, 0) a ps); r = loopSize d e a }
                 in [(cx + r * sin t, cy - r + r * cos t) | i <- [0 .. 40 :: Int], let t = fromIntegral i * pi / 20]
      | otherwise = map (toPixels look) (curvePoints ps bend 40 (e, x))

    -- Beside the line, near its middle first.
    edgeLabel (e, _) = Label k (sizeOf k) (pts !! 20)
      [ beside p (0, 0) (sizeOf k) 3 (s * ny, negate (s * nx))
      | i <- [20, 16, 24, 12, 28, 8, 32], s <- [1, -1]
      , let { p = pts !! i; (x1, y1) = pts !! (i - 1); (x2, y2) = pts !! (i + 1)
            ; len = max 0.001 (sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2))
            -- Run left to right, so that the first choice is above the line.
            ; flipped = if x2 < x1 - 0.01 then -1 else 1
            ; nx = flipped * (x2 - x1) / len; ny = flipped * (y2 - y1) / len } ]
      where k = EdgeName e
            pts = lines' M.! e

-- | The boxes of the spiders and wire ends, and of the labels, in pixels.
svgBoxes :: Look -> Layout -> Diagram -> ([Box], [(String, Box)])
svgBoxes look ps d = (map (nodeBox look ps) (nodes d), [(labelText d (name p), box p) | p <- labelsOf look ps d])
