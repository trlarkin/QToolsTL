-- | A diagram as an SVG picture: Z green, X red, Hadamard edges blue and
-- dashed. Nodes and edges carry the ids that the commands use.
module ZX.Render.Svg
  ( renderSvg
  , Frame (..), fitFrame, unit
  , Mark (..), Look (..), renderSvgWith
  ) where

import qualified Data.Map.Strict as M
import Text.Printf (printf)
import ZX.Diagram
import ZX.Layout
import ZX.Phase

renderSvg :: Layout -> Diagram -> String
renderSvg ps = renderSvgWith (Look (fitFrame ps) M.empty Nothing []) ps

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
                 }

renderSvgWith :: Look -> Layout -> Diagram -> String
renderSvgWith look ps d = unlines $
  [ printf "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %.0f %.0f\" width=\"%.0f\" height=\"%.0f\" font-family=\"sans-serif\" text-anchor=\"middle\">" w h w h
  , "<rect width=\"100%\" height=\"100%\" fill=\"#ffffff\"/>" ]
  ++ map edgeLine (edges d) ++ map edgeLabel (edges d) ++ map node (nodes d) ++ loop ++ ["</svg>"]
  where
    w = frameWidth (frame look) * unit
    h = frameHeight (frame look) * unit
    at n = scale (M.findWithDefault (0, 0) n ps)
    scale (x, y) = ((x - left (frame look)) * unit, (y - top (frame look)) * unit)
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
    loopRadius :: EdgeId -> NodeId -> Double
    loopRadius e a = 22 + 7 * fromIntegral (length [() | (f, Edge p q _) <- incident a d, p == q, f < e])

    edgeLabel (e, edge@(Edge a b _)) = text (x + 9) (y - 6) 11 "#777777" (show e)
      where (x1, y1) = at a
            (x2, y2) = at b
            (cx, cy) = controlOf e edge
            (x, y) | a == b = (x1 + loopRadius e a, y1 - 2 * loopRadius e a)
                   | otherwise = ((x1 + 2 * cx + x2) / 4, (y1 + 2 * cy + y2) / 4)

    node (n, v) = case v of
      Input q    -> text (x - 28) (y + 5) 13 "#333333" ("in " ++ show q) ++ dot ++ ring n x y 8
      Output q   -> text (x + 30) (y + 5) 13 "#333333" ("out " ++ show q) ++ dot ++ ring n x y 8
      Spider c p ->
        let label = if isZero p then "" else prettyPhase p
            rx = max 16 (4.2 * fromIntegral (length label) + 6) :: Double
            fill = case c of { Z -> "#b7e4c0"; X -> "#f2a19b" } :: String
        in printf "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"32\" rx=\"16\" fill=\"%s\" stroke=\"#333333\" stroke-width=\"1.5\"/>" (x - rx) (y - 16) (2 * rx) fill
           ++ text x (y + 5) 13 "#111111" label ++ text (x + 20) (y + 26) 11 "#777777" (show n) ++ ring n x y rx
      where (x, y) = at n
            dot = printf "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"3.5\" fill=\"#333333\"/>" x y

    text :: Double -> Double -> Int -> String -> String -> String
    text _ _ _ _ "" = ""
    text x y size colour s =
      printf "<text x=\"%.1f\" y=\"%.1f\" font-size=\"%d\" stroke=\"#ffffff\" stroke-width=\"%d\" paint-order=\"stroke\" fill=\"%s\">%s</text>" x y size (if size < 13 then 3 else 0 :: Int) colour s
