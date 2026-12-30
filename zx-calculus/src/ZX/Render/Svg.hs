-- | A diagram as an SVG picture: Z green, X red, Hadamard edges blue and
-- dashed. Nodes and edges carry the ids that the commands use.
module ZX.Render.Svg (renderSvg) where

import qualified Data.Map.Strict as M
import Text.Printf (printf)
import ZX.Diagram
import ZX.Layout
import ZX.Phase

renderSvg :: Layout -> Diagram -> String
renderSvg ps d = unlines $
  [ printf "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %.0f %.0f\" width=\"%.0f\" height=\"%.0f\" font-family=\"sans-serif\" text-anchor=\"middle\">" w h w h
  , "<rect width=\"100%\" height=\"100%\" fill=\"#ffffff\"/>" ]
  ++ map edgeLine (edges d) ++ map edgeLabel (edges d) ++ map node (nodes d) ++ ["</svg>"]
  where
    unit = 115 :: Double
    margin = 60
    xs = 0 : map fst (M.elems ps)
    ys = 0 : map snd (M.elems ps)
    w = (maximum xs - minimum xs) * unit + 2 * margin
    h = (maximum ys - minimum ys) * unit + 2 * margin
    at n = scale (M.findWithDefault (0, 0) n ps)
    scale (x, y) = ((x - minimum xs) * unit + margin, (y - minimum ys) * unit + margin)
    bend = bends ps d

    controlOf e x = scale (control ps (M.findWithDefault 0 e bend) x)

    edgeLine :: (EdgeId, Edge) -> String
    edgeLine (e, x@(Edge a b k))
      | a == b = printf "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"%.1f\" fill=\"none\" %s/>" x1 (y1 - loopRadius e a) (loopRadius e a) (stroke k)
      | otherwise = printf "<path d=\"M%.1f %.1f Q%.1f %.1f %.1f %.1f\" fill=\"none\" %s/>" x1 y1 cx cy x2 y2 (stroke k)
      where (x1, y1) = at a
            (x2, y2) = at b
            (cx, cy) = controlOf e x
    stroke k = case k of
      Plain    -> "stroke=\"#333333\" stroke-width=\"2\""
      Hadamard -> "stroke=\"#1f6feb\" stroke-width=\"2.5\" stroke-dasharray=\"7 4\"" :: String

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
      Input q    -> text (x - 28) (y + 5) 13 "#333333" ("in " ++ show q) ++ dot
      Output q   -> text (x + 30) (y + 5) 13 "#333333" ("out " ++ show q) ++ dot
      Spider c p ->
        let label = if isZero p then "" else prettyPhase p
            rx = max 16 (4.2 * fromIntegral (length label) + 6) :: Double
            fill = case c of { Z -> "#b7e4c0"; X -> "#f2a19b" } :: String
        in printf "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"32\" rx=\"16\" fill=\"%s\" stroke=\"#333333\" stroke-width=\"1.5\"/>" (x - rx) (y - 16) (2 * rx) fill
           ++ text x (y + 5) 13 "#111111" label ++ text (x + 20) (y + 26) 11 "#777777" (show n)
      where (x, y) = at n
            dot = printf "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"3.5\" fill=\"#333333\"/>" x y

    text :: Double -> Double -> Int -> String -> String -> String
    text _ _ _ _ "" = ""
    text x y size colour s =
      printf "<text x=\"%.1f\" y=\"%.1f\" font-size=\"%d\" stroke=\"#ffffff\" stroke-width=\"%d\" paint-order=\"stroke\" fill=\"%s\">%s</text>" x y size (if size < 13 then 3 else 0 :: Int) colour s
