-- | A diagram as a TikZ picture. It needs only @\\usepackage{tikz}@.
module ZX.Render.Tikz (renderTikz) where

import Data.List (intercalate)
import qualified Data.Map.Strict as M
import Text.Printf (printf)
import ZX.Diagram
import ZX.Layout
import ZX.Phase

renderTikz :: Layout -> Diagram -> String
renderTikz ps d = unlines $
  [ "\\begin{tikzpicture}[x=1.5cm, y=1.5cm,"
  , "  zx/.style={draw, rounded corners=2.4mm, minimum size=5mm, inner sep=1.2mm, font=\\footnotesize},"
  , "  Z/.style={zx, fill=green!25}, X/.style={zx, fill=red!35},"
  , "  hadamard/.style={blue, dashed}, port/.style={inner sep=0pt, minimum size=0pt}]" ]
  ++ map node (nodes d)
  ++ map edge (edges d) ++ ["\\end{tikzpicture}"]
  where
    bend = bends ps d
    node (n, v) = printf "  \\node[%s] (%s) at (%.2f,%.2f) {%s};" style (show n) x (negate y) label
      where
        (x, y) = M.findWithDefault (0, 0) n ps
        (style, label) = case v of
          Input _    -> ("port", "")
          Output _   -> ("port", "")
          Spider c p -> (show c, if isZero p then "" else "$" ++ texPhase p ++ "$")
    edge (e, Edge a b k) = printf "  \\draw[%s] (%s) %s (%s);" style (show a) path (show b)
      where
        style = case k of { Plain -> ""; Hadamard -> "hadamard" } :: String
        out = M.findWithDefault 0 e bend
        (x1, y1) = M.findWithDefault (0, 0) a ps
        (x2, y2) = M.findWithDefault (0, 0) b ps
        len = max 0.1 (sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2))
        -- TikZ bends by angle; this one gives about the same height.
        angle = min 80 (atan (2 * abs out / len) * 180 / pi) :: Double
        path | a == b    = "to[loop above]"
             | out == 0  = "--"
             | otherwise = printf "to[bend %s=%.0f]" (if out > 0 then "left" else "right" :: String) angle :: String

-- | Bits first, as in @a\\pi+\\pi/4@.
texPhase :: Phase -> String
texPhase p = case phaseParts p of
  ([], a) -> tex (showAngle a)
  (bs, a) -> intercalate "+" (["\\mathit{" ++ show b ++ "}\\pi" | b <- bs] ++ [tex (showAngle a) | a /= mempty])

-- | @3*pi/4@ as @3\\pi/4@.
tex :: String -> String
tex ('*' : r)       = tex r
tex ('p' : 'i' : r) = "\\pi " ++ tex r
tex (c : r)         = c : tex r
tex []              = []
