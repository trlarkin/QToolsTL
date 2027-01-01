-- | A diagram as a TikZ picture. It needs only @\\usepackage{tikz}@.
module ZX.Render.Tikz (renderTikz) where

import Data.List (intercalate)
import qualified Data.Map.Strict as M
import Data.Ratio (denominator, numerator)
import Text.Printf (printf)
import ZX.Diagram
import ZX.Layout
import ZX.Phase
import ZX.Render.Labels hiding (size)
import ZX.Scalar

renderTikz :: Layout -> Diagram -> String
renderTikz ps d = unlines $
  [ "\\begin{tikzpicture}[x=1.5cm, y=1.5cm,"
  , "  zx/.style={draw, rounded corners=2.4mm, minimum size=5mm, inner sep=1.2mm, font=\\footnotesize},"
  , "  Z/.style={zx, fill=green!25}, X/.style={zx, fill=red!35},"
  , "  hadamard/.style={blue, dashed}, port/.style={inner sep=0pt, minimum size=0pt}]" ]
  ++ map node (nodes d)
  ++ map edge (edges d) ++ map outside labels ++ [amount] ++ ["\\end{tikzpicture}"]
  where
    bend = bends ps d
    amount = printf "  \\node[anchor=west] at (%.2f,%.2f) {scalar $=%s$};"
      (minimum (0 : map fst (M.elems ps))) (negate (maximum (0 : map snd (M.elems ps)) + 0.7)) (texScalar (scalar d))
    node (n, v) = printf "  \\node[%s] (%s) at (%.2f,%.2f) {%s};" style (show n) x (negate y) label
      where
        (x, y) = M.findWithDefault (0, 0) n ps
        (style, label) = case v of
          Input _    -> ("port", "")
          Output _   -> ("port", "")
          Spider c p -> (show c, if isZero p || long p then "" else "$" ++ texPhase p ++ "$")

    -- A long phase goes beside its spider. Sizes are in units of 1.5cm.
    long p = length (prettyPhase p) > 4
    labels = placeLabels (Box (0, 0) 1e6 1e6) [Box (at n) 0.42 0.38 | (n, _) <- nodes d]
      (concat [curvePoints ps bend 40 x | x@(_, Edge a b _) <- edges d, a /= b])
      [ Label (texPhase p) s (at n) [beside (at n) (0.42, 0.38) s 0.02 dir | dir <- [(0, -1), (0, 1), (1, -1), (-1, -1), (1, 1), (-1, 1)]]
      | (n, Spider _ p) <- nodes d, long p, let s = (0.12 * fromIntegral (length (prettyPhase p)) + 0.06, 0.24) ]
    at n = M.findWithDefault (0, 0) n ps
    outside q = printf "  \\node[font=\\footnotesize, inner sep=0pt] at (%.2f,%.2f) {$%s$};" x (negate y) (name q)
      where (x, y) = centre (box q)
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

-- | As in @\\frac{1}{2\\sqrt2}\\,e^{i(\\pi/4)}@.
texScalar :: Scalar -> String
texScalar (Scalar k p)
  | isZero p  = size
  | k == 0    = turn
  | otherwise = size ++ "\\," ++ turn
  where
    turn = "e^{i(" ++ texPhase p ++ ")}"
    size = if k >= 0 then root k else "\\frac{1}{" ++ root (negate k) ++ "}"
    root n = case (n `div` 2, odd n) of
      (0, True)  -> "\\sqrt2"
      (m, False) -> show (2 ^ m :: Integer)
      (m, True)  -> show (2 ^ m :: Integer) ++ "\\sqrt2"

-- | As in @3\\mathit{a}\\pi/4+\\pi/2@.
texPhase :: Phase -> String
texPhase p = case phaseTerms p of
  [] -> "0"
  ts -> intercalate "+" (map term ts)
  where
    term ([], a) = tex (showAngle a)
    term (bs, a@(Angle t r))
      | r /= 0    = names ++ "(" ++ tex (showAngle a) ++ ")"
      | otherwise = (if numerator t == 1 then "" else show (numerator t)) ++ names ++ "\\pi"
                    ++ (if denominator t == 1 then "" else "/" ++ show (denominator t))
      where names = concat ["\\mathit{" ++ show b ++ "}" | b <- bs]

-- | @3*pi/4@ as @3\\pi/4@.
tex :: String -> String
tex ('*' : r)       = tex r
tex ('p' : 'i' : r) = "\\pi " ++ tex r
tex (c : r)         = c : tex r
tex []              = []
