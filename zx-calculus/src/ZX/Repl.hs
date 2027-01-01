-- | The REPL's commands, apart from the terminal itself.
module ZX.Repl
  ( Repl, session, mapSession, quiet, unsaved
  , Display (..), Files (..), Reply (..), initial, greeting, runLine, commandNames
  ) where

import Data.Char (isSpace, toLower)
import Data.List (dropWhileEnd, intercalate, isSuffixOf)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import QTools.Common.Matrix (approxEq, pretty)
import Text.Parsec hiding (Reply)
import ZX.Circuit
import ZX.Circuit.Matrix (circuitMatrixAt)
import ZX.Circuit.Parser
import ZX.Interact (Selection (..), movesAt)
import ZX.Layout (Layout)
import ZX.Parse
import ZX.Render.Svg (renderSvg)
import ZX.Render.Text (drawText, renderText)
import ZX.Render.Tikz (renderTikz)
import ZX.Rewrite
import ZX.Rewrite.Text
import ZX.Phase (Outcome)
import ZX.Semantics (diagramMatrixAt)
import qualified ZX.Session as S

-- | How to show the diagram after each change.
data Display = Text | Svg | Tikz | Off deriving (Eq, Show, Enum, Bounded)

data Repl = Repl
  { session :: Maybe S.Session
  , display :: Display
  , listed  :: Maybe [Rewrite]   -- ^ what @do 3@ refers to; stale after a change
  , unsaved :: Bool
  , asked   :: Maybe String      -- ^ a line that will lose work if typed again
  }

-- | File access, so that tests need no disk.
data Files = Files
  { readText  :: FilePath -> IO (Either String String)
  , writeText :: FilePath -> String -> IO (Either String ())
  , exists    :: FilePath -> IO Bool }

data Reply = Reply { state :: Repl, output :: String, finished :: Bool }

initial :: Repl
initial = Repl Nothing Text Nothing False Nothing

-- | Change how the diagram is drawn, without running a command.
mapSession :: (S.Session -> S.Session) -> Repl -> Repl
mapSession f r = r { session = f <$> session r }

-- | Do not print the diagram after each change.
quiet :: Repl -> Repl
quiet r = r { display = Off }

greeting :: String
greeting = "ZX-calculus. Try: circuit h 0; cx 0 1\nType help for the commands, or quit to leave."

commandNames :: [String]
commandNames = map (concat . take 1 . words . fst) (commandHelp ++ ruleHelp ++ actionHelp)

commandHelp :: [(String, String)]
commandHelp =
  [ ("circuit h 0; cx 0 1", "start from a circuit; alone, print the circuit")
  , ("load FILE", "start from a circuit, OpenQASM 2 file, or saved derivation")
  , ("save FILE", "save the derivation, to load again later")
  , ("show", "show the diagram")
  , ("set display svg", "show it as text, svg, tikz or off after each change")
  , ("export FILE.svg", "write one picture, as .svg, .tex or .tikz")
  , ("tidy", "lay the picture out like a circuit")
  , ("moves", "number the rules that apply; moves n3 or moves e2 for one place")
  , ("fuse e3; unid n2", "rules split by ; are one step, for undo")
  , ("do 3", "apply a move from the last list")
  , ("undo", "take back a step, or several: undo 3")
  , ("redo", "do it again, or several: redo 3")
  , ("expand hopf e2 e5", "list the base rules that an action stands for here")
  , ("history", "list the steps so far")
  , ("matrix", "print the diagram's matrix")
  , ("check", "compare the diagram with the circuit")
  , ("help", "print this")
  , ("quit", "leave") ]

helpText :: String
helpText = intercalate "\n" (["Commands"] ++ table commandHelp ++ ["", "Base rules"] ++ table ruleHelp
                                   ++ ["", "Actions made of base rules"] ++ table actionHelp
                                   ++ ["", "States and measurements in a circuit"] ++ table circuitHelp)
  where table = map (\(a, b) -> "  " ++ pad 23 a ++ b)

circuitHelp :: [(String, String)]
circuitHelp =
  [ ("init 1", "start qubit 1 in |0>; or init 1 |1>, |+>, |->")
  , ("measure 0 -> a", "end qubit 0 and call the result a")
  , ("measurex 0 -> a", "the same in the X basis")
  , ("s 2 if a", "any gate, when a is 1; also: if a and not b, or, xor")
  , ("project 0 <0|", "end qubit 0 with a known result (postselection)") ]

pad :: Int -> String -> String
pad k s = s ++ replicate (max 1 (k - length s)) ' '

data Command
  = Blank | Help | Quit
  | PrintCircuit | NewCircuit Circuit
  | Load FilePath | Save FilePath | Export FilePath
  | Show | ShowSetting | SetDisplay Display | Tidy
  | Moves (Maybe Selection) | Do Int | Undo Int | Redo Int
  | History | Matrix | Check
  | Expand Rewrite
  | Rewrite [Rewrite]

command :: Parser Register Command
command = optional (symbol ':') *> (named <|> pure Blank) <* skipMany separator <* eof
  where
    named = lookAhead (word <?> "command") >>= \name ->
      if M.member name rules then Rewrite <$> rulesP else word >> plainCommand name
    rules = ruleParsers :: M.Map String (Parser () Rewrite)
    plainCommand name =
      M.findWithDefault (unexpected ("command \"" ++ name ++ "\"; type help for the list")) name commands
    commands = M.fromList
      [ ("help", pure Help), ("quit", pure Quit), ("exit", pure Quit)
      , ("circuit", (PrintCircuit <$ eof) <|> NewCircuit <$> circuitBy separator)
      , ("load", Load <$> file), ("save", Save <$> file), ("export", Export <$> file)
      , ("show", pure Show), ("tidy", pure Tidy)
      , ("set", exactWord "display" *> (SetDisplay <$> choice [d <$ exactWord n | (n, d) <- displays]
                                       <|> ShowSetting <$ eof))
      , ("moves", Moves <$> optionMaybe (OnNode <$> nodeId <|> OnEdge <$> edgeId))
      , ("do", Do <$> natural), ("undo", Undo <$> option 1 natural), ("redo", Redo <$> option 1 natural)
      , ("history", pure History), ("expand", Expand <$> oneRewrite), ("matrix", pure Matrix), ("check", pure Check) ]
    exactWord k = try (word >>= \w -> if w == k then pure () else parserZero) <?> k
    file = dropWhileEnd isSpace <$> many1 anyChar <?> "file name"

displays :: [(String, Display)]
displays = [(map toLower (show d), d) | d <- [minBound .. maxBound]]

runLine :: Files -> Repl -> String -> IO Reply
runLine files repl0 line = either say run (runParse command noRegister line)
  where
    run c = case c of
      Blank -> pure (Reply repl0 "" False)
      Help -> say helpText
      Quit -> guarded losing $ pure (Reply repl "" True)
      PrintCircuit -> withSession $ say . renderCircuit . S.circuit
      NewCircuit x -> guarded losing $ begin (S.start x)
      Load f -> guarded losing $ readText files f >>= begin . (>>= S.parse)
      Save f -> withSession $ \s -> guardedWrite f $
        write f (S.render s) (repl { unsaved = False })
      Export f -> withSession $ \s ->
        let to draw = guardedWrite f (write f (draw (S.places s) (S.current s)) repl)
        in if ".svg" `isSuffixOf` f then to renderSvg
           else if any (`isSuffixOf` f) [".tex", ".tikz"] then to renderTikz
           else say "The file name must end in .svg, .tex or .tikz."
      Show -> withSession (\s -> showing (if display repl == Off then Text else display repl) repl s "")
      ShowSetting -> say ("Display: " ++ map toLower (show (display repl))
                          ++ ". Choices: " ++ intercalate ", " (map fst displays) ++ ".")
      SetDisplay way ->
        let repl' = repl { display = way }
        in maybe (pure (Reply repl' ("Display: " ++ map toLower (show way)) False))
                 (\s -> showing way repl' s "") (session repl)
      Tidy -> withSession $ \s -> change (S.tidy s) (unsaved repl) ""
      Moves place -> withSession (moves place)
      Do k -> withSession $ \s -> case listed repl of
        Nothing -> say "Type moves first, to get a fresh list."
        Just ms | k >= 1, k <= length ms -> perform s [ms !! (k - 1)]
                | null ms -> say "The last list was empty."
                | otherwise -> say ("Give a number from 1 to " ++ show (length ms) ++ ".")
      Undo k -> withSession $ travel "undo" S.undo k
      Redo k -> withSession $ travel "redo" S.redo k
      Expand r -> withSession $ \s -> case baseRules r (S.current s) of
        Left e   -> say ("Not valid: " ++ show e ++ ".")
        Right rs -> say (numberedLines (map (renderRewrite . Rule) rs))
      History -> withSession $ \s -> say $ case S.history s of
        [] -> "No steps yet."
        rs -> numberedLines (map renderStep rs)
      Matrix -> withSession $ \s ->
        if tooBig 3 s then say "Too big to print: matrix works up to 3 qubits, with 3 measurements."
        else say (intercalate "\n\n" [ heading ++ pretty (diagramMatrixAt o (S.current s))
                                     | o <- outcomes (S.circuit s)
                                     , let heading = if hasBits s then outcomeText (S.circuit s) o ++ "\n" else "" ])
      Check -> withSession $ \s ->
        if tooBig 6 s then say "Too big: check works up to 6 qubits, or fewer with many measurements."
        else say $ if and [ approxEq (circuitMatrixAt o (S.circuit s)) (diagramMatrixAt o (S.current s))
                          | o <- outcomes (S.circuit s) ]
          then "Equal to the circuit" ++ (if isUnitary (S.circuit s) then "'s unitary" else "")
               ++ (if hasBits s then " for all " ++ show (length (outcomes (S.circuit s))) ++ " measurement outcomes" else "")
               ++ ", scalar included."
          else "NOT equal to the circuit. This is a bug: please save the derivation and report it."
      Rewrite rs -> withSession $ \s -> perform s rs

    -- Any other line cancels a pending confirmation.
    repl = repl0 { asked = Nothing }

    say s = pure (Reply repl s False)
    withSession f = maybe (say "Start with a circuit, for example: circuit h 0; cx 0 1") f (session repl)

    -- Ask before losing work: the same line typed again goes ahead.
    guarded risk act = case risk of
      Just why | asked repl0 /= Just line ->
        pure (Reply repl { asked = Just line } (why ++ " Enter the same line again to go ahead.") False)
      _ -> act
    losing | unsaved repl = Just "This derivation has unsaved steps."
           | otherwise = Nothing
    guardedWrite f act = do
      there <- exists files f
      guarded (if there then Just (f ++ " already exists.") else Nothing) act
    write f text next = do
      r <- writeText files f text
      pure (either (\e -> Reply repl e False) (\_ -> Reply next ("Wrote " ++ f) False) r)

    begin = either say (\s -> change s False "")
    change s dirty note =
      let next = repl { session = Just s, unsaved = dirty, listed = Nothing }
      in showing (display repl) next s note

    perform s rs = case S.rewriteAll rs s of
      Left e   -> say ("Not valid: " ++ show e ++ ".")
      Right s' -> change s' True (renderStep rs)

    travel what go k s = case steps k s of
      (0, _)  -> say ("Nothing to " ++ what ++ ".")
      (n, s') -> change s' (not (null (S.history s'))) (what ++ " " ++ show n)
      where steps :: Int -> S.Session -> (Int, S.Session)
            steps 0 x = (0, x)
            steps i x = maybe (0, x) (\x' -> let (n, y) = steps (i - 1) x' in (n + 1, y)) (go x)

    moves place s = pure (Reply repl { listed = Just ms } text False)
      where
        d = S.current s
        ms = maybe (validRewrites d) (movesAt d) place
        text = if null ms then "No rule applies there."
               else numberedLines [pad 16 (renderRewrite r) ++ describeRewrite d r | r <- ms]

    showing way next s note = case way of
      Off  -> done note
      Text -> done (note' ++ maybe "" (++ "\n\n") (drawText ps d) ++ renderText d)
      Tikz -> done (note' ++ renderTikz ps d)
      Svg  -> do
        a <- writeText files (viewName ++ ".svg") (renderSvg ps d)
        b <- writeText files (viewName ++ ".html") viewPage
        done (note' ++ either id (const ("Drew " ++ viewName ++ ".svg. Open " ++ viewName
                                         ++ ".html in a browser to follow along.")) (a >> b))
      where d = S.current s
            ps = S.places s :: Layout
            note' = if null note then "" else note ++ "\n"
            done text = pure (Reply next text False)

    -- Each measurement doubles the number of matrices.
    tooBig k s = qubitCount (S.circuit s) > k || qubitCount (S.circuit s) + length (circuitBits (S.circuit s)) > k + 3
    hasBits = not . null . circuitBits . S.circuit

-- | Such as @a=0 b=1@.
outcomeText :: Circuit -> Outcome -> String
outcomeText c o = unwords [show b ++ "=" ++ (if Set.member b o then "1" else "0") | b <- circuitBits c]

numberedLines :: [String] -> String
numberedLines xs = intercalate "\n" [pad 5 (show i ++ ".") ++ x | (i, x) <- zip [1 :: Int ..] xs]

viewName :: String
viewName = "zx-view"

-- | A page that reloads the picture every half second.
viewPage :: String
viewPage = unlines
  [ "<!DOCTYPE html><meta charset=\"utf-8\"><title>ZX diagram</title>"
  , "<body style=\"margin:0;background:#fff\"><img id=\"d\" alt=\"ZX diagram\" style=\"max-width:100%\">"
  , "<script>"
  , "const d = document.getElementById('d');"
  , "function load() { const i = new Image(); i.onload = () => { d.src = i.src; };"
  , "  i.src = '" ++ viewName ++ ".svg?' + Date.now(); }"
  , "load(); setInterval(load, 500);"
  , "</script>" ]
