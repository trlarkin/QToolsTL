-- | A local web page for sliding spiders around. "ZX.Interact" decides what a
-- slide or a circle means and "ZX.Repl" makes every change, so this module only shows
-- things and passes events on.
module Main (main) where

import Control.Concurrent.MVar
import Control.Exception (evaluate)
import Control.Monad (forM, void, when)
import Data.Char (toUpper)
import Data.List (delete, isPrefixOf)
import qualified Data.Map.Strict as M
import qualified Graphics.UI.Threepenny as UI
import Graphics.UI.Threepenny.Core hiding (delete, title)
import System.Environment (getArgs, lookupEnv)
import System.IO
import System.Timeout (timeout)
import ZX.Diagram
import ZX.Files (diskFiles)
import ZX.Interact
import ZX.Layout (Point, clearSpot)
import ZX.Render.Svg
import ZX.Render.Text (renderNode, renderScalar)
import ZX.Repl
import ZX.Rewrite (Rewrite (..), Rule (ColourChange))
import ZX.Rewrite.Text (renderStep, sentence)
import qualified ZX.Session as S

data Gui = Gui
  { repl     :: Repl
  , selected :: Maybe Picked
  , pointer  :: Pointer
  , arrange  :: Bool       -- ^ move nodes freely, for looks only
  , stale    :: Bool       -- ^ the picture is behind the pointer
  , splitOff :: [EdgeId]   -- ^ legs ticked for unfuse
  , view     :: Frame
  , scaling  :: Double     -- ^ how large the diagram is shown, 1 for normal
  , fitting  :: Bool       -- ^ keep the whole diagram in the window
  , messages :: [String]   -- ^ newest first
  }

data Picked = One Selection | Group [NodeId]

-- | What the mouse button is doing.
data Pointer
  = Up
  | Holding NodeId Point Point Bool
    -- ^ the node, the pointer's offset from it, where the node is wanted, and
    -- whether it has moved enough not to be a click
  | Circling [Point]

main :: IO ()
main = do
  mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  args <- getArgs
  case args of
    []  -> run Nothing
    [f] | not ("-" `isPrefixOf` f) -> run (Just f)
    _   -> putStrLn "usage: zx-gui [FILE]   (a circuit, an OpenQASM 2 file, or a saved derivation)"
  where
    run file = do
      let fresh = Gui (quiet initial) Nothing Up False False [] (Frame 0 0 9 4) 1 False []
      -- One state for the program, so reloading the page keeps the work.
      gui <- newMVar =<< maybe pure (\f -> execute ("load " ++ f)) file fresh
      port <- maybe "8023" id <$> lookupEnv "PORT"
      putStrLn ("Open http://127.0.0.1:" ++ port ++ " in a browser. Press Ctrl-C here to stop.")
      hFlush stdout
      startGUI defaultConfig { jsLog = const (pure ()) } (page gui)

-- | Run a REPL command and log it.
execute :: String -> Gui -> IO Gui
execute line g = do
  answer <- timeout 10000000 $ do
    r <- runLine diskFiles (repl g) line
    r <$ evaluate (length (output r))
  pure . refit $ case answer of
    Nothing -> g { messages = "Stopped after 10 seconds." : echo }
    Just r  -> g { repl = state r, selected = Nothing, splitOff = []
                 , messages = [answerTo r | answerTo r `notElem` ["", line]] ++ echo }
  where
    echo = ("> " ++ line) : messages g
    answerTo r | finished r = "Close this tab, and press Ctrl-C in the terminal, to leave."
               | otherwise = output r

-- | Show the whole diagram. Not used during a drag, so the page holds still.
refit :: Gui -> Gui
refit g = case session (repl g) of
  Nothing -> g
  Just s  -> let f = fitFrame (S.places s)
             in g { view = f { frameWidth = max 8 (frameWidth f), frameHeight = max 4 (frameHeight f) } }

page :: MVar Gui -> Window -> UI ()
page gui w = void $ do
  _ <- pure w # set UI.title "ZX calculus"
  css <- mkElement "style" # set html styles
  _ <- getHead w #+ [element css]

  -- Mouse positions are measured from the corner of the canvas. So the canvas
  -- must move when the view scrolls, and the box around it does the scrolling.
  canvas  <- UI.div # set UI.id_ "canvas"
  view'   <- UI.div # set UI.id_ "view" #+ [element canvas]
  status  <- UI.div # set UI.id_ "status"
  side    <- UI.div # set UI.id_ "side"
  logArea <- UI.pre # set UI.id_ "log"
  entry   <- UI.input # set UI.id_ "entry" # set (attr "placeholder") "Type a command, such as: circuit h 0; cx 0 1   (help lists them all)"
                      # set (attr "autocomplete") "off"
  size    <- UI.button # set text "100%" # set (attr "title") "Normal size"
  whole   <- UI.button # set text "Fit" # set (attr "title") "Keep the whole diagram in view"
  bar     <- UI.div # set UI.id_ "bar" #+ [UI.span # set text "ZX calculus"]

  let
    -- One event at a time, from the page or from the timer.
    change :: (Gui -> UI Gui) -> UI ()
    change f = liftIO (modifyMVar_ gui (runUI w . f))

    command :: String -> UI ()
    command line = change $ \g -> do
      g' <- liftIO (execute line g)
      drawAll g'

    drawAll g0 = do
      g <- fit g0
      g <$ (draw g >> drawSide g >> drawLog g)

    -- Scroll position and size of the view, in pixels.
    viewBox :: UI ((Double, Double), (Double, Double))
    viewBox = do
      answer <- callFunction (ffi "[%1.scrollLeft, %1.scrollTop, %1.offsetWidth, %1.offsetHeight].join(' ')" view')
      pure $ case map read (words answer) of
        [x, y, wide, high] -> ((x, y), (wide, high))
        _ -> ((0, 0), (0, 0))

    -- Small diagrams are not enlarged.
    fit g | not (fitting g) = pure g
          | otherwise = do
      (_, (wide, high)) <- viewBox
      let f = view g
          s = minimum [1, (wide - 1) / (unit * frameWidth f), (high - 1) / (unit * frameHeight f)]
      pure g { scaling = max smallest s }

    -- Change the size and keep the middle of the view where it is.
    resize f = change $ \g -> do
      ((x, y), (wide, high)) <- viewBox
      let g' = g { scaling = max smallest (min 4 (f (scaling g))), fitting = False }
          r = scaling g' / scaling g
      draw g'
      runFunction (ffi "%1.scrollTo(%2, %3)" view' ((x + wide / 2) * r - wide / 2) ((y + high / 2) * r - high / 2))
      pure g'
    smallest = 0.05

    draw g = case session (repl g) of
      Nothing -> void $ element canvas # set html
        "<p class='hint'>Start with a circuit: type one below, or pick an example on the right.</p>"
      Just s -> do
        let (shown, look, note) = picture g s
        void $ element canvas # set html (renderSvgWith look (S.places shown) (S.current shown))
        void $ element status # set text note
        void $ element size # set text (show (round (100 * scaling g) :: Int) ++ "%")
        void $ element whole # set UI.class_ (if fitting g then "on" else "")

    drawLog g = do
      void $ element logArea # set text (unlines (reverse (take 200 (messages g))))
      runFunction (ffi "$(%1).scrollTop($(%1)[0].scrollHeight)" logArea)

    button label line = do
      b <- UI.button # set text label
      on UI.click b (const (command line))
      pure b

    moveButtons rs = forM rs $ \(label, r) -> button label (renderStep r)

    drawSide g = do
      parts <- case (session (repl g), selected g) of
        (Nothing, _) -> do
          bs <- mapM (\(label, c) -> button label ("circuit " ++ c)) examples
          heading "Examples" bs
        (Just s, Just (One x)) -> do
          let d = S.current s
              buttonsFor keep = moveButtons [(sentence d r, [r]) | r <- movesAt d x, keep r]
          title' <- heading (describe d x) []
          base <- titled "Base rules" =<< buttonsFor isBase
          composite <- titled "Actions made of base rules" =<< buttonsFor (not . isBase)
          let top' = title' ++ base ++ composite
          extra <- case x of
            OnNode n | Just (Spider _ _) <- lookupNode n d -> splitForm g d n
            _ -> pure []
          pure (top' ++ extra)
        (Just s, Just (Group ns)) -> do
          let options = groupMoves (S.current s) ns
          bs <- moveButtons options
          none <- mapM (\t -> UI.p # set text t) ["No rule fits this group." | null options]
          heading ("Group: " ++ unwords (map show ns)) (bs ++ none)
        (Just _, Nothing) -> heading "Slide, click, circle" =<< mapM (\t -> UI.p # set text t)
          [ "Drag a spider along its lines. Let go on top of a neighbour to fuse, or carry on past it to pass through."
          , "Click a spider or an edge to see every rule that fits it."
          , "Double-click a spider to change its colour."
          , "Drag around a group, starting on empty space, to see what can be done with it."
          , "Turn on Arrange to move things freely without changing the diagram." ]
      steps <- case session (repl g) of
        Nothing -> pure []
        Just s  -> do
          items <- mapM (\r -> UI.li # set text (renderStep r)) (S.history s)
          list <- mkElement "ol" #+ map element items
          amount <- UI.p # set text ("Scalar: " ++ renderScalar (scalar (S.current s)))
          (++) <$> heading ("Steps (" ++ show (length items) ++ ")"
                             ++ (if unsaved (repl g) then ", not saved" else "")) [list]
               <*> pure [amount]
      void $ element side # set children (parts ++ steps)

    titled label body = if null body then pure [] else heading label body
    isBase r = case r of { Rule _ -> True; Action _ -> False }

    heading label body = do
      h <- UI.h3 # set text label
      pure (h : body)

    -- Unfuse needs to know which legs to take and how much phase.
    splitForm g d n = do
      let legs = [e | (e, Edge a b _) <- incident n d, a /= b]
      picks <- forM legs $ \e -> do
        b <- UI.button # set text (show e) # set UI.class_ (if e `elem` splitOff g then "leg on" else "leg")
        on UI.click b $ const $ change $ \g' -> do
          let g'' = g' { splitOff = if e `elem` splitOff g' then delete e (splitOff g') else e : splitOff g' }
          g'' <$ drawSide g''
        pure b
      amount <- UI.input # set (attr "placeholder") "phase, such as pi/4" # set UI.id_ "phase"
      go <- UI.button # set text "Split off"
      on UI.click go $ const $ do
        p <- get value amount
        g' <- liftIO (readMVar gui)
        command (unwords ("unfuse" : show n : map show (reverse (splitOff g')) ++ [p]))
      choices <- UI.div #+ map element picks
      heading "Split off a spider with these legs" [choices, amount, go]

    point (x, y) g = (x / u + left (view g), y / u + top (view g)) :: Point
      where u = unit * scaling g

  -- Buttons and the command line
  bs <- mapM (uncurry button) [("Undo", "undo"), ("Redo", "redo"), ("Tidy", "tidy"), ("Check", "check")]
  free <- UI.button # set text "Arrange"
  on UI.click free $ const $ change $ \g -> do
    let g' = g { arrange = not (arrange g) }
    g' <$ (element free # set UI.class_ (if arrange g' then "on" else ""))
  smaller <- UI.button # set text "−" # set (attr "title") "Zoom out"
  larger  <- UI.button # set text "+" # set (attr "title") "Zoom in"
  on UI.click smaller (const (resize (/ 1.25)))
  on UI.click larger (const (resize (* 1.25)))
  on UI.click size (const (resize (const 1)))
  on UI.click whole $ const $ change $ \g -> drawAll g { fitting = not (fitting g) }
  _ <- element bar #+ map element (bs ++ [free, smaller, size, larger, whole])
  on UI.keydown entry $ \key -> when (key == 13) $ do
    line <- get value entry
    when (any (/= ' ') line) $ do
      void $ element entry # set value ""
      command line

  -- The mouse
  on UI.mousedown canvas $ \at -> change $ \g -> pure $ case session (repl g) of
    Nothing -> g
    Just s -> g { pointer = start } where
      p = point at g
      start = case nodeAt (S.places s) p of
        Just n | Just q <- M.lookup n (S.places s) -> Holding n (p `less` q) q False
        _ -> Circling [p]
  -- Only note the position here. The timer draws the newest one, so a slow
  -- browser skips frames and does not fall behind.
  on UI.mousemove canvas $ \at -> liftIO $ modifyMVar_ gui $ \g -> pure (follow (point at g) g)
  on UI.mouseup canvas $ \at -> change $ \g -> case session (repl g) of
    Just s -> do
      g' <- liftIO (letGo s (follow (point at g) g))
      drawAll g' { pointer = Up, stale = False }
    Nothing -> pure g
  -- The first of the two clicks has selected the spider.
  on (domEvent "dblclick") canvas $ const $ change $ \g -> case (session (repl g), selected g) of
    (Just s, Just (One (OnNode n))) | Just (Spider _ _) <- lookupNode n (S.current s) -> do
      g' <- if arrange g
        then pure g { messages = "Turn off Arrange to change colours." : messages g }
        else liftIO (execute (renderStep [Rule (ColourChange n)]) g)
      drawAll g'
    _ -> pure g
  on UI.leave canvas $ const $ change $ \g -> case pointer g of
    Up -> pure g
    _  -> let g' = g { pointer = Up, stale = False } in g' <$ draw g'

  clock <- UI.timer # set UI.interval 20
  on UI.tick clock $ const $ change $ \g -> if stale g
    then g { stale = False } <$ draw g
    else pure g
  UI.start clock
  on UI.disconnect w (const (UI.stop clock))

  center <- UI.div # set UI.id_ "center" #+ map element [view', status, logArea, entry]
  _ <- getBody w #+ [element bar, UI.div # set UI.id_ "main" #+ [element center, element side]]
  -- A reload can interrupt a drag.
  change $ \g -> drawAll g { pointer = Up, stale = False }
  _ <- element free # set UI.class_ ""
  change $ \g -> pure g { arrange = False }
  UI.setFocus entry

-- | Take the pointer to a new place.
follow :: Point -> Gui -> Gui
follow p g = case pointer g of
  Up -> g
  Circling ps -> g { pointer = Circling (p : ps), stale = True }
  Holding n grip start strayed ->
    let q = p `less` grip
    in g { pointer = Holding n grip q (strayed || far q), stale = True }
    where far q = let (x, y) = q `less` start in not strayed && x * x + y * y > 0.0004

less :: Point -> Point -> Point
less (a, b) (c, d) = (a - c, b - d)

-- | Let go of the mouse button.
letGo :: S.Session -> Gui -> IO Gui
letGo s g = case pointer g of
  Up -> pure g
  Circling ps -> pure g { splitOff = [], selected = case inside (S.places s) ps of
    [] -> One . OnEdge <$> edgeAt (S.places s) (S.current s) (last ps)
    ns -> Just (Group ns) }
  Holding n _ _ False -> pure g { selected = Just (One (OnNode n)), splitOff = [] }
  Holding n _ q True
    | arrange g -> place (S.moveNode n (clearSpot (M.delete n (S.places s)) q))
    | otherwise -> case slide (S.current s) (S.places s) n q of
        Slide _ (Stuck why) -> pure g { messages = ("Not moved: " ++ why ++ ".") : messages g }
        sl@(Slide _ Rest) -> place (preview n sl)
        Slide _ (Change _ rs spots) -> do
          g' <- execute (renderStep rs) g
          pure (refit g' { repl = mapSession (\x -> S.spaceOut (foldr (uncurry S.moveNode) x spots)) (repl g') })
  where place f = pure (refit g { repl = mapSession f (repl g) })

-- | The session to draw, how to mark it, and a note under it. While a spider
-- is held, this is what letting go would give.
picture :: Gui -> S.Session -> (S.Session, Look, String)
picture g s = case pointer g of
  Holding n _ q True
    | arrange g -> (S.moveNode n q s, look (M.singleton n Selected), "")
    | otherwise ->
        let sl = slide (S.current s) (S.places s) n q
            after = preview n sl s
        in case effect sl of
          Rest            -> (after, look (M.singleton n Selected), "")
          Stuck why       -> (after, look (M.singleton n Refuses), capital why ++ ".")
          Change what _ _ -> (after, look (M.fromList [(m, Accepts) | m <- changed after]), "Let go to " ++ what ++ ".")
  Holding n _ _ False -> (s, look (M.singleton n Selected), "")
  Circling ps -> (s, (look (M.fromList [(n, Selected) | n <- inside (S.places s) ps])) { lasso = ps }, "")
  Up -> case selected g of
    Just (One (OnNode n)) -> (s, look (M.singleton n Selected), "")
    Just (One (OnEdge e)) -> (s, (look M.empty) { selectedEdge = Just e }, "")
    Just (Group ns)       -> (s, look (M.fromList [(n, Selected) | n <- ns]), "")
    Nothing               -> (s, look M.empty, "")
  where
    look marks = Look (view g) marks Nothing [] (scaling g)
    -- Nodes that are new or that carry something else now.
    changed after = [n | (n, x) <- nodes (S.current after), lookupNode n (S.current s) /= Just x]
    -- An id such as n2 keeps its small letter.
    capital t = case t of
      (c : c' : cs) | c' `notElem` ['0' .. '9'] -> toUpper c : c' : cs
      _ -> t

-- | Button labels and circuits.
examples :: [(String, String)]
examples = [(c, c) | c <- ["cx 0 1; cx 0 1", "h 0; cx 0 1", "x 0; cx 0 1; rz(pi/4) 1; cx 0 1", "ccx 0 1 2"]]
  ++ [("Teleportation", "init 1; init 2; h 1; cx 1 2; cx 0 1; h 0; measure 0 -> a; measure 1 -> b; x 2 if b; z 2 if a")
     , ("T gate injection", "init 1 |+>; t 1; cx 0 1; measure 1 -> a; s 0 if a")]

describe :: Diagram -> Selection -> String
describe d x = case x of
  OnNode n -> show n ++ ", " ++ maybe "" renderNode (lookupNode n d)
  OnEdge e -> show e ++ (case lookupEdge e d of
    Just (Edge a b k) -> ", " ++ show k ++ " edge from " ++ show a ++ " to " ++ show b
    Nothing -> "")

styles :: String
styles = unlines
  [ "body { margin: 0; font: 15px sans-serif; color: #1f2937; background: #f3f4f6; height: 100vh; display: flex; flex-direction: column; }"
  , "#bar { display: flex; gap: 8px; align-items: center; padding: 8px 12px; background: #fff; border-bottom: 1px solid #d1d5db; }"
  , "#bar span { font-weight: bold; margin-right: 12px; }"
  , "#main { flex: 1; display: flex; min-height: 0; }"
  , "#center { flex: 1; display: flex; flex-direction: column; min-width: 0; }"
  , "#view { flex: 1; overflow: auto; background: #fff; }"
  , "#canvas { width: max-content; min-width: 100%; min-height: 100%; user-select: none; cursor: default; }"
  , "#canvas svg { display: block; }"
  , "#status { height: 22px; padding: 4px 12px; background: #fff; }"
  , "#log { height: 130px; margin: 0; padding: 8px 12px; overflow: auto; background: #111827; color: #e5e7eb; font-size: 13px; }"
  , "#entry { padding: 10px 12px; border: 0; border-top: 1px solid #374151; background: #1f2937; color: #fff; font: 14px monospace; outline-offset: -2px; }"
  , "#side { width: 290px; overflow: auto; padding: 4px 14px; background: #fff; border-left: 1px solid #d1d5db; }"
  , "#side button { display: block; width: 100%; margin: 6px 0; text-align: left; }"
  , "#side button.leg { display: inline-block; width: auto; margin-right: 6px; }"
  , "#side input { width: 100%; box-sizing: border-box; padding: 6px; }"
  , ".on { background: #fde68a !important; }"
  , "button { padding: 6px 10px; border: 1px solid #9ca3af; border-radius: 6px; background: #f9fafb; font: inherit; cursor: pointer; }"
  , "button:hover { background: #e5e7eb; }"
  , "h3 { font-size: 15px; margin: 14px 0 6px; }"
  , ".hint { padding: 40px; }" ]
