module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.List (isPrefixOf)
import System.Console.Haskeline
import System.Environment (getArgs)
import System.IO
import ZX.Files (diskFiles)
import ZX.Repl

main :: IO ()
main = do
  mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  args <- getArgs
  case args of
    []  -> run []
    [f] | not ("-" `isPrefixOf` f) -> run ["load " ++ f]
    _   -> putStrLn "usage: zx [FILE]   (a circuit, an OpenQASM 2 file, or a saved derivation)"
  where
    run first = do
      putStrLn greeting
      runInputT (setComplete completion defaultSettings) (loop initial first)

-- | Run the queued lines, then read from the terminal.
loop :: Repl -> [String] -> InputT IO ()
loop repl queued = do
  input <- case queued of
    (l : _) -> pure (Just (Just l))
    []      -> handleInterrupt (pure (Just Nothing)) (withInterrupt (fmap Just <$> getInputLine "zx> "))
  case input of
    Nothing         -> pure ()   -- end of input
    Just Nothing    -> loop repl []
    Just (Just txt) -> do
      reply <- handleInterrupt (Nothing <$ outputStrLn "Interrupted.")
                 (withInterrupt (Just <$> liftIO (forced =<< runLine diskFiles repl txt)))
      case reply of
        Nothing -> loop repl (drop 1 queued)
        Just r  -> do
          unless (null (output r)) (outputStrLn (output r))
          unless (finished r) (loop (state r) (drop 1 queued))
  where
    -- Compute here, so that Ctrl-C can stop a long calculation.
    forced r = r <$ evaluate (length (output r))

-- | Command names first, then file names.
completion :: CompletionFunc IO
completion input@(before, _)
  | ' ' `elem` before = completeFilename input
  | otherwise = completeWord Nothing " " (\w -> pure (map simpleCompletion (filter (w `isPrefixOf`) commandNames))) input
