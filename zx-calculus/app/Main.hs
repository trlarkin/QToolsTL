module Main (main) where

import Control.Exception (IOException, evaluate, try)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.List (isPrefixOf)
import System.Console.Haskeline
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.IO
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
                 (withInterrupt (Just <$> liftIO (forced =<< runLine files repl txt)))
      case reply of
        Nothing -> loop repl (drop 1 queued)
        Just r  -> do
          unless (null (output r)) (outputStrLn (output r))
          unless (finished r) (loop (state r) (drop 1 queued))
  where
    -- Compute here, so that Ctrl-C can stop a long calculation.
    forced r = r <$ evaluate (length (output r))

files :: Files
files = Files
  { readText = \f -> attempt $ withFile f ReadMode $ \h -> do
      hSetEncoding h utf8
      s <- hGetContents h
      s <$ evaluate (length s)
  , writeText = \f s -> attempt $ withFile f WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h s
  , exists = doesFileExist }
  where
    attempt :: IO a -> IO (Either String a)
    attempt act = either (\e -> Left (show (e :: IOException))) Right <$> try act

-- | Command names first, then file names.
completion :: CompletionFunc IO
completion input@(before, _)
  | ' ' `elem` before = completeFilename input
  | otherwise = completeWord Nothing " " (\w -> pure (map simpleCompletion (filter (w `isPrefixOf`) commandNames))) input
