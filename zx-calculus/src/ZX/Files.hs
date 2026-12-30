-- | Files on disk, as UTF-8. Errors come back as text.
module ZX.Files (diskFiles) where

import Control.Exception (IOException, evaluate, try)
import System.Directory (doesFileExist)
import System.IO
import ZX.Repl (Files (..))

diskFiles :: Files
diskFiles = Files
  { readText = \f -> attempt $ withFile f ReadMode $ \h -> do
      hSetEncoding h utf8
      s <- hGetContents h
      s <$ evaluate (length s)
  , writeText = \f s -> attempt $ withFile f WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h s
  , exists = doesFileExist }
  where
    attempt :: IO a -> IO (Either String a)
    attempt act = either (\e -> Left (show (e :: IOException))) Right <$> try act
