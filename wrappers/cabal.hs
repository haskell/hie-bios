module Main (main) where

import Data.Maybe (fromMaybe)
import GHC.ResponseFile (unescapeArgs)
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs, getEnv, lookupEnv)
import System.Exit (exitWith)
import System.Process (spawnProcess, waitForProcess)
import System.IO (openFile, hClose, hPutStrLn, IOMode(..))

main :: IO ()
main = do
  args <- getArgs
  -- Since cabal 3.18, cabal passes the GHCi arguments in a response file (@path).
  -- Only read that file. Other '@path' arguments, such as '-unit @path', must
  -- stay as they are.
  ghciArgs <- case args of
    ['@':path] -> unescapeArgs <$> readFile path
    _ -> pure args
  -- '--interactive' is not always first: cabal puts '-package-env=-' before it.
  if "--interactive" `elem` ghciArgs
    then do
      output_file <- getEnv "HIE_BIOS_OUTPUT"
      h <- openFile output_file AppendMode
      getCurrentDirectory >>= hPutStrLn h
      mapM_ (hPutStrLn h) ghciArgs
      hClose h
    else do
      ghc_path <- fromMaybe "ghc" <$> lookupEnv "HIE_BIOS_GHC"
      ph <- spawnProcess ghc_path (args)
      code <- waitForProcess ph
      exitWith code
