module Main (main) where

import Data.Maybe (fromMaybe)
import GHC.ResponseFile (expandResponse)
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs, getEnv, lookupEnv)
import System.Exit (exitWith)
import System.Process (spawnProcess, waitForProcess)
import System.IO (openFile, hClose, hPutStrLn, IOMode(..))

main :: IO ()
main = do
  args <- getArgs
  -- Since cabal 3.18, cabal passes the GHCi arguments in a response file (@path).
  expanded <- expandResponse args
  -- '--interactive' is not always first: cabal puts '-package-env=-' before it.
  if "--interactive" `elem` expanded
    then do
      output_file <- getEnv "HIE_BIOS_OUTPUT"
      h <- openFile output_file AppendMode
      getCurrentDirectory >>= hPutStrLn h
      mapM_ (hPutStrLn h) expanded
      hClose h
    else do
      ghc_path <- fromMaybe "ghc" <$> lookupEnv "HIE_BIOS_GHC"
      ph <- spawnProcess ghc_path (args)
      code <- waitForProcess ph
      exitWith code
