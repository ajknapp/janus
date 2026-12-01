module Main (main) where

import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import E2E.Discovery (discoverRepoRoot)
import E2E.SelfTest (runMockMode, runSelfTest)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("--internal-mock-mode" : mode : rest) -> runMockMode mode rest
    _ -> do
      repoRoot <- discoverRepoRoot Nothing
      ok <- runSelfTest repoRoot
      exitWith (if ok then ExitSuccess else ExitFailure 1)
