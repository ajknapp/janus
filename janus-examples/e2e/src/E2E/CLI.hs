module E2E.CLI
  ( CliOpts(..)
  , runCLI
  , allRegisteredChecks
  ) where

import Control.Monad (forM)
import Data.List (intercalate)
import Options.Applicative
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode(..), exitWith)
import E2E.Discovery (discoverRepoRoot)
import E2E.SelfTest (runMockMode, runSelfTest)
import E2E.Tiers.Tier1 (tier1Checks)
import E2E.Tiers.Tier2 (tier2Checks)
import E2E.Tiers.Tier3 (tier3Checks)
import E2E.Tiers.Tier4 (tier4Checks)
import E2E.Types
  ( CheckStatus(..)
  , TestCheck(..)
  , Tier(..)
  , checkMatchesFilter
  , isPass
  , mkTestEnv
  , tierNum
  )

data CliOpts = CliOpts
  { optTiers :: ![Int]
  , optAll :: !Bool
  , optOnly :: ![String]
  , optBinDir :: !(Maybe FilePath)
  , optRepoRoot :: !(Maybe FilePath)
  , optTimeout :: !(Maybe Int)
  , optList :: !Bool
  , optSelfTest :: !Bool
  , optInternalMockMode :: !(Maybe String)
  } deriving (Show)

parseOpts :: Parser CliOpts
parseOpts =
  CliOpts
    <$> many
      ( option
          auto
          ( long "tier"
              <> metavar "1|2|3|4"
              <> help "Run a specific test tier (repeatable)"
          )
      )
    <*> switch (long "all" <> help "Run all 4 tiers (default when no --tier/--harness-self-test)")
    <*> many
      ( strOption
          ( long "only"
              <> metavar "SLUG|ID"
              <> help "Filter checks by feature slug (e.g. mandelbrot, 0a) or check ID"
          )
      )
    <*> optional
      ( strOption
          ( long "bin-dir"
              <> metavar "DIR"
              <> help "Directory containing built janus-example-<slug> binaries"
          )
      )
    <*> optional
      ( strOption
          ( long "repo-root"
              <> metavar "DIR"
              <> help "Path to janus repository root (auto-detected if omitted)"
          )
      )
    <*> optional
      ( option
          auto
          ( long "timeout"
              <> metavar "SECS"
              <> help "Per-subprocess timeout in seconds (default: 120, or 300 for Tier 4)"
          )
      )
    <*> switch (long "list" <> help "List all registered E2E checks by tier and feature")
    <*> switch (long "harness-self-test" <> help "Run offline parser, isolation, and subprocess probe self-tests")
    <*> optional
      ( strOption
          ( long "internal-mock-mode"
              <> metavar "MODE"
              <> internal
          )
      )

allRegisteredChecks :: [TestCheck]
allRegisteredChecks = tier1Checks ++ tier2Checks ++ tier3Checks ++ tier4Checks

printCheckList :: [TestCheck] -> IO ()
printCheckList chks = do
  let countTier t = length [c | c <- chks, tcTier c == t]
  putStrLn
    ( "Registered checks: total="
        ++ show (length chks)
        ++ " (Tier1="
        ++ show (countTier Tier1)
        ++ ", Tier2="
        ++ show (countTier Tier2)
        ++ ", Tier3="
        ++ show (countTier Tier3)
        ++ ", Tier4="
        ++ show (countTier Tier4)
        ++ ")"
    )
  mapM_
    (\c ->
       putStrLn
         ( "[Tier "
             ++ show (tierNum (tcTier c))
             ++ "] "
             ++ tcId c
             ++ " ("
             ++ tcFeature c
             ++ "): "
             ++ tcDescription c
         )
    )
    chks

runCLI :: IO ()
runCLI = do
  rawArgs <- getArgs
  case rawArgs of
    ("--internal-mock-mode" : mode : rest) -> runMockMode mode rest
    _ -> do
      opts <-
        execParser
          ( info
              (parseOpts <**> helper)
              ( fullDesc
                  <> progDesc "Opaque-box 4-tier E2E test harness for janus-examples"
                  <> header "janus-examples-e2e - pure-Haskell E2E test runner"
              )
          )
      case optInternalMockMode opts of
        Just mode -> runMockMode mode []
        Nothing -> dispatchOpts opts

dispatchOpts :: CliOpts -> IO ()
dispatchOpts opts = do
  repoRoot <- discoverRepoRoot (optRepoRoot opts)
  let selectedTiers =
        if optAll opts || null (optTiers opts)
          then [Tier1, Tier2, Tier3, Tier4]
          else [t | n <- optTiers opts, t <- [Tier1 .. Tier4], tierNum t == n]
      filteredChecks =
        [ c
        | c <- allRegisteredChecks
        , tcTier c `elem` selectedTiers
        , checkMatchesFilter (optOnly opts) c
        ]
  if optList opts
    then printCheckList filteredChecks
    else
      if optSelfTest opts
        then do
          ok <- runSelfTest repoRoot
          exitWith (if ok then ExitSuccess else ExitFailure 1)
        else do
          selfExe <- getExecutablePath
          let defaultTimeout = if Tier4 `elem` selectedTiers then 300 else 120
              tSecs = maybe defaultTimeout id (optTimeout opts)
          env <- mkTestEnv repoRoot (optBinDir opts) tSecs selfExe Nothing
          putStrLn
            ( "Running "
                ++ show (length filteredChecks)
                ++ " E2E checks (tiers="
                ++ intercalate "," (map (show . tierNum) selectedTiers)
                ++ ", repoRoot="
                ++ repoRoot
                ++ ", timeout="
                ++ show tSecs
                ++ "s)"
            )
          results <- forM filteredChecks $ \chk -> do
            st <- tcRun chk env
            case st of
              Pass -> putStrLn ("  [PASS] " ++ tcId chk ++ " (" ++ tcFeature chk ++ ") - " ++ tcDescription chk)
              Fail msg -> putStrLn ("  [FAIL] " ++ tcId chk ++ " (" ++ tcFeature chk ++ ") - " ++ msg)
            pure st
          let passed = length (filter isPass results)
              failed = length results - passed
          putStrLn ("E2E summary: " ++ show passed ++ "/" ++ show (length results) ++ " passed, " ++ show failed ++ " failed.")
          exitWith (if failed == 0 then ExitSuccess else ExitFailure 1)
