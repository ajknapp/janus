{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Lens ((&), (.~))
import Control.Monad (forM_)
import qualified Data.Text as Text
import Janus.Backend.C.Build (cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Backend.C.Hardware (cpuName, observeHostCPUProfile)
import Janus.Tensor.Bench.BLIS
  ( BLISBenchSuite (..),
    BLISKernelResult (..),
    defaultBLISBenchConfig,
    tuneBLISKernelsForSuite,
  )
import System.Environment (getArgs, lookupEnv)
import Text.Printf (printf)

parseArgs :: [String] -> (BLISBenchSuite, FilePath)
parseArgs = go BLISSuiteAll "bench/blis_selections"
  where
    go suite outDir [] = (suite, outDir)
    go _ outDir ("--suite" : "small" : rest) = go BLISSuiteSmall outDir rest
    go _ outDir ("--suite" : "large" : rest) = go BLISSuiteLarge outDir rest
    go _ outDir ("--suite" : "all" : rest) = go BLISSuiteAll outDir rest
    go suite _ (dir : rest) = go suite dir rest

main :: IO ()
main = do
  args <- getArgs
  let (suite, outDir) = parseArgs args
  mtmp <- lookupEnv "TMPDIR"
  let cacheDir = maybe "_cache" id mtmp
      buildCfg = defaultCBuildConfig & cBuildConfigCacheDir .~ cacheDir
  cpu <- observeHostCPUProfile
  putStrLn "=== Janus.Bench BLIS Kernel Tuning Suite ==="
  putStrLn $ "Host CPU: " <> Text.unpack (cpuName cpu)
  putStrLn $ "Suite: " <> show suite
  putStrLn $ "Output directory: " <> outDir
  results <- tuneBLISKernelsForSuite suite buildCfg defaultBLISBenchConfig cpu outDir
  putStrLn ""
  printf "%-30s %-30s %-14s %8s %8s %8s %7s %7s\n"
    ("Kernel" :: String)
    ("Family" :: String)
    ("Winner" :: String)
    ("Med(ms)" :: String)
    ("GFLOP/s" :: String)
    ("GB/s" :: String)
    ("FLOP/B" :: String)
    ("Roof%" :: String)
  putStrLn (replicate 116 '-')
  forM_ results $ \r ->
    printf "%-30s %-30s %-14s %8.3f %8.2f %8.2f %7.2f %6.1f%%\n"
      (bkrName r)
      (bkrFamily r)
      (bkrWinnerId r)
      (bkrMedianMs r)
      (bkrGFlops r)
      (bkrGBs r)
      (bkrFlopsPerByte r)
      (bkrRooflinePct r)
  putStrLn ""
  putStrLn $ "Saved all " <> show (length results) <> " winning selections (.sel) and blis_summary.csv to " <> outDir
