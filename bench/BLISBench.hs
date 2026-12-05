{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Lens ((&), (.~))
import Control.Monad (forM_)
import qualified Data.Text as Text
import Janus.Backend.C.Build (cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Backend.C.Hardware (cpuName, observeHostCPUProfile)
import Janus.Tensor.Bench.BLIS
  ( BLISKernelResult (..),
    defaultBLISBenchConfig,
    tuneAllBLISKernels,
  )
import System.Environment (getArgs, lookupEnv)
import Text.Printf (printf)

main :: IO ()
main = do
  args <- getArgs
  let outDir = case args of
        (d : _) -> d
        [] -> "bench/blis_selections"
  mtmp <- lookupEnv "TMPDIR"
  let cacheDir = maybe "_cache" id mtmp
      buildCfg = defaultCBuildConfig & cBuildConfigCacheDir .~ cacheDir
  cpu <- observeHostCPUProfile
  putStrLn $ "=== Janus.Bench BLIS Kernel Tuning Suite ==="
  putStrLn $ "Host CPU: " <> Text.unpack (cpuName cpu)
  putStrLn $ "Output directory: " <> outDir
  results <- tuneAllBLISKernels buildCfg defaultBLISBenchConfig cpu outDir
  putStrLn ""
  printf "%-28s %-28s %-14s %8s %8s %8s %7s %7s\n"
    ("Kernel" :: String)
    ("Family" :: String)
    ("Winner" :: String)
    ("Med(ms)" :: String)
    ("GFLOP/s" :: String)
    ("GB/s" :: String)
    ("FLOP/B" :: String)
    ("Roof%" :: String)
  putStrLn (replicate 112 '-')
  forM_ results $ \r ->
    printf "%-28s %-28s %-14s %8.3f %8.2f %8.2f %7.2f %6.1f%%\n"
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
