{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, when)
import Data.Char (toLower)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Vector.Storable as VS
import Janus.Backend.C.Build (CBuildConfig (..), defaultCBuildConfig)
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    GPUProfile (..),
    MachineProfile (..),
    PerfCalibrationSource (..),
    loadAnyMachineProfileEither,
    observeHostCPUProfile,
  )
import Janus.Tensor.Bench.Calibrate (calibrateAndSaveMachineProfile)
import Options.Applicative
import ScaleBench.Common
import ScaleBench.GraphsAndScans (graphsAndScansBenches)
import ScaleBench.LinalgAndOpt (linalgAndOptBenches)
import ScaleBench.MLAndInference (mlAndInferenceBenches)
import ScaleBench.PDEAndPhysics (pdeAndPhysicsBenches)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (..), hFlush, hSetBuffering, stdout)
import Text.Printf (printf)

data CLIOpts = CLIOpts
  { cliBench :: !String,
    cliDType :: !String,
    cliBackend :: !String,
    cliOpt :: !String,
    cliRuns :: !Int,
    cliCacheDir :: !(Maybe FilePath),
    cliFpContractFast :: !Bool,
    cliDumpCodeDir :: !(Maybe FilePath),
    cliCsvPath :: !(Maybe FilePath),
    cliHwProfile :: !(Maybe FilePath),
    cliCalibrateHw :: !(Maybe FilePath),
    cliListOnly :: !Bool
  }
  deriving (Eq, Show)

cliParser :: Parser CLIOpts
cliParser =
  CLIOpts
    <$> strOption
      ( long "bench"
          <> short 'b'
          <> metavar "NAME|GROUP|all"
          <> value "all"
          <> showDefault
          <> help "Benchmark name (comma-separated), group (pde-physics|linalg-opt|ml-inference|graphs-scans), or all"
      )
    <*> strOption
      ( long "dtype"
          <> metavar "f32|f64|both"
          <> value "both"
          <> showDefault
          <> help "Floating-point precision to benchmark"
      )
    <*> strOption
      ( long "backend"
          <> metavar "c|cuda|both"
          <> value "both"
          <> showDefault
          <> help "Execution backend(s) to benchmark"
      )
    <*> strOption
      ( long "opt"
          <> metavar "classic|ilp|ilp-fast|both"
          <> value "both"
          <> showDefault
          <> help "Tensor optimizer tier(s) (both = classic + ilp)"
      )
    <*> option
      auto
      ( long "runs"
          <> metavar "N"
          <> value 2
          <> showDefault
          <> help "Number of warm steady-state runs per configuration"
      )
    <*> optional
      ( strOption
          ( long "cache-dir"
              <> metavar "DIR"
              <> help "Compiled C/CUDA kernel cache directory"
          )
      )
    <*> switch
      ( long "fp-contract-fast"
          <> help "Pass -ffp-contract=fast instead of -ffp-contract=off to GCC"
      )
    <*> optional
      ( strOption
          ( long "dump-code"
              <> metavar "DIR"
              <> help "Dump generated C and CUDA source code to DIR"
          )
      )
    <*> optional
      ( strOption
          ( long "csv"
              <> metavar "FILE"
              <> help "Write/append structured CSV benchmark results to FILE"
          )
      )
    <*> optional
      ( strOption
          ( long "hw-profile"
              <> metavar "FILE"
              <> help "Load CPU/GPU hardware profile info file (.hw) for the ILP cost model"
          )
      )
    <*> optional
      ( strOption
          ( long "calibrate-hw"
              <> metavar "FILE"
              <> help "Run live CPU/GPU microbenchmark calibration, save profile to FILE, and use it"
          )
      )
    <*> switch
      ( long "list"
          <> help "List all 24 benchmarks and exit"
      )

allBenches :: [BenchSpec]
allBenches =
  pdeAndPhysicsBenches
    <> linalgAndOptBenches
    <> mlAndInferenceBenches
    <> graphsAndScansBenches

splitComma :: String -> [String]
splitComma "" = []
splitComma s =
  let (a, rest) = break (== ',') s
   in a : case rest of
        [] -> []
        (_ : xs) -> splitComma xs

selectBenches :: String -> [BenchSpec]
selectBenches spec
  | map toLower spec == "all" = allBenches
  | otherwise =
      let toks = map (map toLower) (splitComma spec)
       in filter (\b -> map toLower (bsName b) `elem` toks || map toLower (bsGroup b) `elem` toks) allBenches

parseDTypes :: String -> [BenchDType]
parseDTypes s =
  case map toLower s of
    "f32" -> [BenchF32]
    "f64" -> [BenchF64]
    "both" -> [BenchF64, BenchF32]
    _ -> error ("Invalid --dtype: " <> s)

parseBackends :: String -> [BenchBackend]
parseBackends s =
  case map toLower s of
    "c" -> [BenchC]
    "cuda" -> [BenchCUDA]
    "both" -> [BenchC, BenchCUDA]
    _ -> error ("Invalid --backend: " <> s)

parseOpts :: String -> [BenchOpt]
parseOpts s =
  case map toLower s of
    "classic" -> [BenchClassic]
    "ilp" -> [BenchILP]
    "ilp-fast" -> [BenchILPFast]
    "both" -> [BenchClassic, BenchILP]
    _ -> error ("Invalid --opt: " <> s)

backendName :: BenchBackend -> String
backendName BenchC = "c"
backendName BenchCUDA = "cuda"

optName :: BenchOpt -> String
optName BenchClassic = "classic"
optName BenchILP = "ilp"
optName BenchILPFast = "ilp-fast"

dtypeName :: BenchDType -> String
dtypeName BenchF32 = "f32"
dtypeName BenchF64 = "f64"

csvHeader :: String
csvHeader =
  "bench,group,regime,dtype,backend,opt,fp_contract,scale,cold_s,compile_s,warm_med_s,warm_min_s,warm_max_s,pred_s,pred_ratio,gflops,gb_s,ai_flop_per_byte,scratch_bytes,parity_rel_diff,status,check"

csvEscape :: String -> String
csvEscape s = "\"" <> concatMap (\c -> if c == '"' then "\"\"" else [c]) s <> "\""

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  opts <- execParser (info (cliParser <**> helper) (fullDesc <> progDesc "Janus Tensor Scaled F32/F64 C & CUDA Benchmark Suite (24 Benchmarks)"))
  if cliListOnly opts
    then do
      putStrLn $ "Available benchmarks (" <> show (length allBenches) <> "):"
      forM_ (zip [1 :: Int ..] allBenches) $ \(idx, b) ->
        printf "%2d. %-24s [%-12s] %-14s | %s\n" idx (bsName b) (bsGroup b) (bsRegime b) (bsScaleDesc b)
    else runSuite opts

runSuite :: CLIOpts -> IO ()
runSuite opts = do
  let selected = selectBenches (cliBench opts)
      dtypes = parseDTypes (cliDType opts)
      backends = parseBackends (cliBackend opts)
      optModes = parseOpts (cliOpt opts)
      needCUDA = BenchCUDA `elem` backends
  when (null selected) $
    ioError (userError ("No benchmarks matched --bench=" <> cliBench opts))
  tmpDir <- getTemporaryDirectory
  let cacheDir = maybe (tmpDir </> "janus-scale-bench-cache") id (cliCacheDir opts)
  createDirectoryIfMissing True cacheDir
  mLoadedProfile <- case cliCalibrateHw opts of
    Just outPath -> do
      putStrLn $ "Calibrating host CPU/GPU hardware profile -> " <> outPath <> " ..."
      let calBuildCfg = defaultCBuildConfig {_cBuildConfigCacheDir = cacheDir}
      mp <- calibrateAndSaveMachineProfile calBuildCfg outPath
      pure (Just mp)
    Nothing -> case cliHwProfile opts of
      Nothing -> pure Nothing
      Just inPath -> do
        eProf <- loadAnyMachineProfileEither inPath
        case eProf of
          Left err -> ioError (userError ("Failed to load --hw-profile '" <> inPath <> "': " <> err))
          Right mp -> pure (Just mp)
  cpu <- case mLoadedProfile of
    Just mp -> pure (mpCPU mp)
    Nothing -> observeHostCPUProfile
  let cpuSrcTag = case cpuPerfSource cpu of
        PerfMeasured -> "measured"
        PerfAnalytical -> "analytical"
  putStrLn "=== Janus Tensor Scaled-Up C & CUDA Benchmark Suite ==="
  putStrLn $ "Host CPU : " <> Text.unpack (cpuName cpu) <> " (" <> show (cpuNumCores cpu) <> " cores, " <> cpuSrcTag <> ")"
  case cliCalibrateHw opts of
    Just p -> putStrLn $ "HW Prof  : calibrated & saved to " <> p
    Nothing -> case cliHwProfile opts of
      Just p -> putStrLn $ "HW Prof  : loaded from " <> p
      Nothing -> pure ()
  putStrLn $ "Cache dir: " <> cacheDir
  putStrLn $ "FP flag  : " <> if cliFpContractFast opts then "-ffp-contract=fast" else "-ffp-contract=off"
  putStrLn $ "Running  : " <> show (length selected) <> " bench(es) x " <> show (map dtypeName dtypes) <> " x " <> show (map backendName backends) <> " x " <> show (map optName optModes)
  case cliCsvPath opts of
    Nothing -> pure ()
    Just p -> do
      createDirectoryIfMissing True (takeDirectory p)
      writeFile p (csvHeader <> "\n")

  withPersistentCUDA needCUDA $ \mCudaCtx0 -> do
    let mCudaCtx = case (mLoadedProfile >>= mpGPU, mCudaCtx0) of
          (Just profGpu, Just _) -> Just (BenchCUDACtx profGpu)
          (_, other) -> other
    case mCudaCtx of
      Just c ->
        let gpuSrcTag = case gpuPerfSource (bccProfile c) of
              PerfMeasured -> "measured"
              PerfAnalytical -> "analytical"
         in putStrLn $ "Host GPU : " <> Text.unpack (gpuName (bccProfile c)) <> " (" <> show (gpuNumSMs (bccProfile c)) <> " SMs, " <> gpuSrcTag <> ")"
      Nothing -> when needCUDA $ putStrLn "Host GPU : UNAVAILABLE"
    putStrLn ""
    printf
      "%-23s %-3s %-4s %-7s | %7s %7s %8s %7s %6s | %8s %7s | %9s | %8s | %s\n"
      ("Benchmark" :: String)
      ("DT" :: String)
      ("Back" :: String)
      ("Opt" :: String)
      ("Compile" :: String)
      ("WarmMed" :: String)
      ("WarmMin" :: String)
      ("Pred" :: String)
      ("P/A" :: String)
      ("GFLOP/s" :: String)
      ("GB/s" :: String)
      ("Scratch" :: String)
      ("Parity" :: String)
      ("Check" :: String)
    putStrLn (replicate 150 '-')

    forM_ selected $ \b -> do
      forM_ dtypes $ \dt -> do
        let runFn = case dt of
              BenchF64 -> bsRunF64 b
              BenchF32 -> bsRunF32 b
            estBytes = case dt of
              BenchF64 -> bsEstBytesF64 b
              BenchF32 -> bsEstBytesF32 b
            ai = if estBytes > 0 then bsEstFlops b / estBytes else 0.0
        refMap <- foldMRef b dt backends optModes $ \refSumm (be, om) -> do
          let env =
                BenchRunEnv
                  { breBackend = be,
                    breOpt = om,
                    breCacheDir = cacheDir,
                    breWarmRuns = cliRuns opts,
                    breFpContractFast = cliFpContractFast opts,
                    breDumpCodeDir = cliDumpCodeDir opts,
                    breCPUProfile = Just cpu,
                    breCUDACtx = mCudaCtx,
                    breObserveNode = Nothing
                  }
          eRes <- try @SomeException (runFn env)
          case eRes of
            Left err -> do
              let errStr = take 80 (filter (/= '\n') (show err))
              printf
                "%-23s %-3s %-4s %-7s | %7s %7s %8s %7s %6s | %8s %7s | %9s | %8s | FAIL: %s\n"
                (bsName b)
                (dtypeName dt)
                (backendName be)
                (optName om)
                ("-" :: String)
                ("-" :: String)
                ("-" :: String)
                ("-" :: String)
                ("-" :: String)
                ("-" :: String)
                ("-" :: String)
                ("-" :: String)
                ("-" :: String)
                errStr
              hFlush stdout
              appendCsv (cliCsvPath opts) $
                intercalate
                  ","
                  [ bsName b,
                    bsGroup b,
                    bsRegime b,
                    dtypeName dt,
                    backendName be,
                    optName om,
                    if cliFpContractFast opts then "fast" else "off",
                    csvEscape (bsScaleDesc b),
                    "0",
                    "0",
                    "0",
                    "0",
                    "0",
                    "0",
                    "NaN",
                    "0",
                    "0",
                    printf "%.3f" ai,
                    "0",
                    "NaN",
                    "FAIL",
                    csvEscape errStr
                  ]
              pure refSumm
            Right out -> do
              let med = max 1.0e-9 (broMedianSec out)
                  predSec = broPredRuntimeSec out
                  predRatio = predSec / med
                  gflops = bsEstFlops b / med * 1.0e-9
                  gbs = estBytes / med * 1.0e-9
                  (newRef, parDiff) =
                    case refSumm of
                      Nothing -> (Just (broSummary out), 0.0)
                      Just refV -> (Just refV, maxRelDiff refV (broSummary out))
                  parStr = if isNaN parDiff || isInfinite parDiff then "NaN" else printf "%.2e" parDiff
              printf
                "%-23s %-3s %-4s %-7s | %6.2fs %6.3fs %7.3fs %6.3fs %5.2fx | %8.2f %7.2f | %9s | %8s | %s\n"
                (bsName b)
                (dtypeName dt)
                (backendName be)
                (optName om)
                (broCompileSec out)
                (broMedianSec out)
                (broMinSec out)
                predSec
                predRatio
                gflops
                gbs
                (formatBytes (broScratchBytes out))
                parStr
                (broCheckMsg out)
              hFlush stdout
              appendCsv (cliCsvPath opts) $
                intercalate
                  ","
                  [ bsName b,
                    bsGroup b,
                    bsRegime b,
                    dtypeName dt,
                    backendName be,
                    optName om,
                    if cliFpContractFast opts then "fast" else "off",
                    csvEscape (bsScaleDesc b),
                    printf "%.6f" (broColdTotalSec out),
                    printf "%.6f" (broCompileSec out),
                    printf "%.6f" (broMedianSec out),
                    printf "%.6f" (broMinSec out),
                    printf "%.6f" (broMaxSec out),
                    printf "%.6f" predSec,
                    printf "%.3f" predRatio,
                    printf "%.3f" gflops,
                    printf "%.3f" gbs,
                    printf "%.3f" ai,
                    show (broScratchBytes out),
                    parStr,
                    "OK",
                    csvEscape (broCheckMsg out)
                  ]
              pure newRef
        let _ = refMap :: Maybe (VS.Vector Double)
            _ = Map.empty :: Map.Map String Int
        pure ()

foldMRef ::
  BenchSpec ->
  BenchDType ->
  [BenchBackend] ->
  [BenchOpt] ->
  (Maybe (VS.Vector Double) -> (BenchBackend, BenchOpt) -> IO (Maybe (VS.Vector Double))) ->
  IO (Maybe (VS.Vector Double))
foldMRef _ _ backends optModes step = go Nothing [(be, om) | be <- backends, om <- optModes]
  where
    go acc [] = pure acc
    go acc (x : xs) = do
      acc' <- step acc x
      go acc' xs

appendCsv :: Maybe FilePath -> String -> IO ()
appendCsv Nothing _ = pure ()
appendCsv (Just fp) line = appendFile fp (line <> "\n")
