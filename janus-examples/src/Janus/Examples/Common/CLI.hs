{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Janus.Examples.Common.CLI
  ( ExampleBackend (..),
    ExampleOpt (..),
    CommonOpts (..),
    parseBackend,
    parseOpt,
    parseSeed,
    commonOptsParser,
    parseCommonOpts,
    mkCBuildConfig,
    mkCompileConfig,
    mkCUDACompileConfig,
    mkNativeCUDACompileConfig,
    applyMachineProfileCPU,
    applyMachineProfileCUDA,
    resolveCompileConfigWith,
    resolveNativeCUDACompileConfigWith,
    ensureOutputDir,
    runTensorWith,
    runTensorMultiWith,
    runValueAndGradWith,
  )
where

import Data.Char (isSpace, toLower)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Backend.C.Build (CBuildConfig (..), defaultCBuildConfig)
import Janus.Backend.C.Hardware
  ( HardwareProfile (..),
    MachineProfile (..),
    loadAnyMachineProfileEither,
  )
import Janus.Tensor.AD.HKD (ADArg)
import Janus.Tensor.AD.Reverse
  ( runValueAndGradC,
    runValueAndGradCUDA,
    runValueAndGradCUDAIO,
    runValueAndGradIO,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile
  ( TensorFn,
    TensorHostFn,
    TensorMultiFn,
    TensorMultiHostFn,
    runTensorC,
    runTensorCUDA,
    runTensorCUDAIO,
    runTensorIO,
    runTensorMultiC,
    runTensorMultiCUDA,
    runTensorMultiCUDAIO,
    runTensorMultiIO,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    aggressiveCPUILPConfig,
    aggressiveGPUILPConfig,
    defaultCPUILPConfig,
    defaultGPUILPConfig,
    fastCPUILPConfig,
    fastGPUILPConfig,
    greedyCPUILPConfig,
    greedyGPUILPConfig,
  )
import Janus.Tensor.IR (Expr)
import Janus.Tensor.Index (DimEnv)
import Janus.Tensor.Lower.CPU (CompileConfig (..), defaultCompileConfig)
import Janus.Tensor.Lower.CUDA (CUDACompileConfig (..), defaultCUDACompileConfig)
import Janus.Tensor.Pack (PackElem, TensorHomPack)
import Options.Applicative
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (setEnv)
import System.FilePath ((</>))
import Text.Read (readEither)

-- | Execution backend selectable via @--backend@.
data ExampleBackend
  = BackendC
  | BackendIO
  | BackendCUDA
  | BackendCUDAIO
  deriving (Eq, Ord, Show, Read, Bounded, Enum)

-- | Optimizer selectable via @--opt@.
data ExampleOpt
  = OptModeClassic
  | OptModeILP
  | OptModeILPFast
  | OptModeILPAggressive
  deriving (Eq, Ord, Show, Read, Bounded, Enum)

-- | Common CLI options shared by all Janus example executables.
data CommonOpts = CommonOpts
  { optOutputDir :: !FilePath,
    optCacheDir :: !FilePath,
    optBackend :: !ExampleBackend,
    optSeed :: !(Maybe Word64),
    optOptimizer :: !ExampleOpt,
    optHwProfile :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | Case-insensitive parser for 'ExampleBackend'.
parseBackend :: String -> Either String ExampleBackend
parseBackend s =
  case map toLower s of
    "c" -> Right BackendC
    "io" -> Right BackendIO
    "cuda" -> Right BackendCUDA
    "cuda-io" -> Right BackendCUDAIO
    _ -> Left ("Invalid backend '" ++ s ++ "'. Expected one of: c, io, cuda, cuda-io.")

-- | Case-insensitive parser for 'ExampleOpt'.
parseOpt :: String -> Either String ExampleOpt
parseOpt s =
  case map toLower s of
    "greedy" -> Right OptModeClassic
    "classic" -> Right OptModeClassic
    "ilp" -> Right OptModeILP
    "ilp-fast" -> Right OptModeILPFast
    "ilp-aggressive" -> Right OptModeILPAggressive
    _ -> Left ("Invalid optimizer '" ++ s ++ "'. Expected one of: greedy, classic, ilp, ilp-fast, ilp-aggressive.")

-- | Parse a non-negative 64-bit unsigned integer seed for @--seed@.
parseSeed :: String -> Either String Word64
parseSeed raw =
  let trimmed = reverse . dropWhile isSpace . reverse . dropWhile isSpace $ raw
   in case trimmed of
        ('-' : _) ->
          Left ("Invalid seed '" ++ raw ++ "': expected a non-negative Word64 integer in [0, 18446744073709551615].")
        _ ->
          case (readEither trimmed :: Either String Integer) of
            Left _ ->
              Left ("Invalid seed '" ++ raw ++ "': expected a non-negative Word64 integer.")
            Right n
              | n < 0 || n > toInteger (maxBound :: Word64) ->
                  Left ("Invalid seed '" ++ raw ++ "': out of Word64 range [0, 18446744073709551615].")
              | otherwise -> Right (fromInteger n)

-- | Pure optparse-applicative 'Parser' for 'CommonOpts'.
commonOptsParser :: FilePath -> String -> Parser CommonOpts
commonOptsParser defaultCacheDir slug =
  CommonOpts
    <$> strOption
      ( long "output-dir"
          <> short 'o'
          <> metavar "DIR"
          <> value ("output" </> slug)
          <> showDefault
          <> help "Directory where example outputs are written"
      )
    <*> strOption
      ( long "cache-dir"
          <> metavar "DIR"
          <> value defaultCacheDir
          <> showDefault
          <> help "Directory for compiled C/CUDA kernel cache"
      )
    <*> option
      (eitherReader parseBackend)
      ( long "backend"
          <> metavar "c|io|cuda|cuda-io"
          <> value BackendC
          <> showDefaultWith renderBackend
          <> help "Janus execution backend (c, io, cuda = native GPU, or cuda-io = CPU CUDA simulator)"
      )
    <*> optional
      ( option
          (eitherReader parseSeed)
          ( long "seed"
              <> metavar "WORD64"
              <> help "Optional non-negative deterministic PRNG seed"
          )
      )
    <*> option
      (eitherReader parseOpt)
      ( long "opt"
          <> metavar "classic|ilp|ilp-fast|ilp-aggressive"
          <> value OptModeClassic
          <> showDefaultWith renderOpt
          <> help "Janus tensor optimizer (classic, ilp, ilp-fast, or ilp-aggressive)"
      )
    <*> optional
      ( strOption
          ( long "hw-profile"
              <> metavar "FILE"
              <> help "Optional measured hardware profile info file (.hw) for the ILP cost model"
          )
      )
  where
    renderBackend BackendC = "c"
    renderBackend BackendIO = "io"
    renderBackend BackendCUDA = "cuda"
    renderBackend BackendCUDAIO = "cuda-io"
    renderOpt OptModeClassic = "classic"
    renderOpt OptModeILP = "ilp"
    renderOpt OptModeILPFast = "ilp-fast"
    renderOpt OptModeILPAggressive = "ilp-aggressive"

-- | Parse 'CommonOpts' together with an example-specific option parser.
parseCommonOpts :: String -> Parser a -> IO (CommonOpts, a)
parseCommonOpts slug extraParser = do
  tmpDir <- getTemporaryDirectory
  let defaultCacheDir = tmpDir </> "janus-examples-cache"
      combinedParser = (,) <$> commonOptsParser defaultCacheDir slug <*> extraParser
      parserInfo =
        info
          (combinedParser <**> helper)
          ( fullDesc
              <> progDesc ("Run the Janus '" ++ slug ++ "' example")
              <> header ("janus-example-" ++ slug ++ " — Janus Tensor EDSL example")
          )
  res@(opts, _) <- execParser parserInfo
  case optHwProfile opts of
    Nothing -> pure res
    Just fp -> do
      eProf <- loadAnyMachineProfileEither fp
      case eProf of
        Left err -> ioError (userError ("Failed to load --hw-profile '" ++ fp ++ "': " ++ err))
        Right _ -> do
          setEnv "JANUS_HW_PROFILE" fp
          pure res

-- | Create the C cache directory if needed and return a configured 'CBuildConfig'.
-- Passes @-ffp-contract=off@ so GCC preserves strict IEEE-754 double rounding
-- alongside AVX2\/BLIS\/Argobots parallelism (maintaining exact IO-vs-C parity).
mkCBuildConfig :: CommonOpts -> IO CBuildConfig
mkCBuildConfig opts = do
  createDirectoryIfMissing True (optCacheDir opts)
  pure
    ( defaultCBuildConfig
        { _cBuildConfigCacheDir = optCacheDir opts,
          _cBuildConfigCFlags = _cBuildConfigCFlags defaultCBuildConfig ++ ["-ffp-contract=off"]
        }
    )

-- | Build the CPU 'CompileConfig' corresponding to 'optOptimizer'.
mkCompileConfig :: CommonOpts -> CompileConfig
mkCompileConfig opts =
  case optOptimizer opts of
    OptModeClassic -> defaultCompileConfig {ccILPConfig = greedyCPUILPConfig}
    OptModeILP -> defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}
    OptModeILPFast -> defaultCompileConfig {ccILPConfig = fastCPUILPConfig}
    OptModeILPAggressive -> defaultCompileConfig {ccILPConfig = aggressiveCPUILPConfig}

-- | Build the CPU-simulator CUDA 'CUDACompileConfig' corresponding to 'optOptimizer'.
mkCUDACompileConfig :: CommonOpts -> CUDACompileConfig
mkCUDACompileConfig opts =
  case optOptimizer opts of
    OptModeClassic -> defaultCUDACompileConfig {cudaILPConfig = greedyGPUILPConfig}
    OptModeILP -> defaultCUDACompileConfig {cudaILPConfig = defaultGPUILPConfig}
    OptModeILPFast -> defaultCUDACompileConfig {cudaILPConfig = fastGPUILPConfig}
    OptModeILPAggressive -> defaultCUDACompileConfig {cudaILPConfig = aggressiveGPUILPConfig}

-- | Build the native GPU 'CUDACompileConfig' corresponding to 'optOptimizer'.
-- Uses production GPU CTA geometry (256-thread blocks, 16x16 shared-memory
-- tiles); native CUDA runners automatically probe 'observeGPUProfile' on
-- device 0 to calibrate 'cudaHardwareProfile'.
mkNativeCUDACompileConfig :: CommonOpts -> CUDACompileConfig
mkNativeCUDACompileConfig opts =
  let baseCfg =
        defaultCUDACompileConfig
          { cudaBlockSize = 256,
            cudaTileDim = 16,
            cudaSingleKernel = True
          }
   in case optOptimizer opts of
        OptModeClassic -> baseCfg {cudaILPConfig = greedyGPUILPConfig}
        OptModeILP -> baseCfg {cudaILPConfig = defaultGPUILPConfig}
        OptModeILPFast -> baseCfg {cudaILPConfig = fastGPUILPConfig}
        OptModeILPAggressive -> baseCfg {cudaILPConfig = aggressiveGPUILPConfig}

-- | Apply a loaded 'MachineProfile' to a CPU 'CompileConfig'.
applyMachineProfileCPU :: MachineProfile -> CompileConfig -> CompileConfig
applyMachineProfileCPU mp cfg =
  let cpu = mpCPU mp
   in cfg
        { ccHardwareProfile = cpu,
          ccILPConfig = (ccILPConfig cfg) {ilpHardwareProfile = HWProfileCPU cpu}
        }

-- | Apply a loaded 'MachineProfile' to a GPU 'CUDACompileConfig' (if the
-- profile contains a GPU section).
applyMachineProfileCUDA :: MachineProfile -> CUDACompileConfig -> CUDACompileConfig
applyMachineProfileCUDA mp cfg =
  case mpGPU mp of
    Nothing -> cfg
    Just gpu ->
      cfg
        { cudaHardwareProfile = gpu,
          cudaILPConfig = (cudaILPConfig cfg) {ilpHardwareProfile = HWProfileGPU gpu}
        }

-- | Build a CPU 'CompileConfig', loading 'optHwProfile' if specified.
resolveCompileConfigWith :: CommonOpts -> IO CompileConfig
resolveCompileConfigWith opts = do
  let baseCfg = mkCompileConfig opts
  case optHwProfile opts of
    Nothing -> pure baseCfg
    Just fp -> do
      eProf <- loadAnyMachineProfileEither fp
      case eProf of
        Left err -> ioError (userError ("Failed to load --hw-profile '" ++ fp ++ "': " ++ err))
        Right mp -> pure (applyMachineProfileCPU mp baseCfg)

-- | Build a native GPU 'CUDACompileConfig', loading 'optHwProfile' if specified.
resolveNativeCUDACompileConfigWith :: CommonOpts -> IO CUDACompileConfig
resolveNativeCUDACompileConfigWith opts = do
  let baseCfg = mkNativeCUDACompileConfig opts
  case optHwProfile opts of
    Nothing -> pure baseCfg
    Just fp -> do
      eProf <- loadAnyMachineProfileEither fp
      case eProf of
        Left err -> ioError (userError ("Failed to load --hw-profile '" ++ fp ++ "': " ++ err))
        Right mp -> pure (applyMachineProfileCUDA mp baseCfg)

-- | Create the configured output directory if needed and return its path.
ensureOutputDir :: CommonOpts -> IO FilePath
ensureOutputDir opts = do
  let dir = optOutputDir opts
  createDirectoryIfMissing True dir
  pure dir

-- | Dispatch a 'TensorFn' computation to the selected backend.
runTensorWith ::
  (TensorFn f) =>
  CommonOpts ->
  CBuildConfig ->
  DimEnv ->
  f ->
  TensorHostFn IO f
runTensorWith opts bCfg dEnv fn =
  case optBackend opts of
    BackendC -> runTensorC bCfg (mkCompileConfig opts) dEnv fn
    BackendIO -> runTensorIO (mkCompileConfig opts) dEnv fn
    BackendCUDA -> runTensorCUDA bCfg (mkNativeCUDACompileConfig opts) dEnv fn
    BackendCUDAIO -> runTensorCUDAIO (mkCUDACompileConfig opts) dEnv fn

-- | Dispatch a multi-output 'TensorMultiFn' computation (using @(':&:')@) to
-- the selected backend in a single compiled invocation (and a single GPU
-- kernel launch on 'BackendCUDA').
runTensorMultiWith ::
  (TensorMultiFn f) =>
  CommonOpts ->
  CBuildConfig ->
  DimEnv ->
  f ->
  TensorMultiHostFn IO f
runTensorMultiWith opts bCfg dEnv fn =
  case optBackend opts of
    BackendC -> runTensorMultiC bCfg (mkCompileConfig opts) dEnv fn
    BackendIO -> runTensorMultiIO (mkCompileConfig opts) dEnv fn
    BackendCUDA -> runTensorMultiCUDA bCfg (mkNativeCUDACompileConfig opts) dEnv fn
    BackendCUDAIO -> runTensorMultiCUDAIO (mkCUDACompileConfig opts) dEnv fn

-- | Dispatch reverse-mode value-and-gradient evaluation to the selected backend.
runValueAndGradWith ::
  (a ~ PackElem p, TensorHomPack a p, ADArg p, TensorScalar a, Floating a, Ord a, Show a) =>
  CommonOpts ->
  CBuildConfig ->
  DimEnv ->
  (p -> Expr a) ->
  VS.Vector a ->
  IO (a, VS.Vector a)
runValueAndGradWith opts bCfg dEnv fn xVec =
  case optBackend opts of
    BackendC -> do
      cfg <- resolveCompileConfigWith opts
      runValueAndGradC bCfg cfg dEnv fn xVec
    BackendIO -> do
      cfg <- resolveCompileConfigWith opts
      runValueAndGradIO cfg dEnv fn xVec
    BackendCUDA -> do
      cfg <- resolveNativeCUDACompileConfigWith opts
      runValueAndGradCUDA bCfg cfg dEnv fn xVec
    BackendCUDAIO -> runValueAndGradCUDAIO (mkCUDACompileConfig opts) dEnv fn xVec
