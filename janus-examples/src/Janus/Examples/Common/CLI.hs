module Janus.Examples.Common.CLI
  ( ExampleBackend (..),
    CommonOpts (..),
    parseBackend,
    parseSeed,
    commonOptsParser,
    parseCommonOpts,
    mkCBuildConfig,
    ensureOutputDir,
    runTensorWith,
    runValueAndGradWith,
  )
where

import Data.Char (isSpace, toLower)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Backend.C.Build (CBuildConfig (..), defaultCBuildConfig)
import Janus.Tensor.AD.Reverse
  ( runValueAndGradC,
    runValueAndGradCUDAIO,
    runValueAndGradIO,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile
  ( TensorFn (..),
    runTensorC,
    runTensorCUDAIO,
    runTensorIO,
  )
import Janus.Tensor.IR (Expr, Tab)
import Janus.Tensor.Index (DimEnv, IxSet)
import Janus.Tensor.Lower.CPU (defaultCompileConfig)
import Janus.Tensor.Lower.CUDA (defaultCUDACompileConfig)
import Options.Applicative
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath ((</>))
import Text.Read (readEither)

-- | Execution backend selectable via @--backend@.
data ExampleBackend
  = BackendC
  | BackendIO
  | BackendCUDA
  deriving (Eq, Ord, Show, Read, Bounded, Enum)

-- | Common CLI options shared by all Janus example executables.
data CommonOpts = CommonOpts
  { optOutputDir :: !FilePath,
    optCacheDir :: !FilePath,
    optBackend :: !ExampleBackend,
    optSeed :: !(Maybe Word64)
  }
  deriving (Eq, Show)

-- | Case-insensitive parser for 'ExampleBackend'.
parseBackend :: String -> Either String ExampleBackend
parseBackend s =
  case map toLower s of
    "c" -> Right BackendC
    "io" -> Right BackendIO
    "cuda" -> Right BackendCUDA
    _ -> Left ("Invalid backend '" ++ s ++ "'. Expected one of: c, io, cuda.")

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
          <> help "Directory for compiled C kernel cache"
      )
    <*> option
      (eitherReader parseBackend)
      ( long "backend"
          <> metavar "c|io|cuda"
          <> value BackendC
          <> showDefaultWith renderBackend
          <> help "Janus execution backend (c, io, or cuda)"
      )
    <*> optional
      ( option
          (eitherReader parseSeed)
          ( long "seed"
              <> metavar "WORD64"
              <> help "Optional non-negative deterministic PRNG seed"
          )
      )
  where
    renderBackend BackendC = "c"
    renderBackend BackendIO = "io"
    renderBackend BackendCUDA = "cuda"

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
  execParser parserInfo

-- | Create the C cache directory if needed and return a configured 'CBuildConfig'.
mkCBuildConfig :: CommonOpts -> IO CBuildConfig
mkCBuildConfig opts = do
  createDirectoryIfMissing True (optCacheDir opts)
  pure (defaultCBuildConfig { _cBuildConfigCacheDir = optCacheDir opts })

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
    BackendC -> runTensorC bCfg defaultCompileConfig dEnv fn
    BackendIO -> runTensorIO defaultCompileConfig dEnv fn
    BackendCUDA -> runTensorCUDAIO defaultCUDACompileConfig dEnv fn

-- | Dispatch reverse-mode value-and-gradient evaluation to the selected backend.
runValueAndGradWith ::
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  CommonOpts ->
  CBuildConfig ->
  DimEnv ->
  (Tab i (Expr a) -> Expr a) ->
  VS.Vector a ->
  IO (a, VS.Vector a)
runValueAndGradWith opts bCfg dEnv fn xVec =
  case optBackend opts of
    BackendC -> runValueAndGradC bCfg defaultCompileConfig dEnv fn xVec
    BackendIO -> runValueAndGradIO defaultCompileConfig dEnv fn xVec
    BackendCUDA -> runValueAndGradCUDAIO defaultCUDACompileConfig dEnv fn xVec
