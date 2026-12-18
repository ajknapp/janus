{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module ScaleBench.Common
  ( -- * Polymorphic Floating-Point Abstraction (`Float` & `Double`)
    BenchFloat (..),
    randUniform01F32Prim,
    randUniform01F32,
    randNormal01F32,
    randNormalPair01F32,
    clampE,
    maxE,
    minE,
    adAdamUpdateT,
    adNormT,

    -- * Benchmark Types & Configuration
    BenchBackend (..),
    BenchOpt (..),
    BenchDType (..),
    BenchCUDACtx (..),
    BenchRunEnv (..),
    BenchRunOut (..),
    BenchSpec (..),

    -- * Execution, Timing & Codegen Helpers
    withPersistentCUDA,
    mkBenchCBuildConfig,
    mkBenchCPUConfig,
    mkBenchCUDAConfig,
    runTabBench,
    runTabBenchWithConfig,
    runTabBenchMemBudget,
    medianOf,
    maxRelDiff,
    formatBytes,
  )
where

import Control.Exception (SomeException, try)
import Control.Monad (forM)
import Data.Complex (Complex)
import Data.Int (Int64)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import qualified Foreign.Storable as FS
import GHC.Clock (getMonotonicTimeNSec)
import Janus.Backend.C.Build (CBuildConfig (..), defaultCBuildConfig)
import Janus.Tensor
import Janus.Tensor.AD
  ( ADArg,
    adAdamUpdate,
    adNorm,
  )
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

--------------------------------------------------------------------------------
-- 1. Polymorphic Floating-Point Benchmark Class (`Float` & `Double`)
--------------------------------------------------------------------------------

class
  ( LinalgScalar a,
    RealPart a ~ a,
    TensorScalar (Complex a),
    LinalgScalar (Complex a),
    RealPart (Complex a) ~ a,
    TensorSemiring StandardSR a,
    TensorSemiring LogSR a,
    TensorSemiring TropicalMinSR a,
    TensorSemiring TropicalMaxSR a,
    TensorSemiring StandardSR (Complex a),
    RealFloat a,
    Floating a,
    Ord a,
    Show a,
    FS.Storable a
  ) =>
  BenchFloat a
  where
  dtypeTag :: Proxy a -> String
  dtypeBytes :: Proxy a -> Int
  fromD :: Double -> a
  toD :: a -> Double
  litF :: Double -> Expr a
  litF = lit . fromD
  i64ToF :: Expr Int64 -> Expr a
  fToI64 :: Expr a -> Expr Int64
  fToD :: Expr a -> Expr Double
  dToF :: Expr Double -> Expr a
  randUniform01T :: Expr Word64 -> Expr Word64 -> Expr a
  randNormal01T :: Expr Word64 -> Expr Word64 -> Expr a
  randNormalPair01T :: Expr Word64 -> Expr Word64 -> (Expr a, Expr a)
  epsClamp :: Expr a
  logMinVal :: Expr a
  benchTol :: Proxy a -> Double

instance BenchFloat Double where
  dtypeTag _ = "f64"
  dtypeBytes _ = 8
  fromD = id
  toD = id
  i64ToF = castT
  fToI64 = castT
  fToD = id
  dToF = id
  randUniform01T = randUniform01
  randNormal01T = randNormal01
  randNormalPair01T = randNormalPair01
  epsClamp = lit 1.0e-12
  logMinVal = lit (-1.0e9)
  benchTol _ = 1.0e-7

instance BenchFloat Float where
  dtypeTag _ = "f32"
  dtypeBytes _ = 4
  fromD = realToFrac
  toD = realToFrac
  i64ToF = castT
  fToI64 = castT
  fToD = castT
  dToF = castT
  randUniform01T = randUniform01F32
  randNormal01T = randNormal01F32
  randNormalPair01T = randNormalPair01F32
  epsClamp = lit 1.0e-5
  logMinVal = lit (-1.0e20)
  benchTol _ = 1.0e-3

clampE :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a -> Expr a
clampE lo hi x = select (x .< lo) lo (select (x .> hi) hi x)

maxE :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a
maxE a b = select (a .>= b) a b

minE :: (TensorScalar a, Ord a) => Expr a -> Expr a -> Expr a
minE a b = select (a .<= b) a b

adAdamUpdateT ::
  forall a x.
  (BenchFloat a, ADArg x) =>
  Double ->
  Double ->
  Double ->
  Double ->
  Expr Int64 ->
  x ->
  x ->
  x ->
  x ->
  (x, x, x)
adAdamUpdateT lr b1 b2 eps =
  adAdamUpdate (lit lr) (lit b1) (lit b2) (lit eps)

adNormT :: forall a x. (BenchFloat a, ADArg x) => x -> Expr a
adNormT x = dToF (adNorm x)

--------------------------------------------------------------------------------
-- 3. Benchmark Runner Configuration & Persistent CUDA Context
--------------------------------------------------------------------------------

data BenchBackend = BenchC | BenchCUDA
  deriving (Eq, Ord, Show)

data BenchOpt = BenchClassic | BenchILP | BenchILPFast
  deriving (Eq, Ord, Show)

data BenchDType = BenchF32 | BenchF64
  deriving (Eq, Ord, Show)

data BenchCUDACtx = BenchCUDACtx
  { bccProfile :: !GPUProfile
  }

data BenchRunEnv = BenchRunEnv
  { breBackend :: !BenchBackend,
    breOpt :: !BenchOpt,
    breCacheDir :: !FilePath,
    breWarmRuns :: !Int,
    breFpContractFast :: !Bool,
    breDumpCodeDir :: !(Maybe FilePath),
    breCPUProfile :: !(Maybe CPUProfile),
    breCUDACtx :: !(Maybe BenchCUDACtx),
    breObserveNode :: !(Maybe (DimEnv -> SomeRawNode -> IO ()))
  }

data BenchRunOut = BenchRunOut
  { broColdTotalSec :: !Double,
    broCompileSec :: !Double,
    broWarmTimesSec :: ![Double],
    broMedianSec :: !Double,
    broMinSec :: !Double,
    broMaxSec :: !Double,
    broPredRuntimeSec :: !Double,
    broScratchBytes :: !Int,
    broSummary :: !(VS.Vector Double),
    broCheckMsg :: !String
  }
  deriving (Eq, Show)

data BenchSpec = BenchSpec
  { bsName :: !String,
    bsGroup :: !String,
    bsDomain :: !String,
    bsFeatures :: !String,
    bsScaleDesc :: !String,
    bsEstFlops :: !Double,
    bsEstBytesF64 :: !Double,
    bsEstBytesF32 :: !Double,
    bsRegime :: !String,
    bsRunF64 :: !(BenchRunEnv -> IO BenchRunOut),
    bsRunF32 :: !(BenchRunEnv -> IO BenchRunOut)
  }

withPersistentCUDA :: Bool -> (Maybe BenchCUDACtx -> IO a) -> IO a
withPersistentCUDA False k = k Nothing
withPersistentCUDA True k = do
  eGpu <- try @SomeException observeDefaultGPUProfile
  case eGpu of
    Left err -> do
      putStrLn $ "[WARN] observeDefaultGPUProfile failed, CUDA unavailable: " <> show err
      k Nothing
    Right gpu -> k (Just (BenchCUDACtx gpu))

mkBenchCBuildConfig :: BenchRunEnv -> IO CBuildConfig
mkBenchCBuildConfig env = do
  createDirectoryIfMissing True (breCacheDir env)
  let baseFlags = _cBuildConfigCFlags defaultCBuildConfig
      fpFlags =
        if breFpContractFast env
          then ["-ffp-contract=fast"]
          else ["-ffp-contract=off"]
  pure
    ( defaultCBuildConfig
        { _cBuildConfigCacheDir = breCacheDir env,
          _cBuildConfigCFlags = baseFlags ++ fpFlags
        }
    )

mkBenchCPUConfig :: BenchOpt -> CompileConfig
mkBenchCPUConfig opt =
  case opt of
    BenchClassic -> defaultCompileConfig {ccILPConfig = greedyCPUILPConfig}
    BenchILP -> defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}
    BenchILPFast -> defaultCompileConfig {ccILPConfig = fastCPUILPConfig}

mkBenchCUDAConfig :: BenchOpt -> GPUProfile -> CUDACompileConfig
mkBenchCUDAConfig opt gpu =
  let baseCfg =
        defaultCUDACompileConfig
          { cudaBlockSize = 256,
            cudaTileDim = 16,
            cudaSingleKernel = True,
            cudaHardwareProfile = gpu
          }
      setHw ilp = ilp {ilpHardwareProfile = HWProfileGPU gpu, ilpTargetCUDA = True, ilpExecMode = ExecGrid}
   in case opt of
        BenchClassic -> baseCfg {cudaILPConfig = setHw greedyGPUILPConfig}
        BenchILP -> baseCfg {cudaILPConfig = setHw defaultGPUILPConfig}
        BenchILPFast -> baseCfg {cudaILPConfig = setHw fastGPUILPConfig}

timeIO :: IO a -> IO (Double, a)
timeIO act = do
  t0 <- getMonotonicTimeNSec
  !r <- act
  t1 <- getMonotonicTimeNSec
  pure (fromIntegral (t1 - t0) * 1.0e-9, r)

medianOf :: [Double] -> Double
medianOf [] = 0.0
medianOf xs =
  let s = sort xs
      n = length s
      mid = n `div` 2
   in if odd n
        then s !! mid
        else 0.5 * ((s !! (mid - 1)) + (s !! mid))

maxRelDiff :: VS.Vector Double -> VS.Vector Double -> Double
maxRelDiff a b
  | VS.length a /= VS.length b = 1.0 / 0.0
  | VS.null a = 0.0
  | otherwise =
      VS.maximum $
        VS.zipWith
          (\x y -> abs (x - y) / max 1.0 (max (abs x) (abs y)))
          a
          b

formatBytes :: Int -> String
formatBytes b
  | b >= 1024 * 1024 * 1024 = showFixed 2 (fromIntegral b / (1024.0 * 1024.0 * 1024.0)) <> " GiB"
  | b >= 1024 * 1024 = showFixed 2 (fromIntegral b / (1024.0 * 1024.0)) <> " MiB"
  | b >= 1024 = showFixed 1 (fromIntegral b / 1024.0) <> " KiB"
  | otherwise = show b <> " B"
  where
    showFixed :: Int -> Double -> String
    showFixed d x =
      let scale = (10.0 :: Double) ^ d
          r = fromIntegral (round (x * scale) :: Int64) / scale
       in show r

--------------------------------------------------------------------------------
-- 4. Core Timed Tensor Benchmark Driver
--------------------------------------------------------------------------------

runTabBench ::
  forall i a.
  (IxSet i, BenchFloat a) =>
  String ->
  BenchRunEnv ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  (VS.Vector a -> String) ->
  IO BenchRunOut
runTabBench label env dEnv hostInputs tab checkFn =
  runTabBenchWithConfig label env id id dEnv hostInputs tab checkFn

runTabBenchMemBudget ::
  forall i a.
  (IxSet i, BenchFloat a) =>
  String ->
  BenchRunEnv ->
  Int ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  (VS.Vector a -> String) ->
  IO BenchRunOut
runTabBenchMemBudget label env budgetBytes dEnv hostInputs tab checkFn =
  let patchCPU cfg = cfg {ccILPConfig = (ccILPConfig cfg) {ilpMemoryBudgetBytes = Just budgetBytes}}
      patchCUDA cfg = cfg {cudaILPConfig = (cudaILPConfig cfg) {ilpMemoryBudgetBytes = Just budgetBytes}}
   in runTabBenchWithConfig label env patchCPU patchCUDA dEnv hostInputs tab checkFn

runTabBenchWithConfig ::
  forall i a.
  (IxSet i, BenchFloat a) =>
  String ->
  BenchRunEnv ->
  (CompileConfig -> CompileConfig) ->
  (CUDACompileConfig -> CUDACompileConfig) ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  (VS.Vector a -> String) ->
  IO BenchRunOut
runTabBenchWithConfig label env modCPU modCUDA dEnv hostInputs tab checkFn = do
  bCfg <- mkBenchCBuildConfig env
  let rawNode = buildNode (materialize tab)
  case breObserveNode env of
    Nothing -> pure ()
    Just obs -> obs dEnv (SomeRawNode rawNode)
  let inputList = Map.toAscList hostInputs
      inputSpecs =
        [ (nm, SomeSIxSpec sh (Proxy @b))
          | (nm, HostInput sh (_ :: VS.Vector b)) <- inputList
        ]
      inputNames = map fst inputList
      nWarm = max 1 (breWarmRuns env)
      fileTag =
        label
          <> "_"
          <> dtypeTag (Proxy @a)
          <> "_"
          <> (case breBackend env of BenchC -> "c"; BenchCUDA -> "cuda")
          <> "_"
          <> (case breOpt env of BenchClassic -> "classic"; BenchILP -> "ilp"; BenchILPFast -> "ilp_fast")
  case breBackend env of
    BenchC -> do
      hostCpu <- case breCPUProfile env of
        Just cp -> pure cp
        Nothing -> observeDefaultCPUProfile
      let cpuCfg0 = modCPU (mkBenchCPUConfig (breOpt env))
          cpuCfg =
            cpuCfg0
              { ccHardwareProfile = hostCpu,
                ccILPConfig =
                  (ccILPConfig cpuCfg0)
                    { ilpExecMode = ExecGrid,
                      ilpHardwareProfile = HWProfileCPU hostCpu,
                      ilpPrecisionPolicy = ccPrecisionPolicy cpuCfg0,
                      ilpUseParallel = ccUseParallel cpuCfg0
                    }
              }
          cplan = optimizeToClusterPlan (ccILPConfig cpuCfg) (ccPlanConfig cpuCfg) dEnv rawNode
          scratchB = cpScratchBytes cplan
          predSec = isEstRuntimeSec (cpStats cplan)
      case breDumpCodeDir env of
        Nothing -> pure ()
        Just dir -> do
          createDirectoryIfMissing True dir
          src <- showTensorC cpuCfg dEnv inputSpecs ("bench_" <> label) tab
          writeFile (dir </> (fileTag <> ".c")) src
      (tCold, out0) <- timeIO (evalTensorC bCfg cpuCfg dEnv hostInputs tab)
      warmTs <- forM [1 .. nWarm] $ \_ -> do
        (tw, !_) <- timeIO (evalTensorC bCfg cpuCfg dEnv hostInputs tab)
        pure tw
      let med = medianOf warmTs
          compT = max 0.0 (tCold - med)
          summary = VS.map toD out0
          msg = checkFn out0
      pure
        BenchRunOut
          { broColdTotalSec = tCold,
            broCompileSec = compT,
            broWarmTimesSec = warmTs,
            broMedianSec = med,
            broMinSec = minimum warmTs,
            broMaxSec = maximum warmTs,
            broPredRuntimeSec = predSec,
            broScratchBytes = scratchB,
            broSummary = summary,
            broCheckMsg = msg
          }
    BenchCUDA -> do
      case breCUDACtx env of
        Nothing -> ioError (userError "CUDA backend requested but no CUDA context available")
        Just (BenchCUDACtx gpu) -> do
          let cudaCfg0 = modCUDA (mkBenchCUDAConfig (breOpt env) gpu)
              cudaIlp =
                (cudaILPConfig cudaCfg0)
                  { ilpExecMode = if cudaSingleKernel cudaCfg0 then ExecGrid else ExecMultiKernel,
                    ilpTargetCUDA = True,
                    ilpHardwareProfile = HWProfileGPU (cudaHardwareProfile cudaCfg0),
                    ilpPrecisionPolicy = cudaPrecisionPolicy cudaCfg0
                  }
              cudaCfg = cudaCfg0 {cudaILPConfig = cudaIlp}
              cplan = optimizeToClusterPlan cudaIlp (cudaPlanConfig cudaCfg) dEnv rawNode
              cudaScratchB = cpScratchBytes cplan
              predSec = isEstRuntimeSec (cpStats cplan)
          case breDumpCodeDir env of
            Nothing -> pure ()
            Just dir -> do
              createDirectoryIfMissing True dir
              let stages = showTensorCUDAWithLaunch cudaCfg dEnv inputNames tab
                  combined =
                    unlines
                      [ "// === STAGE " <> show k <> " | launch=" <> show lcfg <> " ===" <> "\n" <> code
                        | (k, (_, lcfg, code)) <- zip [0 :: Int ..] stages
                      ]
              writeFile (dir </> (fileTag <> ".cu")) combined
          (tCold, out0) <- timeIO (evalTensorCUDA bCfg cudaCfg dEnv hostInputs tab)
          warmTs <- forM [1 .. nWarm] $ \_ -> do
            (tw, !_) <- timeIO (evalTensorCUDA bCfg cudaCfg dEnv hostInputs tab)
            pure tw
          let med = medianOf warmTs
              compT = max 0.0 (tCold - med)
              summary = VS.map toD out0
              msg = checkFn out0
          pure
            BenchRunOut
              { broColdTotalSec = tCold,
                broCompileSec = compT,
                broWarmTimesSec = warmTs,
                broMedianSec = med,
                broMinSec = minimum warmTs,
                broMaxSec = maximum warmTs,
                broPredRuntimeSec = predSec,
                broScratchBytes = cudaScratchB,
                broSummary = summary,
                broCheckMsg = msg
              }
