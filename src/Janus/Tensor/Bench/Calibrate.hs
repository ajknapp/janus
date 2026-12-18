{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Live empirical CPU and GPU microbenchmark calibration for
-- 'Janus.Backend.C.Hardware' profiles ('CPUProfile', 'GPUProfile',
-- 'MachineProfile').
--
-- Measures actual Janus-compiled pure kernel performance on the current host:
--
-- * **CPU**: multi-core FP64\/FP32 GEMM, single-core FP64 GEMM, L1d\/L2\/L3\/DRAM
--   streaming bandwidth, 2D transpose bandwidth ratio, FP64\/FP32 transcendental
--   (@exp@+@sin@) throughput, serial recurrence latency (@scanIx@), and Argobots
--   grid launch\/barrier latency.
-- * **GPU**: FP32\/FP64 GEMM, L2\/HBM streaming bandwidth, FP32\/FP64
--   transcendental throughput, single-thread GPU serial recurrence latency,
--   kernel launch latency, and cooperative grid barrier latency.
--
-- Results are stored directly into 'CPUProfile' \/ 'GPUProfile' (with
-- 'PerfMeasured' provenance) and can be saved to a @.hw@ info file via
-- 'calibrateAndSaveMachineProfile' for repeatable cross-run or cross-target
-- optimization.
module Janus.Tensor.Bench.Calibrate
  ( -- * Live Microbenchmark Calibration
    calibrateCPUProfile,
    calibrateGPUProfile,
    calibrateDefaultGPUProfile,
    calibrateHardwareProfile,
    calibrateMachineProfile,

    -- * Calibrate & Persist Info Files
    calibrateAndSaveCPUProfile,
    calibrateAndSaveGPUProfile,
    calibrateAndSaveMachineProfile,

    -- * Pure-Kernel Timing Primitives
    measureCPUKernelSec,
    CUDABenchSession,
    withCUDABenchSession,
    measureGPUKernelWithSession,
  )
where

import Control.Concurrent (rtsSupportsBoundThreads, runInBoundThread)
import Control.Exception (SomeException, try)
import Control.Monad (forM, replicateM_)
import Data.Int (Int64)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Vector.Storable as VS
import Data.Word (Word8)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (Storable (sizeOf))
import GHC.Clock (getMonotonicTimeNSec)
import Janus.Backend.C (JanusCMT, JanusCT)
import Janus.Backend.C.AbtGrid (withJanusAbtGrid)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Backend.C.CUDA (withCuDeviceArray)
import Janus.Backend.C.CUDA.Foreign
  ( CUctx,
    CUdevice,
    CUdeviceptr (..),
    cuCtxSynchronize,
    cuInit,
    cuMemcpyHtoD,
    withCuCtx,
    withCuDevice,
  )
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    CacheLevel (..),
    GPUProfile (..),
    HardwareProfile (..),
    MachineProfile (..),
    PerfCalibrationSource (..),
    a100Profile,
    observeGPUProfile,
    observeHostCPUProfile,
    saveHardwareProfile,
    saveMachineProfile,
  )
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64)
import Janus.Backend.C.Target (CUDAFeatures, observeCUDAFeatures)
import Janus.Command.Memory (peekElemOff)
import Janus.Command.Range (CmdRange (rangeM))
import Janus.Constraints (withJanusType)
import Janus.Expression.Cast (ExpPtrCast (ptrCast))
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.ILP (ILPConfig (..), defaultCPUILPConfig, defaultGPUILPConfig)
import Janus.Tensor.DSL
  ( concatTab,
    forIx,
    inputTab,
    iterateSteps,
    lit,
    scanIx,
    sumIx,
    transposeTab,
    (!),
  )
import Janus.Tensor.Linalg (matmul)
import Janus.Tensor.IR (Expr, Tab, buildNode, materialize)
import Janus.Tensor.Index (DimEnv, IxDyn, IxFin, IxKind (..), IxSet (..), bindDim, emptyDimEnv, sixEvalSize)
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    HostInput (..),
    HostInputMap,
    InputMap,
    bindHostInput,
    bindInputView,
    defaultCompileConfig,
    emptyHostInputs,
    emptyInputs,
    lowerTensorCPUSIMD,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
    prepareNodeCUDA,
    preparedCUDAScratchBytes,
    withCompiledPreparedCUDA,
  )
import Janus.Tensor.Types (mkTensorView)

--------------------------------------------------------------------------------
-- Timing & Pointer Helpers
--------------------------------------------------------------------------------

timeSec :: IO () -> IO Double
timeSec act = do
  t0 <- getMonotonicTimeNSec
  !() <- act
  t1 <- getMonotonicTimeNSec
  pure (fromIntegral (t1 - t0) * 1.0e-9)

medianOf :: [Double] -> Double
medianOf [] = 0.0
medianOf xs =
  let s = sort xs
      n = length s
      mid = n `div` 2
   in if odd n
        then s !! mid
        else 0.5 * ((s !! (mid - 1)) + (s !! mid))

-- | Measure median single-call wall time (seconds) with adaptive repetition so
-- both microsecond and millisecond kernels are accurately timed without taking
-- excessive wall time (~60-120 ms per microbenchmark).
measureAdaptiveSec :: IO () -> IO Double
measureAdaptiveSec act = do
  act -- warm-up
  t1 <- timeSec act
  let reps = max 1 (min 500 (round (0.015 / max 1.0e-7 t1) :: Int))
  samples <- forM [1 .. 5 :: Int] $ \_ -> do
    dt <- timeSec (replicateM_ reps act)
    pure (dt / fromIntegral reps)
  pure (medianOf samples)

withHostPtrs :: HostInputMap -> ([(Text.Text, Ptr Word8)] -> IO r) -> IO r
withHostPtrs hMap k = go (Map.toAscList hMap) []
  where
    go [] acc = k (reverse acc)
    go ((nm, HostInput _ (vec :: VS.Vector b)) : rest) acc =
      VS.unsafeWith vec $ \p -> go rest ((nm, castPtr p) : acc)

-- | Time a pure CPU tensor kernel compiled once via 'withJanusAbtGrid',
-- optionally repeating @innerReps@ times inside C to amortize FFI call
-- overhead for sub-microsecond L1/L2 cache benchmarks.
measureCPUKernelSec ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CompileConfig ->
  Int ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO Double
measureCPUKernelSec bCfg cpuCfg innerReps dEnv inputs tab = do
  let nOut = max 1 (sixEvalSize dEnv (six @i))
      outBytes = max 64 (nOut * sizeOf (undefined :: a))
      inList = Map.toAscList inputs
      repsI = max 1 innerReps
  withHostPtrs inputs $ \inPtrs ->
    withArray (if null inPtrs then [nullPtr] else map snd inPtrs) $ \pInArr ->
      allocaBytes outBytes $ \pOut -> do
        dt <-
          withJanusAbtGrid
            bCfg
            ( ( \inArrE outRawE -> do
                  let goBuild ::
                        Int ->
                        [(Text.Text, HostInput)] ->
                        InputMap (JanusCT LinuxX86_64) ->
                        JanusCMT LinuxX86_64 (InputMap (JanusCT LinuxX86_64))
                      goBuild _ [] mp = pure mp
                      goBuild idx ((nm, HostInput sh (_ :: VS.Vector b)) : rs) mp =
                        withJanusType @b @(JanusCT LinuxX86_64) $ do
                          rawP <- peekElemOff inArrE (fromIntegral idx)
                          let typedP = ptrCast rawP :: JanusCT LinuxX86_64 (Ptr b)
                          goBuild (idx + 1) rs (bindInputView nm (mkTensorView sh typedP) mp)
                  inMap <- goBuild 0 inList emptyInputs
                  withJanusType @a @(JanusCT LinuxX86_64) $
                    if repsI <= 1
                      then lowerTensorCPUSIMD cpuCfg dEnv inMap tab (mkTensorView (six @i) (ptrCast outRawE))
                      else
                        rangeM (0 :: JanusCT LinuxX86_64 Int64) (fromIntegral repsI) $ \_ ->
                          lowerTensorCPUSIMD cpuCfg dEnv inMap tab (mkTensorView (six @i) (ptrCast outRawE))
              ) ::
                JanusCT LinuxX86_64 (Ptr (Ptr Word8)) ->
                JanusCT LinuxX86_64 (Ptr Word8) ->
                JanusCMT LinuxX86_64 ()
            )
            (\fn -> measureAdaptiveSec (fn pInArr (castPtr pOut)))
        pure (dt / fromIntegral repsI)

withDevicePtrArr :: [CUdeviceptr] -> (CUdeviceptr -> IO r) -> IO r
withDevicePtrArr ptrs k =
  let n = max 1 (length ptrs)
      bytes = n * sizeOf (undefined :: CUdeviceptr)
   in withCuDeviceArray bytes $ \dArr -> do
        withArray (if null ptrs then [CUdeviceptr 0] else ptrs) $ \hArr ->
          cuMemcpyHtoD dArr (castPtr hArr) (fromIntegral bytes)
        k dArr

withDeviceInputs :: HostInputMap -> ([(Text.Text, CUdeviceptr)] -> IO r) -> IO r
withDeviceInputs hMap k = go (Map.toAscList hMap) []
  where
    go [] acc = k (reverse acc)
    go ((nm, HostInput _ (vec :: VS.Vector b)) : rest) acc =
      let bytes = max 8 (VS.length vec * sizeOf (undefined :: b))
       in withCuDeviceArray bytes $ \dPtr -> do
            VS.unsafeWith vec $ \hPtr ->
              cuMemcpyHtoD dPtr (castPtr hPtr) (fromIntegral (VS.length vec * sizeOf (undefined :: b)))
            go rest ((nm, dPtr) : acc)

-- | Opaque persistent CUDA benchmarking session (initialized device + context
-- + observed features) so multiple pure GPU kernels can be timed back-to-back
-- without paying per-call context creation overhead.
data CUDABenchSession = CUDABenchSession
  { cbsFeatures :: !CUDAFeatures,
    cbsDevice :: !CUdevice,
    cbsCtx :: !CUctx
  }

-- | Open a persistent CUDA benchmarking session on device 0 inside a bound OS
-- thread (when supported by the RTS).
withCUDABenchSession :: (CUDABenchSession -> IO r) -> IO r
withCUDABenchSession k =
  runInBoundThreadIfSupported $ do
    cuInit 0
    alloca $ \pctx ->
      withCuDevice 0 $ \dev -> do
        feats <- observeCUDAFeatures dev
        withCuCtx pctx 0 dev $ \ctx ->
          k (CUDABenchSession feats dev ctx)

-- | Time a pure GPU tensor kernel inside a 'CUDABenchSession' via
-- 'withCompiledPreparedCUDA' + 'cuCtxSynchronize'.
measureGPUKernelWithSession ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CUDABenchSession ->
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO Double
measureGPUKernelWithSession sess =
  measureGPUKernelSec (cbsFeatures sess) (cbsDevice sess) (cbsCtx sess)

-- | Time a pure GPU tensor kernel inside an existing persistent CUDA context
-- via 'withCompiledPreparedCUDA' + 'cuCtxSynchronize' (zero H2D/D2H copy or
-- context setup overhead).
measureGPUKernelSec ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CUDAFeatures ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO Double
measureGPUKernelSec feats dev ctx bCfg gpuCfg dEnv inputs tab = do
  let raw = buildNode (materialize tab)
      nOut = max 1 (sixEvalSize dEnv (six @i))
      outBytes = max 64 (nOut * sizeOf (undefined :: a))
      inList = Map.toAscList inputs
      prep = prepareNodeCUDA gpuCfg dEnv raw
      nScratch = max 64 (preparedCUDAScratchBytes prep)
      inNames = map fst inList
  withDeviceInputs inputs $ \dInPairs ->
    withDevicePtrArr (map snd dInPairs) $ \dInArr ->
      withCuDeviceArray outBytes $ \dOut ->
        withDevicePtrArr [dOut] $ \dOutArr ->
          withCuDeviceArray nScratch $ \dScratch ->
            withCompiledPreparedCUDA feats dev ctx bCfg prep gpuCfg dEnv inNames $ \launch ->
              measureAdaptiveSec (launch dInArr dScratch dOutArr >> cuCtxSynchronize)

runInBoundThreadIfSupported :: IO a -> IO a
runInBoundThreadIfSupported act
  | rtsSupportsBoundThreads = runInBoundThread act
  | otherwise = act

--------------------------------------------------------------------------------
-- 1. CPU Microbenchmark Calibration
--------------------------------------------------------------------------------

-- | Measure actual sustained CPU performance rates on the current host and
-- return a 'PerfMeasured' 'CPUProfile'.
calibrateCPUProfile :: CBuildConfig -> IO CPUProfile
calibrateCPUProfile bCfg = do
  base <- observeHostCPUProfile
  let nCores = max 1 (cpuNumCores base)
      parCfg =
        defaultCompileConfig
          { ccUseParallel = True,
            ccEnableSIMD = True,
            ccEnableTiling = True,
            ccHardwareProfile = base,
            ccILPConfig = defaultCPUILPConfig {ilpHardwareProfile = HWProfileCPU base}
          }
      serCfg =
        parCfg
          { ccUseParallel = False,
            ccILPConfig = (ccILPConfig parCfg) {ilpUseParallel = False}
          }

  -- 1. Multi-core FP64 GEMM (256x256 -> 33.55 MFLOP)
  let v256d = VS.generate (256 * 256) (\i -> fromIntegral (i `mod` 19) * 0.01 :: Double)
      in256d =
        bindHostInput @(IxProd (IxFin 256) (IxFin 256)) "A" v256d
          . bindHostInput @(IxProd (IxFin 256) (IxFin 256)) "B" v256d
          $ emptyHostInputs
      tGemm256d =
        matmul
          (inputTab @(IxProd (IxFin 256) (IxFin 256)) @Double "A")
          (inputTab @(IxProd (IxFin 256) (IxFin 256)) @Double "B")
  tGemmD <- measureCPUKernelSec bCfg parCfg 1 emptyDimEnv in256d tGemm256d
  let measFlopsF64 = (2.0 * 256.0 * 256.0 * 256.0) / max 1.0e-7 tGemmD

  -- 2. Multi-core FP32 GEMM (256x256 -> 33.55 MFLOP)
  let v256f = VS.generate (256 * 256) (\i -> fromIntegral (i `mod` 19) * 0.01 :: Float)
      in256f =
        bindHostInput @(IxProd (IxFin 256) (IxFin 256)) "A" v256f
          . bindHostInput @(IxProd (IxFin 256) (IxFin 256)) "B" v256f
          $ emptyHostInputs
      tGemm256f =
        matmul
          (inputTab @(IxProd (IxFin 256) (IxFin 256)) @Float "A")
          (inputTab @(IxProd (IxFin 256) (IxFin 256)) @Float "B")
  tGemmF <- measureCPUKernelSec bCfg parCfg 1 emptyDimEnv in256f tGemm256f
  let measFlopsF32 = (2.0 * 256.0 * 256.0 * 256.0) / max 1.0e-7 tGemmF

  -- 3. Single-core FP64 GEMM (64x64 -> 524 KFLOP, repeated inside C)
  let v64d = VS.generate (64 * 64) (\i -> fromIntegral (i `mod` 17) * 0.01 :: Double)
      in64d =
        bindHostInput @(IxProd (IxFin 64) (IxFin 64)) "A" v64d
          . bindHostInput @(IxProd (IxFin 64) (IxFin 64)) "B" v64d
          $ emptyHostInputs
      tGemm64d =
        matmul
          (inputTab @(IxProd (IxFin 64) (IxFin 64)) @Double "A")
          (inputTab @(IxProd (IxFin 64) (IxFin 64)) @Double "B")
  tSerGemmD <- measureCPUKernelSec bCfg serCfg 16 emptyDimEnv in64d tGemm64d
  let measSingleF64 = (2.0 * 64.0 * 64.0 * 64.0) / max 1.0e-7 tSerGemmD

  -- 4. Memory hierarchy streaming SAXPY (y = 2.5*x + z, 24 bytes/elem R+R+W)
  let measureSaxpy cfg innerReps n = do
        let dEnv = bindDim "N" n emptyDimEnv
            vx = VS.generate n (\i -> fromIntegral (i `mod` 23) * 0.1 :: Double)
            vy = VS.generate n (\i -> fromIntegral (i `mod` 31) * 0.1 :: Double)
            inp =
              bindHostInput @(IxDyn "N") "X" vx
                . bindHostInput @(IxDyn "N") "Y" vy
                $ emptyHostInputs
            tab =
              let x = inputTab @(IxDyn "N") @Double "X"
                  y = inputTab @(IxDyn "N") @Double "Y"
               in forIx (\i -> 2.5 * (x ! i) + (y ! i))
        t <- measureCPUKernelSec bCfg cfg innerReps dEnv inp tab
        pure ((24.0 * fromIntegral n) / max 1.0e-8 t)

      l1Cap = max 16384 (clSizeBytes (cpuL1d base))
      l2Cap = max 65536 (clSizeBytes (cpuL2 base))
      l3Cap = max (1024 * 1024) (clSizeBytes (cpuL3 base))
      nL1 = max 256 (l1Cap `div` 48) -- ~50% of L1d across 3 arrays
      nL2 = max 2048 (l2Cap `div` 48) -- ~50% of L2 across 3 arrays
      nL3 = max 16384 (l3Cap `div` 48) -- ~50% of L3 across 3 arrays
      nDram = max (4 * 1024 * 1024) ((l3Cap * 4) `div` 24) -- >= 96 MiB (> 4x L3)
  bwL1Core <- measureSaxpy serCfg 64 nL1
  bwL2Core <- measureSaxpy serCfg 16 nL2
  bwL3Agg <- measureSaxpy parCfg 4 nL3
  bwDram <- measureSaxpy parCfg 1 nDram
  let effDram = max 1.0e9 bwDram
      effL3 = max effDram bwL3Agg
      effL2Core = max (effL3 / fromIntegral nCores) bwL2Core
      effL1Core = max effL2Core bwL1Core

  -- 5. 2D Transpose bandwidth ratio (compare 1024x1024 transpose vs 1024x1024
  --    unit-stride copy at the exact same working-set size!)
  let v1kd = VS.generate (1024 * 1024) (\i -> fromIntegral (i `mod` 37) * 0.01 :: Double)
      inTr = bindHostInput @(IxProd (IxFin 1024) (IxFin 1024)) "A" v1kd emptyHostInputs
      tTr = transposeTab (inputTab @(IxProd (IxFin 1024) (IxFin 1024)) @Double "A")
      tCopy = forIx @(IxProd (IxFin 1024) (IxFin 1024)) (\i -> (inputTab @(IxProd (IxFin 1024) (IxFin 1024)) @Double "A" ! i) + 0.0)
  dtTr <- measureCPUKernelSec bCfg parCfg 1 emptyDimEnv inTr tTr
  dtCopy <- measureCPUKernelSec bCfg parCfg 1 emptyDimEnv inTr tCopy
  let trRatio = max 0.20 (min 1.0 (dtCopy / max 1.0e-7 dtTr))

  -- 6. Transcendental throughput (exp(-x*x) + sin(3*x): 42.0 transcendental FLOPs/elem)
  let nTr = 262144 :: Int
      vTrD = VS.generate nTr (\i -> fromIntegral (i `mod` 100) * 0.01 :: Double)
      inTrD = bindHostInput @(IxFin 262144) "X" vTrD emptyHostInputs
      tabTrD =
        let x = inputTab @(IxFin 262144) @Double "X"
         in forIx (\i -> exp (-(x ! i) * (x ! i)) + sin (3.0 * (x ! i)))
  dtExpD <- measureCPUKernelSec bCfg parCfg 1 emptyDimEnv inTrD tabTrD
  let measTranscF64 = (42.0 * fromIntegral nTr) / max 1.0e-7 dtExpD

      vTrF = VS.generate nTr (\i -> fromIntegral (i `mod` 100) * 0.01 :: Float)
      inTrF = bindHostInput @(IxFin 262144) "X" vTrF emptyHostInputs
      tabTrF =
        let x = inputTab @(IxFin 262144) @Float "X"
         in forIx (\i -> exp (-(x ! i) * (x ! i)) + sin (3.0 * (x ! i)))
  dtExpF <- measureCPUKernelSec bCfg parCfg 1 emptyDimEnv inTrF tabTrF
  let measTranscF32 = (42.0 * fromIntegral nTr) / max 1.0e-7 dtExpF

  -- 7. Serial recurrence latency (scanIx over 32768 F64)
  let vSc = VS.generate 32768 (\i -> fromIntegral (i `mod` 17) * 0.01 :: Double)
      inSc = bindHostInput @(IxFin 32768) "X" vSc emptyHostInputs
      tabSc = scanIx (lit (0.0 :: Double)) (inputTab @(IxFin 32768) @Double "X") (\c x -> c * 0.99 + x)
  dtSc <- measureCPUKernelSec bCfg parCfg 1 emptyDimEnv inSc tabSc
  let measSerialNs = max 0.5 ((dtSc / 32768.0) * 1.0e9)

  -- 8. Parallel grid launch & barrier latency via 1 vs 17 iterations of
  --    16384-elem reduction+broadcast (above parallel threshold so Argobots
  --    barriers actually execute: 2 barriers per step)
  let vBar = VS.generate 16384 (\i -> fromIntegral (i `mod` 11) * 0.01 :: Double)
      inBar = bindHostInput @(IxFin 16384) "S" vBar emptyHostInputs
      tabBar =
        let s0 = inputTab @(IxFin 16384) @Double "S"
            stepFn _ st =
              let s = sumIx @(IxFin 16384) (\j -> st ! j)
                  nxt = forIx @(IxFin 16384) (\i -> (st ! i) * 0.5 + s * 1.0e-6)
               in concatTab nxt (forIx @IxUnit (const 0.0))
         in fst (iterateSteps @(IxDyn "Steps") @(IxFin 16384) @IxUnit stepFn s0)
  dtBar1 <- measureCPUKernelSec bCfg parCfg 1 (bindDim "Steps" 1 emptyDimEnv) inBar tabBar
  dtBar17 <- measureCPUKernelSec bCfg parCfg 1 (bindDim "Steps" 17 emptyDimEnv) inBar tabBar
  let perStepSec = max 5.0e-7 ((dtBar17 - dtBar1) / 16.0)
      -- Subtract L2/L3 work (~16384 * 24 B) to isolate sync barrier time
      tinyWorkSec = (16384.0 * 24.0) / max 1.0e9 (effL2Core * fromIntegral nCores)
      measBarrierNs = max 500.0 (min 50000.0 (((max 1.0e-6 (perStepSec - tinyWorkSec)) / 2.0) * 1.0e9))
      measLaunchNs = max 200.0 (min 100000.0 ((dtBar1 - perStepSec) * 1.0e9))

  pure
    base
      { cpuL1d = (cpuL1d base) {clBandwidth = effL1Core},
        cpuL2 = (cpuL2 base) {clBandwidth = effL2Core},
        cpuL3 = (cpuL3 base) {clBandwidth = effL3},
        cpuDramBandwidth = effDram,
        cpuParLaunchNs = measLaunchNs,
        cpuPeakFlopsF64 = measFlopsF64,
        cpuPeakFlopsF32 = measFlopsF32,
        cpuSingleCoreFlopsF64 = measSingleF64,
        cpuTranscFlopsF64 = measTranscF64,
        cpuTranscFlopsF32 = measTranscF32,
        cpuSyncBarrierNs = measBarrierNs,
        cpuSerialStepNs = measSerialNs,
        cpuTransposeBwRatio = trRatio,
        cpuPerfSource = PerfMeasured
      }

--------------------------------------------------------------------------------
-- 2. GPU Microbenchmark Calibration
--------------------------------------------------------------------------------

-- | Measure actual sustained GPU performance rates on a live CUDA device and
-- context, returning a 'PerfMeasured' 'GPUProfile'.
calibrateGPUProfile :: CBuildConfig -> CUdevice -> CUctx -> IO GPUProfile
calibrateGPUProfile bCfg dev ctx = do
  feats <- observeCUDAFeatures dev
  base <- observeGPUProfile dev
  let gpuCfg =
        defaultCUDACompileConfig
          { cudaBlockSize = 256,
            cudaTileDim = 16,
            cudaSingleKernel = True,
            cudaHardwareProfile = base,
            cudaILPConfig = defaultGPUILPConfig {ilpHardwareProfile = HWProfileGPU base}
          }

  -- 0. Warmup GPU out of idle P8 power state into P0 boost clocks using FP32 GEMM
  let v512f = VS.generate (512 * 512) (\i -> fromIntegral (i `mod` 19) * 0.01 :: Float)
      in512f =
        bindHostInput @(IxProd (IxFin 512) (IxFin 512)) "A" v512f
          . bindHostInput @(IxProd (IxFin 512) (IxFin 512)) "B" v512f
          $ emptyHostInputs
      tGemm512f =
        matmul
          (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Float "A")
          (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Float "B")
  _ <- measureGPUKernelSec feats dev ctx bCfg gpuCfg emptyDimEnv in512f tGemm512f

  -- 1. Kernel launch latency (tiny 32-element kernel)
  let vTiny = VS.replicate 32 (1.0 :: Float)
      inTiny = bindHostInput @(IxFin 32) "X" vTiny emptyHostInputs
      tabTiny = forIx @(IxFin 32) (\i -> (inputTab @(IxFin 32) @Float "X" ! i) + 1.0)
  dtLaunch <- measureGPUKernelSec feats dev ctx bCfg gpuCfg emptyDimEnv inTiny tabTiny
  let measLaunchNs = max 500.0 (min 200000.0 (dtLaunch * 1.0e9))

  -- 2. FP32 GEMM (512x512 -> 268.4 MFLOP)
  dtGemmF <- measureGPUKernelSec feats dev ctx bCfg gpuCfg emptyDimEnv in512f tGemm512f
  let measFP32 = (2.0 * 512.0 * 512.0 * 512.0) / max 1.0e-7 (max (0.5 * dtGemmF) (dtGemmF - dtLaunch))

  -- 3. FP64 GEMM (512x512 -> 268.4 MFLOP; saturates all SMs at P0 boost clock)
  let v512d = VS.generate (512 * 512) (\i -> fromIntegral (i `mod` 19) * 0.01 :: Double)
      in512d =
        bindHostInput @(IxProd (IxFin 512) (IxFin 512)) "A" v512d
          . bindHostInput @(IxProd (IxFin 512) (IxFin 512)) "B" v512d
          $ emptyHostInputs
      tGemm512d =
        matmul
          (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Double "A")
          (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Double "B")
  dtGemmD <- measureGPUKernelSec feats dev ctx bCfg gpuCfg emptyDimEnv in512d tGemm512d
  let measFP64 = (2.0 * 512.0 * 512.0 * 512.0) / max 1.0e-7 (max (0.5 * dtGemmD) (dtGemmD - dtLaunch))

  -- 4. HBM Streaming Bandwidth (4M F64 = 96 MiB R+R+W)
  let nHbm = 4194304 :: Int
      v4md = VS.generate nHbm (\i -> fromIntegral (i `mod` 29) * 0.1 :: Double)
      inHbm =
        bindHostInput @(IxFin 4194304) "X" v4md
          . bindHostInput @(IxFin 4194304) "Y" v4md
          $ emptyHostInputs
      tabHbm =
        let x = inputTab @(IxFin 4194304) @Double "X"
            y = inputTab @(IxFin 4194304) @Double "Y"
         in forIx (\i -> 2.5 * (x ! i) + (y ! i))
  dtHbm <- measureGPUKernelSec feats dev ctx bCfg gpuCfg emptyDimEnv inHbm tabHbm
  let measHbmBw = (24.0 * fromIntegral nHbm) / max 1.0e-7 (max (0.5 * dtHbm) (dtHbm - dtLaunch))

  -- 5. L2 Cache Streaming Bandwidth (16 iterations inside iterateSteps on
  --    working set <= L2/2; account for both compute + ping-pong traffic = 32 B/elem/step)
  let nL2 = max 8192 (min 262144 (gpuL2Bytes base `div` 32))
      vL2 = VS.generate nL2 (\i -> fromIntegral (i `mod` 23) * 0.1 :: Double)
      inL2 = bindHostInput @(IxDyn "NL2") "S" vL2 emptyHostInputs
      tabL2 =
        let s0 = inputTab @(IxDyn "NL2") @Double "S"
            stepFn _ st = concatTab (forIx (\i -> (st ! i) * 1.0001 + 0.25)) (forIx @IxUnit (const 0.0))
         in fst (iterateSteps @(IxFin 16) @(IxDyn "NL2") @IxUnit stepFn s0)
  dtL2 <- measureGPUKernelSec feats dev ctx bCfg gpuCfg (bindDim "NL2" nL2 emptyDimEnv) inL2 tabL2
  let measL2Bw =
        max
          (measHbmBw * 1.25)
          ((16.0 * 32.0 * fromIntegral nL2) / max 1.0e-7 (max (0.5 * dtL2) (dtL2 - dtLaunch)))

  -- 6. Transcendental throughput (exp(-x*x) + sin(3*x): 42.0 transcendental FLOPs/elem)
  let nTr = 524288 :: Int
      vTrF = VS.generate nTr (\i -> fromIntegral (i `mod` 100) * 0.01 :: Float)
      inTrF = bindHostInput @(IxFin 524288) "X" vTrF emptyHostInputs
      tabTrF =
        let x = inputTab @(IxFin 524288) @Float "X"
         in forIx (\i -> exp (-(x ! i) * (x ! i)) + sin (3.0 * (x ! i)))
  dtTrF <- measureGPUKernelSec feats dev ctx bCfg gpuCfg emptyDimEnv inTrF tabTrF
  let measTranscF32 = (42.0 * fromIntegral nTr) / max 1.0e-7 (max (0.5 * dtTrF) (dtTrF - dtLaunch))

      vTrD = VS.generate nTr (\i -> fromIntegral (i `mod` 100) * 0.01 :: Double)
      inTrD = bindHostInput @(IxFin 524288) "X" vTrD emptyHostInputs
      tabTrD =
        let x = inputTab @(IxFin 524288) @Double "X"
         in forIx (\i -> exp (-(x ! i) * (x ! i)) + sin (3.0 * (x ! i)))
  dtTrD <- measureGPUKernelSec feats dev ctx bCfg gpuCfg emptyDimEnv inTrD tabTrD
  let measTranscF64 = (42.0 * fromIntegral nTr) / max 1.0e-7 (max (0.5 * dtTrD) (dtTrD - dtLaunch))

  -- 7. Single-thread GPU serial recurrence latency (scanIx over 8192 F64)
  let vSc = VS.generate 8192 (\i -> fromIntegral (i `mod` 17) * 0.01 :: Double)
      inSc = bindHostInput @(IxFin 8192) "X" vSc emptyHostInputs
      tabSc = scanIx (lit (0.0 :: Double)) (inputTab @(IxFin 8192) @Double "X") (\c x -> c * 0.99 + x)
  dtSc <- measureGPUKernelSec feats dev ctx bCfg gpuCfg emptyDimEnv inSc tabSc
  let measSerialNs = max 5.0 ((max (0.5 * dtSc) (dtSc - dtLaunch) / 8192.0) * 1.0e9)

  -- 8. Cooperative grid barrier latency (1 vs 17 iterations of 4096-elem reduction+broadcast)
  let vBar = VS.generate 4096 (\i -> fromIntegral (i `mod` 11) * 0.01 :: Double)
      inBar = bindHostInput @(IxFin 4096) "S" vBar emptyHostInputs
      tabBar =
        let s0 = inputTab @(IxFin 4096) @Double "S"
            stepFn _ st =
              let s = sumIx @(IxFin 4096) (\j -> st ! j)
                  nxt = forIx @(IxFin 4096) (\i -> (st ! i) * 0.5 + s * 1.0e-6)
               in concatTab nxt (forIx @IxUnit (const 0.0))
         in fst (iterateSteps @(IxDyn "Steps") @(IxFin 4096) @IxUnit stepFn s0)
  dtBar1 <- measureGPUKernelSec feats dev ctx bCfg gpuCfg (bindDim "Steps" 1 emptyDimEnv) inBar tabBar
  dtBar17 <- measureGPUKernelSec feats dev ctx bCfg gpuCfg (bindDim "Steps" 17 emptyDimEnv) inBar tabBar
  let perStepSec = max 5.0e-7 ((dtBar17 - dtBar1) / 16.0)
      measBarrierNs = max 500.0 (min 100000.0 ((perStepSec / 2.0) * 1.0e9))

  pure
    base
      { gpuHbmBandwidth = measHbmBw,
        gpuPeakFP32Flops = measFP32,
        gpuPeakFP64Flops = measFP64,
        gpuL2Bandwidth = measL2Bw,
        gpuTranscFlopsF32 = measTranscF32,
        gpuTranscFlopsF64 = measTranscF64,
        gpuLaunchLatencyNs = measLaunchNs,
        gpuBarrierLatencyNs = measBarrierNs,
        gpuSerialStepNs = measSerialNs,
        gpuPerfSource = PerfMeasured
      }

-- | Calibrate CUDA device 0 if available, falling back to 'a100Profile' on
-- headless CPU-only hosts.
calibrateDefaultGPUProfile :: CBuildConfig -> IO GPUProfile
calibrateDefaultGPUProfile bCfg = do
  eRes <- try @SomeException $
    runInBoundThreadIfSupported $ do
      cuInit 0
      alloca $ \pctx ->
        withCuDevice 0 $ \dev ->
          withCuCtx pctx 0 dev $ \ctx ->
            calibrateGPUProfile bCfg dev ctx
  case eRes of
    Right gp -> pure gp
    Left _ -> pure a100Profile

-- | Calibrate either CPU or GPU into a 'HardwareProfile'.
calibrateHardwareProfile :: CBuildConfig -> Bool -> IO HardwareProfile
calibrateHardwareProfile bCfg useGPU =
  if useGPU
    then HWProfileGPU <$> calibrateDefaultGPUProfile bCfg
    else HWProfileCPU <$> calibrateCPUProfile bCfg

-- | Calibrate both host CPU and optional CUDA device 0 into a 'MachineProfile'.
calibrateMachineProfile :: CBuildConfig -> IO MachineProfile
calibrateMachineProfile bCfg = do
  cp <- calibrateCPUProfile bCfg
  eGpu <- try @SomeException $
    runInBoundThreadIfSupported $ do
      cuInit 0
      alloca $ \pctx ->
        withCuDevice 0 $ \dev ->
          withCuCtx pctx 0 dev $ \ctx ->
            calibrateGPUProfile bCfg dev ctx
  let mGpu = case eGpu of
        Right gp -> Just gp
        Left _ -> Nothing
  pure (MachineProfile cp mGpu)

calibrateAndSaveCPUProfile :: CBuildConfig -> FilePath -> IO CPUProfile
calibrateAndSaveCPUProfile bCfg path = do
  cp <- calibrateCPUProfile bCfg
  saveHardwareProfile path (HWProfileCPU cp)
  pure cp

calibrateAndSaveGPUProfile :: CBuildConfig -> CUdevice -> CUctx -> FilePath -> IO GPUProfile
calibrateAndSaveGPUProfile bCfg dev ctx path = do
  gp <- calibrateGPUProfile bCfg dev ctx
  saveHardwareProfile path (HWProfileGPU gp)
  pure gp

calibrateAndSaveMachineProfile :: CBuildConfig -> FilePath -> IO MachineProfile
calibrateAndSaveMachineProfile bCfg path = do
  mp <- calibrateMachineProfile bCfg
  saveMachineProfile path mp
  pure mp
