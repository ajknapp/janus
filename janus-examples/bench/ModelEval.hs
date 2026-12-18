{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Model Realism Validation Harness (@janus-model-eval@).
--
-- Compares three cost-model predictions against actual pure-kernel execution
-- times on both CPU and GPU:
--
--   1. __Old (Legacy Analytical)__: reproduces the pre-upgrade analytical cost
--      model (theoretical peak FMA applied to FP64/transcendentals, flat DRAM/HBM
--      bandwidth, unscaled @NIterate@, naive @NRunST@/@NKScanSeq@/@STWhile@).
--   2. __New (Analytical)__: upgraded structural model ('estimateClusterPlanRuntime')
--      using auto-detected analytical CPU/GPU profiles.
--   3. __New (Calibrated)__: upgraded structural model using measured hardware
--      profile data from @--calibrate FILE@ or @--hw-profile FILE@.
--
-- Evaluates across three suites:
--   * @micro@      — 11 core micro-workloads (GEMM f64/f32, SAXPY f64/f32,
--                    transcendental exp+sin f64/f32, transpose, Cholesky,
--                    assocScan, scanIx, iterateSteps)
--   * @examples@   — 11 real @janus-examples/@ kernels
--   * @scalebench@ — 8 representative @janus-examples/bench/@ (@ScaleBench@)
--                    workloads spanning all 4 benchmark groups
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (forM, when)
import Data.Char (toLower)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IM
import Data.Int (Int64)
import Data.List (intercalate)
import qualified Data.Text as Text
import qualified Data.Vector.Storable as VS
import GHC.Clock (getMonotonicTimeNSec)
import Janus.Backend.C.Build (CBuildConfig (..), defaultCBuildConfig)
import qualified Janus.Examples.ConjugateGradientPDE as CGPDE
import qualified Janus.Examples.FFTConvDeblur as FFTDeblur
import qualified Janus.Examples.FluidSim as FluidSim
import qualified Janus.Examples.GaussianProcess as GP
import qualified Janus.Examples.GraphPaths as GraphPaths
import qualified Janus.Examples.Mandelbrot as Mandelbrot
import qualified Janus.Examples.OptimalTransport as OT
import qualified Janus.Examples.PrefixScanFinance as FinScan
import qualified Janus.Examples.ReactionDiffusion as RD
import qualified Janus.Examples.Regression as Reg
import qualified Janus.Examples.Schrodinger as Schrod
import Janus.Tensor
import Janus.Tensor.AD.HKD (ADVal (..))
import Janus.Tensor.Compile.ILP.Cost (ilpCostModelFromHardware)
import Janus.Tensor.Compile.ILP.Model
  ( FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    extractFusionGraphMulti,
  )
import Janus.Tensor.Compile.ILP.Solver (defaultSolverConfig)
import Janus.Tensor.DSL (inputTab)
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

--------------------------------------------------------------------------------
-- 1. CLI Options
--------------------------------------------------------------------------------

data EvalOpts = EvalOpts
  { eoCalibrate :: !(Maybe FilePath),
    eoCalibrateOnly :: !Bool,
    eoHwProfile :: !(Maybe FilePath),
    eoSuite :: !String,
    eoBackend :: !String,
    eoCsv :: !(Maybe FilePath),
    eoCacheDir :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

evalOptsParser :: Parser EvalOpts
evalOptsParser =
  EvalOpts
    <$> optional
      ( strOption
          ( long "calibrate"
              <> metavar "FILE"
              <> help "Run live CPU/GPU microbenchmark calibration, save to FILE, and use it"
          )
      )
    <*> switch
      ( long "calibrate-only"
          <> help "Exit after writing the calibrated profile (requires --calibrate)"
      )
    <*> optional
      ( strOption
          ( long "hw-profile"
              <> metavar "FILE"
              <> help "Load a measured .hw profile file for the calibrated model"
          )
      )
    <*> strOption
      ( long "suite"
          <> metavar "all|micro|examples|scalebench"
          <> value "all"
          <> showDefault
          <> help "Benchmark suite to evaluate"
      )
    <*> strOption
      ( long "backend"
          <> metavar "both|cpu|gpu"
          <> value "both"
          <> showDefault
          <> help "Backend(s) to evaluate"
      )
    <*> optional
      ( strOption
          ( long "csv"
              <> metavar "FILE"
              <> help "Write detailed validation results to CSV"
          )
      )
    <*> optional
      ( strOption
          ( long "cache-dir"
              <> metavar "DIR"
              <> help "Compiled C/CUDA kernel cache directory"
          )
      )

--------------------------------------------------------------------------------
-- 2. Legacy Old-Model Predictor (Pre-Upgrade Analytical Baseline)
--------------------------------------------------------------------------------

-- | Faithful reproduction of the pre-upgrade analytical ILP cost model:
-- uses theoretical peak FMA (even for GPU FP64 and transcendentals), flat
-- DRAM/HBM bandwidth, unscaled @NIterate@ body, naive @NRunST@/@NKScanSeq@
-- costing, and no smooth Roofline blending.
legacyOldModelPredictSec :: HardwareProfile -> DimEnv -> SomeRawNode -> Double
legacyOldModelPredictSec hw dEnv rootSome =
  let (peakFlops, memBw, kernOH) = case hw of
        HWProfileCPU cpu ->
          (max 1.0 (cpuAnalyticalPeakFlopsDouble cpu), max 1.0 (cpuDramBandwidth cpu), 1.0e-6)
        HWProfileGPU gpu ->
          -- Pre-upgrade bug: always used FP32 gpuPeakFP32Flops even for FP64!
          (max 1.0 (gpuPeakFP32Flops gpu), max 1.0 (gpuHbmBandwidth gpu), 5.0e-6)
      p1Cfg =
        ILPPhase1Config
          { p1CostModel = ilpCostModelFromHardware hw,
            p1HardwareProfile = hw,
            p1SolverConfig = defaultSolverConfig,
            p1EnableHorizontal = True,
            p1EnableDiagonal = True,
            p1EnableLayoutOpt = False,
            p1EnableTriangleCuts = False,
            p1ContractTopK = 1,
            p1MaxClusterSize = 32,
            p1MaxHorizDegree = 8,
            p1TargetCUDA = case hw of HWProfileGPU _ -> True; _ -> False,
            p1UseParallel = True,
            p1SyncPenalty = kernOH
          }
      fg = extractFusionGraphMulti p1Cfg defaultPlanConfig dEnv [rootSome]
      inBytesMap =
        IM.fromListWith
          (+)
          [ (fgeDst e, fromIntegral (fgnNumElems srcN * fgnElemBytes srcN) :: Double)
            | e <- fgEdges fg,
              Just srcN <- [IM.lookup (fgeSrc e) (fgNodes fg)]
          ]
      nodeSec n =
        let elems = fromIntegral (max 1 (fgnNumElems n)) :: Double
            outB = elems * fromIntegral (max 1 (fgnElemBytes n))
            inB = IM.findWithDefault 0.0 (fgnId n) inBytesMap
            ioSec = (inB + outB) / memBw
         in case fgnKind n of
              NKInput -> 0.0
              NKContract ->
                max 1.0 (fgnComputeCost n) / peakFlops + ioSec + kernOH
              NKRunST ->
                -- Pre-upgrade bug: flat 4 FLOPs per output element (ignored STFor/STContractUpdate)
                (elems * 4.0) / peakFlops + ioSec + kernOH
              NKRunSTMulti ->
                (elems * 4.0) / peakFlops + ioSec + kernOH
              NKRunAccum ->
                (elems * 4.0) / peakFlops + ioSec + kernOH
              NKIterate ->
                -- Pre-upgrade bug: did not scale inner body by nSteps
                ioSec + kernOH
              NKScanSeq ->
                -- Pre-upgrade bug: treated sequential scan as parallel FLOPs/BW
                (elems * max 2.0 (fgnComputeCost n)) / peakFlops + ioSec + kernOH
              NKAssocScan ->
                (elems * max 2.0 (fgnComputeCost n)) / peakFlops + ioSec + kernOH
              _ ->
                (elems * max 1.0 (fgnComputeCost n)) / peakFlops + ioSec + kernOH
      totalSec = sum (map nodeSec (IM.elems (fgNodes fg)))
   in max 1.0e-9 totalSec

--------------------------------------------------------------------------------
-- 3. New Model Prediction Helper
--------------------------------------------------------------------------------

predictNewCPU :: CPUProfile -> DimEnv -> SomeRawNode -> (Double, Double)
predictNewCPU cpu dEnv (SomeRawNode raw) =
  let ilpCfg =
        defaultCPUILPConfig
          { ilpExecMode = ExecGrid,
            ilpHardwareProfile = HWProfileCPU cpu,
            ilpUseParallel = True
          }
      cplan = optimizeToClusterPlan ilpCfg defaultPlanConfig dEnv raw
      st = cpStats cplan
   in (isEstRuntimeSec st, isPhase1Objective st * 1.0e-8)

predictNewGPU :: GPUProfile -> DimEnv -> SomeRawNode -> (Double, Double)
predictNewGPU gpu dEnv (SomeRawNode raw) =
  let ilpCfg =
        defaultGPUILPConfig
          { ilpExecMode = ExecGrid,
            ilpTargetCUDA = True,
            ilpHardwareProfile = HWProfileGPU gpu
          }
      cplan = optimizeToClusterPlan ilpCfg defaultPlanConfig dEnv raw
      st = cpStats cplan
   in (isEstRuntimeSec st, isPhase1Objective st * 1.0e-8)

--------------------------------------------------------------------------------
-- 4. Pure-Kernel Timing Harness (CPU + Persistent-Context GPU)
--------------------------------------------------------------------------------

data EvalKernel = forall i a. (IxSet i, TensorScalar a) => EvalKernel !String !String !DimEnv !HostInputMap !(Tab i (Expr a))

data EvalRow = EvalRow
  { erSuite :: !String,
    erName :: !String,
    erBackend :: !String,
    erActualSec :: !Double,
    erOldSec :: !Double,
    erNewAnaSec :: !Double,
    erNewCalSec :: !Double,
    erNewCalObjSec :: !Double
  }
  deriving (Eq, Show)

timeKernelCPU ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CBuildConfig ->
  CPUProfile ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO Double
timeKernelCPU bCfg cpu dEnv hostInputs tab =
  let cfg =
        defaultCompileConfig
          { ccHardwareProfile = cpu,
            ccILPConfig =
              defaultCPUILPConfig
                { ilpExecMode = ExecGrid,
                  ilpHardwareProfile = HWProfileCPU cpu,
                  ilpUseParallel = True
                }
          }
   in measureCPUKernelSec bCfg cfg 1 dEnv hostInputs tab

timeKernelGPU ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  CUDABenchSession ->
  CBuildConfig ->
  GPUProfile ->
  DimEnv ->
  HostInputMap ->
  Tab i (Expr a) ->
  IO Double
timeKernelGPU sess bCfg gpu dEnv hostInputs tab =
  let cfg =
        defaultCUDACompileConfig
          { cudaBlockSize = 256,
            cudaTileDim = 16,
            cudaSingleKernel = True,
            cudaHardwareProfile = gpu,
            cudaILPConfig =
              defaultGPUILPConfig
                { ilpExecMode = ExecGrid,
                  ilpTargetCUDA = True,
                  ilpHardwareProfile = HWProfileGPU gpu
                }
          }
   in measureGPUKernelWithSession sess bCfg cfg dEnv hostInputs tab

--------------------------------------------------------------------------------
-- 5. Suite A (Micro-Workloads) & Suite B (janus-examples/ Real Kernels)
--------------------------------------------------------------------------------

mkMicroSuite :: [EvalKernel]
mkMicroSuite =
  let v512d = VS.generate (512 * 512) (\i -> fromIntegral ((i * 17 + 3) `mod` 97) * 0.01 :: Double)
      v512f = VS.map realToFrac v512d :: VS.Vector Float
      v4Md = VS.generate 4194304 (\i -> fromIntegral (i `mod` 1024) * 0.001 :: Double)
      v4Mf = VS.map realToFrac v4Md :: VS.Vector Float
      v1Md = VS.generate 1048576 (\i -> fromIntegral (i `mod` 1024) * 0.0005 + 0.1 :: Double)
      v1Mf = VS.map realToFrac v1Md :: VS.Vector Float
      v1024d = VS.generate (1024 * 1024) (\i -> fromIntegral (i `mod` 251) * 0.01 :: Double)
      vSpd512 = VS.generate (512 * 512) $ \idx ->
        let r = idx `div` 512
            c = idx `mod` 512
         in if r == c then 600.0 :: Double else 0.001 * fromIntegral ((r + c) `mod` 17)
      v256k = VS.generate 262144 (\i -> fromIntegral (i `mod` 127) * 1.0e-4 :: Double)
      v256m = VS.generate (256 * 256) (\i -> fromIntegral ((i * 13 + 7) `mod` 89) * 0.002 :: Double)
      inGemmD =
        bindHostInput @(IxProd (IxFin 512) (IxFin 512)) "A" v512d
          . bindHostInput @(IxProd (IxFin 512) (IxFin 512)) "B" v512d
          $ emptyHostInputs
      inGemmF =
        bindHostInput @(IxProd (IxFin 512) (IxFin 512)) "A" v512f
          . bindHostInput @(IxProd (IxFin 512) (IxFin 512)) "B" v512f
          $ emptyHostInputs
      inSaxpyD =
        bindHostInput @(IxFin 4194304) "X" v4Md
          . bindHostInput @(IxFin 4194304) "Y" v4Md
          $ emptyHostInputs
      inSaxpyF =
        bindHostInput @(IxFin 4194304) "X" v4Mf
          . bindHostInput @(IxFin 4194304) "Y" v4Mf
          $ emptyHostInputs
      inTrD = bindHostInput @(IxFin 1048576) "X" v1Md emptyHostInputs
      inTrF = bindHostInput @(IxFin 1048576) "X" v1Mf emptyHostInputs
      inTpose = bindHostInput @(IxProd (IxFin 1024) (IxFin 1024)) "A" v1024d emptyHostInputs
      inChol = bindHostInput @(IxProd (IxFin 512) (IxFin 512)) "A" vSpd512 emptyHostInputs
      inScan1M = bindHostInput @(IxFin 1048576) "X" v1Md emptyHostInputs
      inScan256k = bindHostInput @(IxFin 262144) "X" v256k emptyHostInputs
      inIter =
        bindHostInput @(IxProd (IxFin 256) (IxFin 256)) "S" v256m
          . bindHostInput @(IxProd (IxFin 256) (IxFin 256)) "W" v256m
          $ emptyHostInputs
   in [ EvalKernel "micro" "gemm_512_f64" emptyDimEnv inGemmD $
          matmul
            (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Double "A")
            (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Double "B"),
        EvalKernel "micro" "gemm_512_f32" emptyDimEnv inGemmF $
          matmul
            (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Float "A")
            (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Float "B"),
        EvalKernel "micro" "saxpy_4M_f64" emptyDimEnv inSaxpyD $
          let x = inputTab @(IxFin 4194304) @Double "X"
              y = inputTab @(IxFin 4194304) @Double "Y"
           in forIx @(IxFin 4194304) (\i -> lit (2.5 :: Double) * (x ! i) + (y ! i)),
        EvalKernel "micro" "saxpy_4M_f32" emptyDimEnv inSaxpyF $
          let x = inputTab @(IxFin 4194304) @Float "X"
              y = inputTab @(IxFin 4194304) @Float "Y"
           in forIx @(IxFin 4194304) (\i -> lit (2.5 :: Float) * (x ! i) + (y ! i)),
        EvalKernel "micro" "exp_sin_1M_f64" emptyDimEnv inTrD $
          let x = inputTab @(IxFin 1048576) @Double "X"
           in forIx @(IxFin 1048576) (\i -> exp (x ! i) + sin (x ! i)),
        EvalKernel "micro" "exp_sin_1M_f32" emptyDimEnv inTrF $
          let x = inputTab @(IxFin 1048576) @Float "X"
           in forIx @(IxFin 1048576) (\i -> exp (x ! i) + sin (x ! i)),
        EvalKernel "micro" "transpose_1024_f64" emptyDimEnv inTpose $
          transposeTab (inputTab @(IxProd (IxFin 1024) (IxFin 1024)) @Double "A"),
        EvalKernel "micro" "cholesky_512_f64" emptyDimEnv inChol $
          cholesky (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Double "A"),
        EvalKernel "micro" "assoc_scan_1M_f64" emptyDimEnv inScan1M $
          fmap getSum (assocScan (fmap Sum (inputTab @(IxFin 1048576) @Double "X"))),
        EvalKernel "micro" "scan_ix_256k_f64" emptyDimEnv inScan256k $
          scanIx (lit (0.0 :: Double)) (inputTab @(IxFin 262144) @Double "X") (\c x -> c * 0.999 + x),
        EvalKernel "micro" "iterate20_mm256_f64" (bindDim "Steps" 20 emptyDimEnv) inIter $
          let s0 = inputTab @(IxProd (IxFin 256) (IxFin 256)) @Double "S"
              w = inputTab @(IxProd (IxFin 256) (IxFin 256)) @Double "W"
              stepFn _ st =
                let mm = matmul st w
                    nxt = forIx (\i -> (mm ! i) * 0.001 + (st ! i) * 0.5)
                 in concatTab nxt (forIx @IxUnit (\_ -> lit (0.0 :: Double)))
           in fst (iterateSteps @(IxDyn "Steps") @(IxProd (IxFin 256) (IxFin 256)) @IxUnit stepFn s0)
      ]

mkExamplesSuite :: [EvalKernel]
mkExamplesSuite =
  let -- 1. Mandelbrot (300x200, maxIter=1000)
      dEnvMand = bindDim "H" 200 (bindDim "W" 300 emptyDimEnv)
      tabMand = Mandelbrot.mandelbrotTensor (lit 200.0) (lit 300.0) (lit 1000.0)

      -- 2. FluidSim single step (128x128)
      dEnvFluid = bindDim "JacobiPairs" 20 (bindDim "H" 128 (bindDim "W" 128 emptyDimEnv))
      vFluid = VS.generate (4 * 128 * 128) (\i -> sin (fromIntegral i * 0.01) * 0.1 :: Double)
      inFluid = bindHostInput @FluidSim.FluidState "S" vFluid emptyHostInputs
      tabFluid =
        FluidSim.fluidStepTensor
          (lit 0.05)
          (lit 2.0)
          (lit 10.0)
          (lit (0 :: Int64))
          (inputTab @FluidSim.FluidState @Double "S")

      -- 3. Schrodinger Strang step (128x128 2D FFT)
      dEnvSchrod = bindDim "N" 128 emptyDimEnv
      vSchrod = VS.generate (2 * 128 * 128) (\i -> cos (fromIntegral i * 0.005) * 0.01 :: Double)
      inSchrod = bindHostInput @Schrod.ComplexGrid2D "Psi" vSchrod emptyHostInputs
      tabSchrod =
        Schrod.strangStepTensor
          7
          (lit 10.0)
          (lit 0.01)
          (lit 5.0)
          (lit (0 :: Int64))
          (inputTab @Schrod.ComplexGrid2D @Double "Psi")

      -- 4. Regression RBF Kernel Ridge (NTrain=64, NEval=200)
      vXTr = VS.generate 64 (\i -> fromIntegral i / 64.0 :: Double)
      vYTr = VS.map (\x -> x + sin (20.0 * x)) vXTr
      vXEv = VS.generate 200 (\i -> fromIntegral i / 200.0 :: Double)
      inReg =
        bindHostInput @(IxFin Reg.NTrain) "XTr" vXTr
          . bindHostInput @(IxFin Reg.NTrain) "YTr" vYTr
          . bindHostInput @(IxFin Reg.NEval) "XEv" vXEv
          $ emptyHostInputs
      tabReg =
        Reg.rbfKernelRidge @Reg.NTrain @Reg.NEval
          (lit 0.15)
          (lit 1.0e-3)
          (inputTab @(IxFin Reg.NTrain) @Double "XTr")
          (inputTab @(IxFin Reg.NTrain) @Double "YTr")
          (inputTab @(IxFin Reg.NEval) @Double "XEv")

      -- 5. ReactionDiffusion Gray-Scott step (64x64)
      vRD = VS.generate (2 * 64 * 64) (\i -> if i < 64 * 64 then 0.8 else 0.2 :: Double)
      inRD = bindHostInput @(IxProd (IxFin 2) (IxProd (IxFin RD.GridN) (IxFin RD.GridN))) "S" vRD emptyHostInputs
      tabRD =
        RD.grayScottStep
          (lit 0.16)
          (lit 0.08)
          (lit 0.035)
          (lit 0.065)
          (lit 1.0)
          (lit (0 :: Int64))
          (inputTab @(IxProd (IxFin 2) (IxProd (IxFin RD.GridN) (IxFin RD.GridN))) @Double "S")

      -- 6. ConjugateGradientPDE 20-iter CG solve via cgStepTensor (24x24)
      vCGInit = VS.generate (3 * 24 * 24 + 1) (\i -> if i == 3 * 24 * 24 then 10.0 else sin (fromIntegral i * 0.1) :: Double)
      inCG = bindHostInput @(IxSum (IxProd (IxFin 3) (IxProd (IxFin CGPDE.GridN) (IxFin CGPDE.GridN))) IxUnit) "St0" vCGInit emptyHostInputs
      dEnvCG = bindDim "Steps" 20 emptyDimEnv
      tabCG =
        let st0 = inputTab @(IxSum (IxProd (IxFin 3) (IxProd (IxFin CGPDE.GridN) (IxFin CGPDE.GridN))) IxUnit) @Double "St0"
         in fst (iterateSteps @(IxDyn "Steps") @(IxSum (IxProd (IxFin 3) (IxProd (IxFin CGPDE.GridN) (IxFin CGPDE.GridN))) IxUnit) @(IxFin 1) (CGPDE.cgStepTensor (lit 0.1)) st0)

      -- 7. OptimalTransport Sinkhorn divergence (N=24)
      vPtsA = VS.generate (24 * 2) (\i -> fromIntegral i * 0.05 :: Double)
      vPtsB = VS.generate (24 * 2) (\i -> fromIntegral i * 0.05 + 0.3 :: Double)
      inOT =
        bindHostInput @(IxProd (IxFin OT.NPoints) (IxFin 2)) "X" vPtsA
          . bindHostInput @(IxProd (IxFin OT.NPoints) (IxFin 2)) "Y" vPtsB
          $ emptyHostInputs
      tabOT =
        forIx @IxUnit $ \_ ->
          OT.sinkhornDivergence
            (lit 0.1)
            (inputTab @(IxProd (IxFin OT.NPoints) (IxFin 2)) @Double "X")
            (inputTab @(IxProd (IxFin OT.NPoints) (IxFin 2)) @Double "Y")

      -- 8. GraphPaths TropicalMinSR shortest-path closure (V=64, 6 squarings)
      dEnvGP = bindDim "V" 64 emptyDimEnv
      vAdj = VS.generate (64 * 64) $ \idx ->
        let r = idx `div` 64
            c = idx `mod` 64
         in if r == c then 0.0 :: Double else 1.0 + fromIntegral ((r * 7 + c * 13) `mod` 29) * 0.1
      inGPaths = bindHostInput @(IxProd (IxDyn "V") (IxDyn "V")) "W" vAdj emptyHostInputs
      tabGPaths =
        GraphPaths.semiringClosure @TropicalMinSR @Double
          6
          (inputTab @(IxProd (IxDyn "V") (IxDyn "V")) @Double "W")

      -- 9. PrefixScanFinance portfolio analytics (256 days x 4 assets)
      vRet = VS.generate (256 * 4) (\i -> 0.001 * sin (fromIntegral i * 0.2) :: Double)
      vWts = VS.fromList [0.25, 0.25, 0.25, 0.25 :: Double]
      inFin =
        bindHostInput @(IxProd (IxFin FinScan.NDays) (IxFin FinScan.NAssets)) "R" vRet
          . bindHostInput @(IxFin FinScan.NAssets) "W" vWts
          $ emptyHostInputs
      tabFin =
        FinScan.portfolioAnalyticsKernel
          (lit 0.94)
          (inputTab @(IxProd (IxFin FinScan.NDays) (IxFin FinScan.NAssets)) @Double "R")
          (inputTab @(IxFin FinScan.NAssets) @Double "W")

      -- 10. FFTConvDeblur 2D Complex Wiener Deconvolution (32x32)
      vImg = VS.generate (32 * 32) (\i -> fromIntegral (i `mod` 32) / 32.0 :: Double)
      inDeblur = bindHostInput @(IxProd (IxFin FFTDeblur.ImgN) (IxFin FFTDeblur.ImgN)) "Y" vImg emptyHostInputs
      tabDeblur =
        FFTDeblur.wienerDeblurKernel
          (lit 1.5)
          (lit 0.01)
          (inputTab @(IxProd (IxFin FFTDeblur.ImgN) (IxFin FFTDeblur.ImgN)) @Double "Y")

      -- 11. GaussianProcess posterior prediction (NTrain=32, NTest=64)
      vGPX = VS.generate 32 (\i -> fromIntegral i / 32.0 :: Double)
      vGPY = VS.map (\x -> sin (6.0 * x)) vGPX
      vGPTe = VS.generate 64 (\i -> fromIntegral i / 64.0 :: Double)
      inGP =
        bindHostInput @(IxFin GP.NTrain) "XTr" vGPX
          . bindHostInput @(IxFin GP.NTrain) "YTr" vGPY
          . bindHostInput @(IxFin GP.NTest) "XTe" vGPTe
          $ emptyHostInputs
      tabGP =
        GP.gpPredictKernel
          (inputTab @(IxFin GP.NTrain) @Double "XTr")
          (inputTab @(IxFin GP.NTrain) @Double "YTr")
          (inputTab @(IxFin GP.NTest) @Double "XTe")
          (GP.GPParams (ADExpr (lit (-1.0))) (ADExpr (lit 0.0)) (ADExpr (lit (-3.0))))
   in [ EvalKernel "examples" "ex_mandelbrot" dEnvMand emptyHostInputs tabMand,
        EvalKernel "examples" "ex_fluidsim_step" dEnvFluid inFluid tabFluid,
        EvalKernel "examples" "ex_schrodinger_step" dEnvSchrod inSchrod tabSchrod,
        EvalKernel "examples" "ex_regression_rbf" emptyDimEnv inReg tabReg,
        EvalKernel "examples" "ex_reaction_diff" emptyDimEnv inRD tabRD,
        EvalKernel "examples" "ex_cg_pde" dEnvCG inCG tabCG,
        EvalKernel "examples" "ex_optimal_trans" emptyDimEnv inOT tabOT,
        EvalKernel "examples" "ex_graph_paths" dEnvGP inGPaths tabGPaths,
        EvalKernel "examples" "ex_prefix_finance" emptyDimEnv inFin tabFin,
        EvalKernel "examples" "ex_fft_deblur" emptyDimEnv inDeblur tabDeblur,
        EvalKernel "examples" "ex_gp_predict" emptyDimEnv inGP tabGP
      ]

-- | Representative subset of 8 ScaleBench benchmarks spanning all 4 groups
-- (2 per group: pde-physics, linalg-opt, ml-inference, graphs-scans).
representativeScaleBenches :: [BenchSpec]
representativeScaleBenches =
  let wanted =
        [ "conjugate-gradient-pde",
          "schrodinger",
          "regression",
          "optimal-transport",
          "pi",
          "bayesian-vi",
          "graph-paths",
          "prefix-scan-finance"
        ]
      allB =
        pdeAndPhysicsBenches
          <> linalgAndOptBenches
          <> mlAndInferenceBenches
          <> graphsAndScansBenches
   in [b | nm <- wanted, b <- allB, bsName b == nm]

--------------------------------------------------------------------------------
-- 6. Metrics & Reporting
--------------------------------------------------------------------------------

factorError :: Double -> Double -> Double
factorError predS actS
  | predS <= 0 || actS <= 0 = 1.0 / 0.0
  | otherwise = max (predS / actS) (actS / predS)

data SummaryStats = SummaryStats
  { ssGeoMeanErr :: !Double,
    ssMedianErr :: !Double,
    ssMaxErr :: !Double,
    ssLogR2 :: !Double,
    ssNegCount :: !Int
  }

computeSummary :: [(Double, Double)] -> SummaryStats
computeSummary pairs =
  let negCount = length (filter (\(p, _) -> p <= 0) pairs)
      valid = [(p, a) | (p, a) <- pairs, p > 0, a > 0]
      errs = [factorError p a | (p, a) <- valid]
      absLogs = [abs (log (p / a)) | (p, a) <- valid]
      geoMean = if null absLogs then 0.0 else exp (sum absLogs / fromIntegral (length absLogs))
      medErr = medianOf errs
      maxErr = if null errs then 0.0 else maximum errs
      logR2 = pearsonR2 [(log p, log a) | (p, a) <- valid]
   in SummaryStats geoMean medErr maxErr logR2 negCount

pearsonR2 :: [(Double, Double)] -> Double
pearsonR2 xs
  | length xs < 2 = 0.0
  | otherwise =
      let n = fromIntegral (length xs) :: Double
          mx = sum (map fst xs) / n
          my = sum (map snd xs) / n
          num = sum [(x - mx) * (y - my) | (x, y) <- xs]
          dx = sum [(x - mx) * (x - mx) | (x, _) <- xs]
          dy = sum [(y - my) * (y - my) | (_, y) <- xs]
       in if dx <= 0 || dy <= 0
            then 0.0
            else
              let r = num / sqrt (dx * dy)
               in r * r

printProfileSummary :: CPUProfile -> Maybe GPUProfile -> IO ()
printProfileSummary cpu mGpu = do
  let f64 = if cpuPeakFlopsF64 cpu > 0 then cpuPeakFlopsF64 cpu else cpuAnalyticalPeakFlopsDouble cpu
      f32 = if cpuPeakFlopsF32 cpu > 0 then cpuPeakFlopsF32 cpu else 2.0 * cpuAnalyticalPeakFlopsDouble cpu
      s1 = if cpuSingleCoreFlopsF64 cpu > 0 then cpuSingleCoreFlopsF64 cpu else cpuSingleCorePeakFlopsDouble cpu
      tr64 = hardwareTranscFlopsFor (HWProfileCPU cpu) "f64" 8
  putStrLn $
    printf
      "  CPU: %s (%d cores, %s) | FP64=%.1f GF/s, FP32=%.1f GF/s, 1-core=%.1f GF/s, Transc64=%.2f GF/s, DRAM=%.1f GB/s, L3=%.1f GB/s, Bar=%.1f us, Ser=%.1f ns, TposeR=%.2f"
      (Text.unpack (cpuName cpu))
      (cpuNumCores cpu)
      (show (cpuPerfSource cpu))
      (f64 * 1.0e-9)
      (f32 * 1.0e-9)
      (s1 * 1.0e-9)
      (tr64 * 1.0e-9)
      (cpuDramBandwidth cpu * 1.0e-9)
      (clBandwidth (cpuL3 cpu) * 1.0e-9)
      (cpuSyncBarrierNs cpu * 1.0e-3)
      (cpuSerialStepNs cpu)
      (cpuTransposeBwRatio cpu)
  case mGpu of
    Nothing -> putStrLn "  GPU: none"
    Just gpu ->
      putStrLn $
        printf
          "  GPU: %s (%d SMs, %s) | FP32=%.1f GF/s, FP64=%.1f GF/s, Transc32=%.1f GF/s, Transc64=%.1f GF/s, HBM=%.1f GB/s, L2=%.1f GB/s, Bar=%.1f us, Ser=%.1f ns"
          (Text.unpack (gpuName gpu))
          (gpuNumSMs gpu)
          (show (gpuPerfSource gpu))
          (gpuPeakFP32Flops gpu * 1.0e-9)
          (gpuPeakFP64Flops gpu * 1.0e-9)
          (gpuTranscFlopsF32 gpu * 1.0e-9)
          (gpuTranscFlopsF64 gpu * 1.0e-9)
          (gpuHbmBandwidth gpu * 1.0e-9)
          (gpuL2Bandwidth gpu * 1.0e-9)
          (gpuBarrierLatencyNs gpu * 1.0e-3)
          (gpuSerialStepNs gpu)

printTableHeader :: String -> IO ()
printTableHeader title = do
  putStrLn ""
  putStrLn $ "=== " <> title <> " ==="
  printf
    "%-10s %-22s | %9s | %9s %6s | %9s %6s | %9s %6s\n"
    ("Suite" :: String)
    ("Kernel" :: String)
    ("Actual" :: String)
    ("OldAna" :: String)
    ("Err" :: String)
    ("NewAna" :: String)
    ("Err" :: String)
    ("NewCal" :: String)
    ("Err" :: String)
  putStrLn (replicate 100 '-')

printRow :: EvalRow -> IO ()
printRow r = do
  let fmtMs :: Double -> String
      fmtMs s = printf "%7.3fms" (s * 1.0e3)
      fmtErr :: Double -> Double -> String
      fmtErr p a =
        if p <= 0
          then "  NEG!"
          else printf "%5.2fx" (factorError p a)
  printf
    "%-10s %-22s | %9s | %9s %6s | %9s %6s | %9s %6s\n"
    (erSuite r)
    (erName r)
    (fmtMs (erActualSec r))
    (fmtMs (erOldSec r))
    (fmtErr (erOldSec r) (erActualSec r))
    (fmtMs (erNewAnaSec r))
    (fmtErr (erNewAnaSec r) (erActualSec r))
    (fmtMs (erNewCalSec r))
    (fmtErr (erNewCalSec r) (erActualSec r))
  hFlush stdout

printSummaryBlock :: String -> [EvalRow] -> IO ()
printSummaryBlock label rows = do
  let sOld = computeSummary [(erOldSec r, erActualSec r) | r <- rows]
      sAna = computeSummary [(erNewAnaSec r, erActualSec r) | r <- rows]
      sCal = computeSummary [(erNewCalSec r, erActualSec r) | r <- rows]
  putStrLn ""
  putStrLn $ "--- Summary: " <> label <> " (n=" <> show (length rows) <> ") ---"
  printf
    "  %-18s | GeoMeanErr=%6.2fx | MedianErr=%6.2fx | MaxErr=%7.2fx | LogR2=%6.4f | Neg=%d\n"
    ("Old (Legacy Ana)" :: String)
    (ssGeoMeanErr sOld)
    (ssMedianErr sOld)
    (ssMaxErr sOld)
    (ssLogR2 sOld)
    (ssNegCount sOld)
  printf
    "  %-18s | GeoMeanErr=%6.2fx | MedianErr=%6.2fx | MaxErr=%7.2fx | LogR2=%6.4f | Neg=%d\n"
    ("New (Analytical)" :: String)
    (ssGeoMeanErr sAna)
    (ssMedianErr sAna)
    (ssMaxErr sAna)
    (ssLogR2 sAna)
    (ssNegCount sAna)
  printf
    "  %-18s | GeoMeanErr=%6.2fx | MedianErr=%6.2fx | MaxErr=%7.2fx | LogR2=%6.4f | Neg=%d\n"
    ("New (Calibrated)" :: String)
    (ssGeoMeanErr sCal)
    (ssMedianErr sCal)
    (ssMaxErr sCal)
    (ssLogR2 sCal)
    (ssNegCount sCal)

writeEvalCsv :: FilePath -> [EvalRow] -> IO ()
writeEvalCsv fp rows = do
  createDirectoryIfMissing True (takeDirectory fp)
  let hdr = "suite,name,backend,actual_ms,old_ms,new_ana_ms,new_cal_ms,new_cal_obj_ms,err_old,err_ana,err_cal"
      mkLine r =
        intercalate
          ","
          [ erSuite r,
            erName r,
            erBackend r,
            printf "%.4f" (erActualSec r * 1.0e3),
            printf "%.4f" (erOldSec r * 1.0e3),
            printf "%.4f" (erNewAnaSec r * 1.0e3),
            printf "%.4f" (erNewCalSec r * 1.0e3),
            printf "%.4f" (erNewCalObjSec r * 1.0e3),
            printf "%.3f" (factorError (erOldSec r) (erActualSec r)),
            printf "%.3f" (factorError (erNewAnaSec r) (erActualSec r)),
            printf "%.3f" (factorError (erNewCalSec r) (erActualSec r))
          ]
  writeFile fp (unlines (hdr : map mkLine rows))

--------------------------------------------------------------------------------
-- 7. Main Driver
--------------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  opts <-
    execParser
      ( info
          (evalOptsParser <**> helper)
          (fullDesc <> progDesc "Validate Janus.Tensor ILP cost model accuracy against actual CPU/GPU runtimes")
      )
  tmpDir <- getTemporaryDirectory
  let cacheDir = maybe (tmpDir </> "janus-modeleval-cache") id (eoCacheDir opts)
  createDirectoryIfMissing True cacheDir
  let bCfg =
        defaultCBuildConfig
          { _cBuildConfigCacheDir = cacheDir,
            _cBuildConfigCFlags = _cBuildConfigCFlags defaultCBuildConfig ++ ["-ffp-contract=off"]
          }

  -- Analytical baseline hardware profiles
  anaCpu <- observeHostCPUProfile
  eAnaGpu <- try @SomeException observeDefaultGPUProfile
  let mAnaGpu = either (const Nothing) Just eAnaGpu

  -- Calibrated hardware profile (from --calibrate, --hw-profile, or fallback to analytical)
  mCalMp <- case eoCalibrate opts of
    Just outPath -> do
      putStrLn $ "Running live CPU/GPU microbenchmark calibration -> " <> outPath <> " ..."
      t0 <- getMonotonicTimeNSec
      mp <- calibrateAndSaveMachineProfile bCfg outPath
      t1 <- getMonotonicTimeNSec
      printf "Calibration completed in %.2fs.\n" (fromIntegral (t1 - t0) * 1.0e-9 :: Double)
      pure (Just mp)
    Nothing -> case eoHwProfile opts of
      Just inPath -> do
        eMp <- loadAnyMachineProfileEither inPath
        case eMp of
          Left err -> ioError (userError ("Failed to load --hw-profile: " <> err))
          Right mp -> pure (Just mp)
      Nothing -> pure Nothing

  let calCpu = maybe anaCpu mpCPU mCalMp
      mCalGpu = case mCalMp >>= mpGPU of
        Just g -> Just g
        Nothing -> mAnaGpu

  putStrLn "=== Analytical Hardware Profile ==="
  printProfileSummary anaCpu mAnaGpu
  putStrLn "=== Calibrated Hardware Profile ==="
  printProfileSummary calCpu mCalGpu

  when (eoCalibrateOnly opts) $ do
    putStrLn "Done (--calibrate-only)."
    pure ()

  when (not (eoCalibrateOnly opts)) $ do
    let suiteArg = map toLower (eoSuite opts)
        beArg = map toLower (eoBackend opts)
        runCPU = beArg `elem` ["both", "cpu"]
        runGPU = beArg `elem` ["both", "gpu"]
        wantMicro = suiteArg `elem` ["all", "micro"]
        wantExamples = suiteArg `elem` ["all", "examples"]
        wantScale = suiteArg `elem` ["all", "scalebench"]
        pureKernels =
          (if wantMicro then mkMicroSuite else [])
            <> (if wantExamples then mkExamplesSuite else [])

    cpuRows <-
      if not runCPU
        then pure []
        else do
          printTableHeader "CPU Evaluation (Pure Kernels + Representative ScaleBench)"
          rPure <- forM pureKernels $ \(EvalKernel suite nm dEnv ins tab) -> do
            let raw = SomeRawNode (buildNode (materialize tab))
                oldS = legacyOldModelPredictSec (HWProfileCPU anaCpu) dEnv raw
                (anaS, _) = predictNewCPU anaCpu dEnv raw
                (calS, calObjS) = predictNewCPU calCpu dEnv raw
            actS <- timeKernelCPU bCfg calCpu dEnv ins tab
            let row = EvalRow suite nm "cpu" actS oldS anaS calS calObjS
            printRow row
            pure row
          rScale <-
            if not wantScale
              then pure []
              else evalScaleBenchCPU cacheDir anaCpu calCpu
          pure (rPure <> rScale)

    gpuRows <-
      if not runGPU
        then pure []
        else case (mAnaGpu, mCalGpu) of
          (Just anaGpu, Just calGpu) -> do
            printTableHeader "GPU Evaluation (Pure Kernels + Representative ScaleBench)"
            rPure <- withCUDABenchSession $ \sess ->
              forM pureKernels $ \(EvalKernel suite nm dEnv ins tab) -> do
                let raw = SomeRawNode (buildNode (materialize tab))
                    oldS = legacyOldModelPredictSec (HWProfileGPU anaGpu) dEnv raw
                    (anaS, _) = predictNewGPU anaGpu dEnv raw
                    (calS, calObjS) = predictNewGPU calGpu dEnv raw
                eAct <- try @SomeException (timeKernelGPU sess bCfg calGpu dEnv ins tab)
                case eAct of
                  Left err -> do
                    printf "%-10s %-22s | FAIL: %s\n" suite nm (take 60 (filter (/= '\n') (show err)))
                    pure Nothing
                  Right actS -> do
                    let row = EvalRow suite nm "gpu" actS oldS anaS calS calObjS
                    printRow row
                    pure (Just row)
            let okPure = [r | Just r <- rPure]
            rScale <-
              if not wantScale
                then pure []
                else evalScaleBenchGPU cacheDir anaGpu calGpu
            pure (okPure <> rScale)
          _ -> do
            putStrLn "\n[WARN] GPU unavailable; skipping GPU evaluation."
            pure []

    when (not (null cpuRows)) $ do
      printSummaryBlock "CPU Overall" cpuRows
      let cpuMicro = filter ((== "micro") . erSuite) cpuRows
          cpuEx = filter ((== "examples") . erSuite) cpuRows
          cpuSc = filter ((== "scalebench") . erSuite) cpuRows
      when (not (null cpuMicro) && length cpuMicro /= length cpuRows) $
        printSummaryBlock "CPU Micro" cpuMicro
      when (not (null cpuEx) && length cpuEx /= length cpuRows) $
        printSummaryBlock "CPU Examples" cpuEx
      when (not (null cpuSc) && length cpuSc /= length cpuRows) $
        printSummaryBlock "CPU ScaleBench" cpuSc

    when (not (null gpuRows)) $ do
      printSummaryBlock "GPU Overall" gpuRows
      let gpuMicro = filter ((== "micro") . erSuite) gpuRows
          gpuEx = filter ((== "examples") . erSuite) gpuRows
          gpuSc = filter ((== "scalebench") . erSuite) gpuRows
      when (not (null gpuMicro) && length gpuMicro /= length gpuRows) $
        printSummaryBlock "GPU Micro" gpuMicro
      when (not (null gpuEx) && length gpuEx /= length gpuRows) $
        printSummaryBlock "GPU Examples" gpuEx
      when (not (null gpuSc) && length gpuSc /= length gpuRows) $
        printSummaryBlock "GPU ScaleBench" gpuSc

    case eoCsv opts of
      Nothing -> pure ()
      Just fp -> do
        writeEvalCsv fp (cpuRows <> gpuRows)
        putStrLn $ "\nWrote validation CSV to: " <> fp

evalScaleBenchCPU :: FilePath -> CPUProfile -> CPUProfile -> IO [EvalRow]
evalScaleBenchCPU cacheDir anaCpu calCpu = do
  rows <- forM representativeScaleBenches $ \spec -> do
    obsRef <- newIORef Nothing
    let env =
          BenchRunEnv
            { breBackend = BenchC,
              breOpt = BenchILP,
              breCacheDir = cacheDir,
              breWarmRuns = 1,
              breFpContractFast = False,
              breDumpCodeDir = Nothing,
              breCPUProfile = Just calCpu,
              breCUDACtx = Nothing,
              breObserveNode = Just (\dEnv raw -> writeIORef obsRef (Just (dEnv, raw)))
            }
    eOut <- try @SomeException (bsRunF64 spec env)
    mObs <- readIORef obsRef
    case (eOut, mObs) of
      (Right out, Just (dEnv, raw)) -> do
        let oldS = legacyOldModelPredictSec (HWProfileCPU anaCpu) dEnv raw
            (anaS, _) = predictNewCPU anaCpu dEnv raw
            (calS, calObjS) = predictNewCPU calCpu dEnv raw
            row = EvalRow "scalebench" (bsName spec) "cpu" (broMedianSec out) oldS anaS calS calObjS
        printRow row
        pure (Just row)
      (Left err, _) -> do
        printf "%-10s %-22s | FAIL: %s\n" ("scalebench" :: String) (bsName spec) (take 60 (filter (/= '\n') (show err)))
        pure Nothing
      _ -> pure Nothing
  pure [r | Just r <- rows]

evalScaleBenchGPU :: FilePath -> GPUProfile -> GPUProfile -> IO [EvalRow]
evalScaleBenchGPU cacheDir anaGpu calGpu = do
  rows <- forM representativeScaleBenches $ \spec -> do
    obsRef <- newIORef Nothing
    let env =
          BenchRunEnv
            { breBackend = BenchCUDA,
              breOpt = BenchILP,
              breCacheDir = cacheDir,
              breWarmRuns = 1,
              breFpContractFast = False,
              breDumpCodeDir = Nothing,
              breCPUProfile = Nothing,
              breCUDACtx = Just (BenchCUDACtx calGpu),
              breObserveNode = Just (\dEnv raw -> writeIORef obsRef (Just (dEnv, raw)))
            }
    eOut <- try @SomeException (bsRunF64 spec env)
    mObs <- readIORef obsRef
    case (eOut, mObs) of
      (Right out, Just (dEnv, raw)) -> do
        let oldS = legacyOldModelPredictSec (HWProfileGPU anaGpu) dEnv raw
            (anaS, _) = predictNewGPU anaGpu dEnv raw
            (calS, calObjS) = predictNewGPU calGpu dEnv raw
            row = EvalRow "scalebench" (bsName spec) "gpu" (broMedianSec out) oldS anaS calS calObjS
        printRow row
        pure (Just row)
      (Left err, _) -> do
        printf "%-10s %-22s | FAIL: %s\n" ("scalebench" :: String) (bsName spec) (take 60 (filter (/= '\n') (show err)))
        pure Nothing
      _ -> pure Nothing
  pure [r | Just r <- rows]
