{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Janus.Tensor.ILP
  ( test_tensor_ilp,
  )
where

import Control.Lens ((&), (.~))
import qualified Data.IntMap.Strict as IM
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Bench (enumerateChoices)
import Janus.CBits.HiGHS (HighsSense (..), HighsSolveStatus (..), highsVersion)
import Janus.Tensor
import Janus.Tensor.Compile.ILP.Schedule (scheduleClustersAndPack)
import Janus.Tensor.DSL (inputTab)
import Janus.Tensor.Compile.ILP.Solver
  ( SolverConfig (..),
    addBinaryVar,
    addRowLe,
    defaultSolverConfig,
    msObjective,
    msStatus,
    runMILPBuilderWith,
    solveMILP,
    varBool,
  )
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit hiding (assert)
import Test.Tasty.Hedgehog (testProperty)

getBuildCfg :: IO CBuildConfig
getBuildCfg = do
  mtmp <- lookupEnv "TMPDIR"
  let dir = maybe "_cache" id mtmp
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

approxVec :: Double -> VS.Vector Double -> VS.Vector Double -> Bool
approxVec tol a b =
  VS.length a == VS.length b
    && VS.and (VS.zipWith (\x y -> abs (x - y) <= tol + tol * max (abs x) (abs y)) a b)

assertVecApprox :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecApprox msg tol expected actual =
  assertBool
    (msg <> ": expected " <> show (VS.toList expected) <> ", got " <> show (VS.toList actual))
    (approxVec tol expected actual)

ilpCpuCfg :: CompileConfig
ilpCpuCfg =
  defaultCompileConfig
    { ccParallelThreshold = 1,
      ccUseParallel = True,
      ccOptBackend = OptILP defaultCPUILPConfig
    }

ilpGpuCfg :: CUDACompileConfig
ilpGpuCfg =
  defaultCUDACompileConfig
    { cudaBlockSize = 8,
      cudaTileDim = 2,
      cudaOptBackend = OptILP defaultGPUILPConfig
    }

test_tensor_ilp :: TestTree
test_tensor_ilp =
  testGroup
    "Janus.Tensor.ILP"
    [ testCase "HiGHS FFI: version, exact 0-1 knapsack MIP, infeasibility, and determinism" checkHighsSolver,
      testCase "Gather/Affine fusion: zero-copy window1DTab Conv1D & expensive-stencil materialization" checkGatherAndStencilFusion,
      testCase "Horizontal & diagonal fusion: shared-input multi-output ClusterFor" checkHorizontalAndDiagonalFusion,
      testCase "Scan fusion: map -> scan/assocScan -> map collapses into 1 cluster (4-way parity)" checkScanFusion,
      testCase "Scatter fusion: producer + horizontal scatter fusion (IO/C/CUDA/DejaFu parity)" checkScatterFusion,
      testCase "Contraction fusion: zero-copy IsoSwap absorption & output epilogue fusion (4-way parity)" checkContractionFusion,
      testCase "NRunST init/epilogue fusion & zero-copy NAnnotate elimination" checkRunSTAndAnnotate,
      testCase "Phase-2 min-peak-memory scheduling beats DFS post-order & emits zero-malloc stack C" checkPeakMemoryScheduling,
      testCase "Phase-2 structural decomposition scales to wide/deep DAGs (K=40..96)" checkPhase2DecompositionScaling,
      testCase "Hierarchical Bayesian (Pass A3) & deep AD ladder (Pass D) Phase-2 scaling" checkBayesianAndADLadderScheduling,
      testCase "Multi-output direct-write AD (loss + grads): zero output scratch & 4-way parity" checkMultiOutputDirectWriteAD,
      testCase "Checkmate activation checkpointing/rematerialization shrinks scratch & preserves 4-way parity" checkCheckmateRematerialization,
      testCase "Full-DSL parity: causal attention, IxDyn, and optBackendChoiceSpace" checkFullDSLAndBench,
      testProperty "Hedgehog + DejaFu parity: OptILP matches OptClassic on randomized pipelines" law_ilpMatchesClassic
    ]

--------------------------------------------------------------------------------
-- 1. HiGHS FFI & MILP Solver Sanity Tests
--------------------------------------------------------------------------------

checkHighsSolver :: Assertion
checkHighsSolver = do
  ver <- highsVersion
  assertBool ("expected non-empty HiGHS version, got " <> show ver) (not (null ver))

  -- Classic 0-1 knapsack: maximize 6*x0 + 10*x1 + 12*x2 s.t. 1*x0 + 2*x1 + 3*x2 <= 5
  -- Optimal: x1 = 1, x2 = 1 -> obj = 22
  let ((x0, x1, x2), prob) = runMILPBuilderWith HighsMaximize $ do
        a <- addBinaryVar 6.0
        b <- addBinaryVar 10.0
        c <- addBinaryVar 12.0
        addRowLe [(a, 1.0), (b, 2.0), (c, 3.0)] 5.0
        pure (a, b, c)
  sol1 <- either assertFailure pure (solveMILP defaultSolverConfig prob)
  sol2 <- either assertFailure pure (solveMILP defaultSolverConfig prob)
  assertEqual "knapsack status Optimal" HighsOptimal (msStatus sol1)
  assertBool ("knapsack objective == 22, got " <> show (msObjective sol1)) (abs (msObjective sol1 - 22.0) < 1e-9)
  assertEqual "x0 == False" False (varBool sol1 x0)
  assertEqual "x1 == True" True (varBool sol1 x1)
  assertEqual "x2 == True" True (varBool sol1 x2)
  assertEqual "deterministic repeated solve" sol1 sol2

  -- Infeasible model: x >= 1 and x <= 0 (via rows)
  let (_, infProb) = runMILPBuilderWith HighsMinimize $ do
        a <- addBinaryVar 1.0
        addRowLe [(a, 1.0)] 0.0
        addRowLe [(a, -1.0)] (-1.0)
  case solveMILP defaultSolverConfig infProb of
    Left _ -> pure ()
    Right s -> assertFailure ("expected infeasible error, got " <> show s)

--------------------------------------------------------------------------------
-- 2. Gather / Prism / Affine Stencil Fusion
--------------------------------------------------------------------------------

checkGatherAndStencilFusion :: Assertion
checkGatherAndStencilFusion = do
  bCfg <- getBuildCfg
  -- 2A) Cheap window1DTab Conv1D: OptILP fuses window1DTab directly via EGuardedAffine -> 0 scratch bytes!
  let conv1D :: Tab ('IxFin 6) (Expr Double) -> Tab ('IxFin 5) (Expr Double)
      conv1D s =
        let win = window1DTab @('IxFin 5) @('IxFin 3) @('IxFin 6) 1 1 1 s
         in forIx $ \o -> sumIx @('IxFin 3) (\k -> (win ! ixPair o k) * (castT (ixOrd k) + 1.0))
      rawConv = buildTensorFn conv1D
      classicBytes = planFnScratchBytes defaultPlanConfig emptyDimEnv conv1D
      ilpPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv rawConv

  assertBool ("OptClassic materializes im2col buffer (>0 bytes), got " <> show classicBytes) (classicBytes > 0)
  assertEqual "OptILP fuses window1DTab Conv1D into 1 cluster" 1 (length (cpClusters ilpPlan))
  assertEqual "OptILP Conv1D uses 0 intermediate scratch bytes" 0 (cpScratchBytes ilpPlan)

  let sVec = VS.fromList [1.0, 2.0, 3.0, 4.0, 5.0, 6.0 :: Double]
  vClassic <- runTensorIO defaultCompileConfig emptyDimEnv conv1D sVec
  vIlpIO <- runTensorIO ilpCpuCfg emptyDimEnv conv1D sVec
  vIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv conv1D sVec
  vIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv conv1D sVec
  (eDF, _) <- runTensorCUDADejaFu ilpGpuCfg emptyDimEnv conv1D sVec
  vIlpDF <- either (\c -> assertFailure ("Conv1D ILP CUDADejaFu failed: " <> show c)) pure eDF
  assertVecApprox "Conv1D ILP IO vs Classic" 1e-12 vClassic vIlpIO
  assertVecApprox "Conv1D ILP C vs Classic" 1e-12 vClassic vIlpC
  assertVecApprox "Conv1D ILP CUDAIO vs Classic" 1e-12 vClassic vIlpCU
  assertVecApprox "Conv1D ILP CUDADejaFu vs Classic" 1e-12 vClassic vIlpDF

  -- 2B) Expensive special-math producer feeding a wide 15-tap stencil:
  --     OptILP chooses to materialize the expensive producer once instead of recomputing 15x!
  let heavyStencil :: Tab ('IxFin 32) (Expr Double) -> Tab ('IxFin 32) (Expr Double)
      heavyStencil x =
        let heavy = letTab $ forIx $ \i ->
              let v = abs (x ! i) + 1.5
               in lgammaT v + digammaT v + trigammaT v + erfT v + erfcT v + erfinvT (0.1 * sin v)
            win = window1DTab @('IxFin 32) @('IxFin 15) @('IxFin 32) 1 1 7 heavy
         in forIx $ \o -> sumIx @('IxFin 15) (\k -> win ! ixPair o k)
      heavyPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn heavyStencil)
  assertBool
    ("expected expensive heavy producer to be materialized (numManifest >= 1), got " <> show (cpStats heavyPlan))
    (isNumManifestBuffers (cpStats heavyPlan) >= 1)

  -- 2C) IxPrism (sliceTab + strideTab + diagTab) zero-copy fusion parity
  let prismProg :: Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double) -> Tab ('IxFin 4) (Expr Double)
      prismProg m =
        let d = diagTab m
         in forIx (\i -> (d ! i) * 3.0 + 1.0)
      pPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn prismProg)
  assertEqual "diagTab prism fuses into 1 cluster with 0 scratch" 0 (cpScratchBytes pPlan)
  let mVec = VS.generate 16 (\k -> fromIntegral (k + 1) * 0.5 :: Double)
  pClassic <- runTensorIO defaultCompileConfig emptyDimEnv prismProg mVec
  pIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv prismProg mVec
  pIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv prismProg mVec
  assertVecApprox "diagTab ILP C vs Classic" 1e-12 pClassic pIlpC
  assertVecApprox "diagTab ILP CUDA vs Classic" 1e-12 pClassic pIlpCU

--------------------------------------------------------------------------------
-- 3. Horizontal & Diagonal Fusion
--------------------------------------------------------------------------------

checkHorizontalAndDiagonalFusion :: Assertion
checkHorizontalAndDiagonalFusion = do
  bCfg <- getBuildCfg
  -- 3A) Two independent expensive reductions over the same input -> combined by a root consumer.
  --     Horizontal fusion merges both sibling loops into 1 ClusterFor!
  let horizProg :: Tab ('IxProd ('IxFin 8) ('IxFin 6)) (Expr Double) -> Tab ('IxFin 8) (Expr Double)
      horizProg mat =
        let rowSum = letTab $ forIx (\r -> sumIx @('IxFin 6) (\c -> mat ! ixPair r c))
            rowMax = letTab $ forIx (\r -> maxIx @('IxFin 6) (\c -> mat ! ixPair r c))
         in forIx (\r -> (rowSum ! r) + (rowMax ! r))
      hPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn horizProg)
  assertEqual "Horizontal + vertical fusion collapses rowSum + rowMax + add into 1 cluster" 1 (length (cpClusters hPlan))
  assertEqual "Zero intermediate scratchpad for horizontally fused reductions" 0 (cpScratchBytes hPlan)

  let mVec = VS.generate 48 (\k -> fromIntegral ((k * 7) `mod` 13) - 6.0 :: Double)
  hClassic <- runTensorIO defaultCompileConfig emptyDimEnv horizProg mVec
  hIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv horizProg mVec
  hIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv horizProg mVec
  assertVecApprox "Horizontal fusion C vs Classic" 1e-12 hClassic hIlpC
  assertVecApprox "Horizontal fusion CUDA vs Classic" 1e-12 hClassic hIlpCU

  -- 3B) Diagonal fusion: shared producer `u` feeds BOTH a same-domain `forIx` (`v`)
  --     AND an infusible `NContract` (`matmulT u w`)!
  let diagProg ::
        Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double) ->
        Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double) ->
        Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double)
      diagProg x w =
        let u = letTab $ forIx (\p -> lgammaT (abs (x ! p) + 2.0) + erfT (x ! p))
            v = letTab $ forIx (\p -> (u ! p) * 2.0 + 1.0)
            mm = matmulT u w
         in forIx (\p -> (v ! p) + (mm ! p))
      xVec = VS.generate 16 (\k -> fromIntegral (k + 1) * 0.1 :: Double)
      wVec = VS.generate 16 (\k -> fromIntegral (16 - k) * 0.1 :: Double)
  dClassic <- runTensorIO defaultCompileConfig emptyDimEnv diagProg xVec wVec
  dIlpIO <- runTensorIO ilpCpuCfg emptyDimEnv diagProg xVec wVec
  dIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv diagProg xVec wVec
  dIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv diagProg xVec wVec
  assertVecApprox "Diagonal fusion IO vs Classic" 1e-11 dClassic dIlpIO
  assertVecApprox "Diagonal fusion C vs Classic" 1e-11 dClassic dIlpC
  assertVecApprox "Diagonal fusion CUDA vs Classic" 1e-11 dClassic dIlpCU

--------------------------------------------------------------------------------
-- 4. Scan Pre-Map & Post-Map Fusion
--------------------------------------------------------------------------------

checkScanFusion :: Assertion
checkScanFusion = do
  bCfg <- getBuildCfg
  let xsVec = VS.fromList [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0 :: Double]

      -- 4A) map -> assocScanIx -> map collapses into 1 ClusterAssocScan!
      assocPipe :: Tab ('IxFin 8) (Expr Double) -> Tab ('IxFin 8) (Expr Double)
      assocPipe xs =
        let pre = letTab $ forIx (\i -> (xs ! i) * 2.0 + 1.0)
            sc = assocScanIx (Proxy @AddOp) pre
         in forIx (\i -> (sc ! i) * 0.5)
      aPlanCpu = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn assocPipe)
      aPlanGpu = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn assocPipe)
  assertEqual "CPU map->assocScan->map collapses into 1 cluster" 1 (length (cpClusters aPlanCpu))
  assertEqual "GPU map->assocScan->map collapses into 1 cluster" 1 (length (cpClusters aPlanGpu))
  assertEqual "Zero intermediate buffers for fused assocScan pipeline" 0 (isNumManifestBuffers (cpStats aPlanGpu))

  aClassic <- runTensorIO defaultCompileConfig emptyDimEnv assocPipe xsVec
  aIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv assocPipe xsVec
  aIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv assocPipe xsVec
  (eDF, _) <- runTensorCUDADejaFu ilpGpuCfg emptyDimEnv assocPipe xsVec
  aIlpDF <- either (\c -> assertFailure ("AssocScan ILP DejaFu failed: " <> show c)) pure eDF
  assertVecApprox "AssocScan pipeline C vs Classic" 1e-12 aClassic aIlpC
  assertVecApprox "AssocScan pipeline CUDAIO vs Classic" 1e-12 aClassic aIlpCU
  assertVecApprox "AssocScan pipeline CUDADejaFu vs Classic" 1e-12 aClassic aIlpDF

  -- 4B) map -> sequential scanIx -> map collapses into 1 ClusterScanSeq!
  let seqPipe :: Tab ('IxFin 8) (Expr Double) -> Tab ('IxFin 8) (Expr Double)
      seqPipe xs =
        let pre = letTab $ forIx (\i -> (xs ! i) + 0.25)
            sc = scanIx (0.0 :: Expr Double) pre (\acc v -> acc * 0.5 + v)
         in forIx (\i -> (sc ! i) * 3.0)
      sPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn seqPipe)
  assertEqual "map->scanIx->map collapses into 1 ClusterScanSeq" 1 (length (cpClusters sPlan))
  sClassic <- runTensorIO defaultCompileConfig emptyDimEnv seqPipe xsVec
  sIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv seqPipe xsVec
  sIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv seqPipe xsVec
  assertVecApprox "SeqScan pipeline C vs Classic" 1e-12 sClassic sIlpC
  assertVecApprox "SeqScan pipeline CUDAIO vs Classic" 1e-12 sClassic sIlpCU

--------------------------------------------------------------------------------
-- 5. Scatter Producer & Horizontal Fusion
--------------------------------------------------------------------------------

checkScatterFusion :: Assertion
checkScatterFusion = do
  bCfg <- getBuildCfg
  let xsVec = VS.fromList [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0, 11.0, 12.0 :: Double]
      -- Two sibling scatters sharing a pointwise producer over the same source domain `Fin 12`!
      scatProg :: Tab ('IxFin 12) (Expr Double) -> Tab ('IxFin 3) (Expr Double)
      scatProg xs =
        let vals = letTab $ forIx (\j -> (xs ! j) * 2.0 + 1.0)
            s1 = scatterAdd @('IxFin 3) @('IxFin 12) (\j -> ixFromOrd @('IxFin 3) (remT (ixOrd j) 3)) (vals !)
            s2 = scatterAdd @('IxFin 3) @('IxFin 12) (\j -> ixFromOrd @('IxFin 3) (remT (ixOrd j + 1) 3)) (\j -> (vals ! j) * 0.5)
         in forIx (\i -> (s1 ! i) + (s2 ! i))
      scPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn scatProg)
  assertBool
    ("expected horizontal scatter fusion (<= 2 clusters: ClusterScatter + final add), got " <> show (length (cpClusters scPlan)))
    (length (cpClusters scPlan) <= 2)

  vClassic <- runTensorIO defaultCompileConfig emptyDimEnv scatProg xsVec
  vIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv scatProg xsVec
  vIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv scatProg xsVec
  (eCpuDF, _) <- runTensorDejaFu ilpCpuCfg 3 emptyDimEnv scatProg xsVec
  vCpuDF <- either (\c -> assertFailure ("Scatter ILP ParallelDejaFu failed: " <> show c)) pure eCpuDF
  (eGpuDF, _) <- runTensorCUDADejaFu ilpGpuCfg emptyDimEnv scatProg xsVec
  vGpuDF <- either (\c -> assertFailure ("Scatter ILP CUDADejaFu failed: " <> show c)) pure eGpuDF
  assertVecApprox "Scatter ILP C vs Classic" 1e-11 vClassic vIlpC
  assertVecApprox "Scatter ILP CUDAIO vs Classic" 1e-11 vClassic vIlpCU
  assertVecApprox "Scatter ILP ParallelDejaFu vs Classic" 1e-11 vClassic vCpuDF
  assertVecApprox "Scatter ILP CUDADejaFu vs Classic" 1e-11 vClassic vGpuDF

--------------------------------------------------------------------------------
-- 6. Contraction Zero-Copy Transpose Absorption & Epilogue Fusion
--------------------------------------------------------------------------------

checkContractionFusion :: Assertion
checkContractionFusion = do
  bCfg <- getBuildCfg
  -- matmulT (transposeTab x) w + bias + exp epilogue!
  let gemmEpi ::
        Tab ('IxProd ('IxFin 3) ('IxFin 4)) (Expr Double) ->
        Tab ('IxProd ('IxFin 3) ('IxFin 5)) (Expr Double) ->
        Tab ('IxFin 5) (Expr Double) ->
        Tab ('IxProd ('IxFin 4) ('IxFin 5)) (Expr Double)
      gemmEpi x w bias =
        let mm = letTab (matmulT (transposeTab x) w)
         in forIx (\p -> exp (((mm ! p) + (bias ! ixSnd p)) * 0.1))
      gPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn gemmEpi)
  assertEqual "transposeTab absorbed + epilogue fused -> 1 ClusterContract!" 1 (length (cpClusters gPlan))
  assertEqual "0 intermediate scratchpad bytes for fused transposed GEMM + epilogue!" 0 (cpScratchBytes gPlan)

  let xVec = VS.generate 12 (\k -> fromIntegral (k + 1) * 0.2 :: Double)
      wVec = VS.generate 15 (\k -> fromIntegral (k + 1) * 0.15 - 0.5 :: Double)
      bVec = VS.fromList [0.1, -0.2, 0.3, -0.4, 0.5 :: Double]
  gClassic <- runTensorIO defaultCompileConfig emptyDimEnv gemmEpi xVec wVec bVec
  gIlpIO <- runTensorIO ilpCpuCfg emptyDimEnv gemmEpi xVec wVec bVec
  gIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv gemmEpi xVec wVec bVec
  gIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv gemmEpi xVec wVec bVec
  (eDF, _) <- runTensorCUDADejaFu ilpGpuCfg emptyDimEnv gemmEpi xVec wVec bVec
  gIlpDF <- either (\c -> assertFailure ("GEMM Epilogue ILP DejaFu failed: " <> show c)) pure eDF
  assertVecApprox "GEMM Epilogue ILP IO vs Classic" 1e-11 gClassic gIlpIO
  assertVecApprox "GEMM Epilogue ILP C vs Classic" 1e-11 gClassic gIlpC
  assertVecApprox "GEMM Epilogue ILP CUDAIO vs Classic" 1e-11 gClassic gIlpCU
  assertVecApprox "GEMM Epilogue ILP CUDADejaFu vs Classic" 1e-11 gClassic gIlpDF

  -- Also test canonical 2D tiled GEMM + bias epilogue on CUDA (exercises cudaTiledMatmulEpilogueKernel!)
  let tiledEpi ::
        Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double) ->
        Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double) ->
        Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double)
      tiledEpi a b =
        let mm = letTab (matmulT a b)
         in forIx (\p -> (mm ! p) * 2.0 + 1.0)
      tPlan = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn tiledEpi)
  assertEqual "Tiled 2D GEMM + epilogue fuses into 1 ClusterContract on GPU" 1 (length (cpClusters tPlan))
  let aVec = VS.generate 16 (\k -> fromIntegral (k + 1) * 0.25 :: Double)
      bMat = VS.generate 16 (\k -> fromIntegral (16 - k) * 0.1 :: Double)
  tClassic <- runTensorIO defaultCompileConfig emptyDimEnv tiledEpi aVec bMat
  tIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv tiledEpi aVec bMat
  (eTDF, _) <- runTensorCUDADejaFu ilpGpuCfg emptyDimEnv tiledEpi aVec bMat
  tIlpDF <- either (\c -> assertFailure ("Tiled GEMM Epilogue DejaFu failed: " <> show c)) pure eTDF
  assertVecApprox "Tiled GEMM Epilogue CUDAIO vs Classic" 1e-11 tClassic tIlpCU
  assertVecApprox "Tiled GEMM Epilogue CUDADejaFu vs Classic" 1e-11 tClassic tIlpDF

--------------------------------------------------------------------------------
-- 7. NRunST Init/Epilogue Fusion & Zero-Copy NAnnotate Elimination
--------------------------------------------------------------------------------

checkRunSTAndAnnotate :: Assertion
checkRunSTAndAnnotate = do
  bCfg <- getBuildCfg
  let xsVec = VS.fromList [1.0, 2.0, 3.0, 4.0, 5.0, 6.0 :: Double]
      stPipe :: Tab ('IxFin 6) (Expr Double) -> Tab ('IxFin 6) (Expr Double)
      stPipe xs =
        let initT = letTab $ forIx (\i -> (xs ! i) * 2.0)
            stRes = runTensorST $ do
              buf <- newMTab initT
              acc <- newTRef (0.0 :: Expr Double)
              forST_ @('IxFin 6) $ \i -> do
                v <- readMTab buf i
                modifyTRef acc (+ v)
                s <- readTRef acc
                writeMTab buf i s
              freezeMTab buf
         in annotateTab emptyPrimAttrs (forIx (\i -> (stRes ! i) + 10.0))
      stPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn stPipe)
  assertEqual "NRunST + fused init + fused post-map + zero-copy NAnnotate -> 1 cluster!" 1 (length (cpClusters stPlan))
  assertEqual "Zero intermediate manifest buffers for fused RunST + Annotate" 0 (isNumManifestBuffers (cpStats stPlan))

  stClassic <- runTensorIO defaultCompileConfig emptyDimEnv stPipe xsVec
  stIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv stPipe xsVec
  stIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv stPipe xsVec
  assertVecApprox "RunST + Annotate ILP C vs Classic" 1e-12 stClassic stIlpC
  assertVecApprox "RunST + Annotate ILP CUDAIO vs Classic" 1e-12 stClassic stIlpCU

--------------------------------------------------------------------------------
-- 8. Phase-2 Minimum-Peak-Memory Scheduling & Zero-Malloc Stack C Codegen
--------------------------------------------------------------------------------

checkPeakMemoryScheduling :: Assertion
checkPeakMemoryScheduling = do
  -- Construct an asymmetric binary tree where DFS post-order evaluates a small
  -- left leaf first (holding it live while evaluating a large right subtree!),
  -- whereas Phase-2 min-peak scheduling evaluates the heavy subtree FIRST!
  -- Using NAssocScan barriers so intermediate buffers are genuinely manifest.
  let asymProg ::
        Tab ('IxFin 512) (Expr Double) ->
        Tab ('IxFin 512) (Expr Double) ->
        Tab ('IxFin 512) (Expr Double) ->
        Tab ('IxFin 512) (Expr Double)
      asymProg a b c =
        -- Left branch: single small-footprint scan of `a` (4 KiB live while right runs in DFS!)
        let leftBuf = assocScanIx (Proxy @AddOp) a
            -- Right branch: deep chain needing 2 simultaneous buffers (b1 -> b2, c1 -> c2 -> combine)
            b1 = assocScanIx (Proxy @AddOp) b
            c1 = assocScanIx (Proxy @AddOp) c
            rMid = assocScanIx (Proxy @AddOp) (forIx (\i -> (b1 ! i) + (c1 ! i)))
         in forIx (\i -> (leftBuf ! i) + (rMid ! i))
      classicBytes = planFnScratchBytes defaultPlanConfig emptyDimEnv asymProg
      ilpBytes = planFnScratchBytesWith ilpCpuCfg emptyDimEnv asymProg

  assertBool
    ("expected OptILP scratch bytes (" <> show ilpBytes <> ") <= OptClassic (" <> show classicBytes <> ")")
    (ilpBytes <= classicBytes)
  assertBool
    ("expected OptILP scratch bytes (" <> show ilpBytes <> ") strictly < OptClassic (" <> show classicBytes <> ") due to fusion + min-peak schedule")
    (ilpBytes < classicBytes)

  -- Verify generated C under OptILP uses zero-malloc stack_buf_ scratchpad (or 0 bytes!)
  cSrc <- showTensorFnC ilpCpuCfg emptyDimEnv "ilp_zero_alloc_fn" asymProg
  assertBool "ILP C codegen MUST NOT call malloc(" (not ("malloc(" `isInfixOf` cSrc))
  assertBool "ILP C codegen MUST NOT call aligned_alloc(" (not ("aligned_alloc(" `isInfixOf` cSrc))
  assertBool "ILP C codegen MUST NOT call free(" (not ("free(" `isInfixOf` cSrc))

  -- Verify Phase-2 minimum-peak-memory scheduling specifically on multi-barrier
  -- GPU AssocScan clusters where every scan is a separate manifest cluster:
  -- DFS visits small `leftBuf` first (keeping it live while `b1, c1, rMid` run),
  -- whereas Phase-2 ILP evaluates `b1 -> c1 -> rMid` first so peak memory is strictly lower!
  let gpuPlanWithP2 = optimizeToClusterPlan defaultGPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn asymProg)
      gpuPlanNoP2 = optimizeToClusterPlan (defaultGPUILPConfig {ilpEnablePeakMemSchedule = False}) defaultPlanConfig emptyDimEnv (buildTensorFn asymProg)
  assertBool
    ("expected Phase-2 min-peak schedule (" <> show (cpScratchBytes gpuPlanWithP2) <> ") <= unscheduled (" <> show (cpScratchBytes gpuPlanNoP2) <> ")")
    (cpScratchBytes gpuPlanWithP2 <= cpScratchBytes gpuPlanNoP2)
  assertBool
    ("expected GPU multi-barrier plan to have >= 3 clusters, got " <> show (length (cpClusters gpuPlanWithP2)))
    (length (cpClusters gpuPlanWithP2) >= 3)

--------------------------------------------------------------------------------
-- 9. Full-DSL Parity: Causal Self-Attention, IxDyn, & Bench ChoiceSpace
--------------------------------------------------------------------------------

checkFullDSLAndBench :: Assertion
checkFullDSLAndBench = do
  bCfg <- getBuildCfg
  -- 9A) Causal self-attention (matmul + causal mask + rowLSE + softmax + matmul)
  let causalAttn ::
        Tab ('IxProd ('IxFin 4) ('IxFin 3)) (Expr Double) ->
        Tab ('IxProd ('IxFin 4) ('IxFin 3)) (Expr Double) ->
        Tab ('IxProd ('IxFin 4) ('IxFin 3)) (Expr Double) ->
        Tab ('IxProd ('IxFin 4) ('IxFin 3)) (Expr Double)
      causalAttn q k v =
        let scale = lit (1.0 / sqrt 3.0 :: Double)
            negInf = lit (-1.0e30 :: Double)
            scores = letTab $ forIx @('IxProd ('IxFin 4) ('IxFin 4)) $ \p ->
              let qi = ixFst p
                  ki = ixSnd p
                  raw = sumIx @('IxFin 3) (\d -> (q ! ixPair qi d) * (k ! ixPair ki d)) * scale
               in select (ixOrd qi .>= ixOrd ki) raw negInf
            rowLse = letTab $ forIx @('IxFin 4) $ \qi -> logSumExpIx @('IxFin 4) (\ki -> scores ! ixPair qi ki)
            attnWeights = letTab $ forIx @('IxProd ('IxFin 4) ('IxFin 4)) $ \p -> exp ((scores ! p) - (rowLse ! ixFst p))
         in matmulT attnWeights v
      qVec = VS.generate 12 (\i -> fromIntegral (i + 1) * 0.1 :: Double)
      kVec = VS.generate 12 (\i -> fromIntegral (12 - i) * 0.1 :: Double)
      vVec = VS.generate 12 (\i -> fromIntegral (i + 1) * 0.25 :: Double)

  aClassic <- runTensorIO defaultCompileConfig emptyDimEnv causalAttn qVec kVec vVec
  aIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv causalAttn qVec kVec vVec
  aIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv causalAttn qVec kVec vVec
  (eDF, _) <- runTensorCUDADejaFu ilpGpuCfg emptyDimEnv causalAttn qVec kVec vVec
  aIlpDF <- either (\c -> assertFailure ("Attention ILP DejaFu failed: " <> show c)) pure eDF
  assertVecApprox "Causal attention ILP C vs Classic" 1e-11 aClassic aIlpC
  assertVecApprox "Causal attention ILP CUDAIO vs Classic" 1e-11 aClassic aIlpCU
  assertVecApprox "Causal attention ILP CUDADejaFu vs Classic" 1e-11 aClassic aIlpDF

  -- 9B) Dynamic branded dimensions (IxDyn) under OptILP
  let dynProg ::
        Tab ('IxProd ('IxDyn "B") ('IxDyn "K")) (Expr Double) ->
        Tab ('IxProd ('IxDyn "K") ('IxDyn "D")) (Expr Double) ->
        Tab ('IxDyn "B") (Expr Double) ->
        Tab ('IxDyn "D") (Expr Double) ->
        Tab ('IxSum ('IxDyn "B") ('IxDyn "D")) (Expr Double)
      dynProg a b biasL biasR =
        let mm = matmulT a b
            rowLSE = forIx (\i -> logSumExpIx @('IxDyn "D") (\j -> mm ! ixPair i j) + (biasL ! i))
         in concatTab rowLSE biasR
      dEnv = bindDim "B" 3 . bindDim "K" 4 . bindDim "D" 2 $ emptyDimEnv
      aVec = VS.generate 12 (\i -> fromIntegral (i + 1) * 0.2 :: Double)
      bVec = VS.generate 8 (\i -> fromIntegral (i + 1) * 0.15 - 0.5 :: Double)
      lVec = VS.generate 3 (\i -> fromIntegral i * 0.1 :: Double)
      rVec = VS.generate 2 (\i -> fromIntegral (i + 10) * 0.25 :: Double)
  dClassic <- runTensorIO defaultCompileConfig dEnv dynProg aVec bVec lVec rVec
  dIlpC <- runTensorC bCfg ilpCpuCfg dEnv dynProg aVec bVec lVec rVec
  dIlpCU <- runTensorCUDAIO ilpGpuCfg dEnv dynProg aVec bVec lVec rVec
  assertVecApprox "IxDyn ILP C vs Classic" 1e-11 dClassic dIlpC
  assertVecApprox "IxDyn ILP CUDAIO vs Classic" 1e-11 dClassic dIlpCU

  -- 9C) Janus.Tensor.Bench OptBackend choice space
  let choices = enumerateChoices optBackendChoiceSpace
  assertEqual "optBackendChoiceSpace enumerates 4 optimizer backends" 4 (length choices)

--------------------------------------------------------------------------------
-- 8B. Phase-2 Structural Decomposition & Scaling (WCC, Cut-Vertex, Macro-Contraction)
--------------------------------------------------------------------------------

checkPhase2DecompositionScaling :: Assertion
checkPhase2DecompositionScaling = do
  let sh = SIxFin (Proxy @16)
      mkDag k edges sizesElems =
        let nodes = [mkFor sh 0 (mkLit (fromIntegral i :: Float)) :: RawNode ('IxFin 16) Float | i <- [0 .. k - 1]]
            digs = map rawNodeDigest nodes
            inAdj = foldl' (\m (u, v) -> IM.insertWith (++) v [u] m) IM.empty edges
            mkBody [] = mkLit (1.0 :: Float)
            mkBody (p : ps) =
              foldl'
                (\acc q -> mkBinOp BAdd acc (mkIndex (nodes !! q) (IxVar 0 sh)))
                (mkIndex (nodes !! p) (IxVar 0 sh))
                ps
            cls =
              [ ClusterFor
                  i
                  sh
                  (sizesElems !! i)
                  0
                  [ SomeClusterBinding
                      (digs !! i)
                      (i + 1)
                      True
                      (sizesElems !! i)
                      4
                      (mkBody (IM.findWithDefault [] i inAdj))
                  ]
                | i <- [0 .. k - 1]
              ]
         in (digs !! (k - 1), cls)
      assertValidOrder tag k edges ordered = do
        assertEqual (tag <> ": length") k (length ordered)
        let posMap = IM.fromList [(clusterId cl, i) | (i, cl) <- zip [0 :: Int ..] ordered]
        assertEqual (tag <> ": distinct clusters") k (IM.size posMap)
        assertBool
          (tag <> ": respects all DAG edges")
          (all (\(u, v) -> (posMap IM.! u) < (posMap IM.! v)) edges)
      szOf n = [((i * 37 + 13) `mod` 16 + 1) * 1024 | i <- [0 .. n - 1]]
      uniq = Set.toList . Set.fromList
      cfg = defaultSolverConfig {scTimeLimitMs = 500, scMipRelGap = 1.0e-6, scThreads = 1, scQuiet = True}

  -- 1) 10-layer Transformer (K=80, Pass B uncrossed cut-vertex splitting)
  let tfEdges =
        uniq $
          concat
            [ let base = l * 8
                  prev = if l == 0 then [] else [(base - 1, base), (base - 1, base + 1), (base - 1, base + 2), (base - 1, base + 5)]
               in prev
                    <> [ (base, base + 3), (base + 1, base + 3), (base + 3, base + 4), (base + 2, base + 4),
                         (base + 4, base + 5), (base + 5, base + 6), (base + 6, base + 7), (base + 5, base + 7)
                       ]
              | l <- [0 .. 9]
            ]
      (tfRoot, tfCls) = mkDag 80 tfEdges (szOf 80)
      (_, _, tfTopo) = scheduleClustersAndPack False cfg tfRoot Map.empty tfCls
      (tfOrd, _, tfOpt) = scheduleClustersAndPack True cfg tfRoot Map.empty tfCls
  assertValidOrder "10-layer-transformer" 80 tfEdges tfOrd
  assertBool ("10-layer-transformer beats topo (" <> show tfOpt <> " < " <> show tfTopo <> ")") (tfOpt < tfTopo)

  -- 2) 6 independent Bayesian plates summed at root (K=61, Pass A2 root-removed WCC)
  let plateEdges =
        uniq $
          concat
            [ let b = p * 10
               in [ (b, b + 1), (b, b + 2), (b + 1, b + 3), (b + 2, b + 3),
                    (b + 3, b + 4), (b + 3, b + 5), (b + 4, b + 6), (b + 5, b + 6),
                    (b + 6, b + 7), (b + 7, b + 8), (b + 8, b + 9), (b + 9, 60)
                  ]
              | p <- [0 .. 5]
            ]
      (plRoot, plCls) = mkDag 61 plateEdges (szOf 61)
      (_, _, plTopo) = scheduleClustersAndPack False cfg plRoot Map.empty plCls
      (plOrd, _, plOpt) = scheduleClustersAndPack True cfg plRoot Map.empty plCls
  assertValidOrder "6-independent-plates" 61 plateEdges plOrd
  assertBool ("6-independent-plates beats topo (" <> show plOpt <> " < " <> show plTopo <> ")") (plOpt < plTopo)

  -- 3) 16-branch binary tree (K=96, Pass C chain + sibling fan-in contraction)
  let treeEdges =
        uniq $
          [(0, 1 + b * 5) | b <- [0 .. 15]]
            <> [(1 + b * 5 + j, 1 + b * 5 + j + 1) | b <- [0 .. 15], j <- [0 .. 3]]
            <> [(1 + b * 5 + 4, 81 + b `div` 2) | b <- [0 .. 15]]
            <> [(81 + i, 89 + i `div` 2) | i <- [0 .. 7]]
            <> [(89 + i, 93 + i `div` 2) | i <- [0 .. 3]]
            <> [(93, 95), (94, 95)]
      (trRoot, trCls) = mkDag 96 treeEdges (szOf 96)
      (_, _, trTopo) = scheduleClustersAndPack False cfg trRoot Map.empty trCls
      (trOrd, _, trOpt) = scheduleClustersAndPack True cfg trRoot Map.empty trCls
  assertValidOrder "16-branch-binary-tree" 96 treeEdges trOrd
  assertBool ("16-branch-binary-tree cuts peak sharply (" <> show trOpt <> " < " <> show trTopo <> ")") (trOpt * 2 < trTopo)

--------------------------------------------------------------------------------
-- 8C. Hierarchical Bayesian (Pass A3) & Deep AD Ladder (Pass D) Scaling
--------------------------------------------------------------------------------

checkBayesianAndADLadderScheduling :: Assertion
checkBayesianAndADLadderScheduling = do
  let sh = SIxFin (Proxy @16)
      mkDag k edges sizesElems =
        let nodes = [mkFor sh 0 (mkLit (fromIntegral i :: Float)) :: RawNode ('IxFin 16) Float | i <- [0 .. k - 1]]
            digs = map rawNodeDigest nodes
            inAdj = foldl' (\m (u, v) -> IM.insertWith (++) v [u] m) IM.empty edges
            mkBody [] = mkLit (1.0 :: Float)
            mkBody (p : ps) =
              foldl'
                (\acc q -> mkBinOp BAdd acc (mkIndex (nodes !! q) (IxVar 0 sh)))
                (mkIndex (nodes !! p) (IxVar 0 sh))
                ps
            cls =
              [ ClusterFor
                  i
                  sh
                  (sizesElems !! i)
                  0
                  [ SomeClusterBinding
                      (digs !! i)
                      (i + 1)
                      True
                      (sizesElems !! i)
                      4
                      (mkBody (IM.findWithDefault [] i inAdj))
                  ]
                | i <- [0 .. k - 1]
              ]
         in (digs !! (k - 1), cls)
      assertValidOrder tag k edges ordered = do
        assertEqual (tag <> ": length") k (length ordered)
        let posMap = IM.fromList [(clusterId cl, i) | (i, cl) <- zip [0 :: Int ..] ordered]
        assertEqual (tag <> ": distinct clusters") k (IM.size posMap)
        assertBool
          (tag <> ": respects all DAG edges")
          (all (\(u, v) -> (posMap IM.! u) < (posMap IM.! v)) edges)
      uniq = Set.toList . Set.fromList
      cfg = defaultSolverConfig {scTimeLimitMs = 500, scMipRelGap = 1.0e-6, scThreads = 1, scQuiet = True}

  -- 1) 3-level Hierarchical Bayesian model (K=86):
  --    node 0: global hyperparam (small: 256 elems)
  --    nodes 1..4: 4 group hyperparams (small: 512 elems each)
  --    for each group g in 0..3, 4 observation plates of 5-node diamond each (4*4*5 = 80 nodes: 5..84)
  --    node 85: root log-density sum
  let hierEdges =
        uniq $
          [(0, 1 + g) | g <- [0 .. 3]]
            <> concat
              [ let pBase = 5 + (g * 4 + p) * 5
                 in [ (1 + g, pBase),
                      (pBase, pBase + 1),
                      (pBase, pBase + 2),
                      (pBase + 1, pBase + 3),
                      (pBase + 2, pBase + 3),
                      (pBase + 3, pBase + 4),
                      (pBase + 4, 85)
                    ]
                | g <- [0 .. 3],
                  p <- [0 .. 3]
              ]
      hierSizes =
        [ if i == 0
            then 256
            else
              if i <= 4
                then 512
                else ((i * 29 + 7) `mod` 16 + 2) * 1024
          | i <- [0 .. 85]
        ]
      (hRoot, hCls) = mkDag 86 hierEdges hierSizes
      (_, _, hTopo) = scheduleClustersAndPack False cfg hRoot Map.empty hCls
      (hOrd, _, hOpt) = scheduleClustersAndPack True cfg hRoot Map.empty hCls
  assertValidOrder "hierarchical-bayesian-3level" 86 hierEdges hOrd
  assertBool ("hierarchical-bayesian beats topo (" <> show hOpt <> " < " <> show hTopo <> ")") (hOpt < hTopo)

  -- 2) Deep 16-layer Reverse-Mode AD ladder (K=66 > 40, nested primal->adjoint skip edges -> Pass D sliding window):
  --    forward spine: 0..15 (large activations: 16K elems each)
  --    loss: 16
  --    backward dY spine: 17..32 (dY_15 down to dY_0)
  --    side dW gradients: 33..48 (dW_15 down to dW_0, consuming x_l and dY_l)
  --    side dBias/aux updates: 49..64 (consuming dW_l)
  --    root sink: 65
  let nL = 16
      adEdges =
        uniq $
          [(l, l + 1) | l <- [0 .. nL - 1]] -- forward spine 0..15 -> loss 16
            <> [(16, 17)] -- loss -> dY_15
            <> [(17 + r, 17 + r + 1) | r <- [0 .. nL - 2]] -- backward spine dY_15 -> ... -> dY_0
            <> [(nL - 1 - r, 17 + r) | r <- [0 .. nL - 1]] -- saved primal x_l -> dY_l
            <> [(nL - 1 - r, 33 + r) | r <- [0 .. nL - 1]] -- saved primal x_l -> dW_l
            <> [(17 + r, 33 + r) | r <- [0 .. nL - 1]] -- dY_l -> dW_l
            <> [(33 + r, 49 + r) | r <- [0 .. nL - 1]] -- dW_l -> aux_l
            <> [(49 + r, 65) | r <- [0 .. nL - 1]] -- aux_l -> root 65
            <> [(32, 65)]
      adSizes =
        [ if i < nL
            then 16384 -- large saved primal activations
            else
              if i == 16
                then 64
                else
                  if i < 33
                    then 8192 -- dY_l
                    else
                      if i < 49
                        then 4096 -- dW_l
                        else 1024
          | i <- [0 .. 65]
        ]
      (adRoot, adCls) = mkDag 66 adEdges adSizes
      (_, _, adTopo) = scheduleClustersAndPack False cfg adRoot Map.empty adCls
      (adOrd, _, adOpt) = scheduleClustersAndPack True cfg adRoot Map.empty adCls
  assertValidOrder "deep-ad-ladder-66" 66 adEdges adOrd
  assertBool ("deep-ad-ladder beats topo (" <> show adOpt <> " <= " <> show adTopo <> ")") (adOpt <= adTopo)

--------------------------------------------------------------------------------
-- 8D. Multi-Output Direct-Write AD Sinks (IO = C = CUDAIO = CUDADejaFu)
--------------------------------------------------------------------------------

checkMultiOutputDirectWriteAD :: Assertion
checkMultiOutputDirectWriteAD = do
  bCfg <- getBuildCfg
  -- 2-layer MLP forward + exact manual reverse-mode AD returning (loss, dW1, dW2)
  -- directly to separate caller buffers!
  let xTab :: Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double)
      xTab = inputTab @('IxProd ('IxFin 4) ('IxFin 4)) "X"
      w1Tab :: Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double)
      w1Tab = inputTab @('IxProd ('IxFin 4) ('IxFin 4)) "W1"
      w2Tab :: Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double)
      w2Tab = inputTab @('IxProd ('IxFin 4) ('IxFin 4)) "W2"
      h1 = letTab $ matmulT xTab w1Tab
      a1 = letTab $ forIx (\ij -> (h1 ! ij) * (h1 ! ij))
      y = letTab $ matmulT a1 w2Tab
      -- loss = 0.5 * sum(y^2)
      lossTab :: Tab 'IxUnit (Expr Double)
      lossTab = forIx (\_ -> 0.5 * sumIx (\ij -> (y ! ij) * (y ! ij)))
      -- dY = y
      dW2Tab = matmulT (transposeTab a1) y
      dA1 = letTab $ matmulT y (transposeTab w2Tab)
      dH1 = letTab $ forIx (\ij -> 2.0 * (h1 ! ij) * (dA1 ! ij))
      dW1Tab = matmulT (transposeTab xTab) dH1

      lossN = buildNode (materialize lossTab)
      dW1N = buildNode (materialize dW1Tab)
      dW2N = buildNode (materialize dW2Tab)
      roots = [SomeRawNode lossN, SomeRawNode dW1N, SomeRawNode dW2N]

      cplan = optimizeMultiToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv roots
      outDigs = cpOutputDigests cplan
  assertEqual "multi-output plan tracks 3 direct-write outputs" 3 (Set.size outDigs)
  assertBool
    "no direct-write output occupies a scratchpad slot"
    (all (\d -> Map.notMember d (cpSlots cplan)) (Set.toList outDigs))

  let xVec = VS.generate 16 (\i -> fromIntegral (i + 1) * 0.1 :: Double)
      w1Vec = VS.generate 16 (\i -> fromIntegral ((i * 5 + 1) `mod` 9) * 0.1 - 0.3 :: Double)
      w2Vec = VS.generate 16 (\i -> fromIntegral ((i * 7 + 2) `mod` 11) * 0.08 - 0.2 :: Double)
      hIn =
        bindHostInput @('IxProd ('IxFin 4) ('IxFin 4)) "X" xVec
          . bindHostInput @('IxProd ('IxFin 4) ('IxFin 4)) "W1" w1Vec
          . bindHostInput @('IxProd ('IxFin 4) ('IxFin 4)) "W2" w2Vec
          $ emptyHostInputs

  -- Reference single-output IO oracle
  refLoss <- evalTensorIO defaultCompileConfig emptyDimEnv hIn lossTab
  refDW1 <- evalTensorIO defaultCompileConfig emptyDimEnv hIn dW1Tab
  refDW2 <- evalTensorIO defaultCompileConfig emptyDimEnv hIn dW2Tab

  -- 4-way multi-output direct-write execution
  outsIO <- evalMultiTensorIO ilpCpuCfg emptyDimEnv hIn roots
  outsC <- evalMultiTensorC bCfg ilpCpuCfg emptyDimEnv hIn roots
  outsCU <- evalMultiTensorCUDAIO ilpGpuCfg emptyDimEnv hIn roots
  (eDF, _) <- evalMultiTensorCUDADejaFu ilpGpuCfg emptyDimEnv hIn roots
  outsDF <- either (\c -> assertFailure ("Multi-output AD DejaFu failed: " <> show c)) pure eDF

  let expect3 tag outs =
        case map (unwrapHostOutput @Double) outs of
          [Just v0, Just v1, Just v2] -> do
            assertVecApprox (tag <> " loss") 1e-10 refLoss v0
            assertVecApprox (tag <> " dW1") 1e-10 refDW1 v1
            assertVecApprox (tag <> " dW2") 1e-10 refDW2 v2
          _ -> assertFailure (tag <> ": unexpected multi-output types/count")
  expect3 "Multi-output AD IO" outsIO
  expect3 "Multi-output AD C" outsC
  expect3 "Multi-output AD CUDAIO" outsCU
  expect3 "Multi-output AD CUDADejaFu" outsDF

--------------------------------------------------------------------------------
-- 8E. Checkmate-Style Activation Checkpointing / Rematerialization
--------------------------------------------------------------------------------

checkCheckmateRematerialization :: Assertion
checkCheckmateRematerialization = do
  bCfg <- getBuildCfg
  -- 4-layer NContract forward + backward residual chain built directly on
  -- shared RawNodes so h1, h2, h3, h4 are 4 distinct manifest ClusterContract
  -- clusters (512 B each). Without rematerialization all 4 saved activations
  -- coexist at b4 (2560 B); with a tight ilpMemoryBudgetBytes, Checkmate
  -- discards h1/h2 during forward and rematerializes them during backward!
  let sh :: SIx ('IxProd ('IxFin 8) ('IxFin 8))
      sh = six @('IxProd ('IxFin 8) ('IxFin 8))
      xN = mkInput "X" sh :: RawNode ('IxProd ('IxFin 8) ('IxFin 8)) Double
      w1N = mkInput "W1" sh :: RawNode ('IxProd ('IxFin 8) ('IxFin 8)) Double
      w2N = mkInput "W2" sh :: RawNode ('IxProd ('IxFin 8) ('IxFin 8)) Double
      w3N = mkInput "W3" sh :: RawNode ('IxProd ('IxFin 8) ('IxFin 8)) Double
      w4N = mkInput "W4" sh :: RawNode ('IxProd ('IxFin 8) ('IxFin 8)) Double
      mkMM a b =
        mkContract
          (SomeSemiring (Proxy @StandardSR))
          ContractSpec
            { csVertices = Map.fromList [(0, DimStatic 8), (1, DimStatic 8), (2, DimStatic 8)],
              csOperands = [ContractOperand a [0, 1], ContractOperand b [1, 2]],
              csOutShape = sh,
              csOutLabels = [0, 2]
            }
      mkAdd a b =
        mkFor sh 0 (mkBinOp BAdd (mkIndex a (IxVar 0 sh)) (mkIndex b (IxVar 0 sh)))
      h1 = mkMM xN w1N
      h2 = mkMM h1 w2N
      h3 = mkMM h2 w3N
      h4 = mkMM h3 w4N
      b4 = mkMM h4 w4N
      b3 = mkMM (mkAdd b4 h3) w3N
      b2 = mkMM (mkAdd b3 h2) w2N
      raw = mkAdd b2 h1
      progTab :: Tab ('IxProd ('IxFin 8) ('IxFin 8)) (Expr Double)
      progTab = fromNode (liftRawNode raw)

      basePlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv raw
      baseScratch = cpScratchBytes basePlan
      -- Set a tight budget below baseScratch to trigger Checkmate rematerialization
      tightBudget = baseScratch - 512
      rematIlpCfg = defaultCPUILPConfig {ilpMemoryBudgetBytes = Just tightBudget}
      rematPlan = optimizeToClusterPlan rematIlpCfg defaultPlanConfig emptyDimEnv raw

  assertEqual "un-budgeted plan has 0 remats" 0 (isNumRematClusters (cpStats basePlan))
  assertBool
    ("Checkmate rematerialization reduces scratch (" <> show (cpScratchBytes rematPlan) <> " < " <> show baseScratch <> ")")
    (cpScratchBytes rematPlan < baseScratch)
  assertBool
    ("Checkmate rematerialization recorded >= 1 remat cluster, got " <> show (isNumRematClusters (cpStats rematPlan)))
    (isNumRematClusters (cpStats rematPlan) >= 1)
  assertBool "Checkmate plan populated per-step slot tables" (not (IM.null (cpStepSlots rematPlan)))

  -- 4-way exact numerical parity under Checkmate rematerialization
  let mkM s = VS.generate 64 (\i -> fromIntegral ((i * s + 3) `mod` 13) * 0.05 - 0.25 :: Double)
      hIn =
        bindHostInput @('IxProd ('IxFin 8) ('IxFin 8)) "X" (mkM 3)
          . bindHostInput @('IxProd ('IxFin 8) ('IxFin 8)) "W1" (mkM 5)
          . bindHostInput @('IxProd ('IxFin 8) ('IxFin 8)) "W2" (mkM 7)
          . bindHostInput @('IxProd ('IxFin 8) ('IxFin 8)) "W3" (mkM 11)
          . bindHostInput @('IxProd ('IxFin 8) ('IxFin 8)) "W4" (mkM 13)
          $ emptyHostInputs
      rematCpuCfg = ilpCpuCfg {ccOptBackend = OptILP rematIlpCfg}
      rematGpuCfg = ilpGpuCfg {cudaOptBackend = OptILP (defaultGPUILPConfig {ilpMemoryBudgetBytes = Just tightBudget})}

  vBase <- evalTensorIO ilpCpuCfg emptyDimEnv hIn progTab
  vRematIO <- evalTensorIO rematCpuCfg emptyDimEnv hIn progTab
  vRematC <- evalTensorC bCfg rematCpuCfg emptyDimEnv hIn progTab
  vRematCU <- evalTensorCUDAIO rematGpuCfg emptyDimEnv hIn progTab
  (eDF, _) <- evalTensorCUDADejaFu rematGpuCfg emptyDimEnv hIn progTab
  vRematDF <- either (\c -> assertFailure ("Checkmate DejaFu failed: " <> show c)) pure eDF

  assertVecApprox "Checkmate IO vs un-rematerialized" 1e-10 vBase vRematIO
  assertVecApprox "Checkmate C vs un-rematerialized" 1e-10 vBase vRematC
  assertVecApprox "Checkmate CUDAIO vs un-rematerialized" 1e-10 vBase vRematCU
  assertVecApprox "Checkmate CUDADejaFu vs un-rematerialized" 1e-10 vBase vRematDF

--------------------------------------------------------------------------------
-- 10. Hedgehog Property Test: OptILP == OptClassic Across Backends
--------------------------------------------------------------------------------

law_ilpMatchesClassic :: Property
law_ilpMatchesClassic = withTests 15 . property $ do
  xs <- forAll $ Gen.list (Range.singleton 8) (Gen.double (Range.linearFrac (-5) 5))
  ys <- forAll $ Gen.list (Range.singleton 8) (Gen.double (Range.linearFrac (-5) 5))
  let xVec = VS.fromList xs
      yVec = VS.fromList ys
      -- Combined pipeline exercising horizontal fusion, window1DTab affine gather,
      -- assocScanIx, and scatterAdd in one graph!
      pipeline :: Tab ('IxFin 8) (Expr Double) -> Tab ('IxFin 8) (Expr Double) -> Tab ('IxFin 4) (Expr Double)
      pipeline a b =
        let p1 = letTab $ forIx (\i -> (a ! i) + (b ! i))
            p2 = letTab $ forIx (\i -> (a ! i) * (b ! i))
            win = window1DTab @('IxFin 8) @('IxFin 3) @('IxFin 8) 1 1 1 p1
            conv = forIx (\o -> sumIx @('IxFin 3) (\k -> win ! ixPair o k))
            sc = assocScanIx (Proxy @AddOp) (forIx (\i -> (conv ! i) + (p2 ! i)))
         in scatterAdd @('IxFin 4) @('IxFin 8) (\j -> ixFromOrd @('IxFin 4) (remT (ixOrd j) 4)) (sc !)
  vClassic <- evalIO $ runTensorIO defaultCompileConfig emptyDimEnv pipeline xVec yVec
  vIlpIO <- evalIO $ runTensorIO ilpCpuCfg emptyDimEnv pipeline xVec yVec
  vIlpCU <- evalIO $ runTensorCUDAIO ilpGpuCfg emptyDimEnv pipeline xVec yVec
  (eDF, _) <- evalIO $ runTensorCUDADejaFu ilpGpuCfg emptyDimEnv pipeline xVec yVec
  assert (approxVec 1e-10 vClassic vIlpIO)
  assert (approxVec 1e-10 vClassic vIlpCU)
  case eDF of
    Left cond -> fail ("ILP CUDADejaFu failed: " <> show cond)
    Right vDF -> assert (approxVec 1e-10 vClassic vDF)
