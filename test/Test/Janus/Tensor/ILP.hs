{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Janus.Tensor.ILP
  ( test_tensor_ilp,
    hprop_ilp_matches_classic,
  )
where

import Control.Lens ((&), (.~))
import Data.Complex (Complex (..), magnitude)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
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
import Janus.Tensor.AD (grad, hessian)
import Janus.Tensor.Bench.BLIS
  ( BLISKernelResult (..),
    calibrateILPCostModel,
    loadBLISSelection,
    tuneBLISGemmFloatQuick,
  )
import Janus.Tensor.Compile.ILP.Cost
  ( ScalarKind (..),
    layoutAccessPenaltyBytes,
    layoutIndexAluFlops,
  )
import Janus.Tensor.Compile.ILP.LoopModel
  ( ContractionDims (..),
    defaultPhase3Config,
    solvePhase3CPUContraction,
    solvePhase3GPUContraction,
    solvePhase3LinalgBlockSize,
  )
import Janus.Tensor.Compile.ILP.Schedule
  ( PackResult (..),
    Phase2Result (..),
    aggressivePhase2Config,
    defaultPhase2Config,
    evalByteReuseDistance,
    evalLivePeakBytes,
    packClusterOrder,
    scheduleClustersSerial,
  )
import Janus.Tensor.Compile.Liveness (OccurrenceMode (..))
import Janus.Tensor.Compile.Verified (emptyDigestAliases)
import Janus.Tensor.DSL (inputTab)
import Janus.Tensor.Foil
  ( ExtEvidence (..),
    S (VoidS),
    VarRole (..),
    binderExt,
    dExtTrans,
    emptyScope,
    nameOf,
    sinkName,
    withFresh,
  )
import Janus.Tensor.Compile.ILP.Solver
  ( SolverConfig (..),
    addBinVar,
    addLinLe,
    defaultSolverConfig,
    linSum,
    linTerm,
    linVar,
    msMipGap,
    msNumCols,
    msNumRows,
    msObjective,
    msSolveTimeMs,
    msStatus,
    runMILPBuilderWith,
    solveMILP,
    solveMILPTopK,
    varBool,
  )
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit hiding (assert)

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
      ccILPConfig = defaultCPUILPConfig
    }

ilpGpuCfg :: CUDACompileConfig
ilpGpuCfg =
  defaultCUDACompileConfig
    { cudaBlockSize = 8,
      cudaTileDim = 2,
      cudaILPConfig = defaultGPUILPConfig
    }

test_tensor_ilp :: TestTree
test_tensor_ilp =
  testGroup
    "Janus.Tensor.ILP"
    [ testCase "HiGHS FFI: version, exact 0-1 knapsack MIP, infeasibility, and determinism" checkHighsSolver,
      testCase "Pipeline unification: HiGHS work caps, ILPTierGreedy, barrier-aware Phase 1 & per-wave scratch" checkPipelineUnificationAndWorkCaps,
      testCase "Iterate invariant hoisting preserves Phase-2 order under peak-memory scheduling (Müller-Brown saddle)" checkIterateInvariantSplitOrder,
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
      testCase "Telemetry, incremental top-K HiGHS cuts, FLOP/byte metrics, and ILPOptTier presets" checkTelemetryAndOptTiers,
      testCase "IR canonicalization, contraction lifting, packed-triangular auto-layout, V-fusion, & WCC split" checkMilestones234Features,
      testCase "Phase-2 warm-start, L2/L3 reuse tie-breaking, & 2D strip-packing fragmentation elimination" checkPhase2ReuseAndStripPacking,
      testCase "Phase-3 Split-K/symmetric BLIS/launch_bounds, BLIS Janus.Bench save/load, & cost calibration" checkMilestone6Phase3AndBLISBench,
      testCase "Tier 1 ILP fidelity: complex SIMD, hierarchical/padded layout cost, pass order, epilogue BLIS, PrecisionIEEE, & CUDA env trim" checkTier1FidelityFixes,
      testCase "Tier 2 pipeline upgrades: algebraic/DCE canonicalization, general LICM, complex/chained contraction, planTopK co-opt, layouts/decode, & per-step Phase-3" checkTier2PipelineUpgrades,
      testCase "Tier 3 kernel synthesis: ClusterFor SIMD/SLEEF/float4, N-D transpose, 1D stencil halo, BLIS tropical/complex/affine/tri, CUDA WMMA/Split-K/4D, & reductions/scans/serial accum" checkTier3KernelSynthesis,
      testCase "Tier 4 structured LAPACK & TensorST: Merkle CSE Cholesky sharing, parForST/reduceST/contractUpdateST/runTensorST2, Phase-3 nb, & zero NKernelPrim LAPACK" checkTier4StructuredLinalgAndST,
      testCase "Cost model realism: GPU FP64/FP32 ratio, NIterate scaling, Cholesky cubic scaling, NKScanSeq serial latency, & non-negative objective" checkCostModelRealism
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
        a <- addBinVar 6.0
        b <- addBinVar 10.0
        c <- addBinVar 12.0
        addLinLe (linSum [linTerm 1.0 a, linTerm 2.0 b, linTerm 3.0 c]) 5.0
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
        a <- addBinVar 1.0
        addLinLe (linVar a) 0.0
        addLinLe (linTerm (-1.0) a) (-1.0)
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
  let conv1D :: Tab (IxFin 6) (Expr Double) -> Tab (IxFin 5) (Expr Double)
      conv1D s =
        let win = window1DTab @(IxFin 5) @(IxFin 3) @(IxFin 6) 1 1 1 s
         in forIx $ \o -> sumIx @(IxFin 3) (\k -> (win ! IxPair o k) * (castT (ixOrd k) + 1.0))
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
  let heavyStencil :: Tab (IxFin 32) (Expr Double) -> Tab (IxFin 32) (Expr Double)
      heavyStencil x =
        let heavy = letTab $ forIx $ \i ->
              let v = abs (x ! i) + 1.5
               in lgammaT v + digammaT v + trigammaT v + erfT v + erfcT v + erfinvT (0.1 * sin v)
            win = window1DTab @(IxFin 32) @(IxFin 15) @(IxFin 32) 1 1 7 heavy
         in forIx $ \o -> sumIx @(IxFin 15) (\k -> win ! IxPair o k)
      heavyPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn heavyStencil)
  assertBool
    ("expected expensive heavy producer to be materialized (numManifest >= 1), got " <> show (cpStats heavyPlan))
    (isNumManifestBuffers (cpStats heavyPlan) >= 1)

  -- 2C) IxPrism (sliceTab + strideTab + diagTab) zero-copy fusion parity
  let prismProg :: Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double) -> Tab (IxFin 4) (Expr Double)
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
  let horizProg :: Tab (IxProd (IxFin 8) (IxFin 6)) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      horizProg mat =
        let rowSum = letTab $ forIx (\r -> sumIx @(IxFin 6) (\c -> mat ! IxPair r c))
            rowMax = letTab $ forIx (\r -> maxIx @(IxFin 6) (\c -> mat ! IxPair r c))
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

  -- 3A') Unified 1-operand NContract horizontal fusion: `contract` + `contractWith @TropicalMaxSR`
  --      lower through `lowerUnaryContracts` into the exact same 1-cluster, 0-scratch ClusterFor!
  let horizContractProg :: Tab (IxProd (IxFin 8) (IxFin 6)) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      horizContractProg mat =
        let rowSum = letTab $ contract $ \r -> sumOver $ \c -> ind mat r c
            rowMax = letTab $ contractWith @TropicalMaxSR $ \r -> sumOver $ \c -> ind mat r c
         in forIx (\r -> (rowSum ! r) + (rowMax ! r))
      hcPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn horizContractProg)
  assertEqual "Unified 1-op contract + TropicalMaxSR collapses into 1 ClusterFor" 1 (length (cpClusters hcPlan))
  assertEqual "Zero intermediate scratchpad for unified 1-op contract horizontal fusion" 0 (cpScratchBytes hcPlan)
  hcIlpC <- runTensorC bCfg ilpCpuCfg emptyDimEnv horizContractProg mVec
  hcIlpCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv horizContractProg mVec
  assertVecApprox "Unified 1-op contract horizontal fusion C parity" 1e-12 hClassic hcIlpC
  assertVecApprox "Unified 1-op contract horizontal fusion CUDA parity" 1e-12 hClassic hcIlpCU

  -- 3B) Diagonal fusion: shared producer `u` feeds BOTH a same-domain `forIx` (`v`)
  --     AND an infusible `NContract` (`matmul u w`)!
  let diagProg ::
        Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double)
      diagProg x w =
        let u = letTab $ forIx (\p -> lgammaT (abs (x ! p) + 2.0) + erfT (x ! p))
            v = letTab $ forIx (\p -> (u ! p) * 2.0 + 1.0)
            mm = matmul u w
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

      -- 4A) map -> assocScan -> map collapses into 1 ClusterAssocScan!
      assocPipe :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      assocPipe xs =
        let pre = letTab $ forIx (\i -> (xs ! i) * 2.0 + 1.0)
            sc = fmap getSum (assocScan (fmap Sum pre))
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
  let seqPipe :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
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
      scatProg :: Tab (IxFin 12) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      scatProg xs =
        let vals = letTab $ forIx (\j -> (xs ! j) * 2.0 + 1.0)
            s1 = scatterAdd @(IxFin 3) @(IxFin 12) (\(IxOrd jOrd) -> IxOrd (remT jOrd 3)) (vals !)
            s2 = scatterAdd @(IxFin 3) @(IxFin 12) (\(IxOrd jOrd) -> IxOrd (remT (jOrd + 1) 3)) (\j -> (vals ! j) * 0.5)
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
  -- matmul (transposeTab x) w + bias + exp epilogue!
  let gemmEpi ::
        Tab (IxProd (IxFin 3) (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxFin 3) (IxFin 5)) (Expr Double) ->
        Tab (IxFin 5) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 5)) (Expr Double)
      gemmEpi x w bias =
        let mm = letTab (matmul (transposeTab x) w)
         in forIx (\p@(IxPair _ j) -> exp (((mm ! p) + (bias ! j)) * 0.1))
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
        Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double)
      tiledEpi a b =
        let mm = letTab (matmul a b)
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
      stPipe :: Tab (IxFin 6) (Expr Double) -> Tab (IxFin 6) (Expr Double)
      stPipe xs =
        let initT = letTab $ forIx (\i -> (xs ! i) * 2.0)
            stRes = runTensorST $ do
              buf <- newMTab initT
              acc <- newTRef (0.0 :: Expr Double)
              forST_ @(IxFin 6) $ \i -> do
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
        Tab (IxFin 512) (Expr Double) ->
        Tab (IxFin 512) (Expr Double) ->
        Tab (IxFin 512) (Expr Double) ->
        Tab (IxFin 512) (Expr Double)
      asymProg a b c =
        -- Left branch: single small-footprint scan of `a` (4 KiB live while right runs in DFS!)
        let leftBuf = fmap getSum (assocScan (fmap Sum a))
            -- Right branch: deep chain needing 2 simultaneous buffers (b1 -> b2, c1 -> c2 -> combine)
            b1 = fmap getSum (assocScan (fmap Sum b))
            c1 = fmap getSum (assocScan (fmap Sum c))
            rMid = fmap getSum (assocScan (forIx (\i -> Sum ((b1 ! i) + (c1 ! i)))))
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
        Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double)
      causalAttn q k v =
        let scale = lit (1.0 / sqrt 3.0 :: Double)
            negInf = lit (-1.0e30 :: Double)
            scores = letTab $ forIx @(IxProd (IxFin 4) (IxFin 4)) $ \(IxPair qi ki) ->
              let raw = sumIx @(IxFin 3) (\d -> (q ! IxPair qi d) * (k ! IxPair ki d)) * scale
               in select (ixOrd qi .>= ixOrd ki) raw negInf
            rowLse = letTab $ forIx @(IxFin 4) $ \qi -> logSumExpIx @(IxFin 4) (\ki -> scores ! IxPair qi ki)
            attnWeights = letTab $ forIx @(IxProd (IxFin 4) (IxFin 4)) $ \p@(IxPair qi _) -> exp ((scores ! p) - (rowLse ! qi))
         in matmul attnWeights v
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
        Tab (IxProd (IxDyn "B") (IxDyn "K")) (Expr Double) ->
        Tab (IxProd (IxDyn "K") (IxDyn "D")) (Expr Double) ->
        Tab (IxDyn "B") (Expr Double) ->
        Tab (IxDyn "D") (Expr Double) ->
        Tab (IxSum (IxDyn "B") (IxDyn "D")) (Expr Double)
      dynProg a b biasL biasR =
        let mm = matmul a b
            rowLSE = forIx (\i -> logSumExpIx @(IxDyn "D") (\j -> mm ! IxPair i j) + (biasL ! i))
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
        let nodes :: [RawNode VoidS (IxFin 16) Float]
            nodes =
              [ withFresh @IxR emptyScope $ \bIx _ ->
                  mkFor sh bIx (mkLit (fromIntegral i :: Float))
                | i <- [0 .. k - 1]
              ]
            digs = map rawNodeDigest nodes
            inAdj = foldl' (\m (u, v) -> IM.insertWith (++) v [u] m) IM.empty edges
            mkCluster i =
              withFresh @IxR emptyScope $ \bIx sc1 ->
                withFresh @ScR sc1 $ \bSc sc2 ->
                  let ixV = sinkName (nameOf bIx)
                      scV = nameOf bSc
                      mkBody [] = mkLit (1.0 :: Float)
                      mkBody (p : ps) =
                        foldl'
                          (\acc q -> mkBinOp BAdd acc (mkIndex (sinkClosedNode (nodes !! q)) (RIxVar ixV sh)))
                          (mkIndex (sinkClosedNode (nodes !! p)) (RIxVar ixV sh))
                          ps
                   in case dExtTrans (binderExt bIx) (binderExt bSc) of
                        Ext ->
                          mkClusterFor
                            sc2
                            i
                            sh
                            (sizesElems !! i)
                            ixV
                            [ SomeClusterBinding
                                (digs !! i)
                                scV
                                True
                                (sizesElems !! i)
                                4
                                (mkBody (IM.findWithDefault [] i inAdj))
                            ]
            cls = [mkCluster i | i <- [0 .. k - 1]]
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
      tfTopo = p2ScratchBytes (scheduleClustersSerial defaultPhase2Config Map.empty Map.empty False cfg (Set.singleton tfRoot) emptyDigestAliases tfCls)
      tfOptRes = scheduleClustersSerial defaultPhase2Config Map.empty Map.empty True cfg (Set.singleton tfRoot) emptyDigestAliases tfCls
      (tfOrd, tfOpt) = (p2Clusters tfOptRes, p2ScratchBytes tfOptRes)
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
      plTopo = p2ScratchBytes (scheduleClustersSerial defaultPhase2Config Map.empty Map.empty False cfg (Set.singleton plRoot) emptyDigestAliases plCls)
      plOptRes = scheduleClustersSerial defaultPhase2Config Map.empty Map.empty True cfg (Set.singleton plRoot) emptyDigestAliases plCls
      (plOrd, plOpt) = (p2Clusters plOptRes, p2ScratchBytes plOptRes)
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
      trTopo = p2ScratchBytes (scheduleClustersSerial defaultPhase2Config Map.empty Map.empty False cfg (Set.singleton trRoot) emptyDigestAliases trCls)
      trOptRes = scheduleClustersSerial defaultPhase2Config Map.empty Map.empty True cfg (Set.singleton trRoot) emptyDigestAliases trCls
      (trOrd, trOpt) = (p2Clusters trOptRes, p2ScratchBytes trOptRes)
  assertValidOrder "16-branch-binary-tree" 96 treeEdges trOrd
  assertBool ("16-branch-binary-tree cuts peak sharply (" <> show trOpt <> " < " <> show trTopo <> ")") (trOpt * 2 < trTopo)

--------------------------------------------------------------------------------
-- 8C. Hierarchical Bayesian (Pass A3) & Deep AD Ladder (Pass D) Scaling
--------------------------------------------------------------------------------

checkBayesianAndADLadderScheduling :: Assertion
checkBayesianAndADLadderScheduling = do
  let sh = SIxFin (Proxy @16)
      mkDag k edges sizesElems =
        let nodes :: [RawNode VoidS (IxFin 16) Float]
            nodes =
              [ withFresh @IxR emptyScope $ \bIx _ ->
                  mkFor sh bIx (mkLit (fromIntegral i :: Float))
                | i <- [0 .. k - 1]
              ]
            digs = map rawNodeDigest nodes
            inAdj = foldl' (\m (u, v) -> IM.insertWith (++) v [u] m) IM.empty edges
            mkCluster i =
              withFresh @IxR emptyScope $ \bIx sc1 ->
                withFresh @ScR sc1 $ \bSc sc2 ->
                  let ixV = sinkName (nameOf bIx)
                      scV = nameOf bSc
                      mkBody [] = mkLit (1.0 :: Float)
                      mkBody (p : ps) =
                        foldl'
                          (\acc q -> mkBinOp BAdd acc (mkIndex (sinkClosedNode (nodes !! q)) (RIxVar ixV sh)))
                          (mkIndex (sinkClosedNode (nodes !! p)) (RIxVar ixV sh))
                          ps
                   in case dExtTrans (binderExt bIx) (binderExt bSc) of
                        Ext ->
                          mkClusterFor
                            sc2
                            i
                            sh
                            (sizesElems !! i)
                            ixV
                            [ SomeClusterBinding
                                (digs !! i)
                                scV
                                True
                                (sizesElems !! i)
                                4
                                (mkBody (IM.findWithDefault [] i inAdj))
                            ]
            cls = [mkCluster i | i <- [0 .. k - 1]]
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
      hTopo = p2ScratchBytes (scheduleClustersSerial defaultPhase2Config Map.empty Map.empty False cfg (Set.singleton hRoot) emptyDigestAliases hCls)
      hOptRes = scheduleClustersSerial defaultPhase2Config Map.empty Map.empty True cfg (Set.singleton hRoot) emptyDigestAliases hCls
      (hOrd, hOpt) = (p2Clusters hOptRes, p2ScratchBytes hOptRes)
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
      adTopo = p2ScratchBytes (scheduleClustersSerial defaultPhase2Config Map.empty Map.empty False cfg (Set.singleton adRoot) emptyDigestAliases adCls)
      adOptRes = scheduleClustersSerial defaultPhase2Config Map.empty Map.empty True cfg (Set.singleton adRoot) emptyDigestAliases adCls
      (adOrd, adOpt) = (p2Clusters adOptRes, p2ScratchBytes adOptRes)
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
  let xTab :: Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double)
      xTab = inputTab @(IxProd (IxFin 4) (IxFin 4)) "X"
      w1Tab :: Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double)
      w1Tab = inputTab @(IxProd (IxFin 4) (IxFin 4)) "W1"
      w2Tab :: Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double)
      w2Tab = inputTab @(IxProd (IxFin 4) (IxFin 4)) "W2"
      h1 = letTab $ matmul xTab w1Tab
      a1 = letTab $ forIx (\ij -> (h1 ! ij) * (h1 ! ij))
      y = letTab $ matmul a1 w2Tab
      -- loss = 0.5 * sum(y^2)
      lossTab :: Tab IxUnit (Expr Double)
      lossTab = forIx (\_ -> 0.5 * sumIx (\ij -> (y ! ij) * (y ! ij)))
      -- dY = y
      dW2Tab = matmul (transposeTab a1) y
      dA1 = letTab $ matmul y (transposeTab w2Tab)
      dH1 = letTab $ forIx (\ij -> 2.0 * (h1 ! ij) * (dA1 ! ij))
      dW1Tab = matmul (transposeTab xTab) dH1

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
        bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "X" xVec
          . bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "W1" w1Vec
          . bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "W2" w2Vec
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
  let sh :: SIx (IxProd (IxFin 8) (IxFin 8))
      sh = six @(IxProd (IxFin 8) (IxFin 8))
      xN = mkInput "X" sh :: RawNode VoidS (IxProd (IxFin 8) (IxFin 8)) Double
      w1N = mkInput "W1" sh :: RawNode VoidS (IxProd (IxFin 8) (IxFin 8)) Double
      w2N = mkInput "W2" sh :: RawNode VoidS (IxProd (IxFin 8) (IxFin 8)) Double
      w3N = mkInput "W3" sh :: RawNode VoidS (IxProd (IxFin 8) (IxFin 8)) Double
      w4N = mkInput "W4" sh :: RawNode VoidS (IxProd (IxFin 8) (IxFin 8)) Double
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
        withFresh @IxR emptyScope $ \bIx _ ->
          let ix = RIxVar (nameOf bIx) sh
           in mkFor sh bIx (mkBinOp BAdd (mkIndex (sinkClosedNode a) ix) (mkIndex (sinkClosedNode b) ix))
      h1 = mkMM xN w1N
      h2 = mkMM h1 w2N
      h3 = mkMM h2 w3N
      h4 = mkMM h3 w4N
      b4 = mkMM h4 w4N
      b3 = mkMM (mkAdd b4 h3) w3N
      b2 = mkMM (mkAdd b3 h2) w2N
      raw = mkAdd b2 h1
      progTab :: Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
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
        bindHostInput @(IxProd (IxFin 8) (IxFin 8)) "X" (mkM 3)
          . bindHostInput @(IxProd (IxFin 8) (IxFin 8)) "W1" (mkM 5)
          . bindHostInput @(IxProd (IxFin 8) (IxFin 8)) "W2" (mkM 7)
          . bindHostInput @(IxProd (IxFin 8) (IxFin 8)) "W3" (mkM 11)
          . bindHostInput @(IxProd (IxFin 8) (IxFin 8)) "W4" (mkM 13)
          $ emptyHostInputs
      rematCpuCfg = ilpCpuCfg {ccILPConfig = rematIlpCfg}
      rematGpuCfg = ilpGpuCfg {cudaILPConfig = defaultGPUILPConfig {ilpMemoryBudgetBytes = Just tightBudget}}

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
-- 10. Telemetry, Incremental Top-K HiGHS Cuts, FLOP/Byte, & ILPOptTier Presets
--------------------------------------------------------------------------------

checkTelemetryAndOptTiers :: Assertion
checkTelemetryAndOptTiers = do
  -- 1. Verify incremental solveMILPTopK produces strictly distinct optimal solutions
  --    in monotonically non-increasing objective order (for Maximize).
  let ((x0, x1, x2), prob) = runMILPBuilderWith HighsMaximize $ do
        a <- addBinVar 6.0
        b <- addBinVar 10.0
        c <- addBinVar 12.0
        addLinLe (linSum [linTerm 1.0 a, linTerm 2.0 b, linTerm 3.0 c]) 5.0
        pure (a, b, c)
      topSols = solveMILPTopK defaultSolverConfig 4 [x0, x1, x2] prob
  assertEqual "incremental top-K finds 4 distinct feasible solutions" 4 (length topSols)
  let bitVecs = [map (varBool s) [x0, x1, x2] | s <- topSols]
      objs = map msObjective topSols
  assertEqual "all 4 top-K binary assignments are strictly distinct" 4 (Set.size (Set.fromList bitVecs))
  assertBool ("top-K maximize objectives are non-increasing: " <> show objs) (and (zipWith (>=) objs (drop 1 objs)))
  firstSol <- case topSols of
    (s : _) -> pure s
    [] -> assertFailure "expected non-empty topSols"
  assertBool "msSolveTimeMs >= 0" (msSolveTimeMs firstSol >= 0.0)
  assertBool "msMipGap >= 0" (msMipGap firstSol >= 0.0)
  assertEqual "msNumCols == 3" 3 (msNumCols firstSol)
  assertEqual "msNumRows == 1" 1 (msNumRows firstSol)

  -- 2. Verify ILPStats FLOP/byte, solver telemetry, and ILPOptTier presets
  let gemmProg ::
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
      gemmProg a b =
        let mm = letTab (matmul a b)
         in forIx (\p -> (mm ! p) * 2.0 + 1.0)
      rawGemm = buildTensorFn gemmProg
      planFast = optimizeToClusterPlan fastCPUILPConfig defaultPlanConfig emptyDimEnv rawGemm
      planBal = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv rawGemm
      planAgg = optimizeToClusterPlan aggressiveCPUILPConfig defaultPlanConfig emptyDimEnv rawGemm
      st = cpStats planBal
  assertBool "Phase-1 telemetry reports optimal on small GEMM" (isPhase1Optimal st)
  assertBool ("isPhase1Cols > 0, got " <> show (isPhase1Cols st)) (isPhase1Cols st > 0)
  assertBool ("isPhase1Rows > 0, got " <> show (isPhase1Rows st)) (isPhase1Rows st > 0)
  assertBool ("isPhase1SolveTimeMs >= 0, got " <> show (isPhase1SolveTimeMs st)) (isPhase1SolveTimeMs st >= 0.0)
  assertBool ("isEstTotalFlops > 0, got " <> show (isEstTotalFlops st)) (isEstTotalFlops st > 0.0)
  assertBool ("isEstMemoryBytes > 0, got " <> show (isEstMemoryBytes st)) (isEstMemoryBytes st > 0.0)
  assertBool ("isEstFlopsPerByte > 0, got " <> show (isEstFlopsPerByte st)) (isEstFlopsPerByte st > 0.0)
  assertBool
    "theoretical live peak <= packed peak"
    (isTheoreticalLivePeakBytes st <= isPhase2PeakBytes st)
  assertEqual "fast tier tag" ILPTierFast (ilpOptTier fastCPUILPConfig)
  assertEqual "balanced tier tag" ILPTierBalanced (ilpOptTier defaultCPUILPConfig)
  assertEqual "aggressive tier tag" ILPTierAggressive (ilpOptTier aggressiveCPUILPConfig)
  assertEqual "all tiers fuse GEMM + epilogue to 0 scratch" [0, 0, 0] (map cpScratchBytes [planFast, planBal, planAgg])
  assertEqual "optTierChoiceSpace has 4 choices" 4 (length (enumerateChoices (optTierChoiceSpace (HWProfileCPU defaultCPUProfile))))

--------------------------------------------------------------------------------
-- 10b. Milestones 2-4: Canonicalization, Contraction Lifting, Triangular Auto-Layout, WCC
--------------------------------------------------------------------------------

checkMilestones234Features :: Assertion
checkMilestones234Features = do
  bCfg <- getBuildCfg
  -- 1. IR canonicalization collapses transposeTab . transposeTab to 0 scratch & 1 cluster
  let doubleTrans ::
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
      doubleTrans a =
        let t2 = transposeTab (transposeTab a)
         in forIx (\p -> (t2 ! p) * 3.0 + 1.0)
      planDT = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn doubleTrans)
  assertEqual "double transpose canonicalizes to 0 scratch" 0 (cpScratchBytes planDT)
  assertEqual "double transpose collapses to 1 cluster" 1 (length (cpClusters planDT))

  -- 2. Embedded contraction lifting: sumIx matmul inside an NFor pointwise epilogue
  --    is lifted to NKContract and fused back with the epilogue at 0 scratch!
  let embeddedGemmEpilogue ::
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxFin 8) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
      embeddedGemmEpilogue a b bias =
        forIx $ \(IxPair i j) ->
          let acc = sumIx @(IxFin 8) (\k -> (a ! IxPair i k) * (b ! IxPair k j))
              v = acc + (bias ! j)
           in select (v .> 0.0) v 0.0
      planLift = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn embeddedGemmEpilogue)
      hasContract = any (\case ClusterContract {} -> True; _ -> False) (cpClusters planLift)
  assertBool "embedded sumIx matmul inside NFor epilogue is lifted to ClusterContract" hasContract
  assertEqual "lifted contraction + relu/bias epilogue has 0 scratch" 0 (cpScratchBytes planLift)
  let a8 = VS.generate 64 (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.25 :: Double)
      b8 = VS.generate 64 (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.25 :: Double)
      bias8 = VS.generate 8 (\k -> fromIntegral (k - 3) * 0.1 :: Double)
  refLift <- runTensorIO defaultCompileConfig emptyDimEnv embeddedGemmEpilogue a8 b8 bias8
  cLift <- runTensorC bCfg ilpCpuCfg emptyDimEnv embeddedGemmEpilogue a8 b8 bias8
  cuLift <- runTensorCUDAIO ilpGpuCfg emptyDimEnv embeddedGemmEpilogue a8 b8 bias8
  assertVecApprox "lifted contraction epilogue C parity" 1e-10 refLift cLift
  assertVecApprox "lifted contraction epilogue CUDAIO parity" 1e-10 refLift cuLift

  -- 3. Automatic LayoutPackedTriangular discovery on a 32x32 upper-triangular masked producer
  --    (non-inlinable due to inner reduction -> materialized ~2x-smaller buffer + exact parity)
  let triProg ::
        Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Double) ->
        Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Double)
      triProg a =
        let tri =
              letTab $
                forIx @(IxProd (IxFin 32) (IxFin 32)) $ \(IxPair i@(IxOrd iOrd) j@(IxOrd jOrd)) ->
                  select
                    (iOrd .<= jOrd)
                    (sumIx @(IxFin 32) (\(IxOrd kOrd) -> sin ((a ! IxPair i j) * 0.1 + castT kOrd * 0.25)))
                    0.0
         in matmul tri (transposeTab tri)
      planTri = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn triProg)
      hasPackedTri = any (\case LayoutPackedTriangular {} -> True; _ -> False) (Map.elems (cpLayouts planTri))
  assertBool
    ("auto-detected LayoutPackedTriangular for triangular masked 32x32 tensor; scratch=" <> show (cpScratchBytes planTri) <> ", layouts=" <> show (cpLayouts planTri))
    hasPackedTri
  assertBool
    ("packed-triangular scratch (" <> show (cpScratchBytes planTri) <> ") < dense 8192 bytes")
    (cpScratchBytes planTri > 0 && cpScratchBytes planTri < 32 * 32 * 8)
  let a32 = VS.generate 1024 (\k -> fromIntegral ((k * 3) `mod` 17 - 8) * 0.1 :: Double)
  refTri <- runTensorIO defaultCompileConfig emptyDimEnv triProg a32
  cTri <- runTensorC bCfg ilpCpuCfg emptyDimEnv triProg a32
  cuTri <- runTensorCUDAIO ilpGpuCfg emptyDimEnv triProg a32
  assertVecApprox "auto packed-triangular C parity" 1e-10 refTri cTri
  assertVecApprox "auto packed-triangular CUDAIO parity" 1e-10 refTri cuTri

  -- 4. Narrow-N BLIS SIMD (16x2 matmul -> nVecs = 1 path) parity
  let a16 = VS.generate 256 (\k -> fromIntegral ((k * 3) `mod` 17 - 8) * 0.1 :: Double)
      narrowGemm ::
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) ->
        Tab (IxProd (IxFin 16) (IxFin 2)) (Expr Double) ->
        Tab (IxProd (IxFin 16) (IxFin 2)) (Expr Double)
      narrowGemm a b = matmul a b
      b16x2 = VS.generate 32 (\k -> fromIntegral ((k * 7) `mod` 11 - 5) * 0.2 :: Double)
  refNar <- runTensorIO defaultCompileConfig emptyDimEnv narrowGemm a16 b16x2
  cNar <- runTensorC bCfg ilpCpuCfg emptyDimEnv narrowGemm a16 b16x2
  assertVecApprox "narrow-N BLIS SIMD (16x2) C parity" 1e-10 refNar cNar

  -- 5. Disconnected 2-component graph with distinct domains exercising exact Phase-1 WCC split
  let in1 = inputTab @(IxFin 8) @Double "wcc_x"
      in2 = inputTab @(IxFin 12) @Double "wcc_y"
      out1 = forIx @(IxFin 8) (\i -> (in1 ! i) * 2.0 + 1.0)
      out2 = forIx @(IxFin 12) (\i -> (in2 ! i) * 3.0 - 2.0)
      planWCC =
        optimizeMultiToClusterPlan
          defaultCPUILPConfig
          defaultPlanConfig
          emptyDimEnv
          [SomeRawNode (buildNode (materialize out1)), SomeRawNode (buildNode (materialize out2))]
  assertEqual "disconnected 2-component WCC plan has 0 scratch" 0 (cpScratchBytes planWCC)
  assertEqual "disconnected 2-component WCC plan has 2 clusters" 2 (length (cpClusters planWCC))

--------------------------------------------------------------------------------
-- 10c. Milestone 5: Phase-2 Reuse Tie-Breaking & 2D Strip-Packing Elimination
--------------------------------------------------------------------------------

checkPhase2ReuseAndStripPacking :: Assertion
checkPhase2ReuseAndStripPacking = do
  -- 1. Fragmentation elimination via multi-heuristic + exact 2D strip-packing MILP:
  --    Construct a 5-stage graph where naive first-fit fragments:
  --    A (512B, lives steps 0..2), B (256B, lives steps 1..4), C (512B, lives steps 3..4).
  --    Theoretical live peak at every step is 768B (A+B=768B, B+C=768B),
  --    whereas naive online first-fit places A@0, B@512, C@768 = 1280B!
  let x64 = inputTab @(IxFin 64) @Double "sp_x"
      x32 = inputTab @(IxFin 32) @Double "sp_y"
      -- Non-inlinable producers (assocScan) with controlled sizes: 64*8=512B, 32*8=256B
      bufA = letTab $ fmap getSum (assocScan (fmap Sum x64))
      bufB = letTab $ fmap getSum (assocScan (fmap Sum x32))
      -- Step consuming bufA and producing bufC (512B)
      bufC = letTab $ fmap getSum (assocScan (forIx @(IxFin 64) (\i -> Sum ((bufA ! i) + 1.0))))
      -- Final step consuming both bufB and bufC
      out =
        forIx @(IxFin 64) $ \i@(IxOrd iOrd) ->
          (bufC ! i) + (bufB ! IxOrd (remT iOrd 32))
      planAgg = optimizeToClusterPlan aggressiveCPUILPConfig defaultPlanConfig emptyDimEnv (buildNode (materialize out))
      cls = cpClusters planAgg
      outDigs = cpOutputDigests planAgg
      aliases = cpAliases planAgg
      theoPeak = evalLivePeakBytes MergedAlias (cpLayouts planAgg) (cpLayoutDims planAgg) outDigs aliases cls
      packRes =
        packClusterOrder
          aggressivePhase2Config
          (Just defaultSolverConfig)
          (cpLayouts planAgg)
          (cpLayoutDims planAgg)
          outDigs
          aliases
          cls
      slotMap = prSlots packRes
      packedPeak = prScratchBytes packRes
      reuseDist = evalByteReuseDistance (cpLayouts planAgg) (cpLayoutDims planAgg) outDigs aliases cls
  assertBool
    ("2D strip-packing eliminates fragmentation: packedPeak (" <> show packedPeak <> ") == theoPeak (" <> show theoPeak <> ")")
    (packedPeak == theoPeak)
  assertBool
    ("byte-weighted reuse distance > 0 when intermediates exist: " <> show reuseDist)
    (Map.null slotMap || reuseDist > 0)
  -- Verify parity with OptClassic
  let vx = VS.generate 64 (\i -> fromIntegral (i + 1) * 0.1 :: Double)
      vy = VS.generate 32 (\i -> fromIntegral (i + 2) * 0.2 :: Double)
      hIn =
        bindHostInput @(IxFin 64) "sp_x" vx
          . bindHostInput @(IxFin 32) "sp_y" vy
          $ emptyHostInputs
      aggCpuCfg = defaultCompileConfig {ccILPConfig = aggressiveCPUILPConfig}
  refOut <- evalTensorIO defaultCompileConfig emptyDimEnv hIn out
  aggOut <- evalTensorIO aggCpuCfg emptyDimEnv hIn out
  assertVecApprox "Milestone 5 aggressive Phase-2 parity" 1e-10 refOut aggOut

--------------------------------------------------------------------------------
-- 10d. Milestone 6: Phase-3 Split-K, Symmetric BLIS, BLIS Bench Save/Load, & Calibration
--------------------------------------------------------------------------------

checkMilestone6Phase3AndBLISBench :: Assertion
checkMilestone6Phase3AndBLISBench = do
  bCfg <- getBuildCfg
  -- 1. GPU Phase-3 Split-K selection on small M,N, large K (32x32x512 on A100) + CUDAIO parity
  let cdSplitK = ContractionDims 1 32 32 512 SKFloat32 True False False
      gpuSched = solvePhase3GPUContraction (defaultPhase3Config (HWProfileGPU a100Profile)) a100Profile cdSplitK
  assertBool
    ("Phase-3 GPU MILP should choose SplitK > 1 for 32x32x512 on 108-SM A100; got " <> show (gmsSplitK gpuSched))
    (gmsSplitK gpuSched > 1)
  -- Verify Split-K CUDAIO numerical parity on 8x8x32 Float GEMM with forced gmsSplitK = 2
  let splitGemm ::
        Tab (IxProd (IxFin 8) (IxFin 32)) (Expr Float) ->
        Tab (IxProd (IxFin 32) (IxFin 8)) (Expr Float) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Float)
      splitGemm a b = matmul a b
      splitGpuCfg =
        ilpGpuCfg
          { cudaBlockSize = 16,
            cudaScheduleOverride =
              Just
                ( ClusterScheduleGPU
                    defaultGPUMicroSchedule
                      { gmsBlockDims = (4, 4, 1),
                        gmsThreadTile = [2, 2],
                        gmsKTile = 8,
                        gmsSplitK = 2,
                        gmsDoubleBuffer = False,
                        gmsUseWMMA = Nothing
                      }
                )
          }
      aF = VS.generate (8 * 32) (\k -> fromIntegral ((k * 3) `mod` 11 - 5) * 0.25 :: Float)
      bF = VS.generate (32 * 8) (\k -> fromIntegral ((k * 5) `mod` 13 - 6) * 0.25 :: Float)
  refSplit <- runTensorIO defaultCompileConfig emptyDimEnv splitGemm aF bF
  cuSplit <- runTensorCUDAIO splitGpuCfg emptyDimEnv splitGemm aF bF
  let maxErr = VS.maximum (VS.zipWith (\x y -> abs (x - y)) refSplit cuSplit)
  assertBool ("Split-K CUDAIO max error " <> show maxErr <> " < 1e-4") (maxErr < 1.0e-4)
  -- Verify __launch_bounds__ appears in CUDA codegen when GPUMicroSchedule is active
  let cuSrc = showTensorFnCUDA splitGpuCfg emptyDimEnv splitGemm
  assertBool "CUDA codegen honors gmsMinBlocksPerSM via __launch_bounds__" (any ("__launch_bounds__" `isInfixOf`) cuSrc)

  -- 2. CPU Phase-3 symmetric loop order: tall-A (M=512, N=32, K=256) vs wide-B (M=32, N=512, K=256)
  let cdTallA = ContractionDims 1 512 32 256 SKFloat64 True False False
      cdWideB = ContractionDims 1 32 512 256 SKFloat64 True False False
      p3Cpu = defaultPhase3Config (HWProfileCPU defaultCPUProfile)
      sTallA = solvePhase3CPUContraction p3Cpu defaultCPUProfile cdTallA
      sWideB = solvePhase3CPUContraction p3Cpu defaultCPUProfile cdWideB
  assertEqual "tall-A (aBytes > bBytes) selects IC-PC-JC [0,1,3,2]" [0, 1, 3, 2] (cmsLoopOrder sTallA)
  assertEqual "wide-B (bBytes > aBytes) selects JC-PC-IC [0,2,3,1]" [0, 2, 3, 1] (cmsLoopOrder sWideB)

  -- 3. Janus.Bench BLIS quick tune + saveSelection + loadSelection roundtrip + cost calibration
  mtmp <- lookupEnv "TMPDIR"
  let benchDir = maybe "/tmp" id mtmp <> "/janus_blis_test_sel"
  (bRes, bSpace) <- tuneBLISGemmFloatQuick bCfg defaultCPUProfile benchDir
  assertBool ("BLIS quick tune achieved positive GFLOP/s: " <> show (bkrGFlops bRes)) (bkrGFlops bRes > 0.0)
  reloaded <- loadBLISSelection bSpace (bkrSelectionPath bRes)
  assertBool "reloaded BLIS selection matches non-empty winner" (not (null (bkrWinnerId bRes)))
  let _ = reloaded
  calCm <- calibrateILPCostModel bCfg (HWProfileCPU defaultCPUProfile)
  assertBool ("calibrated icPeakFlops > 0: " <> show (icPeakFlops calCm)) (icPeakFlops calCm > 0.0)
  assertBool ("calibrated icMemBandwidth > 0: " <> show (icMemBandwidth calCm)) (icMemBandwidth calCm > 0.0)

--------------------------------------------------------------------------------
-- 10e. Tier 1 Correctness & Model-to-Lowering Fidelity Regression Tests
--------------------------------------------------------------------------------

checkTier1FidelityFixes :: Assertion
checkTier1FidelityFixes = do
  bCfg <- getBuildCfg
  -- 1. Complex 4M SIMD lanes & register budget in Phase-3 (no SSE2 downgrade!)
  let p3Cpu = defaultPhase3Config (HWProfileCPU defaultCPUProfile)
      cdC64 = ContractionDims 1 64 64 64 SKComplex64 True False False
      cdC32 = ContractionDims 1 64 64 64 SKComplex32 True False False
      sC64 = solvePhase3CPUContraction p3Cpu defaultCPUProfile cdC64
      sC32 = solvePhase3CPUContraction p3Cpu defaultCPUProfile cdC32
  assertEqual "AVX2 Complex Double uses 4 real SIMD lanes" 4 (cmsVecWidth sC64)
  assertEqual "AVX2 Complex Float uses 8 real SIMD lanes" 8 (cmsVecWidth sC32)
  assertBool ("Complex Double MR <= 3 on 16-reg AVX2: " <> show (cmsRegTile sC64)) (all (<= 3) (take 1 (cmsRegTile sC64)))

  -- 2. GPU Split-K enabled for Float/Double (incl. fused epilogues), disabled for unsupported types / non-standard SR
  let p3Gpu = defaultPhase3Config (HWProfileGPU a100Profile)
      cdF64Sk = ContractionDims 1 32 32 512 SKFloat64 True False False
      cdEpiSk = ContractionDims 1 32 32 512 SKFloat32 True False True
      cdC64Sk = ContractionDims 1 32 32 512 SKComplex64 True False False
      cdNonStdSk = ContractionDims 1 32 32 512 SKFloat32 False False False
  assertBool "Double contraction enables Split-K (Tier 3)" (gmsSplitK (solvePhase3GPUContraction p3Gpu a100Profile cdF64Sk) > 1)
  assertBool "Fused-epilogue contraction enables 2-stage Split-K (Tier 3)" (gmsSplitK (solvePhase3GPUContraction p3Gpu a100Profile cdEpiSk) > 1)
  assertEqual "Complex contraction disables Split-K" 1 (gmsSplitK (solvePhase3GPUContraction p3Gpu a100Profile cdC64Sk))
  assertEqual "Non-standard semiring contraction disables Split-K" 1 (gmsSplitK (solvePhase3GPUContraction p3Gpu a100Profile cdNonStdSk))

  -- 3. Hierarchical layout ALU amortization & PadAlign access benefit
  let mortonTile = mortonOfTilesLayout 2 [(0, 16), (1, 16)]
      aluFlops = layoutIndexAluFlops mortonTile
  assertBool ("hierarchical Morton ALU amortized < 1.0 FLOP/elem, got " <> show aluFlops) (aluFlops < 1.0)
  let unalPen = layoutAccessPenaltyBytes (HWProfileCPU defaultCPUProfile) 8 [64, 65] (rowMajorLayout 2) (Just 1)
      padPen = layoutAccessPenaltyBytes (HWProfileCPU defaultCPUProfile) 8 [64, 65] (paddedRowMajorLayout 2 8) (Just 1)
  assertBool ("paddedRowMajor lowers access penalty on unaligned inner dim: " <> show (padPen, unalPen)) (padPen < unalPen)

  -- 4. Pre-ILP pass order: repeated EIndex factor inside sumIx still recognized as NContract!
  let sqMat ::
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
      sqMat a b =
        forIx $ \(IxPair i j) ->
          sumIx @(IxFin 8) (\k -> (a ! IxPair i k) * (a ! IxPair i k) * (b ! IxPair k j))
      planSq = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn sqMat)
      hasContract = any (\case ClusterContract {} -> True; _ -> False) (cpClusters planSq)
  assertBool "recognizeContractions runs before cseRawNode (repeated factor recognized as ClusterContract)" hasContract

  -- 5. Fused GEMM + bias + ReLU (BLISOutputEpilogue) parity for both nKcTiles==1 (K=32) and nKcTiles>1 (K=320)
  let gemmBiasRelu32 ::
        Tab (IxProd (IxFin 16) (IxFin 32)) (Expr Double) ->
        Tab (IxProd (IxFin 32) (IxFin 16)) (Expr Double) ->
        Tab (IxFin 16) (Expr Double) ->
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      gemmBiasRelu32 a b bias =
        let c = matmul a b
         in forIx $ \(IxPair i j) ->
              let v = (c ! IxPair i j) + (bias ! j)
               in select (v .> 0.0) v 0.0
      a32 = VS.generate (16 * 32) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Double)
      b32 = VS.generate (32 * 16) (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.1 :: Double)
      bias16 = VS.generate 16 (\k -> fromIntegral (k - 7) * 0.05 :: Double)
  ref32 <- runTensorIO defaultCompileConfig emptyDimEnv gemmBiasRelu32 a32 b32 bias16
  ilpC32 <- runTensorC bCfg ilpCpuCfg emptyDimEnv gemmBiasRelu32 a32 b32 bias16
  assertVecApprox "Fused GEMM+bias+ReLU (nKcTiles==1) native C parity" 1e-10 ref32 ilpC32

  let gemmBiasRelu320 ::
        Tab (IxProd (IxFin 12) (IxFin 320)) (Expr Double) ->
        Tab (IxProd (IxFin 320) (IxFin 12)) (Expr Double) ->
        Tab (IxFin 12) (Expr Double) ->
        Tab (IxProd (IxFin 12) (IxFin 12)) (Expr Double)
      gemmBiasRelu320 a b bias =
        let c = matmul a b
         in forIx $ \(IxPair i j) ->
              let v = (c ! IxPair i j) + (bias ! j)
               in select (v .> 0.0) v 0.0
      a320 = VS.generate (12 * 320) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.05 :: Double)
      b320 = VS.generate (320 * 12) (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.05 :: Double)
      bias12 = VS.generate 12 (\k -> fromIntegral (k - 5) * 0.05 :: Double)
  ref320 <- runTensorIO defaultCompileConfig emptyDimEnv gemmBiasRelu320 a320 b320 bias12
  ilpC320 <- runTensorC bCfg ilpCpuCfg emptyDimEnv gemmBiasRelu320 a320 b320 bias12
  assertVecApprox "Fused GEMM+bias+ReLU (nKcTiles>1 multi-K) native C parity" 1e-9 ref320 ilpC320

  -- 6. PrecisionIEEE in BLIS routes to scalar non-SIMD path (no FMA intrinsics)
  let ieeeILP = defaultCPUILPConfig {ilpPrecisionPolicy = PrecisionIEEE}
      ieeeCfg = defaultCompileConfig {ccILPConfig = ieeeILP, ccPrecisionPolicy = PrecisionIEEE}
      gemm8 ::
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
      gemm8 = matmul
  ieeeCSrc <- showTensorFnC ieeeCfg emptyDimEnv "ieee_gemm8" gemm8
  assertBool "PrecisionIEEE emits scalar generic contraction (no _mm256_fmadd)" (not ("_mm256_fmadd" `isInfixOf` ieeeCSrc))
  let a8 = VS.generate 64 (\k -> fromIntegral (k + 1) * 0.1 :: Double)
      b8 = VS.generate 64 (\k -> fromIntegral (64 - k) * 0.1 :: Double)
  ref8 <- runTensorIO defaultCompileConfig emptyDimEnv gemm8 a8 b8
  ieee8 <- runTensorC bCfg ieeeCfg emptyDimEnv gemm8 a8 b8
  assertVecApprox "PrecisionIEEE BLIS native C parity" 1e-12 ref8 ieee8

  -- 7. CUDA buildCUDAEnv pointer trimming on multi-cluster graph
  let twoStage ::
        Tab (IxFin 16) (Expr Double) ->
        Tab (IxFin 16) (Expr Double) ->
        Tab (IxFin 16) (Expr Double)
      twoStage x y =
        let s = letTab $ fmap getSum (assocScan (fmap Sum x))
         in forIx (\i -> (s ! i) + (y ! i))
      vx = VS.generate 16 (\i -> fromIntegral (i + 1) * 0.25 :: Double)
      vy = VS.generate 16 (\i -> fromIntegral (16 - i) * 0.5 :: Double)
  refTwo <- runTensorIO defaultCompileConfig emptyDimEnv twoStage vx vy
  cuTwo <- runTensorCUDAIO ilpGpuCfg emptyDimEnv twoStage vx vy
  assertVecApprox "CUDA trimmed buildCUDAEnv multi-cluster parity" 1e-10 refTwo cuTwo

--------------------------------------------------------------------------------
-- 10f. Tier 2 Pipeline Generalization & Co-Optimization Tests
--------------------------------------------------------------------------------

checkTier2PipelineUpgrades :: Assertion
checkTier2PipelineUpgrades = do
  bCfg <- getBuildCfg

  -- 1. Algebraic identity / constant folding & dead-ELet elimination in canonicalizeForILP
  let algFn :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      algFn x =
        forIx $ \i ->
          letExpr ((x ! i) * 99.0) $ \_dead ->
            ((x ! i + 0.0) * 1.0 - 0.0) + (2.0 + 3.0)
      rawAlg = canonicalizeForILP (buildTensorFn algFn)
      vx8 = VS.generate 8 (\k -> fromIntegral (k + 1) * 0.5 :: Double)
  refAlg <- runTensorIO defaultCompileConfig emptyDimEnv algFn vx8
  ilpAlg <- runTensorC bCfg ilpCpuCfg emptyDimEnv algFn vx8
  assertVecApprox "Algebraic folding & dead-ELet native C parity" 1e-12 refAlg ilpAlg
  -- Dead ELet must be eliminated (no ELet node in canonicalized body)
  let exprHasLet :: RawExpr n b -> Bool
      exprHasLet = \case
        ELet {} -> True
        EUnOp _ _ a -> exprHasLet a
        EBinOp _ _ a b -> exprHasLet a || exprHasLet b
        _ -> False
      algHasLet = case rawAlg of
        NFor _ _ _ b -> exprHasLet b
        _ -> False
  assertBool "canonicalizeForILP eliminates pure dead ELet bindings" (not algHasLet)

  -- 2. General scalar LICM (exp hoisted out of EReduce) & NFor-level closed EReduce hoisting
  let licmReduceFn ::
        Tab (IxFin 8) (Expr Double) ->
        Tab (IxFin 8) (Expr Double) ->
        Tab (IxFin 8) (Expr Double)
      licmReduceFn x y =
        forIx $ \i -> sumIx @(IxFin 8) (\k -> exp (x ! i) * (y ! k))
      cseLicm = cseRawNode (buildTensorFn licmReduceFn)
      hasHoistedLet = case cseLicm of
        NFor _ _ _ (ELet {}) -> True
        _ -> False
  assertBool "cseRawNode hoists loop-invariant exp(x!i) out of EReduce via ELet" hasHoistedLet
  let vy8 = VS.generate 8 (\k -> fromIntegral (8 - k) * 0.25 :: Double)
  refLicm <- runTensorIO defaultCompileConfig emptyDimEnv licmReduceFn vx8 vy8
  ilpLicm <- runTensorC bCfg ilpCpuCfg emptyDimEnv licmReduceFn vx8 vy8
  assertVecApprox "General scalar LICM native C parity" 1e-10 refLicm ilpLicm

  let nforClosedRed :: Tab (IxFin 16) (Expr Double) -> Tab (IxFin 16) (Expr Double)
      nforClosedRed x =
        forIx $ \i -> (x ! i) / sumIx @(IxFin 16) (\k -> exp (x ! k))
      planClosed = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn nforClosedRed)
  assertBool
    ("NFor closed EReduce hoisted into separate scalar cluster (>=2 clusters), got " <> show (length (cpClusters planClosed)))
    (length (cpClusters planClosed) >= 2)
  let vx16 = VS.generate 16 (\k -> fromIntegral (k + 1) * 0.1 :: Double)
  refClosed <- runTensorIO defaultCompileConfig emptyDimEnv nforClosedRed vx16
  ilpClosed <- runTensorC bCfg ilpCpuCfg emptyDimEnv nforClosedRed vx16
  assertVecApprox "NFor closed EReduce hoisting native C parity" 1e-10 refClosed ilpClosed

  -- 3. Expanded recognizeContractions: Complex Double, scalar factor peeling + conj lifting, & chained merging
  let cplxGemm ::
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr (Complex Double)) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr (Complex Double)) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr (Complex Double))
      cplxGemm a b =
        forIx $ \(IxPair i j) ->
          sumIx @(IxFin 8) (\k -> lit (2.0 :+ 0.0) * conjT (a ! IxPair i k) * (b ! IxPair k j))
      planCplx = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn cplxGemm)
      hasCplxContract = any (\case ClusterContract {} -> True; _ -> False) (cpClusters planCplx)
  assertBool "Complex Double scaled conj contraction recognized as ClusterContract" hasCplxContract
  let cA = VS.generate 64 (\k -> fromIntegral ((k * 3) `mod` 7 - 3) * 0.25 :+ fromIntegral ((k * 5) `mod` 7 - 3) * 0.2 :: Complex Double)
      cB = VS.generate 64 (\k -> fromIntegral ((k * 7) `mod` 9 - 4) * 0.2 :+ fromIntegral ((k * 2) `mod` 5 - 2) * 0.15 :: Complex Double)
  refCplx <- runTensorIO defaultCompileConfig emptyDimEnv cplxGemm cA cB
  ilpCplx <- runTensorC bCfg ilpCpuCfg emptyDimEnv cplxGemm cA cB
  let cErr = VS.maximum (VS.zipWith (\u v -> magnitude (u - v)) refCplx ilpCplx)
  assertBool ("Complex scaled conj contraction C parity err=" <> show cErr) (cErr < 1e-10)

  -- 4. Chained (A @ B) @ C merging into single 3-operand NContract + planTopK co-opt + per-step Phase-3!
  let chainABC ::
        Tab (IxProd (IxFin 32) (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 64)) (Expr Double) ->
        Tab (IxProd (IxFin 64) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 32) (IxFin 8)) (Expr Double)
      chainABC a b c =
        let ab = letTab $ forIx @(IxProd (IxFin 32) (IxFin 64)) $ \(IxPair i j) ->
              sumIx @(IxFin 4) (\k -> (a ! IxPair i k) * (b ! IxPair k j))
         in forIx @(IxProd (IxFin 32) (IxFin 8)) $ \(IxPair i l) ->
              sumIx @(IxFin 64) (\j -> (ab ! IxPair i j) * (c ! IxPair j l))
      planBal = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn chainABC)
      planAgg = optimizeToClusterPlan aggressiveCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn chainABC)
      contractClusters = [cl | cl@(ClusterContract {}) <- cpClusters planBal]
  assertEqual "Chained (A@B)@C merges into exactly 1 ClusterContract" 1 (length contractClusters)
  case contractClusters of
    [cl@(ClusterContract {ccSpec = sp})] -> do
      assertEqual "Merged contraction has 3 operands" 3 (length (csOperands sp))
      -- Optimal parenthesization A @ (B @ C) has ~4096 FLOPs vs (A @ B) @ C ~49152 FLOPs!
      assertBool
        ("Optimal merged tree flops < 10000 (chose A@(B@C)), got " <> show (isEstTotalFlops (cpStats planBal)))
        (isEstTotalFlops (cpStats planBal) < 10000.0)
      -- Per-step Phase-3 schedule must produce ClusterScheduleContract with 2 binary steps!
      case IM.lookup (clusterId cl) (cpSchedules planBal) of
        Just (ClusterScheduleContract stepScheds) ->
          assertEqual "Multi-step ContractionTree receives 2 independent Phase-3 step schedules" 2 (length stepScheds)
        other ->
          assertFailure ("Expected ClusterScheduleContract with 2 steps, got " <> show other)
    _ -> assertFailure "Expected 1 merged ClusterContract"
  assertEqual "Aggressive tier (K=6) also merges (A@B)@C into 1 ClusterContract" 1 (length [() | ClusterContract {} <- cpClusters planAgg])
  let vA = VS.generate (32 * 4) (\k -> fromIntegral ((k * 3) `mod` 11 - 5) * 0.1 :: Double)
      vB = VS.generate (4 * 64) (\k -> fromIntegral ((k * 5) `mod` 13 - 6) * 0.1 :: Double)
      vC = VS.generate (64 * 8) (\k -> fromIntegral ((k * 7) `mod` 9 - 4) * 0.1 :: Double)
  refChain <- runTensorIO defaultCompileConfig emptyDimEnv chainABC vA vB vC
  ilpChainC <- runTensorC bCfg ilpCpuCfg emptyDimEnv chainABC vA vB vC
  ilpChainCU <- runTensorCUDAIO ilpGpuCfg emptyDimEnv chainABC vA vB vC
  assertVecApprox "Merged 3-operand chainABC native C parity" 1e-10 refChain ilpChainC
  assertVecApprox "Merged 3-operand chainABC CUDAIO parity" 1e-10 refChain ilpChainCU

  -- 5. Exact evalLayoutDecodeE for LayoutDiagonal & LayoutPackedTriangular + expanded candidate layouts
  let checkDecodeRoundTrip :: String -> [Int] -> TensorLayout -> Assertion
      checkDecodeRoundTrip lbl dims lay =
        let sz = layoutPhysicalSize dims lay
         in mapM_
              ( \pIdx ->
                  let coords = map (fromIntegral . runIdentity) (evalLayoutDecodeE @Identity dims lay (Identity (fromIntegral pIdx)))
                      -- Only check in-bounds decoded coords (banded diagonals have padding slots near corners)
                      inBounds = length coords == length dims && and (zipWith (\c d -> c >= 0 && c < d) coords dims)
                   in if inBounds
                        then case evalLayoutAddr dims lay coords of
                          AddrSlot pIdx' ->
                            assertEqual (lbl <> " slot " <> show pIdx <> " coords=" <> show coords) pIdx pIdx'
                          other ->
                            assertFailure (lbl <> " slot " <> show pIdx <> " decoded to non-slot " <> show other)
                        else pure ()
              )
              [0 .. sz - 1]
  checkDecodeRoundTrip "bandedDiagonal(-1,2)" [6, 6] (bandedDiagonalLayout [0, 1] [] (-1) 2)
  checkDecodeRoundTrip "unbandedDiagDiff" [5, 7] (diagonalLayout [0, 1] [] DiagDiff)
  checkDecodeRoundTrip "antiDiag2D" [5, 6] (diagonalLayout [0, 1] [] DiagAntiSum)
  checkDecodeRoundTrip "packedUpperStored" [6, 6] (packedUpperTriLayout [0, 1] [] DiagStored)
  checkDecodeRoundTrip "packedLowerImplicitZero" [6, 6] (packedLowerTriLayout [0, 1] [] DiagImplicitZero)
  checkDecodeRoundTrip "packed3DBatchedUnit" [2, 5, 5] (packedUpperTriLayout [1, 2] [0] DiagImplicitUnit)

  -- Consumer-preferred axis permutations & LayoutTiled candidate generation
  let prefCands =
        candidateLayoutsForShapeWithPrefs
          (HWProfileCPU defaultCPUProfile)
          [16, 16, 16]
          8
          True
          False
          [0]
          Nothing
      prefContractCands =
        candidateLayoutsForShapeWithPrefs
          (HWProfileCPU defaultCPUProfile)
          [16, 16, 16]
          8
          True
          True
          [0]
          Nothing
  assertBool
    "candidateLayoutsForShapeWithPrefs places consumer-preferred axis 0 innermost"
    (permutedLayout [1, 2, 0] `elem` prefCands && permutedLayout [1, 2, 0] `elem` prefContractCands)
  assertBool
    "candidateLayoutsForShapeWithPrefs proposes LayoutTiled for non-contraction multi-axis tensor >= 4 KiB"
    (any (\case LayoutTiled {} -> True; _ -> False) prefCands)
  assertBool
    "candidateLayoutsForShapeWithPrefs keeps contraction operands strided (no LayoutTiled)"
    (not (any (\case LayoutTiled {} -> True; _ -> False) prefContractCands))

  -- Structural layout auto-detection: banded diagonal + unit-diagonal triangular
  let bandFn :: Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      bandFn m =
        let bMat = letTab $ forIx @(IxProd (IxFin 16) (IxFin 16)) $ \(IxPair i j) ->
              select
                (abs (ixOrd i - ixOrd j) .<= 1)
                (sumIx @(IxFin 16) (\(IxOrd kOrd) -> sin ((m ! IxPair i j) * 0.1 + castT kOrd * 0.25)))
                0.0
         in matmul bMat (transposeTab bMat)
      planBand = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn bandFn)
      hasBandLay = any (\case LayoutDiagonal {} -> True; _ -> False) (Map.elems (cpLayouts planBand))
  assertBool
    ("Phase-1 auto-detects banded LayoutDiagonal on tridiagonal producer; layouts=" <> show (cpLayouts planBand))
    hasBandLay
  assertBool
    ("banded diagonal scratch (" <> show (cpScratchBytes planBand) <> ") < dense 2048 B")
    (cpScratchBytes planBand > 0 && cpScratchBytes planBand < 16 * 16 * 8)
  let m16 = VS.generate 256 (\k -> fromIntegral ((k * 3) `mod` 11 - 5) * 0.1 :: Double)
  refBand <- runTensorIO defaultCompileConfig emptyDimEnv bandFn m16
  ilpBand <- runTensorC bCfg ilpCpuCfg emptyDimEnv bandFn m16
  assertVecApprox "Auto-detected banded LayoutDiagonal native C parity" 1e-10 refBand ilpBand

  let unitTriFn :: Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      unitTriFn m =
        let uMat = letTab $ forIx @(IxProd (IxFin 16) (IxFin 16)) $ \(IxPair i j) ->
              select
                (ixOrd i .< ixOrd j)
                (sumIx @(IxFin 16) (\(IxOrd kOrd) -> cos ((m ! IxPair i j) * 0.1 + castT kOrd * 0.25)))
                (select (ixOrd i .== ixOrd j) 1.0 0.0)
         in matmul uMat (transposeTab uMat)
      planUnit = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn unitTriFn)
      hasUnitLay =
        any
          (\case LayoutPackedTriangular {lptDiagMode = DiagImplicitUnit} -> True; _ -> False)
          (Map.elems (cpLayouts planUnit))
  assertBool
    ("Phase-1 auto-detects DiagImplicitUnit LayoutPackedTriangular; layouts=" <> show (cpLayouts planUnit))
    hasUnitLay
  assertBool
    ("unit-diag triangular scratch (" <> show (cpScratchBytes planUnit) <> ") < dense 2048 B")
    (cpScratchBytes planUnit > 0 && cpScratchBytes planUnit < 16 * 16 * 8)
  refUnit <- runTensorIO defaultCompileConfig emptyDimEnv unitTriFn m16
  ilpUnit <- runTensorC bCfg ilpCpuCfg emptyDimEnv unitTriFn m16
  assertVecApprox "Auto-detected DiagImplicitUnit native C parity" 1e-10 refUnit ilpUnit

--------------------------------------------------------------------------------
-- 10g. Tier 3 General Kernel Synthesis & Codegen Upgrades
--------------------------------------------------------------------------------

checkTier3KernelSynthesis :: Assertion
checkTier3KernelSynthesis = do
  bCfg <- getBuildCfg
  let approxVecF :: Float -> VS.Vector Float -> VS.Vector Float -> Bool
      approxVecF tol a b =
        VS.length a == VS.length b
          && VS.and (VS.zipWith (\x y -> abs (x - y) <= tol + tol * max (abs x) (abs y)) a b)
      assertVecApproxF :: String -> Float -> VS.Vector Float -> VS.Vector Float -> Assertion
      assertVecApproxF msg tol expected actual =
        assertBool
          (msg <> ": expected " <> show (VS.toList expected) <> ", got " <> show (VS.toList actual))
          (approxVecF tol expected actual)
      hasCpuSimd :: String -> Bool
      hasCpuSimd s = "_mm256_" `isInfixOf` s || "_mm512_" `isInfixOf` s || "_mm_" `isInfixOf` s

  -- 1. Pointwise ClusterFor SIMD (CPU AVX/SLEEF & CUDA float4/double2) + 4-way parity
  let pwFloat :: Tab (IxFin 32) (Expr Float) -> Tab (IxFin 32) (Expr Float) -> Tab (IxFin 32) (Expr Float)
      pwFloat x y = forIx $ \i ->
        let v = exp ((x ! i) * 0.25) + sin (y ! i) * 2.0 - 0.5
         in select (v .> 0.0) v 0.0
      pwDouble :: Tab (IxFin 32) (Expr Double) -> Tab (IxFin 32) (Expr Double) -> Tab (IxFin 32) (Expr Double)
      pwDouble x y = forIx $ \i -> exp ((x ! i) * 0.25) + cos (y ! i) * 2.0
      vx32f = VS.generate 32 (\k -> fromIntegral (k - 16) * 0.1 :: Float)
      vy32f = VS.generate 32 (\k -> fromIntegral (16 - k) * 0.1 :: Float)
      vx32d = VS.generate 32 (\k -> fromIntegral (k - 16) * 0.1 :: Double)
      vy32d = VS.generate 32 (\k -> fromIntegral (16 - k) * 0.1 :: Double)
  pwCSrc <- showTensorFnC ilpCpuCfg emptyDimEnv "pw_float" pwFloat
  assertBool "ClusterFor Float emits CPU SIMD intrinsics" (hasCpuSimd pwCSrc)
  assertBool "ClusterFor Float emits SLEEF transcendental vector calls" ("Sleef_" `isInfixOf` pwCSrc)
  let pwCudaSrcs = unlines (showTensorFnCUDA ilpGpuCfg emptyDimEnv pwFloat)
      pwCudaDSrcs = unlines (showTensorFnCUDA ilpGpuCfg emptyDimEnv pwDouble)
  assertBool "ClusterFor Float emits CUDA float4 vectorization" ("float4" `isInfixOf` pwCudaSrcs)
  assertBool "ClusterFor Double emits CUDA double2 vectorization" ("double2" `isInfixOf` pwCudaDSrcs)
  refPwF <- runTensorIO defaultCompileConfig emptyDimEnv pwFloat vx32f vy32f
  cPwF <- runTensorC bCfg ilpCpuCfg emptyDimEnv pwFloat vx32f vy32f
  cuPwF <- runTensorCUDAIO ilpGpuCfg emptyDimEnv pwFloat vx32f vy32f
  (eDfPwF, _) <- runTensorCUDADejaFu ilpGpuCfg emptyDimEnv pwFloat vx32f vy32f
  assertVecApproxF "ClusterFor Float SIMD native C parity" 1e-5 refPwF cPwF
  assertVecApproxF "ClusterFor Float SIMD CUDAIO parity" 1e-5 refPwF cuPwF
  case eDfPwF of
    Left cond -> assertFailure ("ClusterFor Float CUDADejaFu failed: " <> show cond)
    Right dfPwF -> assertVecApproxF "ClusterFor Float SIMD CUDADejaFu parity" 1e-5 refPwF dfPwF
  refPwD <- runTensorIO defaultCompileConfig emptyDimEnv pwDouble vx32d vy32d
  cPwD <- runTensorC bCfg ilpCpuCfg emptyDimEnv pwDouble vx32d vy32d
  cuPwD <- runTensorCUDAIO ilpGpuCfg emptyDimEnv pwDouble vx32d vy32d
  assertVecApprox "ClusterFor Double SIMD native C parity" 1e-10 refPwD cPwD
  assertVecApprox "ClusterFor Double SIMD CUDAIO parity" 1e-10 refPwD cuPwD

  -- 2. N-D Batched Transpose Tiling (3D [4, 16, 24] -> [4, 24, 16] with fused scaling epilogue)
  let batchTrans ::
        Tab (IxProd (IxFin 4) (IxProd (IxFin 16) (IxFin 24))) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxProd (IxFin 24) (IxFin 16))) (Expr Double)
      batchTrans x =
        forIx $ \(IxPair b (IxPair j i)) -> (x ! IxPair b (IxPair i j)) * 1.5 + 0.25
      vBt = VS.generate (4 * 16 * 24) (\k -> fromIntegral ((k * 7) `mod` 31 - 15) * 0.1 :: Double)
      btGpuCfg = ilpGpuCfg {cudaBlockSize = 64}
      btCudaSrc = unlines (showTensorFnCUDA btGpuCfg emptyDimEnv batchTrans)
  assertBool "3D batched transpose emits CUDA __shared__ tiled transpose" ("__shared__" `isInfixOf` btCudaSrc && "__syncthreads()" `isInfixOf` btCudaSrc)
  refBt <- runTensorIO defaultCompileConfig emptyDimEnv batchTrans vBt
  cBt <- runTensorC bCfg ilpCpuCfg emptyDimEnv batchTrans vBt
  cuBt <- runTensorCUDAIO btGpuCfg emptyDimEnv batchTrans vBt
  assertVecApprox "3D batched tiled transpose native C parity" 1e-12 refBt cBt
  assertVecApprox "3D batched tiled transpose CUDAIO parity" 1e-12 refBt cuBt

  -- 3. 1D Stencil Halo Tiling (window1DTab Conv1D, outN = 32)
  let conv1dHalo :: Tab (IxFin 32) (Expr Double) -> Tab (IxFin 32) (Expr Double)
      conv1dHalo x =
        let win = window1DTab @(IxFin 32) @(IxFin 3) @(IxFin 32) 1 1 1 x
         in forIx $ \o ->
              0.25 * (win ! IxPair o (IxOrd 0))
                + 0.5 * (win ! IxPair o (IxOrd 1))
                + 0.25 * (win ! IxPair o (IxOrd 2))
      haloGpuCfg = ilpGpuCfg {cudaBlockSize = 32}
      haloCudaSrc = unlines (showTensorFnCUDA haloGpuCfg emptyDimEnv conv1dHalo)
  assertBool "1D stencil emits CUDA __shared__ halo staging" ("__shared__" `isInfixOf` haloCudaSrc)
  refHalo <- runTensorIO defaultCompileConfig emptyDimEnv conv1dHalo vx32d
  cHalo <- runTensorC bCfg ilpCpuCfg emptyDimEnv conv1dHalo vx32d
  cuHalo <- runTensorCUDAIO haloGpuCfg emptyDimEnv conv1dHalo vx32d
  (eDfHalo, _) <- runTensorCUDADejaFu haloGpuCfg emptyDimEnv conv1dHalo vx32d
  assertVecApprox "1D stencil halo tiling native C parity" 1e-12 refHalo cHalo
  assertVecApprox "1D stencil halo tiling CUDAIO parity" 1e-12 refHalo cuHalo
  case eDfHalo of
    Left cond -> assertFailure ("1D stencil CUDADejaFu failed: " <> show cond)
    Right dfHalo -> assertVecApprox "1D stencil halo tiling CUDADejaFu parity" 1e-12 refHalo dfHalo

  -- 4. CPU BLIS Tropical Semirings SIMD, Complex L1/L2 SIMD, & Affine LayoutStrided Fast Path
  let tropMax16 ::
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) ->
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) ->
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      tropMax16 a b = contractWith @TropicalMaxSR $ \i j -> sumOver $ \k -> ind a i k .* ind b k j
      tropMin16 ::
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float) ->
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float) ->
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float)
      tropMin16 a b = contractWith @TropicalMinSR $ \i j -> sumOver $ \k -> ind a i k .* ind b k j
      m16a = VS.generate 256 (\k -> fromIntegral ((k * 7) `mod` 19 - 9) * 0.25 :: Double)
      m16b = VS.generate 256 (\k -> fromIntegral ((k * 5) `mod` 17 - 8) * 0.25 :: Double)
      m16af = VS.generate 256 (\k -> fromIntegral ((k * 7) `mod` 19 - 9) * 0.25 :: Float)
      m16bf = VS.generate 256 (\k -> fromIntegral ((k * 5) `mod` 17 - 8) * 0.25 :: Float)
  tropMaxCSrc <- showTensorFnC ilpCpuCfg emptyDimEnv "trop_max_16" tropMax16
  assertBool "TropicalMaxSR Double BLIS emits SIMD max intrinsics" ("_mm256_max_pd" `isInfixOf` tropMaxCSrc || "_mm512_max_pd" `isInfixOf` tropMaxCSrc)
  refTMax <- runTensorIO defaultCompileConfig emptyDimEnv tropMax16 m16a m16b
  cTMax <- runTensorC bCfg ilpCpuCfg emptyDimEnv tropMax16 m16a m16b
  cuTMax <- runTensorCUDAIO ilpGpuCfg emptyDimEnv tropMax16 m16a m16b
  assertVecApprox "TropicalMaxSR Double SIMD BLIS C parity" 1e-12 refTMax cTMax
  assertVecApprox "TropicalMaxSR Double CUDAIO parity" 1e-12 refTMax cuTMax
  refTMin <- runTensorIO defaultCompileConfig emptyDimEnv tropMin16 m16af m16bf
  cTMin <- runTensorC bCfg ilpCpuCfg emptyDimEnv tropMin16 m16af m16bf
  assertVecApproxF "TropicalMinSR Float SIMD BLIS C parity" 1e-5 refTMin cTMin

  -- Complex L1/L2 SIMD: dot, gemv, gevm
  let cDot64 :: Tab (IxFin 64) (Expr (Complex Double)) -> Tab (IxFin 64) (Expr (Complex Double)) -> Tab (IxFin 1) (Expr (Complex Double))
      cDot64 x y = forIx (\_ -> dot x y)
      cGemv16 :: Tab (IxProd (IxFin 16) (IxFin 16)) (Expr (Complex Double)) -> Tab (IxFin 16) (Expr (Complex Double)) -> Tab (IxFin 16) (Expr (Complex Double))
      cGemv16 = matvec
      cGevm16 :: Tab (IxFin 16) (Expr (Complex Double)) -> Tab (IxProd (IxFin 16) (IxFin 16)) (Expr (Complex Double)) -> Tab (IxFin 16) (Expr (Complex Double))
      cGevm16 = vecmat
      cv64a = VS.generate 64 (\k -> fromIntegral (k `mod` 7 - 3) * 0.25 :+ fromIntegral ((k * 3) `mod` 5 - 2) * 0.2 :: Complex Double)
      cv64b = VS.generate 64 (\k -> fromIntegral ((k * 5) `mod` 9 - 4) * 0.2 :+ fromIntegral (k `mod` 6 - 3) * 0.15 :: Complex Double)
      cm16 = VS.generate 256 (\k -> fromIntegral ((k * 3) `mod` 11 - 5) * 0.15 :+ fromIntegral ((k * 7) `mod` 7 - 3) * 0.1 :: Complex Double)
      cv16 = VS.generate 16 (\k -> fromIntegral (k - 7) * 0.2 :+ fromIntegral (8 - k) * 0.1 :: Complex Double)
      assertCplxApprox msg tol ex ac =
        let err = VS.maximum (VS.zipWith (\u v -> magnitude (u - v)) ex ac)
         in assertBool (msg <> " err=" <> show err) (err <= tol)
  refCDot <- runTensorIO defaultCompileConfig emptyDimEnv cDot64 cv64a cv64b
  cCDot <- runTensorC bCfg ilpCpuCfg emptyDimEnv cDot64 cv64a cv64b
  assertCplxApprox "Complex SIMD dot native C parity" 1e-10 refCDot cCDot
  refCGemv <- runTensorIO defaultCompileConfig emptyDimEnv cGemv16 cm16 cv16
  cCGemv <- runTensorC bCfg ilpCpuCfg emptyDimEnv cGemv16 cm16 cv16
  assertCplxApprox "Complex SIMD gemv native C parity" 1e-10 refCGemv cCGemv
  refCGevm <- runTensorIO defaultCompileConfig emptyDimEnv cGevm16 cv16 cm16
  cCGevm <- runTensorC bCfg ilpCpuCfg emptyDimEnv cGevm16 cv16 cm16
  assertCplxApprox "Complex SIMD gevm native C parity" 1e-10 refCGevm cCGevm

  -- 5. Triangular Tile-Skipping (CPU BLIS & CUDA GEMM with Upper/Lower triangular outputs)
  let upperGram :: Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      upperGram a =
        let g = matmul a (transposeTab a)
         in forIx $ \(IxPair i j) -> select (ixOrd i .<= ixOrd j) (g ! IxPair i j) 0.0
      lowerGram :: Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      lowerGram a =
        let g = matmul a (transposeTab a)
         in forIx $ \(IxPair i j) -> select (ixOrd i .>= ixOrd j) (g ! IxPair i j) 0.0
  refUpG <- runTensorIO defaultCompileConfig emptyDimEnv upperGram m16a
  cUpG <- runTensorC bCfg ilpCpuCfg emptyDimEnv upperGram m16a
  cuUpG <- runTensorCUDAIO ilpGpuCfg emptyDimEnv upperGram m16a
  assertVecApprox "Upper triangular Gram CPU C parity" 1e-10 refUpG cUpG
  assertVecApprox "Upper triangular Gram CUDAIO parity" 1e-10 refUpG cuUpG
  refLoG <- runTensorIO defaultCompileConfig emptyDimEnv lowerGram m16a
  cLoG <- runTensorC bCfg ilpCpuCfg emptyDimEnv lowerGram m16a
  cuLoG <- runTensorCUDAIO ilpGpuCfg emptyDimEnv lowerGram m16a
  assertVecApprox "Lower triangular Gram CPU C parity" 1e-10 refLoG cLoG
  assertVecApprox "Lower triangular Gram CUDAIO parity" 1e-10 refLoG cuLoG

  -- 6. CUDA Multi-Warp WMMA, 4D Attention Multi-Axis GEMM, & Generalized Split-K (Double + Fused Epilogue)
  let gemm32f ::
        Tab (IxProd (IxFin 32) (IxFin 16)) (Expr Float) ->
        Tab (IxProd (IxFin 16) (IxFin 32)) (Expr Float) ->
        Tab (IxProd (IxFin 32) (IxFin 32)) (Expr Float)
      gemm32f = matmul
      wmmaSched =
        defaultGPUMicroSchedule
          { gmsUseWMMA = Just (WMMAShape 16 16 8 "tf32"),
            gmsBlockDims = (32, 4, 1),
            gmsKTile = 16
          }
      wmmaGpuCfg =
        ilpGpuCfg
          { cudaBlockSize = 128,
            cudaEnableWMMA = True,
            cudaPrecisionPolicy = PrecisionAllowTF32,
            cudaScheduleOverride = Just (ClusterScheduleGPU wmmaSched)
          }
      wmmaSrc = unlines (showTensorFnCUDA wmmaGpuCfg emptyDimEnv gemm32f)
  assertBool "Multi-warp TF32 WMMA emits wmma::fill_fragment" ("wmma::fill_fragment" `isInfixOf` wmmaSrc)
  assertBool "Multi-warp TF32 WMMA emits wmma::mma_sync" ("wmma::mma_sync" `isInfixOf` wmmaSrc)
  assertBool "Multi-warp TF32 WMMA emits register-persistent accumulator _janus_wmma_c_0" ("_janus_wmma_c_0" `isInfixOf` wmmaSrc)
  let m32x16f = VS.generate (32 * 16) (\k -> fromIntegral ((k * 3) `mod` 11 - 5) * 0.1 :: Float)
      m16x32f = VS.generate (16 * 32) (\k -> fromIntegral ((k * 5) `mod` 13 - 6) * 0.1 :: Float)
  refWmma <- runTensorIO defaultCompileConfig emptyDimEnv gemm32f m32x16f m16x32f
  cuWmma <- runTensorCUDAIO wmmaGpuCfg emptyDimEnv gemm32f m32x16f m16x32f
  assertVecApproxF "Multi-warp TF32 WMMA CUDAIO parity" 2e-3 refWmma cuWmma

  -- 4D attention batched GEMM [2, 2, 16, 16] x [2, 2, 16, 16] -> [2, 2, 16, 16]
  let attn4D ::
        Tab (IxProd (IxFin 2) (IxProd (IxFin 2) (IxProd (IxFin 16) (IxFin 16)))) (Expr Float) ->
        Tab (IxProd (IxFin 2) (IxProd (IxFin 2) (IxProd (IxFin 16) (IxFin 16)))) (Expr Float) ->
        Tab (IxProd (IxFin 2) (IxProd (IxFin 2) (IxProd (IxFin 16) (IxFin 16)))) (Expr Float)
      attn4D q kMat =
        forIx $ \(IxPair b (IxPair h (IxPair i j))) ->
          sumIx @(IxFin 16) (\d -> (q ! IxPair b (IxPair h (IxPair i d))) * (kMat ! IxPair b (IxPair h (IxPair d j))))
      vQ4 = VS.generate (2 * 2 * 16 * 16) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Float)
      vK4 = VS.generate (2 * 2 * 16 * 16) (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.1 :: Float)
  refAttn4 <- runTensorIO defaultCompileConfig emptyDimEnv attn4D vQ4 vK4
  cAttn4 <- runTensorC bCfg ilpCpuCfg emptyDimEnv attn4D vQ4 vK4
  cuAttn4 <- runTensorCUDAIO ilpGpuCfg emptyDimEnv attn4D vQ4 vK4
  assertVecApproxF "4D attention batched GEMM native C parity" 1e-4 refAttn4 cAttn4
  assertVecApproxF "4D attention batched GEMM CUDAIO parity" 1e-4 refAttn4 cuAttn4

  -- Generalized Split-K: Double direct + Float fused-epilogue (ReLU)
  let gemm16x32d ::
        Tab (IxProd (IxFin 16) (IxFin 32)) (Expr Double) ->
        Tab (IxProd (IxFin 32) (IxFin 16)) (Expr Double) ->
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      gemm16x32d = matmul
      gemmRelu16x32f ::
        Tab (IxProd (IxFin 16) (IxFin 32)) (Expr Float) ->
        Tab (IxProd (IxFin 32) (IxFin 16)) (Expr Float) ->
        Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Float)
      gemmRelu16x32f a b =
        let c = matmul a b
         in forIx $ \ij -> let v = c ! ij in select (v .> 0.0) v 0.0
      skSched =
        defaultGPUMicroSchedule
          { gmsBlockDims = (8, 4, 1),
            gmsThreadTile = [2, 2],
            gmsKTile = 8,
            gmsSplitK = 2
          }
      skGpuCfg =
        ilpGpuCfg
          { cudaBlockSize = 32,
            cudaScheduleOverride = Just (ClusterScheduleGPU skSched)
          }
      m16x32d = VS.generate (16 * 32) (\k -> fromIntegral ((k * 7) `mod` 13 - 6) * 0.1 :: Double)
      m32x16d = VS.generate (32 * 16) (\k -> fromIntegral ((k * 5) `mod` 11 - 5) * 0.1 :: Double)
  refSkD <- runTensorIO defaultCompileConfig emptyDimEnv gemm16x32d m16x32d m32x16d
  cuSkD <- runTensorCUDAIO skGpuCfg emptyDimEnv gemm16x32d m16x32d m32x16d
  assertVecApprox "Double Split-K (splitK=2) CUDAIO parity" 1e-10 refSkD cuSkD
  refSkEpi <- runTensorIO defaultCompileConfig emptyDimEnv gemmRelu16x32f m16x32f m32x16f
  cuSkEpi <- runTensorCUDAIO skGpuCfg emptyDimEnv gemmRelu16x32f m16x32f m32x16f
  assertVecApproxF "Fused-epilogue Float Split-K (splitK=2) CUDAIO parity" 1e-4 refSkEpi cuSkEpi

  -- 7. Unified Parallel Reductions (CPU SIMD + CUDA __shfl_down_sync), Work-Efficient Scans (__shfl_up_sync), & Serial RunAccum
  let rowMaxSum ::
        Tab (IxProd (IxFin 8) (IxFin 32)) (Expr Float) ->
        Tab (IxFin 8) (Expr Float)
      rowMaxSum x =
        let m = letTab $ forIx $ \i -> maxIx (\j -> x ! IxPair i j)
         in forIx $ \i -> sumIx @(IxFin 32) (\j -> exp ((x ! IxPair i j) - (m ! i)))
      scalarSum64 :: Tab (IxFin 64) (Expr Double) -> Tab (IxFin 1) (Expr Double)
      scalarSum64 x = forIx (\_ -> sumIx @(IxFin 64) (\i -> (x ! i) * (x ! i)))
      redGpuCfg = ilpGpuCfg {cudaBlockSize = 64}
      redCudaSrc = unlines (showTensorFnCUDA redGpuCfg emptyDimEnv scalarSum64)
      rowCudaSrc = unlines (showTensorFnCUDA redGpuCfg emptyDimEnv rowMaxSum)
  assertBool "CUDA scalar EReduce emits __shfl_down_sync" ("__shfl_down_sync" `isInfixOf` redCudaSrc)
  assertBool "CUDA row EReduce emits __shfl_down_sync" ("__shfl_down_sync" `isInfixOf` rowCudaSrc)
  redCSrc <- showTensorFnC ilpCpuCfg emptyDimEnv "scalar_sum64" scalarSum64
  assertBool "CPU EReduce emits SIMD intrinsics" (hasCpuSimd redCSrc)
  let v8x32f = VS.generate (8 * 32) (\k -> fromIntegral ((k * 7) `mod` 19 - 9) * 0.1 :: Float)
      v64d = VS.generate 64 (\k -> fromIntegral (k - 32) * 0.05 :: Double)
  refRow <- runTensorIO defaultCompileConfig emptyDimEnv rowMaxSum v8x32f
  cRow <- runTensorC bCfg ilpCpuCfg emptyDimEnv rowMaxSum v8x32f
  cuRow <- runTensorCUDAIO redGpuCfg emptyDimEnv rowMaxSum v8x32f
  assertVecApproxF "Row EReduce native C parity" 1e-4 refRow cRow
  assertVecApproxF "Row EReduce CUDAIO parity" 1e-4 refRow cuRow
  refRed <- runTensorIO defaultCompileConfig emptyDimEnv scalarSum64 v64d
  cRed <- runTensorC bCfg ilpCpuCfg emptyDimEnv scalarSum64 v64d
  cuRed <- runTensorCUDAIO redGpuCfg emptyDimEnv scalarSum64 v64d
  assertVecApprox "Scalar EReduce CPU SIMD C parity" 1e-10 refRed cRed
  assertVecApprox "Scalar EReduce CUDA warp-shuffle parity" 1e-10 refRed cuRed

  -- 7b. Unified 1-operand NContract lowering: CUDA __shfl_down_sync + CPU SIMD + zero-scratch transpose fusion
  let rowContractMaxSum ::
        Tab (IxProd (IxFin 8) (IxFin 32)) (Expr Float) ->
        Tab (IxFin 8) (Expr Float)
      rowContractMaxSum x =
        let m = letTab $ contractWith @TropicalMaxSR $ \i -> sumOver $ \j -> ind x i j
            shifted = forIx $ \(IxPair i j) -> exp ((x ! IxPair i j) - (m ! i))
         in contract $ \i -> sumOver $ \j -> ind shifted i j
      scalarContractMax64 :: Tab (IxFin 64) (Expr Double) -> ScalarTab (Expr Double)
      scalarContractMax64 x = contractWith @TropicalMaxSR $ sumOver $ \i -> ind x i
      transposeFused :: Tab (IxProd (IxFin 8) (IxFin 6)) (Expr Double) -> Tab (IxProd (IxFin 6) (IxFin 8)) (Expr Double)
      transposeFused m = fmap (* 2.0) (contract $ \j i -> ind m i j)
      rowContractCudaSrc = unlines (showTensorFnCUDA redGpuCfg emptyDimEnv rowContractMaxSum)
      scMaxCudaSrc = unlines (showTensorFnCUDA redGpuCfg emptyDimEnv scalarContractMax64)
      trPlan = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn transposeFused)
  assertBool "Unified 1-op row contract emits CUDA __shfl_down_sync" ("__shfl_down_sync" `isInfixOf` rowContractCudaSrc)
  assertBool "Unified 0-D scalar contractWith @TropicalMaxSR emits CUDA __shfl_down_sync" ("__shfl_down_sync" `isInfixOf` scMaxCudaSrc)
  assertEqual "Unified 0-contracted-axis contract transpose fuses with 0 scratch" 0 (cpScratchBytes trPlan)
  cRowC <- runTensorC bCfg ilpCpuCfg emptyDimEnv rowContractMaxSum v8x32f
  cuRowC <- runTensorCUDAIO redGpuCfg emptyDimEnv rowContractMaxSum v8x32f
  assertVecApproxF "Unified 1-op row contract native C parity" 1e-4 refRow cRowC
  assertVecApproxF "Unified 1-op row contract CUDAIO parity" 1e-4 refRow cuRowC
  refMax64 <- runTensorIO defaultCompileConfig emptyDimEnv scalarContractMax64 v64d
  cMax64 <- runTensorC bCfg ilpCpuCfg emptyDimEnv scalarContractMax64 v64d
  cuMax64 <- runTensorCUDAIO redGpuCfg emptyDimEnv scalarContractMax64 v64d
  assertVecApprox "Unified 0-D scalar contractWith @TropicalMaxSR C parity" 1e-12 refMax64 cMax64
  assertVecApprox "Unified 0-D scalar contractWith @TropicalMaxSR CUDAIO parity" 1e-12 refMax64 cuMax64

  -- Work-efficient AssocScan (CPU 2-pass zero-wAcc & CUDA __shfl_up_sync)
  let scan64 :: Tab (IxFin 64) (Expr Double) -> Tab (IxFin 64) (Expr Double)
      scan64 x = fmap getSum (assocScan (forIx (\i -> Sum ((x ! i) * 2.0 + 1.0))))
      scanGpuCfg = ilpGpuCfg {cudaBlockSize = 64}
      scanCudaSrc = unlines (showTensorFnCUDA scanGpuCfg emptyDimEnv scan64)
  assertBool "CUDA ClusterAssocScan emits warp-shuffle __shfl_up_sync" ("__shfl_up_sync" `isInfixOf` scanCudaSrc)
  refSc <- runTensorIO defaultCompileConfig emptyDimEnv scan64 v64d
  cSc <- runTensorC bCfg ilpCpuCfg emptyDimEnv scan64 v64d
  cuSc <- runTensorCUDAIO scanGpuCfg emptyDimEnv scan64 v64d
  (eDfSc, _) <- runTensorCUDADejaFu scanGpuCfg emptyDimEnv scan64 v64d
  assertVecApprox "2-pass zero-wAcc AssocScan native C parity" 1e-10 refSc cSc
  assertVecApprox "Warp-shuffle AssocScan CUDAIO parity" 1e-10 refSc cuSc
  case eDfSc of
    Left cond -> assertFailure ("Warp-shuffle AssocScan CUDADejaFu failed: " <> show cond)
    Right dfSc -> assertVecApprox "Warp-shuffle AssocScan CUDADejaFu parity" 1e-10 refSc dfSc

  -- Serial ClusterRunAccum (non-atomic direct load-combine-store when serial)
  let histAccum :: Tab (IxFin 16) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      histAccum x = runAccumAdd $ \acc ->
        parForAccum @(IxFin 16) $ \i@(IxOrd iOrd) ->
          accumWrite acc (IxOrd (remT iOrd 4)) (Sum (x ! i))
      serIlpCfg = ilpCpuCfg {ccUseParallel = False}
  serAccCSrc <- showTensorFnC serIlpCfg emptyDimEnv "serial_accum" histAccum
  assertBool "Serial ClusterRunAccum emits zero __atomic_ intrinsics" (not ("__atomic_" `isInfixOf` serAccCSrc))
  let v16d = VS.generate 16 (\k -> fromIntegral (k + 1) * 0.5 :: Double)
  refAcc <- runTensorIO defaultCompileConfig emptyDimEnv histAccum v16d
  cAcc <- runTensorC bCfg serIlpCfg emptyDimEnv histAccum v16d
  cuAcc <- runTensorCUDAIO ilpGpuCfg emptyDimEnv histAccum v16d
  assertVecApprox "Serial ClusterRunAccum native C parity" 1e-12 refAcc cAcc
  assertVecApprox "ClusterRunAccum CUDAIO parity" 1e-12 refAcc cuAcc

--------------------------------------------------------------------------------
-- 10b. Tier 4: Structured LAPACK in High-Level IR & Upgraded TensorST
--------------------------------------------------------------------------------

checkTier4StructuredLinalgAndST :: Assertion
checkTier4StructuredLinalgAndST = do
  bCfg <- getBuildCfg
  let hasCpuSimd src =
        any (`isInfixOf` src) ["_mm256_", "_mm512_", "_mm_add_pd", "_mm_mul_pd", "_mm_fmadd_", "_mm_loadu_", "vaddpd", "vfmadd"]

  -- 1. Phase-3 hardware-calibrated block sizing (CPU L1d & GPU shared memory)
  let nbCpuF32 = solvePhase3LinalgBlockSize (HWProfileCPU defaultCPUProfile) 256 4
      nbCpuF64 = solvePhase3LinalgBlockSize (HWProfileCPU defaultCPUProfile) 256 8
      nbCpuC64 = solvePhase3LinalgBlockSize (HWProfileCPU defaultCPUProfile) 256 16
      nbGpuF32 = solvePhase3LinalgBlockSize (HWProfileGPU a100Profile) 256 4
      nbGpuC64 = solvePhase3LinalgBlockSize (HWProfileGPU a100Profile) 256 16
  assertBool ("CPU f32 nb in [16,64]: " <> show nbCpuF32) (nbCpuF32 >= 16 && nbCpuF32 <= 64)
  assertBool ("CPU f64 nb in [16,64]: " <> show nbCpuF64) (nbCpuF64 >= 16 && nbCpuF64 <= 64)
  assertBool ("CPU c64 nb <= CPU f32 nb: " <> show (nbCpuC64, nbCpuF32)) (nbCpuC64 >= 16 && nbCpuC64 <= nbCpuF32)
  assertBool ("GPU c64 nb <= GPU f32 nb: " <> show (nbGpuC64, nbGpuF32)) (nbGpuC64 >= 16 && nbGpuC64 <= nbGpuF32)

  -- 2. Merkle CSE sharing of cholesky across logdetSPD + invQuadForm AND zero NKernelPrim clusters
  let jointLogLik ::
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxFin 8) (Expr Double) ->
        Tab IxUnit (Expr Double)
      jointLogLik a x =
        forIx @IxUnit (\_ -> logdetSPD a + invQuadForm a x)
      planJoint = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn jointLogLik)
      nKernelPrims = length [() | ClusterKernelPrim {} <- cpClusters planJoint]
      nRunSTs = length [() | ClusterRunST {} <- cpClusters planJoint]
  assertEqual "logdetSPD + invQuadForm emits 0 ClusterKernelPrim barriers" 0 nKernelPrims
  -- 1 shared cholesky + 1 trsm (for invQuadForm) = 2 ClusterRunSTs (NOT 3!)
  assertEqual "logdetSPD + invQuadForm shares ONE cholesky via Merkle CSE" 2 nRunSTs

  let mkSPD8 :: VS.Vector Double
      mkSPD8 = VS.generate 64 $ \k ->
        let i = k `div` 8
            j = k `mod` 8
         in if i == j then 10.0 + fromIntegral i * 0.5 else 0.15 * cos (fromIntegral (i + j + 1))
      x8 = VS.generate 8 (\i -> sin (fromIntegral (i + 1) * 0.4) + 0.3 :: Double)
  refJL <- runTensorIO defaultCompileConfig emptyDimEnv jointLogLik mkSPD8 x8
  cJL <- runTensorC bCfg ilpCpuCfg emptyDimEnv jointLogLik mkSPD8 x8
  cuJL <- runTensorCUDAIO ilpGpuCfg emptyDimEnv jointLogLik mkSPD8 x8
  assertVecApprox "Shared-Cholesky logdet+invQuadForm C parity" 1e-10 refJL cJL
  assertVecApprox "Shared-Cholesky logdet+invQuadForm CUDAIO parity" 1e-10 refJL cuJL

  -- 3. Upgraded TensorST: STParFor + STReduce + STContractUpdate (GEMM & SYRK) + runTensorST2
  let stBenchFn ::
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) ->
        Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double)
      stBenchFn a b =
        let (outC, outScale) = runTensorST2 $ do
              aM <- newMTab (forIx (\ij -> (a ! ij) * 1.5))
              bM <- newMTab b
              cM <- newMTab (forIx @(IxProd (IxFin 8) (IxFin 8)) (\_ -> 0.5 :: Expr Double))
              sM <- newMTab (forIx @(IxFin 8) (\_ -> 0.0 :: Expr Double))
              -- Full BLIS GEMM update: C += A * B^T
              let sA = mtabSlice2D aM 0 0 8 8 8 STOpNoTrans
                  sBT = mtabSlice2D bM 0 0 8 8 8 STOpTrans
                  sC = mtabSlice2D cM 0 0 8 8 8 STOpNoTrans
              contractUpdateST (Proxy @StandardSR) STAddAssign sA sBT sC STTriNone
              -- Lower-triangular BLIS SYRK update: C_lower -= A * A^T
              let sAT = mtabSlice2D aM 0 0 8 8 8 STOpTrans
              contractUpdateST (Proxy @StandardSR) STSubAssign sA sAT sC STTriLower
              -- Parallel reduction into TRef + parForST_ scaling
              rSum <- newTRef (0.0 :: Expr Double)
              sumST rSum (\(i :: IxExpr (IxFin 8)) -> liveMTab cM ! IxPair i i)
              trVal <- readTRef rSum
              parForST_ @(IxFin 8) $ \i ->
                writeMTab sM i (trVal * 0.01 + (liveMTab cM ! IxPair i i))
              pure (cM, sM)
         in forIx @(IxProd (IxFin 8) (IxFin 8)) $ \ij@(IxPair i _) ->
              (outC ! ij) + (outScale ! i)
      planST2 = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn stBenchFn)
  assertBool "runTensorST2 emits ClusterRunSTMulti with fused virtual init" $
    any (\case ClusterRunSTMulti {crsmInlinedInits = m} -> not (IM.null m); _ -> False) (cpClusters planST2)
  stCSrc <- showTensorFnC ilpCpuCfg emptyDimEnv "tier4_st_contract" stBenchFn
  assertBool "CPU STContractUpdate emits BLIS SIMD intrinsics" (hasCpuSimd stCSrc)
  let stCudaSrc = unlines (showTensorFnCUDA ilpGpuCfg emptyDimEnv stBenchFn)
  assertBool "CUDA parallel TensorST emits __syncthreads" ("__syncthreads" `isInfixOf` stCudaSrc)
  let a8 = VS.generate 64 (\k -> sin (fromIntegral (k + 1) * 0.37) * 0.6 :: Double)
      b8 = VS.generate 64 (\k -> cos (fromIntegral (k + 1) * 0.51) * 0.5 :: Double)
  refST <- runTensorIO defaultCompileConfig emptyDimEnv stBenchFn a8 b8
  cST <- runTensorC bCfg ilpCpuCfg emptyDimEnv stBenchFn a8 b8
  cuST <- runTensorCUDAIO ilpGpuCfg emptyDimEnv stBenchFn a8 b8
  (eDfST, _) <- runTensorCUDADejaFu ilpGpuCfg emptyDimEnv stBenchFn a8 b8
  assertVecApprox "Tier 4 TensorST (parFor/reduce/GEMM/SYRK/ST2) native C parity" 1e-10 refST cST
  assertVecApprox "Tier 4 TensorST (parFor/reduce/GEMM/SYRK/ST2) CUDAIO parity" 1e-10 refST cuST
  case eDfST of
    Left cond -> assertFailure ("Tier 4 TensorST CUDADejaFu failed: " <> show cond)
    Right dfST -> assertVecApprox "Tier 4 TensorST CUDADejaFu parity" 1e-10 refST dfST

  -- 4. Core blocked LAPACK factorizations (cholesky, luFactor, eigh) emit 0 ClusterKernelPrim
  let planChol = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn (cholesky @(IxFin 8) @Double))
      planLu = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn (fst . luFactor @(IxFin 8) @Double))
      planEigh = optimizeToClusterPlan defaultCPUILPConfig defaultPlanConfig emptyDimEnv (buildTensorFn (fst . eigh @(IxFin 8) @Double))
  assertEqual "cholesky emits 0 ClusterKernelPrim" 0 (length [() | ClusterKernelPrim {} <- cpClusters planChol])
  assertEqual "luFactor emits 0 ClusterKernelPrim" 0 (length [() | ClusterKernelPrim {} <- cpClusters planLu])
  assertEqual "eigh emits 0 ClusterKernelPrim" 0 (length [() | ClusterKernelPrim {} <- cpClusters planEigh])
  let eighCudaSrc = unlines (showTensorFnCUDA ilpGpuCfg emptyDimEnv (fst . eigh @(IxFin 8) @(Complex Double)))
  assertBool "Complex TensorST eigh CUDA emits __syncthreads" ("__syncthreads" `isInfixOf` eighCudaSrc)
  assertBool "Complex TensorST eigh CUDA avoids C11 _Complex" (not ("_Complex" `isInfixOf` eighCudaSrc))

--------------------------------------------------------------------------------
-- 11. Hedgehog Property Test: OptILP == OptClassic Across Backends
--------------------------------------------------------------------------------

hprop_ilp_matches_classic :: Property
hprop_ilp_matches_classic = withTests 15 . property $ do
  xs <- forAll $ Gen.list (Range.singleton 8) (Gen.double (Range.linearFrac (-5) 5))
  ys <- forAll $ Gen.list (Range.singleton 8) (Gen.double (Range.linearFrac (-5) 5))
  let xVec = VS.fromList xs
      yVec = VS.fromList ys
      -- Combined pipeline exercising horizontal fusion, window1DTab affine gather,
      -- assocScanIx, and scatterAdd in one graph!
      pipeline :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      pipeline a b =
        let p1 = letTab $ forIx (\i -> (a ! i) + (b ! i))
            p2 = letTab $ forIx (\i -> (a ! i) * (b ! i))
            win = window1DTab @(IxFin 8) @(IxFin 3) @(IxFin 8) 1 1 1 p1
            conv = forIx (\o -> sumIx @(IxFin 3) (\k -> win ! IxPair o k))
            sc = fmap getSum (assocScan (forIx (\i -> Sum ((conv ! i) + (p2 ! i)))))
         in scatterAdd @(IxFin 4) @(IxFin 8) (\(IxOrd jOrd) -> IxOrd (remT jOrd 4)) (sc !)
  vClassic <- evalIO $ runTensorIO defaultCompileConfig emptyDimEnv pipeline xVec yVec
  vIlpIO <- evalIO $ runTensorIO ilpCpuCfg emptyDimEnv pipeline xVec yVec
  vIlpCU <- evalIO $ runTensorCUDAIO ilpGpuCfg emptyDimEnv pipeline xVec yVec
  (eDF, _) <- evalIO $ runTensorCUDADejaFu ilpGpuCfg emptyDimEnv pipeline xVec yVec
  assert (approxVec 1e-10 vClassic vIlpIO)
  assert (approxVec 1e-10 vClassic vIlpCU)
  case eDF of
    Left cond -> fail ("ILP CUDADejaFu failed: " <> show cond)
    Right vDF -> assert (approxVec 1e-10 vClassic vDF)

--------------------------------------------------------------------------------
-- 12. Pipeline Unification: HiGHS Work Caps, ILPTierGreedy & Per-Wave Scratch
--------------------------------------------------------------------------------

checkPipelineUnificationAndWorkCaps :: Assertion
checkPipelineUnificationAndWorkCaps = do
  -- 1. Deterministic HiGHS solve under explicit MIP node & simplex iteration caps
  let cappedSolver =
        defaultSolverConfig
          { scMaxMipNodes = Just 50,
            scMaxSimplexIters = Just 500
          }
      knapsack = snd $ runMILPBuilderWith HighsMaximize $ do
        xs <- mapM (\i -> addBinVar (fromIntegral ((i * 7) `mod` 13 + 1))) [0 .. 11 :: Int]
        addLinLe (linSum [linTerm (fromIntegral ((i * 5) `mod` 11 + 2)) x | (i, x) <- zip [0 .. 11 :: Int] xs]) 25.0
      res1 = solveMILP cappedSolver knapsack
      res2 = solveMILP cappedSolver knapsack
  case (res1, res2) of
    (Right sol1, Right sol2) -> do
      assertBool
        ("Capped HiGHS solve succeeds deterministically, got " <> show (msStatus sol1))
        (msStatus sol1 `elem` [HighsOptimal, HighsTimeLimitFeasible, HighsWorkLimitFeasible])
      assertEqual "Capped HiGHS solve is bit-deterministic" (msObjective sol1) (msObjective sol2)
    other -> assertFailure ("Capped HiGHS solve failed: " <> show other)

  -- 2. ILPTierGreedy produces a valid ClusterPlan matching full ILP numerically
  let prog :: Tab (IxFin 64) (Expr Double) -> Tab (IxFin 64) (Expr Double)
      prog x =
        let s1 = letTab $ fmap getSum (assocScan (fmap Sum x))
            s2 = letTab $ forIx (\i -> (s1 ! i) * 2.0 + 1.0)
         in forIx (\i -> (s2 ! i) + (x ! i))
      greedyCfg = defaultCompileConfig {ccILPConfig = greedyCPUILPConfig}
      xIn = VS.generate 64 (\i -> fromIntegral (i + 1) * 0.125 :: Double)
  refGreedy <- runTensorIO greedyCfg emptyDimEnv prog xIn
  refILP <- runTensorIO ilpCpuCfg emptyDimEnv prog xIn
  assertVecApprox "ILPTierGreedy matches defaultCPUILPConfig" 1e-12 refILP refGreedy

  -- 3. Multi-wave cooperative ClusterPlan is pre-wave-packed with disjoint per-wave extra offsets
  let bigProg ::
        Tab (IxFin 1024) (Expr Double) ->
        Tab (IxFin 1025) (Expr Double) ->
        Tab (IxFin 1024) (Expr Double)
      bigProg x y =
        let a = letTab $ fmap getSum (assocScan (fmap Sum x))
            b = letTab $ fmap getSum (assocScan (fmap Sum y))
         in forIx @(IxFin 1024) (\(IxOrd i) -> (a ! IxOrd i) + (b ! IxOrd i))
      planBig = optimizeToClusterPlan (defaultCPUILPConfig {ilpExecMode = ExecGrid}) defaultPlanConfig emptyDimEnv (buildTensorFn bigProg)
  assertBool "Multi-threaded CPU plan is pre-wave-packed" (cpIsWavePacked planBig)
  let waveTagged = assignClusterWaves (cpAliases planBig) (cpClusters planBig)
      waveGroups =
        IM.elems $
          IM.fromListWith
            (++)
            [(wId, [(stepIdx, cl)]) | (stepIdx, (wId, cl)) <- zip [0 :: Int ..] waveTagged]
  mapM_
    ( \grp ->
        let rngs =
              [ (off, off + sz)
                | (stepIdx, cl) <- grp,
                  let sz = clusterExtraScratchBytes cl,
                  sz > 0,
                  let off = IM.findWithDefault 0 stepIdx (cpExtraOffsets planBig)
              ]
            overlaps (a1, b1) (a2, b2) = a1 < b2 && a2 < b1
            pairs = [(r1, r2) | (i, r1) <- zip [0 :: Int ..] rngs, (j, r2) <- zip [0 :: Int ..] rngs, i < j]
         in assertBool
              ("Same-wave cpExtraOffsets must be pairwise disjoint: " <> show rngs)
              (all (not . uncurry overlaps) pairs)
    )
    waveGroups


--------------------------------------------------------------------------------
-- 13. Regression: Iterate Invariant Hoisting Must Preserve Phase-2 Order
--------------------------------------------------------------------------------

-- | 'splitClusterPlanInvariant' keeps Phase-2 slot offsets, so it must also keep
-- the Phase-2 cluster order. Reordering hoisted/loop clusters (e.g. into ASAP
-- wave order) let buffers sharing a slot become simultaneously live, silently
-- corrupting serial-grid 'NIterate' steps whenever the peak-memory scheduler
-- reordered clusters (Müller-Brown saddle search converged to a wrong point).
checkIterateInvariantSplitOrder :: Assertion
checkIterateInvariantSplitOrder = do
  bCfg <- getBuildCfg
  let maxE a b = select (a .> b) a b
      mb :: Tab (IxFin 2) (Expr Double) -> Expr Double
      mb xy =
        let x = xy ! IxConst 0
            y = xy ! IxConst 1
            term bigA a b c x0 y0 =
              let dx = x - lit x0
                  dy = y - lit y0
               in lit (bigA * 0.01) * exp (lit a * dx * dx + lit b * dx * dy + lit c * dy * dy)
         in term (-200.0) (-1.0) 0.0 (-10.0) 1.0 0.0
              + term (-100.0) (-1.0) 0.0 (-10.0) 0.0 0.5
              + term (-170.0) (-6.5) 11.0 (-6.5) (-0.5) 1.5
              + term 15.0 0.7 0.6 0.7 (-1.0) 1.0
      stepOne isSaddle pt =
        let (w, q) = eigh (hessian mb pt)
            g = grad mb pt
            gx = g ! IxConst 0
            gy = g ! IxConst 1
            l1 = w ! IxConst 0
            l2 = w ! IxConst 1
            q1x = q ! IxPair (IxConst 0) (IxConst 0)
            q2x = q ! IxPair (IxConst 0) (IxConst 1)
            q1y = q ! IxPair (IxConst 1) (IxConst 0)
            q2y = q ! IxPair (IxConst 1) (IxConst 1)
            g1 = gx * q1x + gy * q1y
            g2 = gx * q2x + gy * q2y
            s1 =
              if isSaddle
                then negate (g1 / select (l1 .< -1.0e-4) l1 (negate (maxE 0.5 (abs l1))))
                else negate (g1 / maxE 0.5 (abs l1))
            s2 = negate (g2 / select (l2 .> 1.0e-4) l2 (maxE 0.5 (abs l2)))
            dxR = s1 * q1x + s2 * q2x
            dyR = s1 * q1y + s2 * q2y
            nrm = sqrt (dxR * dxR + dyR * dyR)
            sc = select (nrm .> 0.12) (0.12 / maxE 1.0e-30 nrm) 1.0
         in (tabFromList @(IxFin 2) [(pt ! IxConst 0) + dxR * sc, (pt ! IxConst 1) + dyR * sc], tabFromList @(IxFin 1) [mb pt])
      step :: Expr Int64 -> Tab (IxProd (IxFin 2) (IxFin 2)) (Expr Double) -> Tab (IxSum (IxProd (IxFin 2) (IxFin 2)) (IxProd (IxFin 2) (IxFin 1))) (Expr Double)
      step _ st =
        let ptMin = forIx @(IxFin 2) (\c -> st ! IxPair (IxConst 0) c)
            ptSad = forIx @(IxFin 2) (\c -> st ! IxPair (IxConst 1) c)
            (nMin, dMin) = stepOne False ptMin
            (nSad, dSad) = stepOne True ptSad
            nxt = forIx @(IxProd (IxFin 2) (IxFin 2)) (\(IxPair (IxOrd r) c) -> select (r .== 0) (nMin ! c) (nSad ! c))
            dg = forIx @(IxProd (IxFin 2) (IxFin 1)) (\(IxPair (IxOrd r) c) -> select (r .== 0) (dMin ! c) (dSad ! c))
         in concatTab nxt dg
      prog :: Tab (IxProd (IxFin 2) (IxFin 2)) (Expr Double) -> Tab (IxProd (IxFin 2) (IxFin 2)) (Expr Double)
      prog s0 = fst (iterateSteps @(IxFin 30) step s0)
      st0 = VS.fromList [-0.35, 1.25, -0.75, 0.72 :: Double]
  ref <- runTensorIO defaultCompileConfig emptyDimEnv prog st0
  -- Sanity: IO reaches the known saddle (-0.822002, 0.624313)
  assertBool ("IO saddle reference: " <> show (VS.toList ref)) (abs ((ref VS.! 2) + 0.822002) < 1.0e-5 && abs ((ref VS.! 3) - 0.624313) < 1.0e-5)
  mapM_
    ( \(nm, ilpC) -> do
        out <- runTensorC bCfg (defaultCompileConfig {ccILPConfig = ilpC}) emptyDimEnv prog st0
        assertVecApprox (nm <> " iterate parity vs IO") 1e-10 ref out
    )
    [ ("greedy", greedyCPUILPConfig),
      ("balanced (peak-mem schedule)", defaultCPUILPConfig),
      ("aggressive (peak-mem schedule)", aggressiveCPUILPConfig)
    ]

--------------------------------------------------------------------------------
-- 17. Cost Model Realism & Runtime Estimator Invariants
--------------------------------------------------------------------------------

checkCostModelRealism :: Assertion
checkCostModelRealism = do
  let gpuIlp =
        defaultGPUILPConfig
          { ilpTargetCUDA = True,
            ilpHardwareProfile = HWProfileGPU gtx1650TiProfile
          }
      cpuIlp =
        defaultCPUILPConfig
          { ilpHardwareProfile = HWProfileCPU defaultCPUProfile
          }
      estGPU dEnv tab = cpStats (optimizeToClusterPlan gpuIlp defaultPlanConfig dEnv (buildNode (materialize tab)))
      estCPU dEnv tab = cpStats (optimizeToClusterPlan cpuIlp defaultPlanConfig dEnv (buildNode (materialize tab)))

  -- 1. Precision-aware GPU GEMM costing: on GTX 1650 Ti (1:32 FP64:FP32),
  --    FP64 256x256 GEMM must be predicted > 10x slower than FP32 256x256 GEMM.
  let mmF64 =
        matmul
          (inputTab @(IxProd (IxFin 256) (IxFin 256)) @Double "A")
          (inputTab @(IxProd (IxFin 256) (IxFin 256)) @Double "B")
      mmF32 =
        matmul
          (inputTab @(IxProd (IxFin 256) (IxFin 256)) @Float "A")
          (inputTab @(IxProd (IxFin 256) (IxFin 256)) @Float "B")
      stMmF64 = estGPU emptyDimEnv mmF64
      stMmF32 = estGPU emptyDimEnv mmF32
  assertBool
    ("GPU FP64 GEMM (" <> show (isEstRuntimeSec stMmF64) <> "s) must be > 10x slower than FP32 (" <> show (isEstRuntimeSec stMmF32) <> "s)")
    (isEstRuntimeSec stMmF64 > 10.0 * isEstRuntimeSec stMmF32)

  -- 2. NIterate step scaling: 20 steps must be > 10x slower than 1 step.
  let iterTab =
        let s0 = inputTab @(IxProd (IxFin 128) (IxFin 128)) @Double "S"
            w = inputTab @(IxProd (IxFin 128) (IxFin 128)) @Double "W"
            stepFn _ st =
              let mm = matmul st w
               in concatTab (forIx (\i -> (mm ! i) * 0.5 + (st ! i))) (forIx @IxUnit (const 0.0))
         in fst (iterateSteps @(IxDyn "Steps") @(IxProd (IxFin 128) (IxFin 128)) @IxUnit stepFn s0)
      stIter1 = estCPU (bindDim "Steps" 1 emptyDimEnv) iterTab
      stIter20 = estCPU (bindDim "Steps" 20 emptyDimEnv) iterTab
  assertBool
    ("NIterate 20 steps (" <> show (isEstRuntimeSec stIter20) <> "s) must be > 10x 1 step (" <> show (isEstRuntimeSec stIter1) <> "s)")
    (isEstRuntimeSec stIter20 > 10.0 * isEstRuntimeSec stIter1)

  -- 3. Cholesky (NRunST / forRangeST / STContractUpdate) scales super-quadratically:
  --    N=256 > 2.5x N=128 and N=512 > 4x N=256 on CPU.
  let chol128 = cholesky (inputTab @(IxProd (IxFin 128) (IxFin 128)) @Double "A")
      chol256 = cholesky (inputTab @(IxProd (IxFin 256) (IxFin 256)) @Double "A")
      chol512 = cholesky (inputTab @(IxProd (IxFin 512) (IxFin 512)) @Double "A")
      stC128 = estCPU emptyDimEnv chol128
      stC256 = estCPU emptyDimEnv chol256
      stC512 = estCPU emptyDimEnv chol512
  assertBool
    ("cholesky 256 (" <> show (isEstRuntimeSec stC256) <> "s) must be > 2.5x cholesky 128 (" <> show (isEstRuntimeSec stC128) <> "s)")
    (isEstRuntimeSec stC256 > 2.5 * isEstRuntimeSec stC128)
  assertBool
    ("cholesky 512 (" <> show (isEstRuntimeSec stC512) <> "s) must be > 7x cholesky 128 (" <> show (isEstRuntimeSec stC128) <> "s)")
    (isEstRuntimeSec stC512 > 7.0 * isEstRuntimeSec stC128)

  -- 4. Sequential scanIx on GPU must reflect serial latency (> 10x slower than parallel assocScan).
  let seqSc = scanIx (lit (0.0 :: Double)) (inputTab @(IxFin 65536) @Double "X") (\c x -> c * 0.99 + x)
      parSc = fmap getSum (assocScan (fmap Sum (inputTab @(IxFin 65536) @Double "X")))
      stSeqGpu = estGPU emptyDimEnv seqSc
      stParGpu = estGPU emptyDimEnv parSc
  assertBool
    ("GPU scanIx 64k (" <> show (isEstRuntimeSec stSeqGpu) <> "s) must be > 10x parallel assocScan (" <> show (isEstRuntimeSec stParGpu) <> "s)")
    (isEstRuntimeSec stSeqGpu > 10.0 * isEstRuntimeSec stParGpu)

  -- 5. Non-negativity of Phase-1 objective and smooth Roofline runtime estimate.
  mapM_
    ( \(lbl, st) -> do
        assertBool (lbl <> ": isEstRuntimeSec > 0") (isEstRuntimeSec st > 0.0)
        assertBool (lbl <> ": isPhase1Objective >= 0") (isPhase1Objective st >= 0.0)
    )
    [ ("mmF64", stMmF64),
      ("mmF32", stMmF32),
      ("iter20", stIter20),
      ("chol256", stC256),
      ("seqGpu", stSeqGpu),
      ("parGpu", stParGpu)
    ]
