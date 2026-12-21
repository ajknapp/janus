{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Hedgehog property tests for Tensor DSL clustering, Phase-1 ILP/greedy
-- fusion, virtual fusion, post-cluster rewrites, DejaFu concurrency parity,
-- and C compilation parity.
module Test.Janus.Tensor.OptProps.Clustering
  ( hprop_phase1_greedy_and_ilp_sound,
    hprop_optimize_cluster_plan_all_tiers,
    hprop_virtual_fusion_contractions_sound,
    hprop_post_cluster_rewrites_sound,
    hprop_dejafu_concurrency_parity,
    hprop_large_shape_cooperative_grid_parity,
    hprop_c_compilation_parity,
    hprop_phase6_compile_and_lowering_regressions,
  )
where

import Control.Lens ((&), (.~))
import Control.Monad (forM_)
import Data.Functor.Identity (Identity (..))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector.Storable as VS
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Backend.C.Hardware (HardwareProfile (..), MathPrecisionPolicy (..), defaultCPUProfile)
import Janus.Tensor.Compile
  ( (:&:) (..),
    buildTensorFn,
    compileTensorPtrs,
    planFnScratchBytesWith,
    runTensorC,
    runTensorCWithTree,
    runTensorDejaFu,
    runTensorIO,
    runTensorMultiC,
    runTensorMultiIO,
    showTensorFnC,
  )
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    clusterId,
    cseClusterForBindings,
    pruneDeadClusterManifests,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPExecMode (..),
    aggressiveCPUILPConfig,
    defaultCPUILPConfig,
    defaultGPUILPConfig,
    defaultMemoryFirstILPConfig,
    fastCPUILPConfig,
    greedyCPUILPConfig,
    greedyGPUILPConfig,
    optimizeMultiNodeILP,
    optimizeNodeILP,
  )
import Janus.Tensor.Compile.ILP.Cost (cpuILPCostModel)
import Janus.Tensor.Compile.Schedule (ScratchPolicy (..))
import Janus.Tensor.Contract (fromContractSpec, recognizeContractions)
import Janus.Tensor.Contract.Hypergraph (ContractionTree)
import Janus.Tensor.Contract.Plan (PlanCandidate (..), PlanConfig (..), defaultPlanConfig, planTopK)
import Janus.Tensor.Compile.ILP.Phase1
  ( ILPPhase1Config (..),
    Phase1Solution (..),
    extractFusionGraphMulti,
    solvePhase1Fusion,
    solvePhase1Greedy,
  )
import Janus.Tensor.Compile.ILP.Solver (defaultSolverConfig)
import Janus.Tensor.Compile.Verified (emptyDigestAliases)
import Janus.Tensor.DSL (IxExpr (..), concatTab, forIx, inputTab, letTab, sumIx, (!))
import Janus.Tensor.Foil
  ( S (VoidS),
    emptyScope,
    nameOf,
    sinkName,
    unsafeFreshBinderIn,
    withFresh,
    withOpenedScope,
  )
import Janus.Tensor.IR
  ( Expr,
    RawIx (..),
    RawNode (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    SomeRawNode (..),
    Tab,
    buildNode,
    materialize,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkFor,
    mkIndex,
    mkInput,
    mkLit,
    mkOrd,
    mkReadMTab,
    mkRunST,
    sinkClosedNode,
  )
import Janus.Tensor.Index (IxFin, IxKind (..), IxProd, emptyDimEnv, six)
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    bindHostInput,
    defaultCompileConfig,
    emptyHostInputs,
    evalMultiTensorIO,
    evalTensorC,
    evalTensorDejaFu,
    evalTensorIO,
    prepareNodeCPU,
    prepareNodeCPUWithTree,
    preparedScratchBytes,
  )
import Janus.Tensor.Lower.CPU.Core (PreparedNode (..))
import Janus.Tensor.Lower.GridSync
  ( GridMemRegion (..),
    GridStageAccess (..),
    scheduleGridWaves,
    scheduleGridWavesWithMinWaves,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
    evalMultiTensorCUDAIO,
    evalTensorCUDADejaFu,
    evalTensorCUDAIO,
  )
import System.Environment (lookupEnv)
import Test.Janus.Tensor.OptProps.Gen
import Test.Janus.Tensor.OptProps.RefEval
import Test.Janus.Tensor.OptProps.Verify

getBuildCfg :: IO CBuildConfig
getBuildCfg = do
  mtmp <- lookupEnv "TMPDIR"
  let dir = maybe "_cache" id mtmp
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

--------------------------------------------------------------------------------
-- 1. Phase-1 Fusion Graph Extraction & Greedy / ILP Solving
--------------------------------------------------------------------------------

hprop_phase1_greedy_and_ilp_sound :: Property
hprop_phase1_greedy_and_ilp_sound = withTests 80 . property $ do
  dag1 <- forAll (genDag1DSpec 2 6)
  let roots = compileDag1DMulti dag1
      p1Cfg =
        ILPPhase1Config
          { p1CostModel = cpuILPCostModel,
            p1HardwareProfile = HWProfileCPU defaultCPUProfile,
            p1SolverConfig = defaultSolverConfig,
            p1EnableHorizontal = True,
            p1EnableDiagonal = True,
            p1EnableLayoutOpt = True,
            p1EnableTriangleCuts = True,
            p1ContractTopK = 3,
            p1MaxClusterSize = 16,
            p1MaxHorizDegree = 16,
            p1TargetCUDA = False,
            p1UseParallel = True,
            p1SyncPenalty = 2.5e-6
          }
      fg = extractFusionGraphMulti p1Cfg defaultPlanConfig emptyDimEnv roots
  solG <- either (\e -> annotate e >> failure) pure (solvePhase1Greedy p1Cfg fg)
  solI1 <- either (\e -> annotate e >> failure) pure (solvePhase1Fusion p1Cfg fg)
  solI2 <- either (\e -> annotate e >> failure) pure (solvePhase1Fusion p1Cfg fg)
  -- Deterministic Phase-1 ILP cluster count & objective
  length (p1Clusters solI1) === length (p1Clusters solI2)
  assert (abs (p1Objective solI1 - p1Objective solI2) <= 1e-9)
  -- Unique cluster IDs & prune/cse sanity
  let idsG = map clusterId (p1Clusters solG)
      idsI = map clusterId (p1Clusters solI1)
  IS.size (IS.fromList idsG) === length idsG
  IS.size (IS.fromList idsI) === length idsI
  let pruned = map cseClusterForBindings (pruneDeadClusterManifests emptyDigestAliases Set.empty (p1Clusters solI1))
  assert (length pruned <= length (p1Clusters solI1))

--------------------------------------------------------------------------------
-- 2. Full Pipeline Across All Optimization Tiers & Exec Modes (Single + Multi)
--------------------------------------------------------------------------------

hprop_optimize_cluster_plan_all_tiers :: Property
hprop_optimize_cluster_plan_all_tiers = withTests 80 . property $ do
  dag1 <- forAll (genDag1DSpec 2 6)
  hIn <- forAllHostInputs1D
  let rawSingle = compileDag1DSpec dag1
      rawMulti = compileDag1DMulti dag1
      cpuConfigs =
        [ ("greedy-grid", greedyCPUILPConfig {ilpExecMode = ExecGrid}),
          ("greedy-mk", greedyCPUILPConfig {ilpExecMode = ExecMultiKernel}),
          ("fast-grid", fastCPUILPConfig {ilpExecMode = ExecGrid}),
          ("balanced-grid", defaultCPUILPConfig {ilpExecMode = ExecGrid}),
          ("balanced-mk", defaultCPUILPConfig {ilpExecMode = ExecMultiKernel}),
          ("aggressive-grid", aggressiveCPUILPConfig {ilpExecMode = ExecGrid}),
          ("memfirst", defaultMemoryFirstILPConfig)
        ]
      gpuConfigs =
        [ ("gpu-greedy", greedyGPUILPConfig),
          ("gpu-balanced-mk", defaultGPUILPConfig {ilpExecMode = ExecMultiKernel}),
          ("gpu-balanced-grid", defaultGPUILPConfig {ilpExecMode = ExecGrid})
        ]
  refSingle <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn rawSingle)
  refMulti <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn rawMulti)

  -- Single-output structural verification + CPU IO parity
  forM_ cpuConfigs $ \(lbl, ilpC) -> do
    cp <- either (\e -> annotate (lbl <> ": " <> e) >> failure) pure (optimizeNodeILP ilpC defaultPlanConfig emptyDimEnv rawSingle)
    either (\e -> annotate (lbl <> " verifyClusterPlan: " <> e) >> failure) pure (verifyClusterPlan cp)
    let cCfg = defaultCompileConfig {ccILPConfig = ilpC, ccParallelThreshold = 1}
    got <- evalIO $ evalTensorIO cCfg emptyDimEnv hIn (rawNodeToTab rawSingle)
    annotate (lbl <> " mismatch")
    assert (approxVecD 1e-9 refSingle got)

  -- GPU plan verification + CUDAIO parity
  forM_ gpuConfigs $ \(lbl, ilpC) -> do
    cp <- either (\e -> annotate (lbl <> ": " <> e) >> failure) pure (optimizeNodeILP ilpC defaultPlanConfig emptyDimEnv rawSingle)
    either (\e -> annotate (lbl <> " verifyClusterPlan: " <> e) >> failure) pure (verifyClusterPlan cp)
    let cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaILPConfig = ilpC}
    got <- evalIO $ evalTensorCUDAIO cuCfg emptyDimEnv hIn (rawNodeToTab rawSingle)
    annotate (lbl <> " CUDAIO mismatch")
    assert (approxVecD 1e-9 refSingle got)

  -- Multi-output verification + CPU IO + CUDA IO parity
  cpMulti <- either (\e -> annotate ("multi: " <> e) >> failure) pure (optimizeMultiNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv rawMulti)
  either (\e -> annotate ("multi verifyClusterPlan: " <> e) >> failure) pure (verifyClusterPlan cpMulti)
  gotMultiCPU <- evalIO $ evalMultiTensorIO (defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}) emptyDimEnv hIn rawMulti
  gotMultiCUDA <- evalIO $ evalMultiTensorCUDAIO (defaultCUDACompileConfig {cudaBlockSize = 8, cudaILPConfig = defaultGPUILPConfig}) emptyDimEnv hIn rawMulti
  length gotMultiCPU === length refMulti
  length gotMultiCUDA === length refMulti
  forM_ (zip3 refMulti gotMultiCPU gotMultiCUDA) $ \(rV, cV, gV) -> do
    assert (approxSomeHostOutput 1e-9 rV cV)
    assert (approxSomeHostOutput 1e-9 rV gV)

--------------------------------------------------------------------------------
-- 3. 2D Virtual Fusion, Contractions, Layouts & Row-Local Chains
--------------------------------------------------------------------------------

hprop_virtual_fusion_contractions_sound :: Property
hprop_virtual_fusion_contractions_sound = withTests 80 . property $ do
  dag2 <- forAll (genDag2DSpec 2 6)
  hIn <- forAllHostInputs2D
  let raw = compileDag2DSpec dag2
  refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
  forM_ [greedyCPUILPConfig, defaultCPUILPConfig, aggressiveCPUILPConfig] $ \ilpC -> do
    cp <- either (\e -> annotate e >> failure) pure (optimizeNodeILP ilpC defaultPlanConfig emptyDimEnv raw)
    either (\e -> annotate ("2D verifyClusterPlan: " <> e) >> failure) pure (verifyClusterPlan cp)
    let cCfg = defaultCompileConfig {ccILPConfig = ilpC, ccParallelThreshold = 1}
    got <- evalIO $ evalTensorIO cCfg emptyDimEnv hIn (rawNodeToTab raw)
    assert (approxVecD 1e-9 refOut got)
  let cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaTileDim = 2, cudaILPConfig = defaultGPUILPConfig}
  cpG <- either (\e -> annotate e >> failure) pure (optimizeNodeILP defaultGPUILPConfig defaultPlanConfig emptyDimEnv raw)
  either (\e -> annotate ("2D GPU verifyClusterPlan: " <> e) >> failure) pure (verifyClusterPlan cpG)
  gotCU <- evalIO $ evalTensorCUDAIO cuCfg emptyDimEnv hIn (rawNodeToTab raw)
  assert (approxVecD 1e-9 refOut gotCU)

--------------------------------------------------------------------------------
-- 4. Targeted Post-Cluster Rewrites (Root Slices, AssocScan Unpack, ST Handoff)
--------------------------------------------------------------------------------

hprop_post_cluster_rewrites_sound :: Property
hprop_post_cluster_rewrites_sound = withTests 80 . property $ do
  hIn <- forAllHostInputs1D
  scaleA <- forAll (Gen.element [0.5, 1.5, -1.0 :: Double])
  scaleB <- forAll (Gen.element [0.25, -0.5, 2.0 :: Double])
  shareSTProducer <- forAll Gen.bool
  useMultiOut <- forAll Gen.bool
  let sh8 = six @(IxFin 8)
      in0 = inputTab @(IxFin 8) @Double "x0"
      in1 = inputTab @(IxFin 8) @Double "x1"

      -- (A) Disjoint root slice pack (`concatTab` of two produced sub-tensors)
      part1 = letTab $ forIx @(IxFin 8) (\i -> (in0 ! i) * fromRational (toRational scaleA) + sumIx @(IxFin 8) (\j -> (in1 ! j) * 0.1))
      part2 = letTab $ forIx @(IxFin 8) (\i -> (in1 ! i) * fromRational (toRational scaleB) - (in0 ! i))
      sliceTab :: Tab (IxSum (IxFin 8) (IxFin 8)) (Expr Double)
      sliceTab = concatTab part1 part2
      sliceRaw = buildNode (materialize sliceTab)

      -- (B) AssocScan -> [8, 2] unpack ClusterFor (Phase-1 unified AssocScan unpack fusion)
      scanRaw :: RawNode VoidS (IxFin 8) Double
      scanRaw = mkAssocScan (reifyMonoidChoice MonSum) sh8 (mkInput "x0" sh8)
      sh82 = six @(IxProd (IxFin 8) (IxFin 2))
      unpackRaw :: RawNode VoidS (IxProd (IxFin 8) (IxFin 2)) Double
      unpackRaw =
        withFresh emptyScope $ \b0 _ ->
          mkFor sh82 b0 $
            let r = RIxFst (RIxVar (nameOf b0) sh82)
                c = mkOrd (RIxSnd (RIxVar (nameOf b0) sh82))
                sv = mkIndex (sinkClosedNode scanRaw) r
             in mkBinOp BAdd sv (mkBinOp BMul (mkCast c) (mkLit scaleA))

      -- (C) Producer -> NRunST handoff (positive when single-consumer, negative when shared!)
      prodN =
        withFresh emptyScope $ \b0 _ ->
          mkFor sh8 b0 (mkBinOp BAdd (mkBinOp BMul (mkIndex (mkInput "x0" sh8) (RIxVar (nameOf b0) sh8)) (mkLit scaleA)) (mkLit (0.5 :: Double)))
      stN =
        withOpenedScope emptyScope $ \scST ->
          let (mt0, scST1) = unsafeFreshBinderIn scST
              loopStmt =
                withFresh scST1 $ \b0 _ ->
                  let mt0' = sinkName mt0
                      ix0 = RIxVar (nameOf b0) sh8
                   in STFor sh8 b0 [STWriteMTab mt0' sh8 ix0 (mkBinOp BAdd (mkReadMTab mt0' sh8 ix0) (mkLit scaleB))]
           in mkRunST sh8 (STProgram [STNewMTab mt0 sh8 (sinkClosedNode prodN), loopStmt] mt0)
      handoffRaw =
        if shareSTProducer
          then
            withFresh emptyScope $ \b0 _ ->
              mkFor sh8 b0 (mkBinOp BAdd (mkIndex (sinkClosedNode stN) (RIxVar (nameOf b0) sh8)) (mkIndex (sinkClosedNode prodN) (RIxVar (nameOf b0) sh8)))
          else stN

  let cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaILPConfig = defaultGPUILPConfig}
      cpuCfg = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}

  -- Check (A)
  refA <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn sliceRaw)
  cpA <- either (\e -> annotate e >> failure) pure (optimizeNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv sliceRaw)
  either (\e -> annotate ("slice verify: " <> e) >> failure) pure (verifyClusterPlan cpA)
  gotACPU <- evalIO $ evalTensorIO cpuCfg emptyDimEnv hIn (rawNodeToTab sliceRaw)
  gotACU <- evalIO $ evalTensorCUDAIO cuCfg emptyDimEnv hIn (rawNodeToTab sliceRaw)
  assert (approxVecD 1e-10 refA gotACPU)
  assert (approxVecD 1e-10 refA gotACU)

  -- Check (B)
  refB <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn unpackRaw)
  cpB <- either (\e -> annotate e >> failure) pure (optimizeNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv unpackRaw)
  either (\e -> annotate ("unpack verify: " <> e) >> failure) pure (verifyClusterPlan cpB)
  gotBCPU <- evalIO $ evalTensorIO cpuCfg emptyDimEnv hIn (rawNodeToTab unpackRaw)
  gotBCU <- evalIO $ evalTensorCUDAIO cuCfg emptyDimEnv hIn (rawNodeToTab unpackRaw)
  assert (approxVecD 1e-10 refB gotBCPU)
  assert (approxVecD 1e-10 refB gotBCU)

  -- Check (C) single or multi-output
  if useMultiOut
    then do
      let roots = [SomeRawNode stN, SomeRawNode prodN]
      refsC <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn roots)
      cpC <- either (\e -> annotate e >> failure) pure (optimizeMultiNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv roots)
      either (\e -> annotate ("handoff multi verify: " <> e) >> failure) pure (verifyClusterPlan cpC)
      gotCCPU <- evalIO $ evalMultiTensorIO cpuCfg emptyDimEnv hIn roots
      gotCCU <- evalIO $ evalMultiTensorCUDAIO cuCfg emptyDimEnv hIn roots
      forM_ (zip3 refsC gotCCPU gotCCU) $ \(rV, cV, gV) -> do
        assert (approxSomeHostOutput 1e-10 rV cV)
        assert (approxSomeHostOutput 1e-10 rV gV)
    else do
      refC <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn handoffRaw)
      cpC <- either (\e -> annotate e >> failure) pure (optimizeNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv handoffRaw)
      either (\e -> annotate ("handoff verify: " <> e) >> failure) pure (verifyClusterPlan cpC)
      gotCCPU <- evalIO $ evalTensorIO cpuCfg emptyDimEnv hIn (rawNodeToTab handoffRaw)
      gotCCU <- evalIO $ evalTensorCUDAIO cuCfg emptyDimEnv hIn (rawNodeToTab handoffRaw)
      assert (approxVecD 1e-10 refC gotCCPU)
      assert (approxVecD 1e-10 refC gotCCU)

--------------------------------------------------------------------------------
-- 5. Parallel Concurrency Parity (`evalTensorDejaFu` & `evalTensorCUDADejaFu`)
--------------------------------------------------------------------------------

hprop_dejafu_concurrency_parity :: Property
hprop_dejafu_concurrency_parity = withTests 40 . property $ do
  use2D <- forAll Gen.bool
  if use2D
    then do
      dag2 <- forAll (genDag2DSpec 2 4)
      hIn <- forAllHostInputs2D
      let raw = compileDag2DSpec dag2
          cpuCfg = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig, ccParallelThreshold = 1, ccUseParallel = True}
          cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaTileDim = 2, cudaILPConfig = defaultGPUILPConfig}
      refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
      (eCPU, _) <- evalIO $ evalTensorDejaFu cpuCfg 4 emptyDimEnv hIn (rawNodeToTab raw)
      (eGPU, _) <- evalIO $ evalTensorCUDADejaFu cuCfg emptyDimEnv hIn (rawNodeToTab raw)
      gotCPU <- either (\c -> annotate ("CPU DejaFu failed: " <> show c) >> failure) pure eCPU
      gotGPU <- either (\c -> annotate ("CUDA DejaFu failed: " <> show c) >> failure) pure eGPU
      assert (approxVecD 1e-9 refOut gotCPU)
      assert (approxVecD 1e-9 refOut gotGPU)
    else do
      dag1 <- forAll (genDag1DSpec 2 4)
      hIn <- forAllHostInputs1D
      let raw = compileDag1DSpec dag1
          cpuCfg = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig, ccParallelThreshold = 1, ccUseParallel = True}
          cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaILPConfig = defaultGPUILPConfig}
      refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
      (eCPU, _) <- evalIO $ evalTensorDejaFu cpuCfg 4 emptyDimEnv hIn (rawNodeToTab raw)
      (eGPU, _) <- evalIO $ evalTensorCUDADejaFu cuCfg emptyDimEnv hIn (rawNodeToTab raw)
      gotCPU <- either (\c -> annotate ("CPU DejaFu failed: " <> show c) >> failure) pure eCPU
      gotGPU <- either (\c -> annotate ("CUDA DejaFu failed: " <> show c) >> failure) pure eGPU
      assert (approxVecD 1e-9 refOut gotCPU)
      assert (approxVecD 1e-9 refOut gotGPU)

--------------------------------------------------------------------------------
-- 6. Small-Count Compiled C (`evalTensorC`) Parity on Randomized DAGs
--------------------------------------------------------------------------------

hprop_c_compilation_parity :: Property
hprop_c_compilation_parity = withTests 10 . property $ do
  use2D <- forAll Gen.bool
  useAggressive <- forAll Gen.bool
  let ilpC = if useAggressive then aggressiveCPUILPConfig else defaultCPUILPConfig
      cpuCfg = defaultCompileConfig {ccILPConfig = ilpC, ccParallelThreshold = 1, ccUseParallel = True}
  bCfg <- evalIO getBuildCfg
  if use2D
    then do
      dag2 <- forAll (genDag2DSpec 2 4)
      hIn <- forAllHostInputs2D
      let raw = compileDag2DSpec dag2
      refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
      gotC <- evalIO $ evalTensorC bCfg cpuCfg emptyDimEnv hIn (rawNodeToTab raw)
      assert (approxVecD 1e-9 refOut gotC)
    else do
      dag1 <- forAll (genDag1DSpec 2 4)
      hIn <- forAllHostInputs1D
      let raw = compileDag1DSpec dag1
      refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
      gotC <- evalIO $ evalTensorC bCfg cpuCfg emptyDimEnv hIn (rawNodeToTab raw)
      assert (approxVecD 1e-9 refOut gotC)

--------------------------------------------------------------------------------
-- 7. Large-Shape Cooperative Grid & Multi-Block Reduction / Wavefront Parity
--------------------------------------------------------------------------------

hprop_large_shape_cooperative_grid_parity :: Property
hprop_large_shape_cooperative_grid_parity = withTests 30 . property $ do
  alpha <- forAll (Gen.element [0.25, 0.5, -0.5, 1.25 :: Double])
  beta <- forAll (Gen.element [0.125, -0.25, 0.75 :: Double])
  useBig1024 <- forAll Gen.bool
  seed <- forAll (Gen.int (Range.linear 1 100))
  if useBig1024
    then do
      -- Triggers planNeedsMultiThreadGrid (n >= 1024) + cpIsWavePacked == True!
      let sh1024 = six @(IxFin 1024)
          in0 = mkInput "x0" sh1024
          in1 = mkInput "x1" sh1024
          sA = mkAssocScan (reifyMonoidChoice MonSum) sh1024 in0
          sB = mkAssocScan (reifyMonoidChoice MonMax) sh1024 in1
          raw =
            withFresh emptyScope $ \b0 _ ->
              mkFor sh1024 b0 $
                mkBinOp
                  BAdd
                  (mkBinOp BMul (mkLit alpha) (mkIndex (sinkClosedNode sA) (RIxVar (nameOf b0) sh1024)))
                  (mkBinOp BMul (mkLit beta) (mkIndex (sinkClosedNode sB) (RIxVar (nameOf b0) sh1024)))
          v0 = VS.generate 1024 (\k -> fromIntegral (((k + seed) `mod` 9) - 4) * 0.125 :: Double)
          v1 = VS.generate 1024 (\k -> fromIntegral (((k * 3 + seed) `mod` 7) - 3) * 0.25 :: Double)
          hIn = bindHostInput @(IxFin 1024) "x0" v0 (bindHostInput @(IxFin 1024) "x1" v1 emptyHostInputs)
          ilpGrid = defaultCPUILPConfig {ilpExecMode = ExecGrid}
      cp <- either (\e -> annotate e >> failure) pure (optimizeNodeILP ilpGrid defaultPlanConfig emptyDimEnv raw)
      either (\e -> annotate ("1024 grid verify: " <> e) >> failure) pure (verifyClusterPlan cp)
      refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
      gotCPU <- evalIO $ evalTensorIO (defaultCompileConfig {ccILPConfig = ilpGrid}) emptyDimEnv hIn (rawNodeToTab raw)
      gotCUDA <- evalIO $ evalTensorCUDAIO (defaultCUDACompileConfig {cudaBlockSize = 32, cudaILPConfig = defaultGPUILPConfig {ilpExecMode = ExecGrid}}) emptyDimEnv hIn (rawNodeToTab raw)
      assert (approxVecD 1e-8 refOut gotCPU)
      assert (approxVecD 1e-8 refOut gotCUDA)
    else do
      -- Multi-block reductions & scans on IxFin 64 across CPU DejaFu & CUDA DejaFu
      let in0 = inputTab @(IxFin 64) @Double "x0"
          in1 = inputTab @(IxFin 64) @Double "x1"
          rSum = sumIx @(IxFin 64) (\i -> (in0 ! i) * fromRational (toRational alpha))
          rSq = sumIx @(IxFin 64) (\i -> (in1 ! i) * (in1 ! i) * fromRational (toRational beta))
          tab :: Tab (IxFin 64) (Expr Double)
          tab =
            let p1 = letTab $ forIx @(IxFin 64) (\i -> (in0 ! i) + rSum * 0.01)
                p2 = letTab $ forIx @(IxFin 64) (\i -> (in1 ! i) - rSq * 0.01)
             in forIx @(IxFin 64) (\i -> (p1 ! i) + (p2 ! i))
          raw = buildNode (materialize tab)
          v0 = VS.generate 64 (\k -> fromIntegral (((k + seed) `mod` 11) - 5) * 0.25 :: Double)
          v1 = VS.generate 64 (\k -> fromIntegral (((k * 5 + seed) `mod` 9) - 4) * 0.25 :: Double)
          hIn = bindHostInput @(IxFin 64) "x0" v0 (bindHostInput @(IxFin 64) "x1" v1 emptyHostInputs)
          cpuCfg = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig {ilpExecMode = ExecGrid}, ccParallelThreshold = 1}
          cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaILPConfig = defaultGPUILPConfig {ilpExecMode = ExecGrid}}
      cp <- either (\e -> annotate e >> failure) pure (optimizeNodeILP (ccILPConfig cpuCfg) defaultPlanConfig emptyDimEnv raw)
      either (\e -> annotate ("64 grid verify: " <> e) >> failure) pure (verifyClusterPlan cp)
      refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
      (eCPU, _) <- evalIO $ evalTensorDejaFu cpuCfg 4 emptyDimEnv hIn tab
      (eGPU, _) <- evalIO $ evalTensorCUDADejaFu cuCfg emptyDimEnv hIn tab
      gotCPU <- either (\c -> annotate ("64 CPU DejaFu failed: " <> show c) >> failure) pure eCPU
      gotGPU <- either (\c -> annotate ("64 CUDA DejaFu failed: " <> show c) >> failure) pure eGPU
      assert (approxVecD 1e-8 refOut gotCPU)
      assert (approxVecD 1e-8 refOut gotGPU)

--------------------------------------------------------------------------------
-- 6. Phase 6 Regressions: Compile Facade & Lowering Boundary Alignment
--------------------------------------------------------------------------------

hprop_phase6_compile_and_lowering_regressions :: Property
hprop_phase6_compile_and_lowering_regressions = withTests 10 . property $ do
  aVal <- forAll $ Gen.double (Range.linearFrac (-3.0) 3.0)
  bVal <- forAll $ Gen.double (Range.linearFrac (-3.0) 3.0)
  usePar <- forAll Gen.bool
  bCfg <- evalIO getBuildCfg

  -- 1. planFnScratchBytesWith matches preparedScratchBytes under customized CompileConfig
  let fnMultiStage ::
        Tab (IxFin 8) (Expr Double) ->
        Expr Double ->
        Expr Double ->
        Tab (IxFin 8) (Expr Double)
      fnMultiStage x a b =
        let s1 = sumIx @(IxFin 8) (\i -> (x ! i) * a)
            t1 = letTab $ forIx @(IxFin 8) (\i -> (x ! i) + s1 * 0.25 + b)
            s2 = sumIx @(IxFin 8) (\i -> (t1 ! i) * (t1 ! i))
         in forIx @(IxFin 8) (\i -> (t1 ! i) - s2 * 0.05)
      customCfg =
        defaultCompileConfig
          { ccILPConfig = fastCPUILPConfig,
            ccPrecisionPolicy = PrecisionIEEE,
            ccUseParallel = usePar,
            ccParallelThreshold = 2
          }
      rawMultiStage = buildTensorFn fnMultiStage
      prepMultiStage = prepareNodeCPU customCfg emptyDimEnv rawMultiStage
  planFnScratchBytesWith customCfg emptyDimEnv fnMultiStage === preparedScratchBytes prepMultiStage

  -- 2. ScratchCallerBuf on host-allocated runners (IO, C, DejaFu, MultiIO, MultiC, showTensorFnC)
  let cfgCaller = defaultCompileConfig {ccScratchPolicy = ScratchCallerBuf, ccParallelThreshold = 2}
      xVec = VS.generate 8 (\k -> fromIntegral (k + 1) * 0.25 :: Double)
  refVec <- evalIO $ runTensorIO defaultCompileConfig emptyDimEnv fnMultiStage xVec aVal bVal
  ioCallerVec <- evalIO $ runTensorIO cfgCaller emptyDimEnv fnMultiStage xVec aVal bVal
  cCallerVec <- evalIO $ runTensorC bCfg cfgCaller emptyDimEnv fnMultiStage xVec aVal bVal
  (eDfCaller, _) <- evalIO $ runTensorDejaFu cfgCaller 2 emptyDimEnv fnMultiStage xVec aVal bVal
  dfCallerVec <- either (\c -> annotate ("ScratchCallerBuf DejaFu failed: " <> show c) >> failure) pure eDfCaller
  cSrc <- evalIO $ showTensorFnC cfgCaller emptyDimEnv "caller_buf_test" fnMultiStage
  assert (not (null cSrc))
  assert (approxVecD 1e-10 refVec ioCallerVec)
  assert (approxVecD 1e-10 refVec cCallerVec)
  assert (approxVecD 1e-10 refVec dfCallerVec)

  let fnPair :: Tab (IxFin 8) (Expr Double) -> Expr Double -> Tab (IxFin 8) (Expr Double) :&: Expr Double
      fnPair x a =
        let t = letTab $ forIx @(IxFin 8) (\i -> (x ! i) * a + 1.0)
         in t :&: sumIx @(IxFin 8) (\i -> t ! i)
  (mIoT :&: mIoS) <- evalIO $ runTensorMultiIO cfgCaller emptyDimEnv fnPair xVec aVal
  (mCT :&: mCS) <- evalIO $ runTensorMultiC bCfg cfgCaller emptyDimEnv fnPair xVec aVal
  assert (approxVecD 1e-10 mIoT mCT)
  assert (abs (mIoS - mCS) <= 1e-10)

  -- 3. withScalarInputs preserves source argument order in compileTensorPtrs
  let fnScalarOrder :: Expr Double -> Expr Double -> Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      fnScalarOrder s0 s1 x = forIx @(IxFin 4) (\i -> (x ! i) * s0 + s1)
      v4 = VS.fromList [1.0, 2.0, 3.0, 4.0 :: Double]
      expected4 = VS.map (\v -> v * aVal + bVal) v4
  gotPtrs4 <- evalIO $
    allocaArray 4 $ \inP ->
      allocaArray 4 $ \outP -> do
        pokeArray inP (VS.toList v4)
        compileTensorPtrs defaultCompileConfig emptyDimEnv fnScalarOrder (Identity aVal) (Identity bVal) (Identity inP) (Identity outP)
        VS.fromList <$> peekArray 4 outP
  assert (approxVecD 1e-10 expected4 gotPtrs4)

  -- 4. prepareNodeCPUWithTree & runTensorCWithTree thread explicit ContractionTree override
  let fnChain ::
        Tab (IxProd (IxFin 4) (IxFin 5)) (Expr Double) ->
        Tab (IxProd (IxFin 5) (IxFin 2)) (Expr Double) ->
        Tab (IxProd (IxFin 2) (IxFin 6)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 6)) (Expr Double)
      fnChain mA mB mC = forIx $ \(IxPair i l) ->
        sumIx @(IxFin 5) $ \j ->
          sumIx @(IxFin 2) $ \k ->
            (mA ! IxPair i j) * (mB ! IxPair j k) * (mC ! IxPair k l)
      rawChain = buildTensorFn fnChain
      trees :: [ContractionTree]
      trees = case recognizeContractions rawChain of
        NContract _ _ spec ->
          map pcTree (planTopK (defaultPlanConfig {pcTopK = 4}) (fromContractSpec emptyDimEnv spec))
        _ -> []
  case trees of
    (t1 : t2 : _) -> do
      let PreparedNode cp1 _ _ = prepareNodeCPUWithTree defaultCompileConfig (Just t1) emptyDimEnv rawChain
          PreparedNode cp2 _ _ = prepareNodeCPUWithTree defaultCompileConfig (Just t2) emptyDimEnv rawChain
          extractTrees cp = [tr | ClusterContract _ _ _ _ _ _ tr _ _ _ _ _ _ _ _ <- cpClusters cp]
      assert (t1 `elem` extractTrees cp1)
      assert (t2 `elem` extractTrees cp2)
      let vA = VS.generate 20 (\k -> fromIntegral ((k `mod` 7) - 3) * 0.25 :: Double)
          vB = VS.generate 10 (\k -> fromIntegral ((k `mod` 5) - 2) * 0.5 :: Double)
          vC = VS.generate 12 (\k -> fromIntegral ((k `mod` 6) - 3) * 0.25 :: Double)
      refChain <- evalIO $ runTensorIO defaultCompileConfig emptyDimEnv fnChain vA vB vC
      gotT1 <- evalIO $ runTensorCWithTree bCfg defaultCompileConfig (Just t1) emptyDimEnv fnChain vA vB vC
      gotT2 <- evalIO $ runTensorCWithTree bCfg defaultCompileConfig (Just t2) emptyDimEnv fnChain vA vB vC
      assert (approxVecD 1e-10 refChain gotT1)
      assert (approxVecD 1e-10 refChain gotT2)
    _ -> annotate "expected >= 2 contraction trees for 3-matrix chain" >> failure

  -- 5. scheduleGridWavesWithMinWaves honors minWaves floor AND backend hazards
  let mkNoHazard =
        GridStageAccess
          { gsaReadDigs = Map.empty,
            gsaWriteDigs = Map.empty,
            gsaExtraReads = [],
            gsaExtraWrites = [],
            gsaPointwiseN = Nothing,
            gsaLocalReadDigs = Set.empty,
            gsaThread0Only = False,
            gsaBlock0Only = False
          }
      sA = mkNoHazard {gsaExtraWrites = [GMRCoopSlot 0]}
      sB = mkNoHazard {gsaExtraWrites = [GMRCoopSlot 0]}
      sC = mkNoHazard
      items = [(0 :: Int, sA), (1, sB), (2, sC)]
      ws0 = scheduleGridWaves items
      wsFloor = scheduleGridWavesWithMinWaves (IM.fromList [(0, 0), (1, 0), (2, 2)]) items
  length ws0 === 2
  length wsFloor === 3
  map (map fst) wsFloor === [[0], [1], [2]]
