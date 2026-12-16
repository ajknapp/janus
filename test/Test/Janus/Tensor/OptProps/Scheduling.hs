{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog property tests for Tensor DSL scheduling, interval packing,
-- contraction scratch planning, ST MTab planning, wavefront scheduling,
-- Checkmate-style rematerialization, and Phase-3 loop schedules.
module Test.Janus.Tensor.OptProps.Scheduling
  ( schedulingTests,
  )
where

import Control.Monad (forM_)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Hardware
  ( HardwareProfile (..),
    MathPrecisionPolicy (..),
    a100Profile,
    defaultCPUProfile,
    gtx1650TiProfile,
  )
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    assignClusterWaves,
    clusterId,
    repackClusterPlanWavefront,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPExecMode (..),
    defaultCPUILPConfig,
    defaultGPUILPConfig,
    optimizeMultiNodeILP,
    optimizeNodeILP,
  )
import Janus.Tensor.Compile.ILP.LoopModel
  ( Phase3Config (..),
    solvePhase3ForCluster,
  )
import Janus.Tensor.Compile.ILP.Schedule
  ( aggressivePhase2Config,
    defaultPhase2Config,
    evalTheoreticalLivePeakBytes,
    fastPhase2Config,
    packIntervalsWith,
    scheduleClustersAndPackWithConfig,
    scheduleClustersWavefrontAndPackWithConfig,
  )
import Janus.Tensor.Compile.ILP.Solver (defaultSolverConfig)
import Janus.Tensor.Compile.LoopSchedule (scheduleUsesWMMA)
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    STMTabPlan (..),
    align64,
    analyzeSTMTabPlan,
    packIntervals,
    planContractScratch,
    planContractWavefront,
    stStmtsExtraBytes,
    stStmtsExtraBytesWithSkip,
  )
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.IR
  ( IxExpr (..),
    RawNode (NRunST),
    STProgram (..),
    ScalarBinOp (..),
    mkBinOp,
    mkFor,
    mkIndex,
    mkInput,
    mkLit,
    mkReduce,
  )
import Janus.Tensor.Index (IxDyn, IxKind (..), SIx (SIxProd), bindDim, emptyDimEnv, six)
import Janus.Tensor.Lower.CPU
  ( CompileConfig (..),
    bindHostInput,
    defaultCompileConfig,
    emptyHostInputs,
    evalMultiTensorIO,
    evalTensorIO,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
    evalMultiTensorCUDAIO,
    evalTensorCUDADejaFu,
    evalTensorCUDAIO,
  )
import Test.Janus.Tensor.OptProps.Gen
import Test.Janus.Tensor.OptProps.RefEval
import Test.Janus.Tensor.OptProps.Verify
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

schedulingTests :: TestTree
schedulingTests =
  testGroup
    "Scheduling, Packing & Rematerialization"
    [ testProperty "packIntervals & packIntervalsWith: alignment, non-overlap & peak bound" law_packIntervalsSound,
      testProperty "planContractScratch & planContractWavefront: exact post-order slot non-overlap & wave causality" law_planContractScratchAndWavefront,
      testProperty "analyzeSTMTabPlan: read-only/direct-out safety & skip-init scratch monotonicity" law_analyzeSTMTabPlanSound,
      testProperty "Phase-2 serial scheduling: permutation, non-overlap, peak bound, optimality & determinism" law_phase2SerialSchedulingSoundAndOptimal,
      testProperty "Wavefront scheduling & repackClusterPlanWavefront: wave non-overlap, disjoint extra-scratch & parity" law_wavefrontSchedulingAndRepackSound,
      testProperty "Checkmate rematerialization under memory budgets: per-step liveness & IO/CUDAIO parity" law_rematerializationBudgetSound,
      testProperty "Dynamic IxDyn shapes & multi-output rematerialization: verify + IO/CUDAIO/DejaFu parity" law_multiOutputRematAndDynamicShapes,
      testProperty "Phase-3 loop scheduling: determinism & hardware WMMA/precision policy soundness" law_phase3LoopScheduleValid
    ]

--------------------------------------------------------------------------------
-- 1. Interval Packing (`packIntervals` & `packIntervalsWith`)
--------------------------------------------------------------------------------

law_packIntervalsSound :: Property
law_packIntervalsSound = withTests 150 . property $ do
  rawReqs <- forAll genIntervals
  let reqs = [(d, e, dig, align64 sz, nEl, eB) | (d, e, dig, sz, nEl, eB) <- rawReqs]
      (slots1, peak1) = packIntervals reqs
      indexed = [(i, (d, e, dig, align64 sz)) | (i, (d, e, dig, sz, _, _)) <- zip [0 :: Int ..] reqs]
      (offsF, peakF) = packIntervalsWith False indexed
      (offsT, peakT) = packIntervalsWith True indexed
      toSlotMap offs =
        Map.fromList
          [ (dig, BufferSlot dig (offs IM.! i) (align64 sz) nEl eB)
            | (i, (_, _, dig, sz, nEl, eB)) <- zip [0 :: Int ..] reqs
          ]
      maxT = foldl (\acc (_, e, _, _, _, _) -> max acc e) 0 reqs
      maxLive =
        maximum
          [ sum [align64 sz | (d, e, _, sz, _, _) <- reqs, d <= t && t <= e]
            | t <- [0 .. maxT]
          ]
  either (\e -> annotate ("packIntervals: " <> e) >> failure) pure (verifyPackedIntervals reqs slots1 peak1)
  either (\e -> annotate ("packIntervalsWith False: " <> e) >> failure) pure (verifyPackedIntervals reqs (toSlotMap offsF) peakF)
  either (\e -> annotate ("packIntervalsWith True: " <> e) >> failure) pure (verifyPackedIntervals reqs (toSlotMap offsT) peakT)
  assert (peak1 >= maxLive)
  assert (peakF >= maxLive)
  assert (peakT >= maxLive)

--------------------------------------------------------------------------------
-- 2. Contraction Scratch & Wavefront Planning
--------------------------------------------------------------------------------

law_planContractScratchAndWavefront :: Property
law_planContractScratchAndWavefront = withTests 150 . property $ do
  (hg, tree) <- forAll genRandomHypergraphAndTree
  let csp = planContractScratch hg tree
      (cspW, waveGroups) = planContractWavefront True hg tree
      (cspS, serialGroups) = planContractWavefront False hg tree
  either (\e -> annotate ("planContractScratch: " <> e) >> failure) pure (verifyContractScratch hg tree csp (concat waveGroups))
  either (\e -> annotate ("planContractWavefront True: " <> e) >> failure) pure (verifyContractScratch hg tree cspW (concat waveGroups))
  either (\e -> annotate ("planContractWavefront False: " <> e) >> failure) pure (verifyContractScratch hg tree cspS (concat serialGroups))

--------------------------------------------------------------------------------
-- 3. `analyzeSTMTabPlan`
--------------------------------------------------------------------------------

law_analyzeSTMTabPlanSound :: Property
law_analyzeSTMTabPlanSound = withTests 120 . property $ do
  stSpec <- forAll genSTProgSpec
  let raw = compileSTProgSpec stSpec
  case raw of
    NRunST d _ (STProgram stms resId) -> do
      let plan = analyzeSTMTabPlan stms (IM.singleton resId d)
          exFull = stStmtsExtraBytes emptyDimEnv stms
          skipIds = IS.union (stmpReadOnlyIds plan) (IM.keysSet (stmpDirectOutIds plan))
          exSkip = stStmtsExtraBytesWithSkip emptyDimEnv skipIds stms
      either (\e -> annotate e >> failure) pure (verifySTMTabPlan stms plan)
      assert (exSkip >= 0)
      assert (exSkip <= exFull)
    _ -> failure

--------------------------------------------------------------------------------
-- 4. Phase-2 Serial Scheduling & 2D Strip Packing
--------------------------------------------------------------------------------

law_phase2SerialSchedulingSoundAndOptimal :: Property
law_phase2SerialSchedulingSoundAndOptimal = withTests 80 . property $ do
  dag1 <- forAll (genDag1DSpec 3 7)
  let raw = compileDag1DSpec dag1
  cp0 <- either (\e -> annotate e >> failure) pure (optimizeNodeILP (defaultCPUILPConfig {ilpExecMode = ExecMultiKernel}) defaultPlanConfig emptyDimEnv raw)
  let cls0 = cpClusters cp0
      lays = cpLayouts cp0
      lDims = cpLayoutDims cp0
      outs = Set.union (cpOutputDigests cp0) (Map.keysSet (cpOutputSlices cp0))
      aliases = cpAliases cp0
      (ordBase, slotsBase, exBase, peakBase) =
        scheduleClustersAndPackWithConfig fastPhase2Config lays lDims False defaultSolverConfig outs aliases cls0
  forM_ [("fast", fastPhase2Config), ("default", defaultPhase2Config), ("aggressive", aggressivePhase2Config)] $ \(lbl, p2Cfg) -> do
    let (ordOpt, slotsOpt, exOpt, peakOpt) =
          scheduleClustersAndPackWithConfig p2Cfg lays lDims True defaultSolverConfig outs aliases cls0
        (ordOpt2, _, _, peakOpt2) =
          scheduleClustersAndPackWithConfig p2Cfg lays lDims True defaultSolverConfig outs aliases cls0
        theoLive = evalTheoreticalLivePeakBytes lays lDims outs aliases ordOpt
        cpOpt =
          cp0
            { cpClusters = ordOpt,
              cpSlots = slotsOpt,
              cpStepSlots = IM.empty,
              cpExtraOffsets = exOpt,
              cpScratchBytes = peakOpt,
              cpIsWavePacked = False
            }
    -- Same multiset of clusters (valid permutation)
    sort (map clusterId ordOpt) === sort (map clusterId cls0)
    -- Determinism
    map clusterId ordOpt === map clusterId ordOpt2
    peakOpt === peakOpt2
    -- Structural & liveness validity
    either (\e -> annotate (lbl <> " verifyClusterPlan: " <> e) >> failure) pure (verifyClusterPlan cpOpt)
    -- Peak bounds: >= theoretical live peak and <= baseline
    assert (peakOpt >= theoLive)
    assert (peakOpt <= peakBase)
  -- Also verify baseline plan
  let cpBase =
        cp0
          { cpClusters = ordBase,
            cpSlots = slotsBase,
            cpStepSlots = IM.empty,
            cpExtraOffsets = exBase,
            cpScratchBytes = peakBase,
            cpIsWavePacked = False
          }
  either (\e -> annotate ("base verifyClusterPlan: " <> e) >> failure) pure (verifyClusterPlan cpBase)

--------------------------------------------------------------------------------
-- 5. Wavefront Scheduling & `repackClusterPlanWavefront`
--------------------------------------------------------------------------------

law_wavefrontSchedulingAndRepackSound :: Property
law_wavefrontSchedulingAndRepackSound = withTests 50 . property $ do
  dag1 <- forAll (genDag1DSpec 3 6)
  hIn <- forAllHostInputs1D
  let raw = compileDag1DSpec dag1
  cp0 <- either (\e -> annotate e >> failure) pure (optimizeNodeILP (defaultCPUILPConfig {ilpExecMode = ExecMultiKernel}) defaultPlanConfig emptyDimEnv raw)
  let cls0 = cpClusters cp0
      lays = cpLayouts cp0
      lDims = cpLayoutDims cp0
      outs = Set.union (cpOutputDigests cp0) (Map.keysSet (cpOutputSlices cp0))
      aliases = cpAliases cp0
      (ordW, slotsW, exW, peakW) =
        scheduleClustersWavefrontAndPackWithConfig defaultPhase2Config lays lDims True defaultSolverConfig outs aliases cls0
      cpW =
        cp0
          { cpClusters = ordW,
            cpSlots = slotsW,
            cpStepSlots = IM.empty,
            cpExtraOffsets = exW,
            cpScratchBytes = peakW,
            cpIsWavePacked = True
          }
      cpRepacked = repackClusterPlanWavefront emptyDimEnv cp0
      cpRepackedTwice = repackClusterPlanWavefront emptyDimEnv cpRepacked
  -- Same cluster multiset
  sort (map clusterId ordW) === sort (map clusterId cls0)
  -- Verify wavefront-scheduled plan & repacked plans
  either (\e -> annotate ("wavefront sched verify: " <> e) >> failure) pure (verifyClusterPlan cpW)
  either (\e -> annotate ("repack verify: " <> e) >> failure) pure (verifyClusterPlan cpRepacked)
  either (\e -> annotate ("repack idemp verify: " <> e) >> failure) pure (verifyClusterPlan cpRepackedTwice)
  -- Verify wave indices are non-negative and cover all clusters
  let waved = assignClusterWaves aliases ordW
  length waved === length ordW
  assert (all (\(w, _) -> w >= 0) waved)
  -- Numerical parity under ExecGrid CPU IO & CUDADejaFu
  refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
  let cpuGridCfg = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig {ilpExecMode = ExecGrid}, ccParallelThreshold = 1}
      gpuGridCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaILPConfig = defaultGPUILPConfig {ilpExecMode = ExecGrid}}
  gotCPU <- evalIO $ evalTensorIO cpuGridCfg emptyDimEnv hIn (rawNodeToTab raw)
  (eGPU, _) <- evalIO $ evalTensorCUDADejaFu gpuGridCfg emptyDimEnv hIn (rawNodeToTab raw)
  gotGPU <- either (\c -> annotate ("wavefront CUDADejaFu failed: " <> show c) >> failure) pure eGPU
  assert (approxVecD 1e-9 refOut gotCPU)
  assert (approxVecD 1e-9 refOut gotGPU)

--------------------------------------------------------------------------------
-- 6. Checkmate Rematerialization Under Memory Budgets
--------------------------------------------------------------------------------

law_rematerializationBudgetSound :: Property
law_rematerializationBudgetSound = withTests 60 . property $ do
  dag1 <- forAll (genDag1DSpec 4 8)
  budgetPct <- forAll (Gen.element [50, 70, 85, 100])
  hIn <- forAllHostInputs1D
  let raw = compileDag1DSpec dag1
      baseILP = defaultCPUILPConfig {ilpExecMode = ExecMultiKernel}
  cpBase <- either (\e -> annotate e >> failure) pure (optimizeNodeILP baseILP defaultPlanConfig emptyDimEnv raw)
  let baseSc = cpScratchBytes cpBase
      budget = max 64 ((baseSc * budgetPct) `div` 100)
      rematILP = baseILP {ilpMemoryBudgetBytes = Just budget}
      rematGPU = defaultGPUILPConfig {ilpMemoryBudgetBytes = Just budget}
  cpRemat <- either (\e -> annotate e >> failure) pure (optimizeNodeILP rematILP defaultPlanConfig emptyDimEnv raw)
  either (\e -> annotate ("remat verifyClusterPlan: " <> e) >> failure) pure (verifyClusterPlan cpRemat)
  -- Rematerialization must never INCREASE peak scratch above unbudgeted plan
  assert (cpScratchBytes cpRemat <= baseSc)
  -- Exact numerical parity on CPU IO & CUDA IO
  refOut <- either (\t -> annotateShow t >> failure) pure (evalRefNode emptyDimEnv hIn raw)
  gotCPU <- evalIO $ evalTensorIO (defaultCompileConfig {ccILPConfig = rematILP}) emptyDimEnv hIn (rawNodeToTab raw)
  gotCUDA <- evalIO $ evalTensorCUDAIO (defaultCUDACompileConfig {cudaBlockSize = 8, cudaILPConfig = rematGPU}) emptyDimEnv hIn (rawNodeToTab raw)
  assert (approxVecD 1e-9 refOut gotCPU)
  assert (approxVecD 1e-9 refOut gotCUDA)

--------------------------------------------------------------------------------
-- 7. Phase-3 Loop Schedule Soundness & Determinism
--------------------------------------------------------------------------------

law_phase3LoopScheduleValid :: Property
law_phase3LoopScheduleValid = withTests 60 . property $ do
  dag2 <- forAll (genDag2DSpec 2 5)
  let raw = compileDag2DSpec dag2
  cp <- either (\e -> annotate e >> failure) pure (optimizeNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv raw)
  let p3CPU = Phase3Config (HWProfileCPU defaultCPUProfile) PrecisionRelaxedAssoc defaultSolverConfig
      p3GTX = Phase3Config (HWProfileGPU gtx1650TiProfile) PrecisionAllowTF32 defaultSolverConfig
      p3A100Strict = Phase3Config (HWProfileGPU a100Profile) PrecisionIEEE defaultSolverConfig
  forM_ (cpClusters cp) $ \cl -> do
    let s1 = solvePhase3ForCluster p3CPU emptyDimEnv cl
        s2 = solvePhase3ForCluster p3CPU emptyDimEnv cl
        sGTX = solvePhase3ForCluster p3GTX emptyDimEnv cl
        sA100S = solvePhase3ForCluster p3A100Strict emptyDimEnv cl
    -- Determinism
    s1 === s2
    -- CPU & GTX 1650 Ti (no Tensor Cores!) must NEVER emit WMMA schedules
    assert (not (scheduleUsesWMMA s1))
    assert (not (scheduleUsesWMMA sGTX))
    -- Strict IEEE on Double/Float must NEVER opt into TF32 WMMA
    assert (not (scheduleUsesWMMA sA100S))

--------------------------------------------------------------------------------
-- 8. Dynamic `IxDyn` Shapes & Multi-Output Rematerialization
--------------------------------------------------------------------------------

law_multiOutputRematAndDynamicShapes :: Property
law_multiOutputRematAndDynamicShapes = withTests 40 . property $ do
  nM <- forAll (Gen.element [1, 3, 5, 8])
  nN <- forAll (Gen.element [1, 2, 4, 7])
  seed <- forAll (Gen.int (Range.linear 1 50))
  dag1 <- forAll (genDag1DSpec 4 7)
  hIn1D <- forAllHostInputs1D
  -- (A) Dynamic 2D IxDyn shape with row reductions & fusion across varying runtime DimEnv
  let shM = six @(IxDyn "M")
      shN = six @(IxDyn "N")
      shMN = SIxProd shM shN
      dEnv = bindDim "M" nM (bindDim "N" nN emptyDimEnv)
      matIn = mkInput "mat" shMN
      scaled = mkFor shMN 0 (mkBinOp BAdd (mkBinOp BMul (mkIndex matIn (RIxVar 0 shMN)) (mkLit (1.5 :: Double))) (mkLit (0.25 :: Double)))
      rowSum = mkFor shM 0 (mkReduce (reifyMonoidChoice MonSum) shN 1 (mkIndex scaled (RIxPair (RIxVar 0 shM) (RIxVar 1 shN))))
      dynRaw = mkFor shMN 0 (mkBinOp BSub (mkIndex scaled (RIxVar 0 shMN)) (mkBinOp BMul (mkLit (0.1 :: Double)) (mkIndex rowSum (RIxFst (RIxVar 0 shMN)))))
      mVec = VS.generate (nM * nN) (\k -> fromIntegral (((k + seed) `mod` 9) - 4) * 0.25 :: Double)
      hInDyn = bindHostInput @(IxProd (IxDyn "M") (IxDyn "N")) "mat" mVec emptyHostInputs
      cpuCfg = defaultCompileConfig {ccILPConfig = defaultCPUILPConfig}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaILPConfig = defaultGPUILPConfig}
  cpDyn <- either (\e -> annotate e >> failure) pure (optimizeNodeILP defaultCPUILPConfig defaultPlanConfig dEnv dynRaw)
  either (\e -> annotate ("IxDyn verify: " <> e) >> failure) pure (verifyClusterPlan cpDyn)
  refDyn <- either (\t -> annotateShow t >> failure) pure (evalRefNode dEnv hInDyn dynRaw)
  gotDynCPU <- evalIO $ evalTensorIO cpuCfg dEnv hInDyn (rawNodeToTab dynRaw)
  gotDynCUDA <- evalIO $ evalTensorCUDAIO cuCfg dEnv hInDyn (rawNodeToTab dynRaw)
  (eDynDF, _) <- evalIO $ evalTensorCUDADejaFu cuCfg dEnv hInDyn (rawNodeToTab dynRaw)
  gotDynDF <- either (\c -> annotate ("IxDyn CUDADejaFu failed: " <> show c) >> failure) pure eDynDF
  assert (approxVecD 1e-9 refDyn gotDynCPU)
  assert (approxVecD 1e-9 refDyn gotDynCUDA)
  assert (approxVecD 1e-9 refDyn gotDynDF)

  -- (B) Multi-output DAG under tight rematerialization budget
  let roots = compileDag1DMulti dag1
      baseILP = defaultCPUILPConfig {ilpExecMode = ExecMultiKernel}
  cpBase <- either (\e -> annotate e >> failure) pure (optimizeMultiNodeILP baseILP defaultPlanConfig emptyDimEnv roots)
  let budget = max 64 ((cpScratchBytes cpBase * 65) `div` 100)
      rematCPU = baseILP {ilpMemoryBudgetBytes = Just budget}
      rematGPU = defaultGPUILPConfig {ilpMemoryBudgetBytes = Just budget}
  cpRemat <- either (\e -> annotate e >> failure) pure (optimizeMultiNodeILP rematCPU defaultPlanConfig emptyDimEnv roots)
  either (\e -> annotate ("multi-out remat verify: " <> e) >> failure) pure (verifyClusterPlan cpRemat)
  assert (cpScratchBytes cpRemat <= cpScratchBytes cpBase)
  refsM <- either (\t -> annotateShow t >> failure) pure (evalRefMulti emptyDimEnv hIn1D roots)
  gotMCPU <- evalIO $ evalMultiTensorIO (defaultCompileConfig {ccILPConfig = rematCPU}) emptyDimEnv hIn1D roots
  gotMCUDA <- evalIO $ evalMultiTensorCUDAIO (defaultCUDACompileConfig {cudaBlockSize = 8, cudaILPConfig = rematGPU}) emptyDimEnv hIn1D roots
  forM_ (zip3 refsM gotMCPU gotMCUDA) $ \(rV, cV, gV) -> do
    assert (approxSomeHostOutput 1e-9 rV cV)
    assert (approxSomeHostOutput 1e-9 rV gV)
