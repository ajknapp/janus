{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hedgehog property tests for Tensor DSL scheduling, interval packing,
-- contraction scratch planning, ST MTab planning, wavefront scheduling,
-- Checkmate-style rematerialization, and Phase-3 loop schedules.
module Test.Janus.Tensor.OptProps.Scheduling
  ( hprop_pack_intervals_sound,
    hprop_plan_contract_scratch_and_wavefront,
    hprop_analyze_st_mtab_plan_sound,
    hprop_phase2_serial_scheduling_sound_and_optimal,
    hprop_wavefront_scheduling_and_repack_sound,
    hprop_rematerialization_budget_sound,
    hprop_multi_output_remat_and_dynamic_shapes,
    hprop_phase3_loop_schedule_valid,
    hprop_phase3_schedule_and_cluster_regressions,
    hprop_phase4_ilp_soundness_regressions,
  )
where

import Control.Monad (forM_)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (nub, sort)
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
import Janus.CBits.HiGHS (HighsSense (..))
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    SomeClusterBinding (..),
    assignClusterWaves,
    clusterId,
    clusterManifestOutputs,
    mkClusterFor,
    repackClusterPlanWavefront,
    splitClusterPlanInvariant,
  )
import Janus.Tensor.Compile.ILP
  ( ILPConfig (..),
    ILPExecMode (..),
    defaultCPUILPConfig,
    defaultGPUILPConfig,
    optimizeMultiNodeILP,
    optimizeNodeILP,
  )
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    RooflineExpr (..),
    ScalarKind (..),
    emitRooflineMILP,
    evalRoofline,
    gpuILPCostModel,
    ixGatherInfo,
    layoutIndexAluFlops,
  )
import Janus.Tensor.Compile.ILP.LoopModel
  ( ContractionDims (..),
    ElementwiseProfile (..),
    Phase3Config (..),
    solvePhase3CPUContraction,
    solvePhase3CPUElementwiseTopK,
    solvePhase3ForCluster,
    solvePhase3GPUContraction,
    solvePhase3GPUElementwiseTopK,
  )
import Janus.Tensor.Compile.ILP.Remat
  ( RematResult (..),
    rematerializeForBudgetWithWork,
  )
import Janus.Tensor.Compile.ILP.Schedule
  ( Phase2Result (..),
    aggressivePhase2Config,
    buildClusterGroupEdges,
    defaultPhase2Config,
    evalLivePeakBytes,
    fastPhase2Config,
    scheduleClustersSerial,
    scheduleClustersWavefront,
  )
import Janus.Tensor.Compile.ILP.Solver
  ( BinVar,
    ContVar,
    addBinVar,
    addBilinearPairing,
    addContVar,
    addEpigraphMax,
    addImplies,
    addMutex,
    addOneHotConstr,
    cutLe,
    defaultSolverConfig,
    linConst,
    linTerm,
    linVar,
    negInf,
    posInf,
    solveMILPWithLazyCuts,
    varBool,
    varVal,
    withSolvedMILP,
    withSolvedMILPTopK,
    (.+.),
    (.<=.),
  )
import Janus.Tensor.Compile.Liveness (packIntervalsWith)
import Janus.Tensor.Compile.Layout
  ( HilbertMode (..),
    LayoutLevelSpec (..),
    MortonMode (..),
    TensorLayout (..),
  )
import Janus.Tensor.Compile.Liveness
  ( ExtractedLiveness (..),
    OccurrenceMode (..),
    StepLivenessDesc (..),
    TimeMap (..),
    extractBufferIntervals,
    packIntervalsPortfolio,
    theoreticalPeakBytes,
  )
import Janus.Tensor.Compile.LoopSchedule
  ( CPUMicroSchedule (..),
    ClusterSchedule (..),
    scheduleUsesWMMA,
    validateClusterSchedule,
  )
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    STMTabPlan (..),
    align64,
    analyzeSTMTabPlan,
    buildSchedGraph,
    greedyMinPeakOrder,
    greedyMinPeakOrderSafe,
    packIntervals,
    planContractScratch,
    planContractWavefront,
    stStmtsExtraBytes,
    stStmtsExtraBytesWithSkip,
  )
import Janus.Tensor.Compile.Verified (emptyDigestAliases, insertDigestAlias)
import Janus.Tensor.Contract.Plan (defaultPlanConfig)
import Janus.Tensor.Foil
  ( DExt,
    ExtEvidence (..),
    Scope,
    S (VoidS),
    dExtFromVoid,
    emptyScope,
    nameId,
    nameOf,
    sinkName,
    withFresh,
  )
import Data.Maybe (isJust)
import qualified Data.Text as Text
import Janus.Tensor.IR
  ( RawIx (..),
    RawNode (NRunST),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarUnOp (..),
    mkBinOp,
    mkFor,
    mkIndex,
    mkInput,
    mkLit,
    mkOrd,
    mkReadMTab,
    mkReduce,
    mkUnOp,
    rawNodeDigest,
    sinkClosedNode,
  )
import Janus.Tensor.Index (IxDyn, IxFin, IxKind (..), SIx (SIxProd), bindDim, emptyDimEnv, six)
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

--------------------------------------------------------------------------------
-- 1. Interval Packing (`packIntervals` & `packIntervalsWith`)
--------------------------------------------------------------------------------

hprop_pack_intervals_sound :: Property
hprop_pack_intervals_sound = withTests 150 . property $ do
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

hprop_plan_contract_scratch_and_wavefront :: Property
hprop_plan_contract_scratch_and_wavefront = withTests 150 . property $ do
  (hg, tree) <- forAll genRandomHypergraphAndTree
  let csp = planContractScratch hg tree
      (cspW, waveGroups) = planContractWavefront True hg tree
      (cspS, serialGroups) = planContractWavefront False hg tree
  either (\e -> annotate ("planContractScratch: " <> e) >> failure) pure (verifyContractScratch hg tree csp (concat waveGroups))
  either (\e -> annotate ("planContractWavefront True: " <> e) >> failure) pure (verifyContractScratchWavefront hg tree cspW (concat waveGroups))
  either (\e -> annotate ("planContractWavefront False: " <> e) >> failure) pure (verifyContractScratchWavefront hg tree cspS (concat serialGroups))

--------------------------------------------------------------------------------
-- 3. `analyzeSTMTabPlan`
--------------------------------------------------------------------------------

hprop_analyze_st_mtab_plan_sound :: Property
hprop_analyze_st_mtab_plan_sound = withTests 120 . property $ do
  stSpec <- forAll genSTProgSpec
  let raw = compileSTProgSpec stSpec
  case raw of
    NRunST d _ (STProgram stms resNm) -> do
      let plan = analyzeSTMTabPlan stms (IM.singleton (nameId resNm) d)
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

hprop_phase2_serial_scheduling_sound_and_optimal :: Property
hprop_phase2_serial_scheduling_sound_and_optimal = withTests 80 . property $ do
  dag1 <- forAll (genDag1DSpec 3 7)
  let raw = compileDag1DSpec dag1
  cp0 <- either (\e -> annotate e >> failure) pure (optimizeNodeILP (defaultCPUILPConfig {ilpExecMode = ExecMultiKernel}) defaultPlanConfig emptyDimEnv raw)
  let cls0 = cpClusters cp0
      lays = cpLayouts cp0
      lDims = cpLayoutDims cp0
      outs = Set.union (cpOutputDigests cp0) (Map.keysSet (cpOutputSlices cp0))
      aliases = cpAliases cp0
      baseRes =
        scheduleClustersSerial fastPhase2Config lays lDims False defaultSolverConfig outs aliases cls0
      (ordBase, slotsBase, exBase, peakBase) =
        (p2Clusters baseRes, p2Slots baseRes, p2ExtraOffsets baseRes, p2ScratchBytes baseRes)
  forM_ [("fast", fastPhase2Config), ("default", defaultPhase2Config), ("aggressive", aggressivePhase2Config)] $ \(lbl, p2Cfg) -> do
    let optRes =
          scheduleClustersSerial p2Cfg lays lDims True defaultSolverConfig outs aliases cls0
        optRes2 =
          scheduleClustersSerial p2Cfg lays lDims True defaultSolverConfig outs aliases cls0
        (ordOpt, slotsOpt, exOpt, peakOpt) =
          (p2Clusters optRes, p2Slots optRes, p2ExtraOffsets optRes, p2ScratchBytes optRes)
        (ordOpt2, peakOpt2) = (p2Clusters optRes2, p2ScratchBytes optRes2)
        theoLive = evalLivePeakBytes MergedAlias lays lDims outs aliases ordOpt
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

hprop_wavefront_scheduling_and_repack_sound :: Property
hprop_wavefront_scheduling_and_repack_sound = withTests 50 . property $ do
  dag1 <- forAll (genDag1DSpec 3 6)
  hIn <- forAllHostInputs1D
  let raw = compileDag1DSpec dag1
  cp0 <- either (\e -> annotate e >> failure) pure (optimizeNodeILP (defaultCPUILPConfig {ilpExecMode = ExecMultiKernel}) defaultPlanConfig emptyDimEnv raw)
  let cls0 = cpClusters cp0
      lays = cpLayouts cp0
      lDims = cpLayoutDims cp0
      outs = Set.union (cpOutputDigests cp0) (Map.keysSet (cpOutputSlices cp0))
      aliases = cpAliases cp0
      wRes =
        scheduleClustersWavefront defaultPhase2Config lays lDims True defaultSolverConfig outs aliases cls0
      (ordW, slotsW, exW, peakW) =
        (p2Clusters wRes, p2Slots wRes, p2ExtraOffsets wRes, p2ScratchBytes wRes)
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

hprop_rematerialization_budget_sound :: Property
hprop_rematerialization_budget_sound = withTests 60 . property $ do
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

hprop_phase3_loop_schedule_valid :: Property
hprop_phase3_loop_schedule_valid = withTests 60 . property $ do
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

hprop_multi_output_remat_and_dynamic_shapes :: Property
hprop_multi_output_remat_and_dynamic_shapes = withTests 40 . property $ do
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
      scaled =
        withFresh emptyScope $ \b0 _ ->
          mkFor shMN b0 (mkBinOp BAdd (mkBinOp BMul (mkIndex (sinkClosedNode matIn) (RIxVar (nameOf b0) shMN)) (mkLit (1.5 :: Double))) (mkLit (0.25 :: Double)))
      rowSum =
        withFresh emptyScope $ \b0 sc1 ->
          withFresh sc1 $ \b1 _ ->
            mkFor shM b0 (mkReduce (reifyMonoidChoice MonSum) shN b1 (mkIndex (sinkClosedNode scaled) (RIxPair (RIxVar (sinkName (nameOf b0)) shM) (RIxVar (nameOf b1) shN))))
      dynRaw =
        withFresh emptyScope $ \b0 _ ->
          mkFor shMN b0 (mkBinOp BSub (mkIndex (sinkClosedNode scaled) (RIxVar (nameOf b0) shMN)) (mkBinOp BMul (mkLit (0.1 :: Double)) (mkIndex (sinkClosedNode rowSum) (RIxFst (RIxVar (nameOf b0) shMN)))))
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

--------------------------------------------------------------------------------
-- 9. Phase-3 Regressions: analyzeSTMTabPlan, Liveness, greedyMinPeakOrderSafe,
--    splitClusterPlanInvariant, and repackClusterPlanWavefront
--------------------------------------------------------------------------------

hprop_phase3_schedule_and_cluster_regressions :: Property
hprop_phase3_schedule_and_cluster_regressions = withTests 30 . property $ do
  -- 1. analyzeSTMTabPlan MUST NOT skip init when a loop reads tid AFTER writing tid
  --    in the same loop body (rest reads uninitialized index on early iterations).
  let sh4 = six @(IxFin 4)
      initN = mkInput @_ @Double "x_init" sh4
      (tid1, plan1) =
        withFresh emptyScope $ \bTab sc1 ->
          withFresh sc1 $ \bRef sc2 ->
            withFresh sc2 $ \bI _ ->
              let tNm = sinkName (nameOf bTab)
                  rNm = nameOf bRef
                  iNm = nameOf bI
                  stms1 =
                    [ STNewMTab tNm sh4 (sinkClosedNode initN),
                      STNewRef rNm (mkLit (0.0 :: Double)),
                      STFor
                        sh4
                        bI
                        [ STWriteMTab (sinkName tNm) sh4 (RIxVar iNm sh4) (mkLit (1.0 :: Double)),
                          STWriteRef (sinkName rNm) (mkReadMTab @_ @Double (sinkName tNm) sh4 (RIxConst 3 sh4))
                        ]
                    ]
               in (nameId tNm, analyzeSTMTabPlan stms1 IM.empty)
  assert (not (IS.member tid1 (stmpSkipInitIds plan1)))

  -- 2. analyzeSTMTabPlan MUST NOT skip init of t1 when a subsequent STNewMTab's
  --    initNode reads t1 before t1 is overwritten.
  let (tid2, plan2) =
        withFresh emptyScope $ \bT1 sc1 ->
          withFresh sc1 $ \bT2 sc2 ->
            withFresh sc2 $ \bI _ ->
              let t1Nm = sinkName (nameOf bT1)
                  t2Nm = nameOf bT2
                  iNm = nameOf bI
                  initT2 =
                    withFresh sc2 $ \bJ _ ->
                      mkFor sh4 bJ (mkReadMTab @_ @Double (sinkName t1Nm) sh4 (RIxVar (nameOf bJ) sh4))
                  stms2 =
                    [ STNewMTab t1Nm sh4 (sinkClosedNode initN),
                      STNewMTab t2Nm sh4 initT2,
                      STParFor
                        sh4
                        bI
                        [STWriteMTab (sinkName t1Nm) sh4 (RIxVar iNm sh4) (mkLit (2.0 :: Double))]
                    ]
               in (nameId t1Nm, analyzeSTMTabPlan stms2 IM.empty)
  assert (not (IS.member tid2 (stmpSkipInitIds plan2)))

  -- 3. greedyMinPeakOrderSafe detects cycles & greedyMinPeakOrder never drops nodes
  let cycG = buildSchedGraph [(0, (), 64, 0), (1, (), 64, 0), (2, (), 64, 0)] [(0, 1), (1, 2), (2, 1)]
  case greedyMinPeakOrderSafe cycG of
    Left remNodes -> sort remNodes === [1, 2]
    Right ord -> annotate ("Expected cycle Left, got Right " <> show ord) >> failure
  sort (greedyMinPeakOrder cycG) === [0, 1, 2]

  -- 4. Unified Liveness.extractBufferIntervals + packIntervalsPortfolio
  nSteps <- forAll (Gen.int (Range.linear 2 6))
  szs <- forAll (Gen.list (Range.singleton nSteps) (Gen.int (Range.linear 8 256)))
  let digs = [rawNodeDigest (mkInput @_ @Double (Text.pack ("buf_" <> show k)) sh4) | k <- [0 .. nSteps - 1]]
      descs =
        [ StepLivenessDesc
            { sldDeps = if k > 0 then Set.singleton (digs !! (k - 1)) else Set.empty,
              sldOutputs = [(digs !! k, sz, 1)],
              sldExtraBytes = if even k then 32 else 0
            }
          | (k, sz) <- zip [0 ..] szs
        ]
      ext = extractBufferIntervals StepTime MergedAlias emptyDigestAliases Map.empty Map.empty Set.empty descs
      (offs, peak) = packIntervalsPortfolio (elIntervals ext)
      theo = theoreticalPeakBytes (elIntervals ext)
  assert (peak `mod` 64 == 0)
  assert (peak >= theo)
  IM.size offs === length (elIntervals ext)

  -- 5. splitClusterPlanInvariant remaps cpStepSchedules & cpClusterWaves + cpTopoWitness,
  --    and repackClusterPlanWavefront populates cpClusterWaves & preserves step schedule count.
  dag1 <- forAll (genDag1DSpec 3 6)
  let raw = compileDag1DSpec dag1
  cp <- either (\e -> annotate e >> failure) pure (optimizeNodeILP defaultCPUILPConfig defaultPlanConfig emptyDimEnv raw)
  assert (isJust (cpTopoWitness cp))
  IM.size (cpClusterWaves cp) === length (cpClusters cp)
  let cpR = repackClusterPlanWavefront emptyDimEnv cp
      cpR2 = repackClusterPlanWavefront emptyDimEnv cpR
  assert (isJust (cpTopoWitness cpR))
  IM.size (cpClusterWaves cpR) === length (cpClusters cpR)
  Map.size (cpStepSchedules cpR) === Map.size (cpStepSchedules cp)
  cpScratchBytes cpR2 === cpScratchBytes cpR
  case splitClusterPlanInvariant (Set.singleton "x") cp of
    Nothing -> pure ()
    Just (preP, loopP, _) -> do
      assert (isJust (cpTopoWitness preP))
      assert (isJust (cpTopoWitness loopP))
      IM.size (cpClusterWaves preP) === length (cpClusters preP)
      IM.size (cpClusterWaves loopP) === length (cpClusters loopP)
      Map.size (cpStepSchedules preP) + Map.size (cpStepSchedules loopP) === Map.size (cpStepSchedules cp)

--------------------------------------------------------------------------------
-- 10. Phase-4 Regressions: ILP Solver DSL, Cost/Roofline, Phase-2 Alias Edges,
--     Checkmate/Greedy Remat (K > 32), and Phase-3 LoopModel Overflow & IEEE
--------------------------------------------------------------------------------

data TestBinPair s = TestBinPair !(BinVar s) !(BinVar s)

data TestDSLHandles s = TestDSLHandles !(BinVar s) !(BinVar s) !(BinVar s) !(BinVar s) !(ContVar s)

data TestRFHandles s = TestRFHandles !(RooflineExpr s) !(ContVar s)

withExtVoid :: forall l1 r. Scope l1 -> ((DExt VoidS l1) => r) -> r
withExtVoid _ k = case dExtFromVoid @l1 of Ext -> k

hprop_phase4_ilp_soundness_regressions :: Property
hprop_phase4_ilp_soundness_regressions = withTests 30 . property $ do
  -- 1. solveMILPWithLazyCuts MUST return Left when maxRounds is exhausted with
  --    violated cuts remaining (never silently return an infeasible Right).
  let lazyRes :: Either String (Bool, Bool)
      lazyRes =
        solveMILPWithLazyCuts
          HighsMinimize
          defaultSolverConfig
          1
          ( do
              x <- addBinVar (-2.0)
              y <- addBinVar (-1.0)
              pure (TestBinPair x y)
          )
          ( \(TestBinPair x y) sol ->
              if varBool sol x
                then [cutLe (linVar x) 0.0]
                else [cutLe (linVar y) 0.0 | varBool sol y]
          )
          (\(TestBinPair x y) sol -> (varBool sol x, varBool sol y))
  case lazyRes of
    Left _ -> pure ()
    Right v -> annotate ("Expected Left on exhausted lazy cuts, got Right " <> show v) >> failure

  -- 2. withSolvedMILPTopK deduplicates cutVars and returns distinct binary solutions.
  let topKSols :: [(Bool, Bool)]
      topKSols =
        withSolvedMILPTopK
          HighsMinimize
          defaultSolverConfig
          4
          ( do
              x <- addBinVar 1.0
              y <- addBinVar 2.0
              pure (TestBinPair x y, [x, x, y, y])
          )
          (\(TestBinPair x y) sol -> (varBool sol x, varBool sol y))
  length topKSols === 4
  length (nub topKSols) === 4

  -- 3. Finite-coefficient validation rejects NaN / Inf before FFI.
  let nanRes :: Either String Double
      nanRes =
        withSolvedMILP
          HighsMinimize
          defaultSolverConfig
          (addContVar 0.0 1.0 (0.0 / 0.0))
          (\v sol -> varVal sol v)
      infRes :: Either String Double
      infRes =
        withSolvedMILP
          HighsMinimize
          defaultSolverConfig
          (addContVar 0.0 1.0 (1.0 / 0.0))
          (\v sol -> varVal sol v)
  case (nanRes, infRes) of
    (Left _, Left _) -> pure ()
    other -> annotate ("Expected Left for NaN/Inf objective, got " <> show other) >> failure

  -- 4. Typed MILP DSL combinators (LinExpr, OneHot, BilinearPairing, Implies, Mutex, EpigraphMax).
  let dslRes :: Either String (Bool, Bool, Bool, Bool, Double)
      dslRes =
        withSolvedMILP
          HighsMinimize
          defaultSolverConfig
          ( do
              a <- addBinVar 0.0
              b <- addBinVar 0.0
              c <- addBinVar 0.0
              d <- addBinVar 0.0
              w <- addBinVar 0.0
              z <- addContVar negInf posInf 1.0
              addOneHotConstr [a, b]
              addOneHotConstr [c, d]
              addImplies a c
              addMutex b d
              addBilinearPairing a c w
              linConst 1.0 .<=. (linVar b .+. linTerm 2.0 w)
              addEpigraphMax z [linConst (-5.0) .+. linTerm 3.0 a, linConst (-2.0)]
              pure (TestDSLHandles a b c d z)
          )
          (\(TestDSLHandles a b c d z) sol -> (varBool sol a, varBool sol b, varBool sol c, varBool sol d, varVal sol z))
  case dslRes of
    Left err -> annotate ("DSL MILP failed: " <> err) >> failure
    Right (va, vb, vc, vd, vz) -> do
      assert (va /= vb)
      assert (vc /= vd)
      assert (not va || vc)
      assert (not (vb && vd))
      let expectedZ = max (-5.0 + if va then 3.0 else 0.0) (-2.0)
      assert (abs (vz - expectedZ) < 1e-6)

  -- 5. ILP/Cost: GPU SFU F32 >= F64, Roofline negative-constant homomorphism,
  --    ixGatherInfo transpose/column & non-UNeg, 3-level LayoutHierarchical ALU flops.
  assert (icTranscFlopsF32 gpuILPCostModel >= icTranscFlopsF64 gpuILPCostModel)

  negC1 <- forAll (Gen.double (Range.linearFrac (-10.0) (-1.0)))
  negC2 <- forAll (Gen.double (Range.linearFrac (-10.0) (-1.0)))
  let rfRes :: Either String (Double, Double)
      rfRes =
        withSolvedMILP
          HighsMinimize
          defaultSolverConfig
          ( do
              x <- addContVar 1.0 1.0 0.0
              let expr = RoofMax [RoofConst negC1, RoofAdd [RoofConst negC2, RoofLinear (linTerm 0.5 x)]]
              v <- emitRooflineMILP 1.0 expr
              pure (TestRFHandles expr v)
          )
          (\(TestRFHandles expr v) sol -> (evalRoofline sol expr, varVal sol v))
  case rfRes of
    Left err -> annotate ("Roofline MILP failed: " <> err) >> failure
    Right (ev, milpV) -> assert (abs (ev - milpV) < 1e-6)

  let sh4 = six @(IxFin 4)
      sh44 = SIxProd sh4 sh4
      (transpPen, colPen, expPen) =
        withFresh emptyScope $ \bPair _ ->
          let vPair = RIxVar (nameOf bPair) sh44
              transpIx = RIxPair (RIxSnd vPair) (RIxFst vPair)
              (colP, expP) =
                withFresh emptyScope $ \b1D _ ->
                  let v1D = RIxVar (nameOf b1D) sh4
                      colIx = RIxPair v1D (RIxConst 0 sh4)
                      expIx = RIxFromOrd sh4 (mkUnOp UAbs (mkOrd v1D))
                   in ( snd (ixGatherInfo (nameId (nameOf b1D)) colIx),
                        snd (ixGatherInfo (nameId (nameOf b1D)) expIx)
                      )
           in (snd (ixGatherInfo (nameId (nameOf bPair)) transpIx), colP, expP)
  assert (transpPen >= 0.5)
  assert (colPen >= 0.5)
  assert (expPen >= 0.4)

  let hier3 =
        LayoutHierarchical
          [ LayoutLevelSpec [(0, 4), (1, 4)] (LayoutHilbert [0, 1] [] HilbertSkillingPow2),
            LayoutLevelSpec [(0, 2), (1, 2)] (LayoutMorton [0, 1] [] MortonCompact)
          ]
      hierFlops = layoutIndexAluFlops hier3
  -- Level 0 volume is 16 (6.0/16 = 0.375), Level 1 volume is 4 (3.0/4 = 0.75):
  -- total = 0.5 + 0.375 + 0.75 = 1.625 > 1.5 (old scanr1 (*) bug gave 1.34375).
  assert (hierFlops > 1.5)

  -- 6. ILP/Schedule: buildClusterGroupEdges on an in-place alias overwrite chain
  --    (cl0 writes d0, cl1 reads d0, cl2 writes d1 aliased to d0) must be acyclic
  --    with edges [(0,1), (0,2), (1,2)] and NO backward (2,1) edge!
  let sh8 = six @(IxFin 8)
      inX = mkInput @_ @Double "x_alias" sh8
      n0 = withFresh emptyScope $ \b _ -> mkFor sh8 b (mkIndex (sinkClosedNode inX) (RIxVar (nameOf b) sh8))
      n1 = withFresh emptyScope $ \b _ -> mkFor sh8 b (mkBinOp BAdd (mkIndex (sinkClosedNode n0) (RIxVar (nameOf b) sh8)) (mkLit (1.0 :: Double)))
      n2 = withFresh emptyScope $ \b _ -> mkFor sh8 b (mkBinOp BMul (mkIndex (sinkClosedNode n0) (RIxVar (nameOf b) sh8)) (mkLit (2.0 :: Double)))
      d0 = rawNodeDigest n0
      d1 = rawNodeDigest n1
      d2 = rawNodeDigest n2
      cl0 =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              mkClusterFor sc2 0 sh8 8 (sinkName (nameOf bIx))
                [SomeClusterBinding d0 (nameOf bSc) True 8 8 (mkIndex (sinkClosedNode inX) (RIxVar (sinkName (nameOf bIx)) sh8))]
      cl1 =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              mkClusterFor sc2 1 sh8 8 (sinkName (nameOf bIx))
                [SomeClusterBinding d1 (nameOf bSc) True 8 8 (mkBinOp BAdd (mkIndex (sinkClosedNode n0) (RIxVar (sinkName (nameOf bIx)) sh8)) (mkLit (1.0 :: Double)))]
      cl2 =
        withFresh emptyScope $ \bIx sc1 ->
          withFresh sc1 $ \bSc sc2 ->
            withExtVoid sc2 $
              mkClusterFor sc2 2 sh8 8 (sinkName (nameOf bIx))
                [SomeClusterBinding d2 (nameOf bSc) True 8 8 (mkBinOp BMul (mkIndex (sinkClosedNode n0) (RIxVar (sinkName (nameOf bIx)) sh8)) (mkLit (2.0 :: Double)))]
      aliases02 = either (error "alias failed") id (insertDigestAlias d2 d0 emptyDigestAliases)
      aliasEdges = sort (buildClusterGroupEdges aliases02 (: []) [cl0, cl1, cl2])
  -- All edges must strictly go forward (u < v): (0,1), (0,2), (1,2) (WAR from cl1 to cl2)
  assert (all (uncurry (<)) aliasEdges)
  assert ((0, 1) `elem` aliasEdges)
  assert ((1, 2) `elem` aliasEdges)

  -- Also verify scheduleClustersWavefront returns consistent wave map
  dagW <- forAll (genDag1DSpec 3 6)
  let rawW = compileDag1DSpec dagW
  cpW0 <- either (\e -> annotate e >> failure) pure (optimizeNodeILP (defaultCPUILPConfig {ilpExecMode = ExecMultiKernel}) defaultPlanConfig emptyDimEnv rawW)
  let outsW = Set.union (cpOutputDigests cpW0) (Map.keysSet (cpOutputSlices cpW0))
      wRes2 =
        scheduleClustersWavefront
          defaultPhase2Config
          (cpLayouts cpW0)
          (cpLayoutDims cpW0)
          True
          defaultSolverConfig
          outsW
          (cpAliases cpW0)
          (cpClusters cpW0)
      ordW = p2Clusters wRes2
      wavesW = maybe IM.empty id (p2Waves wRes2)
  IM.size wavesW === length ordW
  let edgesW = buildClusterGroupEdges (cpAliases cpW0) (: []) ordW
  forM_ edgesW $ \(u, v) -> do
    let wu = IM.findWithDefault (-1) (clusterId (ordW !! u)) wavesW
        wv = IM.findWithDefault (-1) (clusterId (ordW !! v)) wavesW
    assert (wu >= 0 && wv >= 0 && wu <= wv)

  -- 7. ILP/Remat: greedyRematTrace (K > 32) preserves caller outputs, handles
  --    external graph inputs, and produces a valid plan.
  let chainLen = 36 :: Int
      mkChainNode k prev =
        withFresh emptyScope $ \b _ ->
          mkFor
            sh8
            b
            ( mkBinOp
                BAdd
                (mkIndex (sinkClosedNode prev) (RIxVar (nameOf b) sh8))
                (mkLit (fromIntegral k :: Double))
            )
      chainNodes = scanl (\prev k -> mkChainNode k prev) (mkChainNode (0 :: Int) inX) [1 .. chainLen - 1]
      chainClusters =
        [ withFresh emptyScope $ \bIx sc1 ->
            withFresh sc1 $ \bSc sc2 ->
              let ixV = sinkName (nameOf bIx)
                  expr =
                    if k == 0
                      then mkBinOp BAdd (mkIndex (sinkClosedNode inX) (RIxVar ixV sh8)) (mkLit (0.0 :: Double))
                      else
                        mkBinOp
                          BAdd
                          (mkIndex (sinkClosedNode (chainNodes !! (k - 1))) (RIxVar ixV sh8))
                          (mkLit (fromIntegral k :: Double))
               in withExtVoid sc2 $
                    mkClusterFor sc2 k sh8 8 ixV [SomeClusterBinding (rawNodeDigest (chainNodes !! k)) (nameOf bSc) True 8 8 expr]
          | k <- [0 .. chainLen - 1]
        ]
      outDig = rawNodeDigest (last chainNodes)
      mRemat =
        rematerializeForBudgetWithWork
          IM.empty
          Map.empty
          Map.empty
          defaultSolverConfig
          64
          (Set.singleton outDig)
          emptyDigestAliases
          chainClusters
          1024
  case mRemat of
    Nothing -> pure () -- Already minimal (linear chain needs only 2 ping-pong slots)
    Just rr -> do
      -- Caller output cluster must never be duplicated
      let outCount = length [cl | cl <- rrClusters rr, outDig `elem` map (\(d, _, _) -> d) (clusterManifestOutputs cl)]
      outCount === 1
      assert (rrScratchBytes rr < 1024)

  -- 8. ILP/LoopModel:
  --    (a) Huge dimensions that overflow 64-bit Int produce valid finite CPU & GPU schedules.
  let hugeDims =
        ContractionDims
          { cdBatch = 64,
            cdM = 4096,
            cdN = 4096,
            cdK = 4096,
            cdScalarKind = SKFloat64,
            cdIsStandardSR = True,
            cdHasPrologue = False,
            cdHasEpilogue = False
          }
      p3CPU = Phase3Config (HWProfileCPU defaultCPUProfile) PrecisionRelaxedAssoc defaultSolverConfig
      p3A100 = Phase3Config (HWProfileGPU a100Profile) PrecisionAllowTF32 defaultSolverConfig
      p3A100IEEE = Phase3Config (HWProfileGPU a100Profile) PrecisionIEEE defaultSolverConfig
      cpuSchedHuge = solvePhase3CPUContraction p3CPU defaultCPUProfile hugeDims
      gpuSchedHuge = solvePhase3GPUContraction p3A100 a100Profile hugeDims
  either (\e -> annotate ("CPU huge-dim invalid: " <> e) >> failure) pure (validateClusterSchedule (HWProfileCPU defaultCPUProfile) (ClusterScheduleCPU cpuSchedHuge))
  either (\e -> annotate ("GPU huge-dim invalid: " <> e) >> failure) pure (validateClusterSchedule (HWProfileGPU a100Profile) (ClusterScheduleGPU gpuSchedHuge))

  --    (b) PrecisionIEEE forbids WMMA even on f16 ("half") on A100!
  let fp16Dims =
        ContractionDims
          { cdBatch = 1,
            cdM = 256,
            cdN = 256,
            cdK = 256,
            cdScalarKind = SKFloat16,
            cdIsStandardSR = True,
            cdHasPrologue = False,
            cdHasEpilogue = False
          }
      gpuFP16IEEE = solvePhase3GPUContraction p3A100IEEE a100Profile fp16Dims
  assert (not (scheduleUsesWMMA (ClusterScheduleGPU gpuFP16IEEE)))

  --    (c) GPU 2D transpose TopK produces distinct (non-duplicate) schedules.
  let transpEP =
        ElementwiseProfile
          { epDims = [128, 128],
            epScalarKind = SKFloat32,
            epFlopsPerElem = 1.0,
            epNumLoads = 1,
            epNumStores = 1,
            epHasTranspose = True,
            epHasInnerReduce = False,
            epHasStencil = False
          }
      gpuTranspTopK = map snd (solvePhase3GPUElementwiseTopK p3A100 a100Profile 6 transpEP)
  length gpuTranspTopK === length (nub gpuTranspTopK)

  --    (d) CPU 1D stencil emits 1-element cmsTileL1 (never 2-element [t, t]).
  let stencil1DEP =
        ElementwiseProfile
          { epDims = [1024],
            epScalarKind = SKFloat64,
            epFlopsPerElem = 3.0,
            epNumLoads = 3,
            epNumStores = 1,
            epHasTranspose = False,
            epHasInnerReduce = False,
            epHasStencil = True
          }
      cpuStencilTopK = map snd (solvePhase3CPUElementwiseTopK p3CPU defaultCPUProfile 4 stencil1DEP)
  forM_ cpuStencilTopK $ \sched ->
    assert (length (cmsTileL1 sched) <= 1)
