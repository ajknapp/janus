{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | High-level HiGHS Integer Linear Programming (ILP) graph optimization
-- backend for @Janus.Tensor@.
--
-- Inspired by van Balen, Keller, de Wolff, & McDonell, /Fusing Gathers with
-- Integer Linear Programming/ (arXiv:2407.13585), extended to optimize every
-- construct in @Janus.Tensor@ ('NFor', 'NReindex' Iso/Prism/Affine, 'NScan',
-- 'NAssocScan', 'NScatter', 'NRunAccum', 'NRunST', 'NContract' transpose
-- absorption & prologue/epilogue fusion, 'NKernelPrim', and zero-copy
-- 'NAnnotate'), plus Phase-2 exact minimum-peak-memory cluster scheduling.
module Janus.Tensor.Compile.ILP
  ( -- * Optimizer Tiers & Configuration
    ILPOptTier (..),
    ILPExecMode (..),
    ILPConfig (..),
    ilpConfigForTier,
    defaultILPConfig,
    greedyCPUILPConfig,
    defaultCPUILPConfig,
    fastCPUILPConfig,
    aggressiveCPUILPConfig,
    greedyGPUILPConfig,
    defaultGPUILPConfig,
    fastGPUILPConfig,
    aggressiveGPUILPConfig,
    defaultMemoryFirstILPConfig,

    -- * Re-exported Cost Models & Diagnostics
    ILPCostModel (..),
    cpuILPCostModel,
    gpuILPCostModel,
    memoryFirstILPCostModel,
    ILPStats (..),
    SomeRawNode (..),

    -- * Graph Optimization Entry Points
    optimizeNodeILP,
    optimizeToClusterPlan,
    planScratchBytesILP,

    -- * Multi-Output Direct-Write Entry Points (Reverse-Mode AD Sinks)
    optimizeMultiNodeILP,
    optimizeMultiToClusterPlan,
    planMultiScratchBytesILP,
  )
where

import qualified Data.IntMap.Strict as IM
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Janus.Backend.C.Hardware
  ( HardwareProfile (..),
    MathPrecisionPolicy (..),
    a100Profile,
    defaultCPUProfile,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    ILPStats (..),
    SomeClusterBinding (..),
    adjustClusterSTExtraScratch,
    clusterDeps,
    clusterId,
    clusterManifestOutputs,
    cseClusterForBindings,
    fuseAssocScanUnpacks,
    fuseRowLocalChains,
    matchRootDisjointSlices,
    pruneDeadClusterManifests,
    splitClusterPlanInvariant,
  )
import Janus.Tensor.Compile.Layout
  ( PadSpec (..),
    TensorLayout (..),
    colMajorLayout,
    layoutIsRowMajor,
    rowMajorLayout,
  )
import Janus.Tensor.Compile.Fuse (alphaCanonicalizeMulti, canonicalizeMultiForILP)
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    cpuILPCostModel,
    gpuILPCostModel,
    ilpCostModelFromHardware,
    memoryFirstILPCostModel,
  )
import Janus.Tensor.Compile.ILP.LoopModel
  ( Phase3Config (..),
    solvePhase3ForCluster,
  )
import Janus.Tensor.Compile.ILP.Model
  ( FusionGraph (..),
    ILPPhase1Config (..),
    Phase1Solution (..),
    SomeRawNode (..),
    extractFusionGraphMulti,
    solvePhase1Fusion,
    solvePhase1Greedy,
  )
import Janus.Tensor.Compile.ILP.Remat (RematResult (..), rematerializeForBudgetWithWork)
import Janus.Tensor.Compile.ILP.Schedule
  ( aggressivePhase2Config,
    defaultPhase2Config,
    evalTheoreticalLivePeakBytes,
    fastPhase2Config,
    scheduleClustersAndPackWithConfig,
    scheduleClustersWavefrontAndPackWithConfig,
  )
import Janus.Tensor.Compile.ILP.Solver (SolverConfig (..), defaultSolverConfig)
import Janus.Tensor.Compile.LoopSchedule
  ( scheduleIsTiled,
    scheduleIsVectorized,
    scheduleUsesWMMA,
  )
import Janus.Tensor.Compile.Schedule (align64)
import Janus.Tensor.Compile.CSE (CSEAnyNode (..), cseMultiRawNodes)
import Janus.Tensor.Contract.Hypergraph (CostModel (..))
import Janus.Tensor.Contract.Plan (PlanConfig (..))
import Janus.Tensor.Contract.Recognize (lowerUnaryContracts, recognizeContractions)
import Janus.Tensor.IR
  ( Digest,
    HExprArgs (..),
    IxExpr (..),
    RawExpr (..),
    RawNode (..),
    STProgram (..),
    STStmt (..),
    iterStateInputName,
    iterStepInputName,
    mkLet,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index (DimEnv, IxIso (..), SIx (..), sixEvalSize)
import System.IO.Unsafe (unsafePerformIO)

data SomeBindLet where
  SomeBindLet :: (TensorScalar b) => !(RawExpr b) -> SomeBindLet

-- | Optimization tier governing solver budgets, optimality gaps, and
-- search depth. 'ILPTierGreedy' skips HiGHS completely and decodes the
-- deterministic greedy fusion + packing plan directly into 'ClusterPlan'.
data ILPOptTier
  = -- | Zero-solver deterministic greedy vertical fusion + topo-order packing.
    ILPTierGreedy
  | -- | Interactive / JIT tier (deterministic 500-node cap, 1% MIP gap).
    ILPTierFast
  | -- | Default balanced tier (deterministic 2000-node cap, 0.01% MIP gap).
    ILPTierBalanced
  | -- | AOT / peak-performance tier (10000-node cap, 0.001% MIP gap, 2D
    -- strip-packing, wider horizontal fusion, top-K contraction co-scoring).
    ILPTierAggressive
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

-- | Target execution model informing Phase-1 barrier cost and Phase-2
-- wavefront vs. serial packing.
data ILPExecMode
  = -- | Single cooperative grid kernel with explicit barriers (CPU Argobots grid
    -- and CUDA single-kernel cooperative mode).
    ExecGrid
  | -- | Separate per-cluster kernel launches (standard CUDA multi-kernel mode).
    ExecMultiKernel
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

data ILPConfig = ILPConfig
  { ilpOptTier :: !ILPOptTier,
    ilpExecMode :: !ILPExecMode,
    ilpCostModel :: !ILPCostModel,
    -- | When 'True', automatically calibrate the Phase-1 cost model from
    -- 'ilpHardwareProfile' via 'ilpCostModelFromHardware' (set to 'False' for
    -- custom models like 'memoryFirstILPCostModel').
    ilpAutoCalibrateCostModel :: !Bool,
    ilpHardwareProfile :: !HardwareProfile,
    ilpPrecisionPolicy :: !MathPrecisionPolicy,
    -- | Wall-clock safety ceiling (ms); @<= 0@ disables wall-clock cutoff so
    -- termination depends strictly on deterministic node\/iteration limits.
    ilpTimeLimitMs :: !Int,
    -- | Deterministic HiGHS branch-and-bound node cap (@mip_max_nodes@).
    ilpMaxMipNodes :: !(Maybe Int),
    -- | Deterministic HiGHS simplex iteration cap (@simplex_iteration_limit@).
    ilpMaxSimplexIters :: !(Maybe Int),
    ilpMipRelGap :: !Double,
    ilpThreads :: !Int,
    ilpRecognizeContractions :: !Bool,
    ilpEnableHorizontalFusion :: !Bool,
    ilpEnableDiagonalFusion :: !Bool,
    ilpEnableLayoutOpt :: !Bool,
    ilpEnableLoopSchedule :: !Bool,
    ilpEnablePeakMemSchedule :: !Bool,
    ilpMaxClusterSize :: !Int,
    ilpMaxHorizDegree :: !Int,
    ilpTargetCUDA :: !Bool,
    ilpUseParallel :: !Bool,
    -- | Optional scratchpad memory budget (bytes). When @Just budget@ and the
    -- Phase-2 schedule exceeds @budget@, runs Checkmate-style HiGHS MILP
    -- activation checkpointing/rematerialization to trade recomputation for
    -- strictly lower peak scratchpad memory.
    ilpMemoryBudgetBytes :: !(Maybe Int),
    ilpFallbackOnTimeout :: !Bool
  }
  deriving stock (Eq, Ord, Show)

-- | Build an 'ILPConfig' calibrated for a target 'HardwareProfile' and
-- 'ILPOptTier'.
ilpConfigForTier :: HardwareProfile -> ILPOptTier -> ILPConfig
ilpConfigForTier hw tier =
  let isGpu = case hw of
        HWProfileGPU _ -> True
        HWProfileCPU _ -> False
      base =
        ILPConfig
          { ilpOptTier = tier,
            ilpExecMode = if isGpu then ExecMultiKernel else ExecGrid,
            ilpCostModel = if isGpu then gpuILPCostModel else cpuILPCostModel,
            ilpAutoCalibrateCostModel = True,
            ilpHardwareProfile = hw,
            ilpPrecisionPolicy = PrecisionRelaxedAssoc,
            ilpTimeLimitMs = 5000,
            ilpMaxMipNodes = Just 2000,
            ilpMaxSimplexIters = Just 100000,
            ilpMipRelGap = 1.0e-4,
            ilpThreads = 1,
            ilpRecognizeContractions = True,
            ilpEnableHorizontalFusion = True,
            ilpEnableDiagonalFusion = True,
            ilpEnableLayoutOpt = True,
            ilpEnableLoopSchedule = True,
            ilpEnablePeakMemSchedule = True,
            ilpMaxClusterSize = 16,
            ilpMaxHorizDegree = 16,
            ilpTargetCUDA = isGpu,
            ilpUseParallel = True,
            ilpMemoryBudgetBytes = Nothing,
            ilpFallbackOnTimeout = True
          }
   in case tier of
        ILPTierGreedy ->
          base
            { ilpTimeLimitMs = 0,
              ilpMaxMipNodes = Nothing,
              ilpMaxSimplexIters = Nothing,
              ilpEnableHorizontalFusion = False,
              ilpEnableDiagonalFusion = False,
              ilpEnableLayoutOpt = False,
              ilpEnableLoopSchedule = False,
              ilpEnablePeakMemSchedule = False
            }
        ILPTierFast ->
          base
            { ilpTimeLimitMs = 2000,
              ilpMaxMipNodes = Just 500,
              ilpMaxSimplexIters = Just 30000,
              ilpMipRelGap = 1.0e-2,
              ilpMaxHorizDegree = 8
            }
        ILPTierBalanced ->
          base
            { ilpTimeLimitMs = 5000,
              ilpMaxMipNodes = Just 2000,
              ilpMaxSimplexIters = Just 100000,
              ilpMipRelGap = 1.0e-4,
              ilpMaxHorizDegree = 16
            }
        ILPTierAggressive ->
          base
            { ilpTimeLimitMs = 20000,
              ilpMaxMipNodes = Just 10000,
              ilpMaxSimplexIters = Just 500000,
              ilpMipRelGap = 1.0e-5,
              ilpMaxClusterSize = 24,
              ilpMaxHorizDegree = 24
            }

greedyCPUILPConfig :: ILPConfig
greedyCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierGreedy

defaultCPUILPConfig :: ILPConfig
defaultCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierBalanced

fastCPUILPConfig :: ILPConfig
fastCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierFast

aggressiveCPUILPConfig :: ILPConfig
aggressiveCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierAggressive

greedyGPUILPConfig :: ILPConfig
greedyGPUILPConfig = ilpConfigForTier (HWProfileGPU a100Profile) ILPTierGreedy

defaultGPUILPConfig :: ILPConfig
defaultGPUILPConfig = ilpConfigForTier (HWProfileGPU a100Profile) ILPTierBalanced

fastGPUILPConfig :: ILPConfig
fastGPUILPConfig = ilpConfigForTier (HWProfileGPU a100Profile) ILPTierFast

aggressiveGPUILPConfig :: ILPConfig
aggressiveGPUILPConfig = ilpConfigForTier (HWProfileGPU a100Profile) ILPTierAggressive

defaultMemoryFirstILPConfig :: ILPConfig
defaultMemoryFirstILPConfig =
  defaultCPUILPConfig
    { ilpCostModel = memoryFirstILPCostModel,
      ilpAutoCalibrateCostModel = False
    }

defaultILPConfig :: ILPConfig
defaultILPConfig = defaultCPUILPConfig

-- | Optimize a 'RawNode' DAG using HiGHS ILP, returning @Left err@ if the
-- solver fails or times out without a feasible solution.
optimizeNodeILP ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode i a ->
  Either String ClusterPlan
optimizeNodeILP cfg planCfg dEnv raw0 =
  optimizeMultiNodeILP cfg planCfg dEnv [SomeRawNode raw0]

data PlanCacheKey = PlanCacheKey
  { pckRoots :: ![Digest],
    pckDimEnv :: !DimEnv,
    pckILPConfig :: !ILPConfig,
    pckCostModelName :: !Text.Text,
    pckCostMemWeight :: !Double,
    pckMaxMemBytes :: !(Maybe Double),
    pckExactThresh :: !Int,
    pckTopK :: !Int,
    pckRestarts :: !Int
  }
  deriving stock (Eq, Ord)

-- | Thread-safe two-generation bounded deterministic cache of solved
-- 'ClusterPlan's so repeated compilations avoid redundant HiGHS solves
-- without full-cache thrashing.
clusterPlanCacheRef :: IORef (Map.Map PlanCacheKey ClusterPlan, Map.Map PlanCacheKey ClusterPlan)
clusterPlanCacheRef = unsafePerformIO (newIORef (Map.empty, Map.empty))
{-# NOINLINE clusterPlanCacheRef #-}

lookupOrComputePlan ::
  PlanCacheKey ->
  Either String ClusterPlan ->
  Either String ClusterPlan
lookupOrComputePlan key compute = unsafePerformIO $ do
  (cur, prev) <- readIORef clusterPlanCacheRef
  case Map.lookup key cur of
    Just hit -> pure (Right hit)
    Nothing ->
      case Map.lookup key prev of
        Just hit -> do
          atomicModifyIORef' clusterPlanCacheRef $ \(c, p) ->
            let c' = Map.insert key hit c
             in c' `seq` ((c', p), ())
          pure (Right hit)
        Nothing ->
          case compute of
            Left err -> pure (Left err)
            Right plan -> plan `seq` do
              atomicModifyIORef' clusterPlanCacheRef $ \(c, p) ->
                let nextPair =
                      if Map.size c >= 256
                        then (Map.singleton key plan, c)
                        else (Map.insert key plan c, p)
                 in nextPair `seq` (nextPair, ())
              pure (Right plan)
{-# NOINLINE lookupOrComputePlan #-}

-- | Optimize a multi-output 'RawNode' DAG (e.g., reverse-mode AD
-- @[loss, dW_1, ..., dW_L]@) jointly using HiGHS ILP. All requested outputs are
-- kept manifest and written directly to caller-owned output buffers (occupying
-- zero scratchpad bytes).
optimizeMultiNodeILP ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  Either String ClusterPlan
optimizeMultiNodeILP _ _ _ [] = Left "optimizeMultiNodeILP: empty output root list"
optimizeMultiNodeILP cfg planCfg0 dEnv roots0 =
  let planCfg =
        case (ilpMemoryBudgetBytes cfg, pcMaxMemoryBytes planCfg0) of
          (Just b, Nothing) -> planCfg0 {pcMaxMemoryBytes = Just (fromIntegral b)}
          _ -> planCfg0
      cacheKey =
        PlanCacheKey
          { pckRoots = [rawNodeDigest n | SomeRawNode n <- roots0],
            pckDimEnv = dEnv,
            pckILPConfig = cfg,
            pckCostModelName = cmName (pcCostModel planCfg),
            pckCostMemWeight = cmMemoryWeight (pcCostModel planCfg),
            pckMaxMemBytes = pcMaxMemoryBytes planCfg,
            pckExactThresh = pcExactThreshold planCfg,
            pckTopK = pcTopK planCfg,
            pckRestarts = pcNumGreedyRestarts planCfg
          }
   in lookupOrComputePlan cacheKey (optimizeMultiNodeILPUncached cfg planCfg dEnv roots0)

optimizeMultiNodeILPUncached ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  Either String ClusterPlan
optimizeMultiNodeILPUncached cfg planCfg dEnv roots0 = do
  let rootsCan = canonicalizeMultiForILP roots0
      rootsRec =
        [ let nRec =
                lowerUnaryContracts $
                  if ilpRecognizeContractions cfg
                    then recognizeContractions nCan
                    else nCan
           in CSEAnyNode nRec
          | SomeRawNode nCan <- rootsCan
        ]
      roots1 = alphaCanonicalizeMulti [SomeRawNode n | CSEAnyNode n <- cseMultiRawNodes rootsRec]
      isGreedy = ilpOptTier cfg == ILPTierGreedy
      solverCfg =
        defaultSolverConfig
          { scTimeLimitMs = ilpTimeLimitMs cfg,
            scMaxMipNodes = ilpMaxMipNodes cfg,
            scMaxSimplexIters = ilpMaxSimplexIters cfg,
            scMipRelGap = ilpMipRelGap cfg,
            scThreads = ilpThreads cfg,
            scQuiet = True
          }
      effHw = case (ilpTargetCUDA cfg, ilpHardwareProfile cfg) of
        (True, HWProfileCPU _) -> HWProfileGPU a100Profile
        (False, HWProfileGPU _) -> HWProfileCPU defaultCPUProfile
        (_, hw) -> hw
      effCostModel =
        if ilpAutoCalibrateCostModel cfg
          then ilpCostModelFromHardware effHw
          else ilpCostModel cfg
      p1Cfg =
        ILPPhase1Config
          { p1CostModel = effCostModel,
            p1HardwareProfile = effHw,
            p1SolverConfig = solverCfg,
            p1EnableHorizontal = not isGreedy && ilpEnableHorizontalFusion cfg,
            p1EnableDiagonal = not isGreedy && ilpEnableDiagonalFusion cfg,
            p1EnableLayoutOpt = not isGreedy && ilpEnableLayoutOpt cfg,
            p1EnableTriangleCuts = not isGreedy && ilpOptTier cfg /= ILPTierFast,
            p1ContractTopK = case ilpOptTier cfg of
              ILPTierGreedy -> 1
              ILPTierFast -> 1
              ILPTierBalanced -> 3
              ILPTierAggressive -> 6,
            p1MaxClusterSize = ilpMaxClusterSize cfg,
            p1MaxHorizDegree = ilpMaxHorizDegree cfg,
            p1TargetCUDA = ilpTargetCUDA cfg,
            p1UseParallel = ilpUseParallel cfg,
            p1SyncPenalty =
              if ilpExecMode cfg == ExecGrid && ilpUseParallel cfg
                then if ilpTargetCUDA cfg then 4.0e-6 else 2.5e-6
                else 0.0
          }
      fg = extractFusionGraphMulti p1Cfg planCfg dEnv roots1
      rawDigs = [resolveAlias (fgAliases fg) (rawNodeDigest n) | SomeRawNode n <- roots1]
      -- Also alias pre-contraction-recognition root digests to their resolved digests
      recRootAliases =
        Map.fromList
          [ (rawNodeDigest n0, d1)
            | (SomeRawNode n0, d1) <- zip roots0 rawDigs,
              rawNodeDigest n0 /= d1
          ]
      allAliases = Map.union recRootAliases (fgAliases fg)
      rootDig = case rawDigs of (d : _) -> d; [] -> error "optimizeMultiNodeILP: impossible"
      outDigSet = Set.fromList rawDigs
  p1Sol <-
    if isGreedy
      then solvePhase1Greedy p1Cfg fg
      else solvePhase1Fusion p1Cfg fg
  let layouts0 = p1Layouts p1Sol
      layoutDims0 = p1LayoutDims p1Sol
      clustersPruned = map cseClusterForBindings (pruneDeadClusterManifests allAliases outDigSet (p1Clusters p1Sol))
      clustersIterPlanned = map (planClusterIterate cfg planCfg dEnv) clustersPruned
      -- All cluster-level zero-copy / fusion rewrites run STRICTLY BEFORE Phase 2
      -- so Phase 2 schedules and packs the final clusters ONCE (including under
      -- memory budgets!) without any second re-pack pass.
      (clustersDPS, outputSlices) =
        eliminateRootSlicePacks dEnv allAliases layouts0 rawDigs outDigSet clustersIterPlanned
      directOutDigSet = Set.union outDigSet (Map.keysSet outputSlices)
      (allAliasesTr, layouts, layoutDims, clustersTr) =
        eliminateLayoutMatchingTransposes dEnv allAliases layouts0 layoutDims0 directOutDigSet clustersDPS
      clustersAU = fuseAssocScanUnpacks allAliasesTr directOutDigSet clustersTr
      clustersRL = fuseRowLocalChains dEnv allAliasesTr layouts layoutDims directOutDigSet clustersAU
      handoffs = findInPlaceSTHandoffs allAliasesTr layouts layoutDims directOutDigSet clustersRL
      allAliasesFinal = Map.union handoffs allAliasesTr
      clustersPreP2 = map (adjustClusterSTExtraScratch dEnv allAliasesFinal layouts layoutDims) clustersRL
      p2Cfg = case ilpOptTier cfg of
        ILPTierGreedy -> fastPhase2Config
        ILPTierFast -> fastPhase2Config
        ILPTierBalanced -> defaultPhase2Config
        ILPTierAggressive -> aggressivePhase2Config
      useWavePack =
        ilpExecMode cfg == ExecGrid
          && isNothing (ilpMemoryBudgetBytes cfg)
          && (ilpTargetCUDA cfg || planNeedsMultiThreadGrid clustersPreP2)
      (orderedHandoff, slotMapH, extraOffsH, totalScratchH) =
        (if useWavePack then scheduleClustersWavefrontAndPackWithConfig else scheduleClustersAndPackWithConfig)
          p2Cfg
          layouts
          layoutDims
          (not isGreedy && ilpEnablePeakMemSchedule cfg)
          solverCfg
          directOutDigSet
          allAliasesFinal
          clustersPreP2
      -- Optional Checkmate-style activation checkpointing / rematerialization
      (finalClusters, finalSlotMap, finalStepSlots, finalExtraOffs, finalScratch, nRemats) =
        case ilpMemoryBudgetBytes cfg of
          Just budget ->
            case rematerializeForBudgetWithWork (p1ClusterWork p1Sol) layouts layoutDims solverCfg budget directOutDigSet allAliasesFinal orderedHandoff totalScratchH of
              Just rr ->
                (rrClusters rr, rrFallbackSlots rr, rrStepSlots rr, rrExtraOffsets rr, rrScratchBytes rr, rrNumRemats rr)
              Nothing ->
                (orderedHandoff, slotMapH, IM.empty, extraOffsH, totalScratchH, 0)
          Nothing ->
            (orderedHandoff, slotMapH, IM.empty, extraOffsH, totalScratchH, 0)
      numManifest =
        length
          [ ()
            | cl <- orderedHandoff,
              (d, _, _) <- clusterManifestOutputs cl,
              not (Set.member (resolveAlias allAliasesFinal d) directOutDigSet)
          ]
      p3Cfg =
        Phase3Config
          { p3Hardware = effHw,
            p3Precision = ilpPrecisionPolicy cfg,
            p3SolverConfig =
              solverCfg
                { scTimeLimitMs = if ilpTimeLimitMs cfg <= 0 then 0 else min 1000 (max 20 (ilpTimeLimitMs cfg `div` 4)),
                  scMaxMipNodes = fmap (max 100 . (`div` 4)) (ilpMaxMipNodes cfg),
                  scMaxSimplexIters = fmap (max 5000 . (`div` 4)) (ilpMaxSimplexIters cfg),
                  scMipRelGap = 1.0e-3
                }
          }
      schedules =
        if isGreedy || not (ilpEnableLoopSchedule cfg)
          then IM.empty
          else
            IM.fromList
              [ (clusterId cl, solvePhase3ForCluster p3Cfg dEnv cl)
                | cl <- finalClusters
              ]
      nTiled = length [() | s <- IM.elems schedules, scheduleIsTiled s]
      nVec = length [() | s <- IM.elems schedules, scheduleIsVectorized s]
      nWmma = length [() | s <- IM.elems schedules, scheduleUsesWMMA s]
      theoLivePeak = evalTheoreticalLivePeakBytes layouts layoutDims directOutDigSet allAliasesFinal finalClusters
      estFlops = p1EstTotalFlops p1Sol
      estBytes = p1EstMemoryBytes p1Sol
      estAI = if estBytes > 0.0 then estFlops / estBytes else 0.0
      stats =
        ILPStats
          { isNumIRNodes = IM.size (fgNodes fg),
            isNumClusters = length finalClusters,
            isNumManifestBuffers = numManifest,
            isNumInlinedEdges = p1NumInlined p1Sol,
            isNumFusedEdges = p1NumFused p1Sol,
            isPhase1Objective = p1Objective p1Sol,
            isPhase1SolveTimeMs = p1SolveTimeMs p1Sol,
            isPhase1MipGap = p1MipGap p1Sol,
            isPhase1Cols = p1NumCols p1Sol,
            isPhase1Rows = p1NumRows p1Sol,
            isPhase1Optimal = p1IsOptimal p1Sol,
            isPhase2PeakBytes = finalScratch,
            isTheoreticalLivePeakBytes = theoLivePeak,
            isEstTotalFlops = estFlops,
            isEstMemoryBytes = estBytes,
            isEstFlopsPerByte = estAI,
            isNumRematClusters = nRemats,
            isNumNonDefaultLayouts =
              length
                [ ()
                  | (d, lay) <- Map.toList layouts,
                    let dims = Map.findWithDefault [] d layoutDims,
                    not (layoutIsRowMajor (length dims) lay)
                ],
            isNumTiledClusters = nTiled,
            isNumVectorizedClusters = nVec,
            isNumWMMAClusters = nWmma,
            isUsedFallback = False
          }
  pure
    ClusterPlan
      { cpRootDigest = rootDig,
        cpOutputList = rawDigs,
        cpOutputDigests = outDigSet,
        cpOutputSlices = outputSlices,
        cpAliases = allAliasesFinal,
        cpClusters = finalClusters,
        cpSlots = finalSlotMap,
        cpStepSlots = finalStepSlots,
        cpExtraOffsets = finalExtraOffs,
        cpLayouts = layouts,
        cpLayoutDims = layoutDims,
        cpSchedules = schedules,
        cpHardware = Just effHw,
        cpScratchBytes = finalScratch,
        cpIsStatic = fgAllStatic fg,
        cpIsWavePacked = useWavePack && nRemats == 0,
        cpStats = stats
      }
  where
    planNeedsMultiThreadGrid :: [FusedCluster] -> Bool
    planNeedsMultiThreadGrid = any clNeedsPar
      where
        clNeedsPar = \case
          ClusterFor {cfNumElems = n} -> n >= 1024
          ClusterRowLocal {crlOuterDim = o, crlInnerDim = i} -> o * i >= 1024
          ClusterAssocScan {casNumElems = n} -> n >= 1024
          ClusterScatter {cscSrcElems = n} -> n >= 1024
          ClusterRunAccum {craNumElems = n} -> n >= 1024
          ClusterContract {ccOutElems = n, ccExtraScratchBytes = ex} -> n >= 1024 || ex >= 16384
          ClusterRunST {crstNumElems = n} -> n >= 1024
          ClusterRunSTMulti {crsmExtraScratchBytes = ex} -> ex >= 16384
          ClusterIterate {citStepPrePlan = mPre, citStepLoopPlan = mLp} ->
            maybe False (planNeedsMultiThreadGrid . cpClusters) mPre
              || maybe False (planNeedsMultiThreadGrid . cpClusters) mLp
          _ -> False
    resolveAlias aliases d =
      case Map.lookup d aliases of
        Just d' | d' /= d -> resolveAlias aliases d'
        _ -> d

    eliminateRootSlicePacks de aliases lays rDigs oDigSet clusters0 =
      let rootCounts = foldl' (\m d -> Map.insertWith (+) d (1 :: Int) m) Map.empty rDigs
          step (cls, slicesAcc) (outIdx, outDig)
            | Map.lookup outDig rootCounts /= Just 1 = (cls, slicesAcc)
            | Map.member outDig lays = (cls, slicesAcc)
            | otherwise =
                let allDepsOther cid =
                      Set.unions [clusterDeps aliases c | c <- cls, clusterId c /= cid]
                    producedOther cid =
                      Map.fromList
                        [ (resolveAlias aliases d, (nEl, eB))
                          | c <- cls,
                            clusterId c /= cid,
                            (d, nEl, eB) <- clusterManifestOutputs c
                        ]
                 in case [c | c <- cls, [(d, _, _)] <- [clusterManifestOutputs c], resolveAlias aliases d == outDig] of
                      [ClusterFor cid _ nElems ixVar bindings]
                        | not (Set.member outDig (allDepsOther cid)),
                          Just (rootEB, SomeBindLet wrappedE) <- extractSingleRootExpr aliases outDig bindings,
                          Just rawSlices <- matchRootDisjointSlices de nElems ixVar wrappedE,
                          let prodMap = producedOther cid,
                          let resolvedSlices = [(resolveAlias aliases d, off, cnt) | (d, off, cnt) <- rawSlices],
                          let sliceDigs = [d | (d, _, _) <- resolvedSlices],
                          length sliceDigs == Set.size (Set.fromList sliceDigs),
                          all
                            ( \(d, off, cnt) ->
                                Map.lookup d prodMap == Just (cnt, rootEB)
                                  && Map.notMember d lays
                                  && not (Set.member d oDigSet)
                                  && Map.notMember d slicesAcc
                                  && ((off * rootEB) `mod` 16 == 0 || cnt == 1)
                            )
                            resolvedSlices ->
                            let cls' = filter (\c -> clusterId c /= cid) cls
                                slicesAcc' =
                                  foldl'
                                    (\m (d, off, _) -> Map.insert d (outIdx, off * rootEB) m)
                                    slicesAcc
                                    resolvedSlices
                             in (cls', slicesAcc')
                      _ -> (cls, slicesAcc)
       in foldl' step (clusters0, Map.empty) (zip [0 :: Int ..] rDigs)

    extractSingleRootExpr aliases targetDig bs = go [] bs
      where
        go _ [] = Nothing
        go lets (SomeClusterBinding d sv isMan _ eB ex : rest)
          | isMan && resolveAlias aliases d == targetDig && null [() | SomeClusterBinding _ _ True _ _ _ <- rest] =
              Just (eB, SomeBindLet (foldr (\(v, SomeBindLet rhs) acc -> mkLet v rhs acc) ex (reverse lets)))
          | not isMan = go ((sv, SomeBindLet ex) : lets) rest
          | otherwise = Nothing

    eliminateLayoutMatchingTransposes ::
      DimEnv ->
      Map.Map Digest Digest ->
      Map.Map Digest TensorLayout ->
      Map.Map Digest [Int] ->
      Set.Set Digest ->
      [FusedCluster] ->
      (Map.Map Digest Digest, Map.Map Digest TensorLayout, Map.Map Digest [Int], [FusedCluster])
    eliminateLayoutMatchingTransposes de aliases0 lays0 lDims0 dOutSet clusters0 =
      let producedSet =
            Set.fromList
              [ resolveAlias aliases0 d
                | cl <- clusters0,
                  (d, _, _) <- clusterManifestOutputs cl
              ]
          -- Classify effective 2D unpadded layout: Just False = row-major [0,1],
          -- Just True = col-major [1,0], Nothing = padded/other.
          classify2D lays lDims aliases dig =
            case (Map.lookup dig lays, Map.lookup dig lDims) of
              (Just (LayoutStrided [0, 1] pads), Just [_, _]) | all (== PadNone) (take 2 pads) -> Just False
              (Just (LayoutStrided [1, 0] pads), Just [_, _]) | all (== PadNone) (take 2 pads) -> Just True
              (Just _, _) -> Nothing
              _ ->
                let d = resolveAlias aliases dig
                 in case (Map.lookup d lays, Map.lookup d lDims) of
                      (Just (LayoutStrided [0, 1] pads), Just [_, _]) | all (== PadNone) (take 2 pads) -> Just False
                      (Just (LayoutStrided [1, 0] pads), Just [_, _]) | all (== PadNone) (take 2 pads) -> Just True
                      (Just _, _) -> Nothing
                      _ -> Just False
          isPureSwap2D :: forall k. Int -> IxExpr k -> Bool
          isPureSwap2D ixVar = goIx
            where
              isFstV :: forall m. IxExpr m -> Bool
              isFstV = \case
                RIxFst (RIxVar v _) -> v == ixVar
                RIxTag _ a -> isFstV a
                RIxUntag a -> isFstV a
                RIxApplyIso (IsoRefl _) a -> isFstV a
                _ -> False
              isSndV :: forall m. IxExpr m -> Bool
              isSndV = \case
                RIxSnd (RIxVar v _) -> v == ixVar
                RIxTag _ a -> isSndV a
                RIxUntag a -> isSndV a
                RIxApplyIso (IsoRefl _) a -> isSndV a
                _ -> False
              goIx :: forall m. IxExpr m -> Bool
              goIx = \case
                RIxApplyIso (IsoSwap _ _) (RIxVar v _) -> v == ixVar
                RIxPair a b -> isSndV a && isFstV b
                RIxTag _ a -> goIx a
                RIxUntag a -> goIx a
                RIxApplyIso (IsoRefl _) a -> goIx a
                _ -> False
          step (al, ls, lds, revKept) cl =
            case cl of
              ClusterFor _ (SIxProd sA sB) _ ixVar [SomeClusterBinding dstDig _ True _ _ (EIndex _ srcN ix)]
                | isPureSwap2D ixVar ix,
                  SIxProd sSrc0 sSrc1 <- rawNodeShape srcN,
                  let rDst = sixEvalSize de sA
                      cDst = sixEvalSize de sB
                      dstCanon = resolveAlias al dstDig
                      srcDig = rawNodeDigest srcN
                      srcCanon = resolveAlias al srcDig,
                  sixEvalSize de sSrc0 == cDst && sixEvalSize de sSrc1 == rDst,
                  not (Set.member dstCanon dOutSet),
                  Set.member srcCanon producedSet,
                  srcCanon /= dstCanon,
                  Map.notMember dstDig al,
                  Just srcIsCol <- classify2D ls lds al srcDig,
                  Just dstIsCol <- classify2D ls lds al dstDig,
                  srcIsCol /= dstIsCol ->
                    let dstExplicitLay = if dstIsCol then colMajorLayout 2 else rowMajorLayout 2
                        al' = Map.insert dstDig srcCanon al
                        ls' = Map.insert dstDig dstExplicitLay ls
                        lds' = Map.insert dstDig [rDst, cDst] lds
                     in (al', ls', lds', revKept)
              _ -> (al, ls, lds, cl : revKept)
          (alF, lsF, ldsF, revF) = foldl' step (aliases0, lays0, lDims0, []) clusters0
       in (alF, lsF, ldsF, reverse revF)

    findInPlaceSTHandoffs aliases0 lays lDims dOutSet ordered =
      let hasNonDefaultLay dig =
            case (Map.lookup dig lays, Map.lookup dig lDims) of
              (Just lay, Just dims) -> not (layoutIsRowMajor (length dims) lay)
              _ ->
                let d = resolveAlias aliases0 dig
                 in case (Map.lookup d lays, Map.lookup d lDims) of
                      (Just lay, Just dims) -> not (layoutIsRowMajor (length dims) lay)
                      _ -> Map.member d lays
          consumerCounts =
            foldl'
              (\m cl -> foldl' (\acc d -> Map.insertWith (+) d (1 :: Int) acc) m (Set.toList (clusterDeps aliases0 cl)))
              Map.empty
              ordered
          producedMap =
            Map.fromList
              [ (resolveAlias aliases0 d, (nEl, eB))
                | cl <- ordered,
                  (d, nEl, eB) <- clusterManifestOutputs cl
              ]
          step acc cl = case cl of
            ClusterRunST {crstDigest = digV0, crstManifest = True, crstPostBindings = postBs, crstNumElems = nV, crstElemBytes = ebV, crstProgram = STProgram stms resId, crstInlinedInits = inits}
              | IM.notMember resId inits ->
                  let curAliases = Map.union acc aliases0
                      digV = resolveAlias curAliases digV0
                      resAllocs = [(tid, rawNodeDigest initN) | STNewMTab tid _ initN <- stms, tid == resId]
                   in case resAllocs of
                        [(_, initDigRaw)]
                          | not (hasNonDefaultLay digV) ->
                              let digU = resolveAlias curAliases initDigRaw
                                  digU0 = resolveAlias aliases0 initDigRaw
                               in if digU /= digV
                                    && Map.notMember digU acc
                                    && Map.lookup digU0 producedMap == Just (nV, ebV)
                                    && not (Set.member digU dOutSet)
                                    && not (hasNonDefaultLay digU)
                                    && Map.lookup digU0 consumerCounts == Just 1
                                    && countDigestRefsInST stms aliases0 digU0 == 1
                                    && countDigestRefsInBindings postBs aliases0 digU0 == 0
                                    && resolveAlias curAliases digV /= digU
                                    then Map.insert digU digV acc
                                    else acc
                        _ -> acc
            _ -> acc
       in foldl' step Map.empty ordered

    countDigestRefsInBindings bs aliases targetD =
      sum [countDigestRefsInExpr aliases targetD ex | SomeClusterBinding _ _ _ _ _ ex <- bs]

    countDigestRefsInExpr aliases targetD = goE
      where
        hit d = if resolveAlias aliases d == targetD then (1 :: Int) else 0
        goST = \case
          STNewRef _ e -> goE e
          STWriteRef _ e -> goE e
          STNewMTab _ _ initN -> hit (rawNodeDigest initN)
          STWriteMTab _ _ ix e -> goIx ix + goE e
          STAtomicAddMTab _ _ ix e -> goIx ix + goE e
          STFor _ _ body -> sum (map goST body)
          STParFor _ _ body -> sum (map goST body)
          STWhile c body -> goE c + sum (map goST body)
          STWhen c body -> goE c + sum (map goST body)
          STReduce _ _ _ e _ -> goE e
          STContractUpdate {} -> 0
        goE :: RawExpr b -> Int
        goE = \case
          EIndex _ n ix -> hit (rawNodeDigest n) + goIx ix
          EOrd _ ix -> goIx ix
          EUnOp _ _ x -> goE x
          EBinOp _ _ x y -> goE x + goE y
          ECmp _ _ x y -> goE x + goE y
          ESelect _ c t f -> goE c + goE t + goE f
          EIf _ c t f -> goE c + goE t + goE f
          ELet _ _ r b -> goE r + goE b
          ECast _ x -> goE x
          ERealPart _ x -> goE x
          EImagPart _ x -> goE x
          EMkComplex _ r i -> goE r + goE i
          EReduce _ _ _ _ b -> goE b
          EScalarPrim _ _ args -> goH args
          EAnnotate _ _ x -> goE x
          EReadMTab _ _ _ ix -> goIx ix
          ERunSTScalar _ (STProgram body r) -> sum (map goST body) + goE r
          EGuardedAffine _ _ ix _ b -> goIx ix + goE b
          _ -> 0
        goH :: HExprArgs ts -> Int
        goH HANil = 0
        goH (HACons e rest) = goE e + goH rest
        goIx :: IxExpr k -> Int
        goIx = \case
          RIxPair a b -> goIx a + goIx b
          RIxFst p -> goIx p
          RIxSnd p -> goIx p
          RIxInL _ a -> goIx a
          RIxInR _ b -> goIx b
          RIxTag _ a -> goIx a
          RIxUntag a -> goIx a
          RIxApplyIso _ a -> goIx a
          RIxApplyPrism _ a -> goIx a
          RIxFromOrd _ e -> goE e
          _ -> 0

    countDigestRefsInST stms aliases targetD = sum (map goST stms)
      where
        hit d = if resolveAlias aliases d == targetD then (1 :: Int) else 0
        goIx :: IxExpr k -> Int
        goIx = \case
          RIxPair a b -> goIx a + goIx b
          RIxFst p -> goIx p
          RIxSnd p -> goIx p
          RIxInL _ a -> goIx a
          RIxInR _ b -> goIx b
          RIxTag _ a -> goIx a
          RIxUntag a -> goIx a
          RIxApplyIso _ a -> goIx a
          RIxApplyPrism _ a -> goIx a
          RIxFromOrd _ e -> countDigestRefsInExpr aliases targetD e
          _ -> 0
        goST = \case
          STNewRef _ e -> countDigestRefsInExpr aliases targetD e
          STWriteRef _ e -> countDigestRefsInExpr aliases targetD e
          STNewMTab _ _ initN -> hit (rawNodeDigest initN)
          STWriteMTab _ _ ix e -> goIx ix + countDigestRefsInExpr aliases targetD e
          STAtomicAddMTab _ _ ix e -> goIx ix + countDigestRefsInExpr aliases targetD e
          STFor _ _ body -> sum (map goST body)
          STParFor _ _ body -> sum (map goST body)
          STWhile c body -> countDigestRefsInExpr aliases targetD c + sum (map goST body)
          STWhen c body -> countDigestRefsInExpr aliases targetD c + sum (map goST body)
          STReduce _ _ _ e _ -> countDigestRefsInExpr aliases targetD e
          STContractUpdate {} -> 0

-- | Optimize a multi-output 'RawNode' DAG into a 'ClusterPlan', automatically
-- falling back to 'ILPTierGreedy' (deterministic zero-solver greedy decode) if
-- @ilpFallbackOnTimeout@ is enabled and HiGHS cannot produce a feasible
-- solution within budget.
optimizeMultiToClusterPlan ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  ClusterPlan
optimizeMultiToClusterPlan cfg planCfg dEnv roots0 =
  case optimizeMultiNodeILP cfg planCfg dEnv roots0 of
    Right plan -> plan
    Left err ->
      if ilpFallbackOnTimeout cfg && ilpOptTier cfg /= ILPTierGreedy
        then
          let greedyCfg =
                (ilpConfigForTier (ilpHardwareProfile cfg) ILPTierGreedy)
                  { ilpExecMode = ilpExecMode cfg,
                    ilpRecognizeContractions = ilpRecognizeContractions cfg,
                    ilpTargetCUDA = ilpTargetCUDA cfg,
                    ilpUseParallel = ilpUseParallel cfg,
                    ilpPrecisionPolicy = ilpPrecisionPolicy cfg,
                    ilpMemoryBudgetBytes = ilpMemoryBudgetBytes cfg,
                    ilpFallbackOnTimeout = False
                  }
           in case optimizeMultiNodeILP greedyCfg planCfg dEnv roots0 of
                Right fb -> fb {cpStats = (cpStats fb) {isUsedFallback = True}}
                Left err2 -> error ("Janus.Tensor.Compile.ILP.optimizeMultiToClusterPlan (greedy fallback failed): " <> err <> " / " <> err2)
        else error ("Janus.Tensor.Compile.ILP.optimizeMultiToClusterPlan: " <> err)

-- | Compute the exact peak scratchpad size in bytes for a multi-output DAG
-- (excluding caller-owned direct-write outputs).
planMultiScratchBytesILP ::
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  Int
planMultiScratchBytesILP cfg planCfg dEnv =
  cpScratchBytes . optimizeMultiToClusterPlan cfg planCfg dEnv

-- | Optimize a 'RawNode' DAG into a 'ClusterPlan', automatically falling back
-- to 'ILPTierGreedy' if @ilpFallbackOnTimeout@ is enabled and HiGHS cannot
-- produce a feasible solution within budget.
optimizeToClusterPlan ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode i a ->
  ClusterPlan
optimizeToClusterPlan cfg planCfg dEnv raw0 =
  optimizeMultiToClusterPlan cfg planCfg dEnv [SomeRawNode raw0]

planClusterIterate :: ILPConfig -> PlanConfig -> DimEnv -> FusedCluster -> FusedCluster
planClusterIterate cfg planCfg dEnv = \case
  cl@(ClusterIterate {citStateShape = st, citDiagShape = diag, citStepBody = stepBody, citElemBytes = elemB}) ->
    let cplan0 = optimizeToClusterPlan cfg planCfg dEnv stepBody
        varIns = Set.fromList [iterStepInputName, iterStateInputName]
        (mPreP, loopP, stepScratch) = case splitClusterPlanInvariant varIns cplan0 of
          Just (preP, lpP, totSc) -> (Just preP, lpP, totSc)
          Nothing -> (Nothing, cplan0, cpScratchBytes cplan0)
        stSize = sixEvalSize dEnv st
        diagSize = sixEvalSize dEnv diag
        bufBytes = align64 (max 1 (stSize + diagSize) * elemB)
        exB = 2 * bufBytes + 64 + stepScratch
     in cl {citStepPrePlan = mPreP, citStepLoopPlan = Just loopP, citExtraScratchBytes = exB}
  other -> other

-- | Compute the exact peak scratchpad size in bytes required under the unified
-- 'ClusterPlan' optimizer.
planScratchBytesILP ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode i a ->
  Int
planScratchBytesILP cfg planCfg dEnv =
  cpScratchBytes . optimizeToClusterPlan cfg planCfg dEnv
