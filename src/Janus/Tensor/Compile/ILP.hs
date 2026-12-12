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
  ( -- * Optimizer Backend Selection & Tiers
    OptBackend (..),
    ILPOptTier (..),
    ILPConfig (..),
    ilpConfigForTier,
    defaultILPConfig,
    defaultCPUILPConfig,
    fastCPUILPConfig,
    aggressiveCPUILPConfig,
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
import Data.Proxy (Proxy (..))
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
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    adjustClusterSTExtraScratch,
    clusterDeps,
    clusterExtraScratchBytes,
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
import Janus.Tensor.Compile.Fuse (canonicalizeForILP, defaultFuseConfig, fuseMultiNodes, fuseNode)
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
  )
import Janus.Tensor.Compile.ILP.Remat (RematResult (..), rematerializeForBudgetWithWork)
import Janus.Tensor.Compile.ILP.Schedule
  ( aggressivePhase2Config,
    defaultPhase2Config,
    evalTheoreticalLivePeakBytes,
    fastPhase2Config,
    packClusterOrderFullWithConfig,
    scheduleClustersAndPackWithConfig,
  )
import Janus.Tensor.Compile.ILP.Solver (SolverConfig (..), defaultSolverConfig)
import Janus.Tensor.Compile.LoopSchedule
  ( scheduleIsTiled,
    scheduleIsVectorized,
    scheduleUsesWMMA,
  )
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    ScheduledPlan (..),
    SomeStage (..),
    align64,
    kernelOutEntries,
    scheduleMultiNodes,
    scheduleNode,
    stMultiOutEntries,
  )
import Janus.Tensor.Compile.CSE (CSEAnyNode (..), cseMultiRawNodes)
import Janus.Tensor.Contract.Hypergraph (CostModel (..))
import Janus.Tensor.Contract.Plan (PlanConfig (..), defaultPlanConfig)
import Janus.Tensor.Contract.Recognize (lowerUnaryContracts, recognizeContractions)
import Janus.Tensor.IR
  ( Digest,
    HExprArgs (..),
    IxExpr (..),
    KernelCall (..),
    RawExpr (..),
    RawNode (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    iterStateInputName,
    iterStepInputName,
    mkGuardedAffine,
    mkIndex,
    mkLet,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index (DimEnv, IxIso (..), IxMorph (..), SIx (..), morphSrc, sixEvalSize)
import System.IO.Unsafe (unsafePerformIO)

data SomeBindLet where
  SomeBindLet :: (TensorScalar b) => !(RawExpr b) -> SomeBindLet

-- | Selectable graph optimization backend for @Janus.Tensor@.
data OptBackend
  = -- | Existing local β-fusion + optic simplification + DFS interval coloring.
    OptClassic
  | -- | Global HiGHS MILP cluster fusion + gather/reindex inlining +
    -- Phase-2 minimum-peak-memory scheduling.
    OptILP !ILPConfig
  deriving stock (Eq, Ord, Show)

-- | Optimization tier governing HiGHS solver budgets, optimality gaps, and
-- search depth while keeping bounded compile-time timeouts.
data ILPOptTier
  = -- | Interactive / JIT tier (~150 ms budget, 1% MIP gap, fast heuristics).
    ILPTierFast
  | -- | Default balanced tier (~500 ms budget, 0.01% MIP gap, exact Phase 1/2/3).
    ILPTierBalanced
  | -- | AOT / peak-performance tier (~2000 ms budget, 0.001% MIP gap, exact 2D
    -- offset strip-packing, wider horizontal fusion, multi-pass windowing, and
    -- top-K contraction-tree co-scoring).
    ILPTierAggressive
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

data ILPConfig = ILPConfig
  { ilpOptTier :: !ILPOptTier,
    ilpCostModel :: !ILPCostModel,
    -- | When 'True', automatically calibrate the Phase-1 cost model from
    -- 'ilpHardwareProfile' via 'ilpCostModelFromHardware' (set to 'False' for
    -- custom models like 'memoryFirstILPCostModel').
    ilpAutoCalibrateCostModel :: !Bool,
    ilpHardwareProfile :: !HardwareProfile,
    ilpPrecisionPolicy :: !MathPrecisionPolicy,
    ilpTimeLimitMs :: !Int,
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
            ilpCostModel = if isGpu then gpuILPCostModel else cpuILPCostModel,
            ilpAutoCalibrateCostModel = True,
            ilpHardwareProfile = hw,
            ilpPrecisionPolicy = PrecisionRelaxedAssoc,
            ilpTimeLimitMs = 500,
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
        ILPTierFast ->
          base
            { ilpTimeLimitMs = 150,
              ilpMipRelGap = 1.0e-2,
              ilpMaxHorizDegree = 8
            }
        ILPTierBalanced ->
          base
            { ilpTimeLimitMs = 500,
              ilpMipRelGap = 1.0e-4,
              ilpMaxHorizDegree = 16
            }
        ILPTierAggressive ->
          base
            { ilpTimeLimitMs = 2000,
              ilpMipRelGap = 1.0e-5,
              ilpMaxClusterSize = 24,
              ilpMaxHorizDegree = 24
            }

defaultCPUILPConfig :: ILPConfig
defaultCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierBalanced

fastCPUILPConfig :: ILPConfig
fastCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierFast

aggressiveCPUILPConfig :: ILPConfig
aggressiveCPUILPConfig = ilpConfigForTier (HWProfileCPU defaultCPUProfile) ILPTierAggressive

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

-- | Thread-safe bounded deterministic cache of solved 'ClusterPlan's so
-- repeated compilations of identical graphs avoid redundant HiGHS solves.
clusterPlanCacheRef :: IORef (Map.Map PlanCacheKey ClusterPlan)
clusterPlanCacheRef = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE clusterPlanCacheRef #-}

lookupOrComputePlan ::
  PlanCacheKey ->
  Either String ClusterPlan ->
  Either String ClusterPlan
lookupOrComputePlan key compute = unsafePerformIO $ do
  m <- readIORef clusterPlanCacheRef
  case Map.lookup key m of
    Just hit -> pure (Right hit)
    Nothing ->
      case compute of
        Left err -> pure (Left err)
        Right plan -> plan `seq` do
          atomicModifyIORef' clusterPlanCacheRef $ \mp ->
            let mp' = if Map.size mp >= 256 then Map.singleton key plan else Map.insert key plan mp
             in mp' `seq` (mp', ())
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
  let rootsRec =
        [ let nCan = canonicalizeForILP n
              nRec =
                lowerUnaryContracts $
                  if ilpRecognizeContractions cfg
                    then recognizeContractions nCan
                    else nCan
           in CSEAnyNode nRec
          | SomeRawNode n <- roots0
        ]
      roots1 = [SomeRawNode n | CSEAnyNode n <- cseMultiRawNodes rootsRec]
      solverCfg =
        defaultSolverConfig
          { scTimeLimitMs = ilpTimeLimitMs cfg,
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
            p1EnableHorizontal = ilpEnableHorizontalFusion cfg,
            p1EnableDiagonal = ilpEnableDiagonalFusion cfg,
            p1EnableLayoutOpt = ilpEnableLayoutOpt cfg,
            p1EnableTriangleCuts = ilpOptTier cfg /= ILPTierFast,
            p1ContractTopK = case ilpOptTier cfg of
              ILPTierFast -> 1
              ILPTierBalanced -> 3
              ILPTierAggressive -> 6,
            p1MaxClusterSize = ilpMaxClusterSize cfg,
            p1MaxHorizDegree = ilpMaxHorizDegree cfg,
            p1TargetCUDA = ilpTargetCUDA cfg,
            p1UseParallel = ilpUseParallel cfg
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
  p1Sol <- solvePhase1Fusion p1Cfg fg
  let layouts0 = p1Layouts p1Sol
      layoutDims0 = p1LayoutDims p1Sol
      clustersPruned = map cseClusterForBindings (pruneDeadClusterManifests allAliases outDigSet (p1Clusters p1Sol))
      clustersIterPlanned = map (planClusterIterate cfg planCfg dEnv) clustersPruned
      clustersAdj0 = map (adjustClusterSTExtraScratch dEnv allAliases layouts0 layoutDims0) clustersIterPlanned
      -- Phase 3.1D: Zero-copy DPS root output slicing (eliminates final
      -- concatTab / IxSum / IxProd channel pack kernels and their scratch!).
      (clustersDPS, outputSlices) =
        eliminateRootSlicePacks dEnv allAliases layouts0 rawDigs outDigSet clustersAdj0
      directOutDigSet = Set.union outDigSet (Map.keysSet outputSlices)
      -- Phase 3.4A: Zero-copy elimination of layout-matched 2D transposes
      -- (e.g., dst[r, c] = src[c, r] when src is col-major [1, 0] and dst is row-major [0, 1]!).
      (allAliasesTr, layouts, layoutDims, clustersTr) =
        eliminateLayoutMatchingTransposes dEnv allAliases layouts0 layoutDims0 directOutDigSet clustersDPS
      p2Cfg = case ilpOptTier cfg of
        ILPTierFast -> fastPhase2Config
        ILPTierBalanced -> defaultPhase2Config
        ILPTierAggressive -> aggressivePhase2Config
      (ordered0, slotMap0, extraOffs0, totalScratch0) =
        scheduleClustersAndPackWithConfig
          p2Cfg
          layouts
          layoutDims
          (ilpEnablePeakMemSchedule cfg)
          solverCfg
          directOutDigSet
          allAliasesTr
          clustersTr
      -- Phase 3.4B: General row-/batch-local vertical fusion (ClusterRowLocal)
      -- collapsing multi-stage row-local chains (1D row FFT butterflies, etc.)
      -- into L1 stack (CPU) / __shared__ (CUDA, 1 CTA per row) with zero global
      -- intermediate roundtrips!
      -- Phase 4.3B: Fuse small inner-unpack ClusterFor ([N, K] with K <= 8)
      -- directly into preceding ClusterAssocScan as casPostUnpack, eliminating
      -- the O(N) intermediate scan buffer (e.g. sierpinski).
      orderedAU = fuseAssocScanUnpacks allAliasesTr directOutDigSet ordered0
      orderedRL = fuseRowLocalChains dEnv allAliasesTr layouts layoutDims directOutDigSet orderedAU
      rlChanged = length orderedRL /= length ordered0
      -- Phase 3.1C: Zero-copy last-use in-place NRunST -> NRunST handoff
      -- (chains cholesky -> solveLower -> solveUpper & lu -> perm -> solve
      -- directly in the destination buffer with zero copies and zero extra scratch!).
      (allAliasesFinal, orderedHandoff, slotMapH, extraOffsH, totalScratchH) =
        if isNothing (ilpMemoryBudgetBytes cfg)
          then
            let handoffs = findInPlaceSTHandoffs allAliasesTr layouts layoutDims directOutDigSet orderedRL
             in if Map.null handoffs && not rlChanged
                  then (allAliasesTr, orderedRL, slotMap0, extraOffs0, totalScratch0)
                  else
                    let aliases' = Map.union handoffs allAliasesTr
                        ordered' = map (adjustClusterSTExtraScratch dEnv aliases' layouts layoutDims) orderedRL
                        (sm', eo', ts') =
                          packClusterOrderFullWithConfig
                            p2Cfg
                            (Just solverCfg)
                            layouts
                            layoutDims
                            directOutDigSet
                            aliases'
                            ordered'
                     in (aliases', ordered', sm', eo', ts')
          else
            if not rlChanged
              then (allAliasesTr, orderedRL, slotMap0, extraOffs0, totalScratch0)
              else
                let (sm', eo', ts') =
                      packClusterOrderFullWithConfig
                        p2Cfg
                        (Just solverCfg)
                        layouts
                        layoutDims
                        directOutDigSet
                        allAliasesTr
                        orderedRL
                 in (allAliasesTr, orderedRL, sm', eo', ts')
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
                { scTimeLimitMs = min 100 (max 20 (ilpTimeLimitMs cfg `div` 4)),
                  scMipRelGap = 1.0e-3
                }
          }
      schedules =
        if not (ilpEnableLoopSchedule cfg)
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
        cpStats = stats
      }
  where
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
          STFor _ _ body -> sum (map goST body)
          STParFor _ _ body -> sum (map goST body)
          STWhile c body -> countDigestRefsInExpr aliases targetD c + sum (map goST body)
          STWhen c body -> countDigestRefsInExpr aliases targetD c + sum (map goST body)
          STReduce _ _ _ e _ -> countDigestRefsInExpr aliases targetD e
          STContractUpdate {} -> 0

-- | Optimize a multi-output 'RawNode' DAG into a 'ClusterPlan', automatically
-- falling back to a classic multi-output 'ClusterPlan' if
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
      if ilpFallbackOnTimeout cfg
        then
          let fusedNodes = fuseMultiNodes defaultFuseConfig roots0
              (sp, outDigs) = scheduleMultiNodes planCfg dEnv fusedNodes
           in classicMultiPlanToClusterPlan dEnv outDigs sp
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
-- to a classic single-node 'ClusterPlan' if @ilpFallbackOnTimeout@ is enabled
-- and HiGHS cannot produce a feasible solution within budget.
optimizeToClusterPlan ::
  forall i a.
  (TensorScalar a) =>
  ILPConfig ->
  PlanConfig ->
  DimEnv ->
  RawNode i a ->
  ClusterPlan
optimizeToClusterPlan cfg planCfg dEnv raw0 =
  case optimizeNodeILP cfg planCfg dEnv raw0 of
    Right plan -> plan
    Left err ->
      if ilpFallbackOnTimeout cfg
        then classicPlanToClusterPlan dEnv (scheduleNode planCfg dEnv (fuseNode defaultFuseConfig raw0))
        else error ("Janus.Tensor.Compile.ILP: " <> err)

-- | Convert a classic 'ScheduledPlan' into an equivalent 'ClusterPlan' (used
-- for guaranteed non-regression fallback).
classicPlanToClusterPlan :: DimEnv -> ScheduledPlan -> ClusterPlan
classicPlanToClusterPlan dEnv sp = classicMultiPlanToClusterPlan dEnv [spRootDigest sp] sp

-- | Convert a classic multi-output 'ScheduledPlan' into an equivalent
-- 'ClusterPlan' preserving every direct-write output digest in order.
classicMultiPlanToClusterPlan :: DimEnv -> [Digest] -> ScheduledPlan -> ClusterPlan
classicMultiPlanToClusterPlan dEnv outDigs sp =
  let clusters = concatMap stageToCluster (zip [0 ..] (spStages sp))
      interPeak =
        foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0 (Map.elems (spSlots sp))
      maxClusterExtra = foldl (\acc cl -> max acc (clusterExtraScratchBytes cl)) 0 clusters
      totalScratch = max (spScratchBytes sp) (align64 interPeak + maxClusterExtra)
      rootD = case outDigs of
        (d : _) -> d
        [] -> spRootDigest sp
      stats =
        ILPStats
          { isNumIRNodes = length (spStages sp),
            isNumClusters = length clusters,
            isNumManifestBuffers = Map.size (spSlots sp),
            isNumInlinedEdges = 0,
            isNumFusedEdges = 0,
            isPhase1Objective = 0.0,
            isPhase1SolveTimeMs = 0.0,
            isPhase1MipGap = 0.0,
            isPhase1Cols = 0,
            isPhase1Rows = 0,
            isPhase1Optimal = False,
            isPhase2PeakBytes = totalScratch,
            isTheoreticalLivePeakBytes = totalScratch,
            isEstTotalFlops = 0.0,
            isEstMemoryBytes = 0.0,
            isEstFlopsPerByte = 0.0,
            isNumRematClusters = 0,
            isNumNonDefaultLayouts = 0,
            isNumTiledClusters = 0,
            isNumVectorizedClusters = 0,
            isNumWMMAClusters = 0,
            isUsedFallback = True
          }
   in ClusterPlan
        { cpRootDigest = rootD,
          cpOutputList = outDigs,
          cpOutputDigests = Set.fromList outDigs,
          cpOutputSlices = Map.empty,
          cpAliases = spAliases sp,
          cpClusters = clusters,
          cpSlots = spSlots sp,
          cpStepSlots = IM.empty,
          cpExtraOffsets = IM.empty,
          cpLayouts = Map.empty,
          cpLayoutDims = Map.empty,
          cpSchedules = IM.empty,
          cpHardware = Nothing,
          cpScratchBytes = totalScratch,
          cpIsStatic = spIsStatic sp,
          cpStats = stats
        }
  where
    stageToCluster :: (Int, SomeStage) -> [FusedCluster]
    stageToCluster (cid, SomeKernelStage callD call outs exB) =
      [ClusterKernelPrim cid callD call outs IM.empty exB]
    stageToCluster (cid, SomeSTMultiStage callD call outs exB) =
      [ClusterRunSTMulti cid callD call outs IM.empty exB]
    stageToCluster (cid, SomeStage dig (node :: RawNode sh b) nEl eB mTree exB) =
      case node of
        NInput {} -> []
        NAnnotate _ _ inner ->
          let sh = rawNodeShape inner
              lv = 100000
           in [ClusterFor cid sh nEl lv [SomeClusterBinding dig (lv + 1) True nEl eB (mkIndex inner (RIxVar lv sh))]]
        NFor _ sh v body ->
          [ClusterFor cid sh nEl v [SomeClusterBinding dig (v + 100000) True nEl eB body]]
        NReindex _ morph inner ->
          let sh = morphSrc morph
              lv = 100000
              expr = case morph of
                MorphIso iso -> mkIndex inner (RIxApplyIso iso (RIxVar lv sh))
                MorphPrism pr -> mkIndex inner (RIxApplyPrism pr (RIxVar lv sh))
                MorphAffine aff -> mkGuardedAffine aff (RIxVar lv sh) (lv + 2) (mkIndex inner (RIxVar (lv + 2) (rawNodeShape inner)))
           in [ClusterFor cid sh nEl lv [SomeClusterBinding dig (lv + 1) True nEl eB expr]]
        NScatter _ cm si sj v dstIx valE ->
          [ClusterScatter cid sj (sixEvalSize dEnv sj) v [] [SomeScatterOp dig cm si nEl eB dstIx valE]]
        NRunAccum _ cm sh prog ->
          [ClusterRunAccum cid dig cm sh nEl eB prog]
        NRunST _ sh prog ->
          [ClusterRunST cid (Proxy @b) dig 100000 True sh nEl eB prog IM.empty 100001 [] exB]
        NRunSTOut _ call _ ->
          [ClusterRunSTMulti cid (smcDigest call) call (stMultiOutEntries dEnv call) IM.empty exB]
        NScan _ sh initE xs cv xv stepE ->
          let lv = max cv xv + 100000
           in [ClusterScanSeq cid sh nEl lv [SeqStepScan (SomeSeqScan dig (lv + 1) True nEl eB initE (mkIndex xs (RIxVar lv sh)) cv xv stepE)]]
        NAssocScan _ mon sh xs ->
          [ClusterAssocScan cid mon sh nEl 100000 [] (mkIndex xs (RIxVar 100000 sh)) dig 100001 True eB [] Nothing exB]
        NContract _ sr spec ->
          case mTree of
            Just tr -> [ClusterContract cid dig 100000 True sr spec tr nEl eB 100001 IM.empty [] exB]
            Nothing -> error "classicPlanToClusterPlan: missing ContractionTree"
        NKernelPrim _ call _ ->
          [ClusterKernelPrim cid (kcDigest call) call (kernelOutEntries dEnv call) IM.empty exB]
        NIterate _ steps ctxs st diag initN stepBody ->
          let stepPlan0 = classicPlanToClusterPlan dEnv (scheduleNode defaultPlanConfig dEnv stepBody)
              varIns = Set.fromList [iterStepInputName, iterStateInputName]
              (mPreP, loopP, stepScratch) = case splitClusterPlanInvariant varIns stepPlan0 of
                Just (preP, lpP, totSc) -> (Just preP, lpP, totSc)
                Nothing -> (Nothing, stepPlan0, cpScratchBytes stepPlan0)
              stSize = sixEvalSize dEnv st
              diagSize = sixEvalSize dEnv diag
              bufBytes = align64 (max 1 (stSize + diagSize) * eB)
              exB' = max exB (2 * bufBytes + 64 + stepScratch)
           in [ClusterIterate cid dig steps ctxs st diag initN stepBody nEl eB mPreP (Just loopP) exB']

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

-- | Compute the exact peak scratchpad size in bytes required under HiGHS ILP
-- optimization (matching 'planScratchBytes' for 'OptClassic').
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
