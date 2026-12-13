{-# LANGUAGE DeriveLift #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}

-- | Per-cluster hardware-aware loop, tiling, vectorization, memory-hierarchy,
-- and Tensor Core WMMA schedule descriptors produced by the Phase-3 HiGHS MILP
-- ("Janus.Tensor.Compile.ILP.LoopModel") and consumed by the CPU
-- ("Janus.Tensor.Lower.CPU") and CUDA ("Janus.Tensor.Lower.CUDA") lowerings.
module Janus.Tensor.Compile.LoopSchedule
  ( -- * Axis Roles & Traversal Orders
    AxisRole (..),
    TileTraversalOrder (..),
    PartKind (..),
    ThreadMap (..),
    ClusterExecPlan (..),
    defaultClusterExecPlan,

    -- * CPU & GPU Micro-Schedules
    CPUMicroSchedule (..),
    GPUMicroSchedule (..),
    ClusterSchedule (..),

    -- * Smart Constructors & Inspection Helpers
    defaultCPUMicroSchedule,
    defaultGPUMicroSchedule,
    lookupStepCPUSchedule,
    lookupStepGPUSchedule,
    scheduleIsTiled,
    scheduleIsVectorized,
    scheduleUsesWMMA,
  )
where

import Data.Maybe (isJust)
import Janus.Backend.C.Hardware (WMMAShape)
import Language.Haskell.TH.Syntax (Lift)

-- | Semantic role of a loop axis inside a fused cluster.
data AxisRole
  = AxisParallel
  | AxisSpatialM
  | AxisSpatialN
  | AxisBatch
  | AxisReduceK
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Lift)

-- | Space-filling traversal order for outer macro-tiles (CPU L2/L3 cache
-- locality) or GPU CTA grids (L2 cache swizzling).
data TileTraversalOrder
  = TravRowMajor
  | TravMortonZ
  | TravHilbert
  | TravWavefront
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Lift)

-- | 1D parallel iteration partition scheme across grid threads.
data PartKind
  = -- | Contiguous balanced chunks (canonical CPU Argobots grid mapping).
    PartContig
  | -- | Grid-stride interleaved mapping (canonical CUDA coalesced mapping).
    PartGridStride
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Lift)

-- | Explicit thread-mapping strategy shared by lowering and hazard analysis so
-- wave scheduling ('Janus.Tensor.Lower.GridSync') and executors never drift.
data ThreadMap
  = -- | Executed strictly on lead thread 0 (@globalTid == 0@).
    TMLead0
  | -- | Flat 1D partition over @nElems@ using 'PartKind'.
    TMGridFlat !Int !PartKind
  | -- | Block-per-row cooperative shared-memory mapping @(outerDim, blockDim)@.
    TMBlockPerRow !Int !Int
  | -- | Single-CTA block-0 execution over @nElems@.
    TMBlock0 !Int
  | -- | Full cooperative grid execution (e.g. BLIS, cooperative ST, reductions).
    TMCoop
  deriving stock (Eq, Ord, Show, Read, Lift)

-- | Lowering-independent execution summary for a single 'FusedCluster'.
data ClusterExecPlan = ClusterExecPlan
  { cepThreadMap :: !ThreadMap,
    cepUseCoopReduce :: !Bool,
    cepBlock0Only :: !Bool,
    cepThread0Only :: !Bool
  }
  deriving stock (Eq, Ord, Show, Read, Lift)

defaultClusterExecPlan :: ClusterExecPlan
defaultClusterExecPlan =
  ClusterExecPlan
    { cepThreadMap = TMCoop,
      cepUseCoopReduce = False,
      cepBlock0Only = False,
      cepThread0Only = False
    }

-- | Per-cluster CPU loop-nest, multi-level cache tiling, BLIS packing,
-- register microkernel, SIMD vectorization, unrolling, and parallelism plan.
data CPUMicroSchedule = CPUMicroSchedule
  { -- | Outer-to-inner permutation of logical axes.
    cmsLoopOrder :: ![Int],
    -- | Traversal order of outer macro-tiles.
    cmsTileTraversal :: !TileTraversalOrder,
    -- | L3 cache blocking sizes (e.g. @[NC]@ for GEMM, or per-axis L3 tiles).
    cmsTileL3 :: ![Int],
    -- | L2 cache blocking sizes (e.g. @[MC]@ for GEMM, or per-axis L2 tiles).
    cmsTileL2 :: ![Int],
    -- | L1d cache blocking sizes (e.g. @[KC]@ for GEMM, or per-axis L1 tiles).
    cmsTileL1 :: ![Int],
    -- | Register microkernel tile sizes (e.g. @[MR, NR]@ for BLIS GEMM).
    cmsRegTile :: ![Int],
    -- | Axis index to vectorize via @ExpSIMD@ / @SPMD@ / @Wide@.
    cmsVecAxis :: !(Maybe Int),
    -- | SIMD vector width in elements (1 = scalar).
    cmsVecWidth :: !Int,
    -- | @(axisIdx, unrollFactor)@ pairs for @#pragma GCC unroll@.
    cmsUnroll :: ![(Int, Int)],
    -- | @(packA, packB)@ flags for BLIS contiguous panel packing.
    cmsPackOperands :: !(Bool, Bool),
    -- | Software prefetch distance in cache lines (0 = disabled).
    cmsPrefetchDist :: !Int,
    -- | Outer axes distributed across Argobots workers.
    cmsParallelAxes :: ![Int],
    -- | Parallel loop grain size in elements.
    cmsGrainSize :: !Int
  }
  deriving stock (Eq, Ord, Show, Read, Lift)

-- | Per-cluster CUDA CTA tiling, thread-level register tiling, shared-memory
-- staging, double buffering, @cp.async@, Tensor Core WMMA, and occupancy plan.
data GPUMicroSchedule = GPUMicroSchedule
  { -- | Per-CTA macro-tile sizes (e.g. @[BM, BN]@ for GEMM or @[T, T]@ for transpose).
    gmsGridTile :: ![Int],
    -- | CTA grid traversal swizzling order for GPU L2 locality.
    gmsTileTraversal :: !TileTraversalOrder,
    -- | Thread-block dimensions @(blockDim.x, blockDim.y, blockDim.z)@.
    gmsBlockDims :: !(Int, Int, Int),
    -- | Per-thread register tile sizes (e.g. @[TM, TN]@).
    gmsThreadTile :: ![Int],
    -- | Shared-memory K-strip tile size @BK@ for contractions.
    gmsKTile :: !Int,
    -- | Split-K parallelism factor (1 = standard, > 1 = split-K reduction).
    gmsSplitK :: !Int,
    -- | Whether to stage tiles in shared memory.
    gmsUseShared :: !Bool,
    -- | Shared-memory inner-dimension padding in elements (bank-conflict avoidance).
    gmsSmemPad :: !Int,
    -- | Whether to use 2-stage double-buffered software pipelining in shared memory.
    gmsDoubleBuffer :: !Bool,
    -- | Whether to use Ampere+ asynchronous global-to-shared copies (@cp.async@).
    gmsUseCpAsync :: !Bool,
    -- | Optional CUDA Tensor Core WMMA tile shape (when supported & policy allows).
    gmsUseWMMA :: !(Maybe WMMAShape),
    -- | Vectorized global load/store width in elements (1, 2, or 4 for @float4@/@double2@).
    gmsVecLoadWidth :: !Int,
    -- | Inner K-loop unroll factor (@#pragma unroll@).
    gmsUnrollK :: !Int,
    -- | Target minimum resident blocks per SM for @__launch_bounds__@.
    gmsMinBlocksPerSM :: !Int
  }
  deriving stock (Eq, Ord, Show, Read, Lift)

-- | Unified per-cluster Phase-3 schedule attached to a 'ClusterPlan'.
-- For multi-step 'ContractionTree's (3+ operands), 'ClusterScheduleContract'
-- attaches an independent Phase-3 micro-schedule keyed by each 'CBinary' node's
-- post-order step index.
data ClusterSchedule
  = ClusterScheduleCPU !CPUMicroSchedule
  | ClusterScheduleGPU !GPUMicroSchedule
  | ClusterScheduleContract ![(Int, ClusterSchedule)]
  | ClusterScheduleDefault
  deriving stock (Eq, Ord, Show, Read, Lift)

-- | Conservative default CPU schedule for a given rank.
defaultCPUMicroSchedule :: Int -> CPUMicroSchedule
defaultCPUMicroSchedule rank =
  CPUMicroSchedule
    { cmsLoopOrder = [0 .. max 0 (rank - 1)],
      cmsTileTraversal = TravRowMajor,
      cmsTileL3 = [],
      cmsTileL2 = [],
      cmsTileL1 = [],
      cmsRegTile = [],
      cmsVecAxis = if rank >= 1 then Just (rank - 1) else Nothing,
      cmsVecWidth = 1,
      cmsUnroll = [],
      cmsPackOperands = (False, False),
      cmsPrefetchDist = 0,
      cmsParallelAxes = [0 | rank >= 1],
      cmsGrainSize = 64
    }

-- | Conservative default GPU schedule.
defaultGPUMicroSchedule :: GPUMicroSchedule
defaultGPUMicroSchedule =
  GPUMicroSchedule
    { gmsGridTile = [],
      gmsTileTraversal = TravRowMajor,
      gmsBlockDims = (256, 1, 1),
      gmsThreadTile = [1],
      gmsKTile = 16,
      gmsSplitK = 1,
      gmsUseShared = False,
      gmsSmemPad = 0,
      gmsDoubleBuffer = False,
      gmsUseCpAsync = False,
      gmsUseWMMA = Nothing,
      gmsVecLoadWidth = 1,
      gmsUnrollK = 1,
      gmsMinBlocksPerSM = 2
    }

-- | Extract the CPU micro-schedule for contraction step @stepId@ (falling back
-- to a single cluster-wide 'ClusterScheduleCPU' when not per-step).
lookupStepCPUSchedule :: Int -> Maybe ClusterSchedule -> Maybe CPUMicroSchedule
lookupStepCPUSchedule stepId = \case
  Just (ClusterScheduleCPU cs) -> Just cs
  Just (ClusterScheduleContract steps) ->
    case lookup stepId steps of
      Just (ClusterScheduleCPU cs) -> Just cs
      _ -> Nothing
  _ -> Nothing

-- | Extract the GPU micro-schedule for contraction step @stepId@ (falling back
-- to a single cluster-wide 'ClusterScheduleGPU' when not per-step).
lookupStepGPUSchedule :: Int -> Maybe ClusterSchedule -> Maybe GPUMicroSchedule
lookupStepGPUSchedule stepId = \case
  Just (ClusterScheduleGPU gs) -> Just gs
  Just (ClusterScheduleContract steps) ->
    case lookup stepId steps of
      Just (ClusterScheduleGPU gs) -> Just gs
      _ -> Nothing
  _ -> Nothing

-- | Returns 'True' when a schedule performs explicit cache or shared-memory tiling.
scheduleIsTiled :: ClusterSchedule -> Bool
scheduleIsTiled = \case
  ClusterScheduleCPU c ->
    not (null (cmsTileL1 c)) || not (null (cmsTileL2 c)) || not (null (cmsTileL3 c))
  ClusterScheduleGPU g ->
    gmsUseShared g || not (null (gmsGridTile g))
  ClusterScheduleContract steps ->
    any (scheduleIsTiled . snd) steps
  ClusterScheduleDefault -> False

-- | Returns 'True' when a schedule enables explicit SIMD vectorization or
-- vectorized GPU global loads.
scheduleIsVectorized :: ClusterSchedule -> Bool
scheduleIsVectorized = \case
  ClusterScheduleCPU c -> cmsVecWidth c > 1
  ClusterScheduleGPU g -> gmsVecLoadWidth g > 1
  ClusterScheduleContract steps ->
    any (scheduleIsVectorized . snd) steps
  ClusterScheduleDefault -> False

-- | Returns 'True' when a schedule uses CUDA Tensor Core WMMA.
scheduleUsesWMMA :: ClusterSchedule -> Bool
scheduleUsesWMMA = \case
  ClusterScheduleGPU g -> isJust (gmsUseWMMA g)
  ClusterScheduleContract steps ->
    any (scheduleUsesWMMA . snd) steps
  _ -> False
