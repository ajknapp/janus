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
    canChainThreadMaps,
    canChainExecPlans,

    -- * Structured Contraction vs. Elementwise Schedules (Typed Views)
    CPUContractionSched (..),
    CPUElementwiseSched (..),
    GPUContractionSched (..),
    GPUElementwiseSched (..),
    cpuContractionToMicro,
    cpuMicroToContraction,
    cpuElementwiseToMicro,
    gpuContractionToMicro,
    gpuMicroToContraction,
    gpuElementwiseToMicro,

    -- * CPU & GPU Micro-Schedules
    CPUMicroSchedule (..),
    GPUMicroSchedule (..),
    ClusterSchedule (..),

    -- * Validation & Smart Constructors
    validateClusterSchedule,
    defaultCPUMicroSchedule,
    defaultGPUMicroSchedule,
    lookupStepCPUSchedule,
    lookupStepGPUSchedule,
    scheduleIsTiled,
    scheduleIsVectorized,
    scheduleUsesWMMA,
  )
where

import Control.Monad (when)
import Data.List (sort)
import Data.Maybe (isJust)
import Janus.Backend.C.Hardware (GPUProfile (..), HardwareProfile (..), WMMAShape)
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

-- | Whether two clusters with thread maps @tmA@ and @tmB@ can execute in the
-- same grid wavefront without an intervening barrier on thread-local hazards.
canChainThreadMaps :: ThreadMap -> ThreadMap -> Bool
canChainThreadMaps TMLead0 TMLead0 = True
canChainThreadMaps (TMGridFlat n1 pk1) (TMGridFlat n2 pk2) =
  n1 == n2 && n1 > 1 && pk1 == pk2
canChainThreadMaps (TMBlock0 n1) (TMBlock0 n2) =
  n1 == n2 && n1 > 1
canChainThreadMaps _ _ = False

-- | Whether two cluster execution plans can share a wavefront without a
-- grid-wide barrier on thread-local hazards.
canChainExecPlans :: ClusterExecPlan -> ClusterExecPlan -> Bool
canChainExecPlans a b =
  not (cepUseCoopReduce a)
    && not (cepUseCoopReduce b)
    && canChainThreadMaps (cepThreadMap a) (cepThreadMap b)

-- | Typed CPU BLIS 5-loop contraction schedule using the canonical 4-axis
-- @[B=0, M=1, N=2, K=3]@ indexing convention shared by
-- "Janus.Tensor.Compile.ILP.LoopModel" and "Janus.Tensor.Lower.CPU.BLIS".
data CPUContractionSched = CPUContractionSched
  { ccsMR :: !Int,
    ccsNR :: !Int,
    ccsMC :: !Int,
    ccsKC :: !Int,
    ccsNC :: !Int,
    ccsVecWidth :: !Int,
    ccsPackA :: !Bool,
    ccsPackB :: !Bool,
    ccsUnrollK :: !Int,
    ccsTraversal :: !TileTraversalOrder,
    ccsPrefetchDist :: !Int,
    ccsGrainSize :: !Int,
    ccsLoopOrder :: ![Int],
    ccsParallelAxes :: ![Int]
  }
  deriving stock (Eq, Ord, Show, Read, Lift)

-- | Typed CPU elementwise \/ transpose \/ reduction \/ stencil schedule.
data CPUElementwiseSched = CPUElementwiseSched
  { cesLoopOrder :: ![Int],
    cesTileL2 :: ![Int],
    cesTileL1 :: ![Int],
    cesVecAxis :: !(Maybe Int),
    cesVecWidth :: !Int,
    cesUnroll :: ![(Int, Int)],
    cesTraversal :: !TileTraversalOrder,
    cesParallelAxes :: ![Int],
    cesGrainSize :: !Int
  }
  deriving stock (Eq, Ord, Show, Read, Lift)

-- | Typed GPU contraction schedule (CTA macro-tiles, thread tiles, SMEM, WMMA).
data GPUContractionSched = GPUContractionSched
  { gcsBM :: !Int,
    gcsBN :: !Int,
    gcsBK :: !Int,
    gcsTM :: !Int,
    gcsTN :: !Int,
    gcsBlockDims :: !(Int, Int, Int),
    gcsSplitK :: !Int,
    gcsUseShared :: !Bool,
    gcsSmemPad :: !Int,
    gcsDoubleBuffer :: !Bool,
    gcsUseCpAsync :: !Bool,
    gcsUseWMMA :: !(Maybe WMMAShape),
    gcsVecLoadWidth :: !Int,
    gcsUnrollK :: !Int,
    gcsMinBlocksPerSM :: !Int,
    gcsTraversal :: !TileTraversalOrder
  }
  deriving stock (Eq, Ord, Show, Read, Lift)

-- | Typed GPU elementwise \/ transpose \/ reduction \/ stencil schedule.
data GPUElementwiseSched = GPUElementwiseSched
  { gesGridTile :: ![Int],
    gesBlockDims :: !(Int, Int, Int),
    gesThreadTile :: ![Int],
    gesUseShared :: !Bool,
    gesSmemPad :: !Int,
    gesVecLoadWidth :: !Int,
    gesMinBlocksPerSM :: !Int,
    gesTraversal :: !TileTraversalOrder
  }
  deriving stock (Eq, Ord, Show, Read, Lift)

-- | Canonical 4-axis @[B=0, M=1, N=2, K=3]@ embedding of 'CPUContractionSched'
-- into 'CPUMicroSchedule'. Forms a lawful prism with 'cpuMicroToContraction'
-- for all schedules with @ccsUnrollK >= 1@.
cpuContractionToMicro :: CPUContractionSched -> CPUMicroSchedule
cpuContractionToMicro s =
  CPUMicroSchedule
    { cmsLoopOrder = if null (ccsLoopOrder s) then [0, 2, 3, 1] else ccsLoopOrder s,
      cmsTileTraversal = ccsTraversal s,
      cmsTileL3 = [ccsNC s],
      cmsTileL2 = [ccsMC s],
      cmsTileL1 = [ccsKC s],
      cmsRegTile = [ccsMR s, ccsNR s],
      cmsVecAxis = if ccsVecWidth s > 1 then Just 2 else Nothing,
      cmsVecWidth = ccsVecWidth s,
      cmsUnroll = [(3, ccsUnrollK s) | ccsUnrollK s > 1],
      cmsPackOperands = (ccsPackA s, ccsPackB s),
      cmsPrefetchDist = ccsPrefetchDist s,
      cmsParallelAxes = ccsParallelAxes s,
      cmsGrainSize = ccsGrainSize s
    }

cpuMicroToContraction :: CPUMicroSchedule -> Maybe CPUContractionSched
cpuMicroToContraction m = case (cmsRegTile m, cmsTileL2 m, cmsTileL1 m, cmsTileL3 m) of
  (mr : nr : _, mc : _, kc : _, nc : _) ->
    Just
      CPUContractionSched
        { ccsMR = mr,
          ccsNR = nr,
          ccsMC = mc,
          ccsKC = kc,
          ccsNC = nc,
          ccsVecWidth = cmsVecWidth m,
          ccsPackA = fst (cmsPackOperands m),
          ccsPackB = snd (cmsPackOperands m),
          ccsUnrollK = maybe 1 id (lookup 3 (cmsUnroll m)),
          ccsTraversal = cmsTileTraversal m,
          ccsPrefetchDist = cmsPrefetchDist m,
          ccsGrainSize = cmsGrainSize m,
          ccsLoopOrder = cmsLoopOrder m,
          ccsParallelAxes = cmsParallelAxes m
        }
  _ -> Nothing

cpuElementwiseToMicro :: CPUElementwiseSched -> CPUMicroSchedule
cpuElementwiseToMicro s =
  CPUMicroSchedule
    { cmsLoopOrder = cesLoopOrder s,
      cmsTileTraversal = cesTraversal s,
      cmsTileL3 = [],
      cmsTileL2 = cesTileL2 s,
      cmsTileL1 = cesTileL1 s,
      cmsRegTile = [],
      cmsVecAxis = cesVecAxis s,
      cmsVecWidth = cesVecWidth s,
      cmsUnroll = cesUnroll s,
      cmsPackOperands = (False, False),
      cmsPrefetchDist = 0,
      cmsParallelAxes = cesParallelAxes s,
      cmsGrainSize = cesGrainSize s
    }

gpuContractionToMicro :: GPUContractionSched -> GPUMicroSchedule
gpuContractionToMicro s =
  GPUMicroSchedule
    { gmsGridTile = [gcsBM s, gcsBN s],
      gmsTileTraversal = gcsTraversal s,
      gmsBlockDims = gcsBlockDims s,
      gmsThreadTile = [gcsTM s, gcsTN s],
      gmsKTile = gcsBK s,
      gmsSplitK = gcsSplitK s,
      gmsUseShared = gcsUseShared s,
      gmsSmemPad = gcsSmemPad s,
      gmsDoubleBuffer = gcsDoubleBuffer s,
      gmsUseCpAsync = gcsUseCpAsync s,
      gmsUseWMMA = gcsUseWMMA s,
      gmsVecLoadWidth = gcsVecLoadWidth s,
      gmsUnrollK = gcsUnrollK s,
      gmsMinBlocksPerSM = gcsMinBlocksPerSM s
    }

gpuMicroToContraction :: GPUMicroSchedule -> Maybe GPUContractionSched
gpuMicroToContraction g = case (gmsGridTile g, gmsThreadTile g) of
  (bm : bn : _, tm : tn : _) ->
    Just
      GPUContractionSched
        { gcsBM = bm,
          gcsBN = bn,
          gcsBK = gmsKTile g,
          gcsTM = tm,
          gcsTN = tn,
          gcsBlockDims = gmsBlockDims g,
          gcsSplitK = gmsSplitK g,
          gcsUseShared = gmsUseShared g,
          gcsSmemPad = gmsSmemPad g,
          gcsDoubleBuffer = gmsDoubleBuffer g,
          gcsUseCpAsync = gmsUseCpAsync g,
          gcsUseWMMA = gmsUseWMMA g,
          gcsVecLoadWidth = gmsVecLoadWidth g,
          gcsUnrollK = gmsUnrollK g,
          gcsMinBlocksPerSM = gmsMinBlocksPerSM g,
          gcsTraversal = gmsTileTraversal g
        }
  _ -> Nothing

gpuElementwiseToMicro :: GPUElementwiseSched -> GPUMicroSchedule
gpuElementwiseToMicro s =
  GPUMicroSchedule
    { gmsGridTile = gesGridTile s,
      gmsTileTraversal = gesTraversal s,
      gmsBlockDims = gesBlockDims s,
      gmsThreadTile = gesThreadTile s,
      gmsKTile = 1,
      gmsSplitK = 1,
      gmsUseShared = gesUseShared s,
      gmsSmemPad = gesSmemPad s,
      gmsDoubleBuffer = False,
      gmsUseCpAsync = False,
      gmsUseWMMA = Nothing,
      gmsVecLoadWidth = gesVecLoadWidth s,
      gmsUnrollK = 1,
      gmsMinBlocksPerSM = gesMinBlocksPerSM s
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

-- | Validate structural and hardware-capacity invariants of a 'ClusterSchedule'.
-- Used by Phase-3 schedule construction and "Janus.Tensor.Compile.Verify".
validateClusterSchedule :: HardwareProfile -> ClusterSchedule -> Either String ()
validateClusterSchedule hw = \case
  ClusterScheduleDefault -> Right ()
  ClusterScheduleContract steps -> do
    let stepIds = map fst steps
    when (any (< 0) stepIds) $
      Left ("ClusterScheduleContract: negative step index in " <> show stepIds)
    when (hasDuplicates (sort stepIds)) $
      Left ("ClusterScheduleContract: duplicate step index in " <> show stepIds)
    mapM_ (validateClusterSchedule hw . snd) steps
  ClusterScheduleCPU cms -> do
    let ord = cmsLoopOrder cms
    when (not (null ord) && sort ord /= [0 .. length ord - 1]) $
      Left ("CPUMicroSchedule: cmsLoopOrder is not a valid axis permutation: " <> show ord)
    when (any (<= 0) (cmsTileL1 cms)) $
      Left ("CPUMicroSchedule: non-positive cmsTileL1: " <> show (cmsTileL1 cms))
    when (any (<= 0) (cmsTileL2 cms)) $
      Left ("CPUMicroSchedule: non-positive cmsTileL2: " <> show (cmsTileL2 cms))
    when (any (<= 0) (cmsTileL3 cms)) $
      Left ("CPUMicroSchedule: non-positive cmsTileL3: " <> show (cmsTileL3 cms))
    when (any (<= 0) (cmsRegTile cms)) $
      Left ("CPUMicroSchedule: non-positive cmsRegTile: " <> show (cmsRegTile cms))
    when (cmsVecWidth cms < 1) $
      Left ("CPUMicroSchedule: cmsVecWidth must be >= 1, got " <> show (cmsVecWidth cms))
    when (cmsPrefetchDist cms < 0) $
      Left ("CPUMicroSchedule: cmsPrefetchDist must be >= 0, got " <> show (cmsPrefetchDist cms))
    when (cmsGrainSize cms < 1) $
      Left ("CPUMicroSchedule: cmsGrainSize must be >= 1, got " <> show (cmsGrainSize cms))
    when (any (\(ax, uf) -> ax < 0 || uf < 1) (cmsUnroll cms)) $
      Left ("CPUMicroSchedule: invalid cmsUnroll entry: " <> show (cmsUnroll cms))
    when (any (< 0) (cmsParallelAxes cms)) $
      Left ("CPUMicroSchedule: negative axis in cmsParallelAxes: " <> show (cmsParallelAxes cms))
    case (cmsRegTile cms, cmsTileL2 cms, cmsTileL3 cms) of
      (mr : nr : _, mc : _, nc : _) -> do
        when (mc < mr) $
          Left ("CPUMicroSchedule: MC (" <> show mc <> ") < MR (" <> show mr <> ")")
        when (nc < nr) $
          Left ("CPUMicroSchedule: NC (" <> show nc <> ") < NR (" <> show nr <> ")")
      _ -> Right ()
  ClusterScheduleGPU gms -> do
    when (any (<= 0) (gmsGridTile gms)) $
      Left ("GPUMicroSchedule: non-positive gmsGridTile: " <> show (gmsGridTile gms))
    when (any (<= 0) (gmsThreadTile gms)) $
      Left ("GPUMicroSchedule: non-positive gmsThreadTile: " <> show (gmsThreadTile gms))
    let (bx, by, bz) = gmsBlockDims gms
    when (bx <= 0 || by <= 0 || bz <= 0) $
      Left ("GPUMicroSchedule: non-positive gmsBlockDims: " <> show (bx, by, bz))
    case hw of
      HWProfileGPU gp -> do
        let maxT = gpuMaxThreadsPerBlock gp
        when (bx * by * bz > maxT) $
          Left
            ( "GPUMicroSchedule: block threads "
                <> show (bx * by * bz)
                <> " exceed gpuMaxThreadsPerBlock ("
                <> show maxT
                <> ")"
            )
        when (isJust (gmsUseWMMA gms) && null (gpuWMMAShapes gp)) $
          Left "GPUMicroSchedule: gmsUseWMMA requested on GPU without Tensor Core shapes"
      HWProfileCPU _ -> Right ()
    when (gmsKTile gms < 1) $
      Left ("GPUMicroSchedule: gmsKTile must be >= 1, got " <> show (gmsKTile gms))
    when (gmsSplitK gms < 1) $
      Left ("GPUMicroSchedule: gmsSplitK must be >= 1, got " <> show (gmsSplitK gms))
    when (gmsSmemPad gms < 0) $
      Left ("GPUMicroSchedule: gmsSmemPad must be >= 0, got " <> show (gmsSmemPad gms))
    when (gmsVecLoadWidth gms `notElem` [1, 2, 4]) $
      Left ("GPUMicroSchedule: gmsVecLoadWidth must be 1, 2, or 4, got " <> show (gmsVecLoadWidth gms))
    when (gmsUnrollK gms < 1) $
      Left ("GPUMicroSchedule: gmsUnrollK must be >= 1, got " <> show (gmsUnrollK gms))
    when (gmsMinBlocksPerSM gms < 1) $
      Left ("GPUMicroSchedule: gmsMinBlocksPerSM must be >= 1, got " <> show (gmsMinBlocksPerSM gms))
  where
    hasDuplicates (x : y : rest) = x == y || hasDuplicates (y : rest)
    hasDuplicates _ = False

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
