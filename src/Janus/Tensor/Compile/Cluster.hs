{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Unified multi-output Cluster IR produced by the HiGHS ILP graph optimizer
-- and lowered polymorphically by both "Janus.Tensor.Lower.CPU" and
-- "Janus.Tensor.Lower.CUDA".
--
-- Covers every constructor of 'Janus.Tensor.IR.RawNode':
--
-- * 'ClusterFor': vertically, horizontally, and diagonally fused parallel loops
--   over a shared iteration domain @SIx i@ (including fused 'NReindex' gathers
--   and inner 'EReduce' / 'ERunSTScalar').
-- * 'ClusterScanSeq': fused pre-map + 1..K horizontal sequential scans + post-map.
-- * 'ClusterAssocScan': fused pre-map + parallel associative scan + post-map.
-- * 'ClusterScatter': fused source-domain loop + 1..K horizontal atomic scatters.
-- * 'ClusterContract': N-ary semiring contraction with absorbed 'IxIso'
--   transposes, optional fused leaf prologues, and fused same-shape output epilogue.
-- * 'ClusterRunAccum': Dex-style commutative-monoid accumulator with inlined producers.
-- * 'ClusterRunST': rank-2 local state with fused 'STNewMTab' init & frozen-copy epilogue.
-- * 'ClusterKernelPrim': opaque external Janus kernel barrier.
module Janus.Tensor.Compile.Cluster
  ( -- * Cluster Bindings & Sub-Ops
    SomeClusterBinding (..),
    SomeSeqScanOp (..),
    SeqScanStep (..),
    SomeScatterOp (..),
    SomeLeafPrologue (..),
    SomeSTInit (..),

    -- * Executable Fused Clusters
    FusedCluster (..),
    clusterId,
    clusterManifestOutputs,
    clusterExtraScratchBytes,
    clusterDeps,
    clusterIsPureForRemat,
    clusterApproxWork,

    -- * Complete Scheduled Cluster Plan & Diagnostics
    ILPStats (..),
    emptyILPStats,
    ClusterPlan (..),
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy)
import qualified Data.Set as Set
import Janus.Backend.C.Hardware (HardwareProfile)
import Janus.Tensor.Algebra (SomeCommMonoid, SomeMonoid, SomeSemiring, TensorScalar)
import Janus.Tensor.Compile.Layout (TensorLayout)
import Janus.Tensor.Compile.LoopSchedule (ClusterSchedule)
import Janus.Tensor.Compile.Schedule (BufferSlot)
import Janus.Tensor.Contract.Hypergraph (ContractionTree)
import Janus.Tensor.Custom (KernelPrimSpec (..), PrimPurity (..))
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    KernelCall (..),
    RawExpr (..),
    RawNode (..),
    STProgram (..),
    STStmt (..),
    rawNodeDigest,
  )
import Janus.Tensor.Index (SIx)

-- | A single scalar computation evaluated inside a fused loop body.
--
-- * When @cbManifest == False@: pure register-to-register vertical fusion
--   (never allocated in scratchpad, never written to memory).
-- * When @cbManifest == True@: written to its scratchpad/output buffer AND
--   bound in @leScalarVars@ at @cbScalarVar@ for downstream cluster consumers
--   (diagonal fusion!).
data SomeClusterBinding where
  SomeClusterBinding ::
    (TensorScalar a) =>
    { cbDigest :: !Digest,
      cbScalarVar :: !Int,
      cbManifest :: !Bool,
      cbNumElems :: !Int,
      cbElemBytes :: !Int,
      cbExpr :: !(RawExpr a)
    } ->
    SomeClusterBinding

-- | A single sequential scan step inside 'ClusterScanSeq'.
data SomeSeqScanOp where
  SomeSeqScan ::
    (TensorScalar a) =>
    { ssDigest :: !Digest,
      ssScalarVar :: !Int,
      ssManifest :: !Bool,
      ssNumElems :: !Int,
      ssElemBytes :: !Int,
      ssInitExpr :: !(RawExpr a),
      ssInputExpr :: !(RawExpr a),
      ssCarryVar :: !Int,
      ssElemVar :: !Int,
      ssStepExpr :: !(RawExpr a)
    } ->
    SomeSeqScanOp
  SomeSeqAssocScan ::
    (TensorScalar a) =>
    { sasDigest :: !Digest,
      sasScalarVar :: !Int,
      sasManifest :: !Bool,
      sasNumElems :: !Int,
      sasElemBytes :: !Int,
      sasMonoid :: !(SomeMonoid a),
      sasInputExpr :: !(RawExpr a)
    } ->
    SomeSeqScanOp

-- | A single topologically ordered step inside 'ClusterScanSeq' (allowing
-- arbitrary interleaved @map -> scan -> map -> scan -> map@ chains in one loop!).
data SeqScanStep
  = SeqStepBind !SomeClusterBinding
  | SeqStepScan !SomeSeqScanOp

-- | A single atomic commutative-monoid scatter inside 'ClusterScatter'.
data SomeScatterOp where
  SomeScatterOp ::
    (TensorScalar a) =>
    { scDigest :: !Digest,
      scCommMonoid :: !(SomeCommMonoid a),
      scDstShape :: !(SIx i),
      scDstElems :: !Int,
      scElemBytes :: !Int,
      scDstIx :: !(IxExpr i),
      scValExpr :: !(RawExpr a)
    } ->
    SomeScatterOp

-- | An inlined pointwise/reindex expression fused into a contraction leaf operand.
data SomeLeafPrologue (a :: K.Type) where
  SomeLeafPrologue ::
    { lpShape :: !(SIx j),
      lpIxVar :: !Int,
      lpExpr :: !(RawExpr a)
    } ->
    SomeLeafPrologue a

-- | An inlined producer expression fused directly into an 'STNewMTab' copy loop.
data SomeSTInit where
  SomeSTInit ::
    (TensorScalar a) =>
    { stiShape :: !(SIx i),
      stiIxVar :: !Int,
      stiExpr :: !(RawExpr a)
    } ->
    SomeSTInit

-- | Executable fused cluster covering the entire @Janus.Tensor@ IR.
data FusedCluster where
  ClusterFor ::
    { cfId :: !Int,
      cfShape :: !(SIx i),
      cfNumElems :: !Int,
      cfIxVar :: !Int,
      cfBindings :: ![SomeClusterBinding]
    } ->
    FusedCluster
  ClusterScanSeq ::
    { cssId :: !Int,
      cssShape :: !(SIx i),
      cssNumElems :: !Int,
      cssIxVar :: !Int,
      cssSteps :: ![SeqScanStep]
    } ->
    FusedCluster
  ClusterAssocScan ::
    (TensorScalar a) =>
    { casId :: !Int,
      casMonoid :: !(SomeMonoid a),
      casShape :: !(SIx i),
      casNumElems :: !Int,
      casIxVar :: !Int,
      casPreBindings :: ![SomeClusterBinding],
      casInputExpr :: !(RawExpr a),
      casDigest :: !Digest,
      casScalarVar :: !Int,
      casManifest :: !Bool,
      casElemBytes :: !Int,
      casPostBindings :: ![SomeClusterBinding],
      casExtraScratchBytes :: !Int
    } ->
    FusedCluster
  ClusterScatter ::
    { cscId :: !Int,
      cscSrcShape :: !(SIx j),
      cscSrcElems :: !Int,
      cscSrcVar :: !Int,
      cscPreBindings :: ![SomeClusterBinding],
      cscScatters :: ![SomeScatterOp]
    } ->
    FusedCluster
  ClusterContract ::
    (TensorScalar a) =>
    { ccId :: !Int,
      ccDigest :: !Digest,
      ccScalarVar :: !Int,
      ccManifest :: !Bool,
      ccSemiring :: !(SomeSemiring a),
      ccSpec :: !(ContractSpec i a),
      ccTree :: !ContractionTree,
      ccOutElems :: !Int,
      ccElemBytes :: !Int,
      ccIxVar :: !Int,
      ccLeafPrologues :: !(IM.IntMap (SomeLeafPrologue a)),
      ccPostBindings :: ![SomeClusterBinding],
      ccExtraScratchBytes :: !Int
    } ->
    FusedCluster
  ClusterRunAccum ::
    (TensorScalar a) =>
    { craId :: !Int,
      craDigest :: !Digest,
      craCommMonoid :: !(SomeCommMonoid a),
      craShape :: !(SIx i),
      craNumElems :: !Int,
      craElemBytes :: !Int,
      craProgram :: !(AccumProgram i a)
    } ->
    FusedCluster
  ClusterRunST ::
    (TensorScalar a) =>
    { crstId :: !Int,
      crstElemProxy :: !(Proxy a),
      crstDigest :: !Digest,
      crstScalarVar :: !Int,
      crstManifest :: !Bool,
      crstShape :: !(SIx i),
      crstNumElems :: !Int,
      crstElemBytes :: !Int,
      crstProgram :: !(STProgram Int),
      crstInlinedInits :: !(IM.IntMap SomeSTInit),
      crstIxVar :: !Int,
      crstPostBindings :: ![SomeClusterBinding],
      crstExtraScratchBytes :: !Int
    } ->
    FusedCluster
  ClusterKernelPrim ::
    { ckpId :: !Int,
      ckpCallDigest :: !Digest,
      ckpCall :: !(KernelCall inSpecs outSpecs),
      ckpOutputs :: ![(Digest, Int, Int)],
      ckpExtraScratchBytes :: !Int
    } ->
    FusedCluster

clusterId :: FusedCluster -> Int
clusterId = \case
  ClusterFor {cfId = i} -> i
  ClusterScanSeq {cssId = i} -> i
  ClusterAssocScan {casId = i} -> i
  ClusterScatter {cscId = i} -> i
  ClusterContract {ccId = i} -> i
  ClusterRunAccum {craId = i} -> i
  ClusterRunST {crstId = i} -> i
  ClusterKernelPrim {ckpId = i} -> i

-- | Return all manifest buffer outputs @(digest, numElems, elemBytes)@ written
-- by a cluster.
clusterManifestOutputs :: FusedCluster -> [(Digest, Int, Int)]
clusterManifestOutputs = \case
  ClusterFor {cfBindings = bs} -> bindingOuts bs
  ClusterScanSeq {cssSteps = steps} ->
    concatMap stepOuts steps
  ClusterAssocScan {casPreBindings = pre, casDigest = d, casManifest = m, casNumElems = n, casElemBytes = eb, casPostBindings = post} ->
    bindingOuts pre <> [(d, n, eb) | m] <> bindingOuts post
  ClusterScatter {cscPreBindings = pre, cscScatters = scs} ->
    bindingOuts pre <> [(scDigest s, scDstElems s, scElemBytes s) | s <- scs]
  ClusterContract {ccDigest = d, ccManifest = m, ccOutElems = n, ccElemBytes = eb, ccPostBindings = post} ->
    [(d, n, eb) | m] <> bindingOuts post
  ClusterRunAccum {craDigest = d, craNumElems = n, craElemBytes = eb} ->
    [(d, n, eb)]
  ClusterRunST {crstDigest = d, crstManifest = m, crstNumElems = n, crstElemBytes = eb, crstPostBindings = post} ->
    [(d, n, eb) | m] <> bindingOuts post
  ClusterKernelPrim {ckpOutputs = outs} ->
    outs
  where
    bindingOuts bs =
      [(cbDigest b, cbNumElems b, cbElemBytes b) | b <- bs, cbManifest b]
    stepOuts (SeqStepBind b) = bindingOuts [b]
    stepOuts (SeqStepScan s) = scanOuts s
    scanOuts (SomeSeqScan {ssDigest = d, ssManifest = m, ssNumElems = n, ssElemBytes = eb}) =
      [(d, n, eb) | m]
    scanOuts (SomeSeqAssocScan {sasDigest = d, sasManifest = m, sasNumElems = n, sasElemBytes = eb}) =
      [(d, n, eb) | m]

clusterExtraScratchBytes :: FusedCluster -> Int
clusterExtraScratchBytes = \case
  ClusterAssocScan {casExtraScratchBytes = b} -> b
  ClusterContract {ccExtraScratchBytes = b} -> b
  ClusterRunST {crstExtraScratchBytes = b} -> b
  ClusterKernelPrim {ckpExtraScratchBytes = b} -> b
  _ -> 0

-- | Collect all external buffer 'Digest's read by a cluster (excluding inputs
-- resolved via 'NInput', and normalized through @aliases@).
clusterDeps :: Map.Map Digest Digest -> FusedCluster -> Set.Set Digest
clusterDeps aliases cl =
  let ownOuts = Set.fromList [d | (d, _, _) <- clusterManifestOutputs cl]
      rawDeps = case cl of
        ClusterFor {cfBindings = bs} -> foldMap bindingDeps bs
        ClusterScanSeq {cssSteps = steps} ->
          foldMap stepDeps steps
        ClusterAssocScan {casPreBindings = pre, casInputExpr = inpE, casPostBindings = post} ->
          foldMap bindingDeps pre <> exprDeps inpE <> foldMap bindingDeps post
        ClusterScatter {cscPreBindings = pre, cscScatters = scs} ->
          foldMap bindingDeps pre <> foldMap scatterDeps scs
        ClusterContract {ccSpec = spec, ccLeafPrologues = prols, ccPostBindings = post} ->
          let opDeps =
                foldMap
                  ( \(eid, ContractOperand opN _) ->
                      case IM.lookup eid prols of
                        Just (SomeLeafPrologue _ _ e) -> exprDeps e
                        Nothing -> nodeDep opN
                  )
                  (zip [0 ..] (csOperands spec))
           in opDeps <> foldMap bindingDeps post
        ClusterRunAccum {craProgram = AccumProgram stms} ->
          foldMap accStmtDeps stms
        ClusterRunST {crstProgram = STProgram stms _, crstInlinedInits = inits, crstPostBindings = post} ->
          foldMap (stStmtDeps inits) stms <> foldMap bindingDeps post
        ClusterKernelPrim {ckpCall = call} ->
          hNodeDeps (kcArgs call)
   in Set.difference rawDeps ownOuts
  where
    resolveAlias d =
      case Map.lookup d aliases of
        Just d' | d' /= d -> resolveAlias d'
        _ -> d

    nodeDep :: RawNode k b -> Set.Set Digest
    nodeDep (NInput {}) = Set.empty
    nodeDep n = Set.singleton (resolveAlias (rawNodeDigest n))

    bindingDeps (SomeClusterBinding {cbExpr = e}) = exprDeps e

    stepDeps (SeqStepBind b) = bindingDeps b
    stepDeps (SeqStepScan s) = scanDeps s

    scanDeps (SomeSeqScan {ssInitExpr = iE, ssInputExpr = xE, ssStepExpr = sE}) =
      exprDeps iE <> exprDeps xE <> exprDeps sE
    scanDeps (SomeSeqAssocScan {sasInputExpr = xE}) = exprDeps xE

    scatterDeps (SomeScatterOp {scDstIx = ix, scValExpr = vE}) =
      ixDeps ix <> exprDeps vE

    hNodeDeps :: HNodeArgs specs -> Set.Set Digest
    hNodeDeps HNNil = Set.empty
    hNodeDeps (HNCons n rest) = nodeDep n <> hNodeDeps rest

    hExprDeps :: HExprArgs ts -> Set.Set Digest
    hExprDeps HANil = Set.empty
    hExprDeps (HACons e rest) = exprDeps e <> hExprDeps rest

    ixDeps :: IxExpr k -> Set.Set Digest
    ixDeps = \case
      RIxPair a b -> ixDeps a <> ixDeps b
      RIxFst p -> ixDeps p
      RIxSnd p -> ixDeps p
      RIxInL _ a -> ixDeps a
      RIxInR _ b -> ixDeps b
      RIxTag _ a -> ixDeps a
      RIxUntag a -> ixDeps a
      RIxApplyIso _ a -> ixDeps a
      RIxApplyPrism _ a -> ixDeps a
      RIxFromOrd _ e -> exprDeps e
      _ -> Set.empty

    exprDeps :: RawExpr b -> Set.Set Digest
    exprDeps = \case
      ELit {} -> Set.empty
      EScalarVar {} -> Set.empty
      EOrd _ ix -> ixDeps ix
      EShapeSize {} -> Set.empty
      EUnOp _ _ x -> exprDeps x
      EBinOp _ _ x y -> exprDeps x <> exprDeps y
      ECmp _ _ x y -> exprDeps x <> exprDeps y
      ESelect _ c t f -> exprDeps c <> exprDeps t <> exprDeps f
      EIf _ c t f -> exprDeps c <> exprDeps t <> exprDeps f
      ELet _ _ rhs body -> exprDeps rhs <> exprDeps body
      ECast _ x -> exprDeps x
      ERealPart _ x -> exprDeps x
      EImagPart _ x -> exprDeps x
      EMkComplex _ r i -> exprDeps r <> exprDeps i
      EIndex _ n ix -> nodeDep n <> ixDeps ix
      EReduce _ _ _ _ body -> exprDeps body
      EScalarPrim _ _ args -> hExprDeps args
      EAnnotate _ _ x -> exprDeps x
      EReadSTRef {} -> Set.empty
      EReadMTab _ _ _ ix -> ixDeps ix
      ERunSTScalar _ (STProgram stms r) ->
        foldMap (stStmtDeps IM.empty) stms <> exprDeps r
      EGuardedAffine _ _ ix _ body -> ixDeps ix <> exprDeps body

    accStmtDeps :: AccumStmt k b -> Set.Set Digest
    accStmtDeps = \case
      AccumWrite ix e -> ixDeps ix <> exprDeps e
      AccumParFor _ _ body -> foldMap accStmtDeps body
      AccumWhen c body -> exprDeps c <> foldMap accStmtDeps body

    stStmtDeps :: IM.IntMap SomeSTInit -> STStmt -> Set.Set Digest
    stStmtDeps inits = \case
      STNewRef _ e -> exprDeps e
      STWriteRef _ e -> exprDeps e
      STNewMTab tid _ n ->
        case IM.lookup tid inits of
          Just (SomeSTInit _ _ e) -> exprDeps e
          Nothing -> nodeDep n
      STWriteMTab _ _ ix e -> ixDeps ix <> exprDeps e
      STFor _ _ body -> foldMap (stStmtDeps inits) body
      STWhile c body -> exprDeps c <> foldMap (stStmtDeps inits) body
      STWhen c body -> exprDeps c <> foldMap (stStmtDeps inits) body

-- | Whether a cluster is pure and deterministic (safe to rematerialize during
-- Checkmate-style activation checkpointing).
clusterIsPureForRemat :: FusedCluster -> Bool
clusterIsPureForRemat = \case
  ClusterKernelPrim {ckpCall = call} -> kpPurity (kcSpec call) == PrimPure
  _ -> True

-- | Approximate relative compute work (element-ops) of a cluster for weighting
-- rematerialization cost in the Checkmate checkpointing MILP.
clusterApproxWork :: FusedCluster -> Double
clusterApproxWork = \case
  ClusterFor {cfNumElems = n, cfBindings = bs} ->
    fromIntegral (max 1 n * max 1 (length bs))
  ClusterScanSeq {cssNumElems = n, cssSteps = st} ->
    fromIntegral (max 1 n * max 1 (length st)) * 2.0
  ClusterAssocScan {casNumElems = n} ->
    fromIntegral (max 1 n) * 4.0
  ClusterScatter {cscSrcElems = n, cscScatters = scs} ->
    fromIntegral (max 1 n * max 1 (length scs)) * 3.0
  ClusterContract {ccOutElems = n} ->
    -- Contractions are typically O(N * K), much heavier than pointwise loops
    fromIntegral (max 1 n) * 32.0
  ClusterRunAccum {craNumElems = n} ->
    fromIntegral (max 1 n) * 4.0
  ClusterRunST {crstNumElems = n} ->
    fromIntegral (max 1 n) * 8.0
  ClusterKernelPrim {ckpOutputs = outs} ->
    fromIntegral (max 1 (sum [n | (_, n, _) <- outs])) * 16.0

-- | Diagnostics and optimization statistics from the HiGHS ILP backend.
data ILPStats = ILPStats
  { isNumIRNodes :: !Int,
    isNumClusters :: !Int,
    isNumManifestBuffers :: !Int,
    isNumInlinedEdges :: !Int,
    isNumFusedEdges :: !Int,
    isPhase1Objective :: !Double,
    isPhase2PeakBytes :: !Int,
    isNumRematClusters :: !Int,
    isNumNonDefaultLayouts :: !Int,
    isNumTiledClusters :: !Int,
    isNumVectorizedClusters :: !Int,
    isNumWMMAClusters :: !Int,
    isUsedFallback :: !Bool
  }
  deriving stock (Eq, Show)

emptyILPStats :: ILPStats
emptyILPStats =
  ILPStats
    { isNumIRNodes = 0,
      isNumClusters = 0,
      isNumManifestBuffers = 0,
      isNumInlinedEdges = 0,
      isNumFusedEdges = 0,
      isPhase1Objective = 0.0,
      isPhase2PeakBytes = 0,
      isNumRematClusters = 0,
      isNumNonDefaultLayouts = 0,
      isNumTiledClusters = 0,
      isNumVectorizedClusters = 0,
      isNumWMMAClusters = 0,
      isUsedFallback = False
    }

-- | Complete scheduled multi-cluster execution plan ready for CPU/CUDA lowering.
data ClusterPlan = ClusterPlan
  { cpRootDigest :: !Digest,
    -- | Ordered list of resolved caller-owned output digests matching the
    -- caller's requested output nodes 1-to-1.
    cpOutputList :: ![Digest],
    -- | All caller-owned direct-write output digests (singleton @{cpRootDigest}@
    -- for single-output graphs; all output digests for multi-output AD graphs).
    cpOutputDigests :: !(Set.Set Digest),
    cpAliases :: !(Map.Map Digest Digest),
    cpClusters :: ![FusedCluster],
    cpSlots :: !(Map.Map Digest BufferSlot),
    -- | Optional per-step active slot table used when Checkmate-style
    -- rematerialization executes a cluster more than once with distinct
    -- scratchpad lifetimes. Empty for single-execution plans.
    cpStepSlots :: !(IM.IntMap (Map.Map Digest BufferSlot)),
    -- | Selected physical N-D 'TensorLayout' for each manifest buffer whose
    -- layout differs from canonical row-major (or was explicitly hinted).
    cpLayouts :: !(Map.Map Digest TensorLayout),
    -- | Resolved concrete axis extents @[Int]@ for buffers in 'cpLayouts'.
    cpLayoutDims :: !(Map.Map Digest [Int]),
    -- | Per-cluster Phase-3 loop, tiling, vectorization, memory-hierarchy,
    -- and WMMA schedules keyed by @clusterId@.
    cpSchedules :: !(IM.IntMap ClusterSchedule),
    -- | Hardware profile used to synthesize this plan.
    cpHardware :: !(Maybe HardwareProfile),
    cpScratchBytes :: !Int,
    cpIsStatic :: !Bool,
    cpStats :: !ILPStats
  }
