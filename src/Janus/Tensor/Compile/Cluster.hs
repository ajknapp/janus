{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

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
    SomeKernelArgPrologue (..),
    SomeSTInit (..),
    RowLocalBufSpec (..),
    RowLocalStep (..),

    -- * Executable Fused Clusters
    FusedCluster (..),
    clusterId,
    clusterManifestOutputs,
    clusterExtraScratchBytes,
    clusterDeps,
    clusterRawDeps,
    clusterInputNames,
    clusterIsPureForRemat,
    clusterApproxWork,

    -- * Complete Scheduled Cluster Plan & Diagnostics
    ILPStats (..),
    emptyILPStats,
    ClusterPlan (..),

    -- * Fused 2D Tiled Transpose Matcher
    FusedSwap2DMatch (..),
    matchFusedSwap2D,

    -- * Zero-Copy DPS & Row-Local Vertical Fusion Helpers
    matchRootDisjointSlices,
    pruneDeadClusterManifests,
    cseClusterForBindings,
    adjustClusterSTExtraScratch,
    fuseRowLocalChains,
    fuseAssocScanUnpacks,
    splitClusterPlanInvariant,
    assignClusterWaves,
    repackClusterPlanWavefront,
  )
where

import qualified Data.ByteString as BS
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Backend.C.Hardware (HardwareProfile)
import Janus.Tensor.Algebra (SomeSemiring, TensorScalar)
import Janus.Tensor.Compile.Layout (TensorLayout, layoutIsRowMajor)
import Janus.Tensor.Compile.LoopSchedule (ClusterSchedule)
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    STMTabPlan (..),
    align64,
    analyzeSTMTabPlan,
    collectNodeInputNames,
    exprReadsDigestOnlyAtVar,
    packIntervals,
    stMultiDirectOutMap,
    stStmtsExtraBytesWithSkip,
  )
import Janus.Tensor.Contract.Hypergraph (ContractionTree)
import Janus.Tensor.Custom (KernelPrimSpec (..), PrimPurity (..))
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest (..),
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    KernelCall (..),
    MonoidSpec,
    RawExpr (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    hNodeArgsLen,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    ixExprShape,
    mkAnnotateExpr,
    mkBinOp,
    mkCast,
    mkCmp,
    mkGuardedAffine,
    mkIf,
    mkImagPart,
    mkIndex,
    mkLet,
    mkMkComplex,
    mkOrd,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkScalarPrim,
    mkScalarVar,
    mkSelect,
    mkUnOp,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index (DimEnv, IxIso (..), IxKind (..), IxMorph (..), IxPrism (..), SIx (..), eqSIx, isOrdinalIdentityIso, sixEvalSize, sixStaticSize)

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
      sasMonoid :: !(MonoidSpec a),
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
      scCommMonoid :: !(MonoidSpec a),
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

-- | An inlined pointwise\/reindex expression fused directly into a copy-in
-- 'ClusterKernelPrim' input argument (evaluated in-place into target output
-- buffer @kapTargetOutIdx@ with zero intermediate scratch allocation).
data SomeKernelArgPrologue where
  SomeKernelArgPrologue ::
    (TensorScalar a) =>
    { kapShape :: !(SIx j),
      kapIxVar :: !Int,
      kapExpr :: !(RawExpr a),
      kapTargetOutIdx :: !Int
    } ->
    SomeKernelArgPrologue

-- | An inlined producer expression fused directly into an 'STNewMTab' copy loop.
data SomeSTInit where
  SomeSTInit ::
    (TensorScalar a) =>
    { stiShape :: !(SIx i),
      stiIxVar :: !Int,
      stiExpr :: !(RawExpr a)
    } ->
    SomeSTInit

-- | Typed descriptor for one row-local L1\/@__shared__@ buffer allocated inside
-- a 'ClusterRowLocal' (holding @innerDim@ elements of type @a@ at @rlbByteOff@).
data RowLocalBufSpec where
  RowLocalBufSpec ::
    (TensorScalar a) =>
    { rlbProxy :: !(Proxy a),
      rlbTabId :: !Int, -- negative MTab ID bound in leSTMTabs
      rlbByteOff :: !Int -- 8-byte-aligned byte offset in row-local scratch
    } ->
    RowLocalBufSpec

-- | One fused stage inside a 'ClusterRowLocal' executed across @c in [0, innerDim)@
-- for a single outer row @r@.
data RowLocalStep = RowLocalStep
  { rlsIxVar :: !Int,
    rlsBindings :: ![SomeClusterBinding],
    rlsNeedsSyncBefore :: !Bool
  }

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
  -- | Multi-stage row-/batch-local vertical fusion over @SIxProd outer inner@
  -- (e.g., 1D row FFT butterfly chains, row-wise multi-stage scans/norms) where
  -- every intra-chain read accesses only the same outer row @r = RIxFst v@.
  -- Internal intermediates live exclusively in L1 stack (CPU) / @__shared__@
  -- (CUDA, 1 CTA per row), eliminating global HBM roundtrips & launches!
  ClusterRowLocal ::
    { crlId :: !Int,
      crlOuterShape :: !(SIx outer),
      crlInnerShape :: !(SIx inner),
      crlOuterDim :: !Int,
      crlInnerDim :: !Int,
      crlColVar :: !Int,
      crlLocalBufs :: !(Map.Map Digest RowLocalBufSpec),
      crlPeakRowBytes :: !Int,
      crlGlobalOuts :: !(Map.Map Digest (Int, Int)),
      crlSteps :: ![RowLocalStep]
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
      casMonoid :: !(MonoidSpec a),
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
      casPostUnpack :: !(Maybe (Int, Int, [SomeClusterBinding])),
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
      craCommMonoid :: !(MonoidSpec a),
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
  ClusterRunSTMulti ::
    { crsmId :: !Int,
      crsmCallDigest :: !Digest,
      crsmCall :: !(STMultiCall outs),
      crsmOutputs :: ![(Digest, Int, Int)],
      crsmInlinedInits :: !(IM.IntMap SomeSTInit),
      crsmExtraScratchBytes :: !Int
    } ->
    FusedCluster
  ClusterKernelPrim ::
    { ckpId :: !Int,
      ckpCallDigest :: !Digest,
      ckpCall :: !(KernelCall inSpecs outSpecs),
      ckpOutputs :: ![(Digest, Int, Int)],
      ckpArgPrologues :: !(IM.IntMap SomeKernelArgPrologue),
      ckpExtraScratchBytes :: !Int
    } ->
    FusedCluster
  ClusterIterate ::
    (TensorScalar a) =>
    { citId :: !Int,
      citDigest :: !Digest,
      citStepsShape :: !(SIx steps),
      citCtxNodes :: !(HNodeArgs ctxSpecs),
      citStateShape :: !(SIx st),
      citDiagShape :: !(SIx diag),
      citInitNode :: !(RawNode st a),
      citStepBody :: !(RawNode (IxSum st diag) a),
      citNumElems :: !Int,
      citElemBytes :: !Int,
      citStepPrePlan :: !(Maybe ClusterPlan),
      citStepLoopPlan :: !(Maybe ClusterPlan),
      citExtraScratchBytes :: !Int
    } ->
    FusedCluster

clusterId :: FusedCluster -> Int
clusterId = \case
  ClusterFor {cfId = i} -> i
  ClusterRowLocal {crlId = i} -> i
  ClusterScanSeq {cssId = i} -> i
  ClusterAssocScan {casId = i} -> i
  ClusterScatter {cscId = i} -> i
  ClusterContract {ccId = i} -> i
  ClusterRunAccum {craId = i} -> i
  ClusterRunST {crstId = i} -> i
  ClusterRunSTMulti {crsmId = i} -> i
  ClusterKernelPrim {ckpId = i} -> i
  ClusterIterate {citId = i} -> i

-- | Return all manifest buffer outputs @(digest, numElems, elemBytes)@ written
-- by a cluster.
clusterManifestOutputs :: FusedCluster -> [(Digest, Int, Int)]
clusterManifestOutputs = \case
  ClusterFor {cfBindings = bs} -> bindingOuts bs
  ClusterRowLocal {crlGlobalOuts = gOuts} ->
    [(d, nEl, eB) | (d, (nEl, eB)) <- Map.toList gOuts]
  ClusterScanSeq {cssSteps = steps} ->
    concatMap stepOuts steps
  ClusterAssocScan {casPreBindings = pre, casDigest = d, casManifest = m, casNumElems = n, casElemBytes = eb, casPostBindings = post, casPostUnpack = mUnp} ->
    bindingOuts pre <> [(d, n, eb) | m] <> bindingOuts post <> maybe [] (\(_, _, ubs) -> bindingOuts ubs) mUnp
  ClusterScatter {cscPreBindings = pre, cscScatters = scs} ->
    bindingOuts pre <> [(scDigest s, scDstElems s, scElemBytes s) | s <- scs]
  ClusterContract {ccDigest = d, ccManifest = m, ccOutElems = n, ccElemBytes = eb, ccPostBindings = post} ->
    [(d, n, eb) | m] <> bindingOuts post
  ClusterRunAccum {craDigest = d, craNumElems = n, craElemBytes = eb} ->
    [(d, n, eb)]
  ClusterRunST {crstDigest = d, crstManifest = m, crstNumElems = n, crstElemBytes = eb, crstPostBindings = post} ->
    [(d, n, eb) | m] <> bindingOuts post
  ClusterRunSTMulti {crsmOutputs = outs} ->
    outs
  ClusterKernelPrim {ckpOutputs = outs} ->
    outs
  ClusterIterate {citDigest = d, citNumElems = n, citElemBytes = eb} ->
    [(d, n, eb)]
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
  ClusterRunSTMulti {crsmExtraScratchBytes = b} -> b
  ClusterKernelPrim {ckpExtraScratchBytes = b} -> b
  ClusterIterate {citExtraScratchBytes = b} -> b
  _ -> 0

-- | Collect all external buffer 'Digest's read by a cluster (excluding inputs
-- resolved via 'NInput', and normalized through @aliases@).
clusterDeps :: Map.Map Digest Digest -> FusedCluster -> Set.Set Digest
clusterDeps aliases cl =
  let ownOuts = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
   in Set.difference (clusterRawDeps aliases cl) ownOuts
  where
    resolveA d =
      case Map.lookup d aliases of
        Just d' | d' /= d -> resolveA d'
        _ -> d

-- | All buffer digests read via 'EIndex' / operands / 'STNewMTab' anywhere
-- inside @cl@ (including any intra-cluster reads, before subtracting @ownOuts@).
clusterRawDeps :: Map.Map Digest Digest -> FusedCluster -> Set.Set Digest
clusterRawDeps aliases cl =
  case cl of
        ClusterFor {cfBindings = bs} -> foldMap bindingDeps bs
        ClusterRowLocal {crlSteps = stps} -> foldMap (foldMap bindingDeps . rlsBindings) stps
        ClusterScanSeq {cssSteps = steps} ->
          foldMap stepDeps steps
        ClusterAssocScan {casPreBindings = pre, casInputExpr = inpE, casPostBindings = post, casPostUnpack = mUnp} ->
          foldMap bindingDeps pre <> exprDeps inpE <> foldMap bindingDeps post <> maybe Set.empty (\(_, _, ubs) -> foldMap bindingDeps ubs) mUnp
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
        ClusterRunSTMulti {crsmCall = call, crsmInlinedInits = inits} ->
          foldMap (stStmtDeps inits) (smcStmts call)
        ClusterKernelPrim {ckpCall = call, ckpArgPrologues = argProls} ->
          hNodeDepsWithProls argProls 0 (kcArgs call)
        ClusterIterate {citCtxNodes = ctxs, citInitNode = initN} ->
          hNodeDepsWithProls IM.empty 0 ctxs <> nodeDep initN
  where
    resolveAlias d =
      case Map.lookup d aliases of
        Just d' | d' /= d -> resolveAlias d'
        _ -> d

    nodeDep :: RawNode k b -> Set.Set Digest
    nodeDep = \case
      NInput {} -> Set.empty
      NAnnotate d _ inner | Map.member d aliases -> nodeDep inner
      NReindex d (MorphIso iso) inner | isOrdinalIdentityIso iso && Map.member d aliases -> nodeDep inner
      n -> Set.singleton (resolveAlias (rawNodeDigest n))

    bindingDeps (SomeClusterBinding {cbExpr = e}) = exprDeps e

    stepDeps (SeqStepBind b) = bindingDeps b
    stepDeps (SeqStepScan s) = scanDeps s

    scanDeps (SomeSeqScan {ssInitExpr = iE, ssInputExpr = xE, ssStepExpr = sE}) =
      exprDeps iE <> exprDeps xE <> exprDeps sE
    scanDeps (SomeSeqAssocScan {sasInputExpr = xE}) = exprDeps xE

    scatterDeps (SomeScatterOp {scDstIx = ix, scValExpr = vE}) =
      ixDeps ix <> exprDeps vE

    hNodeDepsWithProls :: IM.IntMap SomeKernelArgPrologue -> Int -> HNodeArgs specs -> Set.Set Digest
    hNodeDepsWithProls _ _ HNNil = Set.empty
    hNodeDepsWithProls prols idx (HNCons n rest) =
      let thisDep = case IM.lookup idx prols of
            Just (SomeKernelArgPrologue _ _ e _) -> exprDeps e
            Nothing -> nodeDep n
       in thisDep <> hNodeDepsWithProls prols (idx + 1) rest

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

    sliceDeps :: STMTabSlice b -> Set.Set Digest
    sliceDeps s =
      foldMap exprDeps [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    stStmtDeps :: IM.IntMap SomeSTInit -> STStmt -> Set.Set Digest
    stStmtDeps inits = \case
      STNewRef _ e -> exprDeps e
      STWriteRef _ e -> exprDeps e
      STNewMTab tid _ n ->
        case IM.lookup tid inits of
          Just (SomeSTInit _ _ e) -> exprDeps e
          Nothing -> nodeDep n
      STWriteMTab _ _ ix e -> ixDeps ix <> exprDeps e
      STAtomicAddMTab _ _ ix e -> ixDeps ix <> exprDeps e
      STFor _ _ body -> foldMap (stStmtDeps inits) body
      STWhile c body -> exprDeps c <> foldMap (stStmtDeps inits) body
      STWhen c body -> exprDeps c <> foldMap (stStmtDeps inits) body
      STParFor _ _ body -> foldMap (stStmtDeps inits) body
      STReduce _ _ _ body _ -> exprDeps body
      STContractUpdate _ _ sA sB sC _ -> sliceDeps sA <> sliceDeps sB <> sliceDeps sC

-- | Collect all external 'NInput' tensor names directly referenced by a
-- cluster (used by CUDA lowering to avoid loading unused device pointers).
clusterInputNames :: Map.Map Digest Digest -> FusedCluster -> Set.Set Text.Text
clusterInputNames aliases = \case
  ClusterFor {cfBindings = bs} -> foldMap bindingIns bs
  ClusterRowLocal {crlSteps = stps} -> foldMap (foldMap bindingIns . rlsBindings) stps
  ClusterScanSeq {cssSteps = steps} -> foldMap stepIns steps
  ClusterAssocScan {casPreBindings = pre, casInputExpr = inpE, casPostBindings = post, casPostUnpack = mUnp} ->
    foldMap bindingIns pre <> exprIns inpE <> foldMap bindingIns post <> maybe Set.empty (\(_, _, ubs) -> foldMap bindingIns ubs) mUnp
  ClusterScatter {cscPreBindings = pre, cscScatters = scs} ->
    foldMap bindingIns pre <> foldMap scatterIns scs
  ClusterContract {ccSpec = spec, ccLeafPrologues = prols, ccPostBindings = post} ->
    let opIns =
          foldMap
            ( \(eid, ContractOperand opN _) ->
                case IM.lookup eid prols of
                  Just (SomeLeafPrologue _ _ e) -> exprIns e
                  Nothing -> nodeIns opN
            )
            (zip [0 ..] (csOperands spec))
     in opIns <> foldMap bindingIns post
  ClusterRunAccum {craProgram = AccumProgram stms} ->
    foldMap accStmtIns stms
  ClusterRunST {crstProgram = STProgram stms _, crstInlinedInits = inits, crstPostBindings = post} ->
    foldMap (stStmtIns inits) stms <> foldMap bindingIns post
  ClusterRunSTMulti {crsmCall = call, crsmInlinedInits = inits} ->
    foldMap (stStmtIns inits) (smcStmts call)
  ClusterKernelPrim {ckpCall = call, ckpArgPrologues = argProls} ->
    hNodeIns argProls 0 (kcArgs call)
  ClusterIterate {citCtxNodes = ctxs, citInitNode = initN, citStepBody = stepBody} ->
    let boundIns =
          Set.fromList
            ( iterStepInputName
                : iterStateInputName
                : [iterCtxInputName k | k <- [0 .. hNodeArgsLen ctxs - 1]]
            )
        freeStepIns = Set.difference (collectNodeInputNames stepBody) boundIns
     in freeStepIns <> hNodeIns IM.empty 0 ctxs <> nodeIns initN
  where
    nodeIns :: RawNode k b -> Set.Set Text.Text
    nodeIns = \case
      NInput _ nm _ -> Set.singleton nm
      NAnnotate d _ inner | Map.member d aliases -> nodeIns inner
      NReindex d (MorphIso iso) inner | isOrdinalIdentityIso iso && Map.member d aliases -> nodeIns inner
      _ -> Set.empty

    bindingIns (SomeClusterBinding {cbExpr = e}) = exprIns e

    stepIns (SeqStepBind b) = bindingIns b
    stepIns (SeqStepScan s) = scanIns s

    scanIns (SomeSeqScan {ssInitExpr = iE, ssInputExpr = xE, ssStepExpr = sE}) =
      exprIns iE <> exprIns xE <> exprIns sE
    scanIns (SomeSeqAssocScan {sasInputExpr = xE}) = exprIns xE

    scatterIns (SomeScatterOp {scDstIx = ix, scValExpr = vE}) =
      ixIns ix <> exprIns vE

    hNodeIns :: IM.IntMap SomeKernelArgPrologue -> Int -> HNodeArgs specs -> Set.Set Text.Text
    hNodeIns _ _ HNNil = Set.empty
    hNodeIns prols idx (HNCons n rest) =
      let thisIn = case IM.lookup idx prols of
            Just (SomeKernelArgPrologue _ _ e _) -> exprIns e
            Nothing -> nodeIns n
       in thisIn <> hNodeIns prols (idx + 1) rest

    hExprIns :: HExprArgs ts -> Set.Set Text.Text
    hExprIns HANil = Set.empty
    hExprIns (HACons e rest) = exprIns e <> hExprIns rest

    ixIns :: IxExpr k -> Set.Set Text.Text
    ixIns = \case
      RIxPair a b -> ixIns a <> ixIns b
      RIxFst p -> ixIns p
      RIxSnd p -> ixIns p
      RIxInL _ a -> ixIns a
      RIxInR _ b -> ixIns b
      RIxTag _ a -> ixIns a
      RIxUntag a -> ixIns a
      RIxApplyIso _ a -> ixIns a
      RIxApplyPrism _ a -> ixIns a
      RIxFromOrd _ e -> exprIns e
      _ -> Set.empty

    exprIns :: RawExpr b -> Set.Set Text.Text
    exprIns = \case
      ELit {} -> Set.empty
      EScalarVar {} -> Set.empty
      EOrd _ ix -> ixIns ix
      EShapeSize {} -> Set.empty
      EUnOp _ _ x -> exprIns x
      EBinOp _ _ x y -> exprIns x <> exprIns y
      ECmp _ _ x y -> exprIns x <> exprIns y
      ESelect _ c t f -> exprIns c <> exprIns t <> exprIns f
      EIf _ c t f -> exprIns c <> exprIns t <> exprIns f
      ELet _ _ rhs body -> exprIns rhs <> exprIns body
      ECast _ x -> exprIns x
      ERealPart _ x -> exprIns x
      EImagPart _ x -> exprIns x
      EMkComplex _ r i -> exprIns r <> exprIns i
      EIndex _ n ix -> nodeIns n <> ixIns ix
      EReduce _ _ _ _ body -> exprIns body
      EScalarPrim _ _ args -> hExprIns args
      EAnnotate _ _ x -> exprIns x
      EReadSTRef {} -> Set.empty
      EReadMTab _ _ _ ix -> ixIns ix
      ERunSTScalar _ (STProgram stms r) ->
        foldMap (stStmtIns IM.empty) stms <> exprIns r
      EGuardedAffine _ _ ix _ body -> ixIns ix <> exprIns body

    accStmtIns :: AccumStmt k b -> Set.Set Text.Text
    accStmtIns = \case
      AccumWrite ix e -> ixIns ix <> exprIns e
      AccumParFor _ _ body -> foldMap accStmtIns body
      AccumWhen c body -> exprIns c <> foldMap accStmtIns body

    sliceIns :: STMTabSlice b -> Set.Set Text.Text
    sliceIns s =
      foldMap exprIns [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    stStmtIns :: IM.IntMap SomeSTInit -> STStmt -> Set.Set Text.Text
    stStmtIns inits = \case
      STNewRef _ e -> exprIns e
      STWriteRef _ e -> exprIns e
      STNewMTab tid _ n ->
        case IM.lookup tid inits of
          Just (SomeSTInit _ _ e) -> exprIns e
          Nothing -> nodeIns n
      STWriteMTab _ _ ix e -> ixIns ix <> exprIns e
      STAtomicAddMTab _ _ ix e -> ixIns ix <> exprIns e
      STFor _ _ body -> foldMap (stStmtIns inits) body
      STWhile c body -> exprIns c <> foldMap (stStmtIns inits) body
      STWhen c body -> exprIns c <> foldMap (stStmtIns inits) body
      STParFor _ _ body -> foldMap (stStmtIns inits) body
      STReduce _ _ _ body _ -> exprIns body
      STContractUpdate _ _ sA sB sC _ -> sliceIns sA <> sliceIns sB <> sliceIns sC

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
  ClusterRowLocal {crlOuterDim = o, crlInnerDim = i, crlSteps = stps} ->
    fromIntegral (max 1 (o * i) * max 1 (sum (map (length . rlsBindings) stps)))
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
  ClusterRunSTMulti {crsmOutputs = outs} ->
    fromIntegral (max 1 (sum [n | (_, n, _) <- outs])) * 12.0
  ClusterKernelPrim {ckpOutputs = outs} ->
    fromIntegral (max 1 (sum [n | (_, n, _) <- outs])) * 16.0
  ClusterIterate {citNumElems = n} ->
    fromIntegral (max 1 n) * 64.0

-- | Diagnostics and optimization statistics from the HiGHS ILP backend.
data ILPStats = ILPStats
  { isNumIRNodes :: !Int,
    isNumClusters :: !Int,
    isNumManifestBuffers :: !Int,
    isNumInlinedEdges :: !Int,
    isNumFusedEdges :: !Int,
    isPhase1Objective :: !Double,
    isPhase1SolveTimeMs :: !Double,
    isPhase1MipGap :: !Double,
    isPhase1Cols :: !Int,
    isPhase1Rows :: !Int,
    isPhase1Optimal :: !Bool,
    isPhase2PeakBytes :: !Int,
    isTheoreticalLivePeakBytes :: !Int,
    isEstTotalFlops :: !Double,
    isEstMemoryBytes :: !Double,
    isEstFlopsPerByte :: !Double,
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
      isPhase1SolveTimeMs = 0.0,
      isPhase1MipGap = 0.0,
      isPhase1Cols = 0,
      isPhase1Rows = 0,
      isPhase1Optimal = False,
      isPhase2PeakBytes = 0,
      isTheoreticalLivePeakBytes = 0,
      isEstTotalFlops = 0.0,
      isEstMemoryBytes = 0.0,
      isEstFlopsPerByte = 0.0,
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
    -- | Zero-copy Destination-Passing Style (DPS) output slices: maps a
    -- producer digest directly to @(callerOutputIndex, byteOffsetInOutput)@
    -- when a root @concatTab@/@IxSum@/@IxProd@ pack cluster was eliminated.
    cpOutputSlices :: !(Map.Map Digest (Int, Int)),
    cpAliases :: !(Map.Map Digest Digest),
    cpClusters :: ![FusedCluster],
    cpSlots :: !(Map.Map Digest BufferSlot),
    -- | Optional per-step active slot table used when Checkmate-style
    -- rematerialization executes a cluster more than once with distinct
    -- scratchpad lifetimes. Empty for single-execution plans.
    cpStepSlots :: !(IM.IntMap (Map.Map Digest BufferSlot)),
    -- | Per-step byte offsets inside the shared scratchpad for each cluster's
    -- transient workspace ('clusterExtraScratchBytes'), interval-packed
    -- alongside intermediate buffers so workspace overlaps freed slots.
    cpExtraOffsets :: !(IM.IntMap Int),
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
    -- | 'True' when slots and 'cpExtraOffsets' are packed for concurrent
    -- multi-thread wavefront execution (disjoint per-wave extra scratch).
    cpIsWavePacked :: !Bool,
    cpStats :: !ILPStats
  }

--------------------------------------------------------------------------------
-- Fused 2D Tiled Transpose Matcher (IsoSwap with Optional Virtual Producer/Consumer)
--------------------------------------------------------------------------------

-- | Matched 2D transpose cluster over destination domain @SIxProd sa sb@
-- (@cols = size sa@, @rows = size sb@) whose primary binding reads its source
-- strictly through @IsoSwap sa sb@ (allowing an arbitrary virtual 'NFor'
-- producer in @fsmSrcExpr@ and arbitrary same-domain epilogue bindings in
-- @fsmPostBindings@!).
data FusedSwap2DMatch where
  FusedSwap2DMatch ::
    (TensorScalar a) =>
    { fsmRows :: !Int, -- size sb (src rows / dst cols)
      fsmCols :: !Int, -- size sa (src cols / dst rows)
      fsmSrcVar :: !Int, -- fresh index variable bound to src flat ordinal r*cols+c
      fsmSrcExpr :: !(RawExpr a), -- producer expression in src coordinates
      fsmDigest :: !Digest,
      fsmScalarVar :: !Int,
      fsmManifest :: !Bool,
      fsmPostBindings :: ![SomeClusterBinding]
    } ->
    FusedSwap2DMatch

matchFusedSwap2D ::
  forall i.
  DimEnv ->
  SIx i ->
  Int ->
  [SomeClusterBinding] ->
  Maybe FusedSwap2DMatch
matchFusedSwap2D dEnv sh ixVar = \case
  (SomeClusterBinding dig0 sVar0 man0 _ _ expr0 : postBs) ->
    case sh of
      SIxProd sa sb ->
        let cols = sixEvalSize dEnv sa
            rows = sixEvalSize dEnv sb
            srcSh = SIxProd sb sa
            srcVar = ixVar + 900001
         in if rows >= 16 && cols >= 16
              then case rewriteExprSwap sa sb srcSh srcVar expr0 of
                Just (exprSrc, True) ->
                  Just (FusedSwap2DMatch rows cols srcVar exprSrc dig0 sVar0 man0 postBs)
                _ -> Nothing
              else Nothing
      _ -> Nothing
  _ -> Nothing
  where
    rewriteExprSwap ::
      forall a b c.
      SIx a ->
      SIx b ->
      SIx (IxProd b a) ->
      Int ->
      RawExpr c ->
      Maybe (RawExpr c, Bool)
    rewriteExprSwap sa sb srcSh srcVar = goE
      where
        goE :: forall t. RawExpr t -> Maybe (RawExpr t, Bool)
        goE = \case
          e@(ELit {}) -> Just (e, False)
          e@(EScalarVar {}) -> Just (e, False)
          EOrd _ ix -> (\(ix', h) -> (mkOrd ix', h)) <$> goIx ix
          e@(EShapeSize {}) -> Just (e, False)
          EUnOp _ op x -> (\(x', h) -> (mkUnOp op x', h)) <$> goE x
          EBinOp _ op x y -> do
            (x', h1) <- goE x
            (y', h2) <- goE y
            Just (mkBinOp op x' y', h1 || h2)
          ECmp _ op x y -> do
            (x', h1) <- goE x
            (y', h2) <- goE y
            Just (mkCmp op x' y', h1 || h2)
          ESelect _ c t f -> do
            (c', h1) <- goE c
            (t', h2) <- goE t
            (f', h3) <- goE f
            Just (mkSelect c' t' f', h1 || h2 || h3)
          EIf _ c t f -> do
            (c', h1) <- goE c
            (t', h2) <- goE t
            (f', h3) <- goE f
            Just (mkIf c' t' f', h1 || h2 || h3)
          ELet _ v rhs body -> do
            (r', h1) <- goE rhs
            (b', h2) <- goE body
            Just (mkLet v r' b', h1 || h2)
          ECast _ x -> (\(x', h) -> (mkCast x', h)) <$> goE x
          ERealPart _ x -> (\(x', h) -> (mkRealPart x', h)) <$> goE x
          EImagPart _ x -> (\(x', h) -> (mkImagPart x', h)) <$> goE x
          EMkComplex _ r im -> do
            (r', h1) <- goE r
            (i', h2) <- goE im
            Just (mkMkComplex r' i', h1 || h2)
          EIndex _ n ix -> (\(ix', h) -> (mkIndex n ix', h)) <$> goIx ix
          EReduce _ m s v body ->
            if v == ixVar
              then Just (mkReduce m s v body, False)
              else (\(b', h) -> (mkReduce m s v b', h)) <$> goE body
          EScalarPrim _ spec args -> (\(a', h) -> (mkScalarPrim spec a', h)) <$> goH args
          EAnnotate _ attrs x -> (\(x', h) -> (mkAnnotateExpr attrs x', h)) <$> goE x
          e@(EReadSTRef {}) -> Just (e, False)
          EReadMTab _ tid s ix -> (\(ix', h) -> (mkReadMTab tid s ix', h)) <$> goIx ix
          ERunSTScalar {} -> Nothing
          EGuardedAffine _ aff ix dv body -> do
            (ix', h1) <- goIx ix
            if dv == ixVar
              then Just (mkGuardedAffine aff ix' dv body, h1)
              else do
                (b', h2) <- goE body
                Just (mkGuardedAffine aff ix' dv b', h1 || h2)

        goH :: HExprArgs ts -> Maybe (HExprArgs ts, Bool)
        goH HANil = Just (HANil, False)
        goH (HACons e rest) = do
          (e', h1) <- goE e
          (r', h2) <- goH rest
          Just (HACons e' r', h1 || h2)

        goIx :: forall k. IxExpr k -> Maybe (IxExpr k, Bool)
        goIx = \case
          ix@(RIxVar v _) ->
            if v == ixVar then Nothing else Just (ix, False)
          ix@(RIxConst {}) -> Just (ix, False)
          RIxPair x y -> do
            (x', h1) <- goIx x
            (y', h2) <- goIx y
            Just (RIxPair x' y', h1 || h2)
          RIxFst p -> (\(p', h) -> (RIxFst p', h)) <$> goIx p
          RIxSnd p -> (\(p', h) -> (RIxSnd p', h)) <$> goIx p
          RIxInL s x -> (\(x', h) -> (RIxInL s x', h)) <$> goIx x
          RIxInR s y -> (\(y', h) -> (RIxInR s y', h)) <$> goIx y
          RIxTag p x -> (\(x', h) -> (RIxTag p x', h)) <$> goIx x
          RIxUntag x -> (\(x', h) -> (RIxUntag x', h)) <$> goIx x
          RIxApplyIso iso inner ->
            case (iso, inner) of
              (IsoSwap sa' sb', RIxVar v _)
                | v == ixVar,
                  Just Refl <- eqSIx sa sa',
                  Just Refl <- eqSIx sb sb' ->
                    Just (RIxVar srcVar srcSh, True)
              _ -> (\(x', h) -> (RIxApplyIso iso x', h)) <$> goIx inner
          RIxApplyPrism pr inner -> (\(x', h) -> (RIxApplyPrism pr x', h)) <$> goIx inner
          RIxFromOrd s e -> (\(e', h) -> (RIxFromOrd s e', h)) <$> goE e

--------------------------------------------------------------------------------
-- Zero-Copy DPS Helpers (Root Slice Assembly & RunST Scratch Sizing)
--------------------------------------------------------------------------------

data SomeSliceLet where
  SomeSliceLet :: (TensorScalar b) => !(RawExpr b) -> SomeSliceLet

-- | Match a root 'ClusterFor' expression that purely assembles disjoint
-- contiguous producer buffers (e.g., nested @concatTab@ / @IxSum@ /
-- @IxProd (IxFin K) Grid@ channel packing) into @[(prodDigest, dstElemOff, elemCount)]@
-- covering @[0, rootNElems)@ with zero gaps, zero overlaps, and zero arithmetic.
matchRootDisjointSlices ::
  DimEnv ->
  Int ->
  Int ->
  RawExpr a ->
  Maybe [(Digest, Int, Int)]
matchRootDisjointSlices dEnv rootNElems ixVar rootExpr
  | rootNElems <= 0 = Nothing
  | otherwise = do
      rawSlices <- goExpr 0 (fromIntegral rootNElems) IM.empty rootExpr
      let coalesced = coalesce rawSlices
      if all (\(_, pN, _, srcLo, len) -> srcLo == 0 && len == pN) coalesced
        && sum [len | (_, _, _, _, len) <- coalesced] == rootNElems
        then Just [(d, dstLo, len) | (d, _, dstLo, _, len) <- coalesced]
        else Nothing
  where
    coalesce :: [(Digest, Int, Int, Int, Int)] -> [(Digest, Int, Int, Int, Int)]
    coalesce [] = []
    coalesce [x] = [x]
    coalesce (x@(d1, pN1, dst1, src1, len1) : y@(d2, _, dst2, src2, len2) : rest)
      | d1 == d2 && dst1 + len1 == dst2 && src1 + len1 == src2 =
          coalesce ((d1, pN1, dst1, src1, len1 + len2) : rest)
      | otherwise = x : coalesce (y : rest)

    -- Linear function @a * ord(ixVar) + b@ valid for all @ord(ixVar) in [lo, hi)@.
    evalOrd :: Int64 -> Int64 -> IM.IntMap SomeSliceLet -> RawExpr Int64 -> Maybe (Int64, Int64)
    evalOrd lo hi env = \case
      ELit _ k -> Just (0, k)
      EShapeSize _ sh -> Just (0, fromIntegral (sixEvalSize dEnv sh))
      EScalarVar _ vid _ ->
        case IM.lookup vid env of
          Just (SomeSliceLet (e :: RawExpr c))
            | Just Refl <- eqT @c @Int64 -> evalOrd lo hi (IM.delete vid env) e
          _ -> Nothing
      ELet _ vid rhs body -> evalOrd lo hi (IM.insert vid (SomeSliceLet rhs) env) body
      EOrd _ ix -> evalIxOrd lo hi env ix
      EBinOp _ BAdd x y -> do
        (a1, b1) <- evalOrd lo hi env x
        (a2, b2) <- evalOrd lo hi env y
        Just (a1 + a2, b1 + b2)
      EBinOp _ BSub x y -> do
        (a1, b1) <- evalOrd lo hi env x
        (a2, b2) <- evalOrd lo hi env y
        Just (a1 - a2, b1 - b2)
      EBinOp _ BMul x y -> do
        (a1, b1) <- evalOrd lo hi env x
        (a2, b2) <- evalOrd lo hi env y
        case (a1, a2) of
          (0, _) -> Just (b1 * a2, b1 * b2)
          (_, 0) -> Just (a1 * b2, b1 * b2)
          _ -> Nothing
      EBinOp _ BQuot x y -> do
        (a1, b1) <- evalOrd lo hi env x
        (a2, d) <- evalOrd lo hi env y
        if a2 == 0 && d > 0
          then
            let vLo = a1 * lo + b1
                vHi = a1 * (hi - 1) + b1
             in if vLo >= 0 && vHi >= 0 && (vLo `quot` d) == (vHi `quot` d)
                  then Just (0, vLo `quot` d)
                  else Nothing
          else Nothing
      EBinOp _ BRem x y -> do
        (a1, b1) <- evalOrd lo hi env x
        (a2, d) <- evalOrd lo hi env y
        if a2 == 0 && d > 0 && a1 >= 0
          then
            let vLo = a1 * lo + b1
                vHi = a1 * (hi - 1) + b1
             in if vLo >= 0 && vHi >= 0 && (vLo `quot` d) == (vHi `quot` d)
                  then let q = vLo `quot` d in Just (a1, b1 - q * d)
                  else Nothing
          else Nothing
      ESelect _ cond t f -> do
        b <- evalBool lo hi env cond
        evalOrd lo hi env (if b then t else f)
      EIf _ cond t f -> do
        b <- evalBool lo hi env cond
        evalOrd lo hi env (if b then t else f)
      _ -> Nothing

    evalIxOrd :: Int64 -> Int64 -> IM.IntMap SomeSliceLet -> IxExpr k -> Maybe (Int64, Int64)
    evalIxOrd lo hi env = \case
      RIxVar v _
        | v == ixVar -> Just (1, 0)
        | otherwise -> Nothing
      RIxConst k _ -> Just (0, fromIntegral k)
      RIxFromOrd _ e -> evalOrd lo hi env e
      RIxTag _ a -> evalIxOrd lo hi env a
      RIxUntag a -> evalIxOrd lo hi env a
      RIxInL _ a -> evalIxOrd lo hi env a
      RIxInR sa b -> do
        (a, c) <- evalIxOrd lo hi env b
        Just (a, c + fromIntegral (sixEvalSize dEnv sa))
      RIxFst p ->
        case ixExprShape p of
          SIxProd _ s2 -> do
            let d = fromIntegral (sixEvalSize dEnv s2) :: Int64
            (a1, b1) <- evalIxOrd lo hi env p
            if d > 0
              then
                let vLo = a1 * lo + b1
                    vHi = a1 * (hi - 1) + b1
                 in if vLo >= 0 && vHi >= 0 && (vLo `quot` d) == (vHi `quot` d)
                      then Just (0, vLo `quot` d)
                      else Nothing
              else Nothing
      RIxSnd p ->
        case ixExprShape p of
          SIxProd _ s2 -> do
            let d = fromIntegral (sixEvalSize dEnv s2) :: Int64
            (a1, b1) <- evalIxOrd lo hi env p
            if d > 0 && a1 >= 0
              then
                let vLo = a1 * lo + b1
                    vHi = a1 * (hi - 1) + b1
                 in if vLo >= 0 && vHi >= 0 && (vLo `quot` d) == (vHi `quot` d)
                      then let q = vLo `quot` d in Just (a1, b1 - q * d)
                      else Nothing
              else Nothing
      RIxPair a b -> do
        let d = fromIntegral (sixEvalSize dEnv (ixExprShape b)) :: Int64
        (a1, b1) <- evalIxOrd lo hi env a
        (a2, b2) <- evalIxOrd lo hi env b
        Just (a1 * d + a2, b1 * d + b2)
      RIxApplyIso iso inner
        | isOrdinalIdentityIso iso -> evalIxOrd lo hi env inner
        | otherwise -> Nothing
      RIxApplyPrism (PrismSlice _ _ off) inner -> do
        (a, b) <- evalIxOrd lo hi env inner
        Just (a, b + fromIntegral off)
      _ -> Nothing

    -- Extract a monotone linear/quotient expression @(a, b, d)@ meaning
    -- @(a * x + b) / d@ (with @a == 1, d >= 1@) over @[lo, hi)@.
    evalDivExpr :: Int64 -> Int64 -> IM.IntMap SomeSliceLet -> RawExpr Int64 -> Maybe (Int64, Int64)
    evalDivExpr lo hi env = \case
      EScalarVar _ vid _ ->
        case IM.lookup vid env of
          Just (SomeSliceLet (e :: RawExpr c))
            | Just Refl <- eqT @c @Int64 -> evalDivExpr lo hi (IM.delete vid env) e
          _ -> Nothing
      ELet _ vid rhs body -> evalDivExpr lo hi (IM.insert vid (SomeSliceLet rhs) env) body
      EBinOp _ BQuot x y -> do
        (a1, b1) <- evalOrd lo hi env x
        (a2, d) <- evalOrd lo hi env y
        if a1 == 1 && a2 == 0 && d > 0 && lo + b1 >= 0
          then Just (b1, d)
          else Nothing
      EOrd _ (RIxFst p) ->
        case ixExprShape p of
          SIxProd _ s2 -> do
            let d = fromIntegral (sixEvalSize dEnv s2) :: Int64
            (a1, b1) <- evalIxOrd lo hi env p
            if a1 == 1 && d > 0 && lo + b1 >= 0
              then Just (b1, d)
              else Nothing
      e -> do
        (a, b) <- evalOrd lo hi env e
        if a == 1 then Just (b, 1) else Nothing

    -- Constant-fold boolean condition if provably uniform on all of @[lo, hi)@.
    evalBool :: Int64 -> Int64 -> IM.IntMap SomeSliceLet -> RawExpr Bool -> Maybe Bool
    evalBool lo hi env = \case
      ELit _ b -> Just b
      EScalarVar _ vid _ ->
        case IM.lookup vid env of
          Just (SomeSliceLet (e :: RawExpr c))
            | Just Refl <- eqT @c @Bool -> evalBool lo hi (IM.delete vid env) e
          _ -> Nothing
      ELet _ vid rhs body -> evalBool lo hi (IM.insert vid (SomeSliceLet rhs) env) body
      EUnOp _ UNot x -> not <$> evalBool lo hi env x
      EBinOp _ BAnd x y -> do
        b1 <- evalBool lo hi env x
        if not b1 then Just False else evalBool lo hi env y
      EBinOp _ BOr x y -> do
        b1 <- evalBool lo hi env x
        if b1 then Just True else evalBool lo hi env y
      ECmp _ op (x :: RawExpr c) y
        | Just Refl <- eqT @c @Int64 -> do
            (bL, dL) <- evalDivExpr lo hi env x
            (aR, k) <- evalOrd lo hi env y
            if aR /= 0
              then Nothing
              else
                let vMin = (lo + bL) `quot` dL
                    vMax = (hi - 1 + bL) `quot` dL
                 in case op of
                      CLt -> if vMax < k then Just True else if vMin >= k then Just False else Nothing
                      CLe -> if vMax <= k then Just True else if vMin > k then Just False else Nothing
                      CGt -> if vMin > k then Just True else if vMax <= k then Just False else Nothing
                      CGe -> if vMin >= k then Just True else if vMax < k then Just False else Nothing
                      CEq -> if vMin == k && vMax == k then Just True else if vMax < k || vMin > k then Just False else Nothing
                      CNe -> if vMax < k || vMin > k then Just True else if vMin == k && vMax == k then Just False else Nothing
      _ -> Nothing

    -- Split @[lo, hi)@ at @mid@ (@lo < mid < hi@) where @cond@ is @trueIsLeft@
    -- on @[lo, mid)@ and @not trueIsLeft@ on @[mid, hi)@.
    splitCond :: Int64 -> Int64 -> IM.IntMap SomeSliceLet -> RawExpr Bool -> Maybe (Int64, Bool)
    splitCond lo hi env = \case
      EScalarVar _ vid _ ->
        case IM.lookup vid env of
          Just (SomeSliceLet (e :: RawExpr c))
            | Just Refl <- eqT @c @Bool -> splitCond lo hi (IM.delete vid env) e
          _ -> Nothing
      ELet _ vid rhs body -> splitCond lo hi (IM.insert vid (SomeSliceLet rhs) env) body
      EUnOp _ UNot x -> (\(m, tl) -> (m, not tl)) <$> splitCond lo hi env x
      ECmp _ op (x :: RawExpr c) y
        | Just Refl <- eqT @c @Int64 -> do
            (bL, dL) <- evalDivExpr lo hi env x
            (aR, k) <- evalOrd lo hi env y
            if aR /= 0
              then Nothing
              else
                let chk mid tl = if lo < mid && mid < hi then Just (mid, tl) else Nothing
                 in case op of
                      CLt -> chk (k * dL - bL) True
                      CLe -> chk ((k + 1) * dL - bL) True
                      CGe -> chk (k * dL - bL) False
                      CGt -> chk ((k + 1) * dL - bL) False
                      CEq ->
                        let segLo = k * dL - bL
                            segHi = (k + 1) * dL - bL
                         in if lo == segLo && segHi < hi
                              then Just (segHi, True)
                              else
                                if hi == segHi && segLo > lo
                                  then Just (segLo, False)
                                  else Nothing
                      CNe ->
                        let segLo = k * dL - bL
                            segHi = (k + 1) * dL - bL
                         in if lo == segLo && segHi < hi
                              then Just (segHi, False)
                              else
                                if hi == segHi && segLo > lo
                                  then Just (segLo, True)
                                  else Nothing
      _ -> Nothing

    goExpr :: Int64 -> Int64 -> IM.IntMap SomeSliceLet -> RawExpr b -> Maybe [(Digest, Int, Int, Int, Int)]
    goExpr lo hi env expr
      | lo >= hi = Just []
      | otherwise = case expr of
          ELet _ vid rhs body -> goExpr lo hi (IM.insert vid (SomeSliceLet rhs) env) body
          EScalarVar _ vid _ ->
            case IM.lookup vid env of
              Just (SomeSliceLet e) -> goExpr lo hi (IM.delete vid env) e
              Nothing -> Nothing
          EAnnotate _ _ x -> goExpr lo hi env x
          EIf _ cond t f -> goBranch lo hi env cond t f
          ESelect _ cond t f -> goBranch lo hi env cond t f
          EIndex _ prodNode ix -> do
            let pN = sixEvalSize dEnv (rawNodeShape prodNode)
                len = fromIntegral (hi - lo) :: Int
            if pN <= 0 || len <= 0
              then Nothing
              else do
                (a, b) <- evalIxOrd lo hi env ix
                if a == 1
                  then
                    let srcLo = fromIntegral (lo + b) :: Int
                     in if srcLo >= 0 && srcLo + len <= pN
                          then Just [(rawNodeDigest prodNode, pN, fromIntegral lo, srcLo, len)]
                          else Nothing
                  else
                    if a == 0 && len == 1
                      then
                        let srcLo = fromIntegral b :: Int
                         in if srcLo >= 0 && srcLo < pN
                              then Just [(rawNodeDigest prodNode, pN, fromIntegral lo, srcLo, 1)]
                              else Nothing
                      else Nothing
          _ -> Nothing

    goBranch :: Int64 -> Int64 -> IM.IntMap SomeSliceLet -> RawExpr Bool -> RawExpr b -> RawExpr b -> Maybe [(Digest, Int, Int, Int, Int)]
    goBranch lo hi env cond t f =
      case evalBool lo hi env cond of
        Just True -> goExpr lo hi env t
        Just False -> goExpr lo hi env f
        Nothing -> do
          (mid, trueIsLeft) <- splitCond lo hi env cond
          let (leftE, rightE) = if trueIsLeft then (t, f) else (f, t)
          ls <- goExpr lo mid env leftE
          rs <- goExpr mid hi env rightE
          Just (ls <> rs)

-- | Demote dead manifest stores (@cbManifest = True@) to pure register-only
-- | Fixed-point backward dead-cluster elimination and manifest pruning:
-- drops pure clusters whose manifest outputs are never read by any downstream
-- live cluster or caller output, marks unused manifest bindings @False@, and
-- removes dead non-manifest bindings inside 'ClusterFor'.
pruneDeadClusterManifests ::
  Map.Map Digest Digest ->
  Set.Set Digest ->
  [FusedCluster] ->
  [FusedCluster]
pruneDeadClusterManifests aliases outDigs clusters0 =
  let resolveA d = case Map.lookup d aliases of
        Just d' | d' /= d -> resolveA d'
        _ -> d
      outCanon = Set.map resolveA outDigs
      mustKeepImpure = \case
        ClusterKernelPrim {ckpCall = call} -> kpPurity (kcSpec call) /= PrimPure
        _ -> False
      -- Fixed-point backward reachability from root outputs + impure kernels.
      growLive liveSet =
        let active =
              [ cl
                | cl <- clusters0,
                  mustKeepImpure cl
                    || any (\(d, _, _) -> Set.member (resolveA d) liveSet) (clusterManifestOutputs cl)
              ]
            liveSet' = Set.union liveSet (Set.unions [clusterRawDeps aliases cl | cl <- active])
         in if Set.size liveSet' == Set.size liveSet
              then liveSet
              else growLive liveSet'
      liveReads = growLive outCanon
      isLive d = Set.member (resolveA d) liveReads
      clusterAlive cl =
        mustKeepImpure cl
          || any (\(d, _, _) -> isLive d) (clusterManifestOutputs cl)
      liveClusters = filter clusterAlive clusters0
      pruneBind b@(SomeClusterBinding {cbDigest = d, cbManifest = m}) =
        if m && not (isLive d) then b {cbManifest = False} else b
      -- Drop dead non-manifest bindings in ClusterFor whose scalar var is not
      -- referenced by any subsequent live binding.
      pruneDeadForBinds :: [SomeClusterBinding] -> [SomeClusterBinding]
      pruneDeadForBinds = fst . foldr step ([], IS.empty)
        where
          step b@(SomeClusterBinding _ sVar isMan _ _ ex) (acc, usedSc) =
            if isMan || IS.member sVar usedSc
              then (b : acc, IS.union (IS.delete sVar usedSc) (exprFreeScalarVars ex))
              else (acc, usedSc)
      pruneStep = \case
        SeqStepBind b -> SeqStepBind (pruneBind b)
        SeqStepScan s -> SeqStepScan (pruneScan s)
      pruneScan = \case
        s@(SomeSeqScan {ssDigest = d, ssManifest = m}) ->
          if m && not (isLive d) then s {ssManifest = False} else s
        s@(SomeSeqAssocScan {sasDigest = d, sasManifest = m}) ->
          if m && not (isLive d) then s {sasManifest = False} else s
      pruneCl = \case
        cl@(ClusterFor {cfBindings = bs}) ->
          cl {cfBindings = pruneDeadForBinds (map pruneBind bs)}
        cl@(ClusterScanSeq {cssSteps = ss}) ->
          cl {cssSteps = map pruneStep ss}
        cl@(ClusterAssocScan {casDigest = d, casManifest = m, casPreBindings = pre, casPostBindings = post, casPostUnpack = mUnp}) ->
          let post' = map pruneBind post
              mUnp' = fmap (\(k, v, ubs) -> (k, v, map pruneBind ubs)) mUnp
              m' = m && (isLive d || (null post' && maybe True (const False) mUnp'))
           in cl {casManifest = m', casPreBindings = map pruneBind pre, casPostBindings = post', casPostUnpack = mUnp'}
        cl@(ClusterScatter {cscPreBindings = pre}) ->
          cl {cscPreBindings = map pruneBind pre}
        cl@(ClusterContract {ccDigest = d, ccManifest = m, ccPostBindings = post}) ->
          let post' = map pruneBind post
              m' = m && (isLive d || null post')
           in cl {ccManifest = m', ccPostBindings = post'}
        cl@(ClusterRunST {crstDigest = d, crstManifest = m, crstPostBindings = post}) ->
          let post' = map pruneBind post
              m' = m && (isLive d || null post')
           in cl {crstManifest = m', crstPostBindings = post'}
        other -> other
   in map pruneCl liveClusters

exprFreeScalarVars :: RawExpr b -> IS.IntSet
exprFreeScalarVars = goE
  where
    goE :: forall c. RawExpr c -> IS.IntSet
    goE = \case
      EScalarVar _ v _ -> IS.singleton v
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> IS.union (goE x) (goE y)
      ECmp _ _ x y -> IS.union (goE x) (goE y)
      ESelect _ c t f -> IS.union (goE c) (IS.union (goE t) (goE f))
      EIf _ c t f -> IS.union (goE c) (IS.union (goE t) (goE f))
      ELet _ v r b -> IS.union (goE r) (IS.delete v (goE b))
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> IS.union (goE r) (goE i)
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ _ b -> goE b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram ss r) -> IS.union (foldMap goST ss) (goE r)
      EGuardedAffine _ _ ix _ b -> IS.union (goIx ix) (goE b)
      _ -> IS.empty
    goIx :: forall k. IxExpr k -> IS.IntSet
    goIx = \case
      RIxPair a b -> IS.union (goIx a) (goIx b)
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e
      _ -> IS.empty
    goH :: forall ts. HExprArgs ts -> IS.IntSet
    goH HANil = IS.empty
    goH (HACons e r) = IS.union (goE e) (goH r)
    goSl :: forall c. STMTabSlice c -> IS.IntSet
    goSl s = IS.unions (map goE [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s])
    goST = \case
      STNewRef _ e -> goE e
      STWriteRef _ e -> goE e
      STWriteMTab _ _ ix e -> IS.union (goIx ix) (goE e)
      STAtomicAddMTab _ _ ix e -> IS.union (goIx ix) (goE e)
      STFor _ _ ss -> foldMap goST ss
      STParFor _ _ ss -> foldMap goST ss
      STWhile c ss -> IS.union (goE c) (foldMap goST ss)
      STWhen c ss -> IS.union (goE c) (foldMap goST ss)
      STReduce _ _ _ e _ -> goE e
      STContractUpdate _ _ a b c _ -> IS.unions [goSl a, goSl b, goSl c]
      _ -> IS.empty

data SomeSiblingExpr where
  SomeSiblingExpr :: (TensorScalar a) => !(RawExpr a) -> SomeSiblingExpr

-- | Intra-cluster Common Subexpression Elimination across horizontally fused
-- sibling bindings inside a 'ClusterFor' (e.g. sharing 2D periodic stencil
-- index arithmetic, read-only input loads, and @u*v*v@ across @uNext@\/@vNext@
-- in @reaction-diffusion@, or shared @exp@/@sqrt@ in @hessian-saddle@).
-- Preserves SIMD vectorizability by only hoisting @Float@/@Double@/@Bool@
-- subexpressions when the cluster is a homogeneous vectorizable float cluster.
cseClusterForBindings :: FusedCluster -> FusedCluster
cseClusterForBindings cl@(ClusterFor {cfNumElems = cfN, cfBindings = bs})
  | length bs >= 2 =
      let writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bs]
          -- Detect whether this ClusterFor could be SIMD-vectorized so we don't
          -- inject Int64 non-manifest bindings into a vectorizable float cluster.
          allFloat = all (\(SomeClusterBinding _ _ _ _ _ (_ :: RawExpr a)) -> isJust (eqT @a @Float)) bs
          allDouble = all (\(SomeClusterBinding _ _ _ _ _ (_ :: RawExpr a)) -> isJust (eqT @a @Double)) bs
          hasNonVecOp :: forall a. RawExpr a -> Bool
          hasNonVecOp = \case
            EBinOp _ BQuot _ _ -> True
            EBinOp _ BRem _ _ -> True
            EReduce {} -> True
            ERunSTScalar {} -> True
            EGuardedAffine {} -> True
            EIndex _ _ ix -> ixHasFromOrdLoc ix
            EUnOp _ _ x -> hasNonVecOp x
            EBinOp _ _ x y -> hasNonVecOp x || hasNonVecOp y
            ECmp _ _ x y -> hasNonVecOp x || hasNonVecOp y
            ESelect _ c t f -> hasNonVecOp c || hasNonVecOp t || hasNonVecOp f
            EIf _ c t f -> hasNonVecOp c || hasNonVecOp t || hasNonVecOp f
            ELet _ _ r b -> hasNonVecOp r || hasNonVecOp b
            ECast _ x -> hasNonVecOp x
            ERealPart _ x -> hasNonVecOp x
            EImagPart _ x -> hasNonVecOp x
            EMkComplex _ r i -> hasNonVecOp r || hasNonVecOp i
            EAnnotate _ _ x -> hasNonVecOp x
            _ -> False
          ixHasFromOrdLoc :: forall k. IxExpr k -> Bool
          ixHasFromOrdLoc = \case
            RIxFromOrd {} -> True
            RIxPair a b -> ixHasFromOrdLoc a || ixHasFromOrdLoc b
            RIxFst p -> ixHasFromOrdLoc p
            RIxSnd p -> ixHasFromOrdLoc p
            RIxInL _ a -> ixHasFromOrdLoc a
            RIxInR _ b -> ixHasFromOrdLoc b
            RIxTag _ a -> ixHasFromOrdLoc a
            RIxUntag a -> ixHasFromOrdLoc a
            RIxApplyIso _ a -> ixHasFromOrdLoc a
            RIxApplyPrism _ a -> ixHasFromOrdLoc a
            _ -> False
          preserveVec = (allFloat || allDouble) && not (any (\(SomeClusterBinding _ _ _ _ _ e) -> hasNonVecOp e) bs)
          typeAllowed :: forall a. (TensorScalar a) => Proxy a -> Bool
          typeAllowed _
            | not preserveVec = True
            | allFloat = isJust (eqT @a @Float) || isJust (eqT @a @Bool)
            | allDouble = isJust (eqT @a @Double) || isJust (eqT @a @Bool)
            | otherwise = True
          isTriv :: forall a. RawExpr a -> Bool
          isTriv = \case
            ELit {} -> True
            EScalarVar {} -> True
            EShapeSize {} -> True
            EReadSTRef {} -> True
            EOrd _ (RIxVar {}) -> True
            EOrd _ (RIxConst {}) -> True
            _ -> False
          -- Check if an expression is safe to share from straight-line sibling scope
          -- (no side effects, no reads of cluster-written buffers, no OOB FromOrd).
          isSafeShare :: forall a. RawExpr a -> Bool
          isSafeShare = \case
            EReduce {} -> False
            ERunSTScalar {} -> False
            EReadSTRef {} -> False
            EReadMTab {} -> False
            EIf {} -> False
            EGuardedAffine {} -> False
            ELet {} -> False
            EScalarPrim {} -> False
            EIndex _ nd ix ->
              not (Set.member (rawNodeDigest nd) writtenDigs)
                && ixSafeShare ix
            EOrd _ ix -> ixSafeShare ix
            EUnOp _ _ x -> isSafeShare x
            EBinOp _ op x y ->
              let divSafe = case op of
                    BQuot -> case y of ELit _ c -> c /= 0; _ -> False
                    BRem -> case y of ELit _ c -> c /= 0; _ -> False
                    _ -> True
               in divSafe && isSafeShare x && isSafeShare y
            ECmp _ _ x y -> isSafeShare x && isSafeShare y
            ESelect _ c t f -> isSafeShare c && isSafeShare t && isSafeShare f
            ECast _ x -> isSafeShare x
            ERealPart _ x -> isSafeShare x
            EImagPart _ x -> isSafeShare x
            EMkComplex _ r i -> isSafeShare r && isSafeShare i
            EAnnotate _ _ x -> isSafeShare x
            _ -> True
          ixSafeShare :: forall k. IxExpr k -> Bool
          ixSafeShare = \case
            RIxPair a b -> ixSafeShare a && ixSafeShare b
            RIxFst p -> ixSafeShare p
            RIxSnd p -> ixSafeShare p
            RIxInL _ a -> ixSafeShare a
            RIxInR _ b -> ixSafeShare b
            RIxTag _ a -> ixSafeShare a
            RIxUntag a -> ixSafeShare a
            RIxApplyIso _ a -> ixSafeShare a
            RIxApplyPrism _ a -> ixSafeShare a
            RIxFromOrd _ e -> isSafeShare e
            _ -> True
          -- Collect straight-line subexpressions per sibling binding (post-order),
          -- recording which binding indices use each digest.
          scanOne ::
            forall a.
            (TensorScalar a) =>
            RawExpr a ->
            (Set.Set Digest, [(Digest, SomeSiblingExpr)]) ->
            (Set.Set Digest, [(Digest, SomeSiblingExpr)])
          scanOne expr acc@(vis, po) =
            let d = rawExprDigest expr
             in if Set.member d vis
                  then acc
                  else
                    let vis1 = Set.insert d vis
                        (vis2, po2) = case expr of
                          EOrd _ ix -> scanIx ix (vis1, po)
                          EUnOp _ _ x -> scanOne x (vis1, po)
                          EBinOp _ _ x y -> scanOne y (scanOne x (vis1, po))
                          ECmp _ _ x y -> scanOne y (scanOne x (vis1, po))
                          ESelect _ c t f -> scanOne f (scanOne t (scanOne c (vis1, po)))
                          ECast _ x -> scanOne x (vis1, po)
                          ERealPart _ x -> scanOne x (vis1, po)
                          EImagPart _ x -> scanOne x (vis1, po)
                          EMkComplex _ r i -> scanOne i (scanOne r (vis1, po))
                          EIndex _ _ ix -> scanIx ix (vis1, po)
                          EAnnotate _ _ x -> scanOne x (vis1, po)
                          _ -> (vis1, po)
                        po3 =
                          if not (isTriv expr)
                            && typeAllowed (Proxy @a)
                            && IS.null (exprFreeScalarVars expr)
                            && isSafeShare expr
                            then (d, SomeSiblingExpr expr) : po2
                            else po2
                     in (vis2, po3)
          scanIx ::
            forall k.
            IxExpr k ->
            (Set.Set Digest, [(Digest, SomeSiblingExpr)]) ->
            (Set.Set Digest, [(Digest, SomeSiblingExpr)])
          scanIx ix acc = case ix of
            RIxPair a b -> scanIx b (scanIx a acc)
            RIxFst p -> scanIx p acc
            RIxSnd p -> scanIx p acc
            RIxInL _ a -> scanIx a acc
            RIxInR _ b -> scanIx b acc
            RIxTag _ a -> scanIx a acc
            RIxUntag a -> scanIx a acc
            RIxApplyIso _ a -> scanIx a acc
            RIxApplyPrism _ a -> scanIx a acc
            RIxFromOrd _ e -> scanOne e acc
            _ -> acc
          perBind =
            [ let (_, revPo) = scanOne ex (Set.empty, [])
               in (bIdx, reverse revPo)
              | (bIdx, SomeClusterBinding _ _ _ _ _ ex) <- zip [0 :: Int ..] bs
            ]
          -- Count how many distinct sibling bindings use each digest.
          sibCounts :: Map.Map Digest Int
          sibCounts =
            foldl'
              (\m (_, items) -> foldl' (\m1 (d, _) -> Map.insertWith (+) d 1 m1) m items)
              Map.empty
              perBind
          -- Order shared subexpressions topologically (children before parents)
          -- in order of first appearance.
          allItems = concatMap snd perBind
          sharedList =
            let go _ [] = []
                go seen ((d, se) : rest)
                  | Set.member d seen = go seen rest
                  | Map.findWithDefault 0 d sibCounts >= 2 = (d, se) : go (Set.insert d seen) rest
                  | otherwise = go seen rest
             in go Set.empty allItems
       in if null sharedList
            then cl
            else
              let baseVar =
                    1
                      + maximum
                        ( 0
                            : [max sVar (IS.findMax (IS.insert 0 (exprFreeScalarVars ex))) | SomeClusterBinding _ sVar _ _ _ ex <- bs]
                        )
                  -- Build sequential bindings with substitution of earlier hoisted shared vars!
                  substE :: forall a. (TensorScalar a) => Map.Map Digest SomeSiblingExpr -> RawExpr a -> RawExpr a
                  substE env expr =
                    case Map.lookup (rawExprDigest expr) env of
                      Just (SomeSiblingExpr (repl :: RawExpr c))
                        | Just Refl <- eqT @a @c -> repl
                      _ -> case expr of
                        EOrd _ ix -> mkOrd (substIx env ix)
                        EUnOp _ op x -> mkUnOp op (substE env x)
                        EBinOp _ op x y -> mkBinOp op (substE env x) (substE env y)
                        ECmp _ op x y -> mkCmp op (substE env x) (substE env y)
                        ESelect _ c t f -> mkSelect (substE env c) (substE env t) (substE env f)
                        EIf _ c t f -> mkIf (substE env c) (substE env t) (substE env f)
                        ELet _ v r b -> mkLet v (substE env r) (substE env b)
                        ECast _ x -> mkCast (substE env x)
                        ERealPart _ x -> mkRealPart (substE env x)
                        EImagPart _ x -> mkImagPart (substE env x)
                        EMkComplex _ r i -> mkMkComplex (substE env r) (substE env i)
                        EIndex _ nd ix -> mkIndex nd (substIx env ix)
                        EReduce _ mon sh v b -> mkReduce mon sh v (substE env b)
                        EScalarPrim _ sp args -> mkScalarPrim sp (substH env args)
                        EAnnotate _ attrs x -> mkAnnotateExpr attrs (substE env x)
                        EReadMTab _ tid sh ix -> mkReadMTab tid sh (substIx env ix)
                        EGuardedAffine _ aff ix dv b -> mkGuardedAffine aff (substIx env ix) dv (substE env b)
                        other -> other
                  substIx :: forall k. Map.Map Digest SomeSiblingExpr -> IxExpr k -> IxExpr k
                  substIx env = \case
                    RIxPair a b -> RIxPair (substIx env a) (substIx env b)
                    RIxFst p -> RIxFst (substIx env p)
                    RIxSnd p -> RIxSnd (substIx env p)
                    RIxInL sb a -> RIxInL sb (substIx env a)
                    RIxInR sa b -> RIxInR sa (substIx env b)
                    RIxTag p a -> RIxTag p (substIx env a)
                    RIxUntag a -> RIxUntag (substIx env a)
                    RIxApplyIso iso a -> RIxApplyIso iso (substIx env a)
                    RIxApplyPrism pr a -> RIxApplyPrism pr (substIx env a)
                    RIxFromOrd s e -> RIxFromOrd s (substE env e)
                    other -> other
                  substH :: forall ts. Map.Map Digest SomeSiblingExpr -> HExprArgs ts -> HExprArgs ts
                  substH _ HANil = HANil
                  substH env (HACons e r) = HACons (substE env e) (substH env r)
                  buildHoisted _ env [] = ([], env)
                  buildHoisted vid env ((d, SomeSiblingExpr (e :: RawExpr a)) : rest) =
                    let e' = substE env e
                        vRef = mkScalarVar @a vid (Text.pack ("scse_" <> show vid))
                        b = SomeClusterBinding d vid False cfN 0 e'
                        env' = Map.insert d (SomeSiblingExpr vRef) env
                        (bsRest, envFinal) = buildHoisted (vid + 1) env' rest
                     in (b : bsRest, envFinal)
                  (hoistedBs, substMap) = buildHoisted (max 10000000 baseVar) Map.empty sharedList
                  bs' =
                    [ SomeClusterBinding dig sVar isMan sh lay (substE substMap ex)
                      | SomeClusterBinding dig sVar isMan sh lay ex <- bs
                    ]
               in cl {cfBindings = hoistedBs <> bs'}
cseClusterForBindings cl = cl

-- | Refine 'ClusterRunST' and 'ClusterRunSTMulti' extra scratchpad sizes once
-- final 'TensorLayout's are selected, subtracting top-level 'STNewMTab's that
-- will be direct-output DPS aliased or read-only zero-copy aliased.
adjustClusterSTExtraScratch ::
  DimEnv ->
  Map.Map Digest Digest ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  FusedCluster ->
  FusedCluster
adjustClusterSTExtraScratch dEnv aliases layouts layoutDims = \case
  cl@(ClusterRunST {crstDigest = dig, crstManifest = isMan, crstProgram = STProgram stms resId, crstInlinedInits = inits}) ->
    let directCand =
          if isMan && not (hasCustomLay dig)
            then IM.singleton resId dig
            else IM.empty
        stPlan = analyzeSTMTabPlan stms directCand
        skipAlloc = collectSkipAlloc stms inits stPlan
     in cl {crstExtraScratchBytes = stStmtsExtraBytesWithSkip dEnv skipAlloc stms}
  cl@(ClusterRunSTMulti {crsmCallDigest = callD, crsmCall = call, crsmInlinedInits = inits}) ->
    let directCand =
          IM.filter (not . hasCustomLay) (stMultiDirectOutMap callD (smcOuts call))
        stms = smcStmts call
        stPlan = analyzeSTMTabPlan stms directCand
        skipAlloc = collectSkipAlloc stms inits stPlan
     in cl {crsmExtraScratchBytes = stStmtsExtraBytesWithSkip dEnv skipAlloc stms}
  other -> other
  where
    resolveA d = case Map.lookup d aliases of
      Just d' | d' /= d -> resolveA d'
      _ -> d
    hasCustomLay dig =
      case (Map.lookup dig layouts, Map.lookup dig layoutDims) of
        (Just lay, Just dims) -> not (layoutIsRowMajor (length dims) lay)
        _ ->
          let d = resolveA dig
           in case (Map.lookup d layouts, Map.lookup d layoutDims) of
                (Just lay, Just dims) -> not (layoutIsRowMajor (length dims) lay)
                _ -> Map.member d layouts
    collectSkipAlloc stms inits stPlan =
      let roOk =
            IS.fromList
              [ tid
                | STNewMTab tid _ initNode <- stms,
                  IS.member tid (stmpReadOnlyIds stPlan),
                  IM.notMember tid inits,
                  not (hasCustomLay (rawNodeDigest initNode))
              ]
       in IS.union roOk (IM.keysSet (stmpDirectOutIds stPlan))

--------------------------------------------------------------------------------
-- 6. Row-/Batch-Local Vertical Fusion (`ClusterRowLocal`)
--------------------------------------------------------------------------------

data SomeRowProdSpec where
  SomeRowProdSpec ::
    (TensorScalar a) =>
    !(Proxy a) ->
    !Digest -> -- raw producing digest
    !Int -> -- birth step index
    !Int -> -- elemBytes
    SomeRowProdSpec

-- | Fuse topologically ordered chains of same-shape @SIxProd outer inner@
-- 'ClusterFor' clusters whose intra-chain dataflow is strictly row-local
-- (every read of an earlier stage indexes the exact same outer row @r = RIxFst v@,
-- with identical physical layout) into a single 'ClusterRowLocal' executing
-- entirely in L1 stack (CPU) / @__shared__@ (CUDA, 1 CTA per row).
--
-- Collapses multi-stage 1D row FFT butterfly chains (e.g., @schrodinger@
-- @cmul + perm + 6 butterfly stages = 16 kernels -> 1 kernel@) with zero
-- global intermediate roundtrips!
fuseRowLocalChains ::
  DimEnv ->
  Map.Map Digest Digest ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  [FusedCluster] ->
  [FusedCluster]
fuseRowLocalChains dEnv aliases layouts layoutDims directOutDigSet = go
  where
    maxRowLocalBytes = 32768 :: Int -- 32 KB L1 / __shared__ cap per row (fits 1024-pt Complex Double FFT)
    maxSkipLookahead = 8 :: Int

    resolveA d = case Map.lookup d aliases of
      Just d' | d' /= d -> resolveA d'
      _ -> d

    effectiveLay dig =
      case (Map.lookup dig layouts, Map.lookup dig layoutDims) of
        (Just lay, Just dims) -> if layoutIsRowMajor (length dims) lay then Nothing else Just lay
        _ ->
          let d = resolveA dig
           in case (Map.lookup d layouts, Map.lookup d layoutDims) of
                (Just lay, Just dims) -> if layoutIsRowMajor (length dims) lay then Nothing else Just lay
                _ -> Nothing

    align8 n = ((n + 7) `div` 8) * 8

    -- Reject clusters containing large inner EReduce (>= 32), ERunSTScalar, or EGuardedAffine.
    bindingsEligibleForRowLocal :: [SomeClusterBinding] -> Bool
    bindingsEligibleForRowLocal = all (\(SomeClusterBinding _ _ _ _ _ e) -> exprOk e)
      where
        hOk :: HExprArgs ts -> Bool
        hOk HANil = True
        hOk (HACons e r) = exprOk e && hOk r
        exprOk :: forall t. RawExpr t -> Bool
        exprOk = \case
          ELit {} -> True
          EScalarVar {} -> True
          EOrd {} -> True
          EShapeSize {} -> True
          EUnOp _ _ x -> exprOk x
          EBinOp _ _ x y -> exprOk x && exprOk y
          ECmp _ _ x y -> exprOk x && exprOk y
          ESelect _ c t f -> exprOk c && exprOk t && exprOk f
          EIf _ c t f -> exprOk c && exprOk t && exprOk f
          ELet _ _ r b -> exprOk r && exprOk b
          ECast _ x -> exprOk x
          ERealPart _ x -> exprOk x
          EImagPart _ x -> exprOk x
          EMkComplex _ r i -> exprOk r && exprOk i
          EIndex {} -> True
          EReduce _ _ rSh _ body -> sixEvalSize dEnv rSh < 32 && exprOk body
          EScalarPrim _ _ args -> hOk args
          EAnnotate _ _ x -> exprOk x
          EReadSTRef {} -> False
          EReadMTab {} -> False
          ERunSTScalar {} -> False
          EGuardedAffine {} -> False

    -- Check whether @ix@ is strictly row-local wrt @ixVar@ over @SIxProd outerSh innerSh@
    -- and extract the corresponding inner column index @IxExpr inner@ using @colVar@.
    extractRowLocalColIx ::
      forall outer inner k.
      Int -> -- ixVar
      SIx (IxProd outer inner) ->
      SIx inner ->
      Int -> -- colVar
      IxExpr k ->
      Maybe (IxExpr inner)
    extractRowLocalColIx ixVar prodSh innerSh colVar = goIx
      where
        isOuterFst :: forall m. IxExpr m -> Bool
        isOuterFst = \case
          RIxFst (RIxVar v s) -> v == ixVar && case eqSIx s prodSh of Just Refl -> True; Nothing -> False
          RIxTag _ a -> isOuterFst a
          RIxUntag a -> isOuterFst a
          RIxApplyIso (IsoRefl _) a -> isOuterFst a
          _ -> False

        goIx :: forall m. IxExpr m -> Maybe (IxExpr inner)
        goIx = \case
          RIxVar v s
            | v == ixVar ->
                case eqSIx s prodSh of
                  Just Refl -> Just (RIxVar colVar innerSh)
                  Nothing -> Nothing
          RIxPair a b
            | isOuterFst a ->
                case eqSIx (ixExprShape b) innerSh of
                  Just Refl -> Just b
                  Nothing -> Nothing
          RIxTag _ a -> goIx a
          RIxUntag a -> goIx a
          RIxApplyIso (IsoRefl _) a -> goIx a
          _ -> Nothing

    -- Check that EVERY EIndex in @bs@ targeting a digest in @chainProdMap@
    -- has matching physical layout AND a strictly row-local index!
    bindingsRowLocalCompat ::
      forall outer inner.
      Int ->
      SIx (IxProd outer inner) ->
      SIx inner ->
      Map.Map Digest SomeRowProdSpec -> -- canonical digest -> producer info
      [SomeClusterBinding] ->
      Bool
    bindingsRowLocalCompat ixVar prodSh innerSh prodMap =
      all (\(SomeClusterBinding _ _ _ _ _ e) -> checkE e)
      where
        checkH :: HExprArgs ts -> Bool
        checkH HANil = True
        checkH (HACons e r) = checkE e && checkH r
        checkIx :: forall k. IxExpr k -> Bool
        checkIx = \case
          RIxPair a b -> checkIx a && checkIx b
          RIxFst a -> checkIx a
          RIxSnd a -> checkIx a
          RIxInL _ a -> checkIx a
          RIxInR _ b -> checkIx b
          RIxTag _ a -> checkIx a
          RIxUntag a -> checkIx a
          RIxApplyIso _ a -> checkIx a
          RIxApplyPrism _ a -> checkIx a
          RIxFromOrd _ e -> checkE e
          _ -> True
        checkE :: forall t. RawExpr t -> Bool
        checkE = \case
          EOrd _ ix -> checkIx ix
          EUnOp _ _ x -> checkE x
          EBinOp _ _ x y -> checkE x && checkE y
          ECmp _ _ x y -> checkE x && checkE y
          ESelect _ c t f -> checkE c && checkE t && checkE f
          EIf _ c t f -> checkE c && checkE t && checkE f
          ELet _ _ r b -> checkE r && checkE b
          ECast _ x -> checkE x
          ERealPart _ x -> checkE x
          EImagPart _ x -> checkE x
          EMkComplex _ r i -> checkE r && checkE i
          EIndex _ (srcN :: RawNode sIx eA) ix ->
            checkIx ix
              && let dRead = rawNodeDigest srcN
                     cRead = resolveA dRead
                  in case Map.lookup cRead prodMap of
                       Nothing -> True
                       Just (SomeRowProdSpec (_ :: Proxy pA) dProd _ _) ->
                         case eqT @eA @pA of
                           Just Refl ->
                             effectiveLay dRead == effectiveLay dProd
                               && case extractRowLocalColIx ixVar prodSh innerSh 0 ix of
                                 Just _ -> True
                                 Nothing -> False
                           Nothing -> False
          EReduce _ _ _ rv b -> if rv == ixVar then True else checkE b
          EScalarPrim _ _ args -> checkH args
          EAnnotate _ _ x -> checkE x
          _ -> True

    -- Collect canonical digests in @prodMap@ read by a cluster's bindings.
    bindingsReadChainDigs :: Map.Map Digest SomeRowProdSpec -> [SomeClusterBinding] -> Set.Set Digest
    bindingsReadChainDigs prodMap = foldMap (\(SomeClusterBinding _ _ _ _ _ e) -> goE e)
      where
        goH :: HExprArgs ts -> Set.Set Digest
        goH HANil = Set.empty
        goH (HACons e r) = goE e <> goH r
        goIx :: forall k. IxExpr k -> Set.Set Digest
        goIx = \case
          RIxPair a b -> goIx a <> goIx b
          RIxFst a -> goIx a
          RIxSnd a -> goIx a
          RIxInL _ a -> goIx a
          RIxInR _ b -> goIx b
          RIxTag _ a -> goIx a
          RIxUntag a -> goIx a
          RIxApplyIso _ a -> goIx a
          RIxApplyPrism _ a -> goIx a
          RIxFromOrd _ e -> goE e
          _ -> Set.empty
        goE :: forall t. RawExpr t -> Set.Set Digest
        goE = \case
          EOrd _ ix -> goIx ix
          EUnOp _ _ x -> goE x
          EBinOp _ _ x y -> goE x <> goE y
          ECmp _ _ x y -> goE x <> goE y
          ESelect _ c t f -> goE c <> goE t <> goE f
          EIf _ c t f -> goE c <> goE t <> goE f
          ELet _ _ r b -> goE r <> goE b
          ECast _ x -> goE x
          ERealPart _ x -> goE x
          EImagPart _ x -> goE x
          EMkComplex _ r i -> goE r <> goE i
          EIndex _ srcN ix ->
            let cRead = resolveA (rawNodeDigest srcN)
             in goIx ix <> if Map.member cRead prodMap then Set.singleton cRead else Set.empty
          EReduce _ _ _ _ b -> goE b
          EScalarPrim _ _ args -> goH args
          EAnnotate _ _ x -> goE x
          _ -> Set.empty

    -- Rewrite EIndex targeting any canonical digest in @bufSpecMap@ to EReadMTab!
    rewriteBindingsRowLocal ::
      forall outer inner.
      Int ->
      SIx (IxProd outer inner) ->
      SIx inner ->
      Int -> -- colVar
      Map.Map Digest RowLocalBufSpec -> -- keyed by canonical digest
      [SomeClusterBinding] ->
      [SomeClusterBinding]
    rewriteBindingsRowLocal ixVar prodSh innerSh colVar bufMap =
      map (\(SomeClusterBinding d sv isMan nEl eB expr) -> SomeClusterBinding d sv isMan nEl eB (rwE expr))
      where
        rwH :: HExprArgs ts -> HExprArgs ts
        rwH HANil = HANil
        rwH (HACons e r) = HACons (rwE e) (rwH r)
        rwIx :: forall k. IxExpr k -> IxExpr k
        rwIx = \case
          RIxPair a b -> RIxPair (rwIx a) (rwIx b)
          RIxFst a -> RIxFst (rwIx a)
          RIxSnd a -> RIxSnd (rwIx a)
          RIxInL s a -> RIxInL s (rwIx a)
          RIxInR s b -> RIxInR s (rwIx b)
          RIxTag p a -> RIxTag p (rwIx a)
          RIxUntag a -> RIxUntag (rwIx a)
          RIxApplyIso iso a -> RIxApplyIso iso (rwIx a)
          RIxApplyPrism pr a -> RIxApplyPrism pr (rwIx a)
          RIxFromOrd s e -> RIxFromOrd s (rwE e)
          other -> other
        rwE :: forall t. RawExpr t -> RawExpr t
        rwE = \case
          EOrd _ ix -> mkOrd (rwIx ix)
          EUnOp _ op x -> mkUnOp op (rwE x)
          EBinOp _ op x y -> mkBinOp op (rwE x) (rwE y)
          ECmp _ op x y -> mkCmp op (rwE x) (rwE y)
          ESelect _ c t f -> mkSelect (rwE c) (rwE t) (rwE f)
          EIf _ c t f -> mkIf (rwE c) (rwE t) (rwE f)
          ELet _ v r b -> mkLet v (rwE r) (rwE b)
          ECast _ x -> mkCast (rwE x)
          ERealPart _ x -> mkRealPart (rwE x)
          EImagPart _ x -> mkImagPart (rwE x)
          EMkComplex _ r i -> mkMkComplex (rwE r) (rwE i)
          EIndex _ (srcN :: RawNode sIx eA) ix ->
            let ix' = rwIx ix
                cRead = resolveA (rawNodeDigest srcN)
             in case Map.lookup cRead bufMap of
                  Just (RowLocalBufSpec (_ :: Proxy pA) tabId _)
                    | Just Refl <- eqT @eA @pA,
                      Just colIx <- extractRowLocalColIx ixVar prodSh innerSh colVar ix' ->
                        mkReadMTab tabId innerSh colIx
                  _ -> mkIndex srcN ix'
          EReduce _ m s rv b -> if rv == ixVar then mkReduce m s rv b else mkReduce m s rv (rwE b)
          EScalarPrim _ sp args -> mkScalarPrim sp (rwH args)
          EAnnotate _ attrs x -> mkAnnotateExpr attrs (rwE x)
          other -> other

    addProdSpecs :: Int -> [SomeClusterBinding] -> Map.Map Digest SomeRowProdSpec -> Map.Map Digest SomeRowProdSpec
    addProdSpecs stepIdx bs m0 =
      foldl'
        ( \acc (SomeClusterBinding d _ isMan _ eB (_ :: RawExpr bA)) ->
            if isMan then Map.insert (resolveA d) (SomeRowProdSpec (Proxy @bA) d stepIdx eB) acc else acc
        )
        m0
        bs

    go :: [FusedCluster] -> [FusedCluster]
    go [] = []
    go (cl0 : rest0) =
      case cl0 of
        ClusterFor cid0 prodSh@(SIxProd outerSh innerSh) nElems0 ixVar0 bs0
          | let outerDim = sixEvalSize dEnv outerSh
                innerDim = sixEvalSize dEnv innerSh,
            outerDim >= 2,
            innerDim >= 2,
            innerDim <= 1024,
            outerDim * innerDim == nElems0,
            nElems0 >= 128,
            bindingsEligibleForRowLocal bs0 ->
              let prodMap0 = addProdSpecs 0 bs0 Map.empty
                  -- Scan forward greedily absorbing compatible same-shape ClusterFors.
                  collect ::
                    Int -> -- next step index
                    [(Int, [SomeClusterBinding])] -> -- reversed chain steps (ixVar, bs)
                    Map.Map Digest SomeRowProdSpec -> -- canonical digest -> producer spec
                    [FusedCluster] -> -- reversed skipped independent clusters
                    Set.Set Digest -> -- canonical digests produced by skipped clusters
                    [FusedCluster] -> -- remaining clusters
                    ([(Int, [SomeClusterBinding])], Map.Map Digest SomeRowProdSpec, [FusedCluster])
                  collect stepIdx chainAcc pm skippedAcc skippedDigs remCls =
                    case remCls of
                      [] -> (reverse chainAcc, pm, reverse skippedAcc)
                      (c : more) ->
                        case c of
                          ClusterFor _ shC _ ixC bsC
                            | Just Refl <- eqSIx shC prodSh,
                              bindingsEligibleForRowLocal bsC,
                              Set.null (Set.intersection (clusterDeps aliases c) skippedDigs),
                              bindingsRowLocalCompat ixC prodSh innerSh pm bsC ->
                                let pm' = addProdSpecs stepIdx bsC pm
                                 in collect (stepIdx + 1) ((ixC, bsC) : chainAcc) pm' skippedAcc skippedDigs more
                          _ ->
                            let cDeps = clusterDeps aliases c
                                prodKeys = Map.keysSet pm
                             in if not (Set.null (Set.intersection cDeps prodKeys)) || length skippedAcc >= maxSkipLookahead
                                  then (reverse chainAcc, pm, reverse skippedAcc <> remCls)
                                  else
                                    let cOuts = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs c]
                                     in collect stepIdx chainAcc pm (c : skippedAcc) (Set.union skippedDigs cOuts) more

                  (chainSteps, prodMap, afterClusters) =
                    collect 1 [(ixVar0, bs0)] prodMap0 [] Set.empty rest0
               in case buildRowLocal cid0 outerSh innerSh outerDim innerDim chainSteps prodMap afterClusters of
                    Just fusedCl -> fusedCl : go afterClusters
                    Nothing -> cl0 : go rest0
        _ -> cl0 : go rest0

    buildRowLocal ::
      forall outer inner.
      Int ->
      SIx outer ->
      SIx inner ->
      Int ->
      Int ->
      [(Int, [SomeClusterBinding])] ->
      Map.Map Digest SomeRowProdSpec ->
      [FusedCluster] ->
      Maybe FusedCluster
    buildRowLocal cid0 outerSh innerSh outerDim innerDim chainSteps prodMap afterClusters
      | length chainSteps < 2 = Nothing
      | otherwise =
          let prodSh = SIxProd outerSh innerSh
              outCanonSet = Set.map resolveA directOutDigSet
              laterReads =
                Set.union outCanonSet (Set.unions [clusterRawDeps aliases cl | cl <- afterClusters])
              -- Compute lastReadStep for every produced canonical digest across all steps in chain.
              stepReadSets =
                [ (stepIdx, bindingsReadChainDigs prodMap bs)
                  | (stepIdx, (_, bs)) <- zip [0 :: Int ..] chainSteps
                ]
              lastReadMap =
                foldl'
                  ( \acc (stepIdx, rSet) ->
                      foldl' (\m d -> Map.insertWith max d stepIdx m) acc (Set.toList rSet)
                  )
                  Map.empty
                  stepReadSets
              -- Digests that are read by at least one LATER step in the chain need a row-local buffer!
              bufDigs =
                [ (cDig, spec, lastR)
                  | (cDig, spec@(SomeRowProdSpec _ _ birth _)) <- Map.toList prodMap,
                    Just lastR <- [Map.lookup cDig lastReadMap],
                    lastR > birth
                ]
              internalBufDigs = [cDig | (cDig, _, _) <- bufDigs, not (Set.member cDig laterReads)]
           in if null internalBufDigs
                then Nothing
                else
                  let -- Greedy interval coloring of row-local buffers (reuse slot iff prevLastR < curBirth!)
                      sortedBufs = sortOn (\(_, SomeRowProdSpec _ _ birth _, _) -> birth) bufDigs
                      colorStep (slots, peakB, nextTab, canonMap, rawMap) (cDig, SomeRowProdSpec pA rawD birth eB, lastR) =
                        let needB = align8 (innerDim * eB)
                            findFree [] = Nothing
                            findFree ((sOff, sSize, sFreeAfter) : rs)
                              | sFreeAfter < birth && sSize >= needB = Just (sOff, sSize, rs)
                              | otherwise = case findFree rs of
                                  Nothing -> Nothing
                                  Just (fOff, fSz, rs') -> Just (fOff, fSz, (sOff, sSize, sFreeAfter) : rs')
                            (chosenOff, slots', peakB') =
                              case findFree slots of
                                Just (fOff, fSz, remSlots) ->
                                  (fOff, (fOff, fSz, lastR) : remSlots, peakB)
                                Nothing ->
                                  (peakB, (peakB, needB, lastR) : slots, peakB + needB)
                            spec = RowLocalBufSpec pA nextTab chosenOff
                         in (slots', peakB', nextTab - 1, Map.insert cDig spec canonMap, Map.insert rawD spec rawMap)
                      (_, peakRowBytes, _, canonBufMap, rawBufMap) =
                        foldl' colorStep ([], 0, -200001 :: Int, Map.empty, Map.empty) sortedBufs
                   in if peakRowBytes <= 0 || peakRowBytes > maxRowLocalBytes
                        then Nothing
                        else
                          let colVar = -300001 :: Int
                              -- Build global manifest outputs (only those live outside the chain!).
                              globalOuts =
                                Map.fromList
                                  [ (rawD, (outerDim * innerDim, eB))
                                    | (cDig, SomeRowProdSpec _ rawD _ eB) <- Map.toList prodMap,
                                      Set.member cDig laterReads
                                  ]
                              -- Rewrite steps and compute exact RAW/WAR/WAW syncBlock barriers
                              -- over physical byte offsets so reused row-local slots are 100% race-free!
                              buildSteps _ _ [] = []
                              buildSteps dirtyOffs readOffs ((stepIdx, (ixV, bs)) : more) =
                                let rDigs = snd (stepReadSets !! stepIdx)
                                    rOffs =
                                      IS.fromList
                                        [ rlbByteOff sp
                                          | d <- Set.toList rDigs,
                                            Just sp <- [Map.lookup d canonBufMap]
                                        ]
                                    wOffs =
                                      IS.fromList
                                        [ rlbByteOff sp
                                          | SomeClusterBinding d _ True _ _ _ <- bs,
                                            Just sp <- [Map.lookup (resolveA d) canonBufMap]
                                        ]
                                    needSync =
                                      not (IS.null (IS.intersection rOffs dirtyOffs))
                                        || not (IS.null (IS.intersection wOffs readOffs))
                                        || not (IS.null (IS.intersection wOffs dirtyOffs))
                                    dirtyNext = if needSync then wOffs else IS.union dirtyOffs wOffs
                                    readNext = if needSync then rOffs else IS.union readOffs rOffs
                                    bs' = rewriteBindingsRowLocal ixV prodSh innerSh colVar canonBufMap bs
                                 in RowLocalStep ixV bs' needSync : buildSteps dirtyNext readNext more
                              rlSteps = buildSteps IS.empty IS.empty (zip [0 :: Int ..] chainSteps)
                           in Just
                                ClusterRowLocal
                                  { crlId = cid0,
                                    crlOuterShape = outerSh,
                                    crlInnerShape = innerSh,
                                    crlOuterDim = outerDim,
                                    crlInnerDim = innerDim,
                                    crlColVar = colVar,
                                    crlLocalBufs = rawBufMap,
                                    crlPeakRowBytes = peakRowBytes,
                                    crlGlobalOuts = globalOuts,
                                    crlSteps = rlSteps
                                  }

-- | Partition a 'ClusterPlan' into @(prePlan, loopPlan, totalScratchBytes)@
-- for outer loop-invariant code motion (e.g. 'Janus.Tensor.Pack.iterateStepPtrs').
--
-- Clusters depending solely on constants and loop-invariant inputs (disjoint
-- from @variantInputs@), that are pure and do not write caller-owned outputs or
-- buffers overwritten in-place by loop-variant clusters, are hoisted into
-- @prePlan@ and run once before the iteration loop. Any hoisted buffer read by
-- @loopPlan@ is pinned at @[0 .. pinnedBytes)@ in the shared scratchpad while
-- all per-iteration slots start at @>= pinnedBytes@.
splitClusterPlanInvariant ::
  Set.Set Text.Text ->
  ClusterPlan ->
  Maybe (ClusterPlan, ClusterPlan, Int)
splitClusterPlanInvariant variantInputs cplan
  | not (IM.null (cpStepSlots cplan)) = Nothing
  | otherwise =
      let aliases = cpAliases cplan
          resolveA d =
            case Map.lookup d aliases of
              Just d' | d' /= d -> resolveA d'
              _ -> d
          outCanonSet =
            Set.fromList $
              map resolveA $
                cpRootDigest cplan
                  : Set.toList (cpOutputDigests cplan)
                  <> Map.keys (cpOutputSlices cplan)
          cls = zip [0 :: Int ..] (cpClusters cplan)
          clOuts cl = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
          clIsEff = \case
            ClusterKernelPrim {ckpCall = call} -> kpPurity (kcSpec call) == PrimEffectful
            _ -> False
          -- Initial forward pass: classify candidate invariant cluster indices
          initPass (invSet, preDigs) (idx, cl) =
            let inNames = clusterInputNames aliases cl
                deps = clusterDeps aliases cl
                outs = clOuts cl
                canHoist =
                  Set.disjoint inNames variantInputs
                    && Set.isSubsetOf deps preDigs
                    && not (clIsEff cl)
                    && Set.disjoint outs outCanonSet
             in if canHoist
                  then (IS.insert idx invSet, Set.union outs preDigs)
                  else (invSet, preDigs)
          (invSet0, _) = foldl initPass (IS.empty, Set.empty) cls
          -- Fixed point: demote any invariant cluster whose output digest is
          -- overwritten in-place by a loop cluster (or depends on a demoted cluster).
          demoteLoop invSet =
            let loopWritten =
                  Set.unions [clOuts cl | (idx, cl) <- cls, not (IS.member idx invSet)]
                stepCheck (keepSet, keptDigs) (idx, cl)
                  | not (IS.member idx invSet) = (keepSet, keptDigs)
                  | otherwise =
                      let outs = clOuts cl
                          deps = clusterDeps aliases cl
                       in if Set.disjoint outs loopWritten && Set.isSubsetOf deps keptDigs
                            then (IS.insert idx keepSet, Set.union outs keptDigs)
                            else (keepSet, keptDigs)
                (invSet', _) = foldl stepCheck (IS.empty, Set.empty) cls
             in if IS.size invSet' == IS.size invSet then invSet' else demoteLoop invSet'
          invFinal = demoteLoop invSet0
          preClusters = [cl | (idx, cl) <- cls, IS.member idx invFinal]
          loopClusters = [cl | (idx, cl) <- cls, not (IS.member idx invFinal)]
       in if null preClusters || null loopClusters
            then Nothing
            else
              let preDigs = Set.unions (map clOuts preClusters)
                  loopDeps = Set.unions [clusterRawDeps aliases cl | cl <- loopClusters]
                  pinnedDigs = Set.intersection preDigs loopDeps
                  -- Pack pinned invariant outputs contiguously at [0 .. pinnedBytes)
                  (pinnedSlots, pinnedBytes) =
                    foldl
                      ( \(acc, off) d ->
                          case Map.lookup d (cpSlots cplan) of
                            Nothing -> (acc, off)
                            Just sl ->
                              let off' = align64 off
                                  sl' = sl {bsOffsetBytes = off'}
                               in (Map.insert d sl' acc, align64 (off' + bsSizeBytes sl))
                      )
                      (Map.empty, 0)
                      (Set.toAscList pinnedDigs)
                  shiftSlot sl = sl {bsOffsetBytes = bsOffsetBytes sl + pinnedBytes}
                  preOnlySlots =
                    Map.map shiftSlot $
                      Map.filterWithKey (\d _ -> Set.member d preDigs && not (Set.member d pinnedDigs)) (cpSlots cplan)
                  loopOwnSlots =
                    Map.map shiftSlot $
                      Map.filterWithKey (\d _ -> not (Set.member d preDigs)) (cpSlots cplan)
                  preSlots = Map.union pinnedSlots preOnlySlots
                  loopSlots = Map.union pinnedSlots loopOwnSlots
                  slotPeak mp = foldl (\acc sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)) 0 (Map.elems mp)
                  preSlotPeak = align64 (slotPeak preSlots)
                  loopSlotPeak = align64 (slotPeak loopSlots)
                  -- IMPORTANT: preserve the Phase-2 cluster order. Slot offsets
                  -- were packed against Phase-2 lifetimes; reordering clusters
                  -- (e.g. into ASAP wave order) without repacking slots would
                  -- let buffers sharing an offset become simultaneously live.
                  -- Wave levels are only used to assign disjoint per-wave
                  -- extra-scratch offsets (keyed by original step index).
                  preWaved = assignClusterWaves aliases preClusters
                  loopWaved = assignClusterWaves aliases loopClusters
                  (preExOffs, preWaveEx) = packPerWaveExtraOffsets preSlotPeak preWaved
                  (loopExOffs, loopWaveEx) = packPerWaveExtraOffsets loopSlotPeak loopWaved
                  preScratch = align64 (preSlotPeak + preWaveEx)
                  loopScratch = align64 (loopSlotPeak + loopWaveEx)
                  totalScratch = max preScratch loopScratch
                  prePlan =
                    cplan
                      { cpRootDigest = Digest BS.empty,
                        cpOutputList = [],
                        cpOutputDigests = Set.empty,
                        cpOutputSlices = Map.empty,
                        cpClusters = preClusters,
                        cpSlots = preSlots,
                        cpStepSlots = IM.empty,
                        cpExtraOffsets = preExOffs,
                        cpScratchBytes = totalScratch
                      }
                  loopPlan =
                    cplan
                      { cpClusters = loopClusters,
                        cpSlots = loopSlots,
                        cpStepSlots = IM.empty,
                        cpExtraOffsets = loopExOffs,
                        cpScratchBytes = totalScratch
                      }
               in Just (prePlan, loopPlan, totalScratch)

-- | Fuse a small inner-unpack 'ClusterFor' over @SIxProd scanShape (SIxFin k)@
-- (@2 <= k <= 8@, e.g. unpacking a 'JanusStruct' / 'SIMDPair' scan element
-- into @[N, 2]@ in @sierpinski@) directly into the immediately preceding
-- 'ClusterAssocScan' as 'casPostUnpack', eliminating the @O(N)@ intermediate
-- scan buffer completely!
fuseAssocScanUnpacks ::
  Map.Map Digest Digest ->
  Set.Set Digest ->
  [FusedCluster] ->
  [FusedCluster]
fuseAssocScanUnpacks aliases outCanonSet = go
  where
    resolveA d =
      case Map.lookup d aliases of
        Just d' | d' /= d -> resolveA d'
        _ -> d

    go [] = []
    go [c] = [c]
    go (c1 : c2 : rest) =
      case tryFuse c1 c2 rest of
        Just fused -> go (fused : rest)
        Nothing -> c1 : go (c2 : rest)

    tryFuse :: FusedCluster -> FusedCluster -> [FusedCluster] -> Maybe FusedCluster
    tryFuse
      cl1@(ClusterAssocScan {casShape = scanSh, casInputExpr = (_ :: RawExpr scanA), casDigest = scanDig, casScalarVar = sVar, casPostBindings = [], casPostUnpack = Nothing})
      cl2@(ClusterFor {cfShape = cfSh2, cfIxVar = ixVar2, cfBindings = bs2})
      laterCls =
        let scanCanon = resolveA scanDig
            laterReads = Set.unions [clusterRawDeps aliases cl | cl <- laterCls]
            sVarClashes = any (\(SomeClusterBinding _ sv _ _ _ _) -> sv == sVar) bs2
         in case cfSh2 of
              SIxProd outerSh innerSh
                | Just Refl <- eqSIx outerSh scanSh,
                  Just innerK <- sixStaticSize innerSh,
                  innerK >= 2 && innerK <= 8,
                  Set.member scanCanon (clusterRawDeps aliases cl2),
                  not (Set.member scanCanon outCanonSet),
                  not (Set.member scanCanon laterReads),
                  not sVarClashes,
                  Just bs2' <- mapM (rewriteBinding (Proxy @scanA) scanCanon sVar ixVar2 innerK) bs2 ->
                    Just (cl1 {casManifest = False, casPostUnpack = Just (innerK, ixVar2, bs2')})
              _ -> Nothing
    tryFuse _ _ _ = Nothing

    isRowIdx :: Int -> Int -> IxExpr k -> Bool
    isRowIdx ixVar2 innerK = \case
      RIxFst (RIxVar v _) -> v == ixVar2
      RIxFromOrd _ (EBinOp _ BQuot (EOrd _ (RIxVar v _)) (ELit _ (k :: c)))
        | Just Refl <- eqT @c @Int64 -> v == ixVar2 && k == fromIntegral innerK
      RIxApplyIso iso a -> isOrdinalIdentityIso iso && isRowIdx ixVar2 innerK a
      _ -> False

    rewriteBinding ::
      forall scanA.
      (TensorScalar scanA) =>
      Proxy scanA ->
      Digest ->
      Int ->
      Int ->
      Int ->
      SomeClusterBinding ->
      Maybe SomeClusterBinding
    rewriteBinding pA scanCanon sVar ixVar2 innerK (SomeClusterBinding d sv isM nEl eB expr) =
      (\e' -> SomeClusterBinding d sv isM nEl eB e') <$> rwExpr pA scanCanon sVar ixVar2 innerK expr

    rwExpr ::
      forall scanA b.
      (TensorScalar scanA) =>
      Proxy scanA ->
      Digest ->
      Int ->
      Int ->
      Int ->
      RawExpr b ->
      Maybe (RawExpr b)
    rwExpr _ scanCanon sVar ixVar2 innerK = goE
      where
        goIx :: IxExpr k -> Maybe (IxExpr k)
        goIx = \case
          RIxPair a b -> RIxPair <$> goIx a <*> goIx b
          RIxFst p -> RIxFst <$> goIx p
          RIxSnd p -> RIxSnd <$> goIx p
          RIxInL s a -> RIxInL s <$> goIx a
          RIxInR s b -> RIxInR s <$> goIx b
          RIxTag p a -> RIxTag p <$> goIx a
          RIxUntag a -> RIxUntag <$> goIx a
          RIxApplyIso iso a -> RIxApplyIso iso <$> goIx a
          RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx a
          RIxFromOrd s e -> RIxFromOrd s <$> goE e
          other -> Just other

        goH :: HExprArgs ts -> Maybe (HExprArgs ts)
        goH HANil = Just HANil
        goH (HACons e r) = HACons <$> goE e <*> goH r

        goE :: forall c. RawExpr c -> Maybe (RawExpr c)
        goE = \case
          e@(ELit {}) -> Just e
          e@(EScalarVar {}) -> Just e
          EOrd _ ix -> mkOrd <$> goIx ix
          e@(EShapeSize {}) -> Just e
          EUnOp _ op x -> mkUnOp op <$> goE x
          EBinOp _ op x y -> mkBinOp op <$> goE x <*> goE y
          ECmp _ op x y -> mkCmp op <$> goE x <*> goE y
          ESelect _ c t f -> mkSelect <$> goE c <*> goE t <*> goE f
          EIf _ c t f -> mkIf <$> goE c <*> goE t <*> goE f
          ELet _ v rhs body -> mkLet v <$> goE rhs <*> goE body
          ECast _ x -> mkCast <$> goE x
          ERealPart _ x -> mkRealPart <$> goE x
          EImagPart _ x -> mkImagPart <$> goE x
          EMkComplex _ r i -> mkMkComplex <$> goE r <*> goE i
          EIndex _ (n :: RawNode j c) ix ->
            if resolveA (rawNodeDigest n) == scanCanon
              then case eqT @c @scanA of
                Just Refl | isRowIdx ixVar2 innerK ix -> Just (mkScalarVar sVar (Text.pack "scan_val"))
                _ -> Nothing
              else mkIndex n <$> goIx ix
          EReduce {} -> Nothing
          EScalarPrim _ sp args -> mkScalarPrim sp <$> goH args
          EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> goE x
          EReadSTRef {} -> Nothing
          EReadMTab {} -> Nothing
          ERunSTScalar {} -> Nothing
          EGuardedAffine {} -> Nothing

-- | Repack intermediate scratchpad slots of a 'ClusterPlan' by true-RAW
-- wavefront intervals rather than DFS cluster step indices, eliminating false
-- WAR \/ WAW slot-reuse hazards between independent parallel clusters inside
-- cooperative single-kernel GPU execution. Leaves step-pinned plans
-- (@not (IM.null (cpStepSlots cp))@) untouched.
-- | Assign ASAP wavefront levels to a topologically ordered cluster list.
-- Same-size pointwise 'ClusterFor' producer -> consumer chains share the same
-- wave (zero intermediate barrier); hard RAW, WAW, and WAR dependencies advance
-- the wave by 1.
assignClusterWaves :: Map.Map Digest Digest -> [FusedCluster] -> [(Int, FusedCluster)]
assignClusterWaves aliases cls = assignW cls Map.empty Map.empty []
  where
    resolveA d =
      case Map.lookup d aliases of
        Just d' | d' /= d -> resolveA d'
        _ -> d
    clusterPtInfo rDigs = \case
      ClusterFor _ _ nElems ixVar bs | nElems > 1 ->
        let locSet =
              Set.filter
                (\d -> all (\(SomeClusterBinding _ _ _ _ _ e) -> exprReadsDigestOnlyAtVar aliases d ixVar e) bs)
                rDigs
         in Just (nElems, locSet)
      ClusterContract {ccOutElems = nOut} | nOut > 1 ->
        Just (nOut, Set.empty)
      _ -> Nothing
    assignW [] _ _ acc = reverse acc
    assignW (cl : rest) defInfo readW acc =
      let rDigs = Set.map resolveA (clusterRawDeps aliases cl)
          wDigs = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
          mPt = clusterPtInfo rDigs cl
          wRaw =
            foldl
              ( \best d -> case Map.lookup d defInfo of
                  Nothing -> best
                  Just (dw, mDefN) ->
                    case (mPt, mDefN) of
                      (Just (curN, locSet), Just defN)
                        | curN == defN && Set.member d locSet -> max best dw
                      _ -> max best (dw + 1)
              )
              0
              (Set.toList rDigs)
          wWaw = foldl (\best d -> maybe best (\(dw, _) -> max best (dw + 1)) (Map.lookup d defInfo)) wRaw (Set.toList wDigs)
          w = foldl (\best d -> maybe best (\rw -> max best (rw + 1)) (Map.lookup d readW)) wWaw (Set.toList wDigs)
          mOutN = fmap fst mPt
          defInfo' = foldl (\m d -> Map.insert d (w, mOutN) m) defInfo (Set.toList wDigs)
          readW' = foldl (\m d -> Map.insertWith max d w m) readW (Set.toList rDigs)
       in assignW rest defInfo' readW' ((w, cl) : acc)

-- | Pack disjoint per-wave extra-scratch offsets starting at @extraBase@,
-- returning @(extraOffsetsByStepIdx, maxWaveExtraBytes)@. Concurrent clusters
-- in the same wave receive disjoint byte ranges so grid lowering never emits
-- false extra-scratch sync barriers between them.
packPerWaveExtraOffsets :: Int -> [(Int, FusedCluster)] -> (IM.IntMap Int, Int)
packPerWaveExtraOffsets extraBase sortedWaved =
  let baseA = align64 extraBase
      step (waveCursors, offMap, peakEx) (stepIdx, (w, cl)) =
        let exB = clusterExtraScratchBytes cl
         in if exB <= 0
              then (waveCursors, offMap, peakEx)
              else
                let cur = IM.findWithDefault 0 w waveCursors
                    exA = align64 exB
                    nxt = cur + exA
                 in (IM.insert w nxt waveCursors, IM.insert stepIdx (baseA + cur) offMap, max peakEx nxt)
      (_, offs, maxWaveEx) = foldl step (IM.empty, IM.empty, 0) (zip [0 :: Int ..] sortedWaved)
   in (offs, maxWaveEx)

-- | Re-pack a 'ClusterPlan' for minimum-barrier wavefront execution while
-- assigning disjoint per-wave 'cpExtraOffsets' so concurrent same-wave clusters
-- never alias in transient extra scratch. Leaves plans with rematerialization
-- (@not (IM.null (cpStepSlots cp))@) untouched.
repackClusterPlanWavefront :: DimEnv -> ClusterPlan -> ClusterPlan
repackClusterPlanWavefront dEnv cp
  | not (IM.null (cpStepSlots cp)) = cp
  | otherwise =
      let aliases = cpAliases cp
          resolveA d =
            case Map.lookup d aliases of
              Just d' | d' /= d -> resolveA d'
              _ -> d
          repackPinnedLoop pinnedDigs lp
            | not (IM.null (cpStepSlots lp)) = lp
            | otherwise =
                let lpAliases = cpAliases lp
                    resolveL d =
                      case Map.lookup d lpAliases of
                        Just d' | d' /= d -> resolveL d'
                        _ -> d
                    pinnedSlots = Map.restrictKeys (cpSlots lp) pinnedDigs
                    ownSlots0 = Map.withoutKeys (cpSlots lp) pinnedDigs
                    pinnedPeak =
                      align64 $
                        foldl (\acc sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)) 0 (Map.elems pinnedSlots)
                    wavedL = assignClusterWaves lpAliases (cpClusters lp)
                    lastUseL =
                      foldl
                        ( \m (w, cl) ->
                            let rDigs = Set.map resolveL (clusterRawDeps lpAliases cl)
                                wDigs = Set.fromList [resolveL d | (d, _, _) <- clusterManifestOutputs cl]
                             in foldl (\m2 d -> Map.insertWith max d w m2) m (Set.toList (Set.union rDigs wDigs))
                        )
                        Map.empty
                        wavedL
                    collectL [] _ acc = reverse acc
                    collectL ((w, cl) : rest) seen acc =
                      let outs = [resolveL d | (d, _, _) <- clusterManifestOutputs cl]
                          (seen', acc') =
                            foldl
                              ( \(sn, rq) d ->
                                  if Set.member d sn
                                    then (sn, rq)
                                    else case Map.lookup d ownSlots0 of
                                      Just sl ->
                                        let endW = Map.findWithDefault w d lastUseL
                                         in (Set.insert d sn, (w, endW, d, bsSizeBytes sl, bsNumElems sl, bsElemBytes sl) : rq)
                                      Nothing -> (sn, rq)
                              )
                              (seen, acc)
                              outs
                       in collectL rest seen' acc'
                    (ownPacked, ownPeak) = packIntervals (collectL wavedL Set.empty [])
                 in if Map.size ownPacked == Map.size ownSlots0
                      then
                        let shiftedOwn = Map.map (\sl -> sl {bsOffsetBytes = bsOffsetBytes sl + pinnedPeak}) ownPacked
                            allSlots' = Map.union pinnedSlots shiftedOwn
                            sortedWavedL = sortOn fst wavedL
                            (exOffsL, maxWaveExL) = packPerWaveExtraOffsets (pinnedPeak + ownPeak) sortedWavedL
                            totSc = align64 (pinnedPeak + ownPeak + maxWaveExL)
                         in lp
                              { cpClusters = map snd sortedWavedL,
                                cpSlots = allSlots',
                                cpExtraOffsets = exOffsL,
                                cpScratchBytes = max totSc (cpScratchBytes lp)
                              }
                      else lp
          updateCl = \case
            cl@(ClusterIterate {citStateShape = st, citDiagShape = diag, citElemBytes = eB, citStepPrePlan = Nothing, citStepLoopPlan = Just lp, citExtraScratchBytes = exB}) ->
              let lp' = repackClusterPlanWavefront dEnv lp
                  stSize = sixEvalSize dEnv st
                  diagSize = sixEvalSize dEnv diag
                  bufBytes = align64 (max 1 (stSize + diagSize) * eB)
                  exB' = max exB (align64 (2 * bufBytes + 64 + cpScratchBytes lp'))
               in cl {citStepLoopPlan = Just lp', citExtraScratchBytes = exB'}
            cl@(ClusterIterate {citStateShape = st, citDiagShape = diag, citElemBytes = eB, citStepPrePlan = Just preP, citStepLoopPlan = Just lp, citExtraScratchBytes = exB}) ->
              let pinnedDigs = Set.intersection (Map.keysSet (cpSlots preP)) (Map.keysSet (cpSlots lp))
                  lp' = repackPinnedLoop pinnedDigs lp
                  stSize = sixEvalSize dEnv st
                  diagSize = sixEvalSize dEnv diag
                  bufBytes = align64 (max 1 (stSize + diagSize) * eB)
                  stepSc = max (cpScratchBytes preP) (cpScratchBytes lp')
                  exB' = max exB (align64 (2 * bufBytes + 64 + stepSc))
               in cl {citStepLoopPlan = Just lp', citExtraScratchBytes = exB'}
            other -> other
          cls' = map updateCl (cpClusters cp)
          waved = assignClusterWaves aliases cls'
          lastUseW =
            foldl
              ( \m (w, cl) ->
                  let rDigs = Set.map resolveA (clusterRawDeps aliases cl)
                      wDigs = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
                   in foldl (\m2 d -> Map.insertWith max d w m2) m (Set.toList (Set.union rDigs wDigs))
              )
              Map.empty
              waved
          collectReqs [] _ acc = reverse acc
          collectReqs ((w, cl) : rest) seen acc =
            let outs = [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
                (seen', acc') =
                  foldl
                    ( \(sn, rq) d ->
                        if Set.member d sn
                          then (sn, rq)
                          else case Map.lookup d (cpSlots cp) of
                            Just sl ->
                              let endW = Map.findWithDefault w d lastUseW
                               in (Set.insert d sn, (w, endW, d, bsSizeBytes sl, bsNumElems sl, bsElemBytes sl) : rq)
                            Nothing -> (sn, rq)
                    )
                    (seen, acc)
                    outs
             in collectReqs rest seen' acc'
          reqs = collectReqs waved Set.empty []
          (slotMap, interPeak) = packIntervals reqs
          sortedWaved = sortOn fst waved
          (finalClusters, finalSlots, finalInterPeak, finalExtraOffs, finalExtraPeak) =
            if Map.size slotMap == Map.size (cpSlots cp)
              then
                let (exOffs, maxWaveEx) = packPerWaveExtraOffsets interPeak sortedWaved
                 in (map snd sortedWaved, slotMap, interPeak, exOffs, maxWaveEx)
              else
                let ip = foldl (\acc sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)) 0 (Map.elems (cpSlots cp))
                    maxEx = foldl max 0 (map clusterExtraScratchBytes cls')
                 in (cls', cpSlots cp, ip, cpExtraOffsets cp, maxEx)
          totalScratch = align64 (finalInterPeak + finalExtraPeak)
       in cp
            { cpClusters = finalClusters,
              cpSlots = finalSlots,
              cpExtraOffsets = finalExtraOffs,
              cpScratchBytes = max totalScratch (cpScratchBytes cp),
              cpIsWavePacked = True
            }
