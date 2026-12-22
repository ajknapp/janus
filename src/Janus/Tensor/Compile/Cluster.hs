{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Unified multi-output Cluster IR produced by the Phase-1 HiGHS MILP and
-- algebraic partition materializer ("Janus.Tensor.Compile.FusionAlgebra"), and
-- lowered polymorphically by both "Janus.Tensor.Lower.CPU" and
-- "Janus.Tensor.Lower.CUDA".
--
-- Static guarantees enforced here:
--
-- 1. All cluster-local index, scalar, and row-local MTab variables are
--    Foil-scoped ('Name IxR l', 'Name ScR l', 'Name MTabR l') under an
--    existential cluster scope @(DExt VoidS l)@.
-- 2. Every expression-bearing cluster carries a Kiselyov 'CSEd ()' proof
--    produced only by "Janus.Tensor.Compile.CSE", making un-CSE'd fused
--    clusters unrepresentable.
-- 3. All digest alias resolution uses provably acyclic, path-compressed
--    'DigestAliases' ('AliasTable Digest').
module Janus.Tensor.Compile.Cluster
  ( -- * Foil-Scoped Cluster Bindings & Sub-Ops
    SomeClusterBinding (..),
    SparsePatchMode (..),
    SomeSparsePatch (..),
    SomeSeqScanOp (..),
    SeqScanStep (..),
    SomeScatterOp (..),
    SomeLeafPrologue (..),
    SomeKernelArgPrologue (..),
    SomeSTInit (..),
    RowLocalBufSpec (..),
    RowLocalStep (..),

    -- * Executable Fused Clusters & CSE-Enforcing Smart Constructors
    FusedCluster (..),
    mkLeafPrologue,
    mkKernelArgPrologue,
    mkSTInit,
    mkClusterFor,
    mkClusterForWithSparse,
    mkClusterRowLocal,
    mkClusterScanSeq,
    mkClusterAssocScan,
    mkClusterScatter,
    mkClusterContractWithSparse,
    mkClusterRunAccum,
    mkClusterRunST,
    mkClusterRunSTMulti,
    mkClusterKernelPrim,
    mkClusterIterate,
    clusterId,
    setClusterId,
    clusterManifestOutputs,
    clusterExtraScratchBytes,
    clusterDeps,
    clusterRawDeps,
    clusterInputNames,
    clusterIsPureForRemat,
    clusterIsEffectful,
    clusterApproxWork,
    clusterExecPlan,
    planNeedsParallelGrid,

    -- * Complete Scheduled Cluster Plan & Verification
    ILPStats (..),
    emptyILPStats,
    ClusterPlan (..),
    verifyClusterPlanTopo,

    -- * Galois Disjoint-Slice DPS, Pruning, CSE & Wavefront Packing
    matchRootDisjointSlices,
    pruneDeadClusterManifests,
    cseClusterForBindings,
    adjustClusterSTExtraScratch,
    splitClusterPlanInvariant,
    assignClusterWaves,
    assignClusterWavesWith,
    repackClusterPlanWavefront,
  )
where

import qualified Data.ByteString as BS
import Data.Functor.Identity (runIdentity)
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
import Janus.Tensor.Compile.CSE
  ( CSEd,
    cseCombine,
    cseRawExprShallowW,
    cseWitness,
    unCSEd,
  )
import Janus.Tensor.Compile.DagWalk
  ( DagFoldAlg (..),
    DagRec,
    DisjointSlice (..),
    ExprSummary (..),
    analyzeExprSummary,
    matchRootDisjointSlicesGalois,
    maxBinderIdExpr,
    recExpr,
    recIx,
    runMemoDagExpr,
    runMemoDagIx,
  )
import Janus.Tensor.Compile.Layout (TensorLayout, layoutIsRowMajor)
import Janus.Tensor.Compile.Liveness (lookupDigestLayout)
import Janus.Tensor.Compile.LoopSchedule
  ( ClusterExecPlan (..),
    ClusterSchedule,
    PartKind (..),
    ThreadMap (..),
    canChainExecPlans,
    defaultClusterExecPlan,
  )
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    STMTabPlan (..),
    align64,
    analyzeSTMTabPlan,
    collectNodeInputNames,
    exprReadsDigestOnlyAtVar,
    packIntervals,
    slotsPeakBytes,
    stMultiDirectOutMap,
    stStmtsExtraBytesWithSkip,
  )
import Janus.Tensor.Compile.SparseIndex
  ( SomeInvScalar (..),
    SparsePatchSpec (..),
    exprMentionsIx,
    extractSparseTerms,
    mkZeroExpr,
  )
import Janus.Tensor.Compile.Verified
  ( CanonDigest,
    DigestAliases,
    StepIdx (..),
    TopoClusters,
    TopoError,
    remapStepIdx,
    resolveCanonDigest,
    resolveDigestKey,
    verifyTopoClusters,
  )
import Janus.Tensor.Contract.Hypergraph (BinaryStepMeta (..), ContractionTree (..))
import Janus.Tensor.Custom (KernelPrimSpec (..), PrimPurity (..))
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    S (..),
    Scope,
    VarRole (..),
    binderExt,
    binderId,
    dExtFromVoid,
    dExtRefl,
    dExtTrans,
    emptyScope,
    nameId,
    sinkScope,
    unsafeAdvanceScope,
    unsafeFreshBinderIn,
    withDistinctExt,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest (..),
    HExprArgs (..),
    HNodeArgs (..),
    KernelCall (..),
    MonoidSpec,
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    hNodeArgsLen,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    mkAnnotateExpr,
    mkBinOp,
    mkCast,
    mkCmp,
    mkIf,
    mkImagPart,
    mkIndex,
    mkLet,
    mkLit,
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
    sinkExpr,
  )
import Janus.Tensor.Index (DimEnv, IxKind (..), IxMorph (..), SIx (..), isOrdinalIdentityIso, sixEvalSize)

--------------------------------------------------------------------------------
-- 1. Foil-Scoped Cluster Bindings & Sub-Ops
--------------------------------------------------------------------------------

-- | A single scalar computation evaluated inside a fused loop body in scope @l@.
data SomeClusterBinding (l :: S) where
  SomeClusterBinding ::
    (TensorScalar a) =>
    { cbDigest :: !Digest,
      cbScalarVar :: !(Name ScR l),
      cbManifest :: !Bool,
      cbNumElems :: !Int,
      cbElemBytes :: !Int,
      cbExpr :: !(RawExpr l a)
    } ->
    SomeClusterBinding l

-- | Update mode for a 'SomeSparsePatch' attached to 'ClusterFor' or 'ClusterContract'.
data SparsePatchMode
  = -- | Overwrite target element (used when dense base is identically zero
    --   and this is the first patch writing to 'spTargetDigest').
    PatchAssign
  | -- | Read-modify-write additive update into target element (used when the
    --   dense base is non-zero or a prior patch already wrote 'spTargetDigest').
    PatchAddAssign
  deriving stock (Eq, Ord, Show)

-- | A provably injective, lower-dimensional sparse update executed immediately
-- after the dense loop of a 'ClusterFor' or 'ClusterContract'.
--
-- Lives in its own closed Foil scope @(DExt VoidS lP)@ extending 'VoidS' with
-- ONLY 'spParamVar' (zero dangling references to dense-loop variables), and
-- carries a Kiselyov 'CSEd ()' proof.
data SomeSparsePatch where
  SomeSparsePatch ::
    (TensorScalar a, DExt VoidS lP) =>
    { spTargetDigest :: !Digest,
      spTargetShape :: !(SIx dst),
      spParamShape :: !(SIx p),
      spParamElems :: !Int,
      spParamVar :: !(Name IxR lP),
      spTargetIx :: !(RawIx lP dst),
      spGuard :: !(Maybe (RawExpr lP Bool)),
      spMode :: !SparsePatchMode,
      spValExpr :: !(RawExpr lP a),
      spCSE :: !(CSEd ())
    } ->
    SomeSparsePatch

-- | A single sequential scan step inside 'ClusterScanSeq' in scope @l@.
data SomeSeqScanOp (l :: S) where
  SomeSeqScan ::
    (TensorScalar a) =>
    { ssDigest :: !Digest,
      ssScalarVar :: !(Name ScR l),
      ssManifest :: !Bool,
      ssNumElems :: !Int,
      ssElemBytes :: !Int,
      ssInitExpr :: !(RawExpr l a),
      ssInputExpr :: !(RawExpr l a),
      ssCarryVar :: !(Name ScR l),
      ssElemVar :: !(Name ScR l),
      ssStepExpr :: !(RawExpr l a)
    } ->
    SomeSeqScanOp l
  SomeSeqAssocScan ::
    (TensorScalar a) =>
    { sasDigest :: !Digest,
      sasScalarVar :: !(Name ScR l),
      sasManifest :: !Bool,
      sasNumElems :: !Int,
      sasElemBytes :: !Int,
      sasMonoid :: !(MonoidSpec a),
      sasInputExpr :: !(RawExpr l a)
    } ->
    SomeSeqScanOp l

-- | A single topologically ordered step inside 'ClusterScanSeq'.
data SeqScanStep (l :: S)
  = SeqStepBind !(SomeClusterBinding l)
  | SeqStepScan !(SomeSeqScanOp l)

-- | A single atomic commutative-monoid scatter inside 'ClusterScatter'.
data SomeScatterOp (l :: S) where
  SomeScatterOp ::
    (TensorScalar a) =>
    { scDigest :: !Digest,
      scCommMonoid :: !(MonoidSpec a),
      scDstShape :: !(SIx i),
      scDstElems :: !Int,
      scElemBytes :: !Int,
      scDstIx :: !(RawIx l i),
      scValExpr :: !(RawExpr l a)
    } ->
    SomeScatterOp l

-- | An inlined pointwise\/reindex expression fused into a contraction leaf operand.
data SomeLeafPrologue (a :: K.Type) where
  SomeLeafPrologue ::
    (DExt VoidS l) =>
    { lpShape :: !(SIx j),
      lpIxVar :: !(Name IxR l),
      lpExpr :: !(RawExpr l a),
      lpCSE :: !(CSEd ())
    } ->
    SomeLeafPrologue a

-- | An inlined pointwise\/reindex expression fused directly into a copy-in
-- 'ClusterKernelPrim' input argument.
data SomeKernelArgPrologue where
  SomeKernelArgPrologue ::
    (TensorScalar a, DExt VoidS l) =>
    { kapShape :: !(SIx j),
      kapIxVar :: !(Name IxR l),
      kapExpr :: !(RawExpr l a),
      kapTargetOutIdx :: !Int,
      kapCSE :: !(CSEd ())
    } ->
    SomeKernelArgPrologue

-- | An inlined producer expression fused directly into an 'STNewMTab' copy loop.
data SomeSTInit where
  SomeSTInit ::
    (TensorScalar a, DExt VoidS l) =>
    { stiShape :: !(SIx i),
      stiIxVar :: !(Name IxR l),
      stiExpr :: !(RawExpr l a),
      stiCSE :: !(CSEd ())
    } ->
    SomeSTInit

-- | Typed descriptor for one row-local L1\/@__shared__@ buffer allocated inside
-- a 'ClusterRowLocal'.
data RowLocalBufSpec (l :: S) where
  RowLocalBufSpec ::
    (TensorScalar a) =>
    { rlbProxy :: !(Proxy a),
      rlbTabId :: !(Name MTabR l),
      rlbByteOff :: !Int
    } ->
    RowLocalBufSpec l

-- | One fused stage inside a 'ClusterRowLocal' executed across @c in [0, innerDim)@
-- for a single outer row @r@.
data RowLocalStep (l :: S) = RowLocalStep
  { rlsIxVar :: !(Name IxR l),
    rlsBindings :: ![SomeClusterBinding l],
    rlsNeedsSyncBefore :: !Bool
  }

--------------------------------------------------------------------------------
-- 2. Executable Fused Clusters (Foil-Scoped & Statically CSE-Witnessed)
--------------------------------------------------------------------------------

data FusedCluster where
  ClusterFor ::
    (DExt VoidS l) =>
    { cfId :: !Int,
      cfShape :: !(SIx i),
      cfNumElems :: !Int,
      cfIxVar :: !(Name IxR l),
      cfBindings :: ![SomeClusterBinding l],
      cfSparsePatches :: ![SomeSparsePatch],
      cfCSE :: !(CSEd ())
    } ->
    FusedCluster
  ClusterRowLocal ::
    (DExt VoidS l) =>
    { crlId :: !Int,
      crlOuterShape :: !(SIx outer),
      crlInnerShape :: !(SIx inner),
      crlOuterDim :: !Int,
      crlInnerDim :: !Int,
      crlColVar :: !(Name IxR l),
      crlLocalBufs :: !(Map.Map Digest (RowLocalBufSpec l)),
      crlPeakRowBytes :: !Int,
      crlGlobalOuts :: !(Map.Map Digest (Int, Int)),
      crlSteps :: ![RowLocalStep l],
      crlCSE :: !(CSEd ())
    } ->
    FusedCluster
  ClusterScanSeq ::
    (DExt VoidS l) =>
    { cssId :: !Int,
      cssShape :: !(SIx i),
      cssNumElems :: !Int,
      cssIxVar :: !(Name IxR l),
      cssSteps :: ![SeqScanStep l],
      cssCSE :: !(CSEd ())
    } ->
    FusedCluster
  ClusterAssocScan ::
    (TensorScalar a, DExt VoidS l) =>
    { casId :: !Int,
      casMonoid :: !(MonoidSpec a),
      casShape :: !(SIx i),
      casNumElems :: !Int,
      casIxVar :: !(Name IxR l),
      casPreBindings :: ![SomeClusterBinding l],
      casInputExpr :: !(RawExpr l a),
      casDigest :: !Digest,
      casScalarVar :: !(Name ScR l),
      casManifest :: !Bool,
      casElemBytes :: !Int,
      casPostBindings :: ![SomeClusterBinding l],
      casPostUnpack :: !(Maybe (Int, Name IxR l, [SomeClusterBinding l])),
      casExtraScratchBytes :: !Int,
      casCSE :: !(CSEd ())
    } ->
    FusedCluster
  ClusterScatter ::
    (DExt VoidS l) =>
    { cscId :: !Int,
      cscSrcShape :: !(SIx j),
      cscSrcElems :: !Int,
      cscSrcVar :: !(Name IxR l),
      cscPreBindings :: ![SomeClusterBinding l],
      cscScatters :: ![SomeScatterOp l],
      cscCSE :: !(CSEd ())
    } ->
    FusedCluster
  ClusterContract ::
    (TensorScalar a, DExt VoidS l) =>
    { ccId :: !Int,
      ccDigest :: !Digest,
      ccScalarVar :: !(Name ScR l),
      ccManifest :: !Bool,
      ccSemiring :: !(SomeSemiring a),
      ccSpec :: !(ContractSpec VoidS i a),
      ccTree :: !ContractionTree,
      ccOutElems :: !Int,
      ccElemBytes :: !Int,
      ccIxVar :: !(Name IxR l),
      ccLeafPrologues :: !(IM.IntMap (SomeLeafPrologue a)),
      ccPostBindings :: ![SomeClusterBinding l],
      ccExtraScratchBytes :: !Int,
      ccSparsePatches :: ![SomeSparsePatch],
      ccCSE :: !(CSEd ())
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
      craProgram :: !(AccumProgram VoidS i a)
    } ->
    FusedCluster
  ClusterRunST ::
    (TensorScalar a, DExt VoidS l) =>
    { crstId :: !Int,
      crstElemProxy :: !(Proxy a),
      crstDigest :: !Digest,
      crstScalarVar :: !(Name ScR l),
      crstManifest :: !Bool,
      crstShape :: !(SIx i),
      crstNumElems :: !Int,
      crstElemBytes :: !Int,
      crstProgram :: !(STProgram VoidS (Name MTabR)),
      crstInlinedInits :: !(IM.IntMap SomeSTInit),
      crstIxVar :: !(Name IxR l),
      crstPostBindings :: ![SomeClusterBinding l],
      crstExtraScratchBytes :: !Int,
      crstCSE :: !(CSEd ())
    } ->
    FusedCluster
  ClusterRunSTMulti ::
    { crsmId :: !Int,
      crsmCallDigest :: !Digest,
      crsmCall :: !(STMultiCall VoidS outs),
      crsmOutputs :: ![(Digest, Int, Int)],
      crsmInlinedInits :: !(IM.IntMap SomeSTInit),
      crsmExtraScratchBytes :: !Int
    } ->
    FusedCluster
  ClusterKernelPrim ::
    { ckpId :: !Int,
      ckpCallDigest :: !Digest,
      ckpCall :: !(KernelCall VoidS inSpecs outSpecs),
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
      citCtxNodes :: !(HNodeArgs VoidS ctxSpecs),
      citStateShape :: !(SIx st),
      citDiagShape :: !(SIx diag),
      citInitNode :: !(RawNode VoidS st a),
      citStepBody :: !(RawNode VoidS (IxSum st diag) a),
      citNumElems :: !Int,
      citElemBytes :: !Int,
      citStepPrePlan :: !(Maybe ClusterPlan),
      citStepLoopPlan :: !(Maybe ClusterPlan),
      citExtraScratchBytes :: !Int
    } ->
    FusedCluster

--------------------------------------------------------------------------------
-- 3. CSE-Enforcing Smart Constructors (Closes All 7 Post-Inlining CSE Holes!)
--------------------------------------------------------------------------------

baseCSEProof :: CSEd ()
baseCSEProof = cseWitness (cseRawExprShallowW emptyScope (mkLit (0 :: Int64)))

cseAndWitness :: (Distinct l, TensorScalar a) => Scope l -> RawExpr l a -> (RawExpr l a, CSEd ())
cseAndWitness sc e =
  let w = cseRawExprShallowW sc e
   in (unCSEd w, cseWitness w)

cseBindingShallow :: (Distinct l) => Scope l -> SomeClusterBinding l -> (SomeClusterBinding l, CSEd ())
cseBindingShallow sc (SomeClusterBinding d sv isM nEl eB expr) =
  let (e', w) = cseAndWitness sc expr
   in (SomeClusterBinding d sv isM nEl eB e', w)

cseBindingsListShallow :: (Distinct l) => Scope l -> [SomeClusterBinding l] -> ([SomeClusterBinding l], CSEd ())
cseBindingsListShallow sc bs =
  let pairs = map (cseBindingShallow sc) bs
      w = foldl' (\acc (_, wi) -> cseWitness (cseCombine acc wi)) baseCSEProof pairs
   in (map fst pairs, w)

mkSparsePatch ::
  (TensorScalar a, Distinct lP, DExt VoidS lP) =>
  Scope lP ->
  Digest ->
  SIx dst ->
  SIx p ->
  Int ->
  Name IxR lP ->
  RawIx lP dst ->
  Maybe (RawExpr lP Bool) ->
  SparsePatchMode ->
  RawExpr lP a ->
  SomeSparsePatch
mkSparsePatch sc dig dstSh pSh pElems pVar tIx mGuard mode valE =
  let (valE', wVal) = cseAndWitness sc valE
      (mGuard', wAll) = case mGuard of
        Nothing -> (Nothing, wVal)
        Just g ->
          let (g', wG) = cseAndWitness sc g
           in (Just g', cseWitness (cseCombine wVal wG))
   in SomeSparsePatch dig dstSh pSh pElems pVar tIx mGuard' mode valE' wAll

-- | Extract provably injective lower-dimensional sparse patches from leaf
-- manifest bindings of a 'ClusterFor' or 'ClusterContract'.
extractBindingsSparsePatches ::
  forall l dst.
  (Distinct l, DExt VoidS l) =>
  DimEnv ->
  SIx dst ->
  Name IxR l ->
  [SomeClusterBinding l] ->
  ([SomeClusterBinding l], [SomeSparsePatch])
extractBindingsSparsePatches dEnv sh ixVar bs0 =
  let usedAfter = suffixFreeSc bs0
      (_, bsRev, patchesRev) = foldl' step (IM.empty, [], []) (zip bs0 usedAfter)
      patches = reverse patchesRev
      bs1 = reverse bsRev
      bsFin =
        if null patches
          then bs1
          else pruneDeadBindings bs1
   in (bsFin, patches)
  where
    suffixFreeSc :: [SomeClusterBinding l] -> [IS.IntSet]
    suffixFreeSc [] = []
    suffixFreeSc [_] = [IS.empty]
    suffixFreeSc (_ : rest) =
      let tl = suffixFreeSc rest
          hd = case (rest, tl) of
            (SomeClusterBinding _ _ _ _ _ ex : _, nextS : _) ->
              IS.union nextS (esFreeSc (analyzeExprSummary Map.empty ex))
            _ -> IS.empty
       in hd : tl

    isZeroExpr :: forall m a. (TensorScalar a) => RawExpr m a -> Bool
    isZeroExpr e =
      case mkZeroExpr @m @a of
        Just z -> rawExprDigest e == rawExprDigest z
        Nothing -> False

    -- Foil-safe invariant scalar substitution without @unsafeCoerce@:
    -- tracks @(DExt l s)@ under every binder so @sinkExpr rhs@ is statically
    -- type-checked, and forbids 'EReadMTab' (patches run outside any MTab scope).
    resolveInvExpr ::
      forall b.
      (TensorScalar b) =>
      IM.IntMap (SomeInvScalar l) ->
      IS.IntSet ->
      RawExpr l b ->
      Maybe (RawExpr l b)
    resolveInvExpr invMap bound0 = case dExtRefl @l of Ext -> goE bound0
      where
        goE :: forall s c. (DExt l s, TensorScalar c) => IS.IntSet -> RawExpr s c -> Maybe (RawExpr s c)
        goE boundSc = \case
          e@(ELit {}) -> Just e
          e@(EShapeSize {}) -> Just e
          e@(EScalarVar _ v _)
            | IS.member (nameId v) boundSc -> Just e
            | otherwise ->
                case IM.lookup (nameId v) invMap of
                  Just (SomeInvScalar (rhs :: RawExpr l r))
                    | Just Refl <- eqT @c @r -> Just (sinkExpr rhs)
                  _ -> Nothing
          EOrd _ ix -> mkOrd <$> goIx boundSc ix
          EUnOp _ op x -> mkUnOp op <$> goE boundSc x
          EBinOp _ op x y -> mkBinOp op <$> goE boundSc x <*> goE boundSc y
          ECmp _ op x y -> mkCmp op <$> goE boundSc x <*> goE boundSc y
          ESelect _ c t f -> mkSelect <$> goE boundSc c <*> goE boundSc t <*> goE boundSc f
          EIf _ c t f -> mkIf <$> goE boundSc c <*> goE boundSc t <*> goE boundSc f
          ELet _ b rhs body -> do
            rhs' <- goE boundSc rhs
            body' <- case dExtTrans (Ext @l @s) (binderExt b) of
              Ext -> goE (IS.insert (binderId b) boundSc) body
            Just (mkLet b rhs' body')
          ECast _ x -> mkCast <$> goE boundSc x
          ERealPart _ x -> mkRealPart <$> goE boundSc x
          EImagPart _ x -> mkImagPart <$> goE boundSc x
          EMkComplex _ r i -> mkMkComplex <$> goE boundSc r <*> goE boundSc i
          EIndex _ n ix -> mkIndex n <$> goIx boundSc ix
          EReduce _ m s b body ->
            case dExtTrans (Ext @l @s) (binderExt b) of
              Ext -> mkReduce m s b <$> goE boundSc body
          EScalarPrim _ sp args -> mkScalarPrim sp <$> goH boundSc args
          EAnnotate _ at x -> mkAnnotateExpr at <$> goE boundSc x
          EReadSTRef {} -> Nothing
          EReadMTab {} -> Nothing
          ERunSTScalar {} -> Nothing
          EGuardedAffine {} -> Nothing

        goH :: forall s ts. (DExt l s) => IS.IntSet -> HExprArgs s ts -> Maybe (HExprArgs s ts)
        goH _ HANil = Just HANil
        goH boundSc (HACons e rest) = HACons <$> goE boundSc e <*> goH boundSc rest

        goIx :: forall s k. (DExt l s) => IS.IntSet -> RawIx s k -> Maybe (RawIx s k)
        goIx boundSc = \case
          RIxPair a b -> RIxPair <$> goIx boundSc a <*> goIx boundSc b
          RIxFst p -> RIxFst <$> goIx boundSc p
          RIxSnd p -> RIxSnd <$> goIx boundSc p
          RIxInL s a -> RIxInL s <$> goIx boundSc a
          RIxInR s b -> RIxInR s <$> goIx boundSc b
          RIxTag p a -> RIxTag p <$> goIx boundSc a
          RIxUntag a -> RIxUntag <$> goIx boundSc a
          RIxApplyIso iso a -> RIxApplyIso iso <$> goIx boundSc a
          RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx boundSc a
          RIxFromOrd s e -> RIxFromOrd s <$> goE boundSc e
          other -> Just other

    buildPatch ::
      forall a.
      (TensorScalar a) =>
      Digest ->
      Bool ->
      (Int, SparsePatchSpec dst a) ->
      SomeSparsePatch
    buildPatch dig baseIsZero (idx, SparsePatchSpec {spsParamShape = pSh, spsParamElems = pEl, spsParamVar = (pVar :: Name IxR lP), spsTargetIx = tIx, spsGuard = mG, spsValExpr = vE}) =
      let mode = if baseIsZero && idx == 0 then PatchAssign else PatchAddAssign
          maxUsed = max (nameId pVar) (max (maxBinderIdExpr (mkOrd tIx)) (max (maxBinderIdExpr vE) (maybe 0 maxBinderIdExpr mG)))
          scP = unsafeAdvanceScope (sinkScope emptyScope :: Scope lP) (maxUsed + 1)
       in withDistinctExt (dExtFromVoid @lP) $
            mkSparsePatch scP dig sh pSh pEl pVar tIx mG mode vE

    step ::
      (IM.IntMap (SomeInvScalar l), [SomeClusterBinding l], [SomeSparsePatch]) ->
      (SomeClusterBinding l, IS.IntSet) ->
      (IM.IntMap (SomeInvScalar l), [SomeClusterBinding l], [SomeSparsePatch])
    step (invMap, bsAcc, psAcc) (b@(SomeClusterBinding dig sv isMan nEl eb ex), usedLater) =
      let invMap' =
            if not (exprMentionsIx (nameId ixVar) ex)
              then case resolveInvExpr invMap IS.empty ex of
                Just exRes -> IM.insert (nameId sv) (SomeInvScalar exRes) invMap
                Nothing -> invMap
              else invMap
       in if isMan && not (IS.member (nameId sv) usedLater)
            then
              let (baseEx, specs) = extractSparseTerms dEnv sh ixVar invMap ex
               in if null specs
                    then (invMap', b : bsAcc, psAcc)
                    else
                      let baseIsZero = isZeroExpr baseEx
                          newPs = map (buildPatch dig baseIsZero) (zip [0 :: Int ..] specs)
                          b' = SomeClusterBinding dig sv isMan nEl eb baseEx
                       in (invMap', b' : bsAcc, reverse newPs <> psAcc)
            else (invMap', b : bsAcc, psAcc)

mkLeafPrologue ::
  (TensorScalar a, Distinct l, DExt VoidS l) =>
  Scope l ->
  SIx j ->
  Name IxR l ->
  RawExpr l a ->
  SomeLeafPrologue a
mkLeafPrologue sc sh ixV expr =
  let (e', w) = cseAndWitness sc expr
   in SomeLeafPrologue sh ixV e' w

mkKernelArgPrologue ::
  (TensorScalar a, Distinct l, DExt VoidS l) =>
  Scope l ->
  SIx j ->
  Name IxR l ->
  RawExpr l a ->
  Int ->
  SomeKernelArgPrologue
mkKernelArgPrologue sc sh ixV expr targetOut =
  let (e', w) = cseAndWitness sc expr
   in SomeKernelArgPrologue sh ixV e' targetOut w

mkSTInit ::
  (TensorScalar a, Distinct l, DExt VoidS l) =>
  Scope l ->
  SIx i ->
  Name IxR l ->
  RawExpr l a ->
  SomeSTInit
mkSTInit sc sh ixV expr =
  let (e', w) = cseAndWitness sc expr
   in SomeSTInit sh ixV e' w

mkClusterFor ::
  (Distinct l, DExt VoidS l) =>
  Scope l ->
  Int ->
  SIx i ->
  Int ->
  Name IxR l ->
  [SomeClusterBinding l] ->
  FusedCluster
mkClusterFor sc cid sh nEl ixV bs0 =
  let (bs', w) = cseBindingsScoped sc nEl bs0
   in ClusterFor cid sh nEl ixV bs' [] w

-- | Construct a 'ClusterFor' while extracting any provably injective
-- lower-dimensional Kronecker / Levi-Civita sparse additive terms into
-- 'cfSparsePatches' so the dense loop stays branch-free and SIMD-vectorizable.
mkClusterForWithSparse ::
  (Distinct l, DExt VoidS l) =>
  DimEnv ->
  Scope l ->
  Int ->
  SIx i ->
  Int ->
  Name IxR l ->
  [SomeClusterBinding l] ->
  FusedCluster
mkClusterForWithSparse dEnv sc cid sh nEl ixV bs0 =
  let (bs1, patches) = extractBindingsSparsePatches dEnv sh ixV bs0
      (bs', w) = cseBindingsScoped sc nEl bs1
   in ClusterFor cid sh nEl ixV bs' patches w

mkClusterRowLocal ::
  (Distinct l, DExt VoidS l) =>
  Scope l ->
  Int ->
  SIx outer ->
  SIx inner ->
  Int ->
  Int ->
  Name IxR l ->
  Map.Map Digest (RowLocalBufSpec l) ->
  Int ->
  Map.Map Digest (Int, Int) ->
  [RowLocalStep l] ->
  FusedCluster
mkClusterRowLocal sc cid oSh iSh oDim iDim colV bufs peakB gOuts steps0 =
  let goStep (RowLocalStep ixV bs syncB) =
        let (bs', w) = cseBindingsScoped sc (oDim * iDim) bs
         in (RowLocalStep ixV bs' syncB, w)
      res = map goStep steps0
      wAll = foldl' (\acc (_, wi) -> cseWitness (cseCombine acc wi)) baseCSEProof res
   in ClusterRowLocal cid oSh iSh oDim iDim colV bufs peakB gOuts (map fst res) wAll

mkClusterScanSeq ::
  (Distinct l, DExt VoidS l) =>
  Scope l ->
  Int ->
  SIx i ->
  Int ->
  Name IxR l ->
  [SeqScanStep l] ->
  FusedCluster
mkClusterScanSeq sc cid sh nEl ixV steps0 =
  let goStep = \case
        SeqStepBind b ->
          let (b', w) = cseBindingShallow sc b
           in (SeqStepBind b', w)
        SeqStepScan (SomeSeqScan d sv m n eb initE inpE cv xv stE) ->
          let (i', w1) = cseAndWitness sc initE
              (x', w2) = cseAndWitness sc inpE
              (s', w3) = cseAndWitness sc stE
              w = cseWitness (cseCombine w1 (cseCombine w2 w3))
           in (SeqStepScan (SomeSeqScan d sv m n eb i' x' cv xv s'), w)
        SeqStepScan (SomeSeqAssocScan d sv m n eb mon inpE) ->
          let (x', w) = cseAndWitness sc inpE
           in (SeqStepScan (SomeSeqAssocScan d sv m n eb mon x'), w)
      res = map goStep steps0
      wAll = foldl' (\acc (_, wi) -> cseWitness (cseCombine acc wi)) baseCSEProof res
   in ClusterScanSeq cid sh nEl ixV (map fst res) wAll

mkClusterAssocScan ::
  (TensorScalar a, Distinct l, DExt VoidS l) =>
  Scope l ->
  Int ->
  MonoidSpec a ->
  SIx i ->
  Int ->
  Name IxR l ->
  [SomeClusterBinding l] ->
  RawExpr l a ->
  Digest ->
  Name ScR l ->
  Bool ->
  Int ->
  [SomeClusterBinding l] ->
  Maybe (Int, Name IxR l, [SomeClusterBinding l]) ->
  Int ->
  FusedCluster
mkClusterAssocScan sc cid mon sh nEl ixV pre0 inp0 dig sv man eB post0 mUnp0 exB =
  let (pre', w1) = cseBindingsListShallow sc pre0
      (inp', w2) = cseAndWitness sc inp0
      (post', w3) = cseBindingsListShallow sc post0
      (mUnp', w4) = case mUnp0 of
        Nothing -> (Nothing, baseCSEProof)
        Just (k, uIx, ubs) ->
          let (ubs', wu) = cseBindingsListShallow sc ubs
           in (Just (k, uIx, ubs'), wu)
      wAll = cseWitness (cseCombine (cseCombine w1 w2) (cseCombine w3 w4))
   in ClusterAssocScan cid mon sh nEl ixV pre' inp' dig sv man eB post' mUnp' exB wAll

mkClusterScatter ::
  (Distinct l, DExt VoidS l) =>
  Scope l ->
  Int ->
  SIx j ->
  Int ->
  Name IxR l ->
  [SomeClusterBinding l] ->
  [SomeScatterOp l] ->
  FusedCluster
mkClusterScatter sc cid sh nEl srcV pre0 scs0 =
  let (pre', w1) = cseBindingsListShallow sc pre0
      goSc (SomeScatterOp d cm dSh dEl eb ix valE) =
        let (valE', w) = cseAndWitness sc valE
         in (SomeScatterOp d cm dSh dEl eb ix valE', w)
      res = map goSc scs0
      wAll = foldl' (\acc (_, wi) -> cseWitness (cseCombine acc wi)) w1 res
   in ClusterScatter cid sh nEl srcV pre' (map fst res) wAll

-- | Construct a 'ClusterContract' while extracting sparse Kronecker / Levi-Civita
-- updates from post-bindings into 'ccSparsePatches'. When stripping sparse
-- patches turns the sole post-binding into an identity reference to the
-- contraction result (and the un-patched contraction itself is not manifest),
-- collapses the post-binding completely so GEMM writes directly to the output
-- buffer with zero epilogue loop and zero extra scratch.
mkClusterContractWithSparse ::
  forall a i l.
  (TensorScalar a, Distinct l, DExt VoidS l) =>
  DimEnv ->
  Scope l ->
  Int ->
  Digest ->
  Name ScR l ->
  Bool ->
  SomeSemiring a ->
  ContractSpec VoidS i a ->
  ContractionTree ->
  Int ->
  Int ->
  Name IxR l ->
  IM.IntMap (SomeLeafPrologue a) ->
  [SomeClusterBinding l] ->
  Int ->
  FusedCluster
mkClusterContractWithSparse dEnv sc cid dig sv man sr spec tr outEl eB ixV prols post0 exB =
  let (post1, patches) = extractBindingsSparsePatches dEnv (csOutShape spec) ixV post0
      (digFin, manFin, postFin) =
        case (man, post1) of
          (False, [SomeClusterBinding dOut _ True _ _ (EScalarVar _ v _ :: RawExpr l b)])
            | nameId v == nameId sv,
              Just Refl <- eqT @a @b ->
                (dOut, True, [])
          _ -> (dig, man, post1)
      (post', w) = cseBindingsListShallow sc postFin
   in ClusterContract cid digFin sv manFin sr spec tr outEl eB ixV prols post' exB patches w

mkClusterRunAccum ::
  (TensorScalar a) =>
  Int ->
  Digest ->
  MonoidSpec a ->
  SIx i ->
  Int ->
  Int ->
  AccumProgram VoidS i a ->
  FusedCluster
mkClusterRunAccum = ClusterRunAccum

mkClusterRunST ::
  (TensorScalar a, Distinct l, DExt VoidS l) =>
  Scope l ->
  Int ->
  Proxy a ->
  Digest ->
  Name ScR l ->
  Bool ->
  SIx i ->
  Int ->
  Int ->
  STProgram VoidS (Name MTabR) ->
  IM.IntMap SomeSTInit ->
  Name IxR l ->
  [SomeClusterBinding l] ->
  Int ->
  FusedCluster
mkClusterRunST sc cid pA dig sv man sh nEl eB prog inits ixV post0 exB =
  let (post', w) = cseBindingsListShallow sc post0
   in ClusterRunST cid pA dig sv man sh nEl eB prog inits ixV post' exB w

mkClusterRunSTMulti ::
  Int ->
  Digest ->
  STMultiCall VoidS outs ->
  [(Digest, Int, Int)] ->
  IM.IntMap SomeSTInit ->
  Int ->
  FusedCluster
mkClusterRunSTMulti = ClusterRunSTMulti

mkClusterKernelPrim ::
  Int ->
  Digest ->
  KernelCall VoidS inSpecs outSpecs ->
  [(Digest, Int, Int)] ->
  IM.IntMap SomeKernelArgPrologue ->
  Int ->
  FusedCluster
mkClusterKernelPrim = ClusterKernelPrim

mkClusterIterate ::
  (TensorScalar a) =>
  Int ->
  Digest ->
  SIx steps ->
  HNodeArgs VoidS ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode VoidS st a ->
  RawNode VoidS (IxSum st diag) a ->
  Int ->
  Int ->
  Maybe ClusterPlan ->
  Maybe ClusterPlan ->
  Int ->
  FusedCluster
mkClusterIterate = ClusterIterate

--------------------------------------------------------------------------------
-- 4. Cluster Queries & Metadata
--------------------------------------------------------------------------------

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

setClusterId :: Int -> FusedCluster -> FusedCluster
setClusterId i = \case
  cl@(ClusterFor {}) -> cl {cfId = i}
  cl@(ClusterRowLocal {}) -> cl {crlId = i}
  cl@(ClusterScanSeq {}) -> cl {cssId = i}
  cl@(ClusterAssocScan {}) -> cl {casId = i}
  cl@(ClusterScatter {}) -> cl {cscId = i}
  cl@(ClusterContract {}) -> cl {ccId = i}
  cl@(ClusterRunAccum {}) -> cl {craId = i}
  cl@(ClusterRunST {}) -> cl {crstId = i}
  cl@(ClusterRunSTMulti {}) -> cl {crsmId = i}
  cl@(ClusterKernelPrim {}) -> cl {ckpId = i}
  cl@(ClusterIterate {}) -> cl {citId = i}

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

-- | Collect all external buffer 'Digest's read by a cluster (normalized through
-- 'DigestAliases', excluding outputs produced by the cluster itself).
clusterDeps :: DigestAliases -> FusedCluster -> Set.Set Digest
clusterDeps aliases cl =
  let ownOuts = Set.fromList [resolveDigestKey aliases d | (d, _, _) <- clusterManifestOutputs cl]
   in Set.difference (clusterRawDeps aliases cl) ownOuts

-- | Collect all canonicalized external dependencies ('CanonDigest') of a cluster.
clusterCanonDeps :: DigestAliases -> FusedCluster -> Set.Set CanonDigest
clusterCanonDeps aliases = Set.map (resolveCanonDigest aliases) . clusterDeps aliases

-- | Shared memoized cluster reference collector parameterized over the
-- leaf-node projection (for both 'clusterRawDeps' and 'clusterInputNames')
-- and the 'ClusterIterate' step-body handler. Memoizes every 'RawExpr' via
-- 'runMemoDagExpr' so diamond expressions inside fused clusters are O(DAG).
foldMapClusterRefs ::
  forall w.
  (Monoid w) =>
  DigestAliases ->
  (forall m k b. RawNode m k b -> w) ->
  (forall k b. Int -> RawNode VoidS k b -> w) ->
  FusedCluster ->
  w
foldMapClusterRefs aliases onLeafNode onIterBody = \case
  ClusterFor {cfBindings = bs, cfSparsePatches = patches} ->
    foldMap bindingRefs bs <> foldMap patchRefs patches
  ClusterRowLocal {crlSteps = stps} ->
    foldMap (foldMap bindingRefs . rlsBindings) stps
  ClusterScanSeq {cssSteps = steps} ->
    foldMap stepRefs steps
  ClusterAssocScan {casPreBindings = pre, casInputExpr = inpE, casPostBindings = post, casPostUnpack = mUnp} ->
    foldMap bindingRefs pre
      <> exprRefs inpE
      <> foldMap bindingRefs post
      <> maybe mempty (\(_, _, ubs) -> foldMap bindingRefs ubs) mUnp
  ClusterScatter {cscPreBindings = pre, cscScatters = scs} ->
    foldMap bindingRefs pre <> foldMap scatterRefs scs
  ClusterContract {ccSpec = spec, ccLeafPrologues = prols, ccPostBindings = post, ccSparsePatches = patches} ->
    let opRefs =
          foldMap
            ( \(eid, ContractOperand opN _) ->
                case IM.lookup eid prols of
                  Just (SomeLeafPrologue _ _ e _) -> exprRefs e
                  Nothing -> nodeRef opN
            )
            (zip [0 ..] (csOperands spec))
     in opRefs <> foldMap bindingRefs post <> foldMap patchRefs patches
  ClusterRunAccum {craProgram = AccumProgram stms} ->
    foldMap accStmtRefs stms
  ClusterRunST {crstProgram = STProgram stms _, crstInlinedInits = inits, crstPostBindings = post} ->
    foldMap (stStmtRefs inits) stms <> foldMap bindingRefs post
  ClusterRunSTMulti {crsmCall = STMultiCall _ stms _, crsmInlinedInits = inits} ->
    foldMap (stStmtRefs inits) stms
  ClusterKernelPrim {ckpCall = call, ckpArgPrologues = argProls} ->
    hNodeRefs argProls 0 (kcArgs call)
  ClusterIterate {citCtxNodes = ctxs, citInitNode = initN, citStepBody = stepBody} ->
    onIterBody (hNodeArgsLen ctxs) stepBody <> hNodeRefs IM.empty 0 ctxs <> nodeRef initN
  where
    aliasMem d = resolveDigestKey aliases d /= d

    nodeRef :: forall m k b. RawNode m k b -> w
    nodeRef = \case
      NAnnotate d _ inner | aliasMem d -> nodeRef inner
      NReindex d (MorphIso iso) inner | isOrdinalIdentityIso iso && aliasMem d -> nodeRef inner
      n -> onLeafNode n

    alg :: forall s m. (Monad m) => DagFoldAlg s () w m
    alg =
      DagFoldAlg
        { dfNode = \_ () n -> pure (nodeRef n),
          dfIx = \rec () ix -> case ix of
            RIxPair a b -> (<>) <$> recIx rec () a <*> recIx rec () b
            RIxFst p -> recIx rec () p
            RIxSnd p -> recIx rec () p
            RIxInL _ a -> recIx rec () a
            RIxInR _ b -> recIx rec () b
            RIxTag _ a -> recIx rec () a
            RIxUntag a -> recIx rec () a
            RIxApplyIso _ a -> recIx rec () a
            RIxApplyPrism _ a -> recIx rec () a
            RIxFromOrd _ e -> recExpr rec () e
            _ -> pure mempty,
          dfExpr = \rec () e -> case e of
            EOrd _ ix -> recIx rec () ix
            EUnOp _ _ x -> recExpr rec () x
            EBinOp _ _ x y -> (<>) <$> recExpr rec () x <*> recExpr rec () y
            ECmp _ _ x y -> (<>) <$> recExpr rec () x <*> recExpr rec () y
            ESelect _ c t f -> mconcat <$> sequence [recExpr rec () c, recExpr rec () t, recExpr rec () f]
            EIf _ c t f -> mconcat <$> sequence [recExpr rec () c, recExpr rec () t, recExpr rec () f]
            ELet _ _ rhs body -> (<>) <$> recExpr rec () rhs <*> recExpr rec () body
            ECast _ x -> recExpr rec () x
            ERealPart _ x -> recExpr rec () x
            EImagPart _ x -> recExpr rec () x
            EMkComplex _ r im -> (<>) <$> recExpr rec () r <*> recExpr rec () im
            EIndex _ n ix -> (<>) (nodeRef n) <$> recIx rec () ix
            EReduce _ _ _ _ body -> recExpr rec () body
            EScalarPrim _ _ args -> goHExprs rec args
            EAnnotate _ _ x -> recExpr rec () x
            EReadMTab _ _ _ ix -> recIx rec () ix
            ERunSTScalar _ (STProgram stms (RawExprS r)) ->
              (<>) (foldMap (stStmtRefs IM.empty) stms) <$> recExpr rec () r
            EGuardedAffine _ _ ix _ body -> (<>) <$> recIx rec () ix <*> recExpr rec () body
            _ -> pure mempty
        }

    goHExprs :: forall s m m0 ts. (Monad m) => DagRec s () w m -> HExprArgs m0 ts -> m w
    goHExprs _ HANil = pure mempty
    goHExprs rec (HACons e rest) = (<>) <$> recExpr rec () e <*> goHExprs rec rest

    exprRefs :: forall m b. RawExpr m b -> w
    exprRefs = runIdentity . runMemoDagExpr id alg ()

    ixRefs :: forall m k. RawIx m k -> w
    ixRefs = runIdentity . runMemoDagIx id alg ()

    bindingRefs :: SomeClusterBinding l -> w
    bindingRefs (SomeClusterBinding {cbExpr = e}) = exprRefs e

    patchRefs :: SomeSparsePatch -> w
    patchRefs (SomeSparsePatch {spTargetIx = tIx, spGuard = mG, spValExpr = vE}) =
      ixRefs tIx <> maybe mempty exprRefs mG <> exprRefs vE

    stepRefs :: SeqScanStep l -> w
    stepRefs (SeqStepBind b) = bindingRefs b
    stepRefs (SeqStepScan s) = scanRefs s

    scanRefs :: SomeSeqScanOp l -> w
    scanRefs (SomeSeqScan {ssInitExpr = iE, ssInputExpr = xE, ssStepExpr = sE}) =
      exprRefs iE <> exprRefs xE <> exprRefs sE
    scanRefs (SomeSeqAssocScan {sasInputExpr = xE}) = exprRefs xE

    scatterRefs :: SomeScatterOp l -> w
    scatterRefs (SomeScatterOp {scDstIx = ix, scValExpr = vE}) =
      ixRefs ix <> exprRefs vE

    hNodeRefs :: IM.IntMap SomeKernelArgPrologue -> Int -> HNodeArgs m specs -> w
    hNodeRefs _ _ HNNil = mempty
    hNodeRefs prols idx (HNCons n rest) =
      let thisRef = case IM.lookup idx prols of
            Just (SomeKernelArgPrologue _ _ e _ _) -> exprRefs e
            Nothing -> nodeRef n
       in thisRef <> hNodeRefs prols (idx + 1) rest

    accStmtRefs :: AccumStmt m k b -> w
    accStmtRefs = \case
      AccumWrite ix e -> ixRefs ix <> exprRefs e
      AccumParFor _ _ body -> foldMap accStmtRefs body
      AccumWhen c body -> exprRefs c <> foldMap accStmtRefs body

    sliceRefs :: STMTabSlice m b -> w
    sliceRefs s =
      foldMap exprRefs [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    stStmtRefs :: IM.IntMap SomeSTInit -> STStmt m -> w
    stStmtRefs inits = \case
      STNewRef _ e -> exprRefs e
      STWriteRef _ e -> exprRefs e
      STNewMTab tid _ n ->
        case IM.lookup (nameId tid) inits of
          Just (SomeSTInit _ _ e _) -> exprRefs e
          Nothing -> nodeRef n
      STWriteMTab _ _ ix e -> ixRefs ix <> exprRefs e
      STAtomicAddMTab _ _ ix e -> ixRefs ix <> exprRefs e
      STFor _ _ body -> foldMap (stStmtRefs inits) body
      STWhile c body -> exprRefs c <> foldMap (stStmtRefs inits) body
      STWhen c body -> exprRefs c <> foldMap (stStmtRefs inits) body
      STParFor _ _ body -> foldMap (stStmtRefs inits) body
      STReduce _ _ _ body _ -> exprRefs body
      STContractUpdate _ _ sA sB sC _ -> sliceRefs sA <> sliceRefs sB <> sliceRefs sC

-- | All buffer digests read via 'EIndex' / operands / 'STNewMTab' anywhere
-- inside @cl@ (normalized through 'DigestAliases').
clusterRawDeps :: DigestAliases -> FusedCluster -> Set.Set Digest
clusterRawDeps aliases =
  foldMapClusterRefs
    aliases
    ( \case
        NInput {} -> Set.empty
        n -> Set.singleton (resolveDigestKey aliases (rawNodeDigest n))
    )
    (\_ _ -> Set.empty)

-- | Collect all external 'NInput' tensor names directly referenced by a cluster.
clusterInputNames :: DigestAliases -> FusedCluster -> Set.Set Text.Text
clusterInputNames aliases =
  foldMapClusterRefs
    aliases
    ( \case
        NInput _ nm _ -> Set.singleton nm
        _ -> Set.empty
    )
    ( \nCtx stepBody ->
        let boundIns =
              Set.fromList
                ( iterStepInputName
                    : iterStateInputName
                    : [iterCtxInputName k | k <- [0 .. nCtx - 1]]
                )
         in Set.difference (collectNodeInputNames stepBody) boundIns
    )

clusterIsPureForRemat :: FusedCluster -> Bool
clusterIsPureForRemat = \case
  ClusterKernelPrim {ckpCall = call} -> kpPurity (kcSpec call) == PrimPure
  _ -> True

-- | True for clusters with observable external side effects (non-pure
-- 'ClusterKernelPrim') whose sequential execution order must be preserved
-- across Phase-2 scheduling, wavefront assignment, and dead-cluster pruning.
clusterIsEffectful :: FusedCluster -> Bool
clusterIsEffectful = not . clusterIsPureForRemat
{-# INLINE clusterIsEffectful #-}

clusterApproxWork :: FusedCluster -> Double
clusterApproxWork = \case
  ClusterFor {cfNumElems = n, cfBindings = bs, cfSparsePatches = patches} ->
    fromIntegral (max 1 n * max 1 (length bs) + sum [max 1 (spParamElems p) | p <- patches])
  ClusterRowLocal {crlOuterDim = o, crlInnerDim = i, crlSteps = stps} ->
    fromIntegral (max 1 (o * i) * max 1 (sum (map (length . rlsBindings) stps)))
  ClusterScanSeq {cssNumElems = n, cssSteps = st} ->
    fromIntegral (max 1 n * max 1 (length st)) * 2.0
  ClusterAssocScan {casNumElems = n} ->
    fromIntegral (max 1 n) * 4.0
  ClusterScatter {cscSrcElems = n, cscScatters = scs} ->
    fromIntegral (max 1 n * max 1 (length scs)) * 3.0
  ClusterContract {ccOutElems = n, ccSparsePatches = patches} ->
    fromIntegral (max 1 n) * 32.0 + fromIntegral (sum [max 1 (spParamElems p) | p <- patches])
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

--------------------------------------------------------------------------------
-- 5. Complete Scheduled Cluster Plan & Static Verification
--------------------------------------------------------------------------------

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
    -- | Unified post-Phase-1\/2\/3 Roofline runtime prediction (seconds, strictly >= 0).
    isEstRuntimeSec :: !Double,
    isEstComputeSec :: !Double,
    isEstMemorySec :: !Double,
    isEstOverheadSec :: !Double,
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
      isEstRuntimeSec = 0.0,
      isEstComputeSec = 0.0,
      isEstMemorySec = 0.0,
      isEstOverheadSec = 0.0,
      isNumRematClusters = 0,
      isNumNonDefaultLayouts = 0,
      isNumTiledClusters = 0,
      isNumVectorizedClusters = 0,
      isNumWMMAClusters = 0,
      isUsedFallback = False
    }

data ClusterPlan = ClusterPlan
  { cpRootDigest :: !Digest,
    cpOutputList :: ![Digest],
    cpOutputDigests :: !(Set.Set Digest),
    cpOutputSlices :: !(Map.Map Digest (Int, Int)),
    cpAliases :: !DigestAliases,
    cpClusters :: ![FusedCluster],
    cpSlots :: !(Map.Map Digest BufferSlot),
    cpStepSlots :: !(IM.IntMap (Map.Map Digest BufferSlot)),
    cpExtraOffsets :: !(IM.IntMap Int),
    cpLayouts :: !(Map.Map Digest TensorLayout),
    cpLayoutDims :: !(Map.Map Digest [Int]),
    cpSchedules :: !(IM.IntMap ClusterSchedule),
    cpStepSchedules :: !(Map.Map StepIdx ClusterSchedule),
    cpHardware :: !(Maybe HardwareProfile),
    cpScratchBytes :: !Int,
    cpIsStatic :: !Bool,
    cpIsWavePacked :: !Bool,
    -- | Authoritative per-step wavefront index (@stepIdx -> wave@) produced by
    -- wavefront scheduling / 'repackClusterPlanWavefront' and consumed by
    -- "Janus.Tensor.Compile.ILP.Estimate", "Janus.Tensor.Lower.GridSync", and
    -- verification so refined waves never drift.
    cpClusterWaves :: !(IM.IntMap Int),
    -- | Static topological-order witness ('TopoClusters') for 'cpClusters'.
    cpTopoWitness :: !(Maybe (TopoClusters FusedCluster)),
    cpStats :: !ILPStats
  }

-- | Verify topological ordering and unique execution-step IDs over a
-- 'ClusterPlan', returning a Kiselyov 'TopoClusters' witness.
verifyClusterPlanTopo :: ClusterPlan -> Either TopoError (TopoClusters FusedCluster)
verifyClusterPlanTopo cp =
  let aliases = cpAliases cp
      getOuts cl = Set.fromList [resolveCanonDigest aliases d | (d, _, _) <- clusterManifestOutputs cl]
      getDeps = clusterCanonDeps aliases
   in verifyTopoClusters (StepIdx . clusterId) getOuts getDeps (cpClusters cp)

-- | Single authoritative predicate determining whether a list of clusters
-- warrants cooperative parallel grid execution (shared by cost estimation
-- and lowering).
planNeedsParallelGrid :: [FusedCluster] -> Bool
planNeedsParallelGrid = any clPar
  where
    clPar = \case
      ClusterFor {cfNumElems = n} -> n >= 1024
      ClusterRowLocal {crlOuterDim = o, crlInnerDim = i} -> o * i >= 1024
      ClusterAssocScan {casNumElems = n} -> n >= 1024
      ClusterScatter {cscSrcElems = n} -> n >= 1024
      ClusterRunAccum {craNumElems = n} -> n >= 1024
      ClusterContract {ccOutElems = n, ccExtraScratchBytes = ex} -> n >= 1024 || ex >= 16384
      ClusterRunST {crstNumElems = n} -> n >= 1024
      ClusterRunSTMulti {crsmExtraScratchBytes = ex} -> ex >= 16384
      ClusterIterate {citStepPrePlan = mPre, citStepLoopPlan = mLp} ->
        maybe False (planNeedsParallelGrid . cpClusters) mPre
          || maybe False (planNeedsParallelGrid . cpClusters) mLp
      _ -> False

-- | Authoritative 'ClusterExecPlan' classification for a 'FusedCluster' given
-- the plan's aliases and physical layouts, shared by wavefront assignment and
-- lowering.
clusterExecPlan ::
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  FusedCluster ->
  ClusterExecPlan
clusterExecPlan aliases layouts layoutDims cl =
  let resolveA = resolveDigestKey aliases
      isRowMajorDig d =
        case lookupDigestLayout aliases layouts layoutDims d of
          Just (lay, ds) -> layoutIsRowMajor (length ds) lay
          Nothing -> not (Map.member (resolveA d) layouts)
      allOutsRowMajor = all (\(d, _, _) -> isRowMajorDig d) (clusterManifestOutputs cl)
   in case cl of
        ClusterFor {cfNumElems = nElems, cfBindings = bs, cfSparsePatches = patches} ->
          let summs = [analyzeExprSummary Map.empty e | SomeClusterBinding {cbExpr = e} <- bs]
              hasRed = any esHasReduce summs
              hasSpecial = hasRed || any esHasRunST summs || any esHasSwap summs
           in if null patches && allOutsRowMajor && not hasSpecial
                then
                  if nElems > 1
                    then ClusterExecPlan (TMGridFlat nElems PartContig) False False False
                    else ClusterExecPlan TMLead0 False False True
                else
                  if hasRed
                    then defaultClusterExecPlan {cepUseCoopReduce = True}
                    else defaultClusterExecPlan
        ClusterScanSeq {} ->
          ClusterExecPlan TMLead0 False False True
        ClusterContract {ccSpec = spec, ccTree = tree, ccOutElems = nOut, ccSparsePatches = patches}
          | null patches && allOutsRowMajor ->
              let isRootElemwise = case tree of
                    CBinary meta _ _ -> null (bsK meta)
                    CLeaf eid survLs -> case drop eid (csOperands spec) of
                      (ContractOperand _ rawLs : _) -> all (`elem` survLs) rawLs
                      [] -> False
               in if isRootElemwise
                    then
                      if nOut > 1
                        then ClusterExecPlan (TMGridFlat nOut PartContig) False False False
                        else ClusterExecPlan TMLead0 False False True
                    else defaultClusterExecPlan
        _ -> defaultClusterExecPlan

--------------------------------------------------------------------------------
-- 6. Galois Disjoint-Slice DPS, Pruning & Foil-Safe Sibling CSE
--------------------------------------------------------------------------------

-- | Match a root 'ClusterFor' expression that purely assembles disjoint
-- contiguous producer buffers using the Galois 'AffineInterval' interpreter
-- ('matchRootDisjointSlicesGalois').
matchRootDisjointSlices ::
  DimEnv ->
  Int ->
  Name IxR l ->
  RawExpr l a ->
  Maybe [(Digest, Int, Int)]
matchRootDisjointSlices dEnv rootNElems ixVar rootExpr =
  map (\ds -> (dsSrcDigest ds, dsDstOffset ds, dsCount ds))
    <$> matchRootDisjointSlicesGalois dEnv rootNElems ixVar rootExpr

-- | Backward dead-binding elimination over a list of 'SomeClusterBinding's:
-- drops any non-manifest binding whose scalar variable is never referenced by
-- a subsequent live binding.
pruneDeadBindings :: [SomeClusterBinding l] -> [SomeClusterBinding l]
pruneDeadBindings = fst . foldr step ([], IS.empty)
  where
    step b@(SomeClusterBinding _ sVar isMan _ _ ex) (acc, usedSc) =
      let sv = nameId sVar
       in if isMan || IS.member sv usedSc
            then (b : acc, IS.union (IS.delete sv usedSc) (esFreeSc (analyzeExprSummary Map.empty ex)))
            else (acc, usedSc)

-- | Fixed-point backward dead-cluster elimination and manifest pruning.
pruneDeadClusterManifests ::
  DigestAliases ->
  Set.Set Digest ->
  [FusedCluster] ->
  [FusedCluster]
pruneDeadClusterManifests aliases outDigs clusters0 =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outDigs
      mustKeepImpure = clusterIsEffectful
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
      pruneBind :: SomeClusterBinding l -> SomeClusterBinding l
      pruneBind b@(SomeClusterBinding {cbDigest = d, cbManifest = m}) =
        if m && not (isLive d) then b {cbManifest = False} else b
      pruneStep :: SeqScanStep l -> SeqScanStep l
      pruneStep = \case
        SeqStepBind b -> SeqStepBind (pruneBind b)
        SeqStepScan s -> SeqStepScan (pruneScan s)
      pruneScan :: SomeSeqScanOp l -> SomeSeqScanOp l
      pruneScan = \case
        s@(SomeSeqScan {ssDigest = d, ssManifest = m}) ->
          if m && not (isLive d) then s {ssManifest = False} else s
        s@(SomeSeqAssocScan {sasDigest = d, sasManifest = m}) ->
          if m && not (isLive d) then s {sasManifest = False} else s
      pruneCl = \case
        ClusterFor cid sh nEl ixV bs patches w ->
          let bs' = pruneDeadBindings (map pruneBind bs)
              patches' = filter (isLive . spTargetDigest) patches
           in ClusterFor cid sh nEl ixV bs' patches' w
        ClusterRowLocal cid oSh iSh oDim iDim colV locBufs peakB gOuts stps w ->
          let gOuts' = Map.filterWithKey (\d _ -> isLive d) gOuts
              pruneRLBind b@(SomeClusterBinding {cbDigest = d, cbManifest = m}) =
                if m && not (isLive d) && Map.notMember d locBufs
                  then b {cbManifest = False}
                  else b
              stps' = [st {rlsBindings = map pruneRLBind (rlsBindings st)} | st <- stps]
           in ClusterRowLocal cid oSh iSh oDim iDim colV locBufs peakB gOuts' stps' w
        ClusterScanSeq cid sh nEl ixV ss w ->
          ClusterScanSeq cid sh nEl ixV (map pruneStep ss) w
        ClusterAssocScan cid mon sh nEl ixV pre inE d sV m eB post mUnp ex w ->
          let post' = pruneDeadBindings (map pruneBind post)
              mUnp' = fmap (\(k, v, ubs) -> (k, v, pruneDeadBindings (map pruneBind ubs))) mUnp
              m' = m && (isLive d || (null post' && maybe True (\(_, _, ubs) -> null ubs) mUnp'))
           in ClusterAssocScan cid mon sh nEl ixV (map pruneBind pre) inE d sV m' eB post' mUnp' ex w
        ClusterScatter cid sh nEl ixV pre ops w ->
          ClusterScatter cid sh nEl ixV (map pruneBind pre) ops w
        ClusterContract cid d sV m sr spec tr oEl eB ixV prols post ex patches w ->
          let post' = pruneDeadBindings (map pruneBind post)
              patches' = filter (isLive . spTargetDigest) patches
              m' = m && (isLive d || null post')
           in ClusterContract cid d sV m' sr spec tr oEl eB ixV prols post' ex patches' w
        ClusterRunST cid p d sV m sh nEl eB prog inits ixV post ex w ->
          let post' = pruneDeadBindings (map pruneBind post)
              m' = m && (isLive d || null post')
           in ClusterRunST cid p d sV m' sh nEl eB prog inits ixV post' ex w
        other -> other
   in map pruneCl liveClusters

data SomeSiblingExpr (l :: S) where
  SomeSiblingExpr :: (TensorScalar a) => !(RawExpr l a) -> SomeSiblingExpr l

-- | Foil-safe intra-cluster shallow + sibling CSE over a list of bindings in
-- scope @l@. Fixes both the legacy @10_000_000@ variable collision bug and the
-- bound-@ELet@ scoping bug by allocating fresh names directly from @Scope l@
-- and never hoisting subexpressions that capture any inner @ELet@/@EReduce@
-- binder. Returns the CSE'd bindings alongside a Kiselyov 'CSEd ()' witness.
cseBindingsScoped ::
  forall l.
  (Distinct l) =>
  Scope l ->
  Int ->
  [SomeClusterBinding l] ->
  ([SomeClusterBinding l], CSEd ())
cseBindingsScoped sc cfN bs0 =
  let -- Step 1: Run shallow intra-expression CSE on every binding individually.
      (bs, wShallow) = cseBindingsListShallow sc bs0
   in if length bs < 2
        then (bs, wShallow)
        else
          let writtenDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bs]
              allFloat = all (\(SomeClusterBinding _ _ _ _ _ (_ :: RawExpr l a)) -> isJust (eqT @a @Float)) bs
              allDouble = all (\(SomeClusterBinding _ _ _ _ _ (_ :: RawExpr l a)) -> isJust (eqT @a @Double)) bs
              hasNonVecOp :: forall m a. RawExpr m a -> Bool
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
                EMkComplex _ r im -> hasNonVecOp r || hasNonVecOp im
                EAnnotate _ _ x -> hasNonVecOp x
                _ -> False
              ixHasFromOrdLoc :: forall m k. RawIx m k -> Bool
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
              isTriv :: forall a. RawExpr l a -> Bool
              isTriv = \case
                ELit {} -> True
                EScalarVar {} -> True
                EShapeSize {} -> True
                EReadSTRef {} -> True
                EOrd _ (RIxVar {}) -> True
                EOrd _ (RIxConst {}) -> True
                _ -> False
              isSafeShare :: forall a. RawExpr l a -> Bool
              isSafeShare e =
                let s = analyzeExprSummary Map.empty e
                 in not (esHasRunST s)
                      && not (esUnsafeSpec s)
                      && IS.null (esFreeSc s)
                      && IS.null (esReadRefs s)
                      && IS.null (esReadMTabs s)
                      && noWrittenRead e
              noWrittenRead :: forall m a. RawExpr m a -> Bool
              noWrittenRead = \case
                EIndex _ nd ix -> not (Set.member (rawNodeDigest nd) writtenDigs) && noWrittenIx ix
                EOrd _ ix -> noWrittenIx ix
                EUnOp _ _ x -> noWrittenRead x
                EBinOp _ _ x y -> noWrittenRead x && noWrittenRead y
                ECmp _ _ x y -> noWrittenRead x && noWrittenRead y
                ESelect _ c t f -> noWrittenRead c && noWrittenRead t && noWrittenRead f
                EIf _ c t f -> noWrittenRead c && noWrittenRead t && noWrittenRead f
                ELet _ _ r b -> noWrittenRead r && noWrittenRead b
                ECast _ x -> noWrittenRead x
                ERealPart _ x -> noWrittenRead x
                EImagPart _ x -> noWrittenRead x
                EMkComplex _ r im -> noWrittenRead r && noWrittenRead im
                EReduce _ _ _ _ b -> noWrittenRead b
                EScalarPrim _ _ args -> noWrittenH args
                EAnnotate _ _ x -> noWrittenRead x
                EGuardedAffine _ _ ix _ b -> noWrittenIx ix && noWrittenRead b
                ERunSTScalar {} -> False
                _ -> True
              noWrittenH :: forall m ts. HExprArgs m ts -> Bool
              noWrittenH HANil = True
              noWrittenH (HACons e r) = noWrittenRead e && noWrittenH r
              noWrittenIx :: forall m k. RawIx m k -> Bool
              noWrittenIx = \case
                RIxPair a b -> noWrittenIx a && noWrittenIx b
                RIxFst p -> noWrittenIx p
                RIxSnd p -> noWrittenIx p
                RIxInL _ a -> noWrittenIx a
                RIxInR _ b -> noWrittenIx b
                RIxTag _ a -> noWrittenIx a
                RIxUntag a -> noWrittenIx a
                RIxApplyIso _ a -> noWrittenIx a
                RIxApplyPrism _ a -> noWrittenIx a
                RIxFromOrd _ e -> noWrittenRead e
                _ -> True
              -- Scan ONLY straight-line top-level scope (never descending into
              -- EIf branches, ELet bodies, EReduce bodies, or EGuardedAffine
              -- bodies so inner binders are NEVER captured or hoisted past guards).
              scanOne ::
                forall a.
                (TensorScalar a) =>
                RawExpr l a ->
                (Set.Set Digest, [(Digest, SomeSiblingExpr l)]) ->
                (Set.Set Digest, [(Digest, SomeSiblingExpr l)])
              scanOne expr (vis, po) =
                let d = rawExprDigest expr
                 in if Set.member d vis
                      then (vis, po)
                      else
                        let vis1 = Set.insert d vis
                            (vis2, po2) = case expr of
                              EOrd _ ix -> scanIx ix (vis1, po)
                              EUnOp _ _ x -> scanOne x (vis1, po)
                              EBinOp _ _ x y -> scanOne y (scanOne x (vis1, po))
                              ECmp _ _ x y -> scanOne y (scanOne x (vis1, po))
                              ESelect _ c t f -> scanOne f (scanOne t (scanOne c (vis1, po)))
                              EIf _ c _ _ -> scanOne c (vis1, po)
                              ELet _ _ r _ -> scanOne r (vis1, po)
                              ECast _ x -> scanOne x (vis1, po)
                              ERealPart _ x -> scanOne x (vis1, po)
                              EImagPart _ x -> scanOne x (vis1, po)
                              EMkComplex _ r im -> scanOne im (scanOne r (vis1, po))
                              EIndex _ _ ix -> scanIx ix (vis1, po)
                              EScalarPrim _ _ args -> scanH args (vis1, po)
                              EAnnotate _ _ x -> scanOne x (vis1, po)
                              _ -> (vis1, po)
                            po3 =
                              if not (isTriv expr)
                                && typeAllowed (Proxy @a)
                                && isSafeShare expr
                                then (d, SomeSiblingExpr expr) : po2
                                else po2
                         in (vis2, po3)
              scanH ::
                forall ts.
                HExprArgs l ts ->
                (Set.Set Digest, [(Digest, SomeSiblingExpr l)]) ->
                (Set.Set Digest, [(Digest, SomeSiblingExpr l)])
              scanH HANil acc = acc
              scanH (HACons e r) acc = scanH r (scanOne e acc)
              scanIx ::
                forall k.
                RawIx l k ->
                (Set.Set Digest, [(Digest, SomeSiblingExpr l)]) ->
                (Set.Set Digest, [(Digest, SomeSiblingExpr l)])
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
              sibCounts :: Map.Map Digest Int
              sibCounts =
                foldl'
                  (\m (_, items) -> foldl' (\m1 (d, _) -> Map.insertWith (+) d 1 m1) m items)
                  Map.empty
                  perBind
              allItems = concatMap snd perBind
              sharedList =
                let go _ [] = []
                    go seen ((d, se) : rest)
                      | Set.member d seen = go seen rest
                      | Map.findWithDefault 0 d sibCounts >= 2 = (d, se) : go (Set.insert d seen) rest
                      | otherwise = go seen rest
                 in go Set.empty allItems
           in if null sharedList
                then (bs, wShallow)
                else
                  let -- Advance scope past ALL existing binding scalar vars &
                      -- ALL free AND bound expression vars via DagWalk.maxBinderIdExpr
                      -- so newly hoisted sibling-CSE variables can never collide with
                      -- any inner ELet / EReduce / EGuardedAffine / ERunSTScalar binder.
                      maxUsed =
                        maximum
                          ( 0
                              : [ max (nameId sVar) (maxBinderIdExpr ex)
                                  | SomeClusterBinding _ sVar _ _ _ ex <- bs
                                ]
                          )
                      scSafe = unsafeAdvanceScope sc (maxUsed + 1)
                      -- Substitute top-level shared expressions (never capturing inner binders)
                      substE :: forall a. (TensorScalar a) => Map.Map Digest (SomeSiblingExpr l) -> RawExpr l a -> RawExpr l a
                      substE env expr =
                        case Map.lookup (rawExprDigest expr) env of
                          Just (SomeSiblingExpr (repl :: RawExpr l c))
                            | Just Refl <- eqT @a @c -> repl
                          _ -> case expr of
                            EOrd _ ix -> mkOrd (substIx env ix)
                            EUnOp _ op x -> mkUnOp op (substE env x)
                            EBinOp _ op x y -> mkBinOp op (substE env x) (substE env y)
                            ECmp _ op x y -> mkCmp op (substE env x) (substE env y)
                            ESelect _ c t f -> mkSelect (substE env c) (substE env t) (substE env f)
                            EIf _ c t f -> mkIf (substE env c) (substE env t) (substE env f)
                            ELet _ b r bd -> mkLet b (substE env r) bd
                            ECast _ x -> mkCast (substE env x)
                            ERealPart _ x -> mkRealPart (substE env x)
                            EImagPart _ x -> mkImagPart (substE env x)
                            EMkComplex _ r im -> mkMkComplex (substE env r) (substE env im)
                            EIndex _ nd ix -> mkIndex nd (substIx env ix)
                            EScalarPrim _ sp args -> mkScalarPrim sp (substH env args)
                            EAnnotate _ attrs x -> mkAnnotateExpr attrs (substE env x)
                            EReadMTab _ tid sh ix -> mkReadMTab tid sh (substIx env ix)
                            other -> other
                      substIx :: forall k. Map.Map Digest (SomeSiblingExpr l) -> RawIx l k -> RawIx l k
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
                      substH :: forall ts. Map.Map Digest (SomeSiblingExpr l) -> HExprArgs l ts -> HExprArgs l ts
                      substH _ HANil = HANil
                      substH env (HACons e r) = HACons (substE env e) (substH env r)
                      buildHoisted ::
                        Scope l ->
                        Map.Map Digest (SomeSiblingExpr l) ->
                        [(Digest, SomeSiblingExpr l)] ->
                        ([SomeClusterBinding l], Map.Map Digest (SomeSiblingExpr l))
                      buildHoisted _ env [] = ([], env)
                      buildHoisted scCur env ((d, SomeSiblingExpr (e :: RawExpr l a)) : rest) =
                        let e' = substE env e
                            (vNm, scNext) = unsafeFreshBinderIn scCur
                            vRef = mkScalarVar @a vNm (Text.pack ("scse_" <> show (nameId vNm)))
                            b = SomeClusterBinding d vNm False cfN 0 e'
                            env' = Map.insert d (SomeSiblingExpr vRef) env
                            (bsRest, envFinal) = buildHoisted scNext env' rest
                         in (b : bsRest, envFinal)
                      (hoistedBs, substMap) = buildHoisted scSafe Map.empty sharedList
                      bs' =
                        [ SomeClusterBinding dig sVar isMan sh lay (substE substMap ex)
                          | SomeClusterBinding dig sVar isMan sh lay ex <- bs
                        ]
                   in (hoistedBs <> bs', wShallow)

-- | Re-run Foil-safe intra-cluster sibling CSE on a 'ClusterFor'.
cseClusterForBindings :: FusedCluster -> FusedCluster
cseClusterForBindings (ClusterFor cid sh nEl (ixVar :: Name IxR l) bs patches _) =
  let maxId =
        maximum
          ( nameId ixVar
              : [ max (nameId sVar) (maxBinderIdExpr ex)
                  | SomeClusterBinding _ sVar _ _ _ ex <- bs
                ]
          )
      scL = unsafeAdvanceScope (sinkScope emptyScope :: Scope l) (maxId + 1)
   in withDistinctExt (dExtFromVoid @l) $
        let (bs', w) = cseBindingsScoped scL nEl bs
         in ClusterFor cid sh nEl ixVar bs' patches w
cseClusterForBindings cl = cl

-- | Refine 'ClusterRunST' and 'ClusterRunSTMulti' extra scratchpad sizes once
-- final 'TensorLayout's are selected.
adjustClusterSTExtraScratch ::
  DimEnv ->
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  FusedCluster ->
  FusedCluster
adjustClusterSTExtraScratch dEnv aliases layouts layoutDims = \case
  cl@(ClusterRunST {crstDigest = dig, crstManifest = isMan, crstProgram = STProgram stms resId, crstInlinedInits = inits}) ->
    let directCand =
          if isMan && not (hasCustomLay dig)
            then IM.singleton (nameId resId) dig
            else IM.empty
        stPlan = analyzeSTMTabPlan stms directCand
        skipAlloc = collectSkipAlloc stms inits stPlan
     in cl {crstExtraScratchBytes = stStmtsExtraBytesWithSkip dEnv skipAlloc stms}
  cl@(ClusterRunSTMulti {crsmCallDigest = callD, crsmCall = STMultiCall _ stms outs, crsmInlinedInits = inits}) ->
    let directCand =
          IM.filter (not . hasCustomLay) (stMultiDirectOutMap callD outs)
        stPlan = analyzeSTMTabPlan stms directCand
        skipAlloc = collectSkipAlloc stms inits stPlan
     in cl {crsmExtraScratchBytes = stStmtsExtraBytesWithSkip dEnv skipAlloc stms}
  other -> other
  where
    resolveA = resolveDigestKey aliases
    hasCustomLay dig =
      case (Map.lookup dig layouts, Map.lookup dig layoutDims) of
        (Just lay, Just dims) -> not (layoutIsRowMajor (length dims) lay)
        _ ->
          let d = resolveA dig
           in case (Map.lookup d layouts, Map.lookup d layoutDims) of
                (Just lay, Just dims) -> not (layoutIsRowMajor (length dims) lay)
                _ -> Map.member d layouts
    collectSkipAlloc :: forall l. [STStmt l] -> IM.IntMap SomeSTInit -> STMTabPlan -> IS.IntSet
    collectSkipAlloc stms inits stPlan =
      let roOk =
            IS.fromList
              [ nameId tid
                | STNewMTab tid _ initNode <- stms,
                  IS.member (nameId tid) (stmpReadOnlyIds stPlan),
                  IM.notMember (nameId tid) inits,
                  not (hasCustomLay (rawNodeDigest initNode))
              ]
       in IS.union roOk (IM.keysSet (stmpDirectOutIds stPlan))

--------------------------------------------------------------------------------
-- 8. Loop-Invariant Splitting & Wavefront Packing
--------------------------------------------------------------------------------

splitClusterPlanInvariant ::
  Set.Set Text.Text ->
  ClusterPlan ->
  Maybe (ClusterPlan, ClusterPlan, Int)
splitClusterPlanInvariant variantInputs cplan
  | not (IM.null (cpStepSlots cplan)) = Nothing
  | otherwise =
      let aliases = cpAliases cplan
          resolveA = resolveDigestKey aliases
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
          (invSet0, _) = foldl' initPass (IS.empty, Set.empty) cls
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
                (invSet', _) = foldl' stepCheck (IS.empty, Set.empty) cls
             in if IS.size invSet' == IS.size invSet then invSet' else demoteLoop invSet'
          invFinal = demoteLoop invSet0
          preIndexed = [(idx, cl) | (idx, cl) <- cls, IS.member idx invFinal]
          loopIndexed = [(idx, cl) | (idx, cl) <- cls, not (IS.member idx invFinal)]
          preClusters = map snd preIndexed
          loopClusters = map snd loopIndexed
       in if null preClusters || null loopClusters
            then Nothing
            else
              let preDigs = Set.unions (map clOuts preClusters)
                  loopDeps = Set.unions [clusterRawDeps aliases cl | cl <- loopClusters]
                  pinnedDigs = Set.intersection preDigs loopDeps
                  (pinnedSlots, pinnedBytes) =
                    foldl'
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
                  preOwnRaw =
                    Map.filterWithKey (\d _ -> Set.member d preDigs && not (Set.member d pinnedDigs)) (cpSlots cplan)
                  loopOwnRaw =
                    Map.filterWithKey (\d _ -> not (Set.member d preDigs)) (cpSlots cplan)
                  packSubSplit subIndexed ownRaw =
                    let subCls0 = map snd subIndexed
                        subWaved0 = assignClusterWavesWith aliases (cpLayouts cplan) (cpLayoutDims cplan) subCls0
                     in if not (cpIsWavePacked cplan)
                          then
                            let subSlots = Map.union pinnedSlots (Map.map shiftSlot ownRaw)
                                subSlotPeak = align64 (slotsPeakBytes (Map.elems subSlots))
                                (subExOffs, subWaveEx) = packPerWaveExtraOffsets subSlotPeak subWaved0
                                subIdxPerm = IM.fromList [(oldIdx, newIdx) | (newIdx, (oldIdx, _)) <- zip [0 :: Int ..] subIndexed]
                                subWaveMap = IM.fromList [(newIdx, w) | (newIdx, (w, _)) <- zip [0 :: Int ..] subWaved0]
                             in (subCls0, subSlots, align64 (subSlotPeak + subWaveEx), subExOffs, subIdxPerm, subWaveMap)
                          else
                            let lastUseW =
                                  foldl'
                                    ( \m (w, cl) ->
                                        let rDigs = Set.map resolveA (clusterRawDeps aliases cl)
                                            wDigs = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
                                         in foldl' (\m2 d -> Map.insertWith max d w m2) m (Set.toList (Set.union rDigs wDigs))
                                    )
                                    Map.empty
                                    subWaved0
                                collectReqs [] _ acc = reverse acc
                                collectReqs ((w, cl) : rest) seen acc =
                                  let outs = [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
                                      (seen', acc') =
                                        foldl'
                                          ( \(sn, rq) d ->
                                              if Set.member d sn
                                                then (sn, rq)
                                                else case Map.lookup d ownRaw of
                                                  Just sl ->
                                                    let endW = Map.findWithDefault w d lastUseW
                                                     in (Set.insert d sn, (w, endW, d, bsSizeBytes sl, bsNumElems sl, bsElemBytes sl) : rq)
                                                  Nothing -> (sn, rq)
                                          )
                                          (seen, acc)
                                          outs
                                   in collectReqs rest seen' acc'
                                reqs = collectReqs subWaved0 Set.empty []
                                (ownPacked, ownPeak) = packIntervals reqs
                                shiftedOwn = Map.map shiftSlot ownPacked
                                subSlots = Map.union pinnedSlots shiftedOwn
                                subSlotPeak = align64 (max (slotsPeakBytes (Map.elems subSlots)) (pinnedBytes + ownPeak))
                                indexedWaved =
                                  sortOn
                                    (\(pos, (_, (w, _))) -> (w, pos))
                                    (zip [0 :: Int ..] (zip subIndexed subWaved0))
                                sortedWaved = [wc | (_, (_, wc)) <- indexedWaved]
                                sortedCls = map snd sortedWaved
                                (subExOffs, subWaveEx) = packPerWaveExtraOffsets subSlotPeak sortedWaved
                                subIdxPerm =
                                  IM.fromList
                                    [(oldIdx, newIdx) | (newIdx, (_, ((oldIdx, _), _))) <- zip [0 :: Int ..] indexedWaved]
                                subWaveMap = IM.fromList [(newIdx, w) | (newIdx, (w, _)) <- zip [0 :: Int ..] sortedWaved]
                             in (sortedCls, subSlots, align64 (subSlotPeak + subWaveEx), subExOffs, subIdxPerm, subWaveMap)
                  (preClustersFinal, preSlots, preScratch, preExOffs, preIdxPerm, preWaveMap) =
                    packSubSplit preIndexed preOwnRaw
                  (loopClustersFinal, loopSlots, loopScratch, loopExOffs, loopIdxPerm, loopWaveMap) =
                    packSubSplit loopIndexed loopOwnRaw
                  totalScratch = max preScratch loopScratch
                  preStepScheds = remapStepIdx (\(StepIdx i) -> StepIdx <$> IM.lookup i preIdxPerm) (cpStepSchedules cplan)
                  loopStepScheds = remapStepIdx (\(StepIdx i) -> StepIdx <$> IM.lookup i loopIdxPerm) (cpStepSchedules cplan)
                  prePlan0 =
                    cplan
                      { cpRootDigest = Digest BS.empty,
                        cpOutputList = [],
                        cpOutputDigests = Set.empty,
                        cpOutputSlices = Map.empty,
                        cpClusters = preClustersFinal,
                        cpSlots = preSlots,
                        cpStepSlots = IM.empty,
                        cpExtraOffsets = preExOffs,
                        cpStepSchedules = preStepScheds,
                        cpClusterWaves = preWaveMap,
                        cpScratchBytes = totalScratch
                      }
                  loopPlan0 =
                    cplan
                      { cpClusters = loopClustersFinal,
                        cpSlots = loopSlots,
                        cpStepSlots = IM.empty,
                        cpExtraOffsets = loopExOffs,
                        cpStepSchedules = loopStepScheds,
                        cpClusterWaves = loopWaveMap,
                        cpScratchBytes = totalScratch
                      }
                  prePlan = prePlan0 {cpTopoWitness = either (const Nothing) Just (verifyClusterPlanTopo prePlan0)}
                  loopPlan = loopPlan0 {cpTopoWitness = either (const Nothing) Just (verifyClusterPlanTopo loopPlan0)}
               in Just (prePlan, loopPlan, totalScratch)

assignClusterWaves :: DigestAliases -> [FusedCluster] -> [(Int, FusedCluster)]
assignClusterWaves aliases = assignClusterWavesWith aliases Map.empty Map.empty

-- | Layout- and 'ClusterExecPlan'-aware wavefront assignment preserving all
-- RAW, WAR, and WAW dependencies while chaining thread-local pointwise and
-- lead-thread-0 clusters into the same wave without an intervening barrier.
assignClusterWavesWith ::
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  [FusedCluster] ->
  [(Int, FusedCluster)]
assignClusterWavesWith aliases layouts layoutDims cls = assignW cls Map.empty Map.empty Nothing []
  where
    resolveA = resolveDigestKey aliases
    localReadsFor rDigs = \case
      ClusterFor _ _ nElems ixVar bs patches _ | nElems > 1 && null patches ->
        Set.filter
          (\d -> all (\(SomeClusterBinding _ _ _ _ _ e) -> exprReadsDigestOnlyAtVar aliases d ixVar e) bs)
          rDigs
      _ -> Set.empty
    assignW [] _ _ _ acc = reverse acc
    assignW (cl : rest) defInfo readInfo lastEffW acc =
      let rDigs = Set.map resolveA (clusterRawDeps aliases cl)
          wDigs = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
          curPlan = clusterExecPlan aliases layouts layoutDims cl
          locSet = localReadsFor rDigs cl
          canChainRaw d defPlan =
            canChainExecPlans defPlan curPlan
              && case cepThreadMap curPlan of
                TMLead0 -> True
                TMGridFlat {} -> Set.member d locSet
                _ -> False
          wRaw =
            foldl'
              ( \best d -> case Map.lookup d defInfo of
                  Nothing -> best
                  Just (dw, defPlan) ->
                    if canChainRaw d defPlan
                      then max best dw
                      else max best (dw + 1)
              )
              0
              (Set.toList rDigs)
          wWaw =
            foldl'
              ( \best d -> case Map.lookup d defInfo of
                  Nothing -> best
                  Just (dw, defPlan) ->
                    if canChainExecPlans defPlan curPlan
                      then max best dw
                      else max best (dw + 1)
              )
              wRaw
              (Set.toList wDigs)
          wWar =
            foldl'
              ( \best d -> case Map.lookup d readInfo of
                  Nothing -> best
                  Just (rw, Just (rPlan, wasLoc))
                    | canChainExecPlans rPlan curPlan
                        && (cepThreadMap curPlan == TMLead0 || wasLoc) ->
                        max best rw
                  Just (rw, _) -> max best (rw + 1)
              )
              wWaw
              (Set.toList wDigs)
          isEff = clusterIsEffectful cl
          w =
            if isEff
              then maybe wWar (\ew -> max wWar (ew + 1)) lastEffW
              else wWar
          lastEffW' = if isEff then Just w else lastEffW
          defInfo' = foldl' (\m d -> Map.insert d (w, curPlan) m) defInfo (Set.toList wDigs)
          mergeRead (rw1, m1) (rw2, m2)
            | rw1 > rw2 = (rw1, m1)
            | rw2 > rw1 = (rw2, m2)
            | otherwise =
                case (m1, m2) of
                  (Just (p1, l1), Just (p2, l2)) | p1 == p2 -> (rw1, Just (p1, l1 && l2))
                  _ -> (rw1, Nothing)
          readInfo' =
            foldl'
              (\m d -> Map.insertWith mergeRead d (w, Just (curPlan, Set.member d locSet)) m)
              readInfo
              (Set.toList rDigs)
       in assignW rest defInfo' readInfo' lastEffW' ((w, cl) : acc)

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
      (_, offs, maxWaveEx) = foldl' step (IM.empty, IM.empty, 0) (zip [0 :: Int ..] sortedWaved)
   in (offs, maxWaveEx)

repackClusterPlanWavefront :: DimEnv -> ClusterPlan -> ClusterPlan
repackClusterPlanWavefront = repackClusterPlanWithPinned Set.empty

-- | Unified wavefront repacker for both top-level plans (@pinnedDigs = empty@)
-- and 'ClusterIterate' loop-invariant-split subplans (@pinnedDigs /= empty@).
-- Only sets 'cpIsWavePacked' to 'True' when all non-pinned slots actually pack
-- cleanly, updates 'cpClusterWaves' and 'cpTopoWitness', and recursively
-- repacks both 'citStepPrePlan' and 'citStepLoopPlan'.
repackClusterPlanWithPinned :: Set.Set Digest -> DimEnv -> ClusterPlan -> ClusterPlan
repackClusterPlanWithPinned pinnedDigs dEnv cp
  | not (IM.null (cpStepSlots cp)) = cp
  | otherwise =
      let aliases = cpAliases cp
          resolveA = resolveDigestKey aliases
          updateCl = \case
            cl@(ClusterIterate {citStateShape = st, citDiagShape = diag, citElemBytes = eB, citStepPrePlan = Nothing, citStepLoopPlan = Just lp, citExtraScratchBytes = exB}) ->
              let lp' = repackClusterPlanWavefront dEnv lp
                  stSize = sixEvalSize dEnv st
                  diagSize = sixEvalSize dEnv diag
                  bufBytes = align64 (max 1 (stSize + diagSize) * eB)
                  exB' = max exB (align64 (2 * bufBytes + 64 + cpScratchBytes lp'))
               in cl {citStepLoopPlan = Just lp', citExtraScratchBytes = exB'}
            cl@(ClusterIterate {citStateShape = st, citDiagShape = diag, citElemBytes = eB, citStepPrePlan = Just preP, citStepLoopPlan = Just lp, citExtraScratchBytes = exB}) ->
              let sharedPinned = Set.intersection (Map.keysSet (cpSlots preP)) (Map.keysSet (cpSlots lp))
                  preP' = repackClusterPlanWithPinned sharedPinned dEnv preP
                  lp' = repackClusterPlanWithPinned sharedPinned dEnv lp
                  stSize = sixEvalSize dEnv st
                  diagSize = sixEvalSize dEnv diag
                  bufBytes = align64 (max 1 (stSize + diagSize) * eB)
                  stepSc = max (cpScratchBytes preP') (cpScratchBytes lp')
                  exB' = max exB (align64 (2 * bufBytes + 64 + stepSc))
               in cl {citStepPrePlan = Just preP', citStepLoopPlan = Just lp', citExtraScratchBytes = exB'}
            other -> other
          cls' = map updateCl (cpClusters cp)
          pinnedSlots = Map.restrictKeys (cpSlots cp) pinnedDigs
          ownSlots0 = Map.withoutKeys (cpSlots cp) pinnedDigs
          pinnedPeak = align64 (slotsPeakBytes (Map.elems pinnedSlots))
          waved = assignClusterWavesWith aliases (cpLayouts cp) (cpLayoutDims cp) cls'
          lastUseW =
            foldl'
              ( \m (w, cl) ->
                  let rDigs = Set.map resolveA (clusterRawDeps aliases cl)
                      wDigs = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
                   in foldl' (\m2 d -> Map.insertWith max d w m2) m (Set.toList (Set.union rDigs wDigs))
              )
              Map.empty
              waved
          collectReqs [] _ acc = reverse acc
          collectReqs ((w, cl) : rest) seen acc =
            let outs = [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
                (seen', acc') =
                  foldl'
                    ( \(sn, rq) d ->
                        if Set.member d sn
                          then (sn, rq)
                          else case Map.lookup d ownSlots0 of
                            Just sl ->
                              let endW = Map.findWithDefault w d lastUseW
                               in (Set.insert d sn, (w, endW, d, bsSizeBytes sl, bsNumElems sl, bsElemBytes sl) : rq)
                            Nothing -> (sn, rq)
                    )
                    (seen, acc)
                    outs
             in collectReqs rest seen' acc'
          reqs = collectReqs waved Set.empty []
          (ownPacked, ownPeak) = packIntervals reqs
          indexedWaved = sortOn (fst . snd) (zip [0 :: Int ..] waved)
          sortedWaved = map snd indexedWaved
          idxPerm = IM.fromList [(oldIdx, newIdx) | (newIdx, (oldIdx, _)) <- zip [0 :: Int ..] indexedWaved]
          remappedStepScheds = remapStepIdx (\(StepIdx i) -> StepIdx <$> IM.lookup i idxPerm) (cpStepSchedules cp)
          packedOk = Map.size ownPacked == Map.size ownSlots0
          (finalClusters, finalSlots, finalInterPeak, finalExtraOffs, finalExtraPeak, finalStepScheds, finalWaves, finalIsWavePacked) =
            if packedOk
              then
                let shiftedOwn =
                      if pinnedPeak == 0
                        then ownPacked
                        else Map.map (\sl -> sl {bsOffsetBytes = bsOffsetBytes sl + pinnedPeak}) ownPacked
                    allSlots' = Map.union pinnedSlots shiftedOwn
                    interPeak' = pinnedPeak + ownPeak
                    (exOffs, maxWaveEx) = packPerWaveExtraOffsets interPeak' sortedWaved
                    waveMap' = IM.fromList [(newIdx, w) | (newIdx, (w, _)) <- zip [0 :: Int ..] sortedWaved]
                 in (map snd sortedWaved, allSlots', interPeak', exOffs, maxWaveEx, remappedStepScheds, waveMap', True)
              else
                let ip = slotsPeakBytes (Map.elems (cpSlots cp))
                    maxEx = foldl' max 0 (map clusterExtraScratchBytes cls')
                    fallbackWaves = IM.fromList [(i, w) | (i, (w, _)) <- zip [0 :: Int ..] waved]
                 in (cls', cpSlots cp, ip, cpExtraOffsets cp, maxEx, cpStepSchedules cp, fallbackWaves, False)
          totalScratch = align64 (finalInterPeak + finalExtraPeak)
          cpOut =
            cp
              { cpClusters = finalClusters,
                cpSlots = finalSlots,
                cpExtraOffsets = finalExtraOffs,
                cpStepSchedules = finalStepScheds,
                cpScratchBytes = max totalScratch (cpScratchBytes cp),
                cpIsWavePacked = finalIsWavePacked,
                cpClusterWaves = finalWaves
              }
       in cpOut {cpTopoWitness = either (const Nothing) Just (verifyClusterPlanTopo cpOut)}
