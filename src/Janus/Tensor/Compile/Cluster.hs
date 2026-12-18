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
    mkSparsePatch,
    mkLeafPrologue,
    mkKernelArgPrologue,
    mkSTInit,
    mkClusterFor,
    mkClusterForWithSparse,
    mkClusterRowLocal,
    mkClusterScanSeq,
    mkClusterAssocScan,
    mkClusterScatter,
    mkClusterContract,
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
    clusterCanonDeps,
    clusterInputNames,
    clusterIsPureForRemat,
    clusterApproxWork,

    -- * Complete Scheduled Cluster Plan & Verification
    ILPStats (..),
    emptyILPStats,
    ClusterPlan (..),
    verifyClusterPlanTopo,

    -- * Fused 2D Tiled Transpose Matcher (Foil-Safe)
    FusedSwap2DMatch (..),
    matchFusedSwap2D,

    -- * Galois Disjoint-Slice DPS, Pruning, CSE & Wavefront Packing
    matchRootDisjointSlices,
    pruneDeadClusterManifests,
    cseBindingsScoped,
    cseClusterForBindings,
    adjustClusterSTExtraScratch,
    splitClusterPlanInvariant,
    assignClusterWaves,
    packPerWaveExtraOffsets,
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
import Unsafe.Coerce (unsafeCoerce)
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
  ( DisjointSlice (..),
    ExprSummary (..),
    analyzeExprSummary,
    matchRootDisjointSlicesGalois,
  )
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
    resolveCanonDigest,
    resolveDigestKey,
    verifyTopoClusters,
  )
import Janus.Tensor.Contract.Hypergraph (ContractionTree)
import Janus.Tensor.Custom (KernelPrimSpec (..), PrimPurity (..))
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder,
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
    nameOf,
    sinkName,
    sinkScope,
    unsafeAdvanceScope,
    unsafeFreshBinderIn,
    withDistinctExt,
    withFresh,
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
    mkGuardedAffine,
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
import Janus.Tensor.Index (DimEnv, IxIso (..), IxKind (..), IxMorph (..), SIx (..), eqSIx, isOrdinalIdentityIso, sixEvalSize)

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
          else pruneDeadBinds bs1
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

    resolveInvExpr ::
      forall m b.
      (TensorScalar b) =>
      IM.IntMap (SomeInvScalar l) ->
      IS.IntSet ->
      RawExpr m b ->
      Maybe (RawExpr m b)
    resolveInvExpr invMap boundSc = goE
      where
        goE :: forall s c. (TensorScalar c) => RawExpr s c -> Maybe (RawExpr s c)
        goE = \case
          e@(ELit {}) -> Just e
          e@(EShapeSize {}) -> Just e
          e@(EScalarVar _ v _)
            | IS.member (nameId v) boundSc -> Just e
            | otherwise ->
                case IM.lookup (nameId v) invMap of
                  Just (SomeInvScalar (rhs :: RawExpr l r))
                    | Just Refl <- eqT @c @r -> Just (unsafeCoerce rhs)
                  _ -> Nothing
          EOrd _ ix -> mkOrd <$> goIx ix
          EUnOp _ op x -> mkUnOp op <$> goE x
          EBinOp _ op x y -> mkBinOp op <$> goE x <*> goE y
          ECmp _ op x y -> mkCmp op <$> goE x <*> goE y
          ESelect _ c t f -> mkSelect <$> goE c <*> goE t <*> goE f
          EIf _ c t f -> mkIf <$> goE c <*> goE t <*> goE f
          ELet _ b rhs body ->
            mkLet b <$> goE rhs <*> resolveInvExpr invMap (IS.insert (binderId b) boundSc) body
          ECast _ x -> mkCast <$> goE x
          ERealPart _ x -> mkRealPart <$> goE x
          EImagPart _ x -> mkImagPart <$> goE x
          EMkComplex _ r i -> mkMkComplex <$> goE r <*> goE i
          EIndex _ n ix -> mkIndex n <$> goIx ix
          EReduce _ m s b body -> mkReduce m s b <$> goE body
          EScalarPrim _ sp args -> mkScalarPrim sp <$> goH args
          EAnnotate _ at x -> mkAnnotateExpr at <$> goE x
          EReadSTRef {} -> Nothing
          EReadMTab _ t s ix -> mkReadMTab t s <$> goIx ix
          ERunSTScalar {} -> Nothing
          EGuardedAffine {} -> Nothing

        goH :: forall s ts. HExprArgs s ts -> Maybe (HExprArgs s ts)
        goH HANil = Just HANil
        goH (HACons e rest) = HACons <$> goE e <*> goH rest

        goIx :: forall s k. RawIx s k -> Maybe (RawIx s k)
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

    maxIdExpr :: forall m c. RawExpr m c -> Int
    maxIdExpr = \case
      EScalarVar _ v _ -> nameId v
      EOrd _ ix -> maxIdIx ix
      EUnOp _ _ x -> maxIdExpr x
      EBinOp _ _ x y -> max (maxIdExpr x) (maxIdExpr y)
      ECmp _ _ x y -> max (maxIdExpr x) (maxIdExpr y)
      ESelect _ c t f -> max (maxIdExpr c) (max (maxIdExpr t) (maxIdExpr f))
      EIf _ c t f -> max (maxIdExpr c) (max (maxIdExpr t) (maxIdExpr f))
      ELet _ b r bd -> max (nameId (nameOf b)) (max (maxIdExpr r) (maxIdExpr bd))
      ECast _ x -> maxIdExpr x
      ERealPart _ x -> maxIdExpr x
      EImagPart _ x -> maxIdExpr x
      EMkComplex _ r i -> max (maxIdExpr r) (maxIdExpr i)
      EIndex _ _ ix -> maxIdIx ix
      EReduce _ _ _ b bd -> max (nameId (nameOf b)) (maxIdExpr bd)
      EScalarPrim _ _ args -> maxIdH args
      EAnnotate _ _ x -> maxIdExpr x
      EReadMTab _ _ _ ix -> maxIdIx ix
      EGuardedAffine _ _ ix b bd -> max (nameId (nameOf b)) (max (maxIdIx ix) (maxIdExpr bd))
      _ -> 0

    maxIdH :: forall m ts. HExprArgs m ts -> Int
    maxIdH HANil = 0
    maxIdH (HACons e r) = max (maxIdExpr e) (maxIdH r)

    maxIdIx :: forall m k. RawIx m k -> Int
    maxIdIx = \case
      RIxVar v _ -> nameId v
      RIxPair a b -> max (maxIdIx a) (maxIdIx b)
      RIxFst p -> maxIdIx p
      RIxSnd p -> maxIdIx p
      RIxInL _ a -> maxIdIx a
      RIxInR _ b -> maxIdIx b
      RIxTag _ a -> maxIdIx a
      RIxUntag a -> maxIdIx a
      RIxApplyIso _ a -> maxIdIx a
      RIxApplyPrism _ a -> maxIdIx a
      RIxFromOrd _ e -> maxIdExpr e
      RIxConst {} -> 0

    buildPatch ::
      forall a.
      (TensorScalar a) =>
      Digest ->
      Bool ->
      (Int, SparsePatchSpec dst a) ->
      SomeSparsePatch
    buildPatch dig baseIsZero (idx, SparsePatchSpec {spsParamShape = pSh, spsParamElems = pEl, spsParamVar = (pVar :: Name IxR lP), spsTargetIx = tIx, spsGuard = mG, spsValExpr = vE}) =
      let mode = if baseIsZero && idx == 0 then PatchAssign else PatchAddAssign
          maxUsed = max (nameId pVar) (max (maxIdIx tIx) (max (maxIdExpr vE) (maybe 0 maxIdExpr mG)))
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

    pruneDeadBinds :: [SomeClusterBinding l] -> [SomeClusterBinding l]
    pruneDeadBinds = fst . foldr pruneStep ([], IS.empty)
      where
        pruneStep b@(SomeClusterBinding _ sVar isMan _ _ ex) (acc, usedSc) =
          let sv = nameId sVar
           in if isMan || IS.member sv usedSc
                then (b : acc, IS.union (IS.delete sv usedSc) (esFreeSc (analyzeExprSummary Map.empty ex)))
                else (acc, usedSc)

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

mkClusterContract ::
  (TensorScalar a, Distinct l, DExt VoidS l) =>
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
mkClusterContract sc cid dig sv man sr spec tr outEl eB ixV prols post0 exB =
  let (post', w) = cseBindingsListShallow sc post0
   in ClusterContract cid dig sv man sr spec tr outEl eB ixV prols post' exB [] w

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

-- | All buffer digests read via 'EIndex' / operands / 'STNewMTab' anywhere
-- inside @cl@ (normalized through 'DigestAliases').
clusterRawDeps :: DigestAliases -> FusedCluster -> Set.Set Digest
clusterRawDeps aliases cl =
  case cl of
    ClusterFor {cfBindings = bs, cfSparsePatches = patches} ->
      foldMap bindingDeps bs <> foldMap patchDeps patches
    ClusterRowLocal {crlSteps = stps} -> foldMap (foldMap bindingDeps . rlsBindings) stps
    ClusterScanSeq {cssSteps = steps} -> foldMap stepDeps steps
    ClusterAssocScan {casPreBindings = pre, casInputExpr = inpE, casPostBindings = post, casPostUnpack = mUnp} ->
      foldMap bindingDeps pre <> exprDeps inpE <> foldMap bindingDeps post <> maybe Set.empty (\(_, _, ubs) -> foldMap bindingDeps ubs) mUnp
    ClusterScatter {cscPreBindings = pre, cscScatters = scs} ->
      foldMap bindingDeps pre <> foldMap scatterDeps scs
    ClusterContract {ccSpec = spec, ccLeafPrologues = prols, ccPostBindings = post, ccSparsePatches = patches} ->
      let opDeps =
            foldMap
              ( \(eid, ContractOperand opN _) ->
                  case IM.lookup eid prols of
                    Just (SomeLeafPrologue _ _ e _) -> exprDeps e
                    Nothing -> nodeDep opN
              )
              (zip [0 ..] (csOperands spec))
       in opDeps <> foldMap bindingDeps post <> foldMap patchDeps patches
    ClusterRunAccum {craProgram = AccumProgram stms} ->
      foldMap accStmtDeps stms
    ClusterRunST {crstProgram = STProgram stms _, crstInlinedInits = inits, crstPostBindings = post} ->
      foldMap (stStmtDeps inits) stms <> foldMap bindingDeps post
    ClusterRunSTMulti {crsmCall = STMultiCall _ stms _, crsmInlinedInits = inits} ->
      foldMap (stStmtDeps inits) stms
    ClusterKernelPrim {ckpCall = call, ckpArgPrologues = argProls} ->
      hNodeDepsWithProls argProls 0 (kcArgs call)
    ClusterIterate {citCtxNodes = ctxs, citInitNode = initN} ->
      hNodeDepsWithProls IM.empty 0 ctxs <> nodeDep initN
  where
    aliasMem d = resolveDigestKey aliases d /= d

    nodeDep :: forall m k b. RawNode m k b -> Set.Set Digest
    nodeDep = \case
      NInput {} -> Set.empty
      NAnnotate d _ inner | aliasMem d -> nodeDep inner
      NReindex d (MorphIso iso) inner | isOrdinalIdentityIso iso && aliasMem d -> nodeDep inner
      n -> Set.singleton (resolveDigestKey aliases (rawNodeDigest n))

    bindingDeps :: SomeClusterBinding l -> Set.Set Digest
    bindingDeps (SomeClusterBinding {cbExpr = e}) = exprDeps e

    patchDeps :: SomeSparsePatch -> Set.Set Digest
    patchDeps (SomeSparsePatch {spTargetIx = tIx, spGuard = mG, spValExpr = vE}) =
      ixDeps tIx <> maybe Set.empty exprDeps mG <> exprDeps vE

    stepDeps :: SeqScanStep l -> Set.Set Digest
    stepDeps (SeqStepBind b) = bindingDeps b
    stepDeps (SeqStepScan s) = scanDeps s

    scanDeps :: SomeSeqScanOp l -> Set.Set Digest
    scanDeps (SomeSeqScan {ssInitExpr = iE, ssInputExpr = xE, ssStepExpr = sE}) =
      exprDeps iE <> exprDeps xE <> exprDeps sE
    scanDeps (SomeSeqAssocScan {sasInputExpr = xE}) = exprDeps xE

    scatterDeps :: SomeScatterOp l -> Set.Set Digest
    scatterDeps (SomeScatterOp {scDstIx = ix, scValExpr = vE}) =
      ixDeps ix <> exprDeps vE

    hNodeDepsWithProls :: IM.IntMap SomeKernelArgPrologue -> Int -> HNodeArgs m specs -> Set.Set Digest
    hNodeDepsWithProls _ _ HNNil = Set.empty
    hNodeDepsWithProls prols idx (HNCons n rest) =
      let thisDep = case IM.lookup idx prols of
            Just (SomeKernelArgPrologue _ _ e _ _) -> exprDeps e
            Nothing -> nodeDep n
       in thisDep <> hNodeDepsWithProls prols (idx + 1) rest

    hExprDeps :: HExprArgs m ts -> Set.Set Digest
    hExprDeps HANil = Set.empty
    hExprDeps (HACons e rest) = exprDeps e <> hExprDeps rest

    ixDeps :: RawIx m k -> Set.Set Digest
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

    exprDeps :: RawExpr m b -> Set.Set Digest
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
      EMkComplex _ r im -> exprDeps r <> exprDeps im
      EIndex _ n ix -> nodeDep n <> ixDeps ix
      EReduce _ _ _ _ body -> exprDeps body
      EScalarPrim _ _ args -> hExprDeps args
      EAnnotate _ _ x -> exprDeps x
      EReadSTRef {} -> Set.empty
      EReadMTab _ _ _ ix -> ixDeps ix
      ERunSTScalar _ (STProgram stms (RawExprS r)) ->
        foldMap (stStmtDeps IM.empty) stms <> exprDeps r
      EGuardedAffine _ _ ix _ body -> ixDeps ix <> exprDeps body

    accStmtDeps :: AccumStmt m k b -> Set.Set Digest
    accStmtDeps = \case
      AccumWrite ix e -> ixDeps ix <> exprDeps e
      AccumParFor _ _ body -> foldMap accStmtDeps body
      AccumWhen c body -> exprDeps c <> foldMap accStmtDeps body

    sliceDeps :: STMTabSlice m b -> Set.Set Digest
    sliceDeps s =
      foldMap exprDeps [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    stStmtDeps :: IM.IntMap SomeSTInit -> STStmt m -> Set.Set Digest
    stStmtDeps inits = \case
      STNewRef _ e -> exprDeps e
      STWriteRef _ e -> exprDeps e
      STNewMTab tid _ n ->
        case IM.lookup (nameId tid) inits of
          Just (SomeSTInit _ _ e _) -> exprDeps e
          Nothing -> nodeDep n
      STWriteMTab _ _ ix e -> ixDeps ix <> exprDeps e
      STAtomicAddMTab _ _ ix e -> ixDeps ix <> exprDeps e
      STFor _ _ body -> foldMap (stStmtDeps inits) body
      STWhile c body -> exprDeps c <> foldMap (stStmtDeps inits) body
      STWhen c body -> exprDeps c <> foldMap (stStmtDeps inits) body
      STParFor _ _ body -> foldMap (stStmtDeps inits) body
      STReduce _ _ _ body _ -> exprDeps body
      STContractUpdate _ _ sA sB sC _ -> sliceDeps sA <> sliceDeps sB <> sliceDeps sC

-- | Collect all external 'NInput' tensor names directly referenced by a cluster.
clusterInputNames :: DigestAliases -> FusedCluster -> Set.Set Text.Text
clusterInputNames aliases = \case
  ClusterFor {cfBindings = bs, cfSparsePatches = patches} ->
    foldMap bindingIns bs <> foldMap patchIns patches
  ClusterRowLocal {crlSteps = stps} -> foldMap (foldMap bindingIns . rlsBindings) stps
  ClusterScanSeq {cssSteps = steps} -> foldMap stepIns steps
  ClusterAssocScan {casPreBindings = pre, casInputExpr = inpE, casPostBindings = post, casPostUnpack = mUnp} ->
    foldMap bindingIns pre <> exprIns inpE <> foldMap bindingIns post <> maybe Set.empty (\(_, _, ubs) -> foldMap bindingIns ubs) mUnp
  ClusterScatter {cscPreBindings = pre, cscScatters = scs} ->
    foldMap bindingIns pre <> foldMap scatterIns scs
  ClusterContract {ccSpec = spec, ccLeafPrologues = prols, ccPostBindings = post, ccSparsePatches = patches} ->
    let opIns =
          foldMap
            ( \(eid, ContractOperand opN _) ->
                case IM.lookup eid prols of
                  Just (SomeLeafPrologue _ _ e _) -> exprIns e
                  Nothing -> nodeIns opN
            )
            (zip [0 ..] (csOperands spec))
     in opIns <> foldMap bindingIns post <> foldMap patchIns patches
  ClusterRunAccum {craProgram = AccumProgram stms} ->
    foldMap accStmtIns stms
  ClusterRunST {crstProgram = STProgram stms _, crstInlinedInits = inits, crstPostBindings = post} ->
    foldMap (stStmtIns inits) stms <> foldMap bindingIns post
  ClusterRunSTMulti {crsmCall = STMultiCall _ stms _, crsmInlinedInits = inits} ->
    foldMap (stStmtIns inits) stms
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
    aliasMem d = resolveDigestKey aliases d /= d

    nodeIns :: forall m k b. RawNode m k b -> Set.Set Text.Text
    nodeIns = \case
      NInput _ nm _ -> Set.singleton nm
      NAnnotate d _ inner | aliasMem d -> nodeIns inner
      NReindex d (MorphIso iso) inner | isOrdinalIdentityIso iso && aliasMem d -> nodeIns inner
      _ -> Set.empty

    bindingIns :: SomeClusterBinding l -> Set.Set Text.Text
    bindingIns (SomeClusterBinding {cbExpr = e}) = exprIns e

    patchIns :: SomeSparsePatch -> Set.Set Text.Text
    patchIns (SomeSparsePatch {spTargetIx = tIx, spGuard = mG, spValExpr = vE}) =
      ixIns tIx <> maybe Set.empty exprIns mG <> exprIns vE

    stepIns :: SeqScanStep l -> Set.Set Text.Text
    stepIns (SeqStepBind b) = bindingIns b
    stepIns (SeqStepScan s) = scanIns s

    scanIns :: SomeSeqScanOp l -> Set.Set Text.Text
    scanIns (SomeSeqScan {ssInitExpr = iE, ssInputExpr = xE, ssStepExpr = sE}) =
      exprIns iE <> exprIns xE <> exprIns sE
    scanIns (SomeSeqAssocScan {sasInputExpr = xE}) = exprIns xE

    scatterIns :: SomeScatterOp l -> Set.Set Text.Text
    scatterIns (SomeScatterOp {scDstIx = ix, scValExpr = vE}) =
      ixIns ix <> exprIns vE

    hNodeIns :: IM.IntMap SomeKernelArgPrologue -> Int -> HNodeArgs m specs -> Set.Set Text.Text
    hNodeIns _ _ HNNil = Set.empty
    hNodeIns prols idx (HNCons n rest) =
      let thisIn = case IM.lookup idx prols of
            Just (SomeKernelArgPrologue _ _ e _ _) -> exprIns e
            Nothing -> nodeIns n
       in thisIn <> hNodeIns prols (idx + 1) rest

    hExprIns :: HExprArgs m ts -> Set.Set Text.Text
    hExprIns HANil = Set.empty
    hExprIns (HACons e rest) = exprIns e <> hExprIns rest

    ixIns :: RawIx m k -> Set.Set Text.Text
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

    exprIns :: RawExpr m b -> Set.Set Text.Text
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
      EMkComplex _ r im -> exprIns r <> exprIns im
      EIndex _ n ix -> nodeIns n <> ixIns ix
      EReduce _ _ _ _ body -> exprIns body
      EScalarPrim _ _ args -> hExprIns args
      EAnnotate _ _ x -> exprIns x
      EReadSTRef {} -> Set.empty
      EReadMTab _ _ _ ix -> ixIns ix
      ERunSTScalar _ (STProgram stms (RawExprS r)) ->
        foldMap (stStmtIns IM.empty) stms <> exprIns r
      EGuardedAffine _ _ ix _ body -> ixIns ix <> exprIns body

    accStmtIns :: AccumStmt m k b -> Set.Set Text.Text
    accStmtIns = \case
      AccumWrite ix e -> ixIns ix <> exprIns e
      AccumParFor _ _ body -> foldMap accStmtIns body
      AccumWhen c body -> exprIns c <> foldMap accStmtIns body

    sliceIns :: STMTabSlice m b -> Set.Set Text.Text
    sliceIns s =
      foldMap exprIns [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    stStmtIns :: IM.IntMap SomeSTInit -> STStmt m -> Set.Set Text.Text
    stStmtIns inits = \case
      STNewRef _ e -> exprIns e
      STWriteRef _ e -> exprIns e
      STNewMTab tid _ n ->
        case IM.lookup (nameId tid) inits of
          Just (SomeSTInit _ _ e _) -> exprIns e
          Nothing -> nodeIns n
      STWriteMTab _ _ ix e -> ixIns ix <> exprIns e
      STAtomicAddMTab _ _ ix e -> ixIns ix <> exprIns e
      STFor _ _ body -> foldMap (stStmtIns inits) body
      STWhile c body -> exprIns c <> foldMap (stStmtIns inits) body
      STWhen c body -> exprIns c <> foldMap (stStmtIns inits) body
      STParFor _ _ body -> foldMap (stStmtIns inits) body
      STReduce _ _ _ body _ -> exprIns body
      STContractUpdate _ _ sA sB sC _ -> sliceIns sA <> sliceIns sB <> sliceIns sC

clusterIsPureForRemat :: FusedCluster -> Bool
clusterIsPureForRemat = \case
  ClusterKernelPrim {ckpCall = call} -> kpPurity (kcSpec call) == PrimPure
  _ -> True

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

--------------------------------------------------------------------------------
-- 6. Fused 2D Tiled Transpose Matcher (Foil-Safe, Zero Magic Offsets!)
--------------------------------------------------------------------------------

data FusedSwap2DMatch (l :: S) where
  FusedSwap2DMatch ::
    (TensorScalar a, DExt l l') =>
    { fsmRows :: !Int,
      fsmCols :: !Int,
      fsmSrcVar :: !(Name IxR l'),
      fsmSrcExpr :: !(RawExpr l' a),
      fsmDigest :: !Digest,
      fsmScalarVar :: !(Name ScR l),
      fsmManifest :: !Bool,
      fsmPostBindings :: ![SomeClusterBinding l]
    } ->
    FusedSwap2DMatch l

matchFusedSwap2D ::
  forall l i.
  (DExt VoidS l) =>
  DimEnv ->
  SIx i ->
  Name IxR l ->
  [SomeClusterBinding l] ->
  Maybe (FusedSwap2DMatch l)
matchFusedSwap2D dEnv sh ixVar = \case
  (SomeClusterBinding dig0 sVar0 man0 _ _ expr0 : postBs) ->
    case sh of
      SIxProd sa sb ->
        let cols = sixEvalSize dEnv sa
            rows = sixEvalSize dEnv sb
            srcSh = SIxProd sb sa
         in if rows >= 16 && cols >= 16
              then
                let maxV = max (nameId ixVar) (max (nameId sVar0) (maxExprId expr0))
                    scL = unsafeAdvanceScope (sinkScope emptyScope :: Scope l) (maxV + 1)
                 in withDistinctExt (dExtFromVoid @l) $
                      withFresh scL $ \bSrc _ ->
                        let srcVar = nameOf bSrc
                         in case rewriteExprSwap sa sb srcSh srcVar (sinkExpr expr0) of
                              Just (exprSrc, True) ->
                                Just (FusedSwap2DMatch rows cols srcVar exprSrc dig0 sVar0 man0 postBs)
                              _ -> Nothing
              else Nothing
      _ -> Nothing
  _ -> Nothing
  where
    maxExprId :: RawExpr l t -> Int
    maxExprId e =
      let s = analyzeExprSummary Map.empty e
       in maximum (0 : IS.toList (esFreeIx s) <> IS.toList (esFreeSc s))

    ixVarId = nameId ixVar

    rewriteExprSwap ::
      forall l' a b c.
      SIx a ->
      SIx b ->
      SIx (IxProd b a) ->
      Name IxR l' ->
      RawExpr l' c ->
      Maybe (RawExpr l' c, Bool)
    rewriteExprSwap sa sb srcSh srcVar = case dExtRefl @l' of Ext -> goE
      where
        goE :: forall m t. (DExt l' m) => RawExpr m t -> Maybe (RawExpr m t, Bool)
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
          ELet _ b rhs body -> do
            (r', h1) <- goE rhs
            (b', h2) <- goEUnder b body
            Just (mkLet b r' b', h1 || h2)
          ECast _ x -> (\(x', h) -> (mkCast x', h)) <$> goE x
          ERealPart _ x -> (\(x', h) -> (mkRealPart x', h)) <$> goE x
          EImagPart _ x -> (\(x', h) -> (mkImagPart x', h)) <$> goE x
          EMkComplex _ r im -> do
            (r', h1) <- goE r
            (i', h2) <- goE im
            Just (mkMkComplex r' i', h1 || h2)
          EIndex _ n ix -> (\(ix', h) -> (mkIndex n ix', h)) <$> goIx ix
          EReduce _ m s b body ->
            (\(b', h) -> (mkReduce m s b b', h)) <$> goEUnder b body
          EScalarPrim _ spec args -> (\(a', h) -> (mkScalarPrim spec a', h)) <$> goH args
          EAnnotate _ attrs x -> (\(x', h) -> (mkAnnotateExpr attrs x', h)) <$> goE x
          e@(EReadSTRef {}) -> Just (e, False)
          EReadMTab _ tid s ix -> (\(ix', h) -> (mkReadMTab tid s ix', h)) <$> goIx ix
          ERunSTScalar {} -> Nothing
          EGuardedAffine _ aff ix b body -> do
            (ix', h1) <- goIx ix
            (b', h2) <- goEUnder b body
            Just (mkGuardedAffine aff ix' b b', h1 || h2)

        goEUnder :: forall r m m2 t. (DExt l' m) => NameBinder r m m2 -> RawExpr m2 t -> Maybe (RawExpr m2 t, Bool)
        goEUnder b body =
          case dExtTrans (Ext @l' @m) (binderExt b) of
            Ext -> goE body

        goH :: (DExt l' m) => HExprArgs m ts -> Maybe (HExprArgs m ts, Bool)
        goH HANil = Just (HANil, False)
        goH (HACons e rest) = do
          (e', h1) <- goE e
          (r', h2) <- goH rest
          Just (HACons e' r', h1 || h2)

        goIx :: forall m k. (DExt l' m) => RawIx m k -> Maybe (RawIx m k, Bool)
        goIx = \case
          ix@(RIxVar v _) ->
            if nameId v == ixVarId then Nothing else Just (ix, False)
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
                | nameId v == ixVarId,
                  Just Refl <- eqSIx sa sa',
                  Just Refl <- eqSIx sb sb' ->
                    Just (RIxVar (sinkName srcVar) srcSh, True)
              _ -> (\(x', h) -> (RIxApplyIso iso x', h)) <$> goIx inner
          RIxApplyPrism pr inner -> (\(x', h) -> (RIxApplyPrism pr x', h)) <$> goIx inner
          RIxFromOrd s e -> (\(e', h) -> (RIxFromOrd s e', h)) <$> goE e

--------------------------------------------------------------------------------
-- 7. Galois Disjoint-Slice DPS, Pruning & Foil-Safe Sibling CSE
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

-- | Fixed-point backward dead-cluster elimination and manifest pruning.
pruneDeadClusterManifests ::
  DigestAliases ->
  Set.Set Digest ->
  [FusedCluster] ->
  [FusedCluster]
pruneDeadClusterManifests aliases outDigs clusters0 =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outDigs
      mustKeepImpure = \case
        ClusterKernelPrim {ckpCall = call} -> kpPurity (kcSpec call) /= PrimPure
        _ -> False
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
      pruneDeadForBinds :: [SomeClusterBinding l] -> [SomeClusterBinding l]
      pruneDeadForBinds = fst . foldr step ([], IS.empty)
        where
          step b@(SomeClusterBinding _ sVar isMan _ _ ex) (acc, usedSc) =
            let sv = nameId sVar
             in if isMan || IS.member sv usedSc
                  then (b : acc, IS.union (IS.delete sv usedSc) (esFreeSc (analyzeExprSummary Map.empty ex)))
                  else (acc, usedSc)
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
          let bs' = pruneDeadForBinds (map pruneBind bs)
              patches' = filter (isLive . spTargetDigest) patches
           in ClusterFor cid sh nEl ixV bs' patches' w
        ClusterScanSeq cid sh nEl ixV ss w ->
          ClusterScanSeq cid sh nEl ixV (map pruneStep ss) w
        ClusterAssocScan cid mon sh nEl ixV pre inE d sV m eB post mUnp ex w ->
          let post' = map pruneBind post
              mUnp' = fmap (\(k, v, ubs) -> (k, v, map pruneBind ubs)) mUnp
              m' = m && (isLive d || (null post' && maybe True (const False) mUnp'))
           in ClusterAssocScan cid mon sh nEl ixV (map pruneBind pre) inE d sV m' eB post' mUnp' ex w
        ClusterScatter cid sh nEl ixV pre ops w ->
          ClusterScatter cid sh nEl ixV (map pruneBind pre) ops w
        ClusterContract cid d sV m sr spec tr oEl eB ixV prols post ex patches w ->
          let post' = map pruneBind post
              patches' = filter (isLive . spTargetDigest) patches
              m' = m && (isLive d || null post')
           in ClusterContract cid d sV m' sr spec tr oEl eB ixV prols post' ex patches' w
        ClusterRunST cid p d sV m sh nEl eB prog inits ixV post ex w ->
          let post' = map pruneBind post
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
                      -- ALL free AND bound expression vars so newly hoisted
                      -- sibling-CSE variables can never be captured by an inner
                      -- ELet / EReduce / EGuardedAffine binder.
                      maxVarIx :: forall k0 k. RawIx k0 k -> Int
                      maxVarIx = \case
                        RIxVar v _ -> nameId v
                        RIxPair a b -> max (maxVarIx a) (maxVarIx b)
                        RIxFst p -> maxVarIx p
                        RIxSnd p -> maxVarIx p
                        RIxInL _ a -> maxVarIx a
                        RIxInR _ b -> maxVarIx b
                        RIxTag _ a -> maxVarIx a
                        RIxUntag a -> maxVarIx a
                        RIxApplyIso _ a -> maxVarIx a
                        RIxApplyPrism _ a -> maxVarIx a
                        RIxFromOrd _ e -> maxVarE e
                        RIxConst {} -> 0
                      maxVarH :: forall k0 ts. HExprArgs k0 ts -> Int
                      maxVarH HANil = 0
                      maxVarH (HACons e r) = max (maxVarE e) (maxVarH r)
                      maxVarE :: forall k0 c. RawExpr k0 c -> Int
                      maxVarE = \case
                        EScalarVar _ v _ -> nameId v
                        EOrd _ ix -> maxVarIx ix
                        EUnOp _ _ x -> maxVarE x
                        EBinOp _ _ x y -> max (maxVarE x) (maxVarE y)
                        ECmp _ _ x y -> max (maxVarE x) (maxVarE y)
                        ESelect _ c t f -> max (maxVarE c) (max (maxVarE t) (maxVarE f))
                        EIf _ c t f -> max (maxVarE c) (max (maxVarE t) (maxVarE f))
                        ELet _ b r bd -> max (nameId (nameOf b)) (max (maxVarE r) (maxVarE bd))
                        ECast _ x -> maxVarE x
                        ERealPart _ x -> maxVarE x
                        EImagPart _ x -> maxVarE x
                        EMkComplex _ r im -> max (maxVarE r) (maxVarE im)
                        EIndex _ _ ix -> maxVarIx ix
                        EReduce _ _ _ b bd -> max (nameId (nameOf b)) (maxVarE bd)
                        EScalarPrim _ _ args -> maxVarH args
                        EAnnotate _ _ x -> maxVarE x
                        EGuardedAffine _ _ ix b bd -> max (nameId (nameOf b)) (max (maxVarIx ix) (maxVarE bd))
                        _ -> 0
                      maxUsed =
                        maximum
                          ( 0
                              : [ max (nameId sVar) (maxVarE ex)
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
  let maxId = maximum (nameId ixVar : [nameId sVar | SomeClusterBinding _ sVar _ _ _ _ <- bs])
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
          preClusters = [cl | (idx, cl) <- cls, IS.member idx invFinal]
          loopClusters = [cl | (idx, cl) <- cls, not (IS.member idx invFinal)]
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
                  preOnlySlots =
                    Map.map shiftSlot $
                      Map.filterWithKey (\d _ -> Set.member d preDigs && not (Set.member d pinnedDigs)) (cpSlots cplan)
                  loopOwnSlots =
                    Map.map shiftSlot $
                      Map.filterWithKey (\d _ -> not (Set.member d preDigs)) (cpSlots cplan)
                  preSlots = Map.union pinnedSlots preOnlySlots
                  loopSlots = Map.union pinnedSlots loopOwnSlots
                  slotPeak mp = foldl' (\acc sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)) 0 (Map.elems mp)
                  preSlotPeak = align64 (slotPeak preSlots)
                  loopSlotPeak = align64 (slotPeak loopSlots)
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

assignClusterWaves :: DigestAliases -> [FusedCluster] -> [(Int, FusedCluster)]
assignClusterWaves aliases cls = assignW cls Map.empty Map.empty []
  where
    resolveA = resolveDigestKey aliases
    clusterPtInfo rDigs = \case
      ClusterFor _ _ nElems ixVar bs patches _ | nElems > 1 && null patches ->
        let locSet =
              Set.filter
                (\d -> all (\(SomeClusterBinding _ _ _ _ _ e) -> exprReadsDigestOnlyAtVar aliases d ixVar e) bs)
                rDigs
         in Just (nElems, locSet)
      ClusterContract {ccOutElems = nOut, ccSparsePatches = patches} | nOut > 1 && null patches ->
        Just (nOut, Set.empty)
      _ -> Nothing
    assignW [] _ _ acc = reverse acc
    assignW (cl : rest) defInfo readW acc =
      let rDigs = Set.map resolveA (clusterRawDeps aliases cl)
          wDigs = Set.fromList [resolveA d | (d, _, _) <- clusterManifestOutputs cl]
          mPt = clusterPtInfo rDigs cl
          wRaw =
            foldl'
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
          wWaw = foldl' (\best d -> maybe best (\(dw, _) -> max best (dw + 1)) (Map.lookup d defInfo)) wRaw (Set.toList wDigs)
          w = foldl' (\best d -> maybe best (\rw -> max best (rw + 1)) (Map.lookup d readW)) wWaw (Set.toList wDigs)
          mOutN = fmap fst mPt
          defInfo' = foldl' (\m d -> Map.insert d (w, mOutN) m) defInfo (Set.toList wDigs)
          readW' = foldl' (\m d -> Map.insertWith max d w m) readW (Set.toList rDigs)
       in assignW rest defInfo' readW' ((w, cl) : acc)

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
repackClusterPlanWavefront dEnv cp
  | not (IM.null (cpStepSlots cp)) = cp
  | otherwise =
      let aliases = cpAliases cp
          resolveA = resolveDigestKey aliases
          repackPinnedLoop pinnedDigs lp
            | not (IM.null (cpStepSlots lp)) = lp
            | otherwise =
                let lpAliases = cpAliases lp
                    resolveL = resolveDigestKey lpAliases
                    pinnedSlots = Map.restrictKeys (cpSlots lp) pinnedDigs
                    ownSlots0 = Map.withoutKeys (cpSlots lp) pinnedDigs
                    pinnedPeak =
                      align64 $
                        foldl' (\acc sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)) 0 (Map.elems pinnedSlots)
                    wavedL = assignClusterWaves lpAliases (cpClusters lp)
                    lastUseL =
                      foldl'
                        ( \m (w, cl) ->
                            let rDigs = Set.map resolveL (clusterRawDeps lpAliases cl)
                                wDigs = Set.fromList [resolveL d | (d, _, _) <- clusterManifestOutputs cl]
                             in foldl' (\m2 d -> Map.insertWith max d w m2) m (Set.toList (Set.union rDigs wDigs))
                        )
                        Map.empty
                        wavedL
                    collectL [] _ acc = reverse acc
                    collectL ((w, cl) : rest) seen acc =
                      let outs = [resolveL d | (d, _, _) <- clusterManifestOutputs cl]
                          (seen', acc') =
                            foldl'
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
                            indexedWavedL = sortOn (fst . snd) (zip [0 :: Int ..] wavedL)
                            sortedWavedL = map snd indexedWavedL
                            remappedStepSchedsL =
                              Map.fromList
                                [ (StepIdx newIdx, sched)
                                  | (newIdx, (oldIdx, _)) <- zip [0 :: Int ..] indexedWavedL,
                                    Just sched <- [Map.lookup (StepIdx oldIdx) (cpStepSchedules lp)]
                                ]
                            (exOffsL, maxWaveExL) = packPerWaveExtraOffsets (pinnedPeak + ownPeak) sortedWavedL
                            totSc = align64 (pinnedPeak + ownPeak + maxWaveExL)
                         in lp
                              { cpClusters = map snd sortedWavedL,
                                cpSlots = allSlots',
                                cpExtraOffsets = exOffsL,
                                cpStepSchedules = remappedStepSchedsL,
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
          indexedWaved = sortOn (fst . snd) (zip [0 :: Int ..] waved)
          sortedWaved = map snd indexedWaved
          remappedStepScheds =
            Map.fromList
              [ (StepIdx newIdx, sched)
                | (newIdx, (oldIdx, _)) <- zip [0 :: Int ..] indexedWaved,
                  Just sched <- [Map.lookup (StepIdx oldIdx) (cpStepSchedules cp)]
              ]
          (finalClusters, finalSlots, finalInterPeak, finalExtraOffs, finalExtraPeak, finalStepScheds) =
            if Map.size slotMap == Map.size (cpSlots cp)
              then
                let (exOffs, maxWaveEx) = packPerWaveExtraOffsets interPeak sortedWaved
                 in (map snd sortedWaved, slotMap, interPeak, exOffs, maxWaveEx, remappedStepScheds)
              else
                let ip = foldl' (\acc sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)) 0 (Map.elems (cpSlots cp))
                    maxEx = foldl' max 0 (map clusterExtraScratchBytes cls')
                 in (cls', cpSlots cp, ip, cpExtraOffsets cp, maxEx, cpStepSchedules cp)
          totalScratch = align64 (finalInterPeak + finalExtraPeak)
       in cp
            { cpClusters = finalClusters,
              cpSlots = finalSlots,
              cpExtraOffsets = finalExtraOffs,
              cpStepSchedules = finalStepScheds,
              cpScratchBytes = max totalScratch (cpScratchBytes cp),
              cpIsWavePacked = True
            }
