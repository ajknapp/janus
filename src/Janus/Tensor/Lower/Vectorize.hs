{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | General backend-parametric vectorization, N-D access-stride conflict
-- tiling, and 1D stencil halo-tiling analyses and emitters for 'ClusterFor'.
--
-- Powers both "Janus.Tensor.Lower.CPU" (AVX-512 \/ AVX2 \/ SSE2 + SLEEF SIMD
-- transcendentals + L1 stack tiling) and "Janus.Tensor.Lower.CUDA" (128-bit
-- @float4@ \/ @double2@ vectorized memory loads\/stores + @__shared__@ tiling)
-- from a single tagless-final IR analyzer and emitter.
module Janus.Tensor.Lower.Vectorize
  ( -- * General ClusterFor SIMD Vectorizer (CPU & CUDA)
    VecScalarKind (..),
    LayoutVecCap (..),
    layoutVecCapOf,
    stridedPhysOrdE,
    VecPlan (..),
    VecCallbacks (..),
    analyzeClusterForVec,
    emitClusterForVecStep,

    -- * Static Small Outer-Axis Unswitching (Per-Channel Branch Specialization)
    OuterUnswitchPlan (..),
    analyzeOuterUnswitch,

    -- * General N-D Access-Stride Conflict Tiler (2D, 3D Batched, 4D Attention)
    TiledPermuteNDMatch (..),
    matchTiledPermuteND,

    -- * 1D & 2D Stencil Halo Tilers (Conv1D / window1DTab / Periodic 2D Stencils)
    Stencil1DMatch (..),
    matchStencil1D,
    Stencil2DPlane (..),
    Stencil2DMatch (..),
    matchStencil2D,

    -- * Top-Level Inner Reduction Matcher & SIMD Body Emitter (CPU SIMD + CUDA Warp-Shuffle)
    SimdReduceOp (..),
    ReduceVecPlan (..),
    TopReduceLet (..),
    TopReduceMatch (..),
    matchTopReduce,
    analyzeReduceVec,
    checkSingleVecExpr,
    exprUsesSplit,
    emitReduceBodyVecStep,

    -- * KeOps-Style 2D Symbolic Kernel Reduction Matcher (Single-RHS & Multi-RHS Block-CG)
    SKTileSource (..),
    SKMultiRHS (..),
    SymbolicKernel2DMatch (..),
    matchSymbolicKernel2D,
  )
where

import Control.Monad (when)
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Kind (Type)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Ord (Down (..))
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Typeable ((:~:) (Refl), Typeable, eqT)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (sizeOf))
import Unsafe.Coerce (unsafeCoerce)
import GHC.Float (expm1, log1p)
import GHC.TypeNats (KnownNat, SomeNat (..), natVal, someNatVal)
import Janus.Command.Cond (CmdCond (..))
import Janus.Command.Memory (ExpPtr (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (CmdJanus, ExpJanus, withJanusType)
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.SIMD
  ( CmdSIMDMem (..),
    ExpSIMD (..),
    ExpSIMDArith (..),
    ExpSIMDCmp (..),
    ExpSIMDFloat (..),
    ExpSIMDMask (..),
    ExpSIMDVec (..),
    SIMDShape,
  )
import Janus.SPMD.Types (ExpPair)
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.Cluster (SomeClusterBinding (..))
import Janus.Tensor.Compile.Layout
  ( TensorLayout (..),
    decomposeFlatRowMajorE,
    evalLayoutOrdE,
    layoutIsRowMajor,
  )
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
    extendScope,
    nameId,
    nameOf,
    sinkScope,
    unsafeAdvanceScope,
    unsafeNameInScope,
    withDistinctExt,
    withFresh,
  )
import Janus.Tensor.IR
  ( Digest,
    HExprArgs (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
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
    mkSelect,
    mkUnOp,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    sinkExpr,
    sinkIx,
    tryCloseNode,
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxAffine (..),
    IxIso (..),
    IxKind (..),
    IxPrism (..),
    SIx (..),
    eqSIx,
    sixEvalSize,
    sixStaticSize,
  )
import Janus.Tensor.Subst (substSingleSc)
import Janus.Typed (JanusTyped)

--------------------------------------------------------------------------------
-- 1. General ClusterFor SIMD Vectorizability Analyzer & Tagless Emitter
--------------------------------------------------------------------------------

-- | Primary floating-point lane type of a vectorizable 'ClusterFor'.
data VecScalarKind
  = VecFloat
  | VecDouble
  deriving stock (Eq, Ord, Show)

-- | SIMD vectorizability capability of a buffer's physical 'TensorLayout'.
data LayoutVecCap
  = -- | Canonical row-major: contiguous across both flat and inner-row axes.
    LVCContig
  | -- | 'LayoutStrided' with unit physical stride along the innermost logical
    -- axis of length @innerDim@ (e.g., row-padded @[250, 252]@): contiguous
    -- within each inner row @[0, innerDim)@, NOT across flat row boundaries.
    LVCInnerRow !Int
  | -- | Non-unit inner stride or masked/curve layout (Morton, Hilbert, tiled,
    -- transposed, packed triangular): cannot use direct contiguous SIMD loads.
    LVCUnsupported
  deriving stock (Eq, Ord, Show)

-- | Classify a buffer's optional physical layout for SIMD vectorization.
layoutVecCapOf :: Maybe (TensorLayout, [Int]) -> LayoutVecCap
layoutVecCapOf Nothing = LVCContig
layoutVecCapOf (Just (lay, dims))
  | layoutIsRowMajor (length dims) lay = LVCContig
  | LayoutStrided perm _ <- lay,
    let rank = length dims,
    rank >= 1,
    length perm == rank,
    last perm == rank - 1,
    notElem (rank - 1) (init perm) =
      LVCInnerRow (max 1 (last dims))
  | otherwise = LVCUnsupported

-- | Pure embedded physical ordinal mapper for canonical row-major or
-- unit-inner-stride 'LayoutStrided' buffers.
stridedPhysOrdE ::
  forall e.
  (ExpJanus e) =>
  Maybe (TensorLayout, [Int]) ->
  e Int64 ->
  e Int64
stridedPhysOrdE Nothing flatOrd = flatOrd
stridedPhysOrdE (Just (lay, dims)) flatOrd
  | layoutIsRowMajor (length dims) lay = flatOrd
  | otherwise = evalLayoutOrdE dims lay (decomposeFlatRowMajorE dims flatOrd)

-- | Vectorization geometry computed for a 'ClusterFor'.
--
-- When 'vpFlat' is 'True', no expression splits the loop index via
-- @RIxFst@\/@RIxSnd@ and all vectorized buffers are canonical row-major, so the
-- entire flat domain @[0, nElems)@ is vectorized contiguously
-- (@vpOuterDim == 1, vpInnerDim == nElems@). Otherwise the loop is factored
-- into @vpOuterDim@ rows of length @vpInnerDim@, vectorizing along the
-- innermost contiguous axis (enabling SIMD row-broadcasts such as softmax,
-- layer-norm, and row-padded 'LayoutStrided' buffers).
data VecPlan = VecPlan
  { vpKind :: !VecScalarKind,
    vpOuterDim :: !Int,
    vpInnerDim :: !Int,
    vpFlat :: !Bool
  }
  deriving stock (Eq, Ord, Show)

-- | Backend callbacks connecting the generic SIMD expression emitter to a
-- concrete 'LowerEnv' (CPU or CUDA).
data VecCallbacks m e = VecCallbacks
  { -- | Evaluate a uniform scalar subexpression at the current vector's base ordinal.
    vcEvalScalar :: forall n t. (TensorScalar t) => e Int64 -> RawExpr n t -> m (e t),
    -- | Evaluate a 'RawIx' at the current vector's base ordinal.
    vcEvalIx :: forall n j. e Int64 -> RawIx n j -> m (e Int64),
    -- | Read a single scalar from a 'RawNode' (layout-aware) for uniform broadcasts.
    vcReadNode :: forall n j t. (TensorScalar t) => RawNode n j t -> e Int64 -> m (e t),
    -- | Raw contiguous base pointer for a canonical or unit-inner-stride 'RawNode'.
    vcLookupNodePtr :: forall n j t. (TensorScalar t) => RawNode n j t -> e (Ptr t),
    -- | Raw contiguous base pointer for a canonical or unit-inner-stride output 'Digest'.
    vcLookupOutPtr :: forall t. (TensorScalar t) => Digest -> e (Ptr t),
    -- | Map a logical flat row-major base ordinal to a physical offset for @dig@
    -- (identity for canonical row-major; row-padded offset for unit-inner-stride 'LayoutStrided').
    vcPhysOrd :: Digest -> e Int64 -> e Int64,
    -- | Whether @dig@'s backing buffer is 16-byte aligned with canonical flat layout
    -- and @baseOrd@ is guaranteed divisible by the SIMD width (enables true
    -- 128-bit @LDG.128@/@STG.128@ aligned vector loads/stores on CUDA).
    vcAligned16 :: Digest -> Bool
  }

-- | Return 'True' when @ix@ is statically guaranteed to evaluate to an ordinal
-- divisible by @vInt@ assuming @baseOrd@ (bound to @ixVar@) is divisible by @vInt@.
ixIsAlignedTo :: forall n j. DimEnv -> Int -> Int -> RawIx n j -> Bool
ixIsAlignedTo dEnv ixVar vInt = go
  where
    go :: forall k. RawIx n k -> Bool
    go = \case
      RIxVar v _ -> nameId v == ixVar
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxApplyIso iso a -> isOrdinalIdentityIso iso && go a
      RIxSnd (RIxVar v (SIxProd _ b))
        | nameId v == ixVar -> sixEvalSize dEnv b `mod` vInt == 0
      RIxPair _ b ->
        sixEvalSize dEnv (rawIxShape b) `mod` vInt == 0 && go b
      RIxInL _ a -> go a
      RIxInR sa b -> sixEvalSize dEnv sa `mod` vInt == 0 && go b
      RIxApplyPrism (PrismIso iso) a -> isOrdinalIdentityIso iso && go a
      RIxApplyPrism (PrismSlice _ _ off) a -> off `mod` vInt == 0 && go a
      RIxApplyPrism (PrismStride _ _ off 1) a -> off `mod` vInt == 0 && go a
      _ -> False

-- | Classification of how an 'IxExpr' varies across lanes @0 .. v - 1@ along
-- the innermost contiguous axis (with @inner + v <= innerDim@).
data IxAccess
  = -- | Constant across all SIMD lanes (broadcast via @vsplat@).
    IxUniform
  | -- | Advances by @+1@ per lane AND stays aligned within a single inner row
    -- (safe for both 'LVCContig' and matching 'LVCInnerRow' buffers).
    IxUnitSuffix
  | -- | Advances by @+1@ per lane in flat ordinal space (e.g. reshape, slice,
    -- sum injection, or bounds-checked @RIxFromOrd@ offset): safe for 'LVCContig'
    -- canonical row-major buffers, rejected for padded 'LVCInnerRow' buffers.
    IxUnitSuffixFlat
  | IxNonContig
  deriving stock (Eq, Show)

isUnitAccess :: IxAccess -> Bool
isUnitAccess IxUnitSuffix = True
isUnitAccess IxUnitSuffixFlat = True
isUnitAccess _ = False

innerContigDim :: DimEnv -> SIx i -> Int
innerContigDim dEnv = \case
  SIxProd _ b -> innerContigDim dEnv b
  SIxTagged _ s -> innerContigDim dEnv s
  s -> max 1 (sixEvalSize dEnv s)

-- | Whether an 'IxIso' is the identity function on flat row-major ordinals.
isOrdinalIdentityIso :: IxIso i j -> Bool
isOrdinalIdentityIso = \case
  IsoRefl _ -> True
  IsoAssocL {} -> True
  IsoAssocR {} -> True
  IsoUnitL _ -> True
  IsoUnitLInv _ -> True
  IsoUnitR _ -> True
  IsoUnitRInv _ -> True
  IsoReshape _ _ -> True
  IsoTag _ _ -> True
  IsoUntag _ _ -> True
  IsoProd f g -> isOrdinalIdentityIso f && isOrdinalIdentityIso g
  IsoSum f g -> isOrdinalIdentityIso f && isOrdinalIdentityIso g
  IsoComp g f -> isOrdinalIdentityIso g && isOrdinalIdentityIso f
  IsoSwap _ _ -> False
  IsoRev _ -> False
  IsoShift _ _ -> False

-- | Whether an 'IxPrism' maps consecutive input ordinals to consecutive
-- in-bounds output ordinals with stride @+1@.
isUnitStridePrism :: DimEnv -> IxPrism i j -> Bool
isUnitStridePrism dEnv = \case
  PrismIso iso -> isOrdinalIdentityIso iso
  PrismSlice sa sb off ->
    let m = sixEvalSize dEnv sa
        n = sixEvalSize dEnv sb
     in off >= 0 && off + m <= n
  PrismStride sa sb off stride ->
    stride == 1
      && let m = sixEvalSize dEnv sa
             n = sixEvalSize dEnv sb
          in off >= 0 && off + m <= n
  PrismInL _ _ -> True
  PrismInR _ _ -> True
  PrismDiag _ -> False
  PrismProd {} -> False
  PrismComp g f -> isUnitStridePrism dEnv g && isUnitStridePrism dEnv f

-- | Classify a 'RawIx' assuming @ixVar@ advances by @+1@ per lane within a
-- single innermost row @[0, innerDim)@ (or across the whole flat domain when
-- @flatMode == True@).
classifyIx :: forall n j. DimEnv -> Int -> Bool -> RawIx n j -> IxAccess
classifyIx dEnv ixVar flatMode = go
  where
    go :: forall k. RawIx n k -> IxAccess
    go = \case
      RIxVar v _
        | nameId v == ixVar -> IxUnitSuffix
        | otherwise -> IxUniform
      RIxConst _ _ -> IxUniform
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxApplyIso (IsoRefl _) a -> go a
      RIxApplyIso iso a ->
        case go a of
          IxUniform -> IxUniform
          acc | isUnitAccess acc && isOrdinalIdentityIso iso -> IxUnitSuffixFlat
          _ -> IxNonContig
      RIxInL _ a ->
        case go a of
          IxUniform -> IxUniform
          acc | isUnitAccess acc -> IxUnitSuffixFlat
          _ -> IxNonContig
      RIxInR _ b ->
        case go b of
          IxUniform -> IxUniform
          acc | isUnitAccess acc -> IxUnitSuffixFlat
          _ -> IxNonContig
      RIxApplyPrism pr a ->
        case go a of
          IxUniform -> IxUniform
          acc | isUnitAccess acc && isUnitStridePrism dEnv pr -> IxUnitSuffixFlat
          _ -> IxNonContig
      RIxFromOrd s e ->
        if exprIsUniform dEnv ixVar flatMode IS.empty e
          then IxUniform
          else case matchAffineUnitOrd e of
            Just (nIn, cOff)
              | Just nDst <- sixStaticSize s,
                cOff >= 0 && nIn + fromIntegral cOff <= nDst ->
                  IxUnitSuffixFlat
            _ -> IxNonContig
      RIxFst p ->
        if flatMode
          then case go p of
            IxUniform -> IxUniform
            _ -> IxNonContig
          else case go p of
            IxUniform -> IxUniform
            IxUnitSuffix -> IxUniform
            _ -> IxNonContig
      RIxSnd p ->
        if flatMode
          then case go p of
            IxUniform -> IxUniform
            _ -> IxNonContig
          else case go p of
            IxUniform -> IxUniform
            IxUnitSuffix -> IxUnitSuffix
            _ -> IxNonContig
      RIxPair a b ->
        case (go a, go b) of
          (IxUniform, IxUniform) -> IxUniform
          (IxUniform, IxUnitSuffix) -> IxUnitSuffix
          (IxUniform, IxUnitSuffixFlat) -> IxUnitSuffixFlat
          _ -> IxNonContig

    -- Match @EOrd inner + c@ (or @c + EOrd inner@, @EOrd inner - c@, or bare @EOrd inner@)
    -- where @inner@ has static size @nIn@ and unit-suffix access.
    matchAffineUnitOrd :: RawExpr n Int64 -> Maybe (Int, Int64)
    matchAffineUnitOrd = \case
      EOrd _ inner
        | isUnitAccess (go inner),
          Just nIn <- sixStaticSize (rawIxShape inner) ->
            Just (nIn, 0)
      EBinOp _ BAdd (EOrd _ inner) (ELit _ c)
        | isUnitAccess (go inner),
          Just nIn <- sixStaticSize (rawIxShape inner) ->
            Just (nIn, c)
      EBinOp _ BAdd (ELit _ c) (EOrd _ inner)
        | isUnitAccess (go inner),
          Just nIn <- sixStaticSize (rawIxShape inner) ->
            Just (nIn, c)
      EBinOp _ BSub (EOrd _ inner) (ELit _ c)
        | isUnitAccess (go inner),
          Just nIn <- sixStaticSize (rawIxShape inner) ->
            Just (nIn, negate c)
      _ -> Nothing

-- | Determine whether a 'RawIx' mentions @ixVar@ only as a bare @RIxVar ixVar@
-- (never splitting it via @RIxFst@\/@RIxSnd@), allowing flat 1D vectorization
-- across arbitrary multi-dimensional shapes.
ixUsesSplit :: forall n j. Int -> RawIx n j -> Bool
ixUsesSplit ixVar = go
  where
    go :: forall k. RawIx n k -> Bool
    go = \case
      RIxVar _ _ -> False
      RIxConst _ _ -> False
      RIxPair a b -> go a || go b
      RIxFst p -> ixMentionsVar ixVar p
      RIxSnd p -> ixMentionsVar ixVar p
      RIxInL _ a -> go a
      RIxInR _ a -> go a
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxApplyIso _ a -> go a
      RIxApplyPrism _ a -> go a
      RIxFromOrd _ e -> exprMentionsIxVar ixVar e

ixMentionsVar :: forall n j. Int -> RawIx n j -> Bool
ixMentionsVar ixVar = go
  where
    go :: forall k. RawIx n k -> Bool
    go = \case
      RIxVar v _ -> nameId v == ixVar
      RIxConst _ _ -> False
      RIxPair a b -> go a || go b
      RIxFst a -> go a
      RIxSnd a -> go a
      RIxInL _ a -> go a
      RIxInR _ a -> go a
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxApplyIso _ a -> go a
      RIxApplyPrism _ a -> go a
      RIxFromOrd _ e -> exprMentionsIxVar ixVar e

exprMentionsIxVar :: forall n t. Int -> RawExpr n t -> Bool
exprMentionsIxVar ixVar = go
  where
    go :: forall m a. RawExpr m a -> Bool
    go = \case
      ELit {} -> False
      EScalarVar {} -> False
      EOrd _ ix -> ixMentionsVar ixVar ix
      EShapeSize {} -> False
      EUnOp _ _ x -> go x
      EBinOp _ _ x y -> go x || go y
      ECmp _ _ x y -> go x || go y
      ESelect _ c t f -> go c || go t || go f
      EIf _ c t f -> go c || go t || go f
      ELet _ _ r b -> go r || go b
      ECast _ x -> go x
      ERealPart _ x -> go x
      EImagPart _ x -> go x
      EMkComplex _ r i -> go r || go i
      EIndex _ _ ix -> ixMentionsVar ixVar ix
      EReduce _ _ _ rv b -> if binderId rv == ixVar then False else go b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> False
      EReadMTab _ _ _ ix -> ixMentionsVar ixVar ix
      ERunSTScalar {} -> True
      EGuardedAffine _ _ ix dv b -> ixMentionsVar ixVar ix || (binderId dv /= ixVar && go b)
    goH :: forall m ts. HExprArgs m ts -> Bool
    goH HANil = False
    goH (HACons e r) = go e || goH r

exprUsesSplit :: forall n t. Int -> RawExpr n t -> Bool
exprUsesSplit ixVar = go
  where
    go :: forall m a. RawExpr m a -> Bool
    go = \case
      ELit {} -> False
      EScalarVar {} -> False
      EOrd _ ix -> ixUsesSplit ixVar ix
      EShapeSize {} -> False
      EUnOp _ _ x -> go x
      EBinOp _ _ x y -> go x || go y
      ECmp _ _ x y -> go x || go y
      ESelect _ c t f -> go c || go t || go f
      EIf _ c t f -> go c || go t || go f
      ELet _ _ r b -> go r || go b
      ECast _ x -> go x
      ERealPart _ x -> go x
      EImagPart _ x -> go x
      EMkComplex _ r i -> go r || go i
      EIndex _ _ ix -> ixUsesSplit ixVar ix
      EReduce _ _ _ rv b -> if binderId rv == ixVar then False else go b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> False
      EReadMTab _ _ _ ix -> ixUsesSplit ixVar ix
      ERunSTScalar {} -> True
      EGuardedAffine _ _ ix dv b -> ixUsesSplit ixVar ix || (binderId dv /= ixVar && go b)
    goH :: forall m ts. HExprArgs m ts -> Bool
    goH HANil = False
    goH (HACons e r) = go e || goH r

-- | Check whether a 'RawExpr' evaluates to an identical scalar across all SIMD
-- lanes (does not depend on any non-uniform scalar var and all 'RawIx's inside
-- classify as 'IxUniform').
exprIsUniform :: forall n t. DimEnv -> Int -> Bool -> IS.IntSet -> RawExpr n t -> Bool
exprIsUniform dEnv ixVar flatMode nonUnifVars = go nonUnifVars
  where
    go :: forall m a. IS.IntSet -> RawExpr m a -> Bool
    go nu = \case
      ELit {} -> True
      EScalarVar _ vid _ -> not (IS.member (nameId vid) nu)
      EOrd _ ix -> classifyIx dEnv ixVar flatMode ix == IxUniform
      EShapeSize {} -> True
      EUnOp _ _ x -> go nu x
      EBinOp _ _ x y -> go nu x && go nu y
      ECmp _ _ x y -> go nu x && go nu y
      ESelect _ c t f -> go nu c && go nu t && go nu f
      EIf _ c t f -> go nu c && go nu t && go nu f
      ELet _ vid r b -> go nu r && go (IS.delete (binderId vid) nu) b
      ECast _ x -> go nu x
      ERealPart _ x -> go nu x
      EImagPart _ x -> go nu x
      EMkComplex _ r i -> go nu r && go nu i
      EIndex _ _ ix -> classifyIx dEnv ixVar flatMode ix == IxUniform
      EReduce _ _ _ rv b ->
        if binderId rv == ixVar then True else go nu b
      EScalarPrim _ _ args -> goH nu args
      EAnnotate _ _ x -> go nu x
      EReadSTRef {} -> False
      EReadMTab {} -> False
      ERunSTScalar {} -> False
      EGuardedAffine {} -> False
    goH :: forall m ts. IS.IntSet -> HExprArgs m ts -> Bool
    goH _ HANil = True
    goH nu (HACons e r) = go nu e && goH nu r

-- | Supported unary operations on 'SIMDVector e v a' ('Float' \/ 'Double').
unOpVectorizable :: ScalarUnOp a -> Bool
unOpVectorizable = \case
  UNeg -> True
  UAbs -> True
  URecip -> True
  UExp -> True
  ULog -> True
  USqrt -> True
  USin -> True
  UCos -> True
  UTan -> True
  UAsin -> True
  UAcos -> True
  UAtan -> True
  USinh -> True
  UCosh -> True
  UTanh -> True
  UAsinh -> True
  UAcosh -> True
  UAtanh -> True
  ULog1p -> True
  UExpm1 -> True
  URsqrt -> True
  UFloor -> True
  UCeil -> True
  UTrunc -> True
  -- C99 round() rounds half away from zero, whereas SIMD vroundNearest uses
  -- IEEE round-to-nearest-even; keep URound scalar for exact parity.
  URound -> False
  UConj -> True
  _ -> False

binOpVectorizable :: ScalarBinOp a -> Bool
binOpVectorizable = \case
  BAdd -> True
  BSub -> True
  BMul -> True
  BDiv -> True
  BPow -> True
  _ -> False

-- | Whether a unit-stride SIMD access to buffer @dig@ is valid under the
-- chosen @(flatMode, innerDim)@ vectorization geometry.
layoutAllowsUnitAccess :: LayoutVecCap -> Bool -> Int -> IxAccess -> Bool
layoutAllowsUnitAccess cap flatMode innerDim acc = case cap of
  LVCContig -> isUnitAccess acc
  LVCInnerRow d -> not flatMode && innerDim == d && acc == IxUnitSuffix
  LVCUnsupported -> False

-- | Whether any manifest output or indexed input in @bindings@ uses a
-- row-padded 'LVCInnerRow' layout (requiring @flatMode = False@ row-by-row
-- vectorization so SIMD loads/stores never straddle padded row boundaries).
bindingsNeedInnerRowMode :: forall l. (Digest -> LayoutVecCap) -> [SomeClusterBinding l] -> Bool
bindingsNeedInnerRowMode layoutCap = any goBind
  where
    isInnerRow dig = case layoutCap dig of
      LVCInnerRow _ -> True
      _ -> False
    goBind (SomeClusterBinding dig _ isMan _ _ expr) =
      (isMan && isInnerRow dig) || goE expr
    goH :: forall m ts. HExprArgs m ts -> Bool
    goH HANil = False
    goH (HACons e r) = goE e || goH r
    goE :: forall m t. RawExpr m t -> Bool
    goE = \case
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x || goE y
      ECmp _ _ x y -> goE x || goE y
      ESelect _ c t f -> goE c || goE t || goE f
      EIf _ c t f -> goE c || goE t || goE f
      ELet _ _ r b -> goE r || goE b
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r || goE i
      EIndex _ n _ -> isInnerRow (rawNodeDigest n)
      EReduce _ _ _ _ b -> goE b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      _ -> False

-- | Analyze a 'ClusterFor' for general SIMD vectorization (CPU AVX-512/AVX2/SSE2
-- or CUDA 128-bit @float4@/@double2@).
analyzeClusterForVec ::
  forall l i.
  DimEnv ->
  (Digest -> LayoutVecCap) ->
  SIx i ->
  Int -> -- nElems
  Int -> -- ixVar
  [SomeClusterBinding l] ->
  Maybe VecPlan
analyzeClusterForVec _ _ _ _ _ [] = Nothing
analyzeClusterForVec dEnv layoutCap cfSh nElems ixVar bindings =
  case detectPrimaryKind bindings of
    Nothing -> Nothing
    Just kind ->
      let anySplit = any (\(SomeClusterBinding _ _ _ _ _ e) -> exprUsesSplit ixVar e) bindings
          needInnerRow = bindingsNeedInnerRowMode layoutCap bindings
          innerDim0 = innerContigDim dEnv cfSh
          (flatMode, outerDim, innerDim) =
            if not anySplit && not needInnerRow
              then (True, 1, nElems)
              else (False, nElems `div` max 1 innerDim0, innerDim0)
          minVec = case kind of VecFloat -> 4; VecDouble -> 2
       in if innerDim < minVec || outerDim * innerDim /= nElems
            then Nothing
            else
              let ok = case kind of
                    VecFloat -> checkBindings (Proxy @Float) flatMode innerDim bindings
                    VecDouble -> checkBindings (Proxy @Double) flatMode innerDim bindings
               in if ok
                    then Just (VecPlan kind outerDim innerDim flatMode)
                    else Nothing
  where
    detectPrimaryKind :: [SomeClusterBinding l] -> Maybe VecScalarKind
    detectPrimaryKind [] = Nothing
    detectPrimaryKind (SomeClusterBinding _ _ isMan _ _ (_ :: RawExpr l t) : rest) =
      case (eqT @t @Float, eqT @t @Double) of
        (Just Refl, _) -> Just VecFloat
        (_, Just Refl) -> Just VecDouble
        _ -> if isMan then Nothing else detectPrimaryKind rest

    checkBindings ::
      forall (a :: Type).
      (Typeable a) =>
      Proxy a ->
      Bool ->
      Int ->
      [SomeClusterBinding l] ->
      Bool
    checkBindings pA flatMode innerDim = goBs IS.empty IS.empty IS.empty
      where
        goBs :: IS.IntSet -> IS.IntSet -> IS.IntSet -> [SomeClusterBinding l] -> Bool
        goBs _ _ _ [] = True
        goBs valVs maskVs nuVs (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr l t) : rest) =
          let sv = nameId sVar
           in case (eqT @t @a, eqT @t @Bool) of
                (Just Refl, _) ->
                  (not isMan || layoutAllowsUnitAccess (layoutCap dig) flatMode innerDim IxUnitSuffix)
                    && checkVecExpr pA flatMode innerDim valVs maskVs nuVs expr
                    && goBs (IS.insert sv valVs) (IS.delete sv maskVs) (IS.insert sv nuVs) rest
                (_, Just Refl) ->
                  not isMan
                    && checkVecMask pA flatMode innerDim valVs maskVs nuVs expr
                    && goBs (IS.delete sv valVs) (IS.insert sv maskVs) (IS.insert sv nuVs) rest
                _ -> False

    checkVecExpr ::
      forall m a.
      (Typeable a) =>
      Proxy a ->
      Bool ->
      Int ->
      IS.IntSet ->
      IS.IntSet ->
      IS.IntSet ->
      RawExpr m a ->
      Bool
    checkVecExpr pA flatMode innerDim valVs maskVs nuVs e =
      if exprIsUniform dEnv ixVar flatMode nuVs e
        then True
        else case e of
          ELit {} -> True
          EScalarVar _ vid _ -> IS.member (nameId vid) valVs
          EAnnotate _ _ x -> checkVecExpr pA flatMode innerDim valVs maskVs nuVs x
          EUnOp _ op x -> unOpVectorizable op && checkVecExpr pA flatMode innerDim valVs maskVs nuVs x
          EBinOp _ op x y ->
            binOpVectorizable op
              && checkVecExpr pA flatMode innerDim valVs maskVs nuVs x
              && checkVecExpr pA flatMode innerDim valVs maskVs nuVs y
          ESelect _ c t f ->
            checkVecMask pA flatMode innerDim valVs maskVs nuVs c
              && checkVecExpr pA flatMode innerDim valVs maskVs nuVs t
              && checkVecExpr pA flatMode innerDim valVs maskVs nuVs f
          EIf _ c t f ->
            -- Only vectorize short-circuiting EIf when condition is uniform across all lanes!
            exprIsUniform dEnv ixVar flatMode nuVs c
              && checkVecExpr pA flatMode innerDim valVs maskVs nuVs t
              && checkVecExpr pA flatMode innerDim valVs maskVs nuVs f
          ELet _ b (rhs :: RawExpr m r) body ->
            let vid = binderId b
             in case (eqT @r @a, eqT @r @Bool) of
                  (Just Refl, _) ->
                    checkVecExpr pA flatMode innerDim valVs maskVs nuVs rhs
                      && checkVecExpr pA flatMode innerDim (IS.insert vid valVs) (IS.delete vid maskVs) (IS.insert vid nuVs) body
                  (_, Just Refl) ->
                    checkVecMask pA flatMode innerDim valVs maskVs nuVs rhs
                      && checkVecExpr pA flatMode innerDim (IS.delete vid valVs) (IS.insert vid maskVs) (IS.insert vid nuVs) body
                  _ -> False
          EIndex _ node ix ->
            case classifyIx dEnv ixVar flatMode ix of
              IxUniform -> True
              IxNonContig -> False
              acc -> layoutAllowsUnitAccess (layoutCap (rawNodeDigest node)) flatMode innerDim acc
          _ -> False

    checkVecMask ::
      forall m (a :: Type).
      (Typeable a) =>
      Proxy a ->
      Bool ->
      Int ->
      IS.IntSet ->
      IS.IntSet ->
      IS.IntSet ->
      RawExpr m Bool ->
      Bool
    checkVecMask pA flatMode innerDim valVs maskVs nuVs e =
      if exprIsUniform dEnv ixVar flatMode nuVs e
        then True
        else case e of
          ELit {} -> True
          EScalarVar _ vid _ -> IS.member (nameId vid) maskVs
          EAnnotate _ _ x -> checkVecMask pA flatMode innerDim valVs maskVs nuVs x
          EUnOp _ UNot x -> checkVecMask pA flatMode innerDim valVs maskVs nuVs x
          EBinOp _ BAnd x y ->
            checkVecMask pA flatMode innerDim valVs maskVs nuVs x
              && checkVecMask pA flatMode innerDim valVs maskVs nuVs y
          EBinOp _ BOr x y ->
            checkVecMask pA flatMode innerDim valVs maskVs nuVs x
              && checkVecMask pA flatMode innerDim valVs maskVs nuVs y
          ECmp _ _ (x :: RawExpr m c) y ->
            case eqT @c @a of
              Just Refl ->
                checkVecExpr pA flatMode innerDim valVs maskVs nuVs x
                  && checkVecExpr pA flatMode innerDim valVs maskVs nuVs y
              Nothing -> False
          ESelect _ c t f ->
            checkVecMask pA flatMode innerDim valVs maskVs nuVs c
              && checkVecMask pA flatMode innerDim valVs maskVs nuVs t
              && checkVecMask pA flatMode innerDim valVs maskVs nuVs f
          ELet _ b (rhs :: RawExpr m r) body ->
            let vid = binderId b
             in case (eqT @r @a, eqT @r @Bool) of
                  (Just Refl, _) ->
                    checkVecExpr pA flatMode innerDim valVs maskVs nuVs rhs
                      && checkVecMask pA flatMode innerDim (IS.insert vid valVs) (IS.delete vid maskVs) (IS.insert vid nuVs) body
                  (_, Just Refl) ->
                    checkVecMask pA flatMode innerDim valVs maskVs nuVs rhs
                      && checkVecMask pA flatMode innerDim (IS.delete vid valVs) (IS.insert vid maskVs) (IS.insert vid nuVs) body
                  _ -> False
          _ -> False

-- | Emit one SIMD vector step of width @v@ starting at flat ordinal @baseOrd@,
-- evaluating all fused 'SomeClusterBinding's in registers and issuing aligned\/
-- unaligned @vstore@s for manifest outputs.
emitClusterForVecStep ::
  forall l v a m e.
  ( CmdJanus m e,
    ExpPair e,
    SIMDShape v a,
    KnownNat v,
    TensorScalar a,
    Floating (e (SIMDVector e v a)),
    JanusTyped e (SIMDVector e v a),
    ExpSIMDVec e v a,
    ExpSIMDMask e v a,
    ExpSIMDCmp e v a,
    ExpSIMDArith e v a,
    ExpSIMDFloat e v a,
    CmdSIMDMem m e v a
  ) =>
  DimEnv ->
  Proxy v ->
  Proxy a ->
  Bool -> -- allowFMA (False under PrecisionIEEE)
  Bool -> -- flatMode
  Int -> -- ixVar
  VecCallbacks m e ->
  e Int64 -> -- baseOrd
  [SomeClusterBinding l] ->
  m ()
emitClusterForVecStep dEnv pV _ allowFMA flatMode ixVar cb baseOrd =
  goBindings IM.empty IM.empty IS.empty
  where
    vInt :: Int
    vInt = fromIntegral (natVal pV)
    goBindings ::
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      [SomeClusterBinding l] ->
      m ()
    goBindings _ _ _ [] = pure ()
    goBindings valEnv maskEnv nuVs (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr l t) : rest) =
      let sv = nameId sVar
       in case (eqT @t @a, eqT @t @Bool) of
            (Just Refl, _) -> do
              vVal <- evalV valEnv maskEnv nuVs expr
              when isMan $
                let dstPtr = ptrIndex (vcLookupOutPtr cb @a dig) (vcPhysOrd cb dig baseOrd)
                 in if vcAligned16 cb dig
                      then vstoreAligned @m @e @v @a dstPtr vVal
                      else vstore @m @e @v @a dstPtr vVal
              goBindings (IM.insert sv vVal valEnv) (IM.delete sv maskEnv) (IS.insert sv nuVs) rest
            (_, Just Refl) -> do
              vM <- evalM valEnv maskEnv nuVs expr
              goBindings (IM.delete sv valEnv) (IM.insert sv vM maskEnv) (IS.insert sv nuVs) rest
            _ -> error "emitClusterForVecStep: unexpected binding type after analysis"

    evalV ::
      forall sc.
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      RawExpr sc a ->
      m (e (SIMDVector e v a))
    evalV valEnv maskEnv nuVs expr =
      if exprIsUniform dEnv ixVar flatMode nuVs expr
        then vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
        else case expr of
          ELit {} -> vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
          EScalarVar _ vid _ ->
            case IM.lookup (nameId vid) valEnv of
              Just v -> pure v
              Nothing -> vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
          EAnnotate _ _ x -> evalV valEnv maskEnv nuVs x
          EUnOp _ op x -> do
            vx <- evalV valEnv maskEnv nuVs x
            pure $ case op of
              UNeg -> vneg vx
              UAbs -> vabs vx
              URecip -> vdiv (vsplat @e @v @a (scalarOneE (Proxy @a))) vx
              UExp -> exp vx
              ULog -> log vx
              USqrt -> vsqrt vx
              USin -> sin vx
              UCos -> cos vx
              UTan -> tan vx
              UAsin -> asin vx
              UAcos -> acos vx
              UAtan -> atan vx
              USinh -> sinh vx
              UCosh -> cosh vx
              UTanh -> tanh vx
              UAsinh -> asinh vx
              UAcosh -> acosh vx
              UAtanh -> atanh vx
              ULog1p -> log1p vx
              UExpm1 -> expm1 vx
              URsqrt -> vdiv (vsplat @e @v @a (scalarOneE (Proxy @a))) (vsqrt vx)
              UFloor -> vfloor vx
              UCeil -> vceil vx
              UTrunc -> vtrunc vx
              URound -> vroundNearest vx
              UConj -> vx
              _ -> error "emitClusterForVecStep: unsupported unary op"
          EBinOp _ BAdd (EBinOp _ BMul x y) z | allowFMA ->
            vfma <$> evalV valEnv maskEnv nuVs x <*> evalV valEnv maskEnv nuVs y <*> evalV valEnv maskEnv nuVs z
          EBinOp _ BAdd z (EBinOp _ BMul x y) | allowFMA ->
            vfma <$> evalV valEnv maskEnv nuVs x <*> evalV valEnv maskEnv nuVs y <*> evalV valEnv maskEnv nuVs z
          EBinOp _ BSub (EBinOp _ BMul x y) z | allowFMA ->
            vfms <$> evalV valEnv maskEnv nuVs x <*> evalV valEnv maskEnv nuVs y <*> evalV valEnv maskEnv nuVs z
          EBinOp _ BSub z (EBinOp _ BMul x y) | allowFMA ->
            vfnma <$> evalV valEnv maskEnv nuVs x <*> evalV valEnv maskEnv nuVs y <*> evalV valEnv maskEnv nuVs z
          EBinOp _ op x y -> do
            vx <- evalV valEnv maskEnv nuVs x
            vy <- evalV valEnv maskEnv nuVs y
            pure $ case op of
              BAdd -> vadd vx vy
              BSub -> vsub vx vy
              BMul -> vmul vx vy
              BDiv -> vdiv vx vy
              BPow -> vx ** vy
              _ -> error "emitClusterForVecStep: unsupported binary op"
          ESelect _ c t f ->
            vselect
              <$> evalM valEnv maskEnv nuVs c
              <*> evalV valEnv maskEnv nuVs t
              <*> evalV valEnv maskEnv nuVs f
          EIf _ c t f -> do
            bc <- vcEvalScalar cb baseOrd c
            resRef <- newRef (vzero @e @v @a)
            ifThenElseM_
              bc
              (evalV valEnv maskEnv nuVs t >>= writeRef resRef)
              (evalV valEnv maskEnv nuVs f >>= writeRef resRef)
            readRef resRef
          ELet _ b (rhs :: RawExpr sc r) body ->
            let vid = binderId b
             in case (eqT @r @a, eqT @r @Bool) of
                  (Just Refl, _) -> do
                    vr <- evalV valEnv maskEnv nuVs rhs
                    evalV (IM.insert vid vr valEnv) (IM.delete vid maskEnv) (IS.insert vid nuVs) body
                  (_, Just Refl) -> do
                    vm <- evalM valEnv maskEnv nuVs rhs
                    evalV (IM.delete vid valEnv) (IM.insert vid vm maskEnv) (IS.insert vid nuVs) body
                  _ -> error "emitClusterForVecStep: unsupported ELet type"
          EIndex _ node ix ->
            case classifyIx dEnv ixVar flatMode ix of
              IxUniform -> do
                ord <- vcEvalIx cb baseOrd ix
                vsplat @e @v @a <$> vcReadNode cb node ord
              IxNonContig -> error "emitClusterForVecStep: non-contiguous EIndex"
              _ -> do
                ord <- vcEvalIx cb baseOrd ix
                let srcDig = rawNodeDigest node
                    srcPtr = ptrIndex (vcLookupNodePtr cb node) (vcPhysOrd cb srcDig ord)
                if vcAligned16 cb srcDig && ixIsAlignedTo dEnv ixVar vInt ix
                  then vloadAligned @m @e @v @a srcPtr
                  else vload @m @e @v @a srcPtr
          _ -> error "emitClusterForVecStep: unexpected RawExpr"

    boolToMask :: e Bool -> e (SIMDMask e v a)
    boolToMask b =
      withJanusType @a @e $
        let s = ifThenElse b (scalarOneE (Proxy @a)) (scalarZeroE (Proxy @a))
         in vgt (vsplat @e @v @a s) (vzero @e @v @a)

    evalM ::
      forall sc.
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      RawExpr sc Bool ->
      m (e (SIMDMask e v a))
    evalM valEnv maskEnv nuVs expr =
      if exprIsUniform dEnv ixVar flatMode nuVs expr
        then boolToMask <$> vcEvalScalar cb baseOrd expr
        else case expr of
          ELit _ True -> pure (mtrue @e @v @a)
          ELit _ False -> pure (mfalse @e @v @a)
          EScalarVar _ vid _ ->
            case IM.lookup (nameId vid) maskEnv of
              Just m -> pure m
              Nothing -> boolToMask <$> vcEvalScalar cb baseOrd expr
          EAnnotate _ _ x -> evalM valEnv maskEnv nuVs x
          EUnOp _ UNot x -> mnot <$> evalM valEnv maskEnv nuVs x
          EBinOp _ BAnd x y -> mand <$> evalM valEnv maskEnv nuVs x <*> evalM valEnv maskEnv nuVs y
          EBinOp _ BOr x y -> mor <$> evalM valEnv maskEnv nuVs x <*> evalM valEnv maskEnv nuVs y
          ECmp _ op (x :: RawExpr sc c) y ->
            case eqT @c @a of
              Just Refl -> do
                vx <- evalV valEnv maskEnv nuVs x
                vy <- evalV valEnv maskEnv nuVs y
                pure $ case op of
                  CEq -> veq vx vy
                  CNe -> vne vx vy
                  CLt -> vlt vx vy
                  CLe -> vle vx vy
                  CGt -> vgt vx vy
                  CGe -> vge vx vy
              Nothing -> error "emitClusterForVecStep: non-matching ECmp operand type"
          ESelect _ c t f -> do
            mc <- evalM valEnv maskEnv nuVs c
            mt <- evalM valEnv maskEnv nuVs t
            mf <- evalM valEnv maskEnv nuVs f
            pure (mor (mand mc mt) (mand (mnot mc) mf))
          ELet _ b (rhs :: RawExpr sc r) body ->
            let vid = binderId b
             in case (eqT @r @a, eqT @r @Bool) of
                  (Just Refl, _) -> do
                    vr <- evalV valEnv maskEnv nuVs rhs
                    evalM (IM.insert vid vr valEnv) (IM.delete vid maskEnv) (IS.insert vid nuVs) body
                  (_, Just Refl) -> do
                    vm <- evalM valEnv maskEnv nuVs rhs
                    evalM (IM.delete vid valEnv) (IM.insert vid vm maskEnv) (IS.insert vid nuVs) body
                  _ -> error "emitClusterForVecStep: unsupported ELet type in mask"
          _ -> error "emitClusterForVecStep: unexpected Bool RawExpr"

--------------------------------------------------------------------------------
-- 1B. Static Small Outer-Axis Unswitching (Per-Channel Specialization)
--------------------------------------------------------------------------------

-- | Unswitched per-channel representation of a 'ClusterFor' over
-- @SIxProd outerSh innerSh@ (with @2 <= K <= 8@, @innerN >= 64@) whose body
-- branches on the static outer channel index (e.g., 4-panel @dither@).
data OuterUnswitchPlan where
  OuterUnswitchPlan ::
    { oupOuterSize :: !Int,
      oupInnerShape :: !(SIx inner),
      oupInnerSize :: !Int,
      oupChannels :: ![[SomeClusterBinding l]]
    } ->
    OuterUnswitchPlan

data ProdOuterMatch (n :: S) (k :: IxKind) where
  SomeProdOuter :: !(SIx a) -> !(SIx b) -> (RawIx n (IxProd a b) -> RawIx n k) -> ProdOuterMatch n k
  NoProdOuter :: ProdOuterMatch n k

maxExprVarIdVec :: forall n t. RawExpr n t -> Int
maxExprVarIdVec = goE
  where
    goIx :: forall m k. RawIx m k -> Int
    goIx = \case
      RIxVar v _ -> nameId v
      RIxConst {} -> 0
      RIxPair a b -> max (goIx a) (goIx b)
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e
    goH :: forall m ts. HExprArgs m ts -> Int
    goH HANil = 0
    goH (HACons e r) = max (goE e) (goH r)
    goE :: forall m a. RawExpr m a -> Int
    goE = \case
      EScalarVar _ v _ -> nameId v
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> max (goE x) (goE y)
      ECmp _ _ x y -> max (goE x) (goE y)
      ESelect _ c t f -> max (goE c) (max (goE t) (goE f))
      EIf _ c t f -> max (goE c) (max (goE t) (goE f))
      ELet _ b r body -> max (binderId b) (max (goE r) (goE body))
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> max (goE r) (goE i)
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ b body -> max (binderId b) (goE body)
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadMTab _ tid _ ix -> max (nameId tid) (goIx ix)
      EReadSTRef _ rid -> nameId rid
      EGuardedAffine _ _ ix b body -> max (binderId b) (max (goIx ix) (goE body))
      _ -> 0

-- | Analyze whether a 'ClusterFor' over @SIxProd outerSh innerSh@ benefits
-- from static outer-axis unswitching (eliminates branches on the outer axis).
analyzeOuterUnswitch ::
  forall l i.
  DimEnv ->
  (Digest -> Bool) -> -- hasCustomLay
  SIx i ->
  Int -> -- ixVar
  [SomeClusterBinding l] ->
  Maybe OuterUnswitchPlan
analyzeOuterUnswitch _ _ _ _ [] = Nothing
analyzeOuterUnswitch dEnv hasCustomLay sh0 ixVar bindings =
  case unwrapTag sh0 of
    SomeProdOuter outerSh innerSh wrapOuter ->
      let k = sixEvalSize dEnv outerSh
          innerN = sixEvalSize dEnv innerSh
          manDigs = Set.fromList [d | SomeClusterBinding d _ True _ _ _ <- bindings]
          noCustomOut = all (not . hasCustomLay) (Set.toList manDigs)
          noSelfRead = not (any (\(SomeClusterBinding _ _ _ _ _ e) -> exprReadsAny manDigs e) bindings)
       in if k < 2 || k > 8 || innerN < 64 || not noCustomOut || not noSelfRead
            then Nothing
            else
              let beforeBranches = sum (map (\(SomeClusterBinding _ _ _ _ _ e) -> countBranches e) bindings)
               in if beforeBranches == 0
                    then Nothing
                    else
                      let maxV =
                            foldl'
                              (\acc (SomeClusterBinding _ sv _ _ _ e) -> max acc (max (nameId sv) (maxExprVarIdVec e)))
                              (max 0 ixVar)
                              bindings
                          scL :: Scope l
                          scL = unsafeAdvanceScope (case dExtFromVoid @l of Ext -> sinkScope emptyScope) (maxV + 1)
                          chanBs =
                            withDistinctExt (dExtFromVoid @l) $
                              [ map (specBinding scL ixVar sh0 (wrapOuter (RIxPair (RIxConst c outerSh) (RIxVar (unsafeNameInScope ixVar) innerSh)))) bindings
                                | c <- [0 .. k - 1]
                              ]
                          afterBranches = sum [countBranches e | cbs <- chanBs, SomeClusterBinding _ _ _ _ _ e <- cbs]
                       in if afterBranches < k * beforeBranches
                            then Just (OuterUnswitchPlan k innerSh innerN chanBs)
                            else Nothing
    NoProdOuter -> Nothing
  where
    unwrapTag :: forall k. SIx k -> ProdOuterMatch l k
    unwrapTag (SIxProd a b) = SomeProdOuter a b id
    unwrapTag (SIxTagged p s) = case unwrapTag s of
      SomeProdOuter a b f -> SomeProdOuter a b (RIxTag p . f)
      NoProdOuter -> NoProdOuter
    unwrapTag _ = NoProdOuter

    exprReadsAny :: forall m t. Set.Set Digest -> RawExpr m t -> Bool
    exprReadsAny digs = go
      where
        goH :: forall m0 ts. HExprArgs m0 ts -> Bool
        goH HANil = False
        goH (HACons e r) = go e || goH r
        go :: forall m0 a. RawExpr m0 a -> Bool
        go = \case
          EUnOp _ _ x -> go x
          EBinOp _ _ x y -> go x || go y
          ECmp _ _ x y -> go x || go y
          ESelect _ c t f -> go c || go t || go f
          EIf _ c t f -> go c || go t || go f
          ELet _ _ r b -> go r || go b
          ECast _ x -> go x
          ERealPart _ x -> go x
          EImagPart _ x -> go x
          EMkComplex _ r i -> go r || go i
          EIndex _ n _ -> Set.member (rawNodeDigest n) digs
          EReduce _ _ _ _ b -> go b
          EScalarPrim _ _ args -> goH args
          EAnnotate _ _ x -> go x
          _ -> False

    countBranches :: forall m t. RawExpr m t -> Int
    countBranches = go
      where
        goH :: forall m0 ts. HExprArgs m0 ts -> Int
        goH HANil = 0
        goH (HACons e r) = go e + goH r
        go :: forall m0 a. RawExpr m0 a -> Int
        go = \case
          EUnOp _ _ x -> go x
          EBinOp _ _ x y -> go x + go y
          ECmp _ _ x y -> go x + go y
          ESelect _ c t f -> 1 + go c + go t + go f
          EIf _ c t f -> 1 + go c + go t + go f
          ELet _ _ r b -> go r + go b
          ECast _ x -> go x
          ERealPart _ x -> go x
          EImagPart _ x -> go x
          EMkComplex _ r i -> go r + go i
          EReduce _ _ _ _ b -> go b
          EScalarPrim _ _ args -> goH args
          EAnnotate _ _ x -> go x
          _ -> 0

    specBinding ::
      forall orig.
      (Distinct l) =>
      Scope l ->
      Int ->
      SIx orig ->
      RawIx l orig ->
      SomeClusterBinding l ->
      SomeClusterBinding l
    specBinding scL targetV origSh replIx (SomeClusterBinding dig sVar isMan elemB lay expr) =
      SomeClusterBinding dig sVar isMan elemB lay (specExpr scL targetV origSh replIx expr)

    specExpr ::
      forall orig t.
      (Distinct l) =>
      Scope l ->
      Int ->
      SIx orig ->
      RawIx l orig ->
      RawExpr l t ->
      RawExpr l t
    specExpr sc0 targetV origSh replIx = case dExtRefl @l of Ext -> goE sc0
      where
        goH :: forall m ts. (Distinct m, DExt l m) => Scope m -> HExprArgs m ts -> HExprArgs m ts
        goH _ HANil = HANil
        goH sc (HACons e r) = HACons (goE sc e) (goH sc r)

        goIx :: forall m k. (Distinct m, DExt l m) => Scope m -> RawIx m k -> RawIx m k
        goIx sc = \case
          RIxVar v s
            | nameId v == targetV,
              Just Refl <- eqSIx s origSh ->
                sinkIx replIx
            | otherwise -> RIxVar v s
          e@(RIxConst {}) -> e
          RIxPair a b -> RIxPair (goIx sc a) (goIx sc b)
          RIxFst p -> case goIx sc p of
            RIxPair a _ -> a
            p' -> RIxFst p'
          RIxSnd p -> case goIx sc p of
            RIxPair _ b -> b
            p' -> RIxSnd p'
          RIxInL sb a -> RIxInL sb (goIx sc a)
          RIxInR sa b -> RIxInR sa (goIx sc b)
          RIxTag p a -> RIxTag p (goIx sc a)
          RIxUntag a -> case goIx sc a of
            RIxTag _ x -> x
            a' -> RIxUntag a'
          RIxApplyIso iso a -> RIxApplyIso iso (goIx sc a)
          RIxApplyPrism pr a -> RIxApplyPrism pr (goIx sc a)
          RIxFromOrd s e -> RIxFromOrd s (goE sc e)

        goE :: forall m a. (Distinct m, DExt l m) => Scope m -> RawExpr m a -> RawExpr m a
        goE sc expr = case expr of
          ELit {} -> expr
          EScalarVar {} -> expr
          EOrd _ ix ->
            case goIx sc ix of
              RIxConst c _ -> mkLit (fromIntegral c :: Int64)
              ix' -> mkOrd ix'
          EShapeSize {} -> expr
          EUnOp _ op x ->
            let x' = goE sc x
             in case (op, x') of
                  (UNot, ELit _ b) -> mkLit (not b)
                  (UNeg, ELit _ (n :: a)) | Just Refl <- eqT @a @Int64 -> mkLit (negate n)
                  _ -> mkUnOp op x'
          EBinOp _ op x y ->
            let x' = goE sc x
                y' = goE sc y
             in case (op, x', y') of
                  (BAnd, ELit _ True, _) -> y'
                  (BAnd, ELit _ False, _) -> mkLit False
                  (BAnd, _, ELit _ True) -> x'
                  (BAnd, _, ELit _ False) -> mkLit False
                  (BOr, ELit _ True, _) -> mkLit True
                  (BOr, ELit _ False, _) -> y'
                  (BOr, _, ELit _ True) -> mkLit True
                  (BOr, _, ELit _ False) -> x'
                  (BAdd, ELit _ (a :: a), ELit _ b) | Just Refl <- eqT @a @Int64 -> mkLit (a + b)
                  (BSub, ELit _ (a :: a), ELit _ b) | Just Refl <- eqT @a @Int64 -> mkLit (a - b)
                  (BMul, ELit _ (a :: a), ELit _ b) | Just Refl <- eqT @a @Int64 -> mkLit (a * b)
                  (BQuot, ELit _ (a :: a), ELit _ b) | Just Refl <- eqT @a @Int64, b /= 0 -> mkLit (a `quot` b)
                  (BRem, ELit _ (a :: a), ELit _ b) | Just Refl <- eqT @a @Int64, b /= 0 -> mkLit (a `rem` b)
                  _ -> mkBinOp op x' y'
          ECmp _ op (x :: RawExpr m c) y ->
            let x' = goE sc x
                y' = goE sc y
             in case (eqT @c @Int64, x', y') of
                  (Just Refl, ELit _ a, ELit _ b) ->
                    mkLit $ case op of
                      CEq -> a == b
                      CNe -> a /= b
                      CLt -> a < b
                      CLe -> a <= b
                      CGt -> a > b
                      CGe -> a >= b
                  _ -> mkCmp op x' y'
          ESelect _ c t f ->
            case goE sc c of
              ELit _ True -> goE sc t
              ELit _ False -> goE sc f
              c' -> mkSelect c' (goE sc t) (goE sc f)
          EIf _ c t f ->
            case goE sc c of
              ELit _ True -> goE sc t
              ELit _ False -> goE sc f
              c' -> mkIf c' (goE sc t) (goE sc f)
          ELet _ b (rhs :: RawExpr m r) body ->
            let rhs' = goE sc rhs
             in case (eqT @r @Int64, eqT @r @Bool, rhs') of
                  (Just Refl, _, ELit _ iv) ->
                    goE sc (substSingleSc sc b (mkLit iv) body)
                  (_, Just Refl, ELit _ bv) ->
                    goE sc (substSingleSc sc b (mkLit bv) body)
                  _ ->
                    mkLet
                      b
                      rhs'
                      ( withDistinctExt (binderExt b) $
                          case dExtTrans (Ext @l @m) (binderExt b) of
                            Ext -> goE (extendScope sc b) body
                      )
          ECast _ x -> mkCast (goE sc x)
          ERealPart _ x -> mkRealPart (goE sc x)
          EImagPart _ x -> mkImagPart (goE sc x)
          EMkComplex _ r i -> mkMkComplex (goE sc r) (goE sc i)
          EIndex _ n ix -> mkIndex n (goIx sc ix)
          EReduce _ m s rv b ->
            if binderId rv == targetV
              then expr
              else
                mkReduce
                  m
                  s
                  rv
                  ( withDistinctExt (binderExt rv) $
                      case dExtTrans (Ext @l @m) (binderExt rv) of
                        Ext -> goE (extendScope sc rv) b
                  )
          EScalarPrim _ sp args -> mkScalarPrim sp (goH sc args)
          EAnnotate _ attrs x -> mkAnnotateExpr attrs (goE sc x)
          EReadSTRef {} -> expr
          EReadMTab {} -> expr
          ERunSTScalar {} -> expr
          EGuardedAffine {} -> expr

--------------------------------------------------------------------------------
-- 2. General N-D Access-Stride Conflict Tiler (2D, 3D Batched, 4D Attention)
--------------------------------------------------------------------------------

-- | Generalization of 'FusedSwap2DMatch' to arbitrary N-D outer-batched
-- inner-2D transposes (2D @[N, M]@, 3D @[B, N, M]@, 4D @[B, H, N, M]@).
--
-- The producer 'tpSrcExpr' is rewritten into source coordinates
-- @b * (rows * cols) + r * cols + c@ bound to 'tpSrcVar', while the tiled
-- L1\/@__shared__@ kernel writes transposed coordinates
-- @b * (cols * rows) + c * rows + r@ into 'tpDigest' and drains 'tpPostBindings'.
data TiledPermuteNDMatch where
  TiledPermuteNDMatch ::
    (TensorScalar a) =>
    { tpBatchDim :: !Int,
      tpRows :: !Int, -- src rows (dst cols)
      tpCols :: !Int, -- src cols (dst rows)
      tpSrcVar :: !Int, -- fresh index variable bound to src flat ordinal
      tpSrcExpr :: !(RawExpr l' a),
      tpDigest :: !Digest,
      tpScalarVar :: !Int,
      tpManifest :: !Bool,
      tpPostBindings :: ![SomeClusterBinding l]
    } ->
    TiledPermuteNDMatch

-- | Detect a 2D, 3D batched, or 4D outer-batched inner-2D transpose in a
-- 'ClusterFor' (subsuming 'matchFusedSwap2D'). Rejects sources\/outputs with
-- custom physical layouts (e.g., already column-major 'LayoutStrided [1, 0]')
-- to prevent triple-transposing an already-transposed buffer!
matchTiledPermuteND ::
  forall l i.
  DimEnv ->
  (Digest -> Bool) -> -- hasCustomLayout
  SIx i ->
  Int ->
  [SomeClusterBinding l] ->
  Maybe TiledPermuteNDMatch
matchTiledPermuteND dEnv hasCustomLay sh ixVar = \case
  (SomeClusterBinding dig0 sVar0 man0 _ _ expr0 : postBs)
    | not (man0 && hasCustomLay dig0) ->
        let maxV = max (max 0 ixVar) (max (nameId sVar0) (maxExprVarIdVec expr0))
            scL :: Scope l
            scL = unsafeAdvanceScope (case dExtFromVoid @l of Ext -> sinkScope emptyScope) (maxV + 1)
         in withDistinctExt (dExtFromVoid @l) $
              withFresh scL $ \bSrc _ ->
                let srcVar = nameOf bSrc
                 in matchShape sh srcVar (sinkExpr expr0) dig0 (nameId sVar0) man0 postBs
  _ -> Nothing
  where
    matchShape ::
      forall l' j a.
      (TensorScalar a) =>
      SIx j ->
      Name IxR l' ->
      RawExpr l' a ->
      Digest ->
      Int ->
      Bool ->
      [SomeClusterBinding l] ->
      Maybe TiledPermuteNDMatch
    matchShape dstSh srcVar expr0 dig0 sVar0 man0 postBs =
      case buildSwapSub dstSh srcVar of
        Nothing -> Nothing
        Just (SwapSub batchDim rows cols srcSh subIx) ->
          let minDim = if batchDim > 1 then 8 else 16
           in if rows >= minDim && cols >= minDim && batchDim * rows * cols >= 256
                then case rewriteAndDetectSwap hasCustomLay ixVar dstSh (nameId srcVar) srcSh subIx expr0 of
                  Just (exprSrc, True) ->
                    Just (TiledPermuteNDMatch batchDim rows cols (nameId srcVar) exprSrc dig0 sVar0 man0 postBs)
                  _ -> Nothing
                else Nothing

    buildSwapSub :: forall l' j. SIx j -> Name IxR l' -> Maybe (SwapSub l' j)
    buildSwapSub s srcVar = case s of
      -- 4D right-associated [B1, B2, N, M] -> swap inner (N, M)
      SIxProd sb1 (SIxProd sb2 (SIxProd sa sc)) ->
        let bDim = sixEvalSize dEnv sb1 * sixEvalSize dEnv sb2
            cols = sixEvalSize dEnv sa
            rows = sixEvalSize dEnv sc
            srcSh = SIxProd sb1 (SIxProd sb2 (SIxProd sc sa))
            sv = RIxVar srcVar srcSh
            b1E = RIxFst sv
            b2E = RIxFst (RIxSnd sv)
            innerSrc = RIxSnd (RIxSnd sv)
            swapped = RIxPair (RIxSnd innerSrc) (RIxFst innerSrc)
         in Just (SwapSub bDim rows cols srcSh (RIxPair b1E (RIxPair b2E swapped)))
      -- 3D right-associated [B, N, M] -> swap inner (N, M)
      SIxProd sb (SIxProd sa sc) ->
        let bDim = sixEvalSize dEnv sb
            cols = sixEvalSize dEnv sa
            rows = sixEvalSize dEnv sc
            srcSh = SIxProd sb (SIxProd sc sa)
            sv = RIxVar srcVar srcSh
            bE = RIxFst sv
            innerSrc = RIxSnd sv
            swapped = RIxPair (RIxSnd innerSrc) (RIxFst innerSrc)
         in Just (SwapSub bDim rows cols srcSh (RIxPair bE swapped))
      -- 3D left-associated ((B, N), M) -> swap inner (N, M)
      SIxProd (SIxProd sb sa) sc ->
        let bDim = sixEvalSize dEnv sb
            cols = sixEvalSize dEnv sa
            rows = sixEvalSize dEnv sc
            srcSh = SIxProd (SIxProd sb sc) sa
            sv = RIxVar srcVar srcSh
            bE = RIxFst (RIxFst sv)
            rE = RIxSnd (RIxFst sv)
            cE = RIxSnd sv
         in Just (SwapSub bDim rows cols srcSh (RIxPair (RIxPair bE cE) rE))
      -- 2D [N, M] -> swap (N, M)
      SIxProd sa sc ->
        let cols = sixEvalSize dEnv sa
            rows = sixEvalSize dEnv sc
            srcSh = SIxProd sc sa
            sv = RIxVar srcVar srcSh
         in Just (SwapSub 1 rows cols srcSh (RIxPair (RIxSnd sv) (RIxFst sv)))
      _ -> Nothing

data SwapSub (l' :: S) (dst :: IxKind) where
  SwapSub ::
    !Int -> -- batchDim
    !Int -> -- rows (src rows / dst cols)
    !Int -> -- cols (src cols / dst rows)
    !(SIx src) ->
    !(RawIx l' dst) -> -- expression in srcVar producing dst coords
    SwapSub l' dst

-- | Substitute @RIxVar ixVar -> subIx@ inside @expr@, simplify pair/swap
-- projections, and report whether at least one @EIndex@ collapsed to sequential
-- @RIxVar srcVar srcSh@ (confirming a real transposed memory read).
rewriteAndDetectSwap ::
  forall l' dst src a.
  (Digest -> Bool) -> -- hasCustomLayout
  Int ->
  SIx dst ->
  Int ->
  SIx src ->
  RawIx l' dst ->
  RawExpr l' a ->
  Maybe (RawExpr l' a, Bool)
rewriteAndDetectSwap hasCustomLay ixVar dstSh srcVar srcSh subIx = case dExtRefl @l' of Ext -> goE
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
      ELet _ v r b -> do
        (r', h1) <- goE r
        (b', h2) <- goEUnder v b
        Just (mkLet v r' b', h1 || h2)
      ECast _ x -> (\(x', h) -> (mkCast x', h)) <$> goE x
      ERealPart _ x -> (\(x', h) -> (mkRealPart x', h)) <$> goE x
      EImagPart _ x -> (\(x', h) -> (mkImagPart x', h)) <$> goE x
      EMkComplex _ r i -> do
        (r', h1) <- goE r
        (i', h2) <- goE i
        Just (mkMkComplex r' i', h1 || h2)
      EIndex _ n ix -> do
        (ix', _) <- goIx ix
        let isHit = case ix' of
              RIxVar v s -> nameId v == srcVar && isJust (eqSIx s srcSh) && not (hasCustomLay (rawNodeDigest n))
              _ -> False
        Just (mkIndex n ix', isHit)
      EReduce _ m s v b ->
        if binderId v == ixVar
          then Just (mkReduce m s v b, False)
          else (\(b', h) -> (mkReduce m s v b', h)) <$> goEUnder v b
      EScalarPrim _ spec args -> (\(a', h) -> (mkScalarPrim spec a', h)) <$> goH args
      EAnnotate _ _ x -> goE x
      _ -> Nothing

    goEUnder :: forall r m m2 t. (DExt l' m) => NameBinder r m m2 -> RawExpr m2 t -> Maybe (RawExpr m2 t, Bool)
    goEUnder b body =
      case dExtTrans (Ext @l' @m) (binderExt b) of
        Ext -> goE body

    goH :: forall m ts. (DExt l' m) => HExprArgs m ts -> Maybe (HExprArgs m ts, Bool)
    goH HANil = Just (HANil, False)
    goH (HACons e r) = do
      (e', h1) <- goE e
      (r', h2) <- goH r
      Just (HACons e' r', h1 || h2)

    goIx :: forall m k. (DExt l' m) => RawIx m k -> Maybe (RawIx m k, Bool)
    goIx ix =
      case substIx ix of
        Nothing -> Nothing
        Just ix1 ->
          let ix2 = simplifyIx ix1
           in Just (ix2, False)

    substIx :: forall m k. (DExt l' m) => RawIx m k -> Maybe (RawIx m k)
    substIx = \case
      RIxVar v s
        | nameId v == ixVar ->
            case eqSIx s dstSh of
              Just Refl -> Just (sinkIx subIx)
              Nothing -> Nothing
        | otherwise -> Just (RIxVar v s)
      e@(RIxConst {}) -> Just e
      RIxPair a b -> RIxPair <$> substIx a <*> substIx b
      RIxFst a -> RIxFst <$> substIx a
      RIxSnd a -> RIxSnd <$> substIx a
      RIxInL sb a -> RIxInL sb <$> substIx a
      RIxInR sa b -> RIxInR sa <$> substIx b
      RIxTag p a -> RIxTag p <$> substIx a
      RIxUntag a -> RIxUntag <$> substIx a
      RIxApplyIso iso a -> RIxApplyIso iso <$> substIx a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> substIx a
      RIxFromOrd s e -> RIxFromOrd s . fst <$> goE e

    -- Simplify pair/projection/swap identities so transposed indices collapse
    -- directly to @RIxVar srcVar srcSh@.
    simplifyIx :: forall m k. RawIx m k -> RawIx m k
    simplifyIx = \case
      RIxPair a b ->
        let a' = simplifyIx a
            b' = simplifyIx b
         in case (a', b') of
              (RIxFst p1, RIxSnd p2)
                | ixSameVar p1 p2,
                  Just Refl <- eqSIx (rawIxShape p1) (SIxProd (rawIxShape a') (rawIxShape b')) ->
                    p1
              _ -> RIxPair a' b'
      RIxFst a ->
        case simplifyIx a of
          RIxPair x _ -> x
          RIxApplyIso (IsoSwap _ _) p -> simplifyIx (RIxSnd p)
          a' -> RIxFst a'
      RIxSnd a ->
        case simplifyIx a of
          RIxPair _ y -> y
          RIxApplyIso (IsoSwap _ _) p -> simplifyIx (RIxFst p)
          a' -> RIxSnd a'
      RIxApplyIso iso a ->
        let a' = simplifyIx a
         in case iso of
              IsoRefl _ -> a'
              IsoSwap _ _ ->
                case a' of
                  RIxPair x y -> simplifyIx (RIxPair y x)
                  RIxApplyIso (IsoSwap _ _) p -> p
                  _ -> RIxApplyIso iso a'
              IsoComp f g -> simplifyIx (RIxApplyIso f (simplifyIx (RIxApplyIso g a')))
              _ -> RIxApplyIso iso a'
      RIxTag p a -> RIxTag p (simplifyIx a)
      RIxUntag a ->
        case simplifyIx a of
          RIxTag _ x -> x
          a' -> RIxUntag a'
      RIxInL sb a -> RIxInL sb (simplifyIx a)
      RIxInR sa b -> RIxInR sa (simplifyIx b)
      RIxApplyPrism pr a -> RIxApplyPrism pr (simplifyIx a)
      e -> e

    ixSameVar :: forall m k1 k2. RawIx m k1 -> RawIx m k2 -> Bool
    ixSameVar (RIxVar v1 s1) (RIxVar v2 s2) = nameId v1 == nameId v2 && isJust (eqSIx s1 s2)
    ixSameVar (RIxFst p1) (RIxFst p2) = ixSameVar p1 p2
    ixSameVar (RIxSnd p1) (RIxSnd p2) = ixSameVar p1 p2
    ixSameVar _ _ = False

--------------------------------------------------------------------------------
-- 3. 1D Stencil Halo Tiler (`window1DTab` / `AffineWindow1D`)
--------------------------------------------------------------------------------

-- | Match result for a 1D sliding-window stencil (@stride == 1@) reading from
-- a materialized contiguous input tensor @stSrcNode@.
--
-- Rewrites the matched @EGuardedAffine@ expression inside 'stHaloBindings' to
-- read from a temporary halo-staged @MTab@ with ID 'stHaloTabId' indexed at
-- @localOut + dilation * k@ (zero-padded at boundaries during halo staging).
data Stencil1DMatch where
  Stencil1DMatch ::
    (TensorScalar a) =>
    { stOutDim :: !Int,
      stInDim :: !Int,
      stDilation :: !Int,
      stPad :: !Int,
      stHaloSpan :: !Int, -- dilation * (kerSz - 1)
      stSrcNode :: !(RawNode n sIx a),
      stLocalVar :: !Int, -- fresh IxVar holding local tile offset [0 .. curT)
      stHaloTabId :: !Int, -- fresh MTab ID holding (curT + haloSpan) staged elements
      stHaloBindings :: ![SomeClusterBinding l]
    } ->
    Stencil1DMatch

-- | Detect a 1D stride-1 sliding-window stencil (@AffineWindow1D@) in a
-- 'ClusterFor' over a 1D output domain so CPU (L1 stack) and CUDA (@__shared__@)
-- can stage @(tile + haloSpan)@ input elements once per tile with zero
-- bounds-checking branches inside the inner kernel loop.
matchStencil1D ::
  forall l i.
  DimEnv ->
  (Digest -> Bool) -> -- hasCustomLayout
  SIx i ->
  Int -> -- nElems
  Int -> -- ixVar
  [SomeClusterBinding l] ->
  Maybe Stencil1DMatch
matchStencil1D dEnv hasCustomLay cfSh nElems ixVar bindings
  | nElems < 32 = Nothing
  | not (is1DShape cfSh) = Nothing
  | otherwise =
      case findFirstWindow bindings of
        Nothing -> Nothing
        Just (FoundWin inN dil pad haloSpan (srcNode :: RawNode n0 sIx a)) ->
          let srcDig = rawNodeDigest srcNode
              srcSh = rawNodeShape srcNode
           in if haloSpan <= 0 || haloSpan > 32 || hasCustomLay srcDig
                then Nothing
                else
                  let localVar = ixVar + 910001
                      haloTabId = 920001
                      rewritten = map (rewriteBinding (Proxy @a) srcDig srcSh dil pad haloSpan localVar haloTabId) bindings
                   in Just
                        Stencil1DMatch
                          { stOutDim = nElems,
                            stInDim = inN,
                            stDilation = dil,
                            stPad = pad,
                            stHaloSpan = haloSpan,
                            stSrcNode = srcNode,
                            stLocalVar = localVar,
                            stHaloTabId = haloTabId,
                            stHaloBindings = rewritten
                          }
  where
    is1DShape :: forall k. SIx k -> Bool
    is1DShape = \case
      SIxFin _ -> True
      SIxDyn _ -> True
      _ -> False

    findFirstWindow :: [SomeClusterBinding l] -> Maybe FoundWin
    findFirstWindow [] = Nothing
    findFirstWindow (SomeClusterBinding _ _ _ _ _ e : rest) =
      case findInExpr e of
        Just fw -> Just fw
        Nothing -> findFirstWindow rest

    ixUsesVar :: forall m k. Int -> RawIx m k -> Bool
    ixUsesVar v = \case
      RIxVar v' _ -> nameId v' == v
      RIxConst {} -> False
      RIxPair a b -> ixUsesVar v a || ixUsesVar v b
      RIxFst a -> ixUsesVar v a
      RIxSnd a -> ixUsesVar v a
      RIxInL _ a -> ixUsesVar v a
      RIxInR _ b -> ixUsesVar v b
      RIxTag _ a -> ixUsesVar v a
      RIxUntag a -> ixUsesVar v a
      RIxApplyIso _ a -> ixUsesVar v a
      RIxApplyPrism _ a -> ixUsesVar v a
      RIxFromOrd _ e -> exprUsesIxVar v e

    exprUsesIxVar :: forall m u. Int -> RawExpr m u -> Bool
    exprUsesIxVar v = \case
      ELit {} -> False
      EScalarVar {} -> False
      EOrd _ ix -> ixUsesVar v ix
      EShapeSize {} -> False
      EUnOp _ _ x -> exprUsesIxVar v x
      EBinOp _ _ x y -> exprUsesIxVar v x || exprUsesIxVar v y
      ECmp _ _ x y -> exprUsesIxVar v x || exprUsesIxVar v y
      ESelect _ c t f -> exprUsesIxVar v c || exprUsesIxVar v t || exprUsesIxVar v f
      EIf _ c t f -> exprUsesIxVar v c || exprUsesIxVar v t || exprUsesIxVar v f
      ELet _ _ r b -> exprUsesIxVar v r || exprUsesIxVar v b
      ECast _ x -> exprUsesIxVar v x
      ERealPart _ x -> exprUsesIxVar v x
      EImagPart _ x -> exprUsesIxVar v x
      EMkComplex _ r i -> exprUsesIxVar v r || exprUsesIxVar v i
      EIndex _ _ ix -> ixUsesVar v ix
      EAnnotate _ _ x -> exprUsesIxVar v x
      _ -> True

    findInExpr :: forall m t. RawExpr m t -> Maybe FoundWin
    findInExpr = \case
      EGuardedAffine _ (AffineWindow1D _ sKer sIn 1 dil pad) (RIxPair (RIxVar ov _) kIx) dv (EIndex _ srcNode (RIxVar dv' _))
        | nameId ov == ixVar && nameId dv' == binderId dv && dil >= 1 && not (ixUsesVar ixVar kIx) ->
            let kerSz = sixEvalSize dEnv sKer
             in Just (FoundWin (sixEvalSize dEnv sIn) dil pad (dil * max 0 (kerSz - 1)) srcNode)
      EReduce _ _ _ _ body -> findInExpr body
      EUnOp _ _ x -> findInExpr x
      EBinOp _ _ x y -> firstJust (findInExpr x) (findInExpr y)
      ESelect _ _ t f -> firstJust (findInExpr t) (findInExpr f)
      EIf _ _ t f -> firstJust (findInExpr t) (findInExpr f)
      ELet _ _ r b -> firstJust (findInExpr r) (findInExpr b)
      EAnnotate _ _ x -> findInExpr x
      _ -> Nothing

    firstJust (Just x) _ = Just x
    firstJust Nothing y = y

    rewriteBinding ::
      forall a sIx.
      (TensorScalar a) =>
      Proxy a ->
      Digest ->
      SIx sIx ->
      Int ->
      Int ->
      Int ->
      Int ->
      Int ->
      SomeClusterBinding l ->
      SomeClusterBinding l
    rewriteBinding _ srcDig srcSh dil pad haloSpan localVar haloTabId (SomeClusterBinding dig sVar isMan sProxy bSh expr) =
      SomeClusterBinding dig sVar isMan sProxy bSh (rwExpr expr)
      where
        rwExpr :: forall m t. RawExpr m t -> RawExpr m t
        rwExpr = \case
          e@(EGuardedAffine _ (AffineWindow1D _ sKer _ 1 dil' pad') (RIxPair (RIxVar ov _) kIx) dv (EIndex _ (srcNode :: RawNode m' sIx' b) (RIxVar dv' _)))
            | nameId ov == ixVar
                && nameId dv' == binderId dv
                && dil' == dil
                && pad' == pad
                && dil' * max 0 (sixEvalSize dEnv sKer - 1) <= haloSpan
                && rawNodeDigest srcNode == srcDig
                && not (ixUsesVar ixVar kIx) ->
                case eqT @b @a of
                  Just Refl ->
                    let localOrd = mkOrd (RIxVar (unsafeNameInScope localVar) cfSh)
                        kOrd = mkOrd kIx
                        hOrd =
                          if dil == 1
                            then mkBinOp BAdd localOrd kOrd
                            else mkBinOp BAdd localOrd (mkBinOp BMul (mkLit (fromIntegral dil :: Int64)) kOrd)
                     in mkReadMTab (unsafeNameInScope haloTabId) srcSh (RIxFromOrd srcSh hOrd)
                  Nothing -> e
          EUnOp _ op x -> mkUnOp op (rwExpr x)
          EBinOp _ op x y -> mkBinOp op (rwExpr x) (rwExpr y)
          ECmp _ op x y -> mkCmp op (rwExpr x) (rwExpr y)
          ESelect _ c t f -> mkSelect (rwExpr c) (rwExpr t) (rwExpr f)
          EIf _ c t f -> mkIf (rwExpr c) (rwExpr t) (rwExpr f)
          ELet _ v r b -> mkLet v (rwExpr r) (rwExpr b)
          ECast _ x -> mkCast (rwExpr x)
          ERealPart _ x -> mkRealPart (rwExpr x)
          EImagPart _ x -> mkImagPart (rwExpr x)
          EMkComplex _ r i -> mkMkComplex (rwExpr r) (rwExpr i)
          EReduce _ m s v b -> mkReduce m s v (rwExpr b)
          EAnnotate _ _ x -> rwExpr x
          e -> e

data FoundWin where
  FoundWin ::
    (TensorScalar a) =>
    !Int -> -- inN
    !Int -> -- dil
    !Int -> -- pad
    !Int -> -- haloSpan
    !(RawNode n sIx a) ->
    FoundWin

--------------------------------------------------------------------------------
-- 3B. 2D Periodic Radius-1 Stencil Halo Tiler (CUDA 16x16 / 8x8 __shared__)
--------------------------------------------------------------------------------

-- | One 2D input plane @(srcNode, planeElemOff)@ staged into a @(tile+2)x(tile+2)@
-- @__shared__@ halo tile by 'matchStencil2D'.
data Stencil2DPlane where
  Stencil2DPlane ::
    (TensorScalar a) =>
    { s2pSrcNode :: !(RawNode n sIx a),
      s2pPlaneElemOff :: !Int, -- flat element offset of this [H, W] plane inside srcNode
      s2pHaloTabId :: !Int -- fresh MTab ID bound to (tile+2)*(tile+2) __shared__ array
    } ->
    Stencil2DPlane

-- | Match result for a 2D periodic radius-1 stencil 'ClusterFor' over @[H, W]@
-- (e.g., Gray-Scott 9-point Laplacian on @[64, 64]@ with 2 planes @u@, @v@).
data Stencil2DMatch where
  Stencil2DMatch ::
    { s2Rows :: !Int,
      s2Cols :: !Int,
      s2TileDim :: !Int, -- T (16 or 8)
      s2LocalYVar :: !Int, -- fresh IxVar bound to threadIdx.y in [0, T)
      s2LocalXVar :: !Int, -- fresh IxVar bound to threadIdx.x in [0, T)
      s2Planes :: ![Stencil2DPlane], -- 1..2 staged halo planes
      s2HaloBindings :: ![SomeClusterBinding l]
    } ->
    Stencil2DMatch

data FoundPlane2D where
  FoundPlane2D :: (TensorScalar a) => !(RawNode n sIx a) -> !Int -> FoundPlane2D

-- | Detect a 2D periodic radius-1 stencil over @SIxProd sH sW@ (@H >= 16, W >= 16@)
-- where one or two canonical-layout input planes are read at @>= 3@ distinct
-- @(dr, dc) in {-1, 0, +1}^2@ periodic offsets, rewriting those reads to
-- @EReadMTab@ into @(tileDim + 2)^2@ @__shared__@ halo tiles.
matchStencil2D ::
  forall l i.
  DimEnv ->
  (Digest -> Bool) -> -- hasCustomLayout
  Int -> -- tileDim (e.g. 16 or 8)
  SIx i ->
  Int -> -- ixVar
  [SomeClusterBinding l] ->
  Maybe Stencil2DMatch
matchStencil2D dEnv hasCustomLay tileDim cfSh ixVar bindings =
  case cfSh of
    SIxProd sH sW ->
      let h = sixEvalSize dEnv sH
          w = sixEvalSize dEnv sW
          haloW = tileDim + 2
          haloSz = haloW * haloW
       in if h < 16 || w < 16 || tileDim < 4
            then Nothing
            else
              let -- Collect (srcDig, planeOff) -> (FoundPlane2D, Set (dr, dc))
                  planeHits = foldl' (collectBinding h w) Map.empty bindings
                  qualified =
                    take 2 $
                      sortOn (\(_, (_, offs)) -> Down (Set.size offs)) $
                        [ entry
                          | entry@((srcDig, _), (_, offs)) <- Map.toList planeHits,
                            Set.size offs >= 3,
                            not (hasCustomLay srcDig)
                        ]
               in if null qualified
                    then Nothing
                    else case someNatVal (fromIntegral haloSz) of
                      SomeNat (pHalo :: Proxy hSz) ->
                        let haloSh = SIxFin pHalo
                            localYVar = ixVar + 930001
                            localXVar = ixVar + 930002
                            indexedPlanes =
                              [ ( (srcDig, pOff),
                                  case fp of
                                    FoundPlane2D srcN _ ->
                                      Stencil2DPlane srcN pOff (940001 + idx)
                                )
                                | (idx, ((srcDig, pOff), (fp, _))) <- zip [0 :: Int ..] qualified
                              ]
                            planeMap = Map.fromList [(k, s2pHaloTabId pl) | (k, pl) <- indexedPlanes]
                            planes = map snd indexedPlanes
                            rewritten = map (rewriteBind h w haloW haloSh localYVar localXVar planeMap) bindings
                         in Just
                              Stencil2DMatch
                                { s2Rows = h,
                                  s2Cols = w,
                                  s2TileDim = tileDim,
                                  s2LocalYVar = localYVar,
                                  s2LocalXVar = localXVar,
                                  s2Planes = planes,
                                  s2HaloBindings = rewritten
                                }
    _ -> Nothing
  where
    -- Track scalar ELet bindings that represent (axis: 0=row, 1=col; delta in {-1, 0, +1}).
    matchAxisOrdExpr :: forall m. Int -> Int -> IM.IntMap (Int, Int) -> RawExpr m Int64 -> Maybe (Int, Int)
    matchAxisOrdExpr h w lEnv = \case
      EScalarVar _ vid _ -> IM.lookup (nameId vid) lEnv
      EOrd _ (RIxFst (RIxVar v _)) | nameId v == ixVar -> Just (0, 0)
      EOrd _ (RIxSnd (RIxVar v _)) | nameId v == ixVar -> Just (1, 0)
      EBinOp _ BRem (EBinOp _ BAdd lhs (ELit _ k)) (ELit _ m) ->
        matchShiftedMod h w lEnv lhs k m
      EBinOp _ BRem (EBinOp _ BAdd (ELit _ k) rhs) (ELit _ m) ->
        matchShiftedMod h w lEnv rhs k m
      EBinOp _ BRem (EBinOp _ BAdd lhs (ELit _ k)) (EShapeSize _ s) ->
        matchShiftedMod h w lEnv lhs k (fromIntegral (sixEvalSize dEnv s))
      EBinOp _ BRem (EBinOp _ BAdd (ELit _ k) rhs) (EShapeSize _ s) ->
        matchShiftedMod h w lEnv rhs k (fromIntegral (sixEvalSize dEnv s))
      EAnnotate _ _ x -> matchAxisOrdExpr h w lEnv x
      _ -> Nothing

    matchShiftedMod :: forall m. Int -> Int -> IM.IntMap (Int, Int) -> RawExpr m Int64 -> Int64 -> Int64 -> Maybe (Int, Int)
    matchShiftedMod h w lEnv baseE k m =
      case matchAxisOrdExpr h w lEnv baseE of
        Just (ax, 0) ->
          let dim = if ax == 0 then h else w
           in if m == fromIntegral dim
                then
                  let r = fromIntegral (k `mod` fromIntegral dim) :: Int
                   in if r == 0
                        then Just (ax, 0)
                        else
                          if r == 1
                            then Just (ax, 1)
                            else
                              if r == dim - 1
                                then Just (ax, -1)
                                else Nothing
                else Nothing
        _ -> Nothing

    matchAxisIx :: forall m k. Int -> Int -> IM.IntMap (Int, Int) -> Int -> RawIx m k -> Maybe Int
    matchAxisIx h w lEnv wantAx = \case
      RIxFst (RIxVar v _) | nameId v == ixVar && wantAx == 0 -> Just 0
      RIxSnd (RIxVar v _) | nameId v == ixVar && wantAx == 1 -> Just 0
      RIxApplyIso (IsoShift _ s) inner -> do
        d0 <- matchAxisIx h w lEnv wantAx inner
        let dim = if wantAx == 0 then h else w
            r = (d0 + s) `mod` dim
         in if r == 0 then Just 0 else if r == 1 then Just 1 else if r == dim - 1 then Just (-1) else Nothing
      RIxFromOrd _ e ->
        case matchAxisOrdExpr h w lEnv e of
          Just (ax, d) | ax == wantAx -> Just d
          _ -> Nothing
      RIxTag _ inner -> matchAxisIx h w lEnv wantAx inner
      RIxUntag inner -> matchAxisIx h w lEnv wantAx inner
      _ -> Nothing

    -- Match a 2D periodic stencil read on either [H, W] (planeOff = 0)
    -- or [C, H, W] (RIxPair (RIxConst p _) inner, planeOff = p * H * W).
    matchStencil2DIx :: forall m k. Int -> Int -> IM.IntMap (Int, Int) -> RawIx m k -> Maybe (Int, Int, Int)
    matchStencil2DIx h w lEnv = \case
      RIxVar v _ | nameId v == ixVar -> Just (0, 0, 0)
      RIxPair (RIxConst p _) inner
        | sixEvalSize dEnv (rawIxShape inner) == h * w -> do
            (_, dr, dc) <- matchStencil2DIx h w lEnv inner
            Just (p * h * w, dr, dc)
      RIxPair rIx cIx
        | sixEvalSize dEnv (rawIxShape rIx) == h && sixEvalSize dEnv (rawIxShape cIx) == w -> do
            dr <- matchAxisIx h w lEnv 0 rIx
            dc <- matchAxisIx h w lEnv 1 cIx
            Just (0, dr, dc)
      RIxTag _ inner -> matchStencil2DIx h w lEnv inner
      RIxUntag inner -> matchStencil2DIx h w lEnv inner
      _ -> Nothing

    collectBinding ::
      Int ->
      Int ->
      Map.Map (Digest, Int) (FoundPlane2D, Set.Set (Int, Int)) ->
      SomeClusterBinding l ->
      Map.Map (Digest, Int) (FoundPlane2D, Set.Set (Int, Int))
    collectBinding h w acc (SomeClusterBinding _ _ _ _ _ expr) = goE IM.empty acc expr
      where
        goH :: forall m ts. IM.IntMap (Int, Int) -> Map.Map (Digest, Int) (FoundPlane2D, Set.Set (Int, Int)) -> HExprArgs m ts -> Map.Map (Digest, Int) (FoundPlane2D, Set.Set (Int, Int))
        goH _ m HANil = m
        goH lEnv m (HACons e r) = goH lEnv (goE lEnv m e) r
        goE :: forall m t. IM.IntMap (Int, Int) -> Map.Map (Digest, Int) (FoundPlane2D, Set.Set (Int, Int)) -> RawExpr m t -> Map.Map (Digest, Int) (FoundPlane2D, Set.Set (Int, Int))
        goE lEnv m = \case
          EUnOp _ _ x -> goE lEnv m x
          EBinOp _ _ x y -> goE lEnv (goE lEnv m x) y
          ECmp _ _ x y -> goE lEnv (goE lEnv m x) y
          ESelect _ c t f -> goE lEnv (goE lEnv (goE lEnv m c) t) f
          EIf _ c t f -> goE lEnv (goE lEnv (goE lEnv m c) t) f
          ELet _ b (r :: RawExpr m rt) body ->
            let vid = binderId b
                m1 = goE lEnv m r
                lEnv' = case eqT @rt @Int64 of
                  Just Refl -> case matchAxisOrdExpr h w lEnv r of
                    Just pair -> IM.insert vid pair lEnv
                    Nothing -> IM.delete vid lEnv
                  Nothing -> IM.delete vid lEnv
             in goE lEnv' m1 body
          ECast _ x -> goE lEnv m x
          ERealPart _ x -> goE lEnv m x
          EImagPart _ x -> goE lEnv m x
          EMkComplex _ r i -> goE lEnv (goE lEnv m r) i
          EIndex _ srcN ix ->
            case matchStencil2DIx h w lEnv ix of
              Just (pOff, dr, dc) ->
                let k = (rawNodeDigest srcN, pOff)
                 in Map.insertWith
                      (\(_, s1) (fp0, s0) -> (fp0, Set.union s1 s0))
                      k
                      (FoundPlane2D srcN pOff, Set.singleton (dr, dc))
                      m
              Nothing -> m
          EReduce _ _ _ rv b -> if binderId rv == ixVar then m else goE lEnv m b
          EScalarPrim _ _ args -> goH lEnv m args
          EAnnotate _ _ x -> goE lEnv m x
          _ -> m

    rewriteBind ::
      forall hSz.
      Int ->
      Int ->
      Int ->
      SIx hSz ->
      Int ->
      Int ->
      Map.Map (Digest, Int) Int ->
      SomeClusterBinding l ->
      SomeClusterBinding l
    rewriteBind h w haloW haloSh localYVar localXVar planeMap (SomeClusterBinding d sv isMan nEl eB expr) =
      SomeClusterBinding d sv isMan nEl eB (rwE IM.empty expr)
      where
        haloW64 = fromIntegral haloW :: Int64
        rwH :: forall m ts. IM.IntMap (Int, Int) -> HExprArgs m ts -> HExprArgs m ts
        rwH _ HANil = HANil
        rwH lEnv (HACons e r) = HACons (rwE lEnv e) (rwH lEnv r)
        rwE :: forall m t. IM.IntMap (Int, Int) -> RawExpr m t -> RawExpr m t
        rwE lEnv = \case
          EUnOp _ op x -> mkUnOp op (rwE lEnv x)
          EBinOp _ op x y -> mkBinOp op (rwE lEnv x) (rwE lEnv y)
          ECmp _ op x y -> mkCmp op (rwE lEnv x) (rwE lEnv y)
          ESelect _ c t f -> mkSelect (rwE lEnv c) (rwE lEnv t) (rwE lEnv f)
          EIf _ c t f -> mkIf (rwE lEnv c) (rwE lEnv t) (rwE lEnv f)
          ELet _ b (r :: RawExpr m rt) body ->
            let vid = binderId b
                r' = rwE lEnv r
                lEnv' = case eqT @rt @Int64 of
                  Just Refl -> case matchAxisOrdExpr h w lEnv r of
                    Just pair -> IM.insert vid pair lEnv
                    Nothing -> IM.delete vid lEnv
                  Nothing -> IM.delete vid lEnv
             in mkLet b r' (rwE lEnv' body)
          ECast _ x -> mkCast (rwE lEnv x)
          ERealPart _ x -> mkRealPart (rwE lEnv x)
          EImagPart _ x -> mkImagPart (rwE lEnv x)
          EMkComplex _ r i -> mkMkComplex (rwE lEnv r) (rwE lEnv i)
          e@(EIndex _ srcN ix) ->
            case matchStencil2DIx h w lEnv ix of
              Just (pOff, dr, dc)
                | Just tabId <- Map.lookup (rawNodeDigest srcN, pOff) planeMap ->
                    let lyE = mkOrd (RIxVar (unsafeNameInScope localYVar) haloSh)
                        lxE = mkOrd (RIxVar (unsafeNameInScope localXVar) haloSh)
                        rOff = fromIntegral (1 + dr) :: Int64
                        cOff = fromIntegral (1 + dc) :: Int64
                        ryE = if rOff == 0 then lyE else mkBinOp BAdd lyE (mkLit rOff)
                        rxE = if cOff == 0 then lxE else mkBinOp BAdd lxE (mkLit cOff)
                        flatHaloE = mkBinOp BAdd (mkBinOp BMul ryE (mkLit haloW64)) rxE
                     in mkReadMTab (unsafeNameInScope tabId) haloSh (RIxFromOrd haloSh flatHaloE)
              _ -> e
          EReduce _ m s rv b -> if binderId rv == ixVar then mkReduce m s rv b else mkReduce m s rv (rwE lEnv b)
          EScalarPrim _ sp args -> mkScalarPrim sp (rwH lEnv args)
          EAnnotate _ attrs x -> mkAnnotateExpr attrs (rwE lEnv x)
          other -> other

--------------------------------------------------------------------------------
-- 4. Top-Level Inner Reduction Matcher & SIMD Body Emitter
--------------------------------------------------------------------------------

-- | Witness selecting one of the SIMD-vectorizable reduction monoids
-- ('SimdRedAdd', 'SimdRedMax', 'SimdRedMin') inside polymorphic CPU SIMD workers.
data SimdReduceOp
  = SimdRedAdd
  | SimdRedMax
  | SimdRedMin
  deriving stock (Eq, Ord, Show)

-- | Vectorization geometry for a SIMD-eligible inner reduction ('matchTopReduce'
-- or hoisted reduction in 'evalHoistedReducesCPU').
data ReduceVecPlan = ReduceVecPlan
  { rvpFlat :: !Bool,
    rvpOuterDim :: !Int,
    rvpInnerDim :: !Int
  }
  deriving stock (Eq, Ord, Show)

-- | A leading 'ELet' binding hoisted out of a top-level 'EReduce' (e.g.
-- softmax row-max or LICM-hoisted scalar invariant) that must be bound in
-- @leScalarVars@ before executing the reduction loop.
data TopReduceLet where
  TopReduceLet :: (TensorScalar b) => !Int -> !(RawExpr n b) -> TopReduceLet

-- | Match result for a 'ClusterFor' whose leading binding is an 'EReduce'
-- (optionally wrapped in leading 'ELet' bindings, e.g. row-wise @softmax@
-- max\/sum, @layerNorm@ mean\/var, @logSumExpIx@, @dot@, or global
-- @sumIx@\/@maxIx@), optionally followed by fused @postBs@.
data TopReduceMatch where
  TopReduceMatch ::
    (TensorScalar a) =>
    { trPreLets :: ![TopReduceLet],
      trMonoid :: !(MonoidSpec a),
      trElemProxy :: !(Proxy a),
      trRedDim :: !Int,
      trRedVar :: !Int,
      trBody :: !(RawExpr m a),
      trDigest :: !Digest,
      trScalarVar :: !Int,
      trManifest :: !Bool,
      trPostBindings :: ![SomeClusterBinding l],
      trSimdOp :: !(Maybe SimdReduceOp),
      trSimdVecPlan :: !(Maybe ReduceVecPlan)
    } ->
    TopReduceMatch

-- | Existential helper for lifting a single 'EReduce' out of enclosing pure
-- unary/binary post-processing (e.g. @sumIx (...) + sn2 * (v ! i)@ or
-- @eps * (logA - logSumExpIx ...)@).
data SomeExtractedTopRed where
  SomeExtractedTopRed ::
    (TensorScalar r) =>
    !(MonoidSpec r) ->
    !(SIx sR) ->
    !Int ->
    !(RawExpr m r) ->
    SomeExtractedTopRed

-- | Match a 'ClusterFor' whose first binding is a top-level 'EReduce' (possibly
-- wrapped in leading 'ELet's from CSE/LICM and/or pure scalar post-processing
-- such as @sumIx (...) + sn2 * (v ! i)@ or @eps * (logA - logSumExpIx ...)@)
-- with @redDim >= 8@, checking whether its body is SIMD-vectorizable along
-- @redVar@ for CPU SIMD and exposing full metadata for CUDA warp-shuffle \/
-- block-tree \/ KeOps 2D tiled parallel reduction.
matchTopReduce ::
  forall l.
  DimEnv ->
  (Digest -> LayoutVecCap) ->
  [SomeClusterBinding l] ->
  Maybe TopReduceMatch
matchTopReduce dEnv layoutCap bsAll = case bsAll of
  (SomeClusterBinding dig sVar isMan nEl eb topExpr : postBs) ->
    case peelLets [] topExpr of
      Just m -> Just m
      Nothing -> peelWrappedLets [] topExpr
    where
      mkMatch ::
        forall r m sR.
        (TensorScalar r) =>
        [TopReduceLet] ->
        MonoidSpec r ->
        SIx sR ->
        Int ->
        RawExpr m r ->
        Digest ->
        Int ->
        Bool ->
        [SomeClusterBinding l] ->
        Maybe TopReduceMatch
      mkMatch revLets mon sRed redVarId body rDig rSVar rMan rPostBs =
        let redDim = sixEvalSize dEnv sRed
         in if redDim < 8
              then Nothing
              else
                let mOpTag :: Maybe SimdReduceOp
                    mOpTag = case msFastKind mon of
                      MonoidFastAdd -> Just SimdRedAdd
                      MonoidFastMax -> Just SimdRedMax
                      MonoidFastMin -> Just SimdRedMin
                      _ -> Nothing
                    mVecPlan = case mOpTag of
                      Just _ -> analyzeReduceVec dEnv layoutCap sRed redVarId body
                      Nothing -> Nothing
                 in Just
                      TopReduceMatch
                        { trPreLets = reverse revLets,
                          trMonoid = mon,
                          trElemProxy = Proxy @r,
                          trRedDim = redDim,
                          trRedVar = redVarId,
                          trBody = body,
                          trDigest = rDig,
                          trScalarVar = rSVar,
                          trManifest = rMan,
                          trPostBindings = rPostBs,
                          trSimdOp = mOpTag,
                          trSimdVecPlan = mVecPlan
                        }

      peelLets :: forall m a. (TensorScalar a) => [TopReduceLet] -> RawExpr m a -> Maybe TopReduceMatch
      peelLets revLets = \case
        ELet _ b rhs inner -> peelLets (TopReduceLet (binderId b) rhs : revLets) inner
        EReduce _ mon sRed redVar body ->
          mkMatch revLets mon sRed (binderId redVar) body dig (nameId sVar) isMan postBs
        _ -> Nothing

      hasReduceAtLeast :: forall m b. Int -> RawExpr m b -> Bool
      hasReduceAtLeast thresh = go
        where
          goH :: forall s ts. HExprArgs s ts -> Bool
          goH HANil = False
          goH (HACons e r) = go e || goH r
          go :: forall s c. RawExpr s c -> Bool
          go = \case
            EReduce _ _ s _ bd -> sixEvalSize dEnv s >= thresh || go bd
            EUnOp _ _ x -> go x
            EBinOp _ _ x y -> go x || go y
            ECmp _ _ x y -> go x || go y
            ESelect _ c t f -> go c || go t || go f
            EIf _ c t f -> go c || go t || go f
            ELet _ _ r bd -> go r || go bd
            ECast _ x -> go x
            ERealPart _ x -> go x
            EImagPart _ x -> go x
            EMkComplex _ r im -> go r || go im
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> go x
            ERunSTScalar {} -> True
            EGuardedAffine _ _ _ _ bd -> go bd
            _ -> False

      maxScIdExpr :: forall m b. RawExpr m b -> Int
      maxScIdExpr = go
        where
          goH :: forall s ts. HExprArgs s ts -> Int
          goH HANil = 0
          goH (HACons e r) = max (go e) (goH r)
          go :: forall s c. RawExpr s c -> Int
          go = \case
            EScalarVar _ v _ -> nameId v
            EUnOp _ _ x -> go x
            EBinOp _ _ x y -> max (go x) (go y)
            ECmp _ _ x y -> max (go x) (go y)
            ESelect _ c t f -> max (go c) (max (go t) (go f))
            EIf _ c t f -> max (go c) (max (go t) (go f))
            ELet _ b r bd -> max (binderId b) (max (go r) (go bd))
            ECast _ x -> go x
            ERealPart _ x -> go x
            EImagPart _ x -> go x
            EMkComplex _ r im -> max (go r) (go im)
            EReduce _ _ _ b bd -> max (binderId b) (go bd)
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> go x
            EGuardedAffine _ _ _ b bd -> max (binderId b) (go bd)
            _ -> 0

      freshSVarId :: Int
      freshSVarId =
        1 + foldl' (\acc (SomeClusterBinding _ sv _ _ _ ex) -> max acc (max (nameId sv) (maxScIdExpr ex))) 0 bsAll

      peelWrappedLets :: forall m a. (TensorScalar a) => [TopReduceLet] -> RawExpr m a -> Maybe TopReduceMatch
      peelWrappedLets revLets = \case
        ELet _ b rhs inner
          | not (hasReduceAtLeast 8 rhs) ->
              peelWrappedLets (TopReduceLet (binderId b) rhs : revLets) inner
        expr ->
          case extractWrap expr of
            Just (wrappedExpr, SomeExtractedTopRed mon sRed redVarId body) ->
              let postB = SomeClusterBinding dig sVar isMan nEl eb (unsafeCoerce wrappedExpr :: RawExpr l a)
               in mkMatch revLets mon sRed redVarId body dig freshSVarId False (postB : postBs)
            Nothing -> Nothing

      extractWrap ::
        forall m a.
        (TensorScalar a) =>
        RawExpr m a ->
        Maybe (RawExpr m a, SomeExtractedTopRed)
      extractWrap = \case
        EReduce redDig mon sRed redVar body ->
          let redDim = sixEvalSize dEnv sRed
           in if redDim >= 8 && not (hasReduceAtLeast 8 body)
                then
                  let fv :: Name ScR m
                      fv = unsafeNameInScope freshSVarId
                   in Just (EScalarVar redDig fv (Text.pack "wred"), SomeExtractedTopRed mon sRed (binderId redVar) body)
                else Nothing
        EAnnotate _ at x -> do
          (x', ex) <- extractWrap x
          pure (mkAnnotateExpr at x', ex)
        EUnOp _ op x -> do
          (x', ex) <- extractWrap x
          pure (mkUnOp op x', ex)
        ECast _ x -> do
          (x', ex) <- extractWrap x
          pure (mkCast x', ex)
        EBinOp _ op x y
          | not (hasReduceAtLeast 8 y) -> do
              (x', ex) <- extractWrap x
              pure (mkBinOp op x' y, ex)
          | not (hasReduceAtLeast 8 x) -> do
              (y', ex) <- extractWrap y
              pure (mkBinOp op x y', ex)
        _ -> Nothing
  _ -> Nothing

-- | Analyze whether a Float\/Double reduction over @sRed@ can be vectorized
-- either flatly across @[0, redDim)@ or row-by-row across @(outerDim, innerDim)@
-- (supporting row-padded 'LVCInnerRow' layouts such as @raytrace@!).
analyzeReduceVec ::
  forall n a r.
  (Typeable a) =>
  DimEnv ->
  (Digest -> LayoutVecCap) ->
  SIx r ->
  Int ->
  RawExpr n a ->
  Maybe ReduceVecPlan
analyzeReduceVec dEnv layoutCap sRed redVar body =
  let mMinVec = case (eqT @a @Float, eqT @a @Double) of
        (Just Refl, _) -> Just 4
        (_, Just Refl) -> Just 2
        _ -> Nothing
   in case mMinVec of
        Nothing -> Nothing
        Just minVec ->
          let redDim = sixEvalSize dEnv sRed
              bodySplit = exprUsesSplit redVar body
              needInnerRow = exprNeedsInnerRow body
              innerDim0 = innerContigDim dEnv sRed
              (flatMode, outerDim, innerDim) =
                if not bodySplit && not needInnerRow
                  then (True, 1, redDim)
                  else (False, redDim `div` max 1 innerDim0, innerDim0)
           in if innerDim < minVec || outerDim * innerDim /= redDim
                then Nothing
                else
                  if checkSingleVecExpr dEnv (Proxy @a) layoutCap redVar flatMode innerDim body
                    then Just (ReduceVecPlan flatMode outerDim innerDim)
                    else Nothing
  where
    isInnerRow dig = case layoutCap dig of
      LVCInnerRow _ -> True
      _ -> False
    exprNeedsInnerRow :: forall m t. RawExpr m t -> Bool
    exprNeedsInnerRow = go
      where
        goH :: forall m0 ts. HExprArgs m0 ts -> Bool
        goH HANil = False
        goH (HACons e r) = go e || goH r
        go :: forall m0 c. RawExpr m0 c -> Bool
        go = \case
          EUnOp _ _ x -> go x
          EBinOp _ _ x y -> go x || go y
          ECmp _ _ x y -> go x || go y
          ESelect _ c t f -> go c || go t || go f
          EIf _ c t f -> go c || go t || go f
          ELet _ _ r b -> go r || go b
          ECast _ x -> go x
          ERealPart _ x -> go x
          EImagPart _ x -> go x
          EMkComplex _ r i -> go r || go i
          EIndex _ nd _ -> isInnerRow (rawNodeDigest nd)
          EReduce _ _ _ _ b -> go b
          EScalarPrim _ _ args -> goH args
          EAnnotate _ _ x -> go x
          _ -> False

-- | Check whether a single 'RawExpr n a' is vectorizable along @redVar@ (reused
-- by 'matchTopReduce' and 'analyzeReduceVec').
checkSingleVecExpr ::
  forall n a.
  (Typeable a) =>
  DimEnv ->
  Proxy a ->
  (Digest -> LayoutVecCap) ->
  Int ->
  Bool -> -- flatMode
  Int -> -- innerDim
  RawExpr n a ->
  Bool
checkSingleVecExpr dEnv _ layoutCap redVar flatMode innerDim = goV IS.empty IS.empty IS.empty
  where
    goV :: forall m. IS.IntSet -> IS.IntSet -> IS.IntSet -> RawExpr m a -> Bool
    goV valVs maskVs nuVs e =
      if exprIsUniform dEnv redVar flatMode nuVs e
        then True
        else case e of
          ELit {} -> True
          EScalarVar _ vid _ -> IS.member (nameId vid) valVs
          EAnnotate _ _ x -> goV valVs maskVs nuVs x
          EUnOp _ op x -> unOpVectorizable op && goV valVs maskVs nuVs x
          EBinOp _ op x y ->
            binOpVectorizable op && goV valVs maskVs nuVs x && goV valVs maskVs nuVs y
          ESelect _ c t f ->
            goM valVs maskVs nuVs c && goV valVs maskVs nuVs t && goV valVs maskVs nuVs f
          EIf _ c t f ->
            exprIsUniform dEnv redVar flatMode nuVs c && goV valVs maskVs nuVs t && goV valVs maskVs nuVs f
          ELet _ b (rhs :: RawExpr m r) body ->
            let vid = binderId b
             in case (eqT @r @a, eqT @r @Bool) of
                  (Just Refl, _) ->
                    goV valVs maskVs nuVs rhs
                      && goV (IS.insert vid valVs) (IS.delete vid maskVs) (IS.insert vid nuVs) body
                  (_, Just Refl) ->
                    goM valVs maskVs nuVs rhs
                      && goV (IS.delete vid valVs) (IS.insert vid maskVs) (IS.insert vid nuVs) body
                  _ -> False
          EIndex _ node ix ->
            case classifyIx dEnv redVar flatMode ix of
              IxUniform -> True
              IxNonContig -> False
              acc -> layoutAllowsUnitAccess (layoutCap (rawNodeDigest node)) flatMode innerDim acc
          _ -> False

    goM :: forall m. IS.IntSet -> IS.IntSet -> IS.IntSet -> RawExpr m Bool -> Bool
    goM valVs maskVs nuVs e =
      if exprIsUniform dEnv redVar flatMode nuVs e
        then True
        else case e of
          ELit {} -> True
          EScalarVar _ vid _ -> IS.member (nameId vid) maskVs
          EAnnotate _ _ x -> goM valVs maskVs nuVs x
          EUnOp _ UNot x -> goM valVs maskVs nuVs x
          EBinOp _ BAnd x y -> goM valVs maskVs nuVs x && goM valVs maskVs nuVs y
          EBinOp _ BOr x y -> goM valVs maskVs nuVs x && goM valVs maskVs nuVs y
          ECmp _ _ (x :: RawExpr m c) y ->
            case eqT @c @a of
              Just Refl -> goV valVs maskVs nuVs x && goV valVs maskVs nuVs y
              Nothing -> False
          ESelect _ c t f ->
            goM valVs maskVs nuVs c && goM valVs maskVs nuVs t && goM valVs maskVs nuVs f
          ELet _ b (rhs :: RawExpr m r) body ->
            let vid = binderId b
             in case (eqT @r @a, eqT @r @Bool) of
                  (Just Refl, _) ->
                    goV valVs maskVs nuVs rhs
                      && goM (IS.insert vid valVs) (IS.delete vid maskVs) (IS.insert vid nuVs) body
                  (_, Just Refl) ->
                    goM valVs maskVs nuVs rhs
                      && goM (IS.delete vid valVs) (IS.insert vid maskVs) (IS.insert vid nuVs) body
                  _ -> False
          _ -> False

-- | Evaluate a reduction body expression for @v@ contiguous lanes starting at
-- @baseOrd@ along @redVar@ into a hardware 'SIMDVector e v a'.
emitReduceBodyVecStep ::
  forall n v a m e.
  ( CmdJanus m e,
    ExpPair e,
    SIMDShape v a,
    KnownNat v,
    TensorScalar a,
    Floating (e (SIMDVector e v a)),
    JanusTyped e (SIMDVector e v a),
    ExpSIMDVec e v a,
    ExpSIMDMask e v a,
    ExpSIMDCmp e v a,
    ExpSIMDArith e v a,
    ExpSIMDFloat e v a,
    CmdSIMDMem m e v a
  ) =>
  DimEnv ->
  Proxy v ->
  Proxy a ->
  Bool -> -- allowFMA
  Bool -> -- flatMode
  Int -> -- redVar
  VecCallbacks m e ->
  e Int64 -> -- baseOrd along redVar
  RawExpr n a ->
  m (e (SIMDVector e v a))
emitReduceBodyVecStep dEnv _ _ allowFMA flatMode redVar cb baseOrd = evalV IM.empty IM.empty IS.empty
  where
    boolToMask :: e Bool -> e (SIMDMask e v a)
    boolToMask b =
      withJanusType @a @e $
        let s = ifThenElse b (scalarOneE (Proxy @a)) (scalarZeroE (Proxy @a))
         in vgt (vsplat @e @v @a s) (vzero @e @v @a)

    evalV ::
      forall sc.
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      RawExpr sc a ->
      m (e (SIMDVector e v a))
    evalV valEnv maskEnv nuVs expr =
      if exprIsUniform dEnv redVar flatMode nuVs expr
        then vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
        else case expr of
          ELit {} -> vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
          EScalarVar _ vid _ ->
            case IM.lookup (nameId vid) valEnv of
              Just v -> pure v
              Nothing -> vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
          EAnnotate _ _ x -> evalV valEnv maskEnv nuVs x
          EUnOp _ op x -> do
            vx <- evalV valEnv maskEnv nuVs x
            pure $ case op of
              UNeg -> vneg vx
              UAbs -> vabs vx
              URecip -> vdiv (vsplat @e @v @a (scalarOneE (Proxy @a))) vx
              UExp -> exp vx
              ULog -> log vx
              USqrt -> vsqrt vx
              USin -> sin vx
              UCos -> cos vx
              UTan -> tan vx
              UAsin -> asin vx
              UAcos -> acos vx
              UAtan -> atan vx
              USinh -> sinh vx
              UCosh -> cosh vx
              UTanh -> tanh vx
              UAsinh -> asinh vx
              UAcosh -> acosh vx
              UAtanh -> atanh vx
              ULog1p -> log1p vx
              UExpm1 -> expm1 vx
              URsqrt -> vdiv (vsplat @e @v @a (scalarOneE (Proxy @a))) (vsqrt vx)
              UFloor -> vfloor vx
              UCeil -> vceil vx
              UTrunc -> vtrunc vx
              URound -> vroundNearest vx
              UConj -> vx
              _ -> error "emitReduceBodyVecStep: unsupported unary op"
          EBinOp _ BAdd (EBinOp _ BMul x y) z | allowFMA ->
            vfma <$> evalV valEnv maskEnv nuVs x <*> evalV valEnv maskEnv nuVs y <*> evalV valEnv maskEnv nuVs z
          EBinOp _ BAdd z (EBinOp _ BMul x y) | allowFMA ->
            vfma <$> evalV valEnv maskEnv nuVs x <*> evalV valEnv maskEnv nuVs y <*> evalV valEnv maskEnv nuVs z
          EBinOp _ BSub (EBinOp _ BMul x y) z | allowFMA ->
            vfms <$> evalV valEnv maskEnv nuVs x <*> evalV valEnv maskEnv nuVs y <*> evalV valEnv maskEnv nuVs z
          EBinOp _ BSub z (EBinOp _ BMul x y) | allowFMA ->
            vfnma <$> evalV valEnv maskEnv nuVs x <*> evalV valEnv maskEnv nuVs y <*> evalV valEnv maskEnv nuVs z
          EBinOp _ op x y -> do
            vx <- evalV valEnv maskEnv nuVs x
            vy <- evalV valEnv maskEnv nuVs y
            pure $ case op of
              BAdd -> vadd vx vy
              BSub -> vsub vx vy
              BMul -> vmul vx vy
              BDiv -> vdiv vx vy
              BPow -> vx ** vy
              _ -> error "emitReduceBodyVecStep: unsupported binary op"
          ESelect _ c t f ->
            vselect <$> evalM valEnv maskEnv nuVs c <*> evalV valEnv maskEnv nuVs t <*> evalV valEnv maskEnv nuVs f
          EIf _ c t f -> do
            bc <- vcEvalScalar cb baseOrd c
            resRef <- newRef (vzero @e @v @a)
            ifThenElseM_ bc (evalV valEnv maskEnv nuVs t >>= writeRef resRef) (evalV valEnv maskEnv nuVs f >>= writeRef resRef)
            readRef resRef
          ELet _ b (rhs :: RawExpr sc r) body ->
            let vid = binderId b
             in case (eqT @r @a, eqT @r @Bool) of
                  (Just Refl, _) -> do
                    vr <- evalV valEnv maskEnv nuVs rhs
                    evalV (IM.insert vid vr valEnv) (IM.delete vid maskEnv) (IS.insert vid nuVs) body
                  (_, Just Refl) -> do
                    vm <- evalM valEnv maskEnv nuVs rhs
                    evalV (IM.delete vid valEnv) (IM.insert vid vm maskEnv) (IS.insert vid nuVs) body
                  _ -> error "emitReduceBodyVecStep: unsupported ELet type"
          EIndex _ node ix ->
            case classifyIx dEnv redVar flatMode ix of
              IxUniform -> do
                ord <- vcEvalIx cb baseOrd ix
                vsplat @e @v @a <$> vcReadNode cb node ord
              IxNonContig -> error "emitReduceBodyVecStep: non-contiguous EIndex"
              _ -> do
                ord <- vcEvalIx cb baseOrd ix
                vload @m @e @v @a (ptrIndex (vcLookupNodePtr cb node) (vcPhysOrd cb (rawNodeDigest node) ord))
          _ -> error "emitReduceBodyVecStep: unexpected RawExpr"

    evalM ::
      forall sc.
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      RawExpr sc Bool ->
      m (e (SIMDMask e v a))
    evalM valEnv maskEnv nuVs expr =
      if exprIsUniform dEnv redVar flatMode nuVs expr
        then boolToMask <$> vcEvalScalar cb baseOrd expr
        else case expr of
          ELit _ True -> pure (mtrue @e @v @a)
          ELit _ False -> pure (mfalse @e @v @a)
          EScalarVar _ vid _ ->
            case IM.lookup (nameId vid) maskEnv of
              Just m -> pure m
              Nothing -> boolToMask <$> vcEvalScalar cb baseOrd expr
          EAnnotate _ _ x -> evalM valEnv maskEnv nuVs x
          EUnOp _ UNot x -> mnot <$> evalM valEnv maskEnv nuVs x
          EBinOp _ BAnd x y -> mand <$> evalM valEnv maskEnv nuVs x <*> evalM valEnv maskEnv nuVs y
          EBinOp _ BOr x y -> mor <$> evalM valEnv maskEnv nuVs x <*> evalM valEnv maskEnv nuVs y
          ECmp _ op (x :: RawExpr sc c) y ->
            case eqT @c @a of
              Just Refl -> do
                vx <- evalV valEnv maskEnv nuVs x
                vy <- evalV valEnv maskEnv nuVs y
                pure $ case op of
                  CEq -> veq vx vy
                  CNe -> vne vx vy
                  CLt -> vlt vx vy
                  CLe -> vle vx vy
                  CGt -> vgt vx vy
                  CGe -> vge vx vy
              Nothing -> error "emitReduceBodyVecStep: non-matching ECmp operand type"
          ESelect _ c t f -> do
            mc <- evalM valEnv maskEnv nuVs c
            mt <- evalM valEnv maskEnv nuVs t
            mf <- evalM valEnv maskEnv nuVs f
            pure (mor (mand mc mt) (mand (mnot mc) mf))
          ELet _ b (rhs :: RawExpr sc r) body ->
            let vid = binderId b
             in case (eqT @r @a, eqT @r @Bool) of
                  (Just Refl, _) -> do
                    vr <- evalV valEnv maskEnv nuVs rhs
                    evalM (IM.insert vid vr valEnv) (IM.delete vid maskEnv) (IS.insert vid nuVs) body
                  (_, Just Refl) -> do
                    vm <- evalM valEnv maskEnv nuVs rhs
                    evalM (IM.delete vid valEnv) (IM.insert vid vm maskEnv) (IS.insert vid nuVs) body
                  _ -> error "emitReduceBodyVecStep: unsupported ELet type in mask"
          _ -> error "emitReduceBodyVecStep: unexpected Bool RawExpr"

--------------------------------------------------------------------------------
-- 6. KeOps-Style 2D Symbolic Kernel Reduction Matcher (CPU L1 & CUDA __shared__)
--------------------------------------------------------------------------------

-- | One @j@-indexed source array to be cooperatively tiled into @__shared__@
-- memory (CUDA) or L1 stack memory (CPU) during a KeOps 2D symbolic kernel
-- reduction @forIx @I (\\i -> reduceIx @J (\\j -> F(X_i, Y_j)))@.
data SKTileSource where
  SKTileSource ::
    (TensorScalar b) =>
    { sktsTabId :: !Int,
      sktsNode :: !(RawNode VoidS srcIx b),
      sktsElemProxy :: !(Proxy b),
      sktsElemBytes :: !Int,
      sktsBaseOff :: !Int,
      sktsWidth :: !Int,
      sktsTileElems :: !Int
    } ->
    SKTileSource

-- | Multi-RHS / Block-CG factorization of a symbolic kernel reduction over
-- @SIxProd I P@: @body(i, j, p) === skmrKernel(i, j) * (V ! (j, p))@, where
-- @skmrKernel@ is independent of @p@ and evaluated ONCE per @(i, j)@ pair
-- across all @P@ right-hand sides.
data SKMultiRHS (a :: Type) where
  SKMultiRHS ::
    { skmrNumRHS :: !Int,
      skmrTiledKernel :: !(RawExpr m a),
      skmrRawKernel :: !(RawExpr mRaw a),
      skmrKernelSimdPlan :: !(Maybe ReduceVecPlan),
      skmrRhsNode :: !(RawNode VoidS vIx a),
      skmrRhsBaseOff :: !Int,
      skmrRhsTabId :: !Int
    } ->
    SKMultiRHS a

-- | Match result for a KeOps-style 2D symbolic kernel reduction (both
-- single-RHS @I -> sum_J F(X_i, Y_j)@ and multi-RHS Block-CG
-- @(I x P) -> sum_J K(X_i, Y_j) * V(j, p)@).
data SymbolicKernel2DMatch where
  SymbolicKernel2DMatch ::
    (TensorScalar a) =>
    { skPreLets :: ![TopReduceLet],
      skMonoid :: !(MonoidSpec a),
      skElemProxy :: !(Proxy a),
      skNumI :: !Int,
      skNumJ :: !Int,
      skNumRHS :: !Int,
      skTileJ :: !Int,
      skRedVar :: !Int,
      skLocalJVar :: !Int,
      skTileSources :: ![SKTileSource],
      skTiledBody :: !(RawExpr m a),
      skRawBody :: !(RawExpr mRaw a),
      skMultiRHS :: !(Maybe (SKMultiRHS a)),
      skDigest :: !Digest,
      skScalarVar :: !Int,
      skManifest :: !Bool,
      skPostBindings :: ![SomeClusterBinding lPost],
      skSimdOp :: !(Maybe SimdReduceOp),
      skSimdVecPlan :: !(Maybe ReduceVecPlan)
    } ->
    SymbolicKernel2DMatch

-- | Recognize a KeOps-style 2D symbolic kernel reduction in a 'ClusterFor':
--
-- * Outer domain is either @I@ (single-RHS, @nI >= 16@) or @SIxProd I P@
--   (multi-RHS Block-CG, @nI >= 16@, @2 <= P <= 32@).
-- * Inner reduction domain @J@ has @nJ >= 32@.
-- * Every 'EIndex' inside the reduction body is either:
--   1. Invariant (mentions neither @ixVar@ nor @redVar@),
--   2. @i@-only (mentions @ixVar@, never @redVar@), or
--   3. Contiguous row-major @j@-only (@x ! j@, @x ! (j, d)@ for @D <= 32@, or
--      @V ! (j, p)@ for @P <= 32@), never mentioning @i@.
-- * At least one @i@-read (in @preLets@ or @body@) and at least one @j@-read
--   exist (so tiling @J@ across @B_i@ rows genuinely amortizes global bandwidth).
-- * Rewrites every tiled @j@-read in @body@ (and in the @p@-invariant kernel
--   factor when multi-RHS) to 'EReadMTab' targeting a synthetic MTab ID so
--   CUDA binds it to @__shared__@ memory and CPU binds it to L1 stack memory!
matchSymbolicKernel2D ::
  forall l i.
  DimEnv ->
  (Digest -> LayoutVecCap) ->
  SIx i ->
  Int -> -- nElems
  Int -> -- ixVarId
  [SomeClusterBinding l] ->
  Maybe SymbolicKernel2DMatch
matchSymbolicKernel2D dEnv layoutCap cfSh nElems ixVarId bindings = do
  TopReduceMatch preLets mon (pRedA :: Proxy redA) redDim redVar body dig sVar isMan postBs mSimdOp mVecPlan <-
    matchTopReduce dEnv layoutCap bindings
  if redDim < 32
    then Nothing
    else do
      -- Determine single-RHS vs multi-RHS geometry from cfSh
      let mMultiGeom :: Maybe (Int, Int)
          mMultiGeom = case cfSh of
            SIxProd sI sP
              | Just pDim <- sixStaticSize sP,
                pDim >= 2 && pDim <= 32 ->
                  let nI0 = sixEvalSize dEnv sI
                   in if nI0 >= 16 && nI0 * pDim == nElems then Just (nI0, pDim) else Nothing
            _ -> Nothing
      -- Check if body mentions multi-RHS axis p = RIxSnd (RIxVar ixVarId)
      let ixMentionsI :: forall m k. RawIx m k -> Bool
          ixMentionsI = \case
            RIxVar v _ -> nameId v == ixVarId
            RIxFst (RIxVar v _) -> nameId v == ixVarId
            RIxSnd (RIxVar v _) -> nameId v == ixVarId && not (isJust mMultiGeom)
            RIxFst p -> ixMentionsI p
            RIxSnd p -> ixMentionsI p
            RIxPair a b -> ixMentionsI a || ixMentionsI b
            RIxInL _ a -> ixMentionsI a
            RIxInR _ b -> ixMentionsI b
            RIxTag _ a -> ixMentionsI a
            RIxUntag a -> ixMentionsI a
            RIxApplyIso _ a -> ixMentionsI a
            RIxApplyPrism _ a -> ixMentionsI a
            RIxFromOrd _ e -> exprMentionsI e
            RIxConst {} -> False

          exprMentionsI :: forall m b. RawExpr m b -> Bool
          exprMentionsI = \case
            EOrd _ ix -> ixMentionsI ix
            EUnOp _ _ x -> exprMentionsI x
            EBinOp _ _ x y -> exprMentionsI x || exprMentionsI y
            ECmp _ _ x y -> exprMentionsI x || exprMentionsI y
            ESelect _ c t f -> exprMentionsI c || exprMentionsI t || exprMentionsI f
            EIf _ c t f -> exprMentionsI c || exprMentionsI t || exprMentionsI f
            ELet _ _ r b -> exprMentionsI r || exprMentionsI b
            ECast _ x -> exprMentionsI x
            ERealPart _ x -> exprMentionsI x
            EImagPart _ x -> exprMentionsI x
            EMkComplex _ r im -> exprMentionsI r || exprMentionsI im
            EIndex _ _ ix -> ixMentionsI ix
            EReduce _ _ _ _ b -> exprMentionsI b
            EScalarPrim _ _ args -> hMentionsI args
            EAnnotate _ _ x -> exprMentionsI x
            EReadMTab _ _ _ ix -> ixMentionsI ix
            EGuardedAffine _ _ ix _ b -> ixMentionsI ix || exprMentionsI b
            _ -> False
            where
              hMentionsI :: forall m0 ts. HExprArgs m0 ts -> Bool
              hMentionsI HANil = False
              hMentionsI (HACons e r) = exprMentionsI e || hMentionsI r

          ixMentionsP :: forall m k. RawIx m k -> Bool
          ixMentionsP = \case
            RIxSnd (RIxVar v _) -> nameId v == ixVarId
            RIxVar v _ -> nameId v == ixVarId -- bare pair mentions both i and p
            RIxFst (RIxVar v _) | nameId v == ixVarId -> False
            RIxFst p -> ixMentionsP p
            RIxSnd p -> ixMentionsP p
            RIxPair a b -> ixMentionsP a || ixMentionsP b
            RIxInL _ a -> ixMentionsP a
            RIxInR _ b -> ixMentionsP b
            RIxTag _ a -> ixMentionsP a
            RIxUntag a -> ixMentionsP a
            RIxApplyIso _ a -> ixMentionsP a
            RIxApplyPrism _ a -> ixMentionsP a
            RIxFromOrd _ e -> exprMentionsP e
            RIxConst {} -> False

          exprMentionsP :: forall m b. RawExpr m b -> Bool
          exprMentionsP = \case
            EOrd _ ix -> ixMentionsP ix
            EUnOp _ _ x -> exprMentionsP x
            EBinOp _ _ x y -> exprMentionsP x || exprMentionsP y
            ECmp _ _ x y -> exprMentionsP x || exprMentionsP y
            ESelect _ c t f -> exprMentionsP c || exprMentionsP t || exprMentionsP f
            EIf _ c t f -> exprMentionsP c || exprMentionsP t || exprMentionsP f
            ELet _ _ r b -> exprMentionsP r || exprMentionsP b
            ECast _ x -> exprMentionsP x
            ERealPart _ x -> exprMentionsP x
            EImagPart _ x -> exprMentionsP x
            EMkComplex _ r im -> exprMentionsP r || exprMentionsP im
            EIndex _ _ ix -> ixMentionsP ix
            EReduce _ _ _ _ b -> exprMentionsP b
            EScalarPrim _ _ args -> hMentionsP args
            EAnnotate _ _ x -> exprMentionsP x
            EReadMTab _ _ _ ix -> ixMentionsP ix
            EGuardedAffine _ _ ix _ b -> ixMentionsP ix || exprMentionsP b
            _ -> False
            where
              hMentionsP :: forall m0 ts. HExprArgs m0 ts -> Bool
              hMentionsP HANil = False
              hMentionsP (HACons e r) = exprMentionsP e || hMentionsP r

          ixMentionsJ :: forall m k. RawIx m k -> Bool
          ixMentionsJ = \case
            RIxVar v _ -> nameId v == redVar
            RIxFst p -> ixMentionsJ p
            RIxSnd p -> ixMentionsJ p
            RIxPair a b -> ixMentionsJ a || ixMentionsJ b
            RIxInL _ a -> ixMentionsJ a
            RIxInR _ b -> ixMentionsJ b
            RIxTag _ a -> ixMentionsJ a
            RIxUntag a -> ixMentionsJ a
            RIxApplyIso _ a -> ixMentionsJ a
            RIxApplyPrism _ a -> ixMentionsJ a
            RIxFromOrd _ e -> exprMentionsJ e
            RIxConst {} -> False

          exprMentionsJ :: forall m b. RawExpr m b -> Bool
          exprMentionsJ = \case
            EOrd _ ix -> ixMentionsJ ix
            EUnOp _ _ x -> exprMentionsJ x
            EBinOp _ _ x y -> exprMentionsJ x || exprMentionsJ y
            ECmp _ _ x y -> exprMentionsJ x || exprMentionsJ y
            ESelect _ c t f -> exprMentionsJ c || exprMentionsJ t || exprMentionsJ f
            EIf _ c t f -> exprMentionsJ c || exprMentionsJ t || exprMentionsJ f
            ELet _ _ r b -> exprMentionsJ r || exprMentionsJ b
            ECast _ x -> exprMentionsJ x
            ERealPart _ x -> exprMentionsJ x
            EImagPart _ x -> exprMentionsJ x
            EMkComplex _ r im -> exprMentionsJ r || exprMentionsJ im
            EIndex _ _ ix -> ixMentionsJ ix
            EReduce _ _ _ b bd -> binderId b /= redVar && exprMentionsJ bd
            EScalarPrim _ _ args -> hMentionsJ args
            EAnnotate _ _ x -> exprMentionsJ x
            EReadMTab _ _ _ ix -> ixMentionsJ ix
            EGuardedAffine _ _ ix b bd -> ixMentionsJ ix || (binderId b /= redVar && exprMentionsJ bd)
            _ -> False
            where
              hMentionsJ :: forall m0 ts. HExprArgs m0 ts -> Bool
              hMentionsJ HANil = False
              hMentionsJ (HACons e r) = exprMentionsJ e || hMentionsJ r

          isExactJ :: forall m k. RawIx m k -> Bool
          isExactJ = \case
            RIxVar v _ -> nameId v == redVar
            RIxTag _ a -> isExactJ a
            RIxUntag a -> isExactJ a
            RIxFromOrd _ (EOrd _ a) -> isExactJ a
            _ -> False

          isExactP :: forall m k. RawIx m k -> Bool
          isExactP = \case
            RIxSnd (RIxVar v _) -> nameId v == ixVarId
            RIxTag _ a -> isExactP a
            RIxUntag a -> isExactP a
            RIxFromOrd _ (EOrd _ a) -> isExactP a
            _ -> False

          -- Peel leading IxSum / Tag wrappers from an index expression to get
          -- @(flatElemBaseOffset, innerIx)@ so slices inside packed 'IxSum'
          -- contexts/states (e.g. 'iterateStepC' / 'blockCGStepMatrixFree')
          -- tile and SIMD-vectorize with zero copies!
          peelSumOffset :: forall m k. RawIx m k -> (Int, SomeRawIx m)
          peelSumOffset = \case
            RIxInL _ a -> peelSumOffset a
            RIxInR sa b ->
              let (off, inner) = peelSumOffset b
               in (sixEvalSize dEnv sa + off, inner)
            RIxTag _ a -> peelSumOffset a
            RIxUntag a -> peelSumOffset a
            ix -> (0, SomeRawIx ix)

          -- Try to factor @body@ into @(kFactor(i, j), vNode, rhsBaseOff)@ where
          -- @body === kFactor * (vNode ! (baseOff + j * P + p))@ and @kFactor@ does not mention @p@.
          extractMultiRHS ::
            forall m.
            Int ->
            RawExpr m redA ->
            Maybe (RawExpr m redA, SomeClosedNode redA, Int)
          extractMultiRHS pDim = goM
            where
              isRhsRead :: forall s. RawExpr s redA -> Maybe (SomeClosedNode redA, Int)
              isRhsRead = \case
                EAnnotate _ _ x -> isRhsRead x
                EIndex _ nd ix
                  | Just closedNd <- tryCloseNode nd,
                    layoutCap (rawNodeDigest closedNd) == LVCContig,
                    (baseOff, SomeRawIx (RIxPair jIx pIx)) <- peelSumOffset ix,
                    isExactJ jIx,
                    isExactP pIx,
                    sixStaticSize (rawIxShape pIx) == Just pDim ->
                      Just (SomeClosedNode closedNd, baseOff)
                _ -> Nothing

              goM :: forall s. RawExpr s redA -> Maybe (RawExpr s redA, SomeClosedNode redA, Int)
              goM = \case
                EAnnotate _ at x -> do
                  (k, v, off) <- goM x
                  pure (mkAnnotateExpr at k, v, off)
                ELet _ lb rhs inner
                  | not (exprMentionsP rhs) -> do
                      (kIn, v, off) <- goM inner
                      pure (mkLet lb rhs kIn, v, off)
                EBinOp _ BMul x y
                  | Just (v, off) <- isRhsRead y,
                    not (exprMentionsP x) ->
                      Just (x, v, off)
                  | Just (v, off) <- isRhsRead x,
                    not (exprMentionsP y) ->
                      Just (y, v, off)
                _ -> Nothing

      -- Decide whether we are in Multi-RHS mode or Single-RHS mode
      let preLetsCleanOfP = all (\(TopReduceLet _ rhs) -> not (exprMentionsP rhs)) preLets
          mMultiFactored =
            case mMultiGeom of
              Just (nI0, pDim)
                | msFastKind mon == MonoidFastAdd,
                  preLetsCleanOfP,
                  Just (kRaw, SomeClosedNode vClosed, vOff) <- extractMultiRHS pDim body ->
                    Just (nI0, pDim, kRaw, SomeClosedNode vClosed, vOff)
              _ -> Nothing
          (nI, nP) = case mMultiFactored of
            Just (nI0, pDim, _, _, _) -> (nI0, pDim)
            Nothing -> (nElems, 1)
      if nI < 16
        then Nothing
        else do
          -- Collect all j-only EIndex sources and verify no joint (i, j) reads exist!
          let -- Source map keyed by (Digest, baseOff, width) -> (tabId, SKTileSource with placeholder tileJ=1)
              -- First pass: collect unique j-sources & validate every EIndex in body.
              collectExpr ::
                forall m b.
                RawExpr m b ->
                (Bool, Bool, Map.Map (Digest, Int, Int) (Int, SKTileSource)) ->
                (Bool, Bool, Map.Map (Digest, Int, Int) (Int, SKTileSource))
              collectExpr _ st@(False, _, _) = st
              collectExpr ex st@(True, hasI, srcMap) = case ex of
                ELit {} -> st
                EScalarVar {} -> st
                EShapeSize {} -> st
                EOrd _ ix ->
                  -- Allow EOrd on i or j (pure index arithmetic), forbid bare pair when multi-RHS
                  let uI = ixMentionsI ix
                      _ = uI
                   in (True, hasI || uI, srcMap)
                EUnOp _ _ x -> collectExpr x st
                EBinOp _ _ x y -> collectExpr y (collectExpr x st)
                ECmp _ _ x y -> collectExpr y (collectExpr x st)
                ESelect _ c t f -> collectExpr f (collectExpr t (collectExpr c st))
                EIf _ c t f -> collectExpr f (collectExpr t (collectExpr c st))
                ELet _ _ r b -> collectExpr b (collectExpr r st)
                ECast _ x -> collectExpr x st
                ERealPart _ x -> collectExpr x st
                EImagPart _ x -> collectExpr x st
                EMkComplex _ r im -> collectExpr im (collectExpr r st)
                EScalarPrim _ _ args -> collectH args st
                EAnnotate _ _ x -> collectExpr x st
                EReduce _ _ s _ bd ->
                  -- Allow small inner reductions (e.g. feature dot/norm over D <= 32), reject huge nested reductions
                  if sixEvalSize dEnv s <= 32
                    then collectExpr bd st
                    else (False, hasI, srcMap)
                EReadSTRef {} -> (False, hasI, srcMap)
                EReadMTab {} -> (False, hasI, srcMap)
                ERunSTScalar {} -> (False, hasI, srcMap)
                EGuardedAffine {} -> (False, hasI, srcMap)
                EIndex _ (nd :: RawNode m srcK elemB) ix ->
                  let uI = ixMentionsI ix
                      uJ = ixMentionsJ ix
                   in if uI && uJ
                        then (False, hasI, srcMap) -- materialized I x J matrix!
                        else
                          if not uJ
                            then (True, hasI || uI, srcMap)
                            else
                              -- j-only EIndex: must be closed, row-major, and either 1D @j@ or 2D @(j, c)@ with static width <= 32!
                              case tryCloseNode nd of
                                Nothing -> (False, hasI, srcMap)
                                Just closedNd
                                  | layoutCap (rawNodeDigest closedNd) /= LVCContig -> (False, hasI, srcMap)
                                  | otherwise ->
                                      case classifyJRead ix of
                                        Nothing -> (False, hasI, srcMap)
                                        Just (baseOff, w) ->
                                          let key = (rawNodeDigest closedNd, baseOff, w)
                                              srcMap' =
                                                if Map.member key srcMap
                                                  then srcMap
                                                  else
                                                    let idx = Map.size srcMap
                                                        eb = sizeOf (undefined :: elemB)
                                                     in Map.insert key (idx, SKTileSource idx closedNd (Proxy @elemB) eb baseOff w w) srcMap
                                           in (True, hasI, srcMap')

              collectH ::
                forall m ts.
                HExprArgs m ts ->
                (Bool, Bool, Map.Map (Digest, Int, Int) (Int, SKTileSource)) ->
                (Bool, Bool, Map.Map (Digest, Int, Int) (Int, SKTileSource))
              collectH HANil st = st
              collectH (HACons e rest) st = collectH rest (collectExpr e st)

              classifyJRead :: forall m srcK. RawIx m srcK -> Maybe (Int, Int)
              classifyJRead ix =
                case peelSumOffset ix of
                  (baseOff, SomeRawIx ix1) | isExactJ ix1 -> Just (baseOff, 1)
                  (baseOff, SomeRawIx (RIxPair jIx cIx))
                    | isExactJ jIx,
                      not (ixMentionsJ cIx),
                      not (ixMentionsI cIx),
                      Just w <- sixStaticSize (rawIxShape cIx),
                      w >= 1 && w <= 32 ->
                        Just (baseOff, w)
                  _ -> Nothing

              preHasI = any (\(TopReduceLet _ rhs) -> exprMentionsI rhs) preLets
              (okBody, bodyHasI, rawSrcMap) = collectExpr body (True, preHasI, Map.empty)
          if not okBody || not bodyHasI || Map.null rawSrcMap
            then Nothing
            else do
              -- Compute shared/L1 tile size B_j in {64, 32, 16} fitting inside 16 KB
              let bytesPerJ = sum [sktsWidth s * sktsElemBytes s | (_, s) <- Map.elems rawSrcMap]
                  pickTileJ
                    | bytesPerJ <= 0 = Nothing
                    | 64 * bytesPerJ <= 16384 = Just 64
                    | 32 * bytesPerJ <= 16384 = Just 32
                    | 16 * bytesPerJ <= 16384 = Just 16
                    | otherwise = Nothing
              tileJ <- pickTileJ
              -- Allocate collision-free localJVar and synthetic MTab IDs
              let maxIdExpr :: forall m b. RawExpr m b -> Int
                  maxIdExpr = go
                    where
                      goH :: forall s ts. HExprArgs s ts -> Int
                      goH HANil = 0
                      goH (HACons e r) = max (go e) (goH r)
                      goIx :: forall s k. RawIx s k -> Int
                      goIx = \case
                        RIxVar v _ -> nameId v
                        RIxPair a b -> max (goIx a) (goIx b)
                        RIxFst p -> goIx p
                        RIxSnd p -> goIx p
                        RIxInL _ a -> goIx a
                        RIxInR _ b -> goIx b
                        RIxTag _ a -> goIx a
                        RIxUntag a -> goIx a
                        RIxApplyIso _ a -> goIx a
                        RIxApplyPrism _ a -> goIx a
                        RIxFromOrd _ e -> go e
                        RIxConst {} -> 0
                      go :: forall s c. RawExpr s c -> Int
                      go = \case
                        EScalarVar _ v _ -> nameId v
                        EOrd _ ix -> goIx ix
                        EUnOp _ _ x -> go x
                        EBinOp _ _ x y -> max (go x) (go y)
                        ECmp _ _ x y -> max (go x) (go y)
                        ESelect _ c t f -> max (go c) (max (go t) (go f))
                        EIf _ c t f -> max (go c) (max (go t) (go f))
                        ELet _ b r bd -> max (binderId b) (max (go r) (go bd))
                        ECast _ x -> go x
                        ERealPart _ x -> go x
                        EImagPart _ x -> go x
                        EMkComplex _ r im -> max (go r) (go im)
                        EIndex _ _ ix -> goIx ix
                        EReduce _ _ _ b bd -> max (binderId b) (go bd)
                        EScalarPrim _ _ args -> goH args
                        EAnnotate _ _ x -> go x
                        EReadMTab _ t _ ix -> max (nameId t) (goIx ix)
                        EGuardedAffine _ _ ix b bd -> max (binderId b) (max (goIx ix) (go bd))
                        _ -> 0
                  maxUsed =
                    max
                      (max ixVarId (max redVar sVar))
                      ( max
                          (maxIdExpr body)
                          ( foldl'
                              (\acc (SomeClusterBinding _ sv _ _ _ ex) -> max acc (max (nameId sv) (maxIdExpr ex)))
                              (foldl' (\acc (TopReduceLet vid rhs) -> max acc (max vid (maxIdExpr rhs))) 0 preLets)
                              bindings
                          )
                      )
                  localJVar = maxUsed + 1
                  tabBase = maxUsed + 2
                  -- Finalize tile sources with real tabIds and tileElems = tileJ * width
                  orderedRaw = sortOn fst (Map.elems rawSrcMap)
                  finalSources =
                    [ SKTileSource (tabBase + idx) nd pB eb off w (tileJ * w)
                      | (idx, SKTileSource _ nd pB eb off w _) <- orderedRaw
                    ]
                  keyToTabId =
                    Map.fromList
                      [ ((rawNodeDigest nd, off, w), tabBase + idx)
                        | (idx, SKTileSource _ nd _ _ off w _) <- orderedRaw
                      ]
              -- Rewrite j-reads in an expression into EReadMTab at localJVar
              case someNatVal (fromIntegral tileJ) of
                SomeNat pTileJ ->
                  let tileJSh = SIxFin pTileJ
                      rwExpr :: forall m b. (TensorScalar b) => RawExpr m b -> RawExpr m b
                      rwExpr = \case
                        EUnOp _ op x -> mkUnOp op (rwExpr x)
                        EBinOp _ op x y -> mkBinOp op (rwExpr x) (rwExpr y)
                        ECmp _ op x y -> mkCmp op (rwExpr x) (rwExpr y)
                        ESelect _ c t f -> mkSelect (rwExpr c) (rwExpr t) (rwExpr f)
                        EIf _ c t f -> mkIf (rwExpr c) (rwExpr t) (rwExpr f)
                        ELet _ b r bd -> mkLet b (rwExpr r) (rwExpr bd)
                        ECast _ x -> mkCast (rwExpr x)
                        ERealPart _ x -> mkRealPart (rwExpr x)
                        EImagPart _ x -> mkImagPart (rwExpr x)
                        EMkComplex _ r im -> mkMkComplex (rwExpr r) (rwExpr im)
                        EReduce _ m s b bd -> mkReduce m s b (rwExpr bd)
                        EScalarPrim _ sp args -> mkScalarPrim sp (rwH args)
                        EAnnotate _ at x -> mkAnnotateExpr at (rwExpr x)
                        e@(EIndex _ (nd :: RawNode m srcK b) ix) ->
                          case tryCloseNode nd of
                            Just closedNd
                              | ixMentionsJ ix ->
                                  let localJIx = RIxVar (unsafeNameInScope localJVar) tileJSh
                                   in case peelSumOffset ix of
                                        (baseOff, SomeRawIx ix1)
                                          | isExactJ ix1,
                                            Just tid <- Map.lookup (rawNodeDigest closedNd, baseOff, 1) keyToTabId ->
                                              mkReadMTab (unsafeNameInScope tid) tileJSh localJIx
                                        (baseOff, SomeRawIx (RIxPair jIx cIx))
                                          | isExactJ jIx,
                                            let sC = rawIxShape cIx,
                                            Just w <- sixStaticSize sC,
                                            Just tid <- Map.lookup (rawNodeDigest closedNd, baseOff, w) keyToTabId ->
                                              mkReadMTab (unsafeNameInScope tid) (SIxProd tileJSh sC) (RIxPair localJIx cIx)
                                        _ -> e
                            _ -> e
                        other -> other

                      rwH :: forall m ts. HExprArgs m ts -> HExprArgs m ts
                      rwH HANil = HANil
                      rwH (HACons e r) = HACons (rwExpr e) (rwH r)

                      tiledBody = rwExpr body
                      mMultiSpec =
                        case mMultiFactored of
                          Just (_, pDim, kRaw, SomeClosedNode vClosed, vOff) ->
                            case Map.lookup (rawNodeDigest vClosed, vOff, pDim) keyToTabId of
                              Just vTabId ->
                                let tiledK = rwExpr kRaw
                                    kSimd =
                                      case someNatVal (fromIntegral redDim) of
                                        SomeNat pRed ->
                                          analyzeReduceVec dEnv layoutCap (SIxFin pRed) redVar kRaw
                                 in Just (SKMultiRHS pDim tiledK kRaw kSimd vClosed vOff vTabId)
                              Nothing -> Nothing
                          Nothing -> Nothing
                   in Just
                        SymbolicKernel2DMatch
                          { skPreLets = preLets,
                            skMonoid = mon,
                            skElemProxy = pRedA,
                            skNumI = nI,
                            skNumJ = redDim,
                            skNumRHS = nP,
                            skTileJ = tileJ,
                            skRedVar = redVar,
                            skLocalJVar = localJVar,
                            skTileSources = finalSources,
                            skTiledBody = tiledBody,
                            skRawBody = body,
                            skMultiRHS = mMultiSpec,
                            skDigest = dig,
                            skScalarVar = sVar,
                            skManifest = isMan,
                            skPostBindings = postBs,
                            skSimdOp = mSimdOp,
                            skSimdVecPlan = mVecPlan
                          }

data SomeClosedNode (a :: Type) where
  SomeClosedNode :: !(RawNode VoidS k a) -> SomeClosedNode a

data SomeRawIx m where
  SomeRawIx :: !(RawIx m k) -> SomeRawIx m
