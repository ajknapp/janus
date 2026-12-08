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
    VecPlan (..),
    VecCallbacks (..),
    analyzeClusterForVec,
    emitClusterForVecStep,

    -- * General N-D Access-Stride Conflict Tiler (2D, 3D Batched, 4D Attention)
    TiledPermuteNDMatch (..),
    matchTiledPermuteND,

    -- * 1D Stencil Halo Tiler (Conv1D / window1DTab)
    Stencil1DMatch (..),
    matchStencil1D,

    -- * Top-Level Inner Reduction Matcher & SIMD Body Emitter (CPU SIMD + CUDA Warp-Shuffle)
    SimdReduceOpTag (..),
    TopReduceMatch (..),
    matchTopReduce,
    emitReduceBodyVecStep,
  )
where

import Control.Monad (when)
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import Data.Typeable ((:~:) (Refl), Typeable, eqT)
import Foreign.Ptr (Ptr)
import GHC.Float (expm1, log1p)
import GHC.TypeNats (KnownNat)
import Janus.Command.Cond (CmdCond (..))
import Janus.Command.Memory (ExpPtr (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (CmdJanus, withJanusType)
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
import Janus.Tensor.Algebra (AddOp, MaxOp, MinOp, SomeMonoid (..), TensorMonoid (..), TensorScalar (..))
import Janus.Tensor.Compile.Cluster (SomeClusterBinding (..))
import Janus.Tensor.IR
  ( Digest,
    HExprArgs (..),
    IxExpr (..),
    RawExpr (..),
    RawNode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    ixExprShape,
    mkBinOp,
    mkCast,
    mkCmp,
    mkIf,
    mkImagPart,
    mkIndex,
    mkLet,
    mkMkComplex,
    mkOrd,
    mkRealPart,
    mkReduce,
    mkScalarPrim,
    mkSelect,
    mkUnOp,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxAffine (..),
    IxIso (..),
    IxKind (..),
    SIx (..),
    eqSIx,
    sixEvalSize,
  )
import Janus.Typed (JanusTyped)

--------------------------------------------------------------------------------
-- 1. General ClusterFor SIMD Vectorizability Analyzer & Tagless Emitter
--------------------------------------------------------------------------------

-- | Primary floating-point lane type of a vectorizable 'ClusterFor'.
data VecScalarKind
  = VecFloat
  | VecDouble
  deriving stock (Eq, Ord, Show)

-- | Vectorization geometry computed for a 'ClusterFor'.
--
-- When 'vpFlat' is 'True', no expression splits the loop index via
-- @RIxFst@\/@RIxSnd@, so the entire flat domain @[0, nElems)@ is vectorized
-- contiguously (@vpOuterDim == 1, vpInnerDim == nElems@). Otherwise the loop
-- is factored into @vpOuterDim@ rows of length @vpInnerDim@, vectorizing along
-- the innermost contiguous axis (enabling SIMD row-broadcasts such as softmax
-- and layer-norm).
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
    vcEvalScalar :: forall t. (TensorScalar t) => e Int64 -> RawExpr t -> m (e t),
    -- | Evaluate an 'IxExpr' at the current vector's base ordinal.
    vcEvalIx :: forall j. e Int64 -> IxExpr j -> m (e Int64),
    -- | Read a single scalar from a 'RawNode' (layout-aware) for uniform broadcasts.
    vcReadNode :: forall j t. (TensorScalar t) => RawNode j t -> e Int64 -> m (e t),
    -- | Raw contiguous base pointer for a canonical row-major 'RawNode'.
    vcLookupNodePtr :: forall j t. (TensorScalar t) => RawNode j t -> e (Ptr t),
    -- | Raw contiguous base pointer for a canonical row-major output 'Digest'.
    vcLookupOutPtr :: forall t. (TensorScalar t) => Digest -> e (Ptr t)
  }

-- | Classification of how an 'IxExpr' varies across lanes @0 .. v - 1@ along
-- the innermost contiguous axis (with @inner + v <= innerDim@).
data IxAccess
  = IxUniform
  | IxUnitSuffix
  | IxNonContig
  deriving stock (Eq, Show)

innerContigDim :: DimEnv -> SIx i -> Int
innerContigDim dEnv = \case
  SIxProd _ b -> innerContigDim dEnv b
  SIxTagged _ s -> innerContigDim dEnv s
  s -> max 1 (sixEvalSize dEnv s)

-- | Classify an 'IxExpr' assuming @ixVar@ advances by @+1@ per lane within a
-- single innermost row @[0, innerDim)@ (or across the whole flat domain when
-- @flatMode == True@).
classifyIx :: Int -> Bool -> IxExpr j -> IxAccess
classifyIx ixVar flatMode = go
  where
    go :: forall k. IxExpr k -> IxAccess
    go = \case
      RIxVar v _
        | v == ixVar -> IxUnitSuffix
        | otherwise -> IxUniform
      RIxConst _ _ -> IxUniform
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxApplyIso (IsoRefl _) a -> go a
      RIxFst p ->
        if flatMode
          then case go p of
            IxUniform -> IxUniform
            _ -> IxNonContig
          else case go p of
            IxUniform -> IxUniform
            IxUnitSuffix -> IxUniform
            IxNonContig -> IxNonContig
      RIxSnd p ->
        if flatMode
          then case go p of
            IxUniform -> IxUniform
            _ -> IxNonContig
          else case go p of
            IxUniform -> IxUniform
            IxUnitSuffix -> IxUnitSuffix
            IxNonContig -> IxNonContig
      RIxPair a b ->
        case (go a, go b) of
          (IxUniform, IxUniform) -> IxUniform
          (IxUniform, IxUnitSuffix) -> IxUnitSuffix
          _ -> IxNonContig
      _ -> IxNonContig

-- | Determine whether an 'IxExpr' mentions @ixVar@ only as a bare @RIxVar ixVar@
-- (never splitting it via @RIxFst@\/@RIxSnd@), allowing flat 1D vectorization
-- across arbitrary multi-dimensional shapes.
ixUsesSplit :: Int -> IxExpr j -> Bool
ixUsesSplit ixVar = go
  where
    go :: forall k. IxExpr k -> Bool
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

ixMentionsVar :: Int -> IxExpr j -> Bool
ixMentionsVar ixVar = go
  where
    go :: forall k. IxExpr k -> Bool
    go = \case
      RIxVar v _ -> v == ixVar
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

exprMentionsIxVar :: Int -> RawExpr t -> Bool
exprMentionsIxVar ixVar = go
  where
    go :: forall a. RawExpr a -> Bool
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
      EReduce _ _ _ rv b -> if rv == ixVar then False else go b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> False
      EReadMTab _ _ _ ix -> ixMentionsVar ixVar ix
      ERunSTScalar {} -> True
      EGuardedAffine _ _ ix dv b -> ixMentionsVar ixVar ix || (dv /= ixVar && go b)
    goH :: HExprArgs ts -> Bool
    goH HANil = False
    goH (HACons e r) = go e || goH r

exprUsesSplit :: Int -> RawExpr t -> Bool
exprUsesSplit ixVar = go
  where
    go :: forall a. RawExpr a -> Bool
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
      EReduce _ _ _ rv b -> if rv == ixVar then False else go b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> False
      EReadMTab _ _ _ ix -> ixUsesSplit ixVar ix
      ERunSTScalar {} -> True
      EGuardedAffine _ _ ix dv b -> ixUsesSplit ixVar ix || (dv /= ixVar && go b)
    goH :: HExprArgs ts -> Bool
    goH HANil = False
    goH (HACons e r) = go e || goH r

-- | Check whether a 'RawExpr' evaluates to an identical scalar across all SIMD
-- lanes (does not depend on any non-uniform scalar var and all 'IxExpr's inside
-- classify as 'IxUniform').
exprIsUniform :: Int -> Bool -> IS.IntSet -> RawExpr t -> Bool
exprIsUniform ixVar flatMode nonUnifVars = go nonUnifVars
  where
    go :: forall a. IS.IntSet -> RawExpr a -> Bool
    go nu = \case
      ELit {} -> True
      EScalarVar _ vid _ -> not (IS.member vid nu)
      EOrd _ ix -> classifyIx ixVar flatMode ix == IxUniform
      EShapeSize {} -> True
      EUnOp _ _ x -> go nu x
      EBinOp _ _ x y -> go nu x && go nu y
      ECmp _ _ x y -> go nu x && go nu y
      ESelect _ c t f -> go nu c && go nu t && go nu f
      EIf _ c t f -> go nu c && go nu t && go nu f
      ELet _ vid r b -> go nu r && go (IS.delete vid nu) b
      ECast _ x -> go nu x
      ERealPart _ x -> go nu x
      EImagPart _ x -> go nu x
      EMkComplex _ r i -> go nu r && go nu i
      EIndex _ _ ix -> classifyIx ixVar flatMode ix == IxUniform
      EReduce _ _ _ rv b ->
        if rv == ixVar then True else go nu b
      EScalarPrim _ _ args -> goH nu args
      EAnnotate _ _ x -> go nu x
      EReadSTRef {} -> False
      EReadMTab {} -> False
      ERunSTScalar {} -> False
      EGuardedAffine {} -> False
    goH :: IS.IntSet -> HExprArgs ts -> Bool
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
  URound -> True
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

-- | Analyze a 'ClusterFor' for general SIMD vectorization (CPU AVX-512/AVX2/SSE2
-- or CUDA 128-bit @float4@/@double2@).
analyzeClusterForVec ::
  forall i.
  DimEnv ->
  (Digest -> Bool) -> -- hasCustomLayout
  SIx i ->
  Int -> -- nElems
  Int -> -- ixVar
  [SomeClusterBinding] ->
  Maybe VecPlan
analyzeClusterForVec _ _ _ _ _ [] = Nothing
analyzeClusterForVec dEnv hasCustomLay cfSh nElems ixVar bindings =
  case detectPrimaryKind bindings of
    Nothing -> Nothing
    Just kind ->
      let anySplit = any (\(SomeClusterBinding _ _ _ _ _ e) -> exprUsesSplit ixVar e) bindings
          innerDim0 = innerContigDim dEnv cfSh
          (flatMode, outerDim, innerDim) =
            if not anySplit
              then (True, 1, nElems)
              else (False, nElems `div` max 1 innerDim0, innerDim0)
          minVec = case kind of VecFloat -> 4; VecDouble -> 2
       in if innerDim < minVec || outerDim * innerDim /= nElems
            then Nothing
            else
              let ok = case kind of
                    VecFloat -> checkBindings (Proxy @Float) flatMode bindings
                    VecDouble -> checkBindings (Proxy @Double) flatMode bindings
               in if ok
                    then Just (VecPlan kind outerDim innerDim flatMode)
                    else Nothing
  where
    detectPrimaryKind :: [SomeClusterBinding] -> Maybe VecScalarKind
    detectPrimaryKind [] = Nothing
    detectPrimaryKind (SomeClusterBinding _ _ isMan _ _ (_ :: RawExpr t) : rest) =
      case (eqT @t @Float, eqT @t @Double) of
        (Just Refl, _) -> Just VecFloat
        (_, Just Refl) -> Just VecDouble
        _ -> if isMan then Nothing else detectPrimaryKind rest

    checkBindings ::
      forall a.
      (Typeable a) =>
      Proxy a ->
      Bool ->
      [SomeClusterBinding] ->
      Bool
    checkBindings pA flatMode = goBs IS.empty IS.empty IS.empty
      where
        goBs :: IS.IntSet -> IS.IntSet -> IS.IntSet -> [SomeClusterBinding] -> Bool
        goBs _ _ _ [] = True
        goBs valVs maskVs nuVs (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr t) : rest) =
          case (eqT @t @a, eqT @t @Bool) of
            (Just Refl, _) ->
              (not isMan || not (hasCustomLay dig))
                && checkVecExpr pA flatMode valVs maskVs nuVs expr
                && goBs (IS.insert sVar valVs) (IS.delete sVar maskVs) (IS.insert sVar nuVs) rest
            (_, Just Refl) ->
              not isMan
                && checkVecMask pA flatMode valVs maskVs nuVs expr
                && goBs (IS.delete sVar valVs) (IS.insert sVar maskVs) (IS.insert sVar nuVs) rest
            _ -> False

    checkVecExpr ::
      forall a.
      (Typeable a) =>
      Proxy a ->
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      IS.IntSet ->
      RawExpr a ->
      Bool
    checkVecExpr pA flatMode valVs maskVs nuVs e =
      if exprIsUniform ixVar flatMode nuVs e
        then True
        else case e of
          ELit {} -> True
          EScalarVar _ vid _ -> IS.member vid valVs
          EAnnotate _ _ x -> checkVecExpr pA flatMode valVs maskVs nuVs x
          EUnOp _ op x -> unOpVectorizable op && checkVecExpr pA flatMode valVs maskVs nuVs x
          EBinOp _ op x y ->
            binOpVectorizable op
              && checkVecExpr pA flatMode valVs maskVs nuVs x
              && checkVecExpr pA flatMode valVs maskVs nuVs y
          ESelect _ c t f ->
            checkVecMask pA flatMode valVs maskVs nuVs c
              && checkVecExpr pA flatMode valVs maskVs nuVs t
              && checkVecExpr pA flatMode valVs maskVs nuVs f
          EIf _ c t f ->
            -- Only vectorize short-circuiting EIf when condition is uniform across all lanes!
            exprIsUniform ixVar flatMode nuVs c
              && checkVecExpr pA flatMode valVs maskVs nuVs t
              && checkVecExpr pA flatMode valVs maskVs nuVs f
          ELet _ vid (rhs :: RawExpr r) body ->
            case (eqT @r @a, eqT @r @Bool) of
              (Just Refl, _) ->
                checkVecExpr pA flatMode valVs maskVs nuVs rhs
                  && checkVecExpr pA flatMode (IS.insert vid valVs) (IS.delete vid maskVs) (IS.insert vid nuVs) body
              (_, Just Refl) ->
                checkVecMask pA flatMode valVs maskVs nuVs rhs
                  && checkVecExpr pA flatMode (IS.delete vid valVs) (IS.insert vid maskVs) (IS.insert vid nuVs) body
              _ -> False
          EIndex _ node ix ->
            case classifyIx ixVar flatMode ix of
              IxUniform -> True
              IxUnitSuffix -> not (hasCustomLay (rawNodeDigest node))
              IxNonContig -> False
          _ -> False

    checkVecMask ::
      forall a.
      (Typeable a) =>
      Proxy a ->
      Bool ->
      IS.IntSet ->
      IS.IntSet ->
      IS.IntSet ->
      RawExpr Bool ->
      Bool
    checkVecMask pA flatMode valVs maskVs nuVs e =
      if exprIsUniform ixVar flatMode nuVs e
        then True
        else case e of
          ELit {} -> True
          EScalarVar _ vid _ -> IS.member vid maskVs
          EAnnotate _ _ x -> checkVecMask pA flatMode valVs maskVs nuVs x
          EUnOp _ UNot x -> checkVecMask pA flatMode valVs maskVs nuVs x
          EBinOp _ BAnd x y ->
            checkVecMask pA flatMode valVs maskVs nuVs x
              && checkVecMask pA flatMode valVs maskVs nuVs y
          EBinOp _ BOr x y ->
            checkVecMask pA flatMode valVs maskVs nuVs x
              && checkVecMask pA flatMode valVs maskVs nuVs y
          ECmp _ _ (x :: RawExpr c) y ->
            case eqT @c @a of
              Just Refl ->
                checkVecExpr pA flatMode valVs maskVs nuVs x
                  && checkVecExpr pA flatMode valVs maskVs nuVs y
              Nothing -> False
          ESelect _ c t f ->
            checkVecMask pA flatMode valVs maskVs nuVs c
              && checkVecMask pA flatMode valVs maskVs nuVs t
              && checkVecMask pA flatMode valVs maskVs nuVs f
          ELet _ vid (rhs :: RawExpr r) body ->
            case (eqT @r @a, eqT @r @Bool) of
              (Just Refl, _) ->
                checkVecExpr pA flatMode valVs maskVs nuVs rhs
                  && checkVecMask pA flatMode (IS.insert vid valVs) (IS.delete vid maskVs) (IS.insert vid nuVs) body
              (_, Just Refl) ->
                checkVecMask pA flatMode valVs maskVs nuVs rhs
                  && checkVecMask pA flatMode (IS.delete vid valVs) (IS.insert vid maskVs) (IS.insert vid nuVs) body
              _ -> False
          _ -> False

-- | Emit one SIMD vector step of width @v@ starting at flat ordinal @baseOrd@,
-- evaluating all fused 'SomeClusterBinding's in registers and issuing aligned\/
-- unaligned @vstore@s for manifest outputs.
emitClusterForVecStep ::
  forall v a m e.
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
  Proxy v ->
  Proxy a ->
  Bool -> -- allowFMA (False under PrecisionIEEE)
  Bool -> -- flatMode
  Int -> -- ixVar
  VecCallbacks m e ->
  e Int64 -> -- baseOrd
  [SomeClusterBinding] ->
  m ()
emitClusterForVecStep _ _ allowFMA flatMode ixVar cb baseOrd =
  goBindings IM.empty IM.empty IS.empty
  where
    goBindings ::
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      [SomeClusterBinding] ->
      m ()
    goBindings _ _ _ [] = pure ()
    goBindings valEnv maskEnv nuVs (SomeClusterBinding dig sVar isMan _ _ (expr :: RawExpr t) : rest) =
      case (eqT @t @a, eqT @t @Bool) of
        (Just Refl, _) -> do
          vVal <- evalV valEnv maskEnv nuVs expr
          when isMan $
            vstore @m @e @v @a (ptrIndex (vcLookupOutPtr cb @a dig) baseOrd) vVal
          goBindings (IM.insert sVar vVal valEnv) (IM.delete sVar maskEnv) (IS.insert sVar nuVs) rest
        (_, Just Refl) -> do
          vM <- evalM valEnv maskEnv nuVs expr
          goBindings (IM.delete sVar valEnv) (IM.insert sVar vM maskEnv) (IS.insert sVar nuVs) rest
        _ -> error "emitClusterForVecStep: unexpected binding type after analysis"

    evalV ::
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      RawExpr a ->
      m (e (SIMDVector e v a))
    evalV valEnv maskEnv nuVs expr =
      if exprIsUniform ixVar flatMode nuVs expr
        then vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
        else case expr of
          ELit {} -> vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
          EScalarVar _ vid _ ->
            case IM.lookup vid valEnv of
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
          ELet _ vid (rhs :: RawExpr r) body ->
            case (eqT @r @a, eqT @r @Bool) of
              (Just Refl, _) -> do
                vr <- evalV valEnv maskEnv nuVs rhs
                evalV (IM.insert vid vr valEnv) (IM.delete vid maskEnv) (IS.insert vid nuVs) body
              (_, Just Refl) -> do
                vm <- evalM valEnv maskEnv nuVs rhs
                evalV (IM.delete vid valEnv) (IM.insert vid vm maskEnv) (IS.insert vid nuVs) body
              _ -> error "emitClusterForVecStep: unsupported ELet type"
          EIndex _ node ix ->
            case classifyIx ixVar flatMode ix of
              IxUniform -> do
                ord <- vcEvalIx cb baseOrd ix
                vsplat @e @v @a <$> vcReadNode cb node ord
              IxUnitSuffix -> do
                ord <- vcEvalIx cb baseOrd ix
                vload @m @e @v @a (ptrIndex (vcLookupNodePtr cb node) ord)
              IxNonContig -> error "emitClusterForVecStep: non-contiguous EIndex"
          _ -> error "emitClusterForVecStep: unexpected RawExpr"

    boolToMask :: e Bool -> e (SIMDMask e v a)
    boolToMask b =
      withJanusType @a @e $
        let s = ifThenElse b (scalarOneE (Proxy @a)) (scalarZeroE (Proxy @a))
         in vgt (vsplat @e @v @a s) (vzero @e @v @a)

    evalM ::
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      RawExpr Bool ->
      m (e (SIMDMask e v a))
    evalM valEnv maskEnv nuVs expr =
      if exprIsUniform ixVar flatMode nuVs expr
        then boolToMask <$> vcEvalScalar cb baseOrd expr
        else case expr of
          ELit _ True -> pure (mtrue @e @v @a)
          ELit _ False -> pure (mfalse @e @v @a)
          EScalarVar _ vid _ ->
            case IM.lookup vid maskEnv of
              Just m -> pure m
              Nothing -> boolToMask <$> vcEvalScalar cb baseOrd expr
          EAnnotate _ _ x -> evalM valEnv maskEnv nuVs x
          EUnOp _ UNot x -> mnot <$> evalM valEnv maskEnv nuVs x
          EBinOp _ BAnd x y -> mand <$> evalM valEnv maskEnv nuVs x <*> evalM valEnv maskEnv nuVs y
          EBinOp _ BOr x y -> mor <$> evalM valEnv maskEnv nuVs x <*> evalM valEnv maskEnv nuVs y
          ECmp _ op (x :: RawExpr c) y ->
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
          ELet _ vid (rhs :: RawExpr r) body ->
            case (eqT @r @a, eqT @r @Bool) of
              (Just Refl, _) -> do
                vr <- evalV valEnv maskEnv nuVs rhs
                evalM (IM.insert vid vr valEnv) (IM.delete vid maskEnv) (IS.insert vid nuVs) body
              (_, Just Refl) -> do
                vm <- evalM valEnv maskEnv nuVs rhs
                evalM (IM.delete vid valEnv) (IM.insert vid vm maskEnv) (IS.insert vid nuVs) body
              _ -> error "emitClusterForVecStep: unsupported ELet type in mask"
          _ -> error "emitClusterForVecStep: unexpected Bool RawExpr"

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
      tpSrcExpr :: !(RawExpr a),
      tpDigest :: !Digest,
      tpScalarVar :: !Int,
      tpManifest :: !Bool,
      tpPostBindings :: ![SomeClusterBinding]
    } ->
    TiledPermuteNDMatch

-- | Detect a 2D, 3D batched, or 4D outer-batched inner-2D transpose in a
-- 'ClusterFor' (subsuming 'matchFusedSwap2D').
matchTiledPermuteND ::
  forall i.
  DimEnv ->
  SIx i ->
  Int ->
  [SomeClusterBinding] ->
  Maybe TiledPermuteNDMatch
matchTiledPermuteND dEnv sh ixVar = \case
  (SomeClusterBinding dig0 sVar0 man0 _ _ expr0 : postBs) ->
    let srcVar = ixVar + 900001
     in matchShape sh srcVar expr0 dig0 sVar0 man0 postBs
  _ -> Nothing
  where
    matchShape ::
      forall j a.
      (TensorScalar a) =>
      SIx j ->
      Int ->
      RawExpr a ->
      Digest ->
      Int ->
      Bool ->
      [SomeClusterBinding] ->
      Maybe TiledPermuteNDMatch
    matchShape dstSh srcVar expr0 dig0 sVar0 man0 postBs =
      case buildSwapSub dstSh srcVar of
        Nothing -> Nothing
        Just (SwapSub batchDim rows cols srcSh subIx) ->
          let minDim = if batchDim > 1 then 8 else 16
           in if rows >= minDim && cols >= minDim && batchDim * rows * cols >= 256
                then case rewriteAndDetectSwap ixVar dstSh srcVar srcSh subIx expr0 of
                  Just (exprSrc, True) ->
                    Just (TiledPermuteNDMatch batchDim rows cols srcVar exprSrc dig0 sVar0 man0 postBs)
                  _ -> Nothing
                else Nothing

    buildSwapSub :: forall j. SIx j -> Int -> Maybe (SwapSub j)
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

data SwapSub (dst :: IxKind) where
  SwapSub ::
    !Int -> -- batchDim
    !Int -> -- rows (src rows / dst cols)
    !Int -> -- cols (src cols / dst rows)
    !(SIx src) ->
    !(IxExpr dst) -> -- expression in srcVar producing dst coords
    SwapSub dst

-- | Substitute @RIxVar ixVar -> subIx@ inside @expr@, simplify pair/swap
-- projections, and report whether at least one @EIndex@ collapsed to sequential
-- @RIxVar srcVar srcSh@ (confirming a real transposed memory read).
rewriteAndDetectSwap ::
  forall dst src a.
  Int ->
  SIx dst ->
  Int ->
  SIx src ->
  IxExpr dst ->
  RawExpr a ->
  Maybe (RawExpr a, Bool)
rewriteAndDetectSwap ixVar dstSh srcVar srcSh subIx = goE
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
      ELet _ v r b -> do
        (r', h1) <- goE r
        (b', h2) <- goE b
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
              RIxVar v s -> v == srcVar && isJust (eqSIx s srcSh)
              _ -> False
        Just (mkIndex n ix', isHit)
      EReduce _ m s v b ->
        if v == ixVar
          then Just (mkReduce m s v b, False)
          else (\(b', h) -> (mkReduce m s v b', h)) <$> goE b
      EScalarPrim _ spec args -> (\(a', h) -> (mkScalarPrim spec a', h)) <$> goH args
      EAnnotate _ _ x -> goE x
      _ -> Nothing

    goH :: HExprArgs ts -> Maybe (HExprArgs ts, Bool)
    goH HANil = Just (HANil, False)
    goH (HACons e r) = do
      (e', h1) <- goE e
      (r', h2) <- goH r
      Just (HACons e' r', h1 || h2)

    goIx :: forall k. IxExpr k -> Maybe (IxExpr k, Bool)
    goIx ix =
      case substIx ix of
        Nothing -> Nothing
        Just ix1 ->
          let ix2 = simplifyIx ix1
           in Just (ix2, False)

    substIx :: forall k. IxExpr k -> Maybe (IxExpr k)
    substIx = \case
      RIxVar v s
        | v == ixVar ->
            case eqSIx s dstSh of
              Just Refl -> Just subIx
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
    simplifyIx :: forall k. IxExpr k -> IxExpr k
    simplifyIx = \case
      RIxPair a b ->
        let a' = simplifyIx a
            b' = simplifyIx b
         in case (a', b') of
              (RIxFst p1, RIxSnd p2)
                | ixSameVar p1 p2,
                  Just Refl <- eqSIx (ixExprShape p1) (SIxProd (ixExprShape a') (ixExprShape b')) ->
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

    ixSameVar :: forall k1 k2. IxExpr k1 -> IxExpr k2 -> Bool
    ixSameVar (RIxVar v1 s1) (RIxVar v2 s2) = v1 == v2 && isJust (eqSIx s1 s2)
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
      stSrcNode :: !(RawNode sIx a),
      stLocalVar :: !Int, -- fresh IxVar holding local tile offset [0 .. curT)
      stHaloTabId :: !Int, -- fresh MTab ID holding (curT + haloSpan) staged elements
      stHaloBindings :: ![SomeClusterBinding]
    } ->
    Stencil1DMatch

-- | Detect a 1D stride-1 sliding-window stencil (@AffineWindow1D@) in a
-- 'ClusterFor' over a 1D output domain so CPU (L1 stack) and CUDA (@__shared__@)
-- can stage @(tile + haloSpan)@ input elements once per tile with zero
-- bounds-checking branches inside the inner kernel loop.
matchStencil1D ::
  forall i.
  DimEnv ->
  (Digest -> Bool) -> -- hasCustomLayout
  SIx i ->
  Int -> -- nElems
  Int -> -- ixVar
  [SomeClusterBinding] ->
  Maybe Stencil1DMatch
matchStencil1D dEnv hasCustomLay cfSh nElems ixVar bindings
  | nElems < 32 = Nothing
  | not (is1DShape cfSh) = Nothing
  | otherwise =
      case findFirstWindow bindings of
        Nothing -> Nothing
        Just (FoundWin inN dil pad haloSpan (srcNode :: RawNode sIx a)) ->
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

    findFirstWindow :: [SomeClusterBinding] -> Maybe FoundWin
    findFirstWindow [] = Nothing
    findFirstWindow (SomeClusterBinding _ _ _ _ _ e : rest) =
      case findInExpr e of
        Just fw -> Just fw
        Nothing -> findFirstWindow rest

    ixUsesVar :: forall k. Int -> IxExpr k -> Bool
    ixUsesVar v = \case
      RIxVar v' _ -> v' == v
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

    exprUsesIxVar :: forall u. Int -> RawExpr u -> Bool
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

    findInExpr :: forall t. RawExpr t -> Maybe FoundWin
    findInExpr = \case
      EGuardedAffine _ (AffineWindow1D _ sKer sIn 1 dil pad) (RIxPair (RIxVar ov _) kIx) dv (EIndex _ srcNode (RIxVar dv' _))
        | ov == ixVar && dv' == dv && dil >= 1 && not (ixUsesVar ixVar kIx) ->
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
      SomeClusterBinding ->
      SomeClusterBinding
    rewriteBinding _ srcDig srcSh dil pad haloSpan localVar haloTabId (SomeClusterBinding dig sVar isMan sProxy bSh expr) =
      SomeClusterBinding dig sVar isMan sProxy bSh (rwExpr expr)
      where
        rwExpr :: forall t. RawExpr t -> RawExpr t
        rwExpr = \case
          EGuardedAffine d (AffineWindow1D _ sKer _ 1 dil' pad') (RIxPair (RIxVar ov _) kIx) dv (EIndex _ (srcNode :: RawNode sIx' b) (RIxVar dv' _))
            | ov == ixVar
                && dv' == dv
                && dil' == dil
                && pad' == pad
                && dil' * max 0 (sixEvalSize dEnv sKer - 1) <= haloSpan
                && rawNodeDigest srcNode == srcDig
                && not (ixUsesVar ixVar kIx) ->
                case eqT @b @a of
                  Just Refl ->
                    let localOrd = mkOrd (RIxVar localVar cfSh)
                        kOrd = mkOrd kIx
                        hOrd =
                          if dil == 1
                            then mkBinOp BAdd localOrd kOrd
                            else mkBinOp BAdd localOrd (mkBinOp BMul (ELit d (fromIntegral dil :: Int64)) kOrd)
                     in EReadMTab d haloTabId srcSh (RIxFromOrd srcSh hOrd)
                  Nothing ->
                    EGuardedAffine d (AffineWindow1D cfSh sKer srcSh 1 dil' pad') (RIxPair (RIxVar ov cfSh) kIx) dv (EIndex d srcNode (RIxVar dv' (rawNodeShape srcNode)))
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
    !(RawNode sIx a) ->
    FoundWin

--------------------------------------------------------------------------------
-- 4. Top-Level Inner Reduction Matcher & SIMD Body Emitter
--------------------------------------------------------------------------------

-- | Witness selecting one of the SIMD-vectorizable reduction monoids
-- ('AddOp', 'MaxOp', 'MinOp') inside polymorphic CPU SIMD workers.
data SimdReduceOpTag op where
  SimdRedAdd :: SimdReduceOpTag AddOp
  SimdRedMax :: SimdReduceOpTag MaxOp
  SimdRedMin :: SimdReduceOpTag MinOp

-- | Match result for a 'ClusterFor' whose leading binding is an 'EReduce'
-- (e.g., row-wise @softmax@ max\/sum, @layerNorm@ mean\/var, @logSumExpIx@,
-- @dot@, or global @sumIx@\/@maxIx@), optionally followed by fused @postBs@.
data TopReduceMatch where
  TopReduceMatch ::
    (TensorMonoid op a) =>
    { trOpProxy :: !(Proxy op),
      trElemProxy :: !(Proxy a),
      trRedDim :: !Int,
      trRedVar :: !Int,
      trBody :: !(RawExpr a),
      trDigest :: !Digest,
      trScalarVar :: !Int,
      trManifest :: !Bool,
      trPostBindings :: ![SomeClusterBinding],
      trSimdOpTag :: !(Maybe (SimdReduceOpTag op)),
      trSimdVecOk :: !Bool
    } ->
    TopReduceMatch

-- | Match a 'ClusterFor' whose first binding is a top-level 'EReduce' with
-- @redDim >= 8@, checking whether its body is SIMD-vectorizable along @redVar@
-- for CPU ('ExpMonoidSIMD') and exposing full metadata for CUDA warp-shuffle \/
-- block-tree parallel reduction.
matchTopReduce ::
  DimEnv ->
  (Digest -> Bool) -> -- hasCustomLayout
  [SomeClusterBinding] ->
  Maybe TopReduceMatch
matchTopReduce dEnv hasCustomLay = \case
  (SomeClusterBinding dig sVar isMan _ _ (EReduce _ (SomeMonoid (pOp :: Proxy op)) sRed redVar (body :: RawExpr a)) : postBs) ->
    let redDim = sixEvalSize dEnv sRed
     in if redDim < 8
          then Nothing
          else
            let mOpTag :: Maybe (SimdReduceOpTag op)
                mOpTag = case (eqT @op @AddOp, eqT @op @MaxOp, eqT @op @MinOp) of
                  (Just Refl, _, _) -> Just SimdRedAdd
                  (_, Just Refl, _) -> Just SimdRedMax
                  (_, _, Just Refl) -> Just SimdRedMin
                  _ -> Nothing
                isFloatOrDouble = isJust (eqT @a @Float) || isJust (eqT @a @Double)
                bodyFlat = not (exprUsesSplit redVar body)
                vecOk =
                  isJust mOpTag
                    && isFloatOrDouble
                    && bodyFlat
                    && checkSingleVecExpr (Proxy @a) hasCustomLay redVar True body
             in Just
                  TopReduceMatch
                    { trOpProxy = pOp,
                      trElemProxy = Proxy @a,
                      trRedDim = redDim,
                      trRedVar = redVar,
                      trBody = body,
                      trDigest = dig,
                      trScalarVar = sVar,
                      trManifest = isMan,
                      trPostBindings = postBs,
                      trSimdOpTag = mOpTag,
                      trSimdVecOk = vecOk
                    }
  _ -> Nothing

-- | Check whether a single 'RawExpr a' is vectorizable along @redVar@ (reused
-- by 'matchTopReduce').
checkSingleVecExpr ::
  forall a.
  (Typeable a) =>
  Proxy a ->
  (Digest -> Bool) ->
  Int ->
  Bool ->
  RawExpr a ->
  Bool
checkSingleVecExpr _ hasCustomLay redVar flatMode = goV IS.empty IS.empty IS.empty
  where
    goV :: IS.IntSet -> IS.IntSet -> IS.IntSet -> RawExpr a -> Bool
    goV valVs maskVs nuVs e =
      if exprIsUniform redVar flatMode nuVs e
        then True
        else case e of
          ELit {} -> True
          EScalarVar _ vid _ -> IS.member vid valVs
          EAnnotate _ _ x -> goV valVs maskVs nuVs x
          EUnOp _ op x -> unOpVectorizable op && goV valVs maskVs nuVs x
          EBinOp _ op x y ->
            binOpVectorizable op && goV valVs maskVs nuVs x && goV valVs maskVs nuVs y
          ESelect _ c t f ->
            goM valVs maskVs nuVs c && goV valVs maskVs nuVs t && goV valVs maskVs nuVs f
          EIf _ c t f ->
            exprIsUniform redVar flatMode nuVs c && goV valVs maskVs nuVs t && goV valVs maskVs nuVs f
          ELet _ vid (rhs :: RawExpr r) body ->
            case (eqT @r @a, eqT @r @Bool) of
              (Just Refl, _) ->
                goV valVs maskVs nuVs rhs
                  && goV (IS.insert vid valVs) (IS.delete vid maskVs) (IS.insert vid nuVs) body
              (_, Just Refl) ->
                goM valVs maskVs nuVs rhs
                  && goV (IS.delete vid valVs) (IS.insert vid maskVs) (IS.insert vid nuVs) body
              _ -> False
          EIndex _ node ix ->
            case classifyIx redVar flatMode ix of
              IxUniform -> True
              IxUnitSuffix -> not (hasCustomLay (rawNodeDigest node))
              IxNonContig -> False
          _ -> False

    goM :: IS.IntSet -> IS.IntSet -> IS.IntSet -> RawExpr Bool -> Bool
    goM valVs maskVs nuVs e =
      if exprIsUniform redVar flatMode nuVs e
        then True
        else case e of
          ELit {} -> True
          EScalarVar _ vid _ -> IS.member vid maskVs
          EAnnotate _ _ x -> goM valVs maskVs nuVs x
          EUnOp _ UNot x -> goM valVs maskVs nuVs x
          EBinOp _ BAnd x y -> goM valVs maskVs nuVs x && goM valVs maskVs nuVs y
          EBinOp _ BOr x y -> goM valVs maskVs nuVs x && goM valVs maskVs nuVs y
          ECmp _ _ (x :: RawExpr c) y ->
            case eqT @c @a of
              Just Refl -> goV valVs maskVs nuVs x && goV valVs maskVs nuVs y
              Nothing -> False
          ESelect _ c t f ->
            goM valVs maskVs nuVs c && goM valVs maskVs nuVs t && goM valVs maskVs nuVs f
          ELet _ vid (rhs :: RawExpr r) body ->
            case (eqT @r @a, eqT @r @Bool) of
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
  forall v a m e.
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
  Proxy v ->
  Proxy a ->
  Bool -> -- allowFMA
  Int -> -- redVar
  VecCallbacks m e ->
  e Int64 -> -- baseOrd along redVar
  RawExpr a ->
  m (e (SIMDVector e v a))
emitReduceBodyVecStep _ _ allowFMA redVar cb baseOrd = evalV IM.empty IM.empty IS.empty
  where
    boolToMask :: e Bool -> e (SIMDMask e v a)
    boolToMask b =
      withJanusType @a @e $
        let s = ifThenElse b (scalarOneE (Proxy @a)) (scalarZeroE (Proxy @a))
         in vgt (vsplat @e @v @a s) (vzero @e @v @a)

    evalV ::
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      RawExpr a ->
      m (e (SIMDVector e v a))
    evalV valEnv maskEnv nuVs expr =
      if exprIsUniform redVar True nuVs expr
        then vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
        else case expr of
          ELit {} -> vsplat @e @v @a <$> vcEvalScalar cb baseOrd expr
          EScalarVar _ vid _ ->
            case IM.lookup vid valEnv of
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
          ELet _ vid (rhs :: RawExpr r) body ->
            case (eqT @r @a, eqT @r @Bool) of
              (Just Refl, _) -> do
                vr <- evalV valEnv maskEnv nuVs rhs
                evalV (IM.insert vid vr valEnv) (IM.delete vid maskEnv) (IS.insert vid nuVs) body
              (_, Just Refl) -> do
                vm <- evalM valEnv maskEnv nuVs rhs
                evalV (IM.delete vid valEnv) (IM.insert vid vm maskEnv) (IS.insert vid nuVs) body
              _ -> error "emitReduceBodyVecStep: unsupported ELet type"
          EIndex _ node ix ->
            case classifyIx redVar True ix of
              IxUniform -> do
                ord <- vcEvalIx cb baseOrd ix
                vsplat @e @v @a <$> vcReadNode cb node ord
              IxUnitSuffix -> do
                ord <- vcEvalIx cb baseOrd ix
                vload @m @e @v @a (ptrIndex (vcLookupNodePtr cb node) ord)
              IxNonContig -> error "emitReduceBodyVecStep: non-contiguous EIndex"
          _ -> error "emitReduceBodyVecStep: unexpected RawExpr"

    evalM ::
      IM.IntMap (e (SIMDVector e v a)) ->
      IM.IntMap (e (SIMDMask e v a)) ->
      IS.IntSet ->
      RawExpr Bool ->
      m (e (SIMDMask e v a))
    evalM valEnv maskEnv nuVs expr =
      if exprIsUniform redVar True nuVs expr
        then boolToMask <$> vcEvalScalar cb baseOrd expr
        else case expr of
          ELit _ True -> pure (mtrue @e @v @a)
          ELit _ False -> pure (mfalse @e @v @a)
          EScalarVar _ vid _ ->
            case IM.lookup vid maskEnv of
              Just m -> pure m
              Nothing -> boolToMask <$> vcEvalScalar cb baseOrd expr
          EAnnotate _ _ x -> evalM valEnv maskEnv nuVs x
          EUnOp _ UNot x -> mnot <$> evalM valEnv maskEnv nuVs x
          EBinOp _ BAnd x y -> mand <$> evalM valEnv maskEnv nuVs x <*> evalM valEnv maskEnv nuVs y
          EBinOp _ BOr x y -> mor <$> evalM valEnv maskEnv nuVs x <*> evalM valEnv maskEnv nuVs y
          ECmp _ op (x :: RawExpr c) y ->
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
          ELet _ vid (rhs :: RawExpr r) body ->
            case (eqT @r @a, eqT @r @Bool) of
              (Just Refl, _) -> do
                vr <- evalV valEnv maskEnv nuVs rhs
                evalM (IM.insert vid vr valEnv) (IM.delete vid maskEnv) (IS.insert vid nuVs) body
              (_, Just Refl) -> do
                vm <- evalM valEnv maskEnv nuVs rhs
                evalM (IM.delete vid valEnv) (IM.insert vid vm maskEnv) (IS.insert vid nuVs) body
              _ -> error "emitReduceBodyVecStep: unsupported ELet type in mask"
          _ -> error "emitReduceBodyVecStep: unexpected Bool RawExpr"
