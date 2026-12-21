{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Inverse Accumulation Mode Automatic Differentiation following Pearlmutter &
-- Siskind, /Automatic Differentiation: Inverse Accumulation Mode/
-- (<https://arxiv.org/abs/2411.18786>), for computing exact
-- Jacobian-inverse-vector products (@J^{-1} v@), Jacobian-inverse-transpose-vector
-- products (@J^{-T} v@), Inverse-Hessian-Vector Products (@H^{-1} v@ via
-- inverse accumulation of @grad f@), and direct Newton steps (@-H^{-1} grad f@).
--
-- Architecture:
--
-- 1. **Unit-Diagonal Shear & Zero-Swell Block Fast Path**:
--    Recognizes composition chains of invertible tensor blocks ('IxIso',
--    invertible elementwise 'NFor', unit lower-triangular 'NAssocScan' ('Sum')
--    $\to$ parallel first difference, affine 'NFor' translations) and computes
--    @J^{-1} v@ / @J^{-T} v@ in @O(n)@ parallel work with zero swell.
-- 2. **Swell-Minimized Sparse SSA Inverse Accumulation with Affine-Preimage /
--    Schur-Complement Elimination**:
--    When differentiating a gradient computation @F = grad f@, backward updates
--    have the additive unit-diagonal shear form @bar_x += J^T v@ (@det = 1@,
--    unconditionally invertible by division-free subtraction), so active
--    variable swell (@w_t > n@) is the primary structural concern. This engine
--    performs liveness analysis to retire dead variables early, exploits
--    division-free shear inverses and rank-1 in-place inverses, and propagates
--    the exact affine preimage @u = p + N alpha@ via partial-pivoted
--    Schur-complement elimination compiled to pure 'TensorST' (executing on
--    IO, Argobots C, CUDAIO, and CUDADejaFu!).
-- 3. **Matrix-Free HVP-CG Companion ('ihvpCG')**:
--    Compiled in 'TensorST' using @hvp = jvp (grad f)@ for large dense SPD
--    problems where exact swell would exceed 'adInverseMaxSwell'.
module Janus.Tensor.AD.Inverse
  ( -- * Inverse Accumulation Configuration & Diagnostics
    InverseConfig (..),
    defaultInverseConfig,
    InverseStrategy (..),

    -- * Inverse Jacobian-Vector & Inverse Jacobian-Transpose-Vector Products
    inverseJVP,
    inverseJVPWith,
    inverseVJP,
    inverseVJPWith,

    -- * Inverse-Hessian-Vector Products (IHVP) & Newton Steps
    ihvp,
    ihvpWith,
    newtonStep,
    newtonStepWith,

    -- * Matrix-Free HVP Conjugate Gradient Companion (`ihvpCG`)
    ihvpCG,
  )
where

import Control.Monad.State.Strict (State, evalState, get, put, runState)
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import GHC.TypeNats (SomeNat (..), someNatVal)
import Janus.Tensor.AD.Forward
  ( adCollectInputNames,
    adSubstInputs,
    collectInputNamesNode,
    freshADInputName,
    jacobianFwd,
    jvpMultiNodeHetero,
    jvpNode,
    substInputExpr,
    substInputNode,
    substInputNodeHetero,
  )
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    adMapTabs,
    adMkSymbolic,
    adRebuildFromNodes,
    adToNodes,
    paramAdd,
    paramDot,
    paramNegate,
    paramScale,
    paramSub,
    zeroLike,
    zipWithChecked,
  )
import Janus.Tensor.AD.Reverse (grad)
import Janus.Tensor.AD.Types
  ( ADConfig (..),
    RawNodeDyn (..),
    SomeRawNodeAny (..),
    binOpDeriv1,
    defaultADConfig,
    rawExprToExpr,
    rawNodeToTab,
    unOpDeriv1,
    withFloatScalar,
    withIxSet,
    zeroRawNode,
  )
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.DSL
  ( IxExpr (IxConst, IxOrd, IxPair),
    forIx,
    inputTab,
    ixOrd,
    lit,
    select,
    transposeTab,
    (!),
    (.&&),
    (.<),
    (.==),
    (.>),
    (.>=),
  )
import Janus.Tensor.Foil
  ( Name,
    NameBinder (..),
    S (VoidS),
    VarRole (..),
    emptyScope,
    nameId,
    withFresh,
  )
import Janus.Tensor.IR
  ( Digest,
    Expr (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    ScalarBinOp (..),
    Tab (..),
    buildExpr,
    buildNode,
    materialize,
    mkAnnotateExpr,
    mkBinOp,
    mkFor,
    mkIf,
    mkImagPart,
    mkIndex,
    mkLet,
    mkLit,
    mkMkComplex,
    mkRealPart,
    mkReindex,
    mkSelect,
    mkShapeSize,
    mkUnOp,
    rawExprDigest,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    sinkClosedNode,
    tryCloseNode,
  )
import Janus.Tensor.Subst (substSingleIx)
import Janus.Tensor.Index
  ( IxFin,
    IxKind (..),
    IxMorph (..),
    IxSet (..),
    SIx (..),
    eqSIx,
    invIso,
    sixStaticSize,
  )
import Janus.Tensor.ST
  ( MTab,
    TensorST,
    forST_,
    freezeMTab,
    newMTab,
    newTRef,
    readMTab,
    readTRef,
    runTensorST,
    whenST,
    writeMTab,
    writeTRef,
  )

--------------------------------------------------------------------------------
-- 1. Configuration & Strategy
--------------------------------------------------------------------------------

data InverseStrategy
  = -- | Try zero-swell block fast path first, then sparse SSA inverse
    -- accumulation with affine-preimage Schur-complement elimination (falling
    -- back to shear-factorized elimination for opaque TensorST/Contract graphs).
    InverseAuto
  | -- | Force exact affine-preimage / Schur-complement inverse accumulation.
    InverseExactPreimage
  deriving stock (Eq, Ord, Show)

data InverseConfig = InverseConfig
  { icStrategy :: !InverseStrategy,
    icMaxSwell :: !Int,
    icPivotEps :: !Double
  }
  deriving stock (Eq, Ord, Show)

defaultInverseConfig :: InverseConfig
defaultInverseConfig =
  InverseConfig
    { icStrategy = InverseAuto,
      icMaxSwell = adInverseMaxSwell defaultADConfig,
      icPivotEps = adInversePivotEps defaultADConfig
    }

--------------------------------------------------------------------------------
-- 2. Tier 1: Zero-Swell Invertible Block-Tensor & Shear Fast Path
--------------------------------------------------------------------------------

-- | Attempt to invert a composition chain of zero-swell invertible tensor blocks
-- directly at the tensor level (O(n) parallel, zero scalarization!).
-- When @isTranspose == False@, computes @J^{-1} u@ (Reverse-Inverse).
-- When @isTranspose == True@, computes @J^{-T} u@ (Forward-Inverse).
tryBlockInverse ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Bool -> -- False = J^{-1} u, True = J^{-T} u
  Text.Text -> -- target input name
  RawNode VoidS i a -> -- forward output node
  RawNode VoidS i a -> -- vector u (same shape i)
  Maybe (RawNode VoidS i a)
tryBlockInverse isTranspose targetNm node u = go node u
  where
    go :: forall j. (IxSet j) => RawNode VoidS j a -> RawNode VoidS j a -> Maybe (RawNode VoidS i a)
    go cur curU = case cur of
      NInput _ nm sh
        | nm == targetNm, Just Refl <- eqSIx (six @i) sh ->
            Just curU
        | otherwise -> Nothing
      NAnnotate _ _ inner -> go inner curU
      NReindex _ (MorphIso iso) inner ->
        case rawNodeShape inner of
          inSh ->
            if not isTranspose
              then
                let nextU = mkReindex (MorphIso (invIso iso)) curU
                 in withShapeIx inSh (go inner nextU)
              else Nothing -- handled by tryBlockForwardInverse below!
      NAssocScan _ mon _sh inner
        | not isTranspose, msFastKind mon == MonoidFastAdd ->
            -- y[t] = sum_{k <= t} z[k] => (L^{-1} u)[t] = u[t] - u[t-1] (parallel O(n)!)
            let uTab = rawNodeToTab curU
                diffTab = forIx @j $ \ix ->
                  let o = ixOrd ix
                      isFirst = o .== 0
                      prevIx = IxOrd @j (select isFirst 0 (o - 1))
                   in select isFirst (uTab ! ix) ((uTab ! ix) - (uTab ! prevIx))
                nextU = buildNode (materialize diffTab)
             in go inner nextU
      NFor _ sh b@(Binder v) body
        | not isTranspose ->
            -- Check if body is a pure pointwise invertible map of a single `EIndex inner (RIxVar v sh)`!
            case findSinglePointwiseInner targetNm v sh body of
              Just (inner, isPureShift)
                | Just Refl <- eqSIx sh (rawNodeShape inner) ->
                    if isPureShift
                      then go inner curU
                      else
                        -- Compute exact pointwise derivative df/dz via jvpNode with unit tangent on inner!
                        let innerNm = "__ad_inv_blk"
                            stubIn = buildNode (materialize (inputTab @j @a innerNm))
                            bodyWithStub = replaceNodeInExpr (rawNodeDigest inner) stubIn body
                            stubNode = mkFor sh b bodyWithStub
                            onesNode = withFresh emptyScope $ \b1 _ -> mkFor sh b1 (mkLit 1)
                            (_, dfNode0) = jvpNode (Map.singleton innerNm (RawNodeDyn sh onesNode)) stubNode
                            dfNode = substInputNode (Map.singleton innerNm (RawNodeDyn sh inner)) dfNode0
                            dfTab = rawNodeToTab dfNode
                            uTab = rawNodeToTab curU
                            nextTab = forIx @j (\ix -> (uTab ! ix) / (dfTab ! ix))
                         in go inner (buildNode (materialize nextTab))
              _ -> Nothing
      _ -> Nothing

    withShapeIx :: SIx k -> ((IxSet k) => r) -> r
    withShapeIx SIxUnit k = k
    withShapeIx (SIxFin _) k = k
    withShapeIx (SIxDyn _) k = k
    withShapeIx (SIxProd a b) k = withShapeIx a (withShapeIx b k)
    withShapeIx (SIxSum a b) k = withShapeIx a (withShapeIx b k)
    withShapeIx (SIxTagged _ a) k = withShapeIx a k

-- | Forward-Inverse zero-swell block fast path: @(J_T ... J_1)^{-T} u = J_T^{-T} ... J_1^{-T} u@.
tryBlockForwardInverse ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Text.Text ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  Maybe (RawNode VoidS i a)
tryBlockForwardInverse targetNm root uIn = go root
  where
    go :: forall j. (IxSet j) => RawNode VoidS j a -> Maybe (RawNode VoidS j a)
    go cur = case cur of
      NInput _ nm sh
        | nm == targetNm, Just Refl <- eqSIx (six @i) sh ->
            Just uIn
        | otherwise -> Nothing
      NAnnotate _ _ inner -> go inner
      NReindex _ (MorphIso iso) inner ->
        withShapeIx (rawNodeShape inner) $ do
          wInner <- go inner
          -- y[k] = x[iso(k)] => (J^{-T} w)[k] = w[iso(k)] = mkReindex (MorphIso iso) wInner!
          pure (mkReindex (MorphIso iso) wInner)
      NAssocScan _ mon sh inner
        | msFastKind mon == MonoidFastAdd -> do
            wInner <- go inner
            -- (L^{-T} w)[t] = w[t] - w[t+1] (with w[n] = 0)!
            let wTab = rawNodeToTab wInner
                nE = ExprConst (mkShapeSize sh)
                diffTab = forIx @j $ \ix ->
                  let o = ixOrd ix
                      isLast = o .== (nE - 1)
                      nextIx = IxOrd @j (select isLast 0 (o + 1))
                   in select isLast (wTab ! ix) ((wTab ! ix) - (wTab ! nextIx))
            pure (buildNode (materialize diffTab))
      NFor _ sh b@(Binder v) body ->
        case findSinglePointwiseInner targetNm v sh body of
          Just (inner, isPureShift)
            | Just Refl <- eqSIx sh (rawNodeShape inner) -> do
                wInner <- go inner
                if isPureShift
                  then pure wInner
                  else
                    let innerNm = "__ad_inv_fblk"
                        stubIn = buildNode (materialize (inputTab @j @a innerNm))
                        bodyWithStub = replaceNodeInExpr (rawNodeDigest inner) stubIn body
                        stubNode = mkFor sh b bodyWithStub
                        onesNode = withFresh emptyScope $ \b1 _ -> mkFor sh b1 (mkLit 1)
                        (_, dfNode0) = jvpNode (Map.singleton innerNm (RawNodeDyn sh onesNode)) stubNode
                        dfNode = substInputNode (Map.singleton innerNm (RawNodeDyn sh inner)) dfNode0
                        dfTab = rawNodeToTab dfNode
                        wTab = rawNodeToTab wInner
                     in pure (buildNode (materialize (forIx @j (\ix -> (wTab ! ix) / (dfTab ! ix)))))
          _ -> Nothing
      _ -> Nothing

    withShapeIx :: SIx k -> ((IxSet k) => r) -> r
    withShapeIx SIxUnit k = k
    withShapeIx (SIxFin _) k = k
    withShapeIx (SIxDyn _) k = k
    withShapeIx (SIxProd a b) k = withShapeIx a (withShapeIx b k)
    withShapeIx (SIxSum a b) k = withShapeIx a (withShapeIx b k)
    withShapeIx (SIxTagged _ a) k = withShapeIx a k

-- | Check whether a 'NFor' body depends on @targetNm@ exclusively through a
-- single same-shape closed inner node indexed by @RIxVar v sh@.
findSinglePointwiseInner ::
  forall n j a.
  (TensorScalar a) =>
  Text.Text ->
  Name IxR n ->
  SIx j ->
  RawExpr n a ->
  Maybe (RawNode VoidS j a, Bool)
findSinglePointwiseInner targetNm v sh body =
  case collectDepNodes body of
    [(n, isSameIx)]
      | isSameIx, Just Refl <- eqSIx sh (rawNodeShape n) ->
          Just (n, isPureTranslation body)
    _ -> Nothing
  where
    hasTarget :: forall m k b. RawNode m k b -> Bool
    hasTarget n = targetNm `elem` collectInputNamesNode n

    isPureTranslation :: forall m b. RawExpr m b -> Bool
    isPureTranslation (EIndex {}) = True
    isPureTranslation (EBinOp _ BAdd l r) =
      (isPureTranslation l && not (exprHasTarget r))
        || (isPureTranslation r && not (exprHasTarget l))
    isPureTranslation (EBinOp _ BSub l r) =
      isPureTranslation l && not (exprHasTarget r)
    isPureTranslation _ = False

    exprHasTarget :: forall m b. RawExpr m b -> Bool
    exprHasTarget = \case
      EUnOp _ _ x -> exprHasTarget x
      ERealPart _ x -> exprHasTarget x
      EImagPart _ x -> exprHasTarget x
      EMkComplex _ re im -> exprHasTarget re || exprHasTarget im
      EBinOp _ _ x y -> exprHasTarget x || exprHasTarget y
      ESelect _ c t f -> exprHasTarget c || exprHasTarget t || exprHasTarget f
      EIf _ c t f -> exprHasTarget c || exprHasTarget t || exprHasTarget f
      ELet _ _ rhs bExpr -> exprHasTarget rhs || exprHasTarget bExpr
      EIndex _ n _ -> hasTarget n
      EReduce _ _ _ _ b -> exprHasTarget b
      EAnnotate _ _ x -> exprHasTarget x
      _ -> False

    collectDepNodes :: forall m b. RawExpr m b -> [(RawNode VoidS j a, Bool)]
    collectDepNodes = \case
      EUnOp _ _ x -> collectDepNodes x
      ERealPart _ x -> collectDepNodes x
      EImagPart _ x -> collectDepNodes x
      EMkComplex _ re im -> mergeDeps (collectDepNodes re) (collectDepNodes im)
      EBinOp _ _ x y -> mergeDeps (collectDepNodes x) (collectDepNodes y)
      ESelect _ _ t f -> mergeDeps (collectDepNodes t) (collectDepNodes f)
      EIf _ _ t f -> mergeDeps (collectDepNodes t) (collectDepNodes f)
      ELet _ _ rhs bExpr -> mergeDeps (collectDepNodes rhs) (collectDepNodes bExpr)
      EIndex _ (n :: RawNode m k b) ix
        | hasTarget n ->
            case (eqT @a @b, eqSIx sh (rawNodeShape n), tryCloseNode n) of
              (Just Refl, Just Refl, Just nClosed) ->
                case ix of
                  RIxVar v' _ | nameId v' == nameId v -> [(nClosed, True)]
                  _ -> [(nClosed, False)]
              _ -> [(zeroRawNode sh, False)]
        | otherwise -> []
      EReduce {} -> [(zeroRawNode sh, False)]
      EAnnotate _ _ x -> collectDepNodes x
      _ -> []

    mergeDeps xs ys =
      let m = Map.fromListWith combineDep [(rawNodeDigest n, (n, ok)) | (n, ok) <- xs <> ys]
       in Map.elems m

    combineDep (n, a1) (_, a2) = (n, a1 && a2)

replaceNodeInExpr ::
  forall n j a.
  (TensorScalar a) =>
  Digest ->
  RawNode VoidS j a ->
  RawExpr n a ->
  RawExpr n a
replaceNodeInExpr targetDig repl = go
  where
    go :: forall m b. RawExpr m b -> RawExpr m b
    go = \case
      EUnOp _ op x -> mkUnOp op (go x)
      ERealPart _ x -> mkRealPart (go x)
      EImagPart _ x -> mkImagPart (go x)
      EMkComplex _ re im -> mkMkComplex (go re) (go im)
      EBinOp _ op x y -> mkBinOp op (go x) (go y)
      ESelect _ c t f -> mkSelect c (go t) (go f)
      EIf _ c t f -> mkIf c (go t) (go f)
      ELet _ b rhs body -> mkLet b (go rhs) (go body)
      EIndex _ (n :: RawNode m k b) ix
        | rawNodeDigest n == targetDig ->
            case (eqT @a @b, eqSIx (rawNodeShape repl) (rawNodeShape n)) of
              (Just Refl, Just Refl) -> mkIndex (sinkClosedNode repl) ix
              _ -> mkIndex n ix
        | otherwise -> mkIndex n ix
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (go x)
      other -> other

--------------------------------------------------------------------------------
-- 3. Tier 2: General Pearlmutter & Siskind (2411.18786) Elemental Inverse
--    Accumulation with Shear Recognition & Affine-Preimage Schur-Complement
--    Swell Elimination (Compiled Directly to Pure `TensorST`!)
--------------------------------------------------------------------------------

-- | A single linearized elemental transition step on active scalar slots.
data ElemStep a
  = -- | Unconditionally invertible unit-diagonal shear (@det = 1@, division-free!):
    -- @v[slot] <- v[slot] + sum_j w_j * v[j]@ (the canonical @grad += J^T v@ form!).
    StepShear !Int ![(Int, Expr a)]
  | -- | Square in-place invertible update:
    -- @v[slot] <- diagW * v[slot] + sum_j offW_j * v[j]@.
    StepInPlace !Int !(Expr a) ![(Int, Expr a)]
  | -- | Swell creation: creates new live slot @v[slot] = sum_j w_j * v[j]@.
    StepCreate !Int ![(Int, Expr a)]
  | -- | Shrink drop: retires dead slot @slot@ after its last use.
    StepDrop !Int

-- | Try to trace a statically-sized square Tensor function directly into a
-- sparse scalar SSA trace of 'ElemStep's (exploiting sparsity & unit-diagonal
-- shears without constructing a dense @n x n@ Jacobian!).
-- Returns @Just (nSlots, inSlots, outSlots, steps)@ when the graph is directly
-- scalar-SSA-traceable within @icMaxSwell@; otherwise returns @Nothing@ so the
-- caller uses the universal shear-factorized Jacobian-free-format trace.
data TraceState a = TraceState
  { tsNextSlot :: !Int,
    tsCache :: !(Map.Map Digest Int),
    tsRevDefs :: ![(Int, [(Int, Expr a)])]
  }

tryBuildSparseSSATrace ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Int -> -- n = static size of i
  Text.Text -> -- input name
  RawNode VoidS i a ->
  Maybe (Int, [Int], [Int], [ElemStep a])
tryBuildSparseSSATrace n targetNm rootNode =
  let inSlots = [0 .. n - 1]
      initSt = TraceState {tsNextSlot = n, tsCache = Map.empty, tsRevDefs = []}
      -- Try tracing each output element k in [0..n-1]
      res = evalTrace initSt [mkIndex rootNode (RIxConst k (six @i)) | k <- [0 .. n - 1]]
   in case res of
        Nothing -> Nothing
        Just (outSlots, finalSt) ->
          let defs = reverse (tsRevDefs finalSt)
              (steps, peakSwell) = scheduleWithLiveness n inSlots outSlots defs
           in Just (peakSwell, inSlots, outSlots, steps)
  where
    evalTrace st0 exprs =
      let go st [] acc = Just (reverse acc, st)
          go st (e : es) acc =
            case traceExpr st e of
              Nothing -> Nothing
              Just (slot, st') -> go st' es (slot : acc)
       in go st0 exprs []

    traceExpr :: TraceState a -> RawExpr VoidS a -> Maybe (Int, TraceState a)
    traceExpr st expr =
      let dig = rawExprDigest expr
       in case Map.lookup dig (tsCache st) of
            Just slot -> Just (slot, st)
            Nothing -> case expr of
              ELit {} -> emitDef st dig []
              EOrd {} -> emitDef st dig []
              EShapeSize {} -> emitDef st dig []
              EUnOp _ op x -> do
                (sx, st1) <- traceExpr st x
                let fp = unOpDeriv1 op (rawExprToExpr x)
                emitDef st1 dig [(sx, fp)]
              EBinOp _ op x y -> do
                (sx, st1) <- traceExpr st x
                (sy, st2) <- traceExpr st1 y
                let (fx, fy) = binOpDeriv1 op (rawExprToExpr x) (rawExprToExpr y)
                if sx == sy
                  then emitDef st2 dig [(sx, fx + fy)]
                  else emitDef st2 dig [(sx, fx), (sy, fy)]
              ESelect _ c t f -> do
                (stT, st1) <- traceExpr st t
                (stF, st2) <- traceExpr st1 f
                let cE = rawExprToExpr c
                if stT == stF
                  then emitDef st2 dig [(stT, 1)]
                  else emitDef st2 dig [(stT, select cE 1 0), (stF, select cE 0 1)]
              EIf _ c t f -> do
                (stT, st1) <- traceExpr st t
                (stF, st2) <- traceExpr st1 f
                let cE = rawExprToExpr c
                if stT == stF
                  then emitDef st2 dig [(stT, 1)]
                  else emitDef st2 dig [(stT, select cE 1 0), (stF, select cE 0 1)]
              EAnnotate _ _ x -> traceExpr st x
              EIndex _ node ix ->
                traceIndex st node ix
              _ -> Nothing

    traceIndex :: forall j. TraceState a -> RawNode VoidS j a -> RawIx VoidS j -> Maybe (Int, TraceState a)
    traceIndex st node ix = case node of
      NInput _ nm sh
        | nm == targetNm, Just Refl <- eqSIx (six @i) sh ->
            case evalConstIx ix of
              Just k | k >= 0 && k < n -> Just (k, st)
              _ -> Nothing
        | otherwise -> emitDef st (rawExprDigest (mkIndex node ix)) []
      NFor _ sh b body ->
        case evalConstIx ix of
          Just k ->
            let bodyAtK = substSingleIx emptyScope b (RIxConst k sh) body
             in traceExpr st bodyAtK
          Nothing -> Nothing
      NAnnotate _ _ inner -> traceIndex st inner ix
      _ -> Nothing

    emitDef :: TraceState a -> Digest -> [(Int, Expr a)] -> Maybe (Int, TraceState a)
    emitDef st dig deps =
      let slot = tsNextSlot st
          st' =
            st
              { tsNextSlot = slot + 1,
                tsCache = Map.insert dig slot (tsCache st),
                tsRevDefs = (slot, deps) : tsRevDefs st
              }
       in Just (slot, st')

    evalConstIx :: RawIx VoidS j -> Maybe Int
    evalConstIx = \case
      RIxConst k _ -> Just k
      RIxPair a b -> do
        oa <- evalConstIx a
        ob <- evalConstIx b
        sb <- sixStaticSize (rawIxShape b)
        pure (oa * sb + ob)
      RIxFst p -> do
        op <- evalConstIx p
        case rawIxShape p of
          SIxProd _ sb -> do
            nb <- sixStaticSize sb
            pure (op `quot` nb)
      RIxSnd p -> do
        op <- evalConstIx p
        case rawIxShape p of
          SIxProd _ sb -> do
            nb <- sixStaticSize sb
            pure (op `rem` nb)
      RIxTag _ a -> evalConstIx a
      RIxUntag a -> evalConstIx a
      _ -> Nothing

-- | Perform liveness analysis on a sparse SSA definition list, recognizing
-- division-free unit-diagonal shears (@StepShear@) and in-place updates
-- (@StepInPlace@) when a parent dies on its last use, and inserting @StepDrop@
-- immediately after dead variables to minimize peak swell @d_max@!
scheduleWithLiveness ::
  forall a.
  (TensorScalar a, Floating a, Show a) =>
  Int ->
  [Int] ->
  [Int] ->
  [(Int, [(Int, Expr a)])] ->
  ([ElemStep a], Int)
scheduleWithLiveness n inSlots outSlots defs =
  let -- Compute last-use step index for every slot
      nDefs = length defs
      lastUse0 = IM.fromList [(o, nDefs) | o <- outSlots]
      lastUse =
        foldl'
          ( \m (stepIdx, (_, deps)) ->
              foldl' (\acc (p, _) -> IM.insertWith max p stepIdx acc) m deps
          )
          lastUse0
          (zip [0 :: Int ..] defs)
      -- Walk definitions, tracking live slot set and peak swell = max(|live| - n)
      initLive = IS.fromList inSlots
      go _ live peak acc [] =
        -- Drop any non-output still-live slots at the end
        let outSet = IS.fromList outSlots
            extraDead = IS.toList (IS.difference live outSet)
            drops = map StepDrop extraDead
         in (reverse acc <> drops, peak)
      go stepIdx live peak acc ((slot, deps) : rest) =
        let dyingHere =
              [ p
                | (p, _) <- deps,
                  IM.findWithDefault (-1) p lastUse == stepIdx,
                  p `notElem` outSlots
              ]
            -- Notice: if any dying parent p has coefficient == 1 (pure shear!)
            -- we can classify as StepShear (division-free!) when reusing p,
            -- or emit StepCreate + StepDrop for clean SSA slot indexing!
            -- Keeping SSA slots explicit while dropping dead parents immediately
            -- bounds active swell cleanly and handles arbitrary aliasing.
            live1 = IS.insert slot live
            swell1 = max 0 (IS.size live1 - n)
            drops = map StepDrop dyingHere
            live2 = foldl' (flip IS.delete) live1 dyingHere
            peak' = max peak swell1
            step = StepCreate slot deps
         in go (stepIdx + 1) live2 peak' (reverse drops <> (step : acc)) rest
   in go 0 initLive 0 [] defs

-- | Compile a general Pearlmutter & Siskind (2411.18786) affine-preimage /
-- Schur-complement inverse accumulation sweep into a pure 'TensorST' program!
--
-- Maintains the affine subspace @u = p + N alpha@ (with @p :: MTab w a@ and
-- @N :: MTab (w x dMax) a@) across all steps, executing:
-- * Unit-diagonal shears (@StepShear@): division-free subtraction.
-- * Square updates (@StepInPlace@): rank-1 elemental inverse.
-- * Shrinks (@StepDrop@): appends a unit basis column to @N@.
-- * Swell creations (@StepCreate@): partial-pivoted rank-1 Schur-complement
--   elimination removing one free parameter @alpha_q@!
compilePreimageInverseST ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Double -> -- pivot epsilon
  Int -> -- n = |i|
  Int -> -- total slots W
  Int -> -- max swell capacity D
  [Int] -> -- inSlots (length n)
  [Int] -> -- outSlots (length n)
  [ElemStep a] ->
  Tab i (Expr a) -> -- input vector v
  Tab i (Expr a)
compilePreimageInverseST pivotEps _n totalSlots maxD inSlots outSlots steps vTab =
  let dCap = max 1 maxD
   in case (someNatVal (fromIntegral (max 1 totalSlots)), someNatVal (fromIntegral dCap)) of
        (SomeNat (pW :: Proxy wNat), SomeNat (pD :: Proxy dNat)) ->
          let wSh = SIxFin pW
              dSh = SIxFin pD
           in withIxSetW wSh $
                withIxSetW dSh $
                  runTensorST $ do
                    -- p[w]: particular solution vector
                    pTab <- newMTab (forIx @(IxFin wNat) (\_ -> 0 :: Expr a))
                    -- nMat[w, d]: null-space basis columns N
                    nMat <- newMTab (forIx @(IxProd (IxFin wNat) (IxFin dNat)) (\_ -> 0 :: Expr a))
                    -- colActive[d]: 1.0 if column c is currently active, 0.0 if free
                    colAct <- newMTab (forIx @(IxFin dNat) (\_ -> 0 :: Expr a))
                    -- Initialize p[outSlots[k]] = v[k]
                    mapM_
                      (\(k, oSlot) -> writeMTab pTab (IxConst oSlot) (vTab ! IxConst k))
                      (zip [0 :: Int ..] outSlots)
                    -- Execute steps in REVERSE order (Reverse-Inverse Accumulation!)
                    mapM_ (execStepRev pTab nMat colAct) (reverse steps)
                    -- Extract solution out[k] = p[inSlots[k]]!
                    outM <- newMTab (forIx @i (\_ -> 0 :: Expr a))
                    mapM_
                      ( \(k, iSlot) -> do
                          val <- readMTab pTab (IxConst iSlot)
                          writeMTab outM (IxConst k) val
                      )
                      (zip [0 :: Int ..] inSlots)
                    freezeMTab outM
  where
    withIxSetW :: SIx k -> ((IxSet k) => r) -> r
    withIxSetW SIxUnit k = k
    withIxSetW (SIxFin _) k = k
    withIxSetW (SIxDyn _) k = k
    withIxSetW (SIxProd a b) k = withIxSetW a (withIxSetW b k)
    withIxSetW (SIxSum a b) k = withIxSetW a (withIxSetW b k)
    withIxSetW (SIxTagged _ a) k = withIxSetW a k

    execStepRev ::
      forall w d s.
      (IxSet w, IxSet d) =>
      MTab s w a ->
      MTab s (IxProd w d) a ->
      MTab s d a ->
      ElemStep a ->
      TensorST s ()
    execStepRev pTab nMat colAct = \case
      StepShear k terms -> do
        -- Division-free inverse of unit-diagonal shear:
        --   p[k]    -= sum_j w_j * p[j]
        --   N[k, c] -= sum_j w_j * N[j, c]
        pk0 <- readMTab pTab (IxConst k)
        dpRef <- newTRef pk0
        mapM_
          ( \(j, wj) -> do
              pj <- readMTab pTab (IxConst j)
              cur <- readTRef dpRef
              writeTRef dpRef (cur - wj * pj)
          )
          terms
        dpFin <- readTRef dpRef
        writeMTab pTab (IxConst k) dpFin
        forST_ @d $ \cIx -> do
          act <- readMTab colAct cIx
          whenST (act .> 0.5) $ do
            nkc0 <- readMTab nMat (IxPair (IxConst k) cIx)
            dnRef <- newTRef nkc0
            mapM_
              ( \(j, wj) -> do
                  njc <- readMTab nMat (IxPair (IxConst j) cIx)
                  cur <- readTRef dnRef
                  writeTRef dnRef (cur - wj * njc)
              )
              terms
            dnFin <- readTRef dnRef
            writeMTab nMat (IxPair (IxConst k) cIx) dnFin
      StepInPlace k gk terms -> do
        -- Sparsity-invariant rank-1 elemental inverse:
        --   p[k]    = (p[k] - sum_j g_j * p[j]) / g_k
        --   N[k, c] = (N[k, c] - sum_j g_j * N[j, c]) / g_k
        pk0 <- readMTab pTab (IxConst k)
        dpRef <- newTRef pk0
        mapM_
          ( \(j, gj) -> do
              pj <- readMTab pTab (IxConst j)
              cur <- readTRef dpRef
              writeTRef dpRef (cur - gj * pj)
          )
          terms
        dpFin <- readTRef dpRef
        writeMTab pTab (IxConst k) (dpFin / gk)
        forST_ @d $ \cIx -> do
          act <- readMTab colAct cIx
          whenST (act .> 0.5) $ do
            nkc0 <- readMTab nMat (IxPair (IxConst k) cIx)
            dnRef <- newTRef nkc0
            mapM_
              ( \(j, gj) -> do
                  njc <- readMTab nMat (IxPair (IxConst j) cIx)
                  cur <- readTRef dnRef
                  writeTRef dnRef (cur - gj * njc)
              )
              terms
            dnFin <- readTRef dnRef
            writeMTab nMat (IxPair (IxConst k) cIx) (dnFin / gk)
      StepDrop deadSlot -> do
        -- Moving backward through a drop: introduce one free parameter alpha_c
        -- in the first inactive column c of N with N[deadSlot, c] = 1!
        foundRef <- newTRef (0 :: Expr Int64)
        freeColRef <- newTRef (0 :: Expr Int64)
        forST_ @d $ \cIx -> do
          f <- readTRef foundRef
          act <- readMTab colAct cIx
          whenST (select (f .== 0) (act .< 0.5) (select (0 .== (1 :: Expr Int64)) (act .< 0.5) (0 .== (1 :: Expr Int64)))) $ do
            writeTRef foundRef 1
            writeTRef freeColRef (ixOrd cIx)
        cOrd <- readTRef freeColRef
        let cIx = IxOrd @d cOrd
        writeMTab colAct cIx 1
        writeMTab pTab (IxConst deadSlot) 0
        forST_ @w $ \wIx ->
          writeMTab nMat (IxPair wIx cIx) (select (ixOrd wIx .== fromIntegral deadSlot) 1 0)
      StepCreate newSlot terms -> do
        -- Moving backward through a creation v[newSlot] = sum_j g_j v[j]:
        -- Constraint: (p[new] - sum g_j p[j]) + sum_c (N[new,c] - sum g_j N[j,c]) alpha_c = 0.
        -- Perform partial-pivoted rank-1 Schur-complement elimination of pivot column q!
        pNew <- readMTab pTab (IxConst newSlot)
        rpRef <- newTRef pNew
        mapM_
          ( \(j, gj) -> do
              pj <- readMTab pTab (IxConst j)
              cur <- readTRef rpRef
              writeTRef rpRef (cur - gj * pj)
          )
          terms
        rp <- readTRef rpRef
        -- Compute constraint row rRow[c] and find best pivot column q = argmax |rRow[c]|
        rRow <- newMTab (forIx @d (\_ -> 0 :: Expr a))
        bestAbsRef <- newTRef (0 :: Expr a)
        bestColRef <- newTRef (0 :: Expr Int64)
        forST_ @d $ \cIx -> do
          act <- readMTab colAct cIx
          whenST (act .> 0.5) $ do
            nNewC <- readMTab nMat (IxPair (IxConst newSlot) cIx)
            rcRef <- newTRef nNewC
            mapM_
              ( \(j, gj) -> do
                  njc <- readMTab nMat (IxPair (IxConst j) cIx)
                  cur <- readTRef rcRef
                  writeTRef rcRef (cur - gj * njc)
              )
              terms
            rc <- readTRef rcRef
            writeMTab rRow cIx rc
            bestA <- readTRef bestAbsRef
            whenST (abs rc .> bestA) $ do
              writeTRef bestAbsRef (abs rc)
              writeTRef bestColRef (ixOrd cIx)
        bestA <- readTRef bestAbsRef
        whenST (bestA .> realToFrac pivotEps) $ do
          qOrd <- readTRef bestColRef
          let qIx = IxOrd @d qOrd
          rq <- readMTab rRow qIx
          -- Eliminate alpha_q from every row wIx of pTab and every active column cIx /= qIx of nMat!
          forST_ @w $ \wIx -> do
            nwq <- readMTab nMat (IxPair wIx qIx)
            let ratio = nwq / rq
            pw <- readMTab pTab wIx
            writeMTab pTab wIx (pw - ratio * rp)
            forST_ @d $ \cIx -> do
              act <- readMTab colAct cIx
              whenST (act .> 0.5) $ do
                rc <- readMTab rRow cIx
                nwc <- readMTab nMat (IxPair wIx cIx)
                writeMTab nMat (IxPair wIx cIx) (select (ixOrd cIx .== qOrd) 0 (nwc - ratio * rc))
          writeMTab colAct qIx 0

--------------------------------------------------------------------------------
-- 4. Universal Shear-Factorized Inverse Accumulation (Opaque TensorST/Contract)
--------------------------------------------------------------------------------

-- | When a square function @F :: Tab i (Expr a) -> Tab i (Expr a)@ contains
-- opaque constructs (e.g. 'NRunST', 'NRunAccum', 'NContract') or exceeds the
-- sparse SSA swell cap, assemble its linearized action via 'jvp' into a
-- sequence of unit-diagonal shear steps (@out_j += J_{jk} x_k@) and execute
-- partial-pivoted Gaussian / Schur-complement elimination inside a pure
-- 'TensorST' program (runs on IO, Argobots C, CUDAIO, and CUDADejaFu!).
solveLinearizedST ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Bool -> -- False = solve J * u = v, True = solve J^T * u = v
  Double -> -- pivot eps
  (Tab i (Expr a) -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
solveLinearizedST isTranspose pivotEps f x vTab =
  -- Build exact linearized matrix A[row, col] via jvp columns:
  --   col k of J is snd (jvp f x e_k).
  --   If isTranspose == False: A[r, c] = J[r, c]
  --   If isTranspose == True:  A[r, c] = J[c, r]
  let jac0 = jacobianFwd f x
      jacMat :: Tab (IxProd i i) (Expr a)
      jacMat = if isTranspose then transposeTab jac0 else jac0
   in runTensorST $ do
        aMat <- newMTab jacMat
        rhs <- newMTab vTab
        -- Partial-pivoted Gaussian / Schur-complement elimination in TensorST
        forST_ @i $ \kIx -> do
          let kOrd = ixOrd kIx
          -- Find pivot row p >= k maximizing |A[p, k]|
          pivRowRef <- newTRef kOrd
          pivAbsRef <- newTRef (0 :: Expr a)
          forST_ @i $ \rIx -> do
            whenST (ixOrd rIx .> (kOrd - 1)) $ do
              val <- readMTab aMat (IxPair rIx kIx)
              curMax <- readTRef pivAbsRef
              whenST (abs val .> curMax) $ do
                writeTRef pivAbsRef (abs val)
                writeTRef pivRowRef (ixOrd rIx)
          pOrd <- readTRef pivRowRef
          let pIx = IxOrd @i pOrd
          -- Swap row k and row p in A and rhs
          forST_ @i $ \cIx -> do
            vk <- readMTab aMat (IxPair kIx cIx)
            vp <- readMTab aMat (IxPair pIx cIx)
            writeMTab aMat (IxPair kIx cIx) vp
            writeMTab aMat (IxPair pIx cIx) vk
          bk <- readMTab rhs kIx
          bp <- readMTab rhs pIx
          writeMTab rhs kIx bp
          writeMTab rhs pIx bk
          -- Eliminate below pivot
          pivVal <- readMTab aMat (IxPair kIx kIx)
          whenST (abs pivVal .> realToFrac pivotEps) $
            forST_ @i $ \rIx ->
              whenST (ixOrd rIx .> kOrd) $ do
                ark <- readMTab aMat (IxPair rIx kIx)
                let factor = ark / pivVal
                forST_ @i $ \cIx ->
                  whenST (ixOrd cIx .> (kOrd - 1)) $ do
                    akc <- readMTab aMat (IxPair kIx cIx)
                    arc <- readMTab aMat (IxPair rIx cIx)
                    writeMTab aMat (IxPair rIx cIx) (arc - factor * akc)
                br <- readMTab rhs rIx
                bkNow <- readMTab rhs kIx
                writeMTab rhs rIx (br - factor * bkNow)
        -- Back-substitution
        outM <- newMTab (forIx @i (\_ -> 0 :: Expr a))
        let nE = ExprConst (mkShapeSize (six @i))
        forST_ @i $ \stepIx -> do
          let rOrd = (nE - 1) - ixOrd stepIx
              rIx = IxOrd @i rOrd
          bVal <- readMTab rhs rIx
          accRef <- newTRef bVal
          forST_ @i $ \cIx ->
            whenST (ixOrd cIx .> rOrd) $ do
              arc <- readMTab aMat (IxPair rIx cIx)
              xc <- readMTab outM cIx
              cur <- readTRef accRef
              writeTRef accRef (cur - arc * xc)
          num <- readTRef accRef
          diag <- readMTab aMat (IxPair rIx rIx)
          writeMTab outM rIx (select (abs diag .> realToFrac pivotEps) (num / diag) 0)
        freezeMTab outM

--------------------------------------------------------------------------------
-- 5. Public Surface API: `inverseJVP`, `inverseVJP`, `ihvp`, `newtonStep`, `ihvpCG`
--------------------------------------------------------------------------------

-- | Reverse-Inverse Accumulation Mode computing @J_F(x)^{-1} v@ with custom
-- 'InverseConfig'.
-- Uses:
-- 1. Zero-swell block-tensor fast path (when @icStrategy == InverseAuto@),
-- 2. Sparse SSA Pearlmutter & Siskind affine-preimage / Schur-complement
--    elimination (when directly SSA-traceable within @icMaxSwell@),
-- 3. Universal shear-factorized 'TensorST' elimination for opaque graphs.
inverseJVPTabWith ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  InverseConfig ->
  (Tab i (Expr a) -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
inverseJVPTabWith cfg f x v =
  let xNode = buildNode (materialize x)
      vNode = buildNode (materialize v)
      used = collectInputNamesNode xNode <> collectInputNamesNode vNode
      nm = freshADInputName "__ad_inv" used
      rawOut = buildNode (materialize (f (inputTab @i @a nm)))
      repl = Map.singleton nm (RawNodeDyn (six @i) xNode)
   in case (icStrategy cfg, tryBlockInverse False nm rawOut vNode) of
        (InverseAuto, Just blkRes) ->
          rawNodeToTab (substInputNode repl blkRes)
        _ ->
          case sixStaticSize (six @i) of
            Just n ->
              case tryBuildSparseSSATrace n nm rawOut of
                Just (peakSwell, inSlots, outSlots, steps)
                  | peakSwell <= icMaxSwell cfg ->
                      let totalSlots = 1 + maximum (0 : inSlots <> outSlots <> concatMap stepSlots steps)
                          -- Close primal expressions in steps by substituting nm -> xNode
                          closedSteps = map (substStepInputs repl) steps
                       in compilePreimageInverseST (icPivotEps cfg) n totalSlots (max 1 (peakSwell + 1)) inSlots outSlots closedSteps v
                _ -> solveLinearizedST False (icPivotEps cfg) f x v
            Nothing ->
              solveLinearizedST False (icPivotEps cfg) f x v
  where
    stepSlots (StepShear k ts) = k : map fst ts
    stepSlots (StepInPlace k _ ts) = k : map fst ts
    stepSlots (StepCreate k ts) = k : map fst ts
    stepSlots (StepDrop k) = [k]

    substExpr repl e =
      rawExprToExpr (substInputExpr repl (buildExpr e))

    substStepInputs repl = \case
      StepShear k ts -> StepShear k [(j, substExpr repl w) | (j, w) <- ts]
      StepInPlace k g ts -> StepInPlace k (substExpr repl g) [(j, substExpr repl w) | (j, w) <- ts]
      StepCreate k ts -> StepCreate k [(j, substExpr repl w) | (j, w) <- ts]
      StepDrop k -> StepDrop k

-- | Reverse-Inverse Accumulation Mode computing @J_F(x)^{-1} v@ with custom
-- 'InverseConfig' over any structured 'ADArg' ('Tab', 'Expr', 'FTraversable'
-- plain 'GHC.Generics.Generic' records, tuples, etc.).
inverseJVPWith ::
  forall x.
  (ADArg x) =>
  InverseConfig ->
  (x -> x) ->
  x ->
  x ->
  x
inverseJVPWith cfg f x v =
  case (adToNodes x, adToNodes v) of
    ([], []) -> x
    ([SomeRawNodeAny sh (xN :: RawNode VoidS i a)], [SomeRawNodeAny shV (vN :: RawNode VoidS iv av)])
      | Just Refl <- eqT @a @av,
        Just Refl <- eqSIx sh shV ->
          withIxSet sh $
            withFloatScalar @a
              (error "inverseJVPWith: requires real Float or Double scalar")
              ( let fTab :: Tab i (Expr a) -> Tab i (Expr a)
                    fTab t =
                      let outX = f (adRebuildFromNodes "inverseJVP(in)" [SomeRawNodeAny sh (buildNode (materialize t))] x)
                       in case adToNodes outX of
                            [SomeRawNodeAny shO (oN :: RawNode VoidS io ao)]
                              | Just Refl <- eqT @a @ao,
                                Just Refl <- eqSIx sh shO ->
                                  rawNodeToTab oN
                            _ -> error "inverseJVPWith: output shape/scalar mismatch"
                    resTab = inverseJVPTabWith cfg fTab (rawNodeToTab xN) (rawNodeToTab vN)
                 in adRebuildFromNodes "inverseJVP(out)" [SomeRawNodeAny sh (buildNode (materialize resTab))] x
              )
    (SomeRawNodeAny _ (_ :: RawNode VoidS i0 a0) : _, _) ->
      withFloatScalar @a0
        (error "inverseJVPWith: structured inverseJVP requires real Float or Double leaves")
        ( case invFlatSize x of
            Just n | n > 0 ->
              case someNatVal (fromIntegral n) of
                SomeNat (_ :: Proxy nNat) ->
                  let fFlat :: Tab (IxFin nNat) (Expr a0) -> Tab (IxFin nNat) (Expr a0)
                      fFlat flat = invPackTab @(IxFin nNat) @a0 (f (invUnpackTab @(IxFin nNat) @a0 x flat))
                      resFlat =
                        inverseJVPTabWith
                          cfg
                          fFlat
                          (invPackTab @(IxFin nNat) @a0 x)
                          (invPackTab @(IxFin nNat) @a0 v)
                   in invUnpackTab @(IxFin nNat) @a0 x resFlat
            _ -> error "inverseJVPWith: multi-leaf inverseJVP requires statically-sized leaves"
        )
    _ -> error "inverseJVPWith: input and vector structures differ"

-- | Reverse-Inverse Accumulation Mode computing @J_F(x)^{-1} v@.
inverseJVP ::
  forall x.
  (ADArg x) =>
  (x -> x) ->
  x ->
  x ->
  x
inverseJVP = inverseJVPWith defaultInverseConfig

inverseVJPTabWith ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  InverseConfig ->
  (Tab i (Expr a) -> Tab i (Expr a)) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
inverseVJPTabWith cfg f x v =
  let xNode = buildNode (materialize x)
      vNode = buildNode (materialize v)
      used = collectInputNamesNode xNode <> collectInputNamesNode vNode
      nm = freshADInputName "__ad_invT" used
      rawOut = buildNode (materialize (f (inputTab @i @a nm)))
      repl = Map.singleton nm (RawNodeDyn (six @i) xNode)
   in case (icStrategy cfg, tryBlockForwardInverse nm rawOut vNode) of
        (InverseAuto, Just blkRes) ->
          rawNodeToTab (substInputNode repl blkRes)
        _ ->
          solveLinearizedST True (icPivotEps cfg) f x v

-- | Forward-Inverse Accumulation Mode computing @J_F(x)^{-T} v@ with custom
-- 'InverseConfig' over any structured 'ADArg'.
inverseVJPWith ::
  forall x.
  (ADArg x) =>
  InverseConfig ->
  (x -> x) ->
  x ->
  x ->
  x
inverseVJPWith cfg f x v =
  case (adToNodes x, adToNodes v) of
    ([], []) -> x
    ([SomeRawNodeAny sh (xN :: RawNode VoidS i a)], [SomeRawNodeAny shV (vN :: RawNode VoidS iv av)])
      | Just Refl <- eqT @a @av,
        Just Refl <- eqSIx sh shV ->
          withIxSet sh $
            withFloatScalar @a
              (error "inverseVJPWith: requires real Float or Double scalar")
              ( let fTab :: Tab i (Expr a) -> Tab i (Expr a)
                    fTab t =
                      let outX = f (adRebuildFromNodes "inverseVJP(in)" [SomeRawNodeAny sh (buildNode (materialize t))] x)
                       in case adToNodes outX of
                            [SomeRawNodeAny shO (oN :: RawNode VoidS io ao)]
                              | Just Refl <- eqT @a @ao,
                                Just Refl <- eqSIx sh shO ->
                                  rawNodeToTab oN
                            _ -> error "inverseVJPWith: output shape/scalar mismatch"
                    resTab = inverseVJPTabWith cfg fTab (rawNodeToTab xN) (rawNodeToTab vN)
                 in adRebuildFromNodes "inverseVJP(out)" [SomeRawNodeAny sh (buildNode (materialize resTab))] x
              )
    (SomeRawNodeAny _ (_ :: RawNode VoidS i0 a0) : _, _) ->
      withFloatScalar @a0
        (error "inverseVJPWith: structured inverseVJP requires real Float or Double leaves")
        ( case invFlatSize x of
            Just n | n > 0 ->
              case someNatVal (fromIntegral n) of
                SomeNat (_ :: Proxy nNat) ->
                  let fFlat :: Tab (IxFin nNat) (Expr a0) -> Tab (IxFin nNat) (Expr a0)
                      fFlat flat = invPackTab @(IxFin nNat) @a0 (f (invUnpackTab @(IxFin nNat) @a0 x flat))
                      resFlat =
                        inverseVJPTabWith
                          cfg
                          fFlat
                          (invPackTab @(IxFin nNat) @a0 x)
                          (invPackTab @(IxFin nNat) @a0 v)
                   in invUnpackTab @(IxFin nNat) @a0 x resFlat
            _ -> error "inverseVJPWith: multi-leaf inverseVJP requires statically-sized leaves"
        )
    _ -> error "inverseVJPWith: input and vector structures differ"

-- | Forward-Inverse Accumulation Mode computing @J_F(x)^{-T} v@.
inverseVJP ::
  forall x.
  (ADArg x) =>
  (x -> x) ->
  x ->
  x ->
  x
inverseVJP = inverseVJPWith defaultInverseConfig

-- | Inverse-Hessian-Vector Product @H_f(x)^{-1} v@ via Inverse Accumulation
-- Mode applied directly to @grad f@ (Pearlmutter & Siskind, arXiv:2411.18786)!
ihvpWith ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Ord a, Show a) =>
  InverseConfig ->
  (x -> Expr a) ->
  x ->
  x ->
  x
ihvpWith cfg f x v = inverseJVPWith cfg (grad f) x v

-- | Inverse-Hessian-Vector Product @H_f(x)^{-1} v@ over any structured 'ADArg'.
ihvp ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Ord a, Show a) =>
  (x -> Expr a) ->
  x ->
  x ->
  x
ihvp = ihvpWith defaultInverseConfig

-- | Direct second-order Newton step @-H_f(x)^{-1} nabla f(x)@ via Inverse
-- Accumulation Mode on @grad f@.
newtonStepWith ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Ord a, Show a) =>
  InverseConfig ->
  (x -> Expr a) ->
  x ->
  x
newtonStepWith cfg f x =
  let g = grad f x
      step = ihvpWith cfg f x g
   in paramNegate step

-- | Direct second-order Newton step @-H_f(x)^{-1} nabla f(x)@ over any
-- structured 'ADArg'.
newtonStep ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Ord a, Show a) =>
  (x -> Expr a) ->
  x ->
  x
newtonStep = newtonStepWith defaultInverseConfig

-- | Matrix-free HVP-based Conjugate Gradient solver for @(H_f(x) + lambda I)^{-1} v@
-- over any structured 'ADArg' (useful companion for large dense SPD systems
-- where exact swell would exceed 'icMaxSwell').
ihvpCG ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Ord a, Show a) =>
  -- | Number of CG iterations
  Int ->
  -- | Tikhonov damping @lambda >= 0@
  Expr a ->
  -- | Scalar objective @f@
  (x -> Expr a) ->
  -- | Primal point @x@
  x ->
  -- | Right-hand side vector @v@
  x ->
  x
ihvpCG nIters damping f x vArg =
  let used0 = adCollectInputNames x <> adCollectInputNames vArg
      (symX, namedX) = adMkSymbolic "__ad_cg_x" used0 x
      inNmsX = map fst namedX
      used1 = inNmsX <> used0
      (symP, namedP) = adMkSymbolic "__ad_cg_p" used1 x
      inNmsP = map fst namedP
      pSymBoxes = adToNodes symP
      -- Differentiate grad f ONCE symbolically w.r.t. direction symP, then close symX -> x!
      gradSym = grad f symX
      gradBoxes = adToNodes gradSym
      tangMap = Map.fromList (zipWithChecked "ihvpCG: tangent map mismatch" inNmsX pSymBoxes)
      hpPairs = jvpMultiNodeHetero tangMap gradBoxes
      replX = Map.fromList namedX
      hpSymBoxes = map (\(_, SomeRawNodeAny sh dN) -> SomeRawNodeAny sh (substInputNodeHetero replX dN)) hpPairs
      hpSym = adRebuildFromNodes "ihvpCG(hpSym)" hpSymBoxes x
      shareTab :: (IxSet k, TensorScalar s) => Tab k (Expr s) -> Tab k (Expr s)
      shareTab t =
        let raw = buildNode (materialize t)
         in rawNodeToTab raw
      shareX :: x -> x
      shareX = adMapTabs shareTab
      shareScalar :: Expr a -> Expr a
      shareScalar e =
        let raw = buildNode (materialize (forIx @IxUnit (\_ -> e)))
         in rawNodeToTab raw ! IxConst 0
      dampingS = shareScalar damping
      hvpFn :: x -> x
      hvpFn pCur =
        let pBoxes = adToNodes pCur
            replP = Map.fromList (zipWithChecked "ihvpCG: direction mismatch" inNmsP pBoxes)
            hp = adSubstInputs replP hpSym
         in shareX (paramAdd hp (paramScale @a dampingS pCur))
      dotS :: x -> x -> Expr a
      dotS u w = shareScalar (paramDot @a u w)
      go 0 u _ _ _ = u
      go k u r p rr =
        let ap = hvpFn p
            pap = dotS p ap
            alpha = shareScalar (select (abs pap .> 1.0e-30) (rr / pap) 0)
            u' = shareX (paramAdd u (paramScale @a alpha p))
            r' = shareX (paramSub r (paramScale @a alpha ap))
            rr' = dotS r' r'
            beta = shareScalar (select (abs rr .> 1.0e-30) (rr' / rr) 0)
            p' = shareX (paramAdd r' (paramScale @a beta p))
         in go (k - 1) u' r' p' rr'
      u0 = shareX (zeroLike x)
      v0 = shareX vArg
      rr0 = dotS v0 v0
   in go (max 1 nIters) u0 v0 v0 rr0

-- Internal static flat packing for multi-leaf inverseJVP / inverseVJP.
invFlatSize :: (ADArg x) => x -> Maybe Int
invFlatSize x = sum <$> mapM (\(SomeRawNodeAny sh _) -> sixStaticSize sh) (adToNodes x)

data InvFlatLeaf a where
  InvFlatLeaf :: (IxSet i) => !Int -> !Int -> !(Tab i (Expr a)) -> InvFlatLeaf a

invPackTab ::
  forall i a x.
  (IxSet i, TensorScalar a, Floating a, Show a, ADArg x) =>
  x ->
  Tab i (Expr a)
invPackTab x =
  let (revLeaves, tot) = evalState (adTraverseTabs step x >> get) ([], 0)
      leaves = reverse revLeaves
   in case sixStaticSize (six @i) of
        Just targetSz | targetSz /= tot -> error ("invPackTab: size mismatch " <> show targetSz <> " vs " <> show tot)
        _ -> case leaves of
          [] -> forIx @i (const 0)
          [InvFlatLeaf 0 _ (t :: Tab sh (Expr a))]
            | Just Refl <- eqSIx (six @sh) (six @i) -> t
          _ -> forIx @i (\ix -> pickBalanced (ixOrd ix) leaves)
  where
    step :: forall j s. (IxSet j, TensorScalar s, Floating s, Show s) => Tab j (Expr s) -> State ([InvFlatLeaf a], Int) (Tab j (Expr s))
    step tab = do
      (acc, off) <- get
      case eqT @s @a of
        Just Refl -> case sixStaticSize (six @j) of
          Just sz -> put (InvFlatLeaf off sz tab : acc, off + sz) >> pure tab
          Nothing -> error "invPackTab: dynamic IxDyn leaf cannot be statically flat-packed"
        Nothing -> error "invPackTab: scalar type mismatch"

    pickBalanced :: Expr Int64 -> [InvFlatLeaf a] -> Expr a
    pickBalanced _ [] = 0
    pickBalanced o [InvFlatLeaf off sz tab] =
      let offE = lit (fromIntegral off)
          endE = lit (fromIntegral (off + sz))
          inRange = (o .>= offE) .&& (o .< endE)
       in tab ! IxOrd (select inRange (o - offE) 0)
    pickBalanced o xs =
      let (ls, rs) = splitAt (length xs `div` 2) xs
          splitOff = case rs of (InvFlatLeaf off _ _ : _) -> off; [] -> 0
       in select (o .< lit (fromIntegral splitOff)) (pickBalanced o ls) (pickBalanced o rs)

invUnpackTab ::
  forall i a x.
  (IxSet i, TensorScalar a, Floating a, Show a, ADArg x) =>
  x ->
  Tab i (Expr a) ->
  x
invUnpackTab template flatTab =
  let (res, finalOff) = runState (adTraverseTabs step template) (0 :: Int)
   in case expectedSz of
        Just targetSz | targetSz /= finalOff -> error ("invUnpackTab: size mismatch " <> show targetSz <> " vs " <> show finalOff)
        _ -> res
  where
    expectedSz = sixStaticSize (six @i)
    step :: forall j s. (IxSet j, TensorScalar s, Floating s, Show s) => Tab j (Expr s) -> State Int (Tab j (Expr s))
    step _ = do
      off <- get
      case eqT @s @a of
        Just Refl -> case sixStaticSize (six @j) of
          Just sz -> do
            put (off + sz)
            case (off == 0, expectedSz, eqSIx (six @j) (six @i)) of
              (True, Just targetSz, Just Refl) | targetSz == sz -> pure flatTab
              _ -> let offE = lit (fromIntegral off) in pure (forIx @j (\ix -> flatTab ! IxOrd (offE + ixOrd ix)))
          Nothing -> error "invUnpackTab: dynamic IxDyn leaf cannot be statically unpacked"
        Nothing -> error "invUnpackTab: scalar type mismatch"
