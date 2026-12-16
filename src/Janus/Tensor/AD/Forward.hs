{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Forward-mode automatic differentiation for @Janus.Tensor@ via dual numbers:
--
-- 1. **Polymorphic value-level dual numbers ('Dual')**: rank-2 tag @s@
--    prevents perturbation confusion and allows arbitrary nesting
--    (@Dual s1 (Dual s2 a)@, @Dual s1 (Rev s2 a)@, @Dual s (Expr Double)@).
-- 2. **Staged whole-tensor IR forward mode ('jvp', 'jvpScalar', 'jvpScalar1',
--    'jvp2', 'jacobianFwd')**: differentiates plain pure @Tab@ / @Expr@
--    functions across EVERY IR construct ('NFor', 'NReindex', 'EReduce',
--    parallel Kogge-Stone 'NAssocScan', 'NScan', 'NScatter', 'AccumM',
--    'TensorST', 'NContract', 'NAnnotate', and custom primitives) while
--    preserving DAG sharing via Merkle digests.
module Janus.Tensor.AD.Forward
  ( -- * Polymorphic Rank-2 Scoped Dual Numbers
    Dual (..),
    dualConst,
    dualVar,
    diffDual,
    jvpDual1,
    jvpDual,
    customPrimDualScalar,
    customPrimDual2Scalar,
    customPrimDual,

    -- * Staged Whole-Tensor IR Forward Mode (Pure `Tab` / `Expr` / HKD Functions)
    jvp,
    jvpF,
    jvpScalar,
    jvpScalarF,
    jvpScalar1,
    jvp2,
    jvp2Scalar,
    directionalDeriv,
    directionalDerivF,
    jacobianFwd,
    jacobianFwdF,

    -- * Low-Level IR Transformation & Substitution Utilities
    jvpNode,
    jvpNodeHetero,
    jvpMultiNodeHetero,
    adCollectInputNames,
    adSubstInputs,
    substInputNode,
    substInputNodeHetero,
    replaceNodesByDigest,
    substInputExpr,
    collectInputNamesNode,
    freshADInputName,
    substIxVarExpr,
    substScalarVarsInExpr,
    desugarCustomReduceExpr,
    mkReadRef,
    maxSTId,
  )
where

import Control.Monad.State.Strict (State, evalState, execState, get, gets, modify', put)
import Data.Complex (Complex)
import Data.HKD (FFunctor (..), FTraversable (..))
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.Algebra
  ( addMonoidSpec,
    commMonoidElementWeight,
    commMonoidIsAdd,
    jvpAssocScanIR,
    jvpContractIR,
    jvpReduceIR,
    jvpScatterIR,
    mulMonoidSpec,
  )
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    ADVal (..),
    JacBlock (..),
    JacRow (..),
    adMapTabs,
    adMkSymbolic,
    adRebuildFromNodes,
    adToNodes,
    zipWithChecked,
  )
import Janus.Tensor.AD.Types
  ( ADScalar (..),
    CustomKernelADRule (..),
    CustomNodeADAttr (..),
    CustomNodeADCall (..),
    CustomScalarADRule (..),
    RawNodeDyn (..),
    SomeRawNodeAny (..),
    addRawExpr,
    binOpDeriv1Diff,
    computeCustomADCallId,
    customNodeADKey,
    kernelADRuleKey,
    maxVarInExpr,
    maxVarInNode,
    mkCustomNodeADAttrs,
    mulRawExpr,
    normalizeCustomADNodeWith,
    rawExprToExpr,
    rawNodeToTab,
    rebuildCustomAnnotatedOuts,
    scalarADRuleKey,
    scalarUnOp1,
    subRawExpr,
    tabToRawNode,
    unOpDeriv1Diff,
    withDiffScalar,
    withFloatScalar,
    withIxSet,
    zeroRawExpr,
    zeroRawNode,
  )
import Janus.Tensor.Algebra
  ( TensorScalar,
  )
import Janus.Tensor.Compile.CSE (cseRawNodeStopAt, maxVarInRawNode)
import Janus.Tensor.Custom (KernelPrimSpec (..), ScalarPrimSpec (..), outIdxInt)
import Janus.Tensor.DSL
  ( IxExpr (IxOrd, IxPair, IxUnit),
    forIx,
    inputTab,
    ixOrd,
    koggeStoneAffineScan,
    lit,
    select,
    (!),
    (.==),
    (.>),
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    AffineScanAttr (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    Expr (..),
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    KernelCall (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    STUpdateMode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    Tab (..),
    affineScanAttrKey,
    buildNode,
    ixExprShape,
    mapExpr2,
    materialize,
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkMkComplex,
    mkContract,
    mkFor,
    mkGuardedAffine,
    mkIf,
    mkImagPart,
    mkIndex,
    mkIterate,
    mkKernelCall,
    mkKernelPrimOut,
    mkLet,
    mkLit,
    mkOrd,
    mkReadMTab,
    mkReadSTRef,
    mkRealPart,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTOut,
    mkRunSTScalar,
    mkSTMultiCall,
    mkScalarPrim,
    mkScalarVar,
    mkScan,
    mkScatter,
    mkSelect,
    mkUnOp,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
    stOutSpecsIds,
    unExpr,
  )
import Janus.Tensor.Index (IxKind (..), IxSet (..), SIx (..), eqSIx, sixStaticSize)
import Janus.Tensor.Types (insertPrimAttr, lookupPrimAttr)

--------------------------------------------------------------------------------
-- 1. Polymorphic Value-Level Dual Numbers (`Dual s a`)
--------------------------------------------------------------------------------

-- | First-order dual number @a + eps * da@ tagged by a rank-2 phantom skolem
-- @s@ to statically rule out perturbation confusion when nesting AD modes.
data Dual s a = Dual
  { dPrimal :: !a,
    dTangent :: !a
  }
  deriving stock (Eq, Ord, Show, Functor)

dualConst :: (Num a) => a -> Dual s a
dualConst x = Dual x 0

dualVar :: a -> a -> Dual s a
dualVar = Dual

instance (Num a) => Num (Dual s a) where
  fromInteger n = Dual (fromInteger n) 0
  Dual x dx + Dual y dy = Dual (x + y) (dx + dy)
  Dual x dx - Dual y dy = Dual (x - y) (dx - dy)
  Dual x dx * Dual y dy = Dual (x * y) (dx * y + x * dy)
  negate (Dual x dx) = Dual (negate x) (negate dx)
  abs (Dual x dx) = Dual (abs x) (signum x * dx)
  signum (Dual x _) = Dual (signum x) 0

instance (Fractional a) => Fractional (Dual s a) where
  fromRational q = Dual (fromRational q) 0
  Dual x dx / Dual y dy = Dual (x / y) ((dx * y - x * dy) / (y * y))
  recip (Dual x dx) = Dual (recip x) (negate dx / (x * x))

instance (Floating a) => Floating (Dual s a) where
  pi = Dual pi 0
  exp (Dual x dx) = let ex = exp x in Dual ex (ex * dx)
  log (Dual x dx) = Dual (log x) (dx / x)
  sqrt (Dual x dx) = let s = sqrt x in Dual s (0.5 * dx / s)
  Dual x dx ** Dual y dy =
    let p = x ** y
     in Dual p (y * (x ** (y - 1)) * dx + p * log x * dy)
  sin (Dual x dx) = Dual (sin x) (cos x * dx)
  cos (Dual x dx) = Dual (cos x) (negate (sin x) * dx)
  tan (Dual x dx) = let t = tan x in Dual t ((1 + t * t) * dx)
  asin (Dual x dx) = Dual (asin x) (dx / sqrt (1 - x * x))
  acos (Dual x dx) = Dual (acos x) (negate dx / sqrt (1 - x * x))
  atan (Dual x dx) = Dual (atan x) (dx / (1 + x * x))
  sinh (Dual x dx) = Dual (sinh x) (cosh x * dx)
  cosh (Dual x dx) = Dual (cosh x) (sinh x * dx)
  tanh (Dual x dx) = let t = tanh x in Dual t ((1 - t * t) * dx)
  asinh (Dual x dx) = Dual (asinh x) (dx / sqrt (1 + x * x))
  acosh (Dual x dx) = Dual (acosh x) (dx / sqrt (x * x - 1))
  atanh (Dual x dx) = Dual (atanh x) (dx / (1 - x * x))

instance (ADScalar a) => ADScalar (Dual s a) where
  adLGamma (Dual x dx) = Dual (adLGamma x) (adDigamma x * dx)
  adDigamma (Dual x dx) = Dual (adDigamma x) (adTrigamma x * dx)
  adTrigamma (Dual x dx) = Dual (adTrigamma x) (adTetragamma x * dx)
  adTetragamma (Dual x dx) = Dual (adTetragamma x) (adPentagamma x * dx)
  adPentagamma (Dual x dx) = Dual (adPentagamma x) (scalarUnOp1 "pentagamma" x * dx)
  adErf (Dual x dx) = Dual (adErf x) (scalarUnOp1 "erf" x * dx)
  adErfc (Dual x dx) = Dual (adErfc x) (scalarUnOp1 "erfc" x * dx)
  adErfInv (Dual x dx) = Dual (adErfInv x) (scalarUnOp1 "erfinv" x * dx)
  adLog1p (Dual x dx) = Dual (adLog1p x) (dx / (1 + x))
  adExpm1 (Dual x dx) = Dual (adExpm1 x) (exp x * dx)
  adRsqrt (Dual x dx) = Dual (adRsqrt x) (scalarUnOp1 "rsqrt" x * dx)

-- | Scalar derivative @f'(x)@ via rank-2 scoped dual numbers.
diffDual :: (Num a) => (forall s. Dual s a -> Dual s a) -> a -> a
diffDual f x = dTangent (f (Dual x 1))

-- | Scalar @(f(x), f'(x) * dx)@ via rank-2 scoped dual numbers.
jvpDual1 :: (forall s. Dual s a -> Dual s a) -> a -> a -> (a, a)
jvpDual1 f x dx =
  let Dual y dy = f (Dual x dx)
   in (y, dy)

-- | Container JVP via rank-2 scoped dual numbers (e.g. 'Tab', 'V3', '[]').
jvpDual ::
  (Applicative f, Functor g) =>
  (forall s. f (Dual s a) -> g (Dual s a)) ->
  f a ->
  f a ->
  (g a, g a)
jvpDual f xs dxs =
  let res = f (Dual <$> xs <*> dxs)
   in (fmap dPrimal res, fmap dTangent res)

-- | Custom forward-mode AD primitive over a container @f (Dual s a)@ returning
-- a single scalar @Dual s a@, given primal @fwd@ and JVP @jvpFn(x, y, dx) -> dy@.
customPrimDualScalar ::
  (Functor f) =>
  (f a -> a) ->
  (f a -> a -> f a -> a) ->
  f (Dual s a) ->
  Dual s a
customPrimDualScalar fwd jvpFn xs =
  let px = fmap dPrimal xs
      dx = fmap dTangent xs
      y = fwd px
   in Dual y (jvpFn px y dx)

-- | Custom two-input forward-mode AD primitive returning a single scalar @Dual s a@.
customPrimDual2Scalar ::
  (Functor f, Functor g) =>
  (f a -> g a -> a) ->
  (f a -> g a -> a -> f a -> g a -> a) ->
  f (Dual s a) ->
  g (Dual s a) ->
  Dual s a
customPrimDual2Scalar fwd jvpFn xs ys =
  let px = fmap dPrimal xs
      py = fmap dPrimal ys
      dx = fmap dTangent xs
      dy = fmap dTangent ys
      out = fwd px py
   in Dual out (jvpFn px py out dx dy)

-- | Custom multi-output forward-mode AD primitive mapping @f (Dual s a) -> g (Dual s a)@.
customPrimDual ::
  (Functor f, Traversable g) =>
  (f a -> g a) ->
  (f a -> g a -> f a -> g a) ->
  f (Dual s a) ->
  g (Dual s a)
customPrimDual fwd jvpFn xs =
  let px = fmap dPrimal xs
      dx = fmap dTangent xs
      py = fwd px
      dy = jvpFn px py dx
   in zipDualContainer py dy
  where
    zipDualContainer :: (Traversable g) => g a -> g a -> g (Dual s a)
    zipDualContainer ps ts =
      let tList = foldr (:) [] ts
          step p = do
            remTs <- gets id
            case remTs of
              (t : rest) -> modify' (const rest) >> pure (Dual p t)
              [] -> error "customPrimDual: tangent output length mismatch"
       in evalState (traverse step ps) tList

--------------------------------------------------------------------------------
-- 2. Staged Whole-Tensor IR Forward Mode (`jvpNode`)
--------------------------------------------------------------------------------

data SomeDualNodeAny where
  SomeDualNodeAny :: (TensorScalar b) => !(SIx i) -> !(RawNode i b) -> !(RawNode i b) -> SomeDualNodeAny

data SomeRawExprAny where
  SomeRawExprAny :: (TensorScalar b) => !(RawExpr b) -> SomeRawExprAny

data FwdEnv = FwdEnv
  { feInputTangents :: !(Map.Map Text.Text SomeRawNodeAny),
    feScalarTangents :: !(IM.IntMap SomeRawExprAny),
    -- | Offset added to primal STRef/MTab IDs to obtain companion tangent IDs
    feSTOffset :: !Int
  }

data FwdState = FwdState
  { fsNextVar :: !Int,
    fsDualNodes :: !(Map.Map Digest SomeDualNodeAny),
    fsKernelJVP :: !(Map.Map Digest [SomeRawNodeAny]),
    fsCustomJVP :: !(Map.Map Digest [SomeRawNodeAny])
  }

type FwdM = State FwdState

allocFwdVar :: FwdM Int
allocFwdVar = do
  v <- gets fsNextVar
  modify' (\st -> st {fsNextVar = v + 1})
  pure v

-- | Differentiate a 'RawNode' DAG in dual-number semantics with heterogeneous
-- input tangent types, memoizing by Merkle 'Digest' so shared subgraphs
-- (including multi-output 'NKernelPrim' calls and mixed real\/complex
-- subgraphs) are differentiated exactly once.
jvpNodeHetero ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  Map.Map Text.Text SomeRawNodeAny ->
  RawNode i a ->
  (RawNode i a, RawNode i a)
jvpNodeHetero tangAny root0 =
  let isAtomicJVP call = case cnacJVP call of Just _ -> True; Nothing -> False
      stopAtJVP attrs = case lookupPrimAttr customNodeADKey attrs of
        Just (CustomNodeADAttr call _) -> isAtomicJVP call
        Nothing -> False
      stopAtAnyCustom attrs = case lookupPrimAttr customNodeADKey attrs of
        Just _ -> True
        Nothing -> False
      cseForJVP :: (TensorScalar b) => RawNode k b -> RawNode k b
      cseForJVP = cseRawNodeStopAt stopAtJVP
      root = normalizeCustomADNodeWith isAtomicJVP cseForJVP (cseForJVP root0)
      initEnv = FwdEnv {feInputTangents = tangAny, feScalarTangents = IM.empty, feSTOffset = 0}
      initSt =
        FwdState
          { fsNextVar = 1 + maxVarInRawNode root,
            fsDualNodes = Map.empty,
            fsKernelJVP = Map.empty,
            fsCustomJVP = Map.empty
          }
      (pOut, dOut) = evalState (jvpNodeM initEnv root) initSt
   in (pOut, cseRawNodeStopAt stopAtAnyCustom dOut)

-- | Differentiate multiple 'RawNode' outputs in a single shared dual-number
-- pass (sharing 'fsDualNodes', 'fsKernelJVP', and 'fsCustomJVP' caches across
-- all outputs so common subgraphs are differentiated once).
jvpMultiNodeHetero ::
  Map.Map Text.Text SomeRawNodeAny ->
  [SomeRawNodeAny] ->
  [(SomeRawNodeAny, SomeRawNodeAny)]
jvpMultiNodeHetero tangAny roots0 =
  let isAtomicJVP call = case cnacJVP call of Just _ -> True; Nothing -> False
      stopAtJVP attrs = case lookupPrimAttr customNodeADKey attrs of
        Just (CustomNodeADAttr call _) -> isAtomicJVP call
        Nothing -> False
      stopAtAnyCustom attrs = case lookupPrimAttr customNodeADKey attrs of
        Just _ -> True
        Nothing -> False
      cseForJVP :: (TensorScalar b) => RawNode k b -> RawNode k b
      cseForJVP = cseRawNodeStopAt stopAtJVP
      roots =
        map
          (\(SomeRawNodeAny sh n) -> SomeRawNodeAny sh (normalizeCustomADNodeWith isAtomicJVP cseForJVP (cseForJVP n)))
          roots0
      initEnv = FwdEnv {feInputTangents = tangAny, feScalarTangents = IM.empty, feSTOffset = 0}
      maxV = maximum (0 : map (\(SomeRawNodeAny _ n) -> maxVarInRawNode n) roots)
      initSt =
        FwdState
          { fsNextVar = 1 + maxV,
            fsDualNodes = Map.empty,
            fsKernelJVP = Map.empty,
            fsCustomJVP = Map.empty
          }
      goRoot (SomeRawNodeAny sh n) = do
        (pOut, dOut) <- jvpNodeM initEnv n
        pure (SomeRawNodeAny sh pOut, SomeRawNodeAny sh (cseRawNodeStopAt stopAtAnyCustom dOut))
   in evalState (mapM goRoot roots) initSt

-- | Differentiate a 'RawNode' DAG in dual-number semantics, memoizing by Merkle
-- 'Digest' so shared subgraphs (including multi-output 'NKernelPrim' calls and
-- mixed real\/complex subgraphs) are differentiated exactly once.
jvpNode ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  Map.Map Text.Text (RawNodeDyn a) ->
  RawNode i a ->
  (RawNode i a, RawNode i a)
jvpNode tangents =
  jvpNodeHetero (Map.map (\(RawNodeDyn sh n) -> SomeRawNodeAny sh n) tangents)

jvpNodeM ::
  forall i a.
  (TensorScalar a) =>
  FwdEnv ->
  RawNode i a ->
  FwdM (RawNode i a, RawNode i a)
jvpNodeM env0 node = do
  let dig = rawNodeDigest node
      sh = rawNodeShape node
  mCached <- gets (Map.lookup dig . fsDualNodes)
  case mCached of
    Just (SomeDualNodeAny sh' (pN :: RawNode i' b') dN)
      | Just Refl <- eqT @a @b', Just Refl <- eqSIx sh sh' -> pure (pN, dN)
    _ -> do
      (pN, dN) <-
        withDiffScalar @a
          (pure (node, zeroRawNode sh))
          (computeNode node)
      modify' (\st -> st {fsDualNodes = Map.insert dig (SomeDualNodeAny sh pN dN) (fsDualNodes st)})
      pure (pN, dN)
  where
    -- A RawNode is an independent table scope: never leak an enclosing
    -- consumer's local ELet / TensorST bindings into a child RawNode!
    env = env0 {feScalarTangents = IM.empty, feSTOffset = 0}
    computeNode ::
      (Floating a, Show a) =>
      RawNode i a ->
      FwdM (RawNode i a, RawNode i a)
    computeNode = \case
      n@(NInput _ nm sh) ->
        case Map.lookup nm (feInputTangents env) of
          Just (SomeRawNodeAny sh' (tNode :: RawNode i' b'))
            | Just Refl <- eqT @a @b', Just Refl <- eqSIx sh sh' -> pure (n, tNode)
          _ -> pure (n, zeroRawNode sh)
      n@(NFor _ sh v body) -> do
        (_, dBody) <- jvpExprM env body
        pure (n, mkFor sh v dBody)
      n@(NReindex _ morph inner) -> do
        (_, dInner) <- jvpNodeM env inner
        pure (n, mkReindex morph dInner)
      n@(NScatter _ cm si sj v dstIx valE) -> do
        (_, dValE) <- jvpExprM env valE
        pure (n, jvpScatterIR cm si sj v dstIx valE dValE n)
      n@(NRunAccum _ cm sh (AccumProgram stms)) -> do
        dNode <- jvpRunAccumM env cm sh stms n
        pure (n, dNode)
      n@(NRunST _ sh (STProgram stms resId)) -> do
        let off = 1 + maxSTId stms
            envST = env {feSTOffset = off}
        stms' <- concat <$> mapM (jvpSTStmtM envST) stms
        pure (n, mkRunST sh (STProgram stms' (resId + off)))
      n@(NRunSTOut _ call idx) -> do
        let stms = smcStmts call
            off = 1 + maxSTId stms
            envST = env {feSTOffset = off}
            resId = stOutSpecsIds (smcOuts call) !! outIdxInt idx
        stms' <- concat <$> mapM (jvpSTStmtM envST) stms
        pure (n, mkRunST (rawNodeShape n) (STProgram stms' (resId + off)))
      n@(NScan _ sh initE xs cVar xVar stepE) -> do
        dScan <- jvpScanRecurrenceM env sh initE xs cVar xVar stepE
        pure (n, dScan)
      n@(NAssocScan _ mon sh xs)
        | msFastKind mon == MonoidFastCustom -> do
            dScan <- jvpScanRecurrenceM env sh (msEmpty mon) xs (msLhsVar mon) (msRhsVar mon) (msCombine mon)
            pure (n, dScan)
        | otherwise -> do
            (pXs, dXs) <- jvpNodeM env xs
            pure (n, jvpAssocScanIR mon sh pXs n dXs)
      n@(NContract _ sr spec) -> do
        dOps <-
          mapM
            ( \(ContractOperand opN ls) -> do
                (_, dN) <- jvpNodeM env opN
                pure (ContractOperand dN ls)
            )
            (csOperands spec)
        pure (n, jvpContractIR sr spec n dOps)
      n@(NKernelPrim _ call idx) -> do
        let spec = kcSpec call
            cDig = kcDigest call
            outSh = rawNodeShape n
        case lookupPrimAttr kernelADRuleKey (kpAttrs spec) of
          Just rule -> do
            mOuts <- gets (Map.lookup cDig . fsKernelJVP)
            dOuts <- case mOuts of
              Just outs -> pure outs
              Nothing -> do
                (pBoxes, dBoxes) <- jvpHNodeArgsM env (kcArgs call)
                let outs = ckadJVP rule pBoxes dBoxes
                modify' (\st -> st {fsKernelJVP = Map.insert cDig outs (fsKernelJVP st)})
                pure outs
            let k = outIdxInt idx
            case drop k dOuts of
              (SomeRawNodeAny sh' (dN :: RawNode i' b') : _)
                | Just Refl <- eqT @a @b', Just Refl <- eqSIx outSh sh' -> pure (n, dN)
              _ ->
                error
                  ( "jvpNode: KernelPrimSpec "
                      <> Text.unpack (kpName spec)
                      <> " ad_kernel_rule output #"
                      <> show k
                      <> " shape/scalar mismatch"
                  )
          Nothing ->
            error ("jvpNode: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no ad_kernel_rule in PrimAttrMap")
      n@(NIterate {}) ->
        if Set.disjoint (Set.fromList (collectInputNamesNode n)) (Map.keysSet (feInputTangents env))
          then pure (n, zeroRawNode (rawNodeShape n))
          else error "jvpNode: direct forward-mode AD through NIterate is not supported; differentiate inside the step function instead"
      n@(NAnnotate _ attrs inner)
        | Just (AffineScanAttr shA (asN :: RawNode iA aA) bsN) <- lookupPrimAttr affineScanAttrKey attrs,
          Just Refl <- eqT @a @aA,
          Just Refl <- eqSIx (rawNodeShape n) shA ->
            withDiffScalar @a (pure (n, zeroRawNode shA)) $ do
              (pA, dA) <- jvpNodeM env asN
              (pB, dB) <- jvpNodeM env bsN
              let pY =
                    if rawNodeDigest pA == rawNodeDigest asN && rawNodeDigest pB == rawNodeDigest bsN
                      then n
                      else withIxSet shA $
                        let lvl = 1 + max (maxVarInNode pA) (maxVarInNode pB)
                         in tabToRawNode lvl (koggeStoneAffineScan (rawNodeToTab pA) (rawNodeToTab pB))
                  dY = withIxSet shA $
                    let lvl = 1 + maximum [maxVarInNode pA, maxVarInNode pY, maxVarInNode dA, maxVarInNode dB]
                        yTab = rawNodeToTab pY
                        dATab = rawNodeToTab dA
                        dBTab = rawNodeToTab dB
                        rhsTab = forIx $ \ix@(IxOrd o) ->
                          let hasPrev = o .> 0
                              prevIx = IxOrd (select hasPrev (o - 1) 0)
                           in dBTab ! ix + select hasPrev ((dATab ! ix) * (yTab ! prevIx)) 0
                     in tabToRawNode lvl (koggeStoneAffineScan (rawNodeToTab pA) rhsTab)
              pure (pY, dY)
        | otherwise ->
            case lookupPrimAttr customNodeADKey attrs of
              Just (CustomNodeADAttr call outIdx)
                | Just jvpFn <- cnacJVP call -> do
                    let cDig = cnacId call
                        outSh = rawNodeShape n
                    mOuts <- gets (Map.lookup cDig . fsCustomJVP)
                    dOuts <- case mOuts of
                      Just outs -> pure outs
                      Nothing -> do
                        (pBoxes, dBoxes) <- jvpSomeRawListM env (cnacInputs call)
                        let pOuts = rebuildCustomAnnotatedOuts call
                            outs = jvpFn pBoxes pOuts dBoxes
                        modify' (\st -> st {fsCustomJVP = Map.insert cDig outs (fsCustomJVP st)})
                        pure outs
                    case drop outIdx dOuts of
                      (SomeRawNodeAny sh' (dN :: RawNode i' b') : _)
                        | Just Refl <- eqT @a @b', Just Refl <- eqSIx outSh sh' -> pure (n, dN)
                      _ ->
                        error
                          ( "jvpNode: CustomNodeADCall "
                              <> Text.unpack (cnacName call)
                              <> " output #"
                              <> show outIdx
                              <> " shape/scalar mismatch"
                          )
              _ -> do
                (pInner, dInner) <- jvpNodeM env inner
                pure (mkAnnotateNode attrs pInner, dInner)

mkReadRef :: (TensorScalar a) => Int -> RawExpr a
mkReadRef = mkReadSTRef

jvpScanRecurrenceM ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  FwdEnv ->
  SIx i ->
  RawExpr a ->
  RawNode i a ->
  Int ->
  Int ->
  RawExpr a ->
  FwdM (RawNode i a)
jvpScanRecurrenceM env sh initE xs cVar xVar stepE = do
  (_, dInitE) <- jvpExprM env initE
  (pXs, dXs) <- jvpNodeM env xs
  let off = 1 + maximum [cVar, xVar, maxVarInExpr initE, maxVarInExpr stepE, maxVarInNode pXs, maxVarInNode dXs]
      cRefId = 0
      dcRefId = 1
      outTabId = 2
      ixVar = off
      envStep =
        env
          { feScalarTangents =
              IM.insert cVar (SomeRawExprAny (mkReadRef @a dcRefId)) $
                IM.insert xVar (SomeRawExprAny (mkIndex dXs (RIxVar ixVar sh))) (feScalarTangents env)
          }
      substStep = substScalarVarsInExpr (IM.fromList [(cVar, mkReadRef @a cRefId), (xVar, mkIndex pXs (RIxVar ixVar sh))])
      stepP = substStep stepE
  (_, stepD0) <- jvpExprM envStep stepE
  let stepD = substStep stepD0
      stProg =
        STProgram
          { stStmts =
              [ STNewRef cRefId initE,
                STNewRef dcRefId dInitE,
                STNewMTab outTabId sh (zeroRawNode sh :: RawNode i a),
                STFor
                  sh
                  ixVar
                  [ STNewRef 3 stepP,
                    STNewRef 4 stepD,
                    STWriteRef cRefId (mkReadRef @a 3),
                    STWriteRef dcRefId (mkReadRef @a 4),
                    STWriteMTab outTabId sh (RIxVar ixVar sh) (mkReadRef @a 4)
                  ]
              ],
            stResult = outTabId
          }
  pure (mkRunST sh stProg)

maxRefInExpr :: RawExpr a -> Int
maxRefInExpr = \case
  EUnOp _ _ x -> maxRefInExpr x
  EBinOp _ _ x y -> max (maxRefInExpr x) (maxRefInExpr y)
  ECmp _ _ x y -> max (maxRefInExpr x) (maxRefInExpr y)
  ESelect _ c t f -> maximum [maxRefInExpr c, maxRefInExpr t, maxRefInExpr f]
  EIf _ c t f -> maximum [maxRefInExpr c, maxRefInExpr t, maxRefInExpr f]
  ELet _ _ r b -> max (maxRefInExpr r) (maxRefInExpr b)
  ECast _ x -> maxRefInExpr x
  ERealPart _ x -> maxRefInExpr x
  EImagPart _ x -> maxRefInExpr x
  EMkComplex _ r i -> max (maxRefInExpr r) (maxRefInExpr i)
  EReduce _ _ _ _ b -> maxRefInExpr b
  EAnnotate _ _ x -> maxRefInExpr x
  EReadSTRef _ rid -> rid
  EReadMTab _ tid _ _ -> tid
  ERunSTScalar _ (STProgram stms r) -> max (maxSTId stms) (maxRefInExpr r)
  EGuardedAffine _ _ _ _ b -> maxRefInExpr b
  _ -> 0

-- | Desugar a custom 'EReduce' into an equivalent sequential 'ERunSTScalar'
-- loop for forward, reverse, and second-order DOF differentiation.
desugarCustomReduceExpr ::
  forall i a.
  (TensorScalar a) =>
  MonoidSpec a ->
  SIx i ->
  Int ->
  RawExpr a ->
  RawExpr a
desugarCustomReduceExpr mon sh v body =
  let rid = 1 + maxRefInExpr body
      stepE =
        substScalarVarsInExpr
          (IM.fromList [(msLhsVar mon, mkReadRef @a rid), (msRhsVar mon, body)])
          (msCombine mon)
   in mkRunSTScalar
        ( STProgram
            { stStmts =
                [ STNewRef rid (msEmpty mon),
                  STFor sh v [STWriteRef rid stepE]
                ],
              stResult = mkReadRef @a rid
            }
        )

jvpHNodeArgsM ::
  FwdEnv ->
  HNodeArgs specs ->
  FwdM ([SomeRawNodeAny], [SomeRawNodeAny])
jvpHNodeArgsM _ HNNil = pure ([], [])
jvpHNodeArgsM env (HNCons n rest) = do
  (pN, dN) <- jvpNodeM env n
  (pR, dR) <- jvpHNodeArgsM env rest
  pure (SomeRawNodeAny (rawNodeShape pN) pN : pR, SomeRawNodeAny (rawNodeShape dN) dN : dR)

jvpSomeRawListM ::
  FwdEnv ->
  [SomeRawNodeAny] ->
  FwdM ([SomeRawNodeAny], [SomeRawNodeAny])
jvpSomeRawListM _ [] = pure ([], [])
jvpSomeRawListM env (SomeRawNodeAny _ n : rest) = do
  (pN, dN) <- jvpNodeM env n
  (pR, dR) <- jvpSomeRawListM env rest
  pure (SomeRawNodeAny (rawNodeShape pN) pN : pR, SomeRawNodeAny (rawNodeShape dN) dN : dR)

-- | Dualize a 'NRunAccum' ('AccumM') block over any differentiable 'CommutativeMonoid'.
jvpRunAccumM ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  FwdEnv ->
  MonoidSpec a ->
  SIx i ->
  [AccumStmt i a] ->
  RawNode i a ->
  FwdM (RawNode i a)
jvpRunAccumM env cm sh stms primalOut =
  withIxSet sh $
    if commMonoidIsAdd cm
      then do
        dStms <- mapM (dualAccumStmt (\_ _ dE -> dE)) stms
        pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram dStms))
      else
        withFloatScalar @a
          (pure (zeroRawNode sh))
          goNonAdd
  where
    goNonAdd :: (Ord a) => FwdM (RawNode i a)
    goNonAdd
      | msFastKind cm == MonoidFastMax || msFastKind cm == MonoidFastMin = do
          let outTab = rawNodeToTab primalOut
              cntStms = map (mapAccumWrite (\ix vE -> unExpr (select (rawExprToExpr vE .== (outTab ! ix)) 1 0) (1 + maxVarInExpr vE))) stms
              cntNode = mkRunAccum (addMonoidSpec @a) sh (AccumProgram cntStms)
              cntTab = rawNodeToTab cntNode
          dStms <-
            mapM
              ( dualAccumStmt $ \ix vE dE ->
                  let lvl = 1 + max (maxVarInExpr vE) (maxVarInExpr dE)
                      c = cntTab ! ix
                      w = select (rawExprToExpr vE .== (outTab ! ix)) (1 / select (c .> 0) c 1) 0
                   in unExpr (w * rawExprToExpr dE) lvl
              )
              stms
          pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram dStms))
      | msFastKind cm == MonoidFastMul = do
          let nzStms = map (mapAccumWrite (\_ vE -> unExpr (select (rawExprToExpr vE .== 0) 1 (rawExprToExpr vE)) (1 + maxVarInExpr vE))) stms
              zcStms = map (mapAccumWrite (\_ vE -> unExpr (select (rawExprToExpr vE .== 0) 1 0) (1 + maxVarInExpr vE))) stms
              nzTab = rawNodeToTab (mkRunAccum (mulMonoidSpec @a) sh (AccumProgram nzStms))
              zcTab = rawNodeToTab (mkRunAccum (addMonoidSpec @a) sh (AccumProgram zcStms))
          dStms <-
            mapM
              ( dualAccumStmt $ \ix vE dE ->
                  let lvl = 1 + max (maxVarInExpr vE) (maxVarInExpr dE)
                      ve = rawExprToExpr vE
                      nzP = nzTab ! ix
                      zc = zcTab ! ix
                      andB = mapExpr2 (mkBinOp BAnd)
                      w = select (zc .== 0) (nzP / select (ve .== 0) 1 ve) (select ((zc .== 1) `andB` (ve .== 0)) nzP 0)
                   in unExpr (w * rawExprToExpr dE) lvl
              )
              stms
          pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram dStms))
      | otherwise = do
          let outTab = rawNodeToTab primalOut
          dStms <-
            mapM
              ( dualAccumStmt $ \ix vE dE ->
                  let lvl = 1 + max (maxVarInExpr vE) (maxVarInExpr dE)
                      w = commMonoidElementWeight cm (rawExprToExpr vE) (outTab ! ix)
                   in unExpr (w * rawExprToExpr dE) lvl
              )
              stms
          pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram dStms))

    dualAccumStmt ::
      (IxExpr i -> RawExpr a -> RawExpr a -> RawExpr a) ->
      AccumStmt i a ->
      FwdM (AccumStmt i a)
    dualAccumStmt mkVal = \case
      AccumWrite ix valE -> do
        (pV, dV) <- jvpExprM env valE
        pure (AccumWrite ix (mkVal ix pV dV))
      AccumParFor jSh v body ->
        AccumParFor jSh v <$> mapM (dualAccumStmt mkVal) body
      AccumWhen c body ->
        AccumWhen c <$> mapM (dualAccumStmt mkVal) body

    mapAccumWrite :: (IxExpr i -> RawExpr a -> RawExpr a) -> AccumStmt i a -> AccumStmt i a
    mapAccumWrite f = \case
      AccumWrite ix v -> AccumWrite ix (f ix v)
      AccumParFor s v body -> AccumParFor s v (map (mapAccumWrite f) body)
      AccumWhen c body -> AccumWhen c (map (mapAccumWrite f) body)

-- | Dualize a single 'STStmt' in lockstep (primal + companion tangent IDs).
jvpSTStmtM ::
  FwdEnv ->
  STStmt ->
  FwdM [STStmt]
jvpSTStmtM env = \case
  STNewRef rid (e :: RawExpr b) ->
    withDiffScalar @b
      (pure [STNewRef rid e])
      ( do
          (pE, dE) <- jvpExprM env e
          pure [STNewRef rid pE, STNewRef (rid + feSTOffset env) dE]
      )
  STWriteRef rid (e :: RawExpr b) ->
    withDiffScalar @b
      (pure [STWriteRef rid e])
      ( do
          (pE, dE) <- jvpExprM env e
          pure [STWriteRef (rid + feSTOffset env) dE, STWriteRef rid pE]
      )
  STNewMTab tid sh (n :: RawNode j b) ->
    withDiffScalar @b
      (pure [STNewMTab tid sh n])
      ( do
          (pN, dN) <- jvpNodeM env n
          pure [STNewMTab tid sh pN, STNewMTab (tid + feSTOffset env) sh dN]
      )
  STWriteMTab tid sh ix (e :: RawExpr b) ->
    withDiffScalar @b
      (pure [STWriteMTab tid sh ix e])
      ( do
          (pE, dE) <- jvpExprM env e
          pure [STWriteMTab (tid + feSTOffset env) sh ix dE, STWriteMTab tid sh ix pE]
      )
  STAtomicAddMTab tid sh ix (e :: RawExpr b) ->
    withDiffScalar @b
      (pure [STAtomicAddMTab tid sh ix e])
      ( do
          (pE, dE) <- jvpExprM env e
          pure [STAtomicAddMTab (tid + feSTOffset env) sh ix dE, STAtomicAddMTab tid sh ix pE]
      )
  STFor sh v body -> do
    body' <- concat <$> mapM (jvpSTStmtM env) body
    pure [STFor sh v body']
  STWhile cond body -> do
    body' <- concat <$> mapM (jvpSTStmtM env) body
    pure [STWhile cond body']
  STWhen cond body -> do
    body' <- concat <$> mapM (jvpSTStmtM env) body
    pure [STWhen cond body']
  STParFor sh v body -> do
    body' <- concat <$> mapM (jvpSTStmtM env) body
    pure [STParFor sh v body']
  STReduce mon sh v (body :: RawExpr b) rid ->
    withDiffScalar @b
      (pure [STReduce mon sh v body rid])
      ( if msFastKind mon == MonoidFastCustom
          then do
            let stepE =
                  substScalarVarsInExpr
                    (IM.fromList [(msLhsVar mon, mkReadRef @b rid), (msRhsVar mon, body)])
                    (msCombine mon)
            concat <$> mapM (jvpSTStmtM env) [STWriteRef rid (msEmpty mon), STFor sh v [STWriteRef rid stepE]]
          else do
            (pE, dE) <- jvpExprM env (mkReduce mon sh v body)
            pure [STWriteRef (rid + feSTOffset env) dE, STWriteRef rid pE]
      )
  stm@(STContractUpdate sr mode (sA :: STMTabSlice b) sB sC tri) ->
    withDiffScalar @b
      (pure [stm])
      ( let off = feSTOffset env
            dA = sA {smsTabId = smsTabId sA + off}
            dB = sB {smsTabId = smsTabId sB + off}
            dC = sC {smsTabId = smsTabId sC + off}
            secondMode = case mode of
              STAssign -> STAddAssign
              STAddAssign -> STAddAssign
              STSubAssign -> STSubAssign
         in pure
              [ stm,
                STContractUpdate sr mode dA sB dC tri,
                STContractUpdate sr secondMode sA dB dC tri
              ]
      )

maxSTId :: [STStmt] -> Int
maxSTId = foldl' (\acc s -> max acc (go s)) 0
  where
    go = \case
      STNewRef r _ -> r
      STWriteRef r _ -> r
      STNewMTab t _ _ -> t
      STWriteMTab t _ _ _ -> t
      STAtomicAddMTab t _ _ _ -> t
      STFor _ _ body -> maxSTId body
      STWhile _ body -> maxSTId body
      STWhen _ body -> maxSTId body
      STParFor _ _ body -> maxSTId body
      STReduce _ _ _ _ rid -> rid
      STContractUpdate _ _ sA sB sC _ -> maximum [smsTabId sA, smsTabId sB, smsTabId sC]

-- | Dual-number abstract interpretation of a scalar 'RawExpr a'.
jvpExprM ::
  forall a.
  (TensorScalar a, Floating a, Show a) =>
  FwdEnv ->
  RawExpr a ->
  FwdM (RawExpr a, RawExpr a)
jvpExprM env = \case
  e@(ELit {}) -> pure (e, zeroRawExpr)
  e@(EScalarVar _ vid _) ->
    case IM.lookup vid (feScalarTangents env) of
      Just (SomeRawExprAny (dE :: RawExpr b))
        | Just Refl <- eqT @a @b -> pure (e, dE)
      _ -> pure (e, zeroRawExpr)
  e@(EOrd {}) -> pure (e, zeroRawExpr)
  e@(EShapeSize {}) -> pure (e, zeroRawExpr)
  e@(EUnOp _ op x) -> do
    (px, dx) <- jvpExprM env x
    case op of
      UConj -> pure (e, mkUnOp UConj dx)
      _ ->
        let lvl = 1 + max (maxVarInExpr px) (maxVarInExpr dx)
            fp = unExpr (unOpDeriv1Diff op (rawExprToExpr px)) lvl
         in pure (e, mulRawExpr fp dx)
  e@(ERealPart _ (z :: RawExpr (Complex a))) ->
    withDiffScalar @(Complex a) (pure (e, zeroRawExpr)) $ do
      (_, dz) <- jvpExprM env z
      pure (e, mkRealPart dz)
  e@(EImagPart _ (z :: RawExpr (Complex a))) ->
    withDiffScalar @(Complex a) (pure (e, zeroRawExpr)) $ do
      (_, dz) <- jvpExprM env z
      pure (e, mkImagPart dz)
  e@(EMkComplex _ (re :: RawExpr r) im) ->
    withDiffScalar @r (pure (e, zeroRawExpr)) $ do
      (_, dre) <- jvpExprM env re
      (_, dim) <- jvpExprM env im
      pure (e, mkMkComplex dre dim)
  e@(EBinOp _ op x y) -> do
    (px, dx) <- jvpExprM env x
    (py, dy) <- jvpExprM env y
    case op of
      BAdd -> pure (e, addRawExpr dx dy)
      BSub -> pure (e, subRawExpr dx dy)
      BMul -> pure (e, addRawExpr (mulRawExpr dx py) (mulRawExpr px dy))
      _ ->
        let lvl = 1 + maximum [maxVarInExpr px, maxVarInExpr py, maxVarInExpr dx, maxVarInExpr dy]
            (fxE, fyE) = binOpDeriv1Diff op (rawExprToExpr px) (rawExprToExpr py)
            fx = unExpr fxE lvl
            fy = unExpr fyE lvl
         in pure (e, addRawExpr (mulRawExpr fx dx) (mulRawExpr fy dy))
  e@(ECmp {}) -> pure (e, zeroRawExpr)
  e@(ESelect _ c t f) -> do
    (_, dt) <- jvpExprM env t
    (_, df) <- jvpExprM env f
    pure (e, mkSelect c dt df)
  e@(EIf _ c t f) -> do
    (_, dt) <- jvpExprM env t
    (_, df) <- jvpExprM env f
    pure (e, mkIf c dt df)
  e@(ELet _ v (rhs :: RawExpr b) body) ->
    withDiffScalar @b
      ( do
          (_, dbody) <- jvpExprM env body
          pure (e, mkLet v rhs dbody)
      )
      ( do
          (_, drhs) <- jvpExprM env rhs
          dv <- allocFwdVar
          let dvExpr = mkScalarVar @b dv (Text.pack ("dlet_" <> show v))
              env' = env {feScalarTangents = IM.insert v (SomeRawExprAny dvExpr) (feScalarTangents env)}
          (_, dbody) <- jvpExprM env' body
          pure (e, mkLet v rhs (mkLet dv drhs dbody))
      )
  e@(ECast _ (x :: RawExpr b)) ->
    withFloatScalar @b
      (pure (e, zeroRawExpr))
      ( case eqT @a @b of
          Just Refl -> jvpExprM env x
          Nothing -> pure (e, zeroRawExpr)
      )
  e@(EIndex _ node ix) -> do
    (_, dNode) <- jvpNodeM env node
    pure (e, mkIndex dNode ix)
  e@(EReduce _ mon sh v body)
    | msFastKind mon == MonoidFastCustom -> do
        (_, dRed) <- jvpExprM env (desugarCustomReduceExpr mon sh v body)
        pure (e, dRed)
    | otherwise -> do
        (pBody, dBody) <- jvpExprM env body
        let lvl = 1 + maximum [v, maxVarInExpr pBody, maxVarInExpr dBody]
            substV ix ex = substIxVarExpr v ix ex
            fFn ix = rawExprToExpr (substV ix pBody)
            dfFn ix = rawExprToExpr (substV ix dBody)
            dRed = unExpr (jvpReduceIR mon sh fFn dfFn (rawExprToExpr e)) lvl
        pure (e, dRed)
  e@(EScalarPrim _ spec args) ->
    case lookupPrimAttr scalarADRuleKey (spAttrs spec) of
      Just rule ->
        withFloatScalar @a
          (error ("jvpExprM: ScalarPrimSpec " <> Text.unpack (spName spec) <> " not supported on complex scalar"))
          ( do
              (pEs, dEs) <- jvpHExprArgsM env args
              let lvl = 1 + maxVarInExpr e
              pure (e, unExpr (csadJVP rule pEs dEs) lvl)
          )
      Nothing ->
        error ("jvpExprM: ScalarPrimSpec " <> Text.unpack (spName spec) <> " has no ad_scalar_rule in PrimAttrMap")
  EAnnotate _ attrs x -> do
    (px, dx) <- jvpExprM env x
    pure (mkAnnotateExpr attrs px, dx)
  e@(EReadSTRef _ rid) ->
    if feSTOffset env > 0
      then pure (e, mkReadRef (rid + feSTOffset env))
      else pure (e, zeroRawExpr)
  e@(EReadMTab _ tid sh ix) ->
    if feSTOffset env > 0
      then pure (e, mkReadMTab (tid + feSTOffset env) sh ix)
      else pure (e, zeroRawExpr)
  e@(ERunSTScalar _ (STProgram stms resE)) -> do
    let off = 1 + maxSTId stms
        envST = env {feSTOffset = off}
    stms' <- concat <$> mapM (jvpSTStmtM envST) stms
    (_, dResE) <- jvpExprM envST resE
    pure (e, mkRunSTScalar (STProgram stms' dResE))
  e@(EGuardedAffine _ aff ix dv body) -> do
    (_, dBody) <- jvpExprM env body
    pure (e, mkGuardedAffine aff ix dv dBody)

jvpHExprArgsM ::
  forall a ts.
  (TensorScalar a, Floating a, Show a) =>
  FwdEnv ->
  HExprArgs ts ->
  FwdM ([Expr a], [Expr a])
jvpHExprArgsM _ HANil = pure ([], [])
jvpHExprArgsM env (HACons (e :: RawExpr b) rest) = do
  (pR, dR) <- jvpHExprArgsM env rest
  case eqT @a @b of
    Just Refl -> do
      (pe, de) <- jvpExprM env e
      pure (rawExprToExpr pe : pR, rawExprToExpr de : dR)
    Nothing -> pure (pR, dR)

--------------------------------------------------------------------------------
-- 3. Capture-Avoiding Input & Variable Substitution Helpers
--------------------------------------------------------------------------------

substScalarVarsInExpr ::
  forall a.
  (TensorScalar a) =>
  IM.IntMap (RawExpr a) ->
  RawExpr a ->
  RawExpr a
substScalarVarsInExpr m = go
  where
    go :: forall b. RawExpr b -> RawExpr b
    go = \case
      e@(EScalarVar _ vid _) ->
        case eqT @a @b of
          Just Refl -> IM.findWithDefault e vid m
          Nothing -> e
      EUnOp _ op x -> mkUnOp op (go x)
      ERealPart _ x -> mkRealPart (go x)
      EImagPart _ x -> mkImagPart (go x)
      EMkComplex _ re im -> mkMkComplex (go re) (go im)
      EBinOp _ op x y -> mkBinOp op (go x) (go y)
      ECmp _ op x y -> mkCmp op (go x) (go y)
      ESelect _ c t f -> mkSelect (go c) (go t) (go f)
      EIf _ c t f -> mkIf (go c) (go t) (go f)
      ELet _ v rhs body -> mkLet v (go rhs) (if IM.member v m then body else go body)
      ECast _ x -> mkCast (go x)
      EIndex _ n ix -> mkIndex n (goIx ix)
      EReduce _ mon s v body -> mkReduce mon s v (go body)
      EScalarPrim _ spec args -> mkScalarPrim spec (goH args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (go x)
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar (STProgram (map goST stms) (go r))
      EGuardedAffine _ aff ix dv body -> mkGuardedAffine aff (goIx ix) dv (go body)
      other -> other
    goH :: HExprArgs ts -> HExprArgs ts
    goH HANil = HANil
    goH (HACons e rest) = HACons (go e) (goH rest)
    goIx :: IxExpr k -> IxExpr k
    goIx = \case
      RIxPair x y -> RIxPair (goIx x) (goIx y)
      RIxFst p -> case goIx p of
        RIxPair a _ -> a
        p' -> RIxFst p'
      RIxSnd p -> case goIx p of
        RIxPair _ b -> b
        p' -> RIxSnd p'
      RIxInL s x -> RIxInL s (goIx x)
      RIxInR s x -> RIxInR s (goIx x)
      RIxTag p x -> RIxTag p (goIx x)
      RIxUntag x -> case goIx x of
        RIxTag _ a -> a
        x' -> RIxUntag x'
      RIxApplyIso iso x -> RIxApplyIso iso (goIx x)
      RIxApplyPrism pr x -> RIxApplyPrism pr (goIx x)
      RIxFromOrd s e -> RIxFromOrd s (go e)
      other -> other
    goSlice :: forall c. STMTabSlice c -> STMTabSlice c
    goSlice s =
      STMTabSlice (smsTabId s) (go (smsRowOff s)) (go (smsColOff s)) (go (smsRows s)) (go (smsCols s)) (go (smsRowStride s)) (smsOp s)
    goST = \case
      STNewRef r e -> STNewRef r (go e)
      STWriteRef r e -> STWriteRef r (go e)
      STWriteMTab t s ix e -> STWriteMTab t s (goIx ix) (go e)
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s (goIx ix) (go e)
      STFor s v body -> STFor s v (map goST body)
      STWhile c body -> STWhile (go c) (map goST body)
      STWhen c body -> STWhen (go c) (map goST body)
      STParFor s v body -> STParFor s v (map goST body)
      STReduce mon s v body rid -> STReduce mon s v (go body) rid
      STContractUpdate sr mode sA sB sC tri -> STContractUpdate sr mode (goSlice sA) (goSlice sB) (goSlice sC) tri
      other -> other

substIxVarExpr :: forall k a. Int -> IxExpr k -> RawExpr a -> RawExpr a
substIxVarExpr targetVar repl = goE
  where
    goIx :: forall j. IxExpr j -> IxExpr j
    goIx = \case
      v@(RIxVar vid s)
        | vid == targetVar, Just Refl <- eqSIx (ixExprShape repl) s -> repl
        | otherwise -> v
      RIxPair x y -> RIxPair (goIx x) (goIx y)
      RIxFst p -> case goIx p of
        RIxPair a _ -> a
        p' -> RIxFst p'
      RIxSnd p -> case goIx p of
        RIxPair _ b -> b
        p' -> RIxSnd p'
      RIxInL s x -> RIxInL s (goIx x)
      RIxInR s x -> RIxInR s (goIx x)
      RIxTag p x -> RIxTag p (goIx x)
      RIxUntag x -> case goIx x of
        RIxTag _ a -> a
        x' -> RIxUntag x'
      RIxApplyIso iso x -> RIxApplyIso iso (goIx x)
      RIxApplyPrism pr x -> RIxApplyPrism pr (goIx x)
      RIxFromOrd s e -> RIxFromOrd s (goE e)
      other -> other

    goE :: forall b. RawExpr b -> RawExpr b
    goE = \case
      EOrd _ ix -> mkOrd (goIx ix)
      EUnOp _ op x -> mkUnOp op (goE x)
      ERealPart _ x -> mkRealPart (goE x)
      EImagPart _ x -> mkImagPart (goE x)
      EMkComplex _ re im -> mkMkComplex (goE re) (goE im)
      EBinOp _ op x y -> mkBinOp op (goE x) (goE y)
      ECmp _ op x y -> mkCmp op (goE x) (goE y)
      ESelect _ c t f -> mkSelect (goE c) (goE t) (goE f)
      EIf _ c t f -> mkIf (goE c) (goE t) (goE f)
      ELet _ v rhs body -> mkLet v (goE rhs) (goE body)
      ECast _ x -> mkCast (goE x)
      EIndex _ n ix -> mkIndex n (goIx ix)
      EReduce _ mon s v body ->
        if v == targetVar then mkReduce mon s v body else mkReduce mon s v (goE body)
      EScalarPrim _ spec args -> mkScalarPrim spec (goH args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (goE x)
      EReadMTab _ tid s ix -> mkReadMTab tid s (goIx ix)
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar (STProgram (map goST stms) (goE r))
      EGuardedAffine _ aff ix dv body ->
        if dv == targetVar
          then mkGuardedAffine aff (goIx ix) dv body
          else mkGuardedAffine aff (goIx ix) dv (goE body)
      other -> other

    goH :: HExprArgs ts -> HExprArgs ts
    goH HANil = HANil
    goH (HACons e rest) = HACons (goE e) (goH rest)

    goSlice :: forall c. STMTabSlice c -> STMTabSlice c
    goSlice s =
      STMTabSlice (smsTabId s) (goE (smsRowOff s)) (goE (smsColOff s)) (goE (smsRows s)) (goE (smsCols s)) (goE (smsRowStride s)) (smsOp s)
    goST = \case
      STNewRef r e -> STNewRef r (goE e)
      STWriteRef r e -> STWriteRef r (goE e)
      STWriteMTab t s ix e -> STWriteMTab t s (goIx ix) (goE e)
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s (goIx ix) (goE e)
      STFor s v body ->
        if v == targetVar then STFor s v body else STFor s v (map goST body)
      STWhile c body -> STWhile (goE c) (map goST body)
      STWhen c body -> STWhen (goE c) (map goST body)
      STParFor s v body ->
        if v == targetVar then STParFor s v body else STParFor s v (map goST body)
      STReduce m s v body rid ->
        if v == targetVar then STReduce m s v body rid else STReduce m s v (goE body) rid
      STContractUpdate sr mode sA sB sC tri -> STContractUpdate sr mode (goSlice sA) (goSlice sB) (goSlice sC) tri
      other -> other

data SubstNodeBox where
  SubstNodeBox :: (TensorScalar b) => !(SIx k) -> !(RawNode k b) -> SubstNodeBox

-- | Replace every occurrence of @NInput nm@ inside a 'RawNode' DAG with a
-- concrete 'RawNode', memoized by Merkle 'Digest' so shared DAGs are rewritten
-- in strict @O(|V| + |E|)@ time.
substInputNode ::
  forall a j.
  (TensorScalar a) =>
  Map.Map Text.Text (RawNodeDyn a) ->
  RawNode j a ->
  RawNode j a
substInputNode repls =
  substInputNodeHetero (Map.map (\(RawNodeDyn sh n) -> SomeRawNodeAny sh n) repls)

-- | Replace every occurrence of @NInput nm@ inside a 'RawNode' DAG with a
-- concrete 'RawNode' (supporting heterogeneous scalar types), memoized by
-- Merkle 'Digest' so shared DAGs are rewritten in strict @O(|V| + |E|)@ time!
substInputNodeHetero ::
  forall a j.
  (TensorScalar a) =>
  Map.Map Text.Text SomeRawNodeAny ->
  RawNode j a ->
  RawNode j a
substInputNodeHetero repls rootNode
  | Map.null repls = rootNode
  | otherwise = rewriteNodesHetero matchInput rootNode
  where
    matchInput :: forall k b. (TensorScalar b) => RawNode k b -> Maybe (RawNode k b)
    matchInput (NInput _ nm sh) =
      case Map.lookup nm repls of
        Just (SomeRawNodeAny sh' (replN :: RawNode k' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh sh' -> Just replN
        _ -> Nothing
    matchInput _ = Nothing

-- | Replace any subnode whose Merkle 'Digest' appears in @repls@ with the
-- corresponding replacement node (stopping recursion at matched nodes),
-- memoized in @O(|V| + |E|)@ time.
replaceNodesByDigest ::
  forall a j.
  (TensorScalar a) =>
  Map.Map Digest SomeRawNodeAny ->
  RawNode j a ->
  RawNode j a
replaceNodesByDigest repls rootNode
  | Map.null repls = rootNode
  | otherwise = rewriteNodesHetero matchDigest rootNode
  where
    matchDigest :: forall k b. (TensorScalar b) => RawNode k b -> Maybe (RawNode k b)
    matchDigest node =
      case Map.lookup (rawNodeDigest node) repls of
        Just (SomeRawNodeAny sh' (replN :: RawNode k' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx (rawNodeShape node) sh' -> Just replN
        _ -> Nothing

data SubstExprBox where
  SubstExprBox :: (TensorScalar b) => !(RawExpr b) -> SubstExprBox

withSubstExprScalar :: RawExpr b -> ((TensorScalar b) => r) -> r
withSubstExprScalar expr k = case expr of
  ELit {} -> k
  EScalarVar {} -> k
  EOrd {} -> k
  EShapeSize {} -> k
  EUnOp {} -> k
  EBinOp {} -> k
  ECmp {} -> k
  ESelect {} -> k
  EIf {} -> k
  ELet {} -> k
  ECast {} -> k
  ERealPart {} -> k
  EImagPart {} -> k
  EMkComplex {} -> k
  EIndex {} -> k
  EReduce {} -> k
  EScalarPrim {} -> k
  EAnnotate {} -> k
  EReadSTRef {} -> k
  EReadMTab {} -> k
  ERunSTScalar {} -> k
  EGuardedAffine {} -> k

type SubstRewriteState = (Map.Map Digest SubstNodeBox, Map.Map Digest SubstExprBox)

rewriteNodesHetero ::
  forall a j.
  (TensorScalar a) =>
  (forall k b. (TensorScalar b) => RawNode k b -> Maybe (RawNode k b)) ->
  RawNode j a ->
  RawNode j a
rewriteNodesHetero matchRepl rootNode = evalState (goN rootNode) (Map.empty, Map.empty)
  where
    goN :: forall k b. (TensorScalar b) => RawNode k b -> State SubstRewriteState (RawNode k b)
    goN node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mCached <- gets (Map.lookup dig . fst)
      case mCached of
        Just (SubstNodeBox sh' (n' :: RawNode k' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- case matchRepl node of
            Just replN -> pure replN
            Nothing -> computeN node
          modify' (\(nm, em) -> (Map.insert dig (SubstNodeBox sh0 res) nm, em))
          pure res

    computeN :: forall k b. (TensorScalar b) => RawNode k b -> State SubstRewriteState (RawNode k b)
    computeN = \case
      n@(NInput {}) -> pure n
      NFor _ s v body -> mkFor s v <$> goE body
      NReindex _ m inner -> mkReindex m <$> goN inner
      NScatter _ cm si sj v ix e -> mkScatter cm si sj v <$> goIx ix <*> goE e
      NRunAccum _ cm s (AccumProgram stms) -> mkRunAccum cm s . AccumProgram <$> mapM goAcc stms
      NRunST _ s (STProgram stms r) -> mkRunST s . (`STProgram` r) <$> mapM goST stms
      NRunSTOut _ call idx -> (\stms' -> mkRunSTOut (mkSTMultiCall stms' (smcOuts call)) idx) <$> mapM goST (smcStmts call)
      NScan _ s initE xs cv xv stepE -> (\ie xn se -> mkScan s ie xn cv xv se) <$> goE initE <*> goN xs <*> goE stepE
      NAssocScan _ m s xs -> mkAssocScan m s <$> goN xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand n ls) -> (`ContractOperand` ls) <$> goN n) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ call idx -> do
        args' <- goHNodes (kcArgs call)
        pure (mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps <$> goHNodes ctxs <*> pure st <*> pure diag <*> goN initN <*> goN stepBody
      NAnnotate _ attrs inner -> do
        inner' <- goN inner
        attrs1 <- case lookupPrimAttr affineScanAttrKey attrs of
          Nothing -> pure attrs
          Just (AffineScanAttr shA asN bsN) -> do
            asN' <- goN asN
            bsN' <- goN bsN
            pure (insertPrimAttr affineScanAttrKey (AffineScanAttr shA asN' bsN') attrs)
        case lookupPrimAttr customNodeADKey attrs1 of
          Nothing -> pure (mkAnnotateNode attrs1 inner')
          Just (CustomNodeADAttr call outIdx) -> do
            ins' <- mapM (\(SomeRawNodeAny _ n) -> (\n' -> SomeRawNodeAny (rawNodeShape n') n') <$> goN n) (cnacInputs call)
            outs' <-
              mapM
                ( \(k, SomeRawNodeAny _ n) ->
                    if k == outIdx
                      then pure (SomeRawNodeAny (rawNodeShape inner') inner')
                      else (\n' -> SomeRawNodeAny (rawNodeShape n') n') <$> goN n
                )
                (zip [0 :: Int ..] (cnacOutputs call))
            let newId = computeCustomADCallId (cnacName call) ins' (length outs')
                call' = call {cnacId = newId, cnacInputs = ins', cnacOutputs = outs'}
                attrs' = mkCustomNodeADAttrs call' outIdx attrs1
            pure (mkAnnotateNode attrs' inner')

    goHNodes :: HNodeArgs specs -> State SubstRewriteState (HNodeArgs specs)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goN n <*> goHNodes rest

    goE :: forall b. RawExpr b -> State SubstRewriteState (RawExpr b)
    goE expr = withSubstExprScalar expr $ do
      let dig = rawExprDigest expr
      mCached <- gets (Map.lookup dig . snd)
      case mCached of
        Just (SubstExprBox (e' :: RawExpr b'))
          | Just Refl <- eqT @b @b' -> pure e'
        _ -> do
          res <- case expr of
            EOrd _ ix -> mkOrd <$> goIx ix
            EUnOp _ op x -> mkUnOp op <$> goE x
            ERealPart _ x -> mkRealPart <$> goE x
            EImagPart _ x -> mkImagPart <$> goE x
            EMkComplex _ re im -> mkMkComplex <$> goE re <*> goE im
            EBinOp _ op x y -> mkBinOp op <$> goE x <*> goE y
            ECmp _ op x y -> mkCmp op <$> goE x <*> goE y
            ESelect _ c t f -> mkSelect <$> goE c <*> goE t <*> goE f
            EIf _ c t f -> mkIf <$> goE c <*> goE t <*> goE f
            ELet _ v rhs body -> mkLet v <$> goE rhs <*> goE body
            ECast _ x -> mkCast <$> goE x
            EIndex _ n ix -> mkIndex <$> goN n <*> goIx ix
            EReduce _ mon s v body -> mkReduce mon s v <$> goE body
            EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs args
            EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> goE x
            EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIx ix
            ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar <$> (STProgram <$> mapM goST stms <*> goE r)
            EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> goIx ix <*> goE body
            other -> pure other
          modify' (\(nm, em) -> (nm, Map.insert dig (SubstExprBox res) em))
          pure res

    goHExprs :: HExprArgs ts -> State SubstRewriteState (HExprArgs ts)
    goHExprs HANil = pure HANil
    goHExprs (HACons e rest) = HACons <$> goE e <*> goHExprs rest

    goIx :: IxExpr k -> State SubstRewriteState (IxExpr k)
    goIx = \case
      RIxPair x y -> RIxPair <$> goIx x <*> goIx y
      RIxFst p -> RIxFst <$> goIx p
      RIxSnd p -> RIxSnd <$> goIx p
      RIxInL s x -> RIxInL s <$> goIx x
      RIxInR s x -> RIxInR s <$> goIx x
      RIxTag p x -> RIxTag p <$> goIx x
      RIxUntag x -> RIxUntag <$> goIx x
      RIxApplyIso iso x -> RIxApplyIso iso <$> goIx x
      RIxApplyPrism pr x -> RIxApplyPrism pr <$> goIx x
      RIxFromOrd s e -> RIxFromOrd s <$> goE e
      other -> pure other

    goAcc :: AccumStmt k b -> State SubstRewriteState (AccumStmt k b)
    goAcc = \case
      AccumWrite ix e -> AccumWrite <$> goIx ix <*> goE e
      AccumParFor s v body -> AccumParFor s v <$> mapM goAcc body
      AccumWhen c body -> AccumWhen <$> goE c <*> mapM goAcc body

    goSlice :: STMTabSlice b -> State SubstRewriteState (STMTabSlice b)
    goSlice s =
      STMTabSlice (smsTabId s)
        <$> goE (smsRowOff s)
        <*> goE (smsColOff s)
        <*> goE (smsRows s)
        <*> goE (smsCols s)
        <*> goE (smsRowStride s)
        <*> pure (smsOp s)

    goST :: STStmt -> State SubstRewriteState STStmt
    goST = \case
      STNewRef r e -> STNewRef r <$> goE e
      STWriteRef r e -> STWriteRef r <$> goE e
      STNewMTab t s n -> STNewMTab t s <$> goN n
      STWriteMTab t s ix e -> STWriteMTab t s <$> goIx ix <*> goE e
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> goIx ix <*> goE e
      STFor s v body -> STFor s v <$> mapM goST body
      STWhile c body -> STWhile <$> goE c <*> mapM goST body
      STWhen c body -> STWhen <$> goE c <*> mapM goST body
      STParFor s v body -> STParFor s v <$> mapM goST body
      STReduce m s v body rid -> STReduce m s v <$> goE body <*> pure rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> goSlice sA <*> goSlice sB <*> goSlice sC <*> pure tri

substInputExpr ::
  forall a.
  (TensorScalar a) =>
  Map.Map Text.Text (RawNodeDyn a) ->
  RawExpr a ->
  RawExpr a
substInputExpr repls expr =
  case substInputNode repls (mkFor SIxUnit 0 expr) of
    NFor _ _ _ body -> body
    other -> mkIndex other (RIxConst 0 SIxUnit)

--------------------------------------------------------------------------------
-- 4. Pure High-Level Surface Forward-Mode AD API
--------------------------------------------------------------------------------

freshADInputName :: Text.Text -> [Text.Text] -> Text.Text
freshADInputName prefix used = go (0 :: Int)
  where
    go k =
      let cand = prefix <> "_" <> Text.pack (show k)
       in if cand `elem` used then go (k + 1) else cand

collectInputNamesNode :: RawNode i a -> [Text.Text]
collectInputNamesNode root =
  Set.toList (snd (execState (goN root) (Set.empty, Set.empty)))
  where
    goN :: forall k b. RawNode k b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goN node = do
      let dig = rawNodeDigest node
      seen <- gets (Set.member dig . fst)
      if seen
        then pure ()
        else do
          modify' (\(s, nms) -> (Set.insert dig s, nms))
          case node of
            NInput _ nm _ -> modify' (\(s, nms) -> (s, Set.insert nm nms))
            NFor _ _ _ body -> goE body
            NReindex _ _ inner -> goN inner
            NScatter _ _ _ _ _ ix e -> goIx ix >> goE e
            NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
            NRunST _ _ (STProgram stms _) -> mapM_ goST stms
            NRunSTOut _ call _ -> mapM_ goST (smcStmts call)
            NScan _ _ initE xs _ _ stepE -> goE initE >> goN xs >> goE stepE
            NAssocScan _ _ _ xs -> goN xs
            NContract _ _ spec -> mapM_ (\(ContractOperand n _) -> goN n) (csOperands spec)
            NKernelPrim _ call _ -> goHNodes (kcArgs call)
            NIterate _ _ ctxs _ _ initN stepBody -> goHNodes ctxs >> goN initN >> goN stepBody
            NAnnotate _ attrs inner -> do
              goN inner
              case lookupPrimAttr affineScanAttrKey attrs of
                Just (AffineScanAttr _ asN bsN) -> goN asN >> goN bsN
                Nothing -> pure ()
              case lookupPrimAttr customNodeADKey attrs of
                Just (CustomNodeADAttr call _) ->
                  mapM_ (\(SomeRawNodeAny _ n) -> goN n) (cnacInputs call)
                Nothing -> pure ()

    goHNodes :: HNodeArgs specs -> State (Set.Set Digest, Set.Set Text.Text) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = goN n >> goHNodes rest

    goAcc :: AccumStmt k b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goAcc (AccumWrite ix e) = goIx ix >> goE e
    goAcc (AccumParFor _ _ b) = mapM_ goAcc b
    goAcc (AccumWhen c b) = goE c >> mapM_ goAcc b

    goSlice :: STMTabSlice b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goSlice s =
      goE (smsRowOff s) >> goE (smsColOff s) >> goE (smsRows s) >> goE (smsCols s) >> goE (smsRowStride s)

    goST :: STStmt -> State (Set.Set Digest, Set.Set Text.Text) ()
    goST (STNewRef _ e) = goE e
    goST (STWriteRef _ e) = goE e
    goST (STNewMTab _ _ n) = goN n
    goST (STWriteMTab _ _ ix e) = goIx ix >> goE e
    goST (STAtomicAddMTab _ _ ix e) = goIx ix >> goE e
    goST (STFor _ _ b) = mapM_ goST b
    goST (STWhile c b) = goE c >> mapM_ goST b
    goST (STWhen c b) = goE c >> mapM_ goST b
    goST (STParFor _ _ b) = mapM_ goST b
    goST (STReduce _ _ _ b _) = goE b
    goST (STContractUpdate _ _ sA sB sC _) = goSlice sA >> goSlice sB >> goSlice sC

    goE :: RawExpr b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goE expr = do
      let dig = rawExprDigest expr
      seen <- gets (Set.member dig . fst)
      if seen
        then pure ()
        else do
          modify' (\(s, nms) -> (Set.insert dig s, nms))
          case expr of
            EOrd _ ix -> goIx ix
            EUnOp _ _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ re im -> goE re >> goE im
            EBinOp _ _ x y -> goE x >> goE y
            ECmp _ _ x y -> goE x >> goE y
            ESelect _ c t f -> goE c >> goE t >> goE f
            EIf _ c t f -> goE c >> goE t >> goE f
            ELet _ _ rhs body -> goE rhs >> goE body
            ECast _ x -> goE x
            EIndex _ n ix -> goN n >> goIx ix
            EReduce _ _ _ _ body -> goE body
            EScalarPrim _ _ args -> goHExprs args
            EAnnotate _ _ x -> goE x
            EReadMTab _ _ _ ix -> goIx ix
            ERunSTScalar _ (STProgram stms r) -> mapM_ goST stms >> goE r
            EGuardedAffine _ _ ix _ body -> goIx ix >> goE body
            _ -> pure ()

    goHExprs :: HExprArgs ts -> State (Set.Set Digest, Set.Set Text.Text) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goE e >> goHExprs rest

    goIx :: IxExpr k -> State (Set.Set Digest, Set.Set Text.Text) ()
    goIx = \case
      RIxPair x y -> goIx x >> goIx y
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ x -> goIx x
      RIxInR _ x -> goIx x
      RIxTag _ x -> goIx x
      RIxUntag x -> goIx x
      RIxApplyIso _ x -> goIx x
      RIxApplyPrism _ x -> goIx x
      RIxFromOrd _ e -> goE e
      _ -> pure ()

-- | Collect all symbolic input names appearing anywhere inside an 'ADArg'.
adCollectInputNames :: (ADArg x) => x -> [Text.Text]
adCollectInputNames =
  concatMap (\(SomeRawNodeAny _ n) -> collectInputNamesNode n) . adToNodes

-- | Substitute symbolic inputs across every leaf of an 'ADArg'.
adSubstInputs ::
  (ADArg x) =>
  Map.Map Text.Text SomeRawNodeAny ->
  x ->
  x
adSubstInputs replMap =
  adMapTabs (\t -> rawNodeToTab (substInputNodeHetero replMap (buildNode (materialize t))))

-- | Jacobian-vector product @(f(x), J_f(x) * dx)@ for any pure Tensor DSL
-- function @f :: x -> y@ over structured 'ADArg's ('Tab', 'Expr',
-- 'FTraversable' HKD records @t ADVal@, tuples, 'V2'\/'V3'\/'V4', lists,
-- 'Maybe'). Composes arbitrarily with 'jvp', 'vjp', 'grad',
-- 'forwardLaplacian', and 'ihvp'!
jvp ::
  forall x y.
  (ADArg x, ADArg y) =>
  (x -> y) ->
  x ->
  x ->
  (y, y)
jvp f x dx =
  let dxBoxes = adToNodes dx
      used = adCollectInputNames x <> adCollectInputNames dx
      (symX, namedX) = adMkSymbolic "__ad_fwd" used x
      inNms = map fst namedX
      tangPairs = zipWithChecked "jvp: input and tangent structures differ" inNms dxBoxes
      tangMap = Map.fromList tangPairs
      replMap = Map.fromList namedX
      ySym = f symX
      yBoxes = adToNodes ySym
      outPairs = jvpMultiNodeHetero tangMap yBoxes
      pBoxes = map (\(SomeRawNodeAny sh pN, _) -> SomeRawNodeAny sh (substInputNodeHetero replMap pN)) outPairs
      dBoxes = map (\(_, SomeRawNodeAny sh dN) -> SomeRawNodeAny sh (substInputNodeHetero replMap dN)) outPairs
   in ( adRebuildFromNodes "jvp(primal)" pBoxes ySym,
        adRebuildFromNodes "jvp(tangent)" dBoxes ySym
      )

-- | Direct 'FTraversable'-constrained alias for 'jvp' on HKD records.
jvpF ::
  forall t u.
  (FTraversable t, FTraversable u) =>
  (t ADVal -> u ADVal) ->
  t ADVal ->
  t ADVal ->
  (u ADVal, u ADVal)
jvpF = jvp

-- | Scalar-output JVP @(f(x), nabla f(x) . dx)@ over any structured 'ADArg'.
jvpScalar ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  (x -> Expr a) ->
  x ->
  x ->
  (Expr a, Expr a)
jvpScalar = jvp

-- | Direct 'FTraversable'-constrained scalar-output JVP on HKD records.
jvpScalarF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  t ADVal ->
  (Expr a, Expr a)
jvpScalarF = jvp

-- | Scalar-to-scalar JVP @(f(x), f'(x) * dx)@.
jvpScalar1 ::
  forall a.
  (TensorScalar a, Floating a, Show a) =>
  (Expr a -> Expr a) ->
  Expr a ->
  Expr a ->
  (Expr a, Expr a)
jvpScalar1 = jvp

-- | Two-argument tensor JVP @(f(x, y), J_x f * dx + J_y f * dy)@.
jvp2 ::
  forall i j k a.
  (IxSet i, IxSet j, IxSet k, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a) -> Tab k (Expr a)) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  (Tab k (Expr a), Tab k (Expr a))
jvp2 f = jvp (\(a, b) -> f a b)

-- | Two-argument scalar-output JVP.
jvp2Scalar ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a) -> Expr a) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  (Expr a, Expr a)
jvp2Scalar f = jvp (\(a, b) -> f a b)

-- | Directional derivative @J_f(x) * v@ (discarding the primal value) over any
-- structured 'ADArg'.
directionalDeriv ::
  forall x y.
  (ADArg x, ADArg y) =>
  (x -> y) ->
  x ->
  x ->
  y
directionalDeriv f x v = snd (jvp f x v)

-- | Direct 'FTraversable'-constrained directional derivative on HKD records.
directionalDerivF ::
  forall t u.
  (FTraversable t, FTraversable u) =>
  (t ADVal -> u ADVal) ->
  t ADVal ->
  t ADVal ->
  u ADVal
directionalDerivF = directionalDeriv

-- | Full forward-mode Jacobian @J[j, i] = d(f(x)[j]) / d(x[i])@ computed by
-- sweeping basis vectors over input index @i@ (works for static and dynamic
-- index sets with zero Haskell unrolling!).
jacobianFwd ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  Tab (IxProd j i) (Expr a)
jacobianFwd f x =
  case sixStaticSize (six @i) of
    Just n ->
      let xNode = buildNode (materialize x)
          used = collectInputNamesNode xNode
          nmX = freshADInputName "__ad_jfw_x" used
          nmV = freshADInputName "__ad_jfw_v" (nmX : used)
          rawOut = buildNode (materialize (f (inputTab @i @a nmX)))
          (_, d0) = jvpNode (Map.singleton nmX (RawNodeDyn (six @i) (buildNode (materialize (inputTab @i @a nmV))))) rawOut
          dOutSym = substInputNode (Map.singleton nmX (RawNodeDyn (six @i) xNode)) d0
          oneHot c =
            mkFor (six @i) 0 (mkSelect (mkCmp CEq (mkOrd (RIxVar 0 (six @i))) (mkLit (fromIntegral c :: Int64))) (mkLit 1) (mkLit 0))
          cols =
            [ rawNodeToTab (substInputNode (Map.singleton nmV (RawNodeDyn (six @i) (oneHot c))) dOutSym)
              | c <- [0 .. n - 1]
            ]
       in forIx @(IxProd j i) $ \(IxPair jIx iIx) ->
            let iOrd = ixOrd iIx
             in foldr
                  (\(c, colTab) acc -> select (iOrd .== lit (fromIntegral c :: Int64)) (colTab ! jIx) acc)
                  0
                  (zip [0 :: Int ..] cols)
    Nothing ->
      forIx @(IxProd j i) $ \(IxPair jIx iIx) ->
        let basis = forIx @i (\k -> select (ixOrd k .== ixOrd iIx) 1 0)
         in snd (jvp f x basis) ! jIx

-- | Structured forward-mode block Jacobian @u (JacRow t)@ for any pure HKD
-- function @f :: t ADVal -> u ADVal@ (analogous to Haskell @ad@'s @g (f a)@).
jacobianFwdF ::
  forall t u.
  (FTraversable t, FTraversable u) =>
  (t ADVal -> u ADVal) ->
  t ADVal ->
  u (JacRow t)
jacobianFwdF f x =
  let used0 = adCollectInputNames x
      (symX, namedX) = adMkSymbolic "__ad_jfwf_x" used0 x
      inNms = map fst namedX
      replMap = Map.fromList namedX
      used1 = inNms <> used0
      ySym = f symX
   in ffmap (buildRow used1 inNms replMap) ySym
  where
    buildRow ::
      [Text.Text] ->
      [Text.Text] ->
      Map.Map Text.Text SomeRawNodeAny ->
      ADVal a ->
      JacRow t a
    buildRow used1 inNms replMap (ADTab (yTab :: Tab j (Expr b))) =
      let yNode = buildNode (materialize yTab)
       in JacRowTab (evalState (ftraverse (buildBlock used1 replMap yNode) x) inNms)
    buildRow used1 inNms replMap (ADExpr (yExpr :: Expr b)) =
      let yNode = buildNode (materialize (forIx @IxUnit (const yExpr)))
       in JacRowExpr (evalState (ftraverse (buildScalarRowElem used1 replMap yNode) x) inNms)

    diffLeafBlock ::
      forall i j s b.
      (IxSet i, IxSet j, TensorScalar s, Floating s, Show s, TensorScalar b, Floating b, Show b) =>
      [Text.Text] ->
      Map.Map Text.Text SomeRawNodeAny ->
      Text.Text ->
      RawNode j b ->
      Tab (IxProd j i) (Expr b)
    diffLeafBlock used1 replMap nmI yNode =
      let shI = six @i
          nmV = freshADInputName "__ad_jfwf_v" used1
          vNode = buildNode (materialize (inputTab @i @s nmV))
          (_, d0) = jvpNodeHetero (Map.singleton nmI (SomeRawNodeAny shI vNode)) yNode
          dOutSym = substInputNodeHetero replMap d0
       in case sixStaticSize shI of
            Just n ->
              let oneHot c =
                    mkFor shI 0 (mkSelect (mkCmp CEq (mkOrd (RIxVar 0 shI)) (mkLit (fromIntegral c :: Int64))) (mkLit 1) (mkLit 0)) :: RawNode i s
                  cols =
                    [ rawNodeToTab (substInputNodeHetero (Map.singleton nmV (SomeRawNodeAny shI (oneHot c))) dOutSym)
                      | c <- [0 .. n - 1]
                    ]
               in forIx @(IxProd j i) $ \(IxPair jIx iIx) ->
                    let iOrd = ixOrd iIx
                     in foldr
                          (\(c, colTab) acc -> select (iOrd .== lit (fromIntegral c :: Int64)) (colTab ! jIx) acc)
                          0
                          (zip [0 :: Int ..] cols)
            Nothing ->
              forIx @(IxProd j i) $ \(IxPair jIx iIx) ->
                let basis = buildNode (materialize (forIx @i (\k -> select (ixOrd k .== ixOrd iIx) (1 :: Expr s) 0)))
                    col = rawNodeToTab (substInputNodeHetero (Map.singleton nmV (SomeRawNodeAny shI basis)) dOutSym)
                 in col ! jIx

    buildBlock ::
      forall j b a.
      (IxSet j, TensorScalar b, Floating b, Show b) =>
      [Text.Text] ->
      Map.Map Text.Text SomeRawNodeAny ->
      RawNode j b ->
      ADVal a ->
      State [Text.Text] (JacBlock j b a)
    buildBlock used1 replMap yNode leaf = do
      nms <- get
      let (nmI, rest) = case nms of
            (h : tl) -> (h, tl)
            [] -> error "jacobianFwdF: internal input name underflow"
      put rest
      case leaf of
        ADTab (_ :: Tab i (Expr s)) ->
          pure (JacBlockTab (diffLeafBlock @i @j @s @b used1 replMap nmI yNode))
        ADExpr (_ :: Expr s) ->
          let oneNode = mkFor SIxUnit 0 (mkLit (1 :: s))
              (_, d0) = jvpNodeHetero (Map.singleton nmI (SomeRawNodeAny SIxUnit oneNode)) yNode
              dOut = rawNodeToTab (substInputNodeHetero replMap d0)
           in pure (JacBlockExpr dOut)

    buildScalarRowElem ::
      forall b a.
      (TensorScalar b, Floating b, Show b) =>
      [Text.Text] ->
      Map.Map Text.Text SomeRawNodeAny ->
      RawNode IxUnit b ->
      ADVal a ->
      State [Text.Text] (ADVal a)
    buildScalarRowElem used1 replMap yNode leaf = do
      nms <- get
      let (nmI, rest) = case nms of
            (h : tl) -> (h, tl)
            [] -> error "jacobianFwdF: internal input name underflow"
      put rest
      case leaf of
        ADTab (_ :: Tab i (Expr s)) ->
          case eqT @s @b of
            Just Refl ->
              let blk = diffLeafBlock @i @IxUnit @s @b used1 replMap nmI yNode
               in pure (ADTab (forIx @i (\ix -> blk ! IxPair IxUnit ix)))
            Nothing ->
              pure (ADTab (rawNodeToTab (zeroRawNode (six @i))))
        ADExpr (_ :: Expr s) ->
          case eqT @s @b of
            Just Refl ->
              let oneNode = mkFor SIxUnit 0 (mkLit (1 :: s))
                  (_, d0) = jvpNodeHetero (Map.singleton nmI (SomeRawNodeAny SIxUnit oneNode)) yNode
                  dOut = rawNodeToTab (substInputNodeHetero replMap d0)
               in pure (ADExpr (dOut ! IxUnit))
            Nothing ->
              pure (ADExpr 0)
