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
    adSubstInputsT,
    substInputNode,
    substInputNodeHetero,
    substInputNodeHeteroOpen,
    substInputTNodeHetero,
    substInputNodeOpen,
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
    SomeTNodeAny (..),
    adMapTabs,
    adMkSymbolic,
    adMkSymbolicT,
    adRebuildFromTNodes,
    adToNodes,
    adToTNodes,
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
    bindIxExprInScope,
    collectLocalSTNames,
    computeCustomADCallId,
    customNodeADKey,
    enterSTScope,
    kernelADRuleKey,
    mkCustomNodeADAttrs,
    mulRawExpr,
    normalizeCustomADNodeWith,
    rawExprInScope,
    rawIxInScope,
    rawNodeInScope,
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
import Janus.Tensor.Compile.CSE (cseRawNodeStopAt)
import Janus.Tensor.Compile.DagWalk (maxBinderIdNode)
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
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder (..),
    NameMap,
    S (..),
    Scope,
    VarRole (..),
    binderExt,
    dExtTrans,
    emptyScope,
    extendScope,
    nameId,
    nameOf,
    nmEmpty,
    nmInsert,
    nmLookup,
    nmMap,
    nmNull,
    nmSink,
    nmToList,
    sinkName,
    unsafeAdvanceScope,
    unsafeFreshBinderIn,
    withDistinctExt,
    withFresh,
    withFresh2,
    withOpenedScope,
    withRefreshed,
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
    KernelCall (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    STUpdateMode (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    TNode (..),
    Tab (..),
    affineScanAttrKey,
    buildNode,
    evalIxExpr,
    fromNode,
    leviCivitaDimAttrKey,
    mapExpr2,
    materialize,
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkContract,
    mkExprOpen,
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
    mkMkComplex,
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
    sinkClosedExpr,
    sinkClosedNode,
    sinkExpr,
    sinkNode,
    sinkSTStmt,
    stOutSpecsNames,
    tryCloseNode,
    unExpr,
  )
import Janus.Tensor.Index (IxKind (..), IxSet (..), SIx (..), eqSIx, sixStaticSize)
import Janus.Tensor.Subst
  ( Sub,
    addSubstSc,
    emptyVoidSub,
    extendSubBinderIx,
    extendSubBinderSc,
    extendSubSubstSc,
    idSub,
    refreshNodeInScope,
    sinkSub,
    substDualSc,
    substExpr,
    substSingleIx,
  )
import Janus.Tensor.Types (insertPrimAttr, lookupPrimAttr)
import Unsafe.Coerce (unsafeCoerce)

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
  SomeDualNodeAny :: (TensorScalar b) => !(SIx i) -> !(RawNode VoidS i b) -> !(RawNode VoidS i b) -> SomeDualNodeAny

data SomeScopedExpr (n :: S) where
  SomeScopedExpr :: (TensorScalar b) => !(RawExpr n b) -> SomeScopedExpr n

data FwdEnv (n :: S) = FwdEnv
  { feInputTangents :: !(Map.Map Text.Text SomeRawNodeAny),
    feScalarTangents :: !(NameMap ScR n (SomeScopedExpr n)),
    -- | Companion tangent names for local STRef and MTab allocations
    feRefTangents :: !(NameMap RefR n (Name RefR n)),
    feMTabTangents :: !(NameMap MTabR n (Name MTabR n))
  }

sinkFwdEnv :: (DExt n l) => FwdEnv n -> FwdEnv l
sinkFwdEnv env =
  FwdEnv
    { feInputTangents = feInputTangents env,
      feScalarTangents = nmMap (\(SomeScopedExpr e) -> SomeScopedExpr (sinkExpr e)) (nmSink (feScalarTangents env)),
      feRefTangents = nmMap sinkName (nmSink (feRefTangents env)),
      feMTabTangents = nmMap sinkName (nmSink (feMTabTangents env))
    }

data FwdState = FwdState
  { fsDualNodes :: !(Map.Map Digest SomeDualNodeAny),
    fsKernelJVP :: !(Map.Map Digest [SomeRawNodeAny]),
    fsCustomJVP :: !(Map.Map Digest [SomeRawNodeAny])
  }

type FwdM = State FwdState

-- | Differentiate a closed 'RawNode VoidS' DAG in dual-number semantics with
-- heterogeneous input tangent types, memoizing by Merkle 'Digest' so shared
-- subgraphs (including multi-output 'NKernelPrim' calls and mixed real\/complex
-- subgraphs) are differentiated exactly once.
jvpNodeHetero ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  Map.Map Text.Text SomeRawNodeAny ->
  RawNode VoidS i a ->
  (RawNode VoidS i a, RawNode VoidS i a)
jvpNodeHetero tangAny root0 =
  let isAtomicJVP call = case cnacJVP call of Just _ -> True; Nothing -> False
      stopAtJVP attrs = case lookupPrimAttr customNodeADKey attrs of
        Just (CustomNodeADAttr call _) -> isAtomicJVP call
        Nothing -> False
      stopAtAnyCustom attrs = case lookupPrimAttr customNodeADKey attrs of
        Just _ -> True
        Nothing -> False
      cseForJVP :: (TensorScalar b) => RawNode VoidS k b -> RawNode VoidS k b
      cseForJVP = cseRawNodeStopAt stopAtJVP
      root = normalizeCustomADNodeWith isAtomicJVP cseForJVP (cseForJVP root0)
      initSt =
        FwdState
          { fsDualNodes = Map.empty,
            fsKernelJVP = Map.empty,
            fsCustomJVP = Map.empty
          }
      (pOut, dOut) = evalState (jvpClosedNodeM tangAny root) initSt
   in (pOut, cseRawNodeStopAt stopAtAnyCustom dOut)

-- | Differentiate multiple closed 'RawNode VoidS' outputs in a single shared
-- dual-number pass (sharing 'fsDualNodes', 'fsKernelJVP', and 'fsCustomJVP'
-- caches across all outputs so common subgraphs are differentiated once).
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
      cseForJVP :: (TensorScalar b) => RawNode VoidS k b -> RawNode VoidS k b
      cseForJVP = cseRawNodeStopAt stopAtJVP
      roots =
        map
          (\(SomeRawNodeAny sh n) -> SomeRawNodeAny sh (normalizeCustomADNodeWith isAtomicJVP cseForJVP (cseForJVP n)))
          roots0
      initSt =
        FwdState
          { fsDualNodes = Map.empty,
            fsKernelJVP = Map.empty,
            fsCustomJVP = Map.empty
          }
      goRoot (SomeRawNodeAny sh n) = do
        (pOut, dOut) <- jvpClosedNodeM tangAny n
        pure (SomeRawNodeAny sh pOut, SomeRawNodeAny sh (cseRawNodeStopAt stopAtAnyCustom dOut))
   in evalState (mapM goRoot roots) initSt

-- | Differentiate a closed 'RawNode VoidS' DAG in dual-number semantics,
-- memoizing by Merkle 'Digest' so shared subgraphs (including multi-output
-- 'NKernelPrim' calls and mixed real\/complex subgraphs) are differentiated
-- exactly once.
jvpNode ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  Map.Map Text.Text (RawNodeDyn a) ->
  RawNode VoidS i a ->
  (RawNode VoidS i a, RawNode VoidS i a)
jvpNode tangents =
  jvpNodeHetero (Map.map (\(RawNodeDyn sh n) -> SomeRawNodeAny sh n) tangents)

jvpClosedNodeM ::
  forall i a.
  (TensorScalar a) =>
  Map.Map Text.Text SomeRawNodeAny ->
  RawNode VoidS i a ->
  FwdM (RawNode VoidS i a, RawNode VoidS i a)
jvpClosedNodeM tangAny node = do
  let dig = rawNodeDigest node
      sh = rawNodeShape node
  mCached <- gets (Map.lookup dig . fsDualNodes)
  case mCached of
    Just (SomeDualNodeAny sh' (pN :: RawNode VoidS i' b') dN)
      | Just Refl <- eqT @a @b', Just Refl <- eqSIx sh sh' -> pure (pN, dN)
    _ -> do
      let closedEnv = FwdEnv tangAny nmEmpty nmEmpty nmEmpty
          scInit = unsafeAdvanceScope emptyScope (1 + maxBinderIdNode node)
      (pN, dN) <-
        withDiffScalar @a
          (pure (node, zeroRawNode sh))
          (computeFwdNode scInit closedEnv node)
      modify' (\st -> st {fsDualNodes = Map.insert dig (SomeDualNodeAny sh pN dN) (fsDualNodes st)})
      pure (pN, dN)

jvpNodeM ::
  forall n i a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  FwdEnv n ->
  RawNode n i a ->
  FwdM (RawNode n i a, RawNode n i a)
jvpNodeM sc env node =
  case tryCloseNode node of
    Just closed -> do
      (pC, dC) <- jvpClosedNodeM (feInputTangents env) closed
      pure (sinkClosedNode pC, sinkClosedNode dC)
    Nothing ->
      withDiffScalar @a
        (pure (node, zeroRawNode (rawNodeShape node)))
        (computeFwdNode sc env node)

allocFwdFreshList :: [Name r n] -> Scope s -> ([(Name r n, Name r s)], Scope s)
allocFwdFreshList [] sc = ([], sc)
allocFwdFreshList (x : xs) sc =
  let (y, sc1) = unsafeFreshBinderIn sc
      (ys, sc2) = allocFwdFreshList xs sc1
   in ((x, y) : ys, sc2)

computeFwdNode ::
  forall n i a.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  FwdEnv n ->
  RawNode n i a ->
  FwdM (RawNode n i a, RawNode n i a)
computeFwdNode sc env = \case
  n@(NInput _ nm sh) ->
    case Map.lookup nm (feInputTangents env) of
      Just (SomeRawNodeAny sh' (tNode :: RawNode VoidS i' b'))
        | Just Refl <- eqT @a @b', Just Refl <- eqSIx sh sh' -> pure (n, sinkClosedNode tNode)
      _ -> pure (n, zeroRawNode sh)
  n@(NFor _ sh b@(Binder _) body) ->
    withDistinctExt (binderExt b) $ do
      let sc1 = extendScope sc b
      (_, dBody) <- jvpExprM sc1 (sinkFwdEnv env) body
      pure (n, mkFor sh b dBody)
  n@(NReindex _ morph inner) -> do
    (_, dInner) <- jvpNodeM sc env inner
    pure (n, mkReindex morph dInner)
  n@(NScatter _ cm si sj b@(Binder _) dstIx valE) ->
    withDistinctExt (binderExt b) $ do
      let sc1 = extendScope sc b
      (_, dValE) <- jvpExprM sc1 (sinkFwdEnv env) valE
      pure (n, jvpScatterIR sc cm si sj b dstIx valE dValE n)
  n@(NRunAccum _ cm sh (AccumProgram stms)) -> do
    dNode <- jvpRunAccumM sc env cm sh stms n
    pure (n, dNode)
  n@(NRunST _ sh (STProgram (stms :: [STStmt l]) resMTab)) ->
    enterSTScope sc (1 + maxSTId stms) $ \(scL :: Scope l) ->
      withOpenedScope scL $ \(sc0 :: Scope s) ->
        case dExtTrans (Ext :: ExtEvidence n l) (Ext :: ExtEvidence l s) of
          Ext -> do
            let (localRefs, localMTabs) = collectLocalSTNames stms
                (refPairs, sc1) = allocFwdFreshList localRefs sc0
                (mtabPairs, sc2) = allocFwdFreshList localMTabs sc1
                baseEnv = sinkFwdEnv env
                refMap' = foldl' (\acc (old, new) -> nmInsert (sinkName old) new acc) (feRefTangents baseEnv) refPairs
                mtabMap' = foldl' (\acc (old, new) -> nmInsert (sinkName old) new acc) (feMTabTangents baseEnv) mtabPairs
                envST = baseEnv {feRefTangents = refMap', feMTabTangents = mtabMap'}
                stmsS = map sinkSTStmt stms
            stms' <- concat <$> mapM (jvpSTStmtM sc2 envST) stmsS
            let resMTabS = sinkName resMTab
                dResMTab = maybe resMTabS id (nmLookup resMTabS mtabMap')
            pure (n, mkRunST sh (STProgram stms' dResMTab))
  n@(NRunSTOut _ (STMultiCall _ (stms :: [STStmt l]) outs) idx) ->
    let resMTab = stOutSpecsNames outs !! outIdxInt idx
     in enterSTScope sc (1 + maxSTId stms) $ \(scL :: Scope l) ->
          withOpenedScope scL $ \(sc0 :: Scope s) ->
            case dExtTrans (Ext :: ExtEvidence n l) (Ext :: ExtEvidence l s) of
              Ext -> do
                let (localRefs, localMTabs) = collectLocalSTNames stms
                    (refPairs, sc1) = allocFwdFreshList localRefs sc0
                    (mtabPairs, sc2) = allocFwdFreshList localMTabs sc1
                    baseEnv = sinkFwdEnv env
                    refMap' = foldl' (\acc (old, new) -> nmInsert (sinkName old) new acc) (feRefTangents baseEnv) refPairs
                    mtabMap' = foldl' (\acc (old, new) -> nmInsert (sinkName old) new acc) (feMTabTangents baseEnv) mtabPairs
                    envST = baseEnv {feRefTangents = refMap', feMTabTangents = mtabMap'}
                    stmsS = map sinkSTStmt stms
                stms' <- concat <$> mapM (jvpSTStmtM sc2 envST) stmsS
                let resMTabS = sinkName resMTab
                    dResMTab = maybe resMTabS id (nmLookup resMTabS mtabMap')
                pure (n, mkRunST (rawNodeShape n) (STProgram stms' dResMTab))
  n@(NScan _ sh initE xs bC@(Binder _) bX@(Binder _) stepE) -> do
    dScan <- jvpScanRecurrenceM sc env sh initE xs bC bX stepE
    pure (n, dScan)
  n@(NAssocScan _ mon sh xs)
    | msFastKind mon == MonoidFastCustom ->
        case mon of
          MonoidSpec {msEmpty = emptyE, msLhsBinder = bL, msRhsBinder = bR, msCombine = combE} ->
            withFresh2 sc $ \bC bX sc2 ->
              let s =
                    extendSubSubstSc bR (mkScalarVar @a (nameOf bX) "mon_r") $
                      extendSubSubstSc bL (mkScalarVar @a (sinkName (nameOf bC)) "mon_l") emptyVoidSub
                  stepE = substExpr sc2 s combE
               in do
                    dScan <- jvpScanRecurrenceM sc env sh (sinkClosedExpr emptyE) xs bC bX stepE
                    pure (n, dScan)
    | otherwise -> do
        (pXs, dXs) <- jvpNodeM sc env xs
        pure (n, jvpAssocScanIR sc mon sh pXs n dXs)
  n@(NContract _ sr spec) -> do
    dOps <-
      mapM
        ( \(ContractOperand opN ls) -> do
            (_, dN) <- jvpNodeM sc env opN
            pure (ContractOperand dN ls)
        )
        (csOperands spec)
    pure (n, jvpContractIR sc sr spec n dOps)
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
            (pBoxes, dBoxes) <- jvpHNodeArgsM sc env (kcArgs call)
            let outs = ckadJVP rule pBoxes dBoxes
            modify' (\st -> st {fsKernelJVP = Map.insert cDig outs (fsKernelJVP st)})
            pure outs
        let k = outIdxInt idx
        case drop k dOuts of
          (SomeRawNodeAny sh' (dN :: RawNode VoidS i' b') : _)
            | Just Refl <- eqT @a @b', Just Refl <- eqSIx outSh sh' -> pure (n, sinkClosedNode dN)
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
    | Just (AffineScanAttr shA (asN :: RawNode VoidS iA aA) bsN) <- lookupPrimAttr affineScanAttrKey attrs,
      Just Refl <- eqT @a @aA,
      Just Refl <- eqSIx (rawNodeShape n) shA ->
        withDiffScalar @a (pure (n, zeroRawNode shA)) $ do
          (pA, dA) <- jvpNodeM sc env (sinkClosedNode asN)
          (pB, dB) <- jvpNodeM sc env (sinkClosedNode bsN)
          let pY =
                if rawNodeDigest pA == rawNodeDigest asN && rawNodeDigest pB == rawNodeDigest bsN
                  then n
                  else withIxSet shA $
                    tabToRawNode sc (koggeStoneAffineScan (rawNodeInScope sc pA) (rawNodeInScope sc pB))
              dY = withIxSet shA $
                let yTab = rawNodeInScope sc pY
                    dATab = rawNodeInScope sc dA
                    dBTab = rawNodeInScope sc dB
                    rhsTab = forIx $ \ix@(IxOrd o) ->
                      let hasPrev = o .> 0
                          prevIx = IxOrd (select hasPrev (o - 1) 0)
                       in dBTab ! ix + select hasPrev ((dATab ! ix) * (yTab ! prevIx)) 0
                 in tabToRawNode sc (koggeStoneAffineScan (rawNodeInScope sc pA) rhsTab)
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
                    (pBoxes, dBoxes) <- jvpSomeRawListM (feInputTangents env) (cnacInputs call)
                    let pOuts = rebuildCustomAnnotatedOuts call
                        outs = jvpFn pBoxes pOuts dBoxes
                    modify' (\st -> st {fsCustomJVP = Map.insert cDig outs (fsCustomJVP st)})
                    pure outs
                case drop outIdx dOuts of
                  (SomeRawNodeAny sh' (dN :: RawNode VoidS i' b') : _)
                    | Just Refl <- eqT @a @b', Just Refl <- eqSIx outSh sh' -> pure (n, sinkClosedNode dN)
                  _ ->
                    error
                      ( "jvpNode: CustomNodeADCall "
                          <> Text.unpack (cnacName call)
                          <> " output #"
                          <> show outIdx
                          <> " shape/scalar mismatch"
                      )
          _ -> do
            (pInner, dInner) <- jvpNodeM sc env inner
            pure (mkAnnotateNode attrs pInner, dInner)

mkReadRef :: (TensorScalar a) => Name RefR n -> RawExpr n a
mkReadRef = mkReadSTRef

jvpScanRecurrenceM ::
  forall n l1 l2 i a.
  (Distinct n, DExt n l1, DExt l1 l2, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  FwdEnv n ->
  SIx i ->
  RawExpr n a ->
  RawNode n i a ->
  NameBinder ScR n l1 ->
  NameBinder ScR l1 l2 ->
  RawExpr l2 a ->
  FwdM (RawNode n i a)
jvpScanRecurrenceM sc env sh initE xs bC bX stepE = do
  (_, dInitE) <- jvpExprM sc env initE
  (pXs, dXs) <- jvpNodeM sc env xs
  withOpenedScope sc $ \(sc0 :: Scope s0) ->
    let (cRef, sc1) = unsafeFreshBinderIn sc0
        (dcRef, sc2) = unsafeFreshBinderIn sc1
        (tmpP, sc3) = unsafeFreshBinderIn sc2
        (tmpD, sc4) = unsafeFreshBinderIn sc3
        (outTab, sc5) = unsafeFreshBinderIn sc4
     in withFresh sc5 $ \(bIx :: NameBinder IxR s0 lIx) scIx ->
          case dExtTrans (Ext :: ExtEvidence n s0) (binderExt bIx) of
            Ext ->
              withFresh2 scIx $ \(bC' :: NameBinder ScR lIx lS1) (bX' :: NameBinder ScR lS1 lS2) scStep ->
                case dExtTrans (Ext :: ExtEvidence lIx lS1) (Ext :: ExtEvidence lS1 lS2) of
                  Ext ->
                    case dExtTrans (Ext :: ExtEvidence n lIx) (Ext :: ExtEvidence lIx lS2) of
                      Ext -> do
                        let subRename =
                              extendSubBinderSc bX bX' $
                                extendSubBinderSc bC bC' $
                                  sinkSub (idSub :: Sub n n)
                            stepE' = substExpr scStep subRename stepE
                            cRead = mkReadSTRef @a (sinkName cRef) :: RawExpr lIx a
                            dcRead = mkReadSTRef @a (sinkName dcRef) :: RawExpr lIx a
                            xRead = mkIndex (sinkNode pXs) (RIxVar (nameOf bIx) sh) :: RawExpr lIx a
                            dxRead = mkIndex (sinkNode dXs) (RIxVar (nameOf bIx) sh) :: RawExpr lIx a
                            envStep0 = sinkFwdEnv env
                            envStep =
                              envStep0
                                { feScalarTangents =
                                    nmInsert (sinkName (nameOf bC')) (SomeScopedExpr (sinkExpr dcRead)) $
                                      nmInsert (nameOf bX') (SomeScopedExpr (sinkExpr dxRead)) (feScalarTangents envStep0)
                                }
                        (_, stepD0) <- jvpExprM scStep envStep stepE'
                        let stepP = substDualSc scIx bC' bX' cRead xRead stepE'
                            stepD = substDualSc scIx bC' bX' cRead xRead stepD0
                            stProg =
                              STProgram
                                [ STNewRef cRef (sinkExpr initE),
                                  STNewRef dcRef (sinkExpr dInitE),
                                  STNewMTab outTab sh (zeroRawNode sh :: RawNode s0 i a),
                                  STFor
                                    sh
                                    bIx
                                    [ STNewRef (sinkName tmpP) stepP,
                                      STNewRef (sinkName tmpD) stepD,
                                      STWriteRef (sinkName cRef) (mkReadSTRef @a (sinkName tmpP)),
                                      STWriteRef (sinkName dcRef) (mkReadSTRef @a (sinkName tmpD)),
                                      STWriteMTab (sinkName outTab) sh (RIxVar (nameOf bIx) sh) (mkReadSTRef @a (sinkName tmpD))
                                    ]
                                ]
                                outTab
                        pure (mkRunST sh stProg)

-- | Desugar a custom 'EReduce' into an equivalent sequential 'ERunSTScalar'
-- loop for forward, reverse, and second-order DOF differentiation.
desugarCustomReduceExpr ::
  forall n l i a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  MonoidSpec a ->
  SIx i ->
  NameBinder IxR n l ->
  RawExpr l a ->
  RawExpr n a
desugarCustomReduceExpr sc mon sh b@(Binder v) body =
  case mon of
    MonoidSpec {msEmpty = emptyE, msLhsBinder = bL, msRhsBinder = bR, msCombine = combE} ->
      withOpenedScope sc $ \sc0 ->
        let (rid, sc1) = unsafeFreshBinderIn sc0
         in withRefreshed sc1 v $ \b' scBody ->
              let body' = substExpr scBody (extendSubBinderIx b b' (sinkSub idSub)) body
                  subMon =
                    extendSubSubstSc bR body' $
                      extendSubSubstSc bL (mkReadSTRef @a (sinkName rid)) emptyVoidSub
                  stepE = substExpr scBody subMon combE
               in mkRunSTScalar
                    ( STProgram
                        [ STNewRef rid (sinkClosedExpr emptyE),
                          STFor sh b' [STWriteRef (sinkName rid) stepE]
                        ]
                        (RawExprS (mkReadSTRef @a rid))
                    )

jvpHNodeArgsM ::
  (Distinct n) =>
  Scope n ->
  FwdEnv n ->
  HNodeArgs n specs ->
  FwdM ([SomeRawNodeAny], [SomeRawNodeAny])
jvpHNodeArgsM _ _ HNNil = pure ([], [])
jvpHNodeArgsM sc env (HNCons n rest) = do
  (pN, dN) <- jvpNodeM sc env n
  (pR, dR) <- jvpHNodeArgsM sc env rest
  case (tryCloseNode pN, tryCloseNode dN) of
    (Just pC, Just dC) ->
      pure (SomeRawNodeAny (rawNodeShape pC) pC : pR, SomeRawNodeAny (rawNodeShape dC) dC : dR)
    _ -> error "jvpNode: NKernelPrim arguments must be closed nodes"

jvpSomeRawListM ::
  Map.Map Text.Text SomeRawNodeAny ->
  [SomeRawNodeAny] ->
  FwdM ([SomeRawNodeAny], [SomeRawNodeAny])
jvpSomeRawListM _ [] = pure ([], [])
jvpSomeRawListM tangAny (SomeRawNodeAny _ n : rest) = do
  (pN, dN) <- jvpClosedNodeM tangAny n
  (pR, dR) <- jvpSomeRawListM tangAny rest
  pure (SomeRawNodeAny (rawNodeShape pN) pN : pR, SomeRawNodeAny (rawNodeShape dN) dN : dR)

-- | Dualize a 'NRunAccum' ('AccumM') block over any differentiable 'CommutativeMonoid'.
jvpRunAccumM ::
  forall n i a.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  FwdEnv n ->
  MonoidSpec a ->
  SIx i ->
  [AccumStmt n i a] ->
  RawNode n i a ->
  FwdM (RawNode n i a)
jvpRunAccumM sc env cm sh stms primalOut =
  withIxSet sh $
    if commMonoidIsAdd cm
      then do
        dStms <- mapM (dualAccumStmt sc env (\_ _ _ dE -> dE)) stms
        pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram dStms))
      else
        withFloatScalar @a
          (pure (zeroRawNode sh))
          goNonAdd
  where
    goNonAdd :: (Ord a) => FwdM (RawNode n i a)
    goNonAdd
      | msFastKind cm == MonoidFastMax || msFastKind cm == MonoidFastMin = do
          let outTab = rawNodeInScope sc primalOut
              cntStms =
                map
                  ( mapAccumWrite
                      sc
                      (\scP ix vE -> unExpr (select (rawExprInScope scP vE .== (outTab ! rawIxInScope scP ix)) 1 0) scP)
                  )
                  stms
              cntNode = mkRunAccum (addMonoidSpec @a) sh (AccumProgram cntStms)
              cntTab = rawNodeInScope sc cntNode
          dStms <-
            mapM
              ( dualAccumStmt sc env $ \scP ix vE dE ->
                  let ixE = rawIxInScope scP ix
                      c = cntTab ! ixE
                      w = select (rawExprInScope scP vE .== (outTab ! ixE)) (1 / select (c .> 0) c 1) 0
                   in unExpr (w * rawExprInScope scP dE) scP
              )
              stms
          pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram dStms))
      | msFastKind cm == MonoidFastMul = do
          let nzStms =
                map
                  ( mapAccumWrite
                      sc
                      (\scP _ vE -> let ve = rawExprInScope scP vE in unExpr (select (ve .== 0) 1 ve) scP)
                  )
                  stms
              zcStms =
                map
                  ( mapAccumWrite
                      sc
                      (\scP _ vE -> let ve = rawExprInScope scP vE in unExpr (select (ve .== 0) 1 0) scP)
                  )
                  stms
              nzTab = rawNodeInScope sc (mkRunAccum (mulMonoidSpec @a) sh (AccumProgram nzStms))
              zcTab = rawNodeInScope sc (mkRunAccum (addMonoidSpec @a) sh (AccumProgram zcStms))
          dStms <-
            mapM
              ( dualAccumStmt sc env $ \scP ix vE dE ->
                  let ve = rawExprInScope scP vE
                      ixE = rawIxInScope scP ix
                      nzP = nzTab ! ixE
                      zc = zcTab ! ixE
                      andB = mapExpr2 (mkBinOp BAnd)
                      w = select (zc .== 0) (nzP / select (ve .== 0) 1 ve) (select ((zc .== 1) `andB` (ve .== 0)) nzP 0)
                   in unExpr (w * rawExprInScope scP dE) scP
              )
              stms
          pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram dStms))
      | otherwise = do
          let outTab = rawNodeInScope sc primalOut
          dStms <-
            mapM
              ( dualAccumStmt sc env $ \scP ix vE dE ->
                  let w = commMonoidElementWeight cm (rawExprInScope scP vE) (outTab ! rawIxInScope scP ix)
                   in unExpr (w * rawExprInScope scP dE) scP
              )
              stms
          pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram dStms))

    dualAccumStmt ::
      forall m.
      (Distinct m) =>
      Scope m ->
      FwdEnv m ->
      (forall p. (Distinct p) => Scope p -> RawIx p i -> RawExpr p a -> RawExpr p a -> RawExpr p a) ->
      AccumStmt m i a ->
      FwdM (AccumStmt m i a)
    dualAccumStmt scM envM mkVal = \case
      AccumWrite ix valE -> do
        (pV, dV) <- jvpExprM scM envM valE
        pure (AccumWrite ix (mkVal scM ix pV dV))
      AccumParFor jSh b@(Binder _) body ->
        withDistinctExt (binderExt b) $
          AccumParFor jSh b <$> mapM (dualAccumStmt (extendScope scM b) (sinkFwdEnv envM) mkVal) body
      AccumWhen c body ->
        AccumWhen c <$> mapM (dualAccumStmt scM envM mkVal) body

    mapAccumWrite ::
      forall m.
      (Distinct m) =>
      Scope m ->
      (forall p. (Distinct p) => Scope p -> RawIx p i -> RawExpr p a -> RawExpr p a) ->
      AccumStmt m i a ->
      AccumStmt m i a
    mapAccumWrite scM f = \case
      AccumWrite ix v -> AccumWrite ix (f scM ix v)
      AccumParFor s b@(Binder _) body ->
        withDistinctExt (binderExt b) $
          AccumParFor s b (map (mapAccumWrite (extendScope scM b) f) body)
      AccumWhen c body -> AccumWhen c (map (mapAccumWrite scM f) body)

-- | Dualize a single 'STStmt' in lockstep (primal + companion tangent names).
jvpSTStmtM ::
  forall n.
  (Distinct n) =>
  Scope n ->
  FwdEnv n ->
  STStmt n ->
  FwdM [STStmt n]
jvpSTStmtM sc env = \case
  STNewRef rid (e :: RawExpr n b) ->
    withDiffScalar @b
      (pure [STNewRef rid e])
      ( do
          (pE, dE) <- jvpExprM sc env e
          pure $ case nmLookup rid (feRefTangents env) of
            Just dRid -> [STNewRef rid pE, STNewRef dRid dE]
            Nothing -> [STNewRef rid pE]
      )
  STWriteRef rid (e :: RawExpr n b) ->
    withDiffScalar @b
      (pure [STWriteRef rid e])
      ( do
          (pE, dE) <- jvpExprM sc env e
          pure $ case nmLookup rid (feRefTangents env) of
            Just dRid -> [STWriteRef dRid dE, STWriteRef rid pE]
            Nothing -> [STWriteRef rid pE]
      )
  STNewMTab tid sh (n :: RawNode n j b) ->
    withDiffScalar @b
      (pure [STNewMTab tid sh n])
      ( do
          (pN, dN) <- jvpNodeM sc env n
          pure $ case nmLookup tid (feMTabTangents env) of
            Just dTid -> [STNewMTab tid sh pN, STNewMTab dTid sh dN]
            Nothing -> [STNewMTab tid sh pN]
      )
  STWriteMTab tid sh ix (e :: RawExpr n b) ->
    withDiffScalar @b
      (pure [STWriteMTab tid sh ix e])
      ( do
          (pE, dE) <- jvpExprM sc env e
          pure $ case nmLookup tid (feMTabTangents env) of
            Just dTid -> [STWriteMTab dTid sh ix dE, STWriteMTab tid sh ix pE]
            Nothing -> [STWriteMTab tid sh ix pE]
      )
  STAtomicAddMTab tid sh ix (e :: RawExpr n b) ->
    withDiffScalar @b
      (pure [STAtomicAddMTab tid sh ix e])
      ( do
          (pE, dE) <- jvpExprM sc env e
          pure $ case nmLookup tid (feMTabTangents env) of
            Just dTid -> [STAtomicAddMTab dTid sh ix dE, STAtomicAddMTab tid sh ix pE]
            Nothing -> [STAtomicAddMTab tid sh ix pE]
      )
  STFor sh b@(Binder _) body ->
    withDistinctExt (binderExt b) $ do
      body' <- concat <$> mapM (jvpSTStmtM (extendScope sc b) (sinkFwdEnv env)) body
      pure [STFor sh b body']
  STWhile cond body -> do
    body' <- concat <$> mapM (jvpSTStmtM sc env) body
    pure [STWhile cond body']
  STWhen cond body -> do
    body' <- concat <$> mapM (jvpSTStmtM sc env) body
    pure [STWhen cond body']
  STParFor sh b@(Binder _) body ->
    withDistinctExt (binderExt b) $ do
      body' <- concat <$> mapM (jvpSTStmtM (extendScope sc b) (sinkFwdEnv env)) body
      pure [STParFor sh b body']
  STReduce mon sh b@(Binder _) (body :: RawExpr l b) rid ->
    withDiffScalar @b
      (pure [STReduce mon sh b body rid])
      ( if msFastKind mon == MonoidFastCustom
          then
            case mon of
              MonoidSpec {msEmpty = emptyE, msLhsBinder = bL, msRhsBinder = bR, msCombine = combE} ->
                withDistinctExt (binderExt b) $
                  let sc1 = extendScope sc b
                      subMon =
                        extendSubSubstSc bR body $
                          extendSubSubstSc bL (mkReadSTRef @b (sinkName rid)) emptyVoidSub
                      stepE = substExpr sc1 subMon combE
                   in concat <$> mapM (jvpSTStmtM sc env) [STWriteRef rid (sinkClosedExpr emptyE), STFor sh b [STWriteRef (sinkName rid) stepE]]
          else do
            (pE, dE) <- jvpExprM sc env (mkReduce mon sh b body)
            pure $ case nmLookup rid (feRefTangents env) of
              Just dRid -> [STWriteRef dRid dE, STWriteRef rid pE]
              Nothing -> [STWriteRef rid pE]
      )
  stm@(STContractUpdate sr mode (sA :: STMTabSlice n b) sB sC tri) ->
    withDiffScalar @b
      (pure [stm])
      ( case nmLookup (smsTabId sC) (feMTabTangents env) of
          Nothing -> pure [stm]
          Just dCTid ->
            let dC = sC {smsTabId = dCTid}
                mDA = fmap (\t -> sA {smsTabId = t}) (nmLookup (smsTabId sA) (feMTabTangents env))
                mDB = fmap (\t -> sB {smsTabId = t}) (nmLookup (smsTabId sB) (feMTabTangents env))
                secondMode = case mode of
                  STAssign -> STAddAssign
                  STAddAssign -> STAddAssign
                  STSubAssign -> STSubAssign
                updStms = case (mDA, mDB) of
                  (Just dA, Just dB) ->
                    [ STContractUpdate sr mode dA sB dC tri,
                      STContractUpdate sr secondMode sA dB dC tri
                    ]
                  (Just dA, Nothing) ->
                    [STContractUpdate sr mode dA sB dC tri]
                  (Nothing, Just dB) ->
                    [STContractUpdate sr mode sA dB dC tri]
                  (Nothing, Nothing) -> []
             in pure (stm : updStms)
      )

maxSTId :: [STStmt n] -> Int
maxSTId = foldl' (\acc s -> max acc (go s)) 0
  where
    go :: STStmt m -> Int
    go = \case
      STNewRef r _ -> nameId r
      STWriteRef r _ -> nameId r
      STNewMTab t _ _ -> nameId t
      STWriteMTab t _ _ _ -> nameId t
      STAtomicAddMTab t _ _ _ -> nameId t
      STFor _ _ body -> maxSTId body
      STWhile _ body -> maxSTId body
      STWhen _ body -> maxSTId body
      STParFor _ _ body -> maxSTId body
      STReduce _ _ _ _ rid -> nameId rid
      STContractUpdate _ _ sA sB sC _ -> maximum [nameId (smsTabId sA), nameId (smsTabId sB), nameId (smsTabId sC)]

-- | Dual-number abstract interpretation of a scoped scalar 'RawExpr n a'.
jvpExprM ::
  forall n a.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  FwdEnv n ->
  RawExpr n a ->
  FwdM (RawExpr n a, RawExpr n a)
jvpExprM sc env = \case
  e@(ELit {}) -> pure (e, zeroRawExpr)
  e@(EScalarVar _ vid _) ->
    case nmLookup vid (feScalarTangents env) of
      Just (SomeScopedExpr (dE :: RawExpr n b))
        | Just Refl <- eqT @a @b -> pure (e, dE)
      _ -> pure (e, zeroRawExpr)
  e@(EOrd {}) -> pure (e, zeroRawExpr)
  e@(EShapeSize {}) -> pure (e, zeroRawExpr)
  e@(EUnOp _ op x) -> do
    (px, dx) <- jvpExprM sc env x
    case op of
      UConj -> pure (e, mkUnOp UConj dx)
      _ ->
        let fp = unExpr (unOpDeriv1Diff op (rawExprInScope sc px)) sc
         in pure (e, mulRawExpr fp dx)
  e@(ERealPart _ (z :: RawExpr n (Complex a))) ->
    withDiffScalar @(Complex a) (pure (e, zeroRawExpr)) $ do
      (_, dz) <- jvpExprM sc env z
      pure (e, mkRealPart dz)
  e@(EImagPart _ (z :: RawExpr n (Complex a))) ->
    withDiffScalar @(Complex a) (pure (e, zeroRawExpr)) $ do
      (_, dz) <- jvpExprM sc env z
      pure (e, mkImagPart dz)
  e@(EMkComplex _ (re :: RawExpr n r) im) ->
    withDiffScalar @r (pure (e, zeroRawExpr)) $ do
      (_, dre) <- jvpExprM sc env re
      (_, dim) <- jvpExprM sc env im
      pure (e, mkMkComplex dre dim)
  e@(EBinOp _ op x y) -> do
    (px, dx) <- jvpExprM sc env x
    (py, dy) <- jvpExprM sc env y
    case op of
      BAdd -> pure (e, addRawExpr dx dy)
      BSub -> pure (e, subRawExpr dx dy)
      BMul -> pure (e, addRawExpr (mulRawExpr dx py) (mulRawExpr px dy))
      _ ->
        let (fxE, fyE) = binOpDeriv1Diff op (rawExprInScope sc px) (rawExprInScope sc py)
            fx = unExpr fxE sc
            fy = unExpr fyE sc
         in pure (e, addRawExpr (mulRawExpr fx dx) (mulRawExpr fy dy))
  e@(ECmp {}) -> pure (e, zeroRawExpr)
  e@(ESelect _ c t f) -> do
    (_, dt) <- jvpExprM sc env t
    (_, df) <- jvpExprM sc env f
    pure (e, mkSelect c dt df)
  e@(EIf _ c t f) -> do
    (_, dt) <- jvpExprM sc env t
    (_, df) <- jvpExprM sc env f
    pure (e, mkIf c dt df)
  e@(ELet _ (b@(Binder v) :: NameBinder ScR n l1) (rhs :: RawExpr n b) body) ->
    withDistinctExt (binderExt b) $
      let sc1 = extendScope sc b
       in withDiffScalar @b
            ( do
                (_, dbody) <- jvpExprM sc1 (sinkFwdEnv env) body
                pure (e, mkLet b rhs dbody)
            )
            ( do
                (_, drhs) <- jvpExprM sc env rhs
                withFresh sc1 $ \(bD :: NameBinder ScR l1 l2) sc2 ->
                  case dExtTrans (Ext :: ExtEvidence n l1) (Ext :: ExtEvidence l1 l2) of
                    Ext -> do
                      let dvExpr = mkScalarVar @b (nameOf bD) (Text.pack ("dlet_" <> show (nameId v)))
                          env2Base = sinkFwdEnv env
                          env2 = env2Base {feScalarTangents = nmInsert (sinkName v) (SomeScopedExpr dvExpr) (feScalarTangents env2Base)}
                      (_, dbody) <- jvpExprM sc2 env2 (sinkExpr body)
                      pure (e, mkLet b rhs (mkLet bD (sinkExpr drhs) dbody))
            )
  e@(ECast _ (x :: RawExpr n b)) ->
    withFloatScalar @b
      (pure (e, zeroRawExpr))
      ( case eqT @a @b of
          Just Refl -> jvpExprM sc env x
          Nothing -> pure (e, zeroRawExpr)
      )
  e@(EIndex _ node ix) -> do
    (_, dNode) <- jvpNodeM sc env node
    pure (e, mkIndex dNode ix)
  e@(EReduce _ mon sh b@(Binder _) body)
    | msFastKind mon == MonoidFastCustom -> do
        (_, dRed) <- jvpExprM sc env (desugarCustomReduceExpr sc mon sh b body)
        pure (e, dRed)
    | otherwise ->
        withDistinctExt (binderExt b) $ do
          let sc1 = extendScope sc b
          (pBody, dBody) <- jvpExprM sc1 (sinkFwdEnv env) body
          let fFn = bindIxExprInScope sc b pBody
              dfFn = bindIxExprInScope sc b dBody
              dRed = unExpr (jvpReduceIR mon sh fFn dfFn (rawExprInScope sc e)) sc
          pure (e, dRed)
  e@(EScalarPrim _ spec args)
    | Just _ <- lookupPrimAttr leviCivitaDimAttrKey (spAttrs spec) ->
        pure (e, zeroRawExpr)
    | otherwise ->
        case lookupPrimAttr scalarADRuleKey (spAttrs spec) of
      Just rule ->
        withFloatScalar @a
          (error ("jvpExprM: ScalarPrimSpec " <> Text.unpack (spName spec) <> " not supported on complex scalar"))
          ( do
              (pEs, dEs) <- jvpHExprArgsM sc env args
              pure (e, unExpr (csadJVP rule pEs dEs) sc)
          )
      Nothing ->
        error ("jvpExprM: ScalarPrimSpec " <> Text.unpack (spName spec) <> " has no ad_scalar_rule in PrimAttrMap")
  EAnnotate _ attrs x -> do
    (px, dx) <- jvpExprM sc env x
    pure (mkAnnotateExpr attrs px, dx)
  e@(EReadSTRef _ rid) ->
    case nmLookup rid (feRefTangents env) of
      Just dRid -> pure (e, mkReadSTRef dRid)
      Nothing -> pure (e, zeroRawExpr)
  e@(EReadMTab _ tid sh ix) ->
    case nmLookup tid (feMTabTangents env) of
      Just dTid -> pure (e, mkReadMTab dTid sh ix)
      Nothing -> pure (e, zeroRawExpr)
  e@(ERunSTScalar _ (STProgram (stms :: [STStmt l]) (RawExprS resE))) ->
    enterSTScope sc (1 + maxSTId stms) $ \(scL :: Scope l) ->
      withOpenedScope scL $ \(sc0 :: Scope s) ->
        case dExtTrans (Ext :: ExtEvidence n l) (Ext :: ExtEvidence l s) of
          Ext -> do
            let (localRefs, localMTabs) = collectLocalSTNames stms
                (refPairs, sc1) = allocFwdFreshList localRefs sc0
                (mtabPairs, sc2) = allocFwdFreshList localMTabs sc1
                baseEnv = sinkFwdEnv env
                refMap' = foldl' (\acc (old, new) -> nmInsert (sinkName old) new acc) (feRefTangents baseEnv) refPairs
                mtabMap' = foldl' (\acc (old, new) -> nmInsert (sinkName old) new acc) (feMTabTangents baseEnv) mtabPairs
                envST = baseEnv {feRefTangents = refMap', feMTabTangents = mtabMap'}
                stmsS = map sinkSTStmt stms
            stms' <- concat <$> mapM (jvpSTStmtM sc2 envST) stmsS
            (_, dResE) <- jvpExprM sc2 envST (sinkExpr resE)
            pure (e, mkRunSTScalar (STProgram stms' (RawExprS dResE)))
  e@(EGuardedAffine _ aff ix b@(Binder _) body) ->
    withDistinctExt (binderExt b) $ do
      let sc1 = extendScope sc b
      (_, dBody) <- jvpExprM sc1 (sinkFwdEnv env) body
      pure (e, mkGuardedAffine aff ix b dBody)

jvpHExprArgsM ::
  forall n a ts.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  FwdEnv n ->
  HExprArgs n ts ->
  FwdM ([Expr a], [Expr a])
jvpHExprArgsM _ _ HANil = pure ([], [])
jvpHExprArgsM sc env (HACons (e :: RawExpr n b) rest) = do
  (pR, dR) <- jvpHExprArgsM sc env rest
  case eqT @a @b of
    Just Refl -> do
      (pe, de) <- jvpExprM sc env e
      pure (rawExprInScope sc pe : pR, rawExprInScope sc de : dR)
    Nothing -> pure (pR, dR)

--------------------------------------------------------------------------------
-- 3. Capture-Avoiding Input & Variable Substitution Helpers (Foil-Backed)
--------------------------------------------------------------------------------

-- | Simultaneous, memoized, capture-avoiding scalar-variable substitution
-- backed by "Janus.Tensor.Subst".
substScalarVarsInExpr ::
  forall n a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  NameMap ScR n (RawExpr n a) ->
  RawExpr n a ->
  RawExpr n a
substScalarVarsInExpr sc m e
  | nmNull m = e
  | otherwise =
      let sub = foldl' (\acc (v, repl) -> addSubstSc v repl acc) idSub (nmToList m)
       in substExpr sc sub e

-- | Capture-avoiding, memoized single-index-binder substitution backed by
-- "Janus.Tensor.Subst".
substIxVarExpr ::
  forall n l k a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  NameBinder IxR n l ->
  RawIx n k ->
  RawExpr l a ->
  RawExpr n a
substIxVarExpr = substSingleIx

data SubstNodeBox where
  SubstNodeBox :: (TensorScalar b) => !(SIx k) -> !(RawNode m k b) -> SubstNodeBox

-- | Replace every occurrence of @NInput nm@ inside a closed 'RawNode VoidS' DAG
-- with a concrete 'RawNode VoidS', memoized by Merkle 'Digest' so shared DAGs
-- are rewritten in strict @O(|V| + |E|)@ time.
substInputNode ::
  forall a j.
  (TensorScalar a) =>
  Map.Map Text.Text (RawNodeDyn a) ->
  RawNode VoidS j a ->
  RawNode VoidS j a
substInputNode repls =
  substInputNodeHetero (Map.map (\(RawNodeDyn sh n) -> SomeRawNodeAny sh n) repls)

-- | Replace every occurrence of @NInput nm@ inside a closed 'RawNode VoidS' DAG
-- with a concrete 'RawNode VoidS' (supporting heterogeneous scalar types),
-- memoized by Merkle 'Digest' so shared DAGs are rewritten in strict @O(|V| + |E|)@ time!
substInputNodeHetero ::
  forall a j.
  (TensorScalar a) =>
  Map.Map Text.Text SomeRawNodeAny ->
  RawNode VoidS j a ->
  RawNode VoidS j a
substInputNodeHetero repls rootNode
  | Map.null repls = rootNode
  | otherwise = rewriteNodesHetero matchInput rootNode
  where
    matchInput :: forall m k b. (TensorScalar b) => RawNode m k b -> Maybe (RawNode VoidS k b)
    matchInput (NInput _ nm sh) =
      case Map.lookup nm repls of
        Just (SomeRawNodeAny sh' (replN :: RawNode VoidS k' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh sh' -> Just replN
        _ -> Nothing
    matchInput _ = Nothing

-- | Replace @NInput nm@ inside a closed @RawNode VoidS j a@ with an open
-- @RawNode n k b@ valid in @sc :: Scope n@, safely avoiding variable capture
-- by refreshing all binders of @rootNode@ strictly above @sc@.
substInputNodeOpen ::
  forall n k b j a.
  (Distinct n, TensorScalar a, TensorScalar b) =>
  Scope n ->
  Text.Text ->
  SIx k ->
  RawNode n k b ->
  RawNode VoidS j a ->
  RawNode n j a
substInputNodeOpen sc nm shK replN rootNode =
  let refreshed = refreshNodeInScope sc rootNode
      matchIn :: forall m k' b'. (TensorScalar b') => RawNode m k' b' -> Maybe (RawNode m k' b')
      matchIn (NInput _ nm' sh')
        | nm' == nm,
          Just Refl <- eqT @b @b',
          Just Refl <- eqSIx shK sh' =
            Just (unsafeCoerce replN)
      matchIn _ = Nothing
   in rewriteNodesHeteroIn matchIn refreshed

data SomeOpenNodeAny (n :: S) where
  SomeOpenNodeAny :: (TensorScalar b) => !(SIx i) -> !(RawNode n i b) -> SomeOpenNodeAny n

-- | Substitute a heterogeneous map of scope-polymorphic 'TNode's into a closed
-- 'RawNode VoidS' inside an enclosing Foil 'Scope n' (refreshing all closed
-- binders past the replacement nodes so no enclosing 'TRef'\/'MTab'\/loop
-- variable can ever be captured or escape).
substInputNodeHeteroOpen ::
  forall n j a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  Map.Map Text.Text SomeTNodeAny ->
  RawNode VoidS j a ->
  RawNode n j a
substInputNodeHeteroOpen sc repls rootNode
  | Map.null repls = sinkClosedNode rootNode
  | otherwise =
      let evalRepls = Map.map (\(SomeTNodeAny sh (TNode mkN)) -> SomeOpenNodeAny sh (mkN sc)) repls
          maxReplId = Map.foldl' (\acc (SomeOpenNodeAny _ rn) -> max acc (maxBinderIdNode rn)) 0 evalRepls
          scRef = unsafeAdvanceScope sc (maxReplId + 1)
          refreshed = refreshNodeInScope scRef rootNode
          matchIn :: forall m k' b'. (TensorScalar b') => RawNode m k' b' -> Maybe (RawNode m k' b')
          matchIn (NInput _ nm' sh') =
            case Map.lookup nm' evalRepls of
              Just (SomeOpenNodeAny shK (replN :: RawNode n k b))
                | Just Refl <- eqT @b @b',
                  Just Refl <- eqSIx shK sh' ->
                    Just (unsafeCoerce replN)
              _ -> Nothing
          matchIn _ = Nothing
       in rewriteNodesHeteroIn matchIn refreshed

substInputTNodeHetero ::
  forall j a.
  (TensorScalar a) =>
  Map.Map Text.Text SomeTNodeAny ->
  RawNode VoidS j a ->
  TNode j a
substInputTNodeHetero repls rootNode =
  TNode (\sc -> substInputNodeHeteroOpen sc repls rootNode)

-- | Replace any subnode whose Merkle 'Digest' appears in @repls@ with the
-- corresponding replacement node (stopping recursion at matched nodes),
-- memoized in @O(|V| + |E|)@ time.
replaceNodesByDigest ::
  forall a j.
  (TensorScalar a) =>
  Map.Map Digest SomeRawNodeAny ->
  RawNode VoidS j a ->
  RawNode VoidS j a
replaceNodesByDigest repls rootNode
  | Map.null repls = rootNode
  | otherwise = rewriteNodesHetero matchDigest rootNode
  where
    matchDigest :: forall m k b. (TensorScalar b) => RawNode m k b -> Maybe (RawNode VoidS k b)
    matchDigest node =
      case Map.lookup (rawNodeDigest node) repls of
        Just (SomeRawNodeAny sh' (replN :: RawNode VoidS k' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx (rawNodeShape node) sh' -> Just replN
        _ -> Nothing

data SubstExprBox where
  SubstExprBox :: (TensorScalar b) => !(RawExpr m b) -> SubstExprBox

withSubstExprScalar :: RawExpr m b -> ((TensorScalar b) => r) -> r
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
  (forall m k b. (TensorScalar b) => RawNode m k b -> Maybe (RawNode VoidS k b)) ->
  RawNode VoidS j a ->
  RawNode VoidS j a
rewriteNodesHetero matchRepl = rewriteNodesHeteroIn (fmap sinkClosedNode . matchRepl)

rewriteNodesHeteroIn ::
  forall n a j.
  (TensorScalar a) =>
  (forall m k b. (TensorScalar b) => RawNode m k b -> Maybe (RawNode m k b)) ->
  RawNode n j a ->
  RawNode n j a
rewriteNodesHeteroIn matchRepl rootNode = evalState (goN rootNode) (Map.empty, Map.empty)
  where
    goN :: forall m k b. (TensorScalar b) => RawNode m k b -> State SubstRewriteState (RawNode m k b)
    goN node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mCached <- gets (Map.lookup dig . fst)
      case mCached of
        Just (SubstNodeBox sh' (n' :: RawNode m' k' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure (unsafeCoerce n')
        _ -> do
          res <- case matchRepl node of
            Just replN -> pure replN
            Nothing -> computeN node
          modify' (\(nm, em) -> (Map.insert dig (SubstNodeBox sh0 res) nm, em))
          pure res

    computeN :: forall m k b. (TensorScalar b) => RawNode m k b -> State SubstRewriteState (RawNode m k b)
    computeN = \case
      n@(NInput {}) -> pure n
      NFor _ s v body -> mkFor s v <$> goE body
      NReindex _ m inner -> mkReindex m <$> goN inner
      NScatter _ cm si sj v ix e -> mkScatter cm si sj v <$> goIx ix <*> goE e
      NRunAccum _ cm s (AccumProgram stms) -> mkRunAccum cm s . AccumProgram <$> mapM goAcc stms
      NRunST _ s (STProgram stms r) -> mkRunST s . (`STProgram` r) <$> mapM goST stms
      NRunSTOut _ (STMultiCall _ stms outs) idx -> (\stms' -> mkRunSTOut (mkSTMultiCall stms' outs) idx) <$> mapM goST stms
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
                      then case tryCloseNode inner' of
                        Just closedInner -> pure (SomeRawNodeAny (rawNodeShape closedInner) closedInner)
                        Nothing -> (\n' -> SomeRawNodeAny (rawNodeShape n') n') <$> goN n
                      else (\n' -> SomeRawNodeAny (rawNodeShape n') n') <$> goN n
                )
                (zip [0 :: Int ..] (cnacOutputs call))
            let newId = computeCustomADCallId (cnacName call) ins' (length outs')
                call' = call {cnacId = newId, cnacInputs = ins', cnacOutputs = outs'}
                attrs' = mkCustomNodeADAttrs call' outIdx attrs1
            pure (mkAnnotateNode attrs' inner')

    goHNodes :: HNodeArgs m specs -> State SubstRewriteState (HNodeArgs m specs)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goN n <*> goHNodes rest

    goE :: forall m b. RawExpr m b -> State SubstRewriteState (RawExpr m b)
    goE expr = withSubstExprScalar expr $ do
      let dig = rawExprDigest expr
      mCached <- gets (Map.lookup dig . snd)
      case mCached of
        Just (SubstExprBox (e' :: RawExpr m' b'))
          | Just Refl <- eqT @b @b' -> pure (unsafeCoerce e')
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
            ERunSTScalar _ (STProgram stms (RawExprS r)) ->
              mkRunSTScalar <$> (STProgram <$> mapM goST stms <*> (RawExprS <$> goE r))
            EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> goIx ix <*> goE body
            other -> pure other
          modify' (\(nm, em) -> (nm, Map.insert dig (SubstExprBox res) em))
          pure res

    goHExprs :: HExprArgs m ts -> State SubstRewriteState (HExprArgs m ts)
    goHExprs HANil = pure HANil
    goHExprs (HACons e rest) = HACons <$> goE e <*> goHExprs rest

    goIx :: RawIx m k -> State SubstRewriteState (RawIx m k)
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

    goAcc :: AccumStmt m k b -> State SubstRewriteState (AccumStmt m k b)
    goAcc = \case
      AccumWrite ix e -> AccumWrite <$> goIx ix <*> goE e
      AccumParFor s v body -> AccumParFor s v <$> mapM goAcc body
      AccumWhen c body -> AccumWhen <$> goE c <*> mapM goAcc body

    goSlice :: STMTabSlice m b -> State SubstRewriteState (STMTabSlice m b)
    goSlice s =
      STMTabSlice (smsTabId s)
        <$> goE (smsRowOff s)
        <*> goE (smsColOff s)
        <*> goE (smsRows s)
        <*> goE (smsCols s)
        <*> goE (smsRowStride s)
        <*> pure (smsOp s)

    goST :: STStmt m -> State SubstRewriteState (STStmt m)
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
  RawExpr VoidS a ->
  RawExpr VoidS a
substInputExpr repls expr =
  let wrapped = withFresh emptyScope $ \b _ -> mkFor SIxUnit b (sinkExpr expr)
   in case substInputNode repls wrapped of
        NFor _ _ b body -> substSingleIx emptyScope b (RIxConst 0 SIxUnit) body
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

collectInputNamesNode :: RawNode n i a -> [Text.Text]
collectInputNamesNode root =
  Set.toList (snd (execState (goN root) (Set.empty, Set.empty)))
  where
    goN :: forall m k b. RawNode m k b -> State (Set.Set Digest, Set.Set Text.Text) ()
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
            NRunSTOut _ (STMultiCall _ stms _) _ -> mapM_ goST stms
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

    goHNodes :: HNodeArgs m specs -> State (Set.Set Digest, Set.Set Text.Text) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = goN n >> goHNodes rest

    goAcc :: AccumStmt m k b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goAcc (AccumWrite ix e) = goIx ix >> goE e
    goAcc (AccumParFor _ _ b) = mapM_ goAcc b
    goAcc (AccumWhen c b) = goE c >> mapM_ goAcc b

    goSlice :: STMTabSlice m b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goSlice s =
      goE (smsRowOff s) >> goE (smsColOff s) >> goE (smsRows s) >> goE (smsCols s) >> goE (smsRowStride s)

    goST :: STStmt m -> State (Set.Set Digest, Set.Set Text.Text) ()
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

    goE :: RawExpr m b -> State (Set.Set Digest, Set.Set Text.Text) ()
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
            ERunSTScalar _ (STProgram stms (RawExprS r)) -> mapM_ goST stms >> goE r
            EGuardedAffine _ _ ix _ body -> goIx ix >> goE body
            _ -> pure ()

    goHExprs :: HExprArgs m ts -> State (Set.Set Digest, Set.Set Text.Text) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goE e >> goHExprs rest

    goIx :: RawIx m k -> State (Set.Set Digest, Set.Set Text.Text) ()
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

-- | Collect all symbolic input names appearing anywhere inside an 'ADArg'
-- (scope-polymorphic so open expressions capturing enclosing 'TensorST'
-- 'TRef's or loop indices never trigger scope-escape errors).
adCollectInputNames :: (ADArg x) => x -> [Text.Text]
adCollectInputNames x =
  concatMap
    ( \(SomeTNodeAny _ (TNode mkN)) ->
        withOpenedScope (unsafeAdvanceScope emptyScope (maxBound `div` 2)) (\sc -> collectInputNamesNode (mkN sc))
    )
    (adToTNodes x)

-- | Substitute symbolic inputs across every leaf of an 'ADArg'.
adSubstInputs ::
  (ADArg x) =>
  Map.Map Text.Text SomeRawNodeAny ->
  x ->
  x
adSubstInputs replMap =
  adMapTabs (\t -> rawNodeToTab (substInputNodeHetero replMap (buildNode (materialize t))))

-- | Scope-polymorphic counterpart of 'adSubstInputs' substituting 'SomeTNodeAny'.
adSubstInputsT ::
  (ADArg x) =>
  Map.Map Text.Text SomeTNodeAny ->
  x ->
  x
adSubstInputsT replMap =
  adMapTabs (\t -> fromNode (substInputTNodeHetero replMap (buildNode (materialize t))))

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
  let used0 = adCollectInputNames x <> adCollectInputNames dx
      (symX, namedX) = adMkSymbolicT "__ad_fwd" used0 x
      inNms = map fst namedX
      (symDx, namedDx) = adMkSymbolicT "__ad_fwd_t" (inNms <> used0) dx
      dxBoxes = adToNodes symDx
      tangPairs = zipWithChecked "jvp: input and tangent structures differ" inNms dxBoxes
      tangMap = Map.fromList tangPairs
      replMap = Map.fromList (namedX <> namedDx)
      ySym = f symX
      yBoxes = adToNodes ySym
      outPairs = jvpMultiNodeHetero tangMap yBoxes
      pBoxes = map (\(SomeRawNodeAny sh pN, _) -> SomeTNodeAny sh (substInputTNodeHetero replMap pN)) outPairs
      dBoxes = map (\(_, SomeRawNodeAny sh dN) -> SomeTNodeAny sh (substInputTNodeHetero replMap dN)) outPairs
   in ( adRebuildFromTNodes "jvp(primal)" pBoxes ySym,
        adRebuildFromTNodes "jvp(tangent)" dBoxes ySym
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
            withFresh emptyScope $ \b _ ->
              mkFor (six @i) b (mkSelect (mkCmp CEq (mkOrd (RIxVar (nameOf b) (six @i))) (mkLit (fromIntegral c :: Int64))) (mkLit 1) (mkLit 0))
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
      RawNode VoidS j b ->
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
                    withFresh emptyScope $ \b _ ->
                      mkFor shI b (mkSelect (mkCmp CEq (mkOrd (RIxVar (nameOf b) shI)) (mkLit (fromIntegral c :: Int64))) (mkLit 1) (mkLit 0)) :: RawNode VoidS i s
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
                mkExprOpen $ \sc ->
                  let basis = tabToRawNode sc (forIx @i (\k -> select (ixOrd k .== ixOrd iIx) (1 :: Expr s) 0))
                      col = substInputNodeOpen sc nmV shI basis dOutSym
                   in mkIndex col (evalIxExpr sc jIx)

    buildBlock ::
      forall j b a.
      (IxSet j, TensorScalar b, Floating b, Show b) =>
      [Text.Text] ->
      Map.Map Text.Text SomeRawNodeAny ->
      RawNode VoidS j b ->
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
          let oneNode = withFresh emptyScope $ \b _ -> mkFor SIxUnit b (mkLit (1 :: s))
              (_, d0) = jvpNodeHetero (Map.singleton nmI (SomeRawNodeAny SIxUnit oneNode)) yNode
              dOut = rawNodeToTab (substInputNodeHetero replMap d0)
           in pure (JacBlockExpr dOut)

    buildScalarRowElem ::
      forall b a.
      (TensorScalar b, Floating b, Show b) =>
      [Text.Text] ->
      Map.Map Text.Text SomeRawNodeAny ->
      RawNode VoidS IxUnit b ->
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
              let oneNode = withFresh emptyScope $ \b _ -> mkFor SIxUnit b (mkLit (1 :: s))
                  (_, d0) = jvpNodeHetero (Map.singleton nmI (SomeRawNodeAny SIxUnit oneNode)) yNode
                  dOut = rawNodeToTab (substInputNodeHetero replMap d0)
               in pure (ADExpr (dOut ! IxUnit))
            Nothing ->
              pure (ADExpr 0)
