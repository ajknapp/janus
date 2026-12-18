{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Two algebraically stratified effectful builders for @Janus.Tensor@:
--
-- 1. 'TensorSTM' \/ 'TensorST': Haskell @ST@-style rank-2 locally stateful
--    computations stratified by execution scope ('STScope'):
--
--    * **Collective scope ('TensorST' @s@ = 'TensorSTM' @'STCollective@ @s@)**:
--      Executes collectively across all participating threads of the execution
--      grid (on Argobots CPU: all @G * B@ ULTs; on CUDA: cooperative CTA/grid;
--      on 'IO'/DejaFu: host/simulated threads). All 'TRef's and control-flow
--      conditions ('forST_', 'whileST', 'whileSTM', 'whenST') in collective
--      scope are **uniform** across all threads, guaranteeing deadlock-free
--      collective synchronization at 'newMTab', 'parForST_', 'reduceST',
--      'sumST', and 'contractUpdateST' boundaries.
--    * **Per-iteration parallel scope ('TensorParST' @sOuter@ @sLoc@ = 'TensorSTM' @('STParallel sOuter)@ @('ParReg' sOuter sLoc)@)**:
--      Entered via 'parForST_'. Each logical index @i@ executes independently:
--
--        - Local 'TRef's allocated via 'newTRef' live in private thread
--          registers/stack and cannot escape (enforced by rank-2 @sLoc@).
--        - Outer 'TRef's from @sOuter@ are **read-only** ('readTRef',
--          'peekTRef' allowed; 'writeTRef', 'modifyTRef' rejected at compile
--          time with a custom 'TypeError').
--        - Outer 'MTab's from @sOuter@ are readable and writable, with the
--          data-parallel contract that distinct iterations write disjoint
--          indices (checked deterministically under @ParallelDejaFu@ and
--          @CUDADejaFu@).
--        - 'newMTab' and nested collective operations ('parForST_',
--          'reduceST', 'sumST', 'contractUpdateST', 'freezeMTab') are statically
--          disallowed.
--    * **Scalar-local scope ('TensorScalarST' @s@ = 'TensorSTM' @'STScalarLocal@ @s@)**:
--      Entered via 'runTensorSTScalar' inside pure elementwise 'Expr's. Allows
--      local 'TRef's, local 'newMTab' scratch arrays, and sequential control
--      flow, while statically forbidding collective parallel operations.
--
-- 2. 'AccumM': Dex-style write-only commutative-monoid accumulators
--    ('runAccum', 'accumWrite', 'parForAccum') parameterized by any Haskell
--    'CommutativeMonoid'. Order-independent and 100% GPU/Argobots parallel!
module Janus.Tensor.ST
  ( -- * Scope-Stratified Rank-2 Locally Stateful `TensorST`
    STScope (..),
    ParReg,
    STCanReadRef,
    STCanWriteRef,
    STCanAllocMTab,
    STCanAccessMTab,
    TRef (..),
    MTab (..),
    TensorSTM,
    TensorST,
    TensorParST,
    TensorScalarST,
    runTensorST,
    runTensorST2,
    runTensorSTScalar,
    newTRef,
    readTRef,
    peekTRef,
    writeTRef,
    modifyTRef,
    newMTab,
    readMTab,
    liveMTab,
    writeMTab,
    freezeMTab,
    forST_,
    parForST_,
    reduceST,
    sumST,
    STSlice (..),
    mtabSlice2D,
    contractUpdateST,
    whileST,
    whileSTM,
    whenST,

    -- * Dex-Style Commutative-Monoid Accumulator `AccumM`
    AccumRef (..),
    AccumM,
    runAccum,
    runAccumAdd,
    runAccumNode,
    accumWrite,
    parForAccum,
    whenAccum,
  )
where

import Control.Monad.State.Strict (State, execState, gets, modify', runState)
import Data.Int (Int64)
import qualified Data.Kind as K
import Data.Monoid (Sum (..))
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Janus.Tensor.Algebra (CommutativeMonoid, TensorScalar, TensorSemiring, someSemiring)
import Janus.Tensor.Custom (OutIdx (..))
import Janus.Tensor.Foil
  ( Distinct,
    Name,
    S,
    Scope,
    emptyScope,
    mkHOASName,
    nameId,
    nameOf,
    scopeNext,
    unsafeAdvanceScope,
    unsafeFreshBinderIn,
    unsafeNameInScope,
    withFresh,
    withOpenedScope,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    Expr (..),
    IxExpr,
    RawExprS (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STOutSpecs (..),
    STProgram (..),
    STSliceOp (..),
    STStmt (..),
    STTriMask (..),
    STUpdateMode (..),
    TNode (..),
    Tab (..),
    TensorCarrier (..),
    TensorStorage,
    evalIxExpr,
    fromNode,
    ixExprFromVar,
    liftRawNode,
    materialize,
    memoClosedNode,
    mkExprOpen,
    mkLit,
    mkReadMTab,
    mkReadSTRef,
    mkRunAccum,
    mkRunST,
    mkRunSTOut,
    mkRunSTScalar,
    mkSTMultiCall,
    reifyMonoid,
    unExpr,
  )
import Janus.Tensor.Index (IxKind (..), IxSet (..), SIx, eqSIx)

--------------------------------------------------------------------------------
-- 1. Scope-Stratified Rank-2 Locally Stateful `TensorST`
--------------------------------------------------------------------------------

-- | Execution scope tag distinguishing grid-wide collective 'TensorST',
-- per-iteration parallel 'TensorParST', and element-local 'TensorScalarST'.
data STScope
  = STCollective
  | STParallel K.Type
  | STScalarLocal

-- | Phantom region tag for the inner body of 'parForST_', carrying the
-- enclosing collective region @sOuter@ and a rank-2 skolem @sLoc@.
data ParReg (sOuter :: K.Type) (sLoc :: K.Type)

-- | Permission to read a 'TRef' from region @sRef@ while executing in
-- @(scope, sCur)@: own-region refs are always readable, and outer collective
-- refs are read-only inside 'parForST_'.
class STCanReadRef (scope :: STScope) (sCur :: K.Type) (sRef :: K.Type)

instance {-# OVERLAPPING #-} STCanReadRef scope s s

instance STCanReadRef ('STParallel sOuter) (ParReg sOuter sLoc) sOuter

-- | Permission to write a 'TRef' from region @sRef@ while executing in
-- @(scope, sCur)@: only own-region refs are writable; writing an outer 'TRef'
-- inside 'parForST_' is a compile-time 'TypeError'.
class STCanWriteRef (scope :: STScope) (sCur :: K.Type) (sRef :: K.Type)

instance {-# OVERLAPPING #-} STCanWriteRef scope s s

instance
  ( TypeError
      ( 'Text "Cannot write to an outer TRef inside parForST_."
          ':$$: 'Text "Outer TRefs are read-only in parallel loops to prevent data races and divergent collective control flow."
          ':$$: 'Text "Allocate a loop-local TRef with newTRef inside parForST_, or use reduceST / writeMTab on disjoint indices."
      )
  ) =>
  STCanWriteRef ('STParallel sOuter) (ParReg sOuter sLoc) sOuter

-- | Permission to allocate a new 'MTab' in @scope@: allowed in collective
-- 'TensorST' and element-local 'TensorScalarST', statically disallowed inside
-- 'parForST_'.
type family STCanAllocMTab (scope :: STScope) :: K.Constraint where
  STCanAllocMTab 'STCollective = ()
  STCanAllocMTab 'STScalarLocal = ()
  STCanAllocMTab ('STParallel _) =
    TypeError
      ( 'Text "Cannot allocate a new MTab with newMTab inside parForST_."
          ':$$: 'Text "Allocate MTabs in the enclosing TensorST scope before entering parForST_."
      )

-- | Permission to read or write an 'MTab' from region @sTab@ while executing
-- in @(scope, sCur)@: own-region 'MTab's and enclosing outer 'MTab's (under
-- disjoint-index writes inside 'parForST_') are accessible.
class STCanAccessMTab (scope :: STScope) (sCur :: K.Type) (sTab :: K.Type)

instance {-# OVERLAPPING #-} STCanAccessMTab scope s s

instance STCanAccessMTab ('STParallel sOuter) (ParReg sOuter sLoc) sOuter

newtype TRef s (a :: K.Type) = TRef {unTRef :: Int}

data MTab s (i :: IxKind) (a :: K.Type) = MTab
  { mtabId :: !Int,
    mtabShape :: !(SIx i)
  }

data STBuildState (n :: S) = STBuildState
  { sbScope :: !(Scope n),
    sbRevStmts :: ![STStmt n]
  }

newtype TensorSTM (scope :: STScope) (s :: K.Type) a = TensorSTM
  { unTensorSTM :: forall n. (Distinct n) => State (STBuildState n) a
  }

instance Functor (TensorSTM scope s) where
  fmap f (TensorSTM m) = TensorSTM (fmap f m)

instance Applicative (TensorSTM scope s) where
  pure x = TensorSTM (pure x)
  TensorSTM mf <*> TensorSTM mx = TensorSTM (mf <*> mx)

instance Monad (TensorSTM scope s) where
  TensorSTM m >>= k = TensorSTM (m >>= \a -> unTensorSTM (k a))

-- | Grid-wide collective locally stateful tensor builder.
type TensorST s = TensorSTM 'STCollective s

-- | Per-iteration parallel loop body inside 'parForST_'.
type TensorParST sOuter sLoc = TensorSTM ('STParallel sOuter) (ParReg sOuter sLoc)

-- | Element-local sequential stateful builder inside 'runTensorSTScalar'.
type TensorScalarST s = TensorSTM 'STScalarLocal s

emitSTM :: STStmt n -> State (STBuildState n) ()
emitSTM stm = modify' (\st -> st {sbRevStmts = stm : sbRevStmts st})

allocNameM :: State (STBuildState n) (Name r n)
allocNameM = do
  sc <- gets sbScope
  let (nm, sc') = unsafeFreshBinderIn sc
  modify' (\st -> st {sbScope = sc'})
  pure nm

newTRef :: (TensorScalar a) => Expr a -> TensorSTM scope s (TRef s a)
newTRef e = TensorSTM $ do
  sc <- gets sbScope
  let rhs = unExpr e sc
  rid <- allocNameM
  emitSTM (STNewRef rid rhs)
  pure (TRef (nameId rid))

readTRef :: forall a scope s sRef. (TensorScalar a, STCanReadRef scope s sRef) => TRef sRef a -> TensorSTM scope s (Expr a)
readTRef (TRef rid) = TensorSTM $ do
  snapId <- allocNameM
  emitSTM (STNewRef snapId (mkReadSTRef @a (unsafeNameInScope rid)))
  pure (mkExprOpen (\sc -> mkReadSTRef (mkHOASName snapId sc)))

-- | Live (non-snapshotting) read of a 'TRef' inside 'TensorSTM', safe inside
-- 'whileST' predicates and repeated reads without allocating snapshot refs.
peekTRef :: forall a s. (TensorScalar a) => TRef s a -> Expr a
peekTRef (TRef rid) = mkExprOpen (\sc -> mkReadSTRef (mkHOASName (unsafeNameInScope rid) sc))

writeTRef :: (TensorScalar a, STCanWriteRef scope s sRef) => TRef sRef a -> Expr a -> TensorSTM scope s ()
writeTRef (TRef rid) e = TensorSTM $ do
  sc <- gets sbScope
  emitSTM (STWriteRef (unsafeNameInScope rid) (unExpr e sc))

modifyTRef :: (TensorScalar a, STCanReadRef scope s sRef, STCanWriteRef scope s sRef) => TRef sRef a -> (Expr a -> Expr a) -> TensorSTM scope s ()
modifyTRef ref f = do
  v <- readTRef ref
  writeTRef ref (f v)

newMTab :: (TensorScalar a, STCanAllocMTab scope) => Tab i (Expr a) -> TensorSTM scope s (MTab s i a)
newMTab tab = TensorSTM $ do
  sc <- gets sbScope
  let node = unTNode (materialize tab) sc
  tid <- allocNameM
  emitSTM (STNewMTab tid (tabShape tab) node)
  pure (MTab (nameId tid) (tabShape tab))

readMTab :: forall a scope s sTab i. (TensorScalar a, STCanAccessMTab scope s sTab) => MTab sTab i a -> IxExpr i -> TensorSTM scope s (Expr a)
readMTab (MTab tid sh) ix = TensorSTM $ do
  sc <- gets sbScope
  let rIx = evalIxExpr sc ix
  snapId <- allocNameM
  emitSTM (STNewRef snapId (mkReadMTab @i @a (unsafeNameInScope tid) sh rIx))
  pure (mkExprOpen (\scUse -> mkReadSTRef (mkHOASName snapId scUse)))

-- | Live read-only 'Tab' view over a mutable 'MTab' inside 'TensorSTM',
-- allowing pure index-first 'Tab' expressions to read live mutable buffers.
liveMTab :: forall a s i. (TensorScalar a) => MTab s i a -> Tab i (Expr a)
liveMTab (MTab tid sh) =
  Tab
    sh
    (\ix -> mkExprOpen (\sc -> mkReadMTab (mkHOASName (unsafeNameInScope tid) sc) sh (evalIxExpr sc ix)))

writeMTab :: (TensorScalar a, STCanAccessMTab scope s sTab) => MTab sTab i a -> IxExpr i -> Expr a -> TensorSTM scope s ()
writeMTab (MTab tid sh) ix val = TensorSTM $ do
  sc <- gets sbScope
  emitSTM (STWriteMTab (unsafeNameInScope tid) sh (evalIxExpr sc ix) (unExpr val sc))

-- | Capture a handle to the final frozen table returned by 'runTensorST'.
freezeMTab :: MTab s i a -> TensorST s (MTab s i a)
freezeMTab = pure

forST_ :: forall i scope s. (IxSet i) => (IxExpr i -> TensorSTM scope s ()) -> TensorSTM scope s ()
forST_ bodyFn = TensorSTM $ do
  let sh = six @i
  st0 <- gets id
  withFresh (sbScope st0) $ \b scInner -> do
    let (_, st1) = runState (unTensorSTM (bodyFn (ixExprFromVar (nameOf b) sh))) (STBuildState scInner [])
    modify' (\st -> st {sbScope = unsafeAdvanceScope (sbScope st) (scopeNext (sbScope st1))})
    emitSTM (STFor sh b (reverse (sbRevStmts st1)))

parForST_ :: forall i s. (IxSet i) => (forall sLoc. IxExpr i -> TensorParST s sLoc ()) -> TensorST s ()
parForST_ bodyFn = TensorSTM $ do
  let sh = six @i
  st0 <- gets id
  withFresh (sbScope st0) $ \b scInner -> do
    let (_, st1) = runState (unTensorSTM (bodyFn (ixExprFromVar (nameOf b) sh))) (STBuildState scInner [])
    modify' (\st -> st {sbScope = unsafeAdvanceScope (sbScope st) (scopeNext (sbScope st1))})
    emitSTM (STParFor sh b (reverse (sbRevStmts st1)))

reduceST ::
  forall m i s.
  (IxSet i, Monoid m, TensorCarrier m) =>
  TRef s (TensorStorage m) ->
  (IxExpr i -> m) ->
  TensorST s ()
reduceST (TRef rid) bodyFn = TensorSTM $ do
  let sh = six @i
  sc <- gets sbScope
  withFresh sc $ \b scInner -> do
    let bodyE = unExpr (toStorageExpr (bodyFn (ixExprFromVar (nameOf b) sh))) scInner
    modify' (\st -> st {sbScope = unsafeAdvanceScope (sbScope st) (scopeNext scInner)})
    emitSTM (STReduce (reifyMonoid @m) sh b bodyE (unsafeNameInScope rid))

sumST ::
  forall i a s.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  TRef s a ->
  (IxExpr i -> Expr a) ->
  TensorST s ()
sumST ref bodyFn = reduceST ref (Sum . bodyFn)

-- | 2D strided sub-matrix view into a mutable 'MTab' inside 'TensorST'.
data STSlice s (a :: K.Type) = STSlice
  { stSliceTabId :: !Int,
    stSliceRowOff :: !(Expr Int64),
    stSliceColOff :: !(Expr Int64),
    stSliceRows :: !(Expr Int64),
    stSliceCols :: !(Expr Int64),
    stSliceRowStride :: !(Expr Int64),
    stSliceOp :: !STSliceOp
  }

mtabSlice2D ::
  MTab s (IxProd r c) a ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Int64 ->
  Expr Int64 ->
  STSliceOp ->
  STSlice s a
mtabSlice2D (MTab tid _) = STSlice tid

contractUpdateST ::
  forall sr a s.
  (TensorSemiring sr a) =>
  Proxy sr ->
  STUpdateMode ->
  STSlice s a ->
  STSlice s a ->
  STSlice s a ->
  STTriMask ->
  TensorST s ()
contractUpdateST _ mode sA sB sC tri = TensorSTM $ do
  sc <- gets sbScope
  let toRaw s =
        STMTabSlice
          { smsTabId = unsafeNameInScope (stSliceTabId s),
            smsRowOff = unExpr (stSliceRowOff s) sc,
            smsColOff = unExpr (stSliceColOff s) sc,
            smsRows = unExpr (stSliceRows s) sc,
            smsCols = unExpr (stSliceCols s) sc,
            smsRowStride = unExpr (stSliceRowStride s) sc,
            smsOp = stSliceOp s
          }
  emitSTM (STContractUpdate (someSemiring @sr @a) mode (toRaw sA) (toRaw sB) (toRaw sC) tri)

whileST :: Expr Bool -> TensorSTM scope s () -> TensorSTM scope s ()
whileST cond body = TensorSTM $ do
  st0 <- gets id
  let condE = unExpr cond (sbScope st0)
      (_, st1) = runState (unTensorSTM body) st0 {sbRevStmts = []}
  modify' (\st -> st {sbScope = sbScope st1})
  emitSTM (STWhile condE (reverse (sbRevStmts st1)))

whileSTM :: TensorSTM scope s (Expr Bool) -> TensorSTM scope s () -> TensorSTM scope s ()
whileSTM condAct body = do
  condRef <- newTRef (ExprConst (mkLit True))
  c0 <- condAct
  writeTRef condRef c0
  whileST (peekTRef condRef) $ do
    body
    cNext <- condAct
    writeTRef condRef cNext

whenST :: Expr Bool -> TensorSTM scope s () -> TensorSTM scope s ()
whenST cond body = TensorSTM $ do
  st0 <- gets id
  let condE = unExpr cond (sbScope st0)
      (_, st1) = runState (unTensorSTM body) st0 {sbRevStmts = []}
  modify' (\st -> st {sbScope = sbScope st1})
  emitSTM (STWhen condE (reverse (sbRevStmts st1)))

runTensorST ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  (forall s. TensorST s (MTab s i a)) ->
  Tab i (Expr a)
runTensorST act =
  let tn = TNode $ \sc ->
        withOpenedScope sc $ \scBlock ->
          let initSt = STBuildState {sbScope = scBlock, sbRevStmts = []}
              (MTab resId sh, finalSt) = runState (unTensorSTM act) initSt
              prog = STProgram (reverse (sbRevStmts finalSt)) (unsafeNameInScope resId)
           in mkRunST sh prog
   in fromNode (either liftRawNode id (memoClosedNode tn))

runTensorST2 ::
  forall i1 a1 i2 a2.
  (IxSet i1, TensorScalar a1, IxSet i2, TensorScalar a2) =>
  (forall s. TensorST s (MTab s i1 a1, MTab s i2 a2)) ->
  (Tab i1 (Expr a1), Tab i2 (Expr a2))
runTensorST2 act =
  let buildCall :: forall n. (Distinct n) => Scope n -> STMultiCall n '[ '(i1, a1), '(i2, a2)]
      buildCall sc =
        withOpenedScope sc $ \scBlock ->
          let initSt = STBuildState {sbScope = scBlock, sbRevStmts = []}
              ((MTab id1 sh1, MTab id2 sh2), finalSt) = runState (unTensorSTM act) initSt
              outs = STOCons sh1 (unsafeNameInScope id1) (STOCons sh2 (unsafeNameInScope id2) STONil)
           in mkSTMultiCall (reverse (sbRevStmts finalSt)) outs
      tn1 = TNode $ \sc -> mkRunSTOut (buildCall sc) OZ
      secondOutProxy :: STOutSpecs l ('(p1, b1) ': '(p2, b2) ': rest) -> Proxy b2
      secondOutProxy _ = Proxy
      eqProxy :: forall x y. (Typeable x, Typeable y) => Proxy x -> Proxy y -> Maybe (x :~: y)
      eqProxy _ _ = eqT
   in case memoClosedNode tn1 of
        Left raw1@(NRunSTOut _ call0@(STMultiCall _ _ outs) OZ) ->
          case outs of
            STOCons _ _ (STOCons sh2' _ STONil)
              | Just Refl <- eqSIx (six @i2) sh2',
                Just Refl <- eqProxy (Proxy @a2) (secondOutProxy outs) ->
                  (fromNode (liftRawNode raw1), fromNode (liftRawNode (mkRunSTOut call0 (OS OZ))))
            _ ->
              let call1 = buildCall emptyScope
               in (fromNode (liftRawNode (mkRunSTOut call1 OZ)), fromNode (liftRawNode (mkRunSTOut call1 (OS OZ))))
        Left _ ->
          let call1 = buildCall emptyScope
           in (fromNode (liftRawNode (mkRunSTOut call1 OZ)), fromNode (liftRawNode (mkRunSTOut call1 (OS OZ))))
        Right _ ->
          let tn1' = TNode $ \sc -> mkRunSTOut (buildCall sc) OZ
              tn2' = TNode $ \sc -> mkRunSTOut (buildCall sc) (OS OZ)
           in (fromNode tn1', fromNode tn2')

runTensorSTScalar ::
  forall a.
  (TensorScalar a) =>
  (forall s. TensorScalarST s (Expr a)) ->
  Expr a
runTensorSTScalar act =
  mkExprOpen $ \sc ->
    withOpenedScope sc $ \scBlock ->
      let initSt = STBuildState {sbScope = scBlock, sbRevStmts = []}
          (resE, finalSt) = runState (unTensorSTM act) initSt
          prog = STProgram (reverse (sbRevStmts finalSt)) (RawExprS (unExpr resE (sbScope finalSt)))
       in mkRunSTScalar prog

--------------------------------------------------------------------------------
-- 2. Dex-Style Commutative-Monoid Accumulator (`AccumM`)
--------------------------------------------------------------------------------

data AccumRef s (m :: K.Type) (i :: IxKind) = AccumRef
  { accRefShape :: !(SIx i)
  }

data AccumBuildState (n :: S) i a = AccumBuildState
  { abScope :: !(Scope n),
    abRevStmts :: ![AccumStmt n i a]
  }

newtype AccumM s (m :: K.Type) (i :: IxKind) r = AccumM
  { unAccumM :: forall n. (Distinct n) => State (AccumBuildState n i (TensorStorage m)) r
  }

instance Functor (AccumM s m i) where
  fmap f (AccumM act) = AccumM (fmap f act)

instance Applicative (AccumM s m i) where
  pure x = AccumM (pure x)
  AccumM mf <*> AccumM mx = AccumM (mf <*> mx)

instance Monad (AccumM s m i) where
  AccumM m >>= k = AccumM (m >>= \a -> unAccumM (k a))

emitAccumM :: AccumStmt n i a -> State (AccumBuildState n i a) ()
emitAccumM stm = modify' (\st -> st {abRevStmts = stm : abRevStmts st})

accumWrite :: (TensorCarrier m) => AccumRef s m i -> IxExpr i -> m -> AccumM s m i ()
accumWrite _ ix val = AccumM $ do
  sc <- gets abScope
  emitAccumM (AccumWrite (evalIxExpr sc ix) (unExpr (toStorageExpr val) sc))

parForAccum :: forall j s m i. (IxSet j) => (IxExpr j -> AccumM s m i ()) -> AccumM s m i ()
parForAccum bodyFn = AccumM $ do
  let sh = six @j
  st0 <- gets id
  withFresh (abScope st0) $ \b scInner -> do
    let st1 = execState (unAccumM (bodyFn (ixExprFromVar (nameOf b) sh))) (AccumBuildState scInner [])
    modify' (\st -> st {abScope = unsafeAdvanceScope (abScope st) (scopeNext (abScope st1))})
    emitAccumM (AccumParFor sh b (reverse (abRevStmts st1)))

whenAccum :: Expr Bool -> AccumM s m i () -> AccumM s m i ()
whenAccum cond body = AccumM $ do
  st0 <- gets id
  let condE = unExpr cond (abScope st0)
      st1 = execState (unAccumM body) st0 {abRevStmts = []}
  modify' (\st -> st {abScope = abScope st1})
  emitAccumM (AccumWhen condE (reverse (abRevStmts st1)))

runAccumNode ::
  forall m i.
  (IxSet i, CommutativeMonoid m, TensorCarrier m) =>
  (forall s. AccumRef s m i -> AccumM s m i ()) ->
  TNode i (TensorStorage m)
runAccumNode bodyFn = TNode $ \sc ->
  let sh = six @i
      ref = AccumRef sh
      initSt = AccumBuildState {abScope = sc, abRevStmts = []}
      finalSt = execState (unAccumM (bodyFn ref)) initSt
      prog = AccumProgram (reverse (abRevStmts finalSt))
   in mkRunAccum (reifyMonoid @m) sh prog

runAccum ::
  forall m i.
  (IxSet i, CommutativeMonoid m, TensorCarrier m) =>
  (forall s. AccumRef s m i -> AccumM s m i ()) ->
  Tab i m
runAccum f = fmap fromStorageExpr (fromNode (runAccumNode f))

-- | Convenience wrapper for additive 'runAccum' over @Sum (Expr a)@, returning
-- the unwrapped @Tab i (Expr a)@.
runAccumAdd ::
  forall i a.
  (IxSet i, TensorScalar a, Num a, Show a) =>
  (forall s. AccumRef s (Sum (Expr a)) i -> AccumM s (Sum (Expr a)) i ()) ->
  Tab i (Expr a)
runAccumAdd f = fmap getSum (runAccum f)
