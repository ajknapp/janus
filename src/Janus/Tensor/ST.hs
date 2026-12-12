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
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    Expr (..),
    IxExpr (..),
    RawExpr (..),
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
    fromNode,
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

data STBuildState = STBuildState
  { sbNextId :: !Int,
    sbNextVar :: !Int,
    sbRevStmts :: ![STStmt]
  }

newtype TensorSTM (scope :: STScope) (s :: K.Type) a = TensorSTM {unTensorSTM :: State STBuildState a}
  deriving newtype (Functor, Applicative, Monad)

-- | Grid-wide collective locally stateful tensor builder.
type TensorST s = TensorSTM 'STCollective s

-- | Per-iteration parallel loop body inside 'parForST_'.
type TensorParST sOuter sLoc = TensorSTM ('STParallel sOuter) (ParReg sOuter sLoc)

-- | Element-local sequential stateful builder inside 'runTensorSTScalar'.
type TensorScalarST s = TensorSTM 'STScalarLocal s

emitST :: STStmt -> TensorSTM scope s ()
emitST stm = TensorSTM $ modify' (\st -> st {sbRevStmts = stm : sbRevStmts st})

allocSTId :: TensorSTM scope s Int
allocSTId = TensorSTM $ do
  i <- gets sbNextId
  v <- gets sbNextVar
  modify' (\st -> st {sbNextId = i + 1, sbNextVar = v + 1})
  pure i

allocSTVar :: TensorSTM scope s Int
allocSTVar = TensorSTM $ do
  v <- gets sbNextVar
  modify' (\st -> st {sbNextVar = v + 1})
  pure v

currentSTVar :: TensorSTM scope s Int
currentSTVar = TensorSTM (gets sbNextVar)

newTRef :: (TensorScalar a) => Expr a -> TensorSTM scope s (TRef s a)
newTRef e = do
  rid <- allocSTId
  lvl <- currentSTVar
  emitST (STNewRef rid (unExpr e lvl))
  pure (TRef rid)

readTRef :: forall a scope s sRef. (TensorScalar a, STCanReadRef scope s sRef) => TRef sRef a -> TensorSTM scope s (Expr a)
readTRef (TRef rid) = do
  snapId <- allocSTId
  emitST (STNewRef snapId (mkReadSTRef rid :: RawExpr a))
  pure $ ExprConst $ mkReadSTRef snapId

-- | Live (non-snapshotting) read of a 'TRef' inside 'TensorSTM', safe inside
-- 'whileST' predicates and repeated reads without allocating snapshot refs.
peekTRef :: forall a s. (TensorScalar a) => TRef s a -> Expr a
peekTRef (TRef rid) = ExprConst (mkReadSTRef rid)

writeTRef :: (TensorScalar a, STCanWriteRef scope s sRef) => TRef sRef a -> Expr a -> TensorSTM scope s ()
writeTRef (TRef rid) e = do
  lvl <- currentSTVar
  emitST (STWriteRef rid (unExpr e lvl))

modifyTRef :: (TensorScalar a, STCanReadRef scope s sRef, STCanWriteRef scope s sRef) => TRef sRef a -> (Expr a -> Expr a) -> TensorSTM scope s ()
modifyTRef ref f = do
  v <- readTRef ref
  writeTRef ref (f v)

newMTab :: (TensorScalar a, STCanAllocMTab scope) => Tab i (Expr a) -> TensorSTM scope s (MTab s i a)
newMTab tab = do
  tid <- allocSTId
  lvl <- currentSTVar
  let node = unTNode (materialize tab) lvl
  emitST (STNewMTab tid (tabShape tab) node)
  pure (MTab tid (tabShape tab))

readMTab :: forall a scope s sTab i. (TensorScalar a, STCanAccessMTab scope s sTab) => MTab sTab i a -> IxExpr i -> TensorSTM scope s (Expr a)
readMTab (MTab tid sh) ix = do
  snapId <- allocSTId
  emitST (STNewRef snapId (mkReadMTab tid sh ix :: RawExpr a))
  pure $ ExprConst $ mkReadSTRef snapId

-- | Live read-only 'Tab' view over a mutable 'MTab' inside 'TensorSTM',
-- allowing pure index-first 'Tab' expressions to read live mutable buffers.
liveMTab :: forall a s i. (TensorScalar a) => MTab s i a -> Tab i (Expr a)
liveMTab (MTab tid sh) =
  Tab
    sh
    (\ix -> ExprConst (mkReadMTab tid sh ix))

writeMTab :: (TensorScalar a, STCanAccessMTab scope s sTab) => MTab sTab i a -> IxExpr i -> Expr a -> TensorSTM scope s ()
writeMTab (MTab tid sh) ix val = do
  lvl <- currentSTVar
  emitST (STWriteMTab tid sh ix (unExpr val lvl))

-- | Capture a handle to the final frozen table returned by 'runTensorST'.
freezeMTab :: MTab s i a -> TensorST s (MTab s i a)
freezeMTab = pure

forST_ :: forall i scope s. (IxSet i) => (IxExpr i -> TensorSTM scope s ()) -> TensorSTM scope s ()
forST_ bodyFn = do
  v <- allocSTVar
  let sh = six @i
  st0 <- TensorSTM $ gets id
  let (_, st1) = runState (unTensorSTM (bodyFn (RIxVar v sh))) st0 {sbRevStmts = []}
  TensorSTM $ modify' (\st -> st {sbNextId = sbNextId st1, sbNextVar = sbNextVar st1})
  emitST (STFor sh v (reverse (sbRevStmts st1)))

-- | Grid-wide data-parallel loop over disjoint iterations inside collective
-- 'TensorST'. The loop body runs in rank-2 'TensorParST': outer 'TRef's are
-- read-only, local 'TRef's are private per iteration, 'newMTab' and nested
-- collectives are statically disallowed, and writes to outer 'MTab's must
-- target disjoint indices across iterations.
parForST_ :: forall i s. (IxSet i) => (forall sLoc. IxExpr i -> TensorParST s sLoc ()) -> TensorST s ()
parForST_ bodyFn = do
  v <- allocSTVar
  let sh = six @i
  st0 <- TensorSTM $ gets id
  let (_, st1) = runState (unTensorSTM (bodyFn (RIxVar v sh))) st0 {sbRevStmts = []}
  TensorSTM $ modify' (\st -> st {sbNextId = sbNextId st1, sbNextVar = sbNextVar st1})
  emitST (STParFor sh v (reverse (sbRevStmts st1)))

-- | Parallel monoid reduction over @i@ writing the finalized result into an
-- existing 'TRef' inside 'TensorST' (SIMD horizontal reduction on CPU;
-- cooperative warp\/block reduction on CUDA).
reduceST ::
  forall m i s.
  (IxSet i, Monoid m, TensorCarrier m) =>
  TRef s (TensorStorage m) ->
  (IxExpr i -> m) ->
  TensorST s ()
reduceST (TRef rid) bodyFn = do
  v <- allocSTVar
  let sh = six @i
      bodyE = unExpr (toStorageExpr (bodyFn (RIxVar v sh))) (v + 1)
  emitST (STReduce (reifyMonoid @m) sh v bodyE rid)

-- | Convenience wrapper for additive 'reduceST' via 'Data.Monoid.Sum'.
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

-- | Construct a 2D strided sub-matrix slice over an @MTab s (IxProd r c) a@.
mtabSlice2D ::
  MTab s (IxProd r c) a ->
  Expr Int64 -> -- row offset
  Expr Int64 -> -- col offset
  Expr Int64 -> -- logical rows (after op)
  Expr Int64 -> -- logical cols (after op)
  Expr Int64 -> -- physical row stride (lda)
  STSliceOp ->
  STSlice s a
mtabSlice2D (MTab tid _) = STSlice tid

-- | In-place strided 2D sub-matrix contraction update inside 'TensorST':
-- @C {:=, +=, -=} op(A) * op(B)@ with optional triangular mask, dispatching
-- directly to BLIS-3 SIMD (CPU) and cooperative tiled GEMM (CUDA).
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
contractUpdateST _ mode sA sB sC tri = do
  lvl <- currentSTVar
  let toRaw s =
        STMTabSlice
          { smsTabId = stSliceTabId s,
            smsRowOff = unExpr (stSliceRowOff s) lvl,
            smsColOff = unExpr (stSliceColOff s) lvl,
            smsRows = unExpr (stSliceRows s) lvl,
            smsCols = unExpr (stSliceCols s) lvl,
            smsRowStride = unExpr (stSliceRowStride s) lvl,
            smsOp = stSliceOp s
          }
  emitST (STContractUpdate (someSemiring @sr @a) mode (toRaw sA) (toRaw sB) (toRaw sC) tri)

whileST :: Expr Bool -> TensorSTM scope s () -> TensorSTM scope s ()
whileST cond body = do
  lvl <- currentSTVar
  st0 <- TensorSTM $ gets id
  let (_, st1) = runState (unTensorSTM body) st0 {sbRevStmts = []}
  TensorSTM $ modify' (\st -> st {sbNextId = sbNextId st1, sbNextVar = sbNextVar st1})
  emitST (STWhile (unExpr cond lvl) (reverse (sbRevStmts st1)))

-- | Monadic-predicate while loop: evaluates @condAct@ before every iteration
-- (so ordinary 'readTRef' and 'readMTab' work naturally in loop conditions).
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
whenST cond body = do
  lvl <- currentSTVar
  st0 <- TensorSTM $ gets id
  let (_, st1) = runState (unTensorSTM body) st0 {sbRevStmts = []}
  TensorSTM $ modify' (\st -> st {sbNextId = sbNextId st1, sbNextVar = sbNextVar st1})
  emitST (STWhen (unExpr cond lvl) (reverse (sbRevStmts st1)))

-- | Execute a rank-2 locally stateful computation returning a pure immutable
-- table @Tab i (Expr a)@. The region skolem @s@ prevents any 'TRef' or 'MTab'
-- from escaping.
runTensorST ::
  forall i a.
  (IxSet i, TensorScalar a) =>
  (forall s. TensorST s (MTab s i a)) ->
  Tab i (Expr a)
runTensorST act =
  let tn = TNode $ \lvl ->
        let initSt = STBuildState {sbNextId = lvl * 65536, sbNextVar = lvl, sbRevStmts = []}
            (MTab resId sh, finalSt) = runState (unTensorSTM act) initSt
            prog = STProgram {stStmts = reverse (sbRevStmts finalSt), stResult = resId}
         in mkRunST sh prog
   in fromNode (either liftRawNode TNode (memoClosedNode tn))

-- | Execute a rank-2 locally stateful computation returning TWO pure immutable
-- tables @(Tab i1 (Expr a1), Tab i2 (Expr a2))@ from a SINGLE shared
-- 'STMultiCall' execution (e.g., @(LU, perm)@ or @(w, Q)@).
runTensorST2 ::
  forall i1 a1 i2 a2.
  (IxSet i1, TensorScalar a1, IxSet i2, TensorScalar a2) =>
  (forall s. TensorST s (MTab s i1 a1, MTab s i2 a2)) ->
  (Tab i1 (Expr a1), Tab i2 (Expr a2))
runTensorST2 act =
  let buildCall lvl =
        let initSt = STBuildState {sbNextId = lvl * 65536, sbNextVar = lvl, sbRevStmts = []}
            ((MTab id1 sh1, MTab id2 sh2), finalSt) = runState (unTensorSTM act) initSt
            outs = STOCons sh1 id1 (STOCons sh2 id2 STONil)
         in mkSTMultiCall (reverse (sbRevStmts finalSt)) outs
      -- Bucket open call levels to a shared canonical stride > lvl so both
      -- outputs produce identical internal ST variable IDs (and share one
      -- smcDigest) even when forced at slightly different binder depths.
      openBase lvl = ((lvl `div` 4096) + 1) * 4096
      tn1 = TNode $ \lvl -> mkRunSTOut (buildCall lvl) OZ
      secondOutProxy :: STOutSpecs ('(p1, b1) ': '(p2, b2) ': rest) -> Proxy b2
      secondOutProxy _ = Proxy
      eqProxy :: forall x y. (Typeable x, Typeable y) => Proxy x -> Proxy y -> Maybe (x :~: y)
      eqProxy _ _ = eqT
   in case memoClosedNode tn1 of
        Left raw1@(NRunSTOut _ call0 OZ) ->
          case smcOuts call0 of
            outs@(STOCons _ _ (STOCons sh2' _ STONil))
              | Just Refl <- eqSIx (six @i2) sh2',
                Just Refl <- eqProxy (Proxy @a2) (secondOutProxy outs) ->
                  (fromNode (liftRawNode raw1), fromNode (liftRawNode (mkRunSTOut call0 (OS OZ))))
            _ ->
              let call1 = buildCall 1000000
               in (fromNode (liftRawNode (mkRunSTOut call1 OZ)), fromNode (liftRawNode (mkRunSTOut call1 (OS OZ))))
        Left _ ->
          let call1 = buildCall 1000000
           in (fromNode (liftRawNode (mkRunSTOut call1 OZ)), fromNode (liftRawNode (mkRunSTOut call1 (OS OZ))))
        Right _ ->
          let tn1' = TNode $ \lvl -> mkRunSTOut (buildCall (openBase lvl)) OZ
              tn2' = TNode $ \lvl -> mkRunSTOut (buildCall (openBase lvl)) (OS OZ)
           in (fromNode tn1', fromNode tn2')

-- | Execute a rank-2 locally stateful element-local computation returning a pure
-- scalar 'Expr a'. Collective parallel ops ('parForST_', 'reduceST',
-- 'contractUpdateST') are statically disallowed inside 'TensorScalarST'.
runTensorSTScalar ::
  forall a.
  (TensorScalar a) =>
  (forall s. TensorScalarST s (Expr a)) ->
  Expr a
runTensorSTScalar act =
  mkExprOpen $ \lvl ->
    let initSt = STBuildState {sbNextId = lvl * 65536, sbNextVar = lvl, sbRevStmts = []}
        (resE, finalSt) = runState (unTensorSTM act) initSt
        prog = STProgram {stStmts = reverse (sbRevStmts finalSt), stResult = unExpr resE (sbNextVar finalSt)}
     in mkRunSTScalar prog

--------------------------------------------------------------------------------
-- 2. Dex-Style Commutative-Monoid Accumulator (`AccumM`)
--------------------------------------------------------------------------------

data AccumRef s (m :: K.Type) (i :: IxKind) = AccumRef
  { accRefShape :: !(SIx i)
  }

data AccumBuildState i a = AccumBuildState
  { abNextVar :: !Int,
    abRevStmts :: ![AccumStmt i a]
  }

newtype AccumM s (m :: K.Type) (i :: IxKind) r = AccumM
  { unAccumM :: State (AccumBuildState i (TensorStorage m)) r
  }
  deriving newtype (Functor, Applicative, Monad)

emitAccum :: AccumStmt i (TensorStorage m) -> AccumM s m i ()
emitAccum stm = AccumM $ modify' (\st -> st {abRevStmts = stm : abRevStmts st})

accumWrite :: (TensorCarrier m) => AccumRef s m i -> IxExpr i -> m -> AccumM s m i ()
accumWrite _ ix val = do
  lvl <- AccumM (gets abNextVar)
  emitAccum (AccumWrite ix (unExpr (toStorageExpr val) lvl))

parForAccum :: forall j s m i. (IxSet j) => (IxExpr j -> AccumM s m i ()) -> AccumM s m i ()
parForAccum bodyFn = do
  st0 <- AccumM (gets id)
  let v = abNextVar st0
      sh = six @j
      st1 = execState (unAccumM (bodyFn (RIxVar v sh))) st0 {abNextVar = v + 1, abRevStmts = []}
  AccumM $ modify' (\st -> st {abNextVar = abNextVar st1})
  emitAccum (AccumParFor sh v (reverse (abRevStmts st1)))

whenAccum :: Expr Bool -> AccumM s m i () -> AccumM s m i ()
whenAccum cond body = do
  st0 <- AccumM (gets id)
  let st1 = execState (unAccumM body) st0 {abRevStmts = []}
  AccumM $ modify' (\st -> st {abNextVar = abNextVar st1})
  emitAccum (AccumWhen (unExpr cond (abNextVar st0)) (reverse (abRevStmts st1)))

runAccumNode ::
  forall m i.
  (IxSet i, CommutativeMonoid m, TensorCarrier m) =>
  (forall s. AccumRef s m i -> AccumM s m i ()) ->
  TNode i (TensorStorage m)
runAccumNode bodyFn = TNode $ \lvl ->
  let sh = six @i
      ref = AccumRef sh
      initSt = AccumBuildState {abNextVar = lvl, abRevStmts = []}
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
