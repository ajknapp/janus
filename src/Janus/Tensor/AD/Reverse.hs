{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Reverse-mode automatic differentiation for @Janus.Tensor@ following
-- Wang et al., /Demystifying Differentiable Programming: Shift\/Reset the
-- Penultimate Backpropagator/ (<https://arxiv.org/abs/1803.10228>):
--
-- 1. **Delimited-continuation monad transformer ('RevT') & pure 'ST' monad ('RevM')**:
--    @newtype RevT s m a = RevT (ContT () m a)@ is a genuine 'MonadTrans',
--    and @newtype RevM s a = RevM (RevT s (ST s) a)@ executes staged reverse
--    AD inside pure 'runST' with **zero** @unsafePerformIO@.
-- 2. **Staged whole-tensor IR reverse mode ('vjp', 'grad', 'valueAndGrad',
--    'jacobianRev', plus joint multi-output runners)**: differentiates plain
--    pure @Tab@ / @Expr@ functions across EVERY construct in @Janus.Tensor.IR@
--    — 'NFor', 'NReindex', 'EReduce', parallel Kogge-Stone 'NAssocScan',
--    'NScan' (with @O(sqrt T)@ 'checkpointScanIx'), 'NScatter', 'AccumM'
--    (Dex @for@/@accum@ duality), 'TensorST' (taped primal restoration +
--    reverse-order adjoint 'TensorST'), commutative semiring 'NContract'
--    (emitting optimal N-ary adjoint 'NContract's), explicit 'checkpoint'
--    region rematerialization, and custom primitives.
-- 3. **First-class polymorphic value-level 'Rev'**: Wang et al. continuation
--    callbacks with rank-2 @s@-scoped benign tape (inputs strictly forced
--    before recording callbacks so Haskell laziness never inverts topological
--    order), composing freely with 'Dual' and nested 'Rev'.
module Janus.Tensor.AD.Reverse
  ( -- * Delimited-Continuation Reverse AD Monad Transformer (`RevT` & `RevM`)
    RevT (..),
    shiftRevT,
    resetRevT,
    RevM (..),
    liftSTRev,
    shiftRev,
    resetRev,

    -- * Staged Whole-Tensor IR Reverse Mode (Pure `Tab` / `Expr` / HKD Functions)
    vjp,
    vjpF,
    vjpWith,
    vjpWithF,
    vjpScalar,
    vjpScalarF,
    vjpScalarWith,
    grad,
    gradF,
    gradWith,
    gradWithF,
    gradScalar,
    valueAndGrad,
    valueAndGradF,
    valueAndGradWith,
    valueAndGradWithF,
    vjp2,
    grad2,
    jacobianRev,
    jacobianRevF,

    -- * Joint Multi-Output Primal + Gradient Runners (Shared Forward Pass + Checkmate!)
    runValueAndGradIO,
    runValueAndGradC,
    runValueAndGradCUDA,
    runValueAndGradCUDAIO,
    runValueAndGradCUDADejaFu,
    showValueAndGradCUDAWithLaunch,
    runValueAndGradFIO,
    runValueAndGradFC,
    runValueAndGradFCUDA,
    runValueAndGradFCUDAIO,
    runValueAndGradFCUDADejaFu,

    -- * Polymorphic Value-Level `Rev s a` (1803.10228 + Rank-2 Scoped Callbacks)
    Rev (..),
    RevTape,
    revConst,
    gradRev,
    gradRev1,
    gradRevWithStats,
    vjpRev,
    customPrimRevScalar,
    customPrimRev2Scalar,
    customPrimRev,

    -- * Low-Level IR Reverse Transformation
    vjpNodeWith,
    vjpNodeHeteroWith,
    vjpMultiNodeHeteroWith,
    topoNodeCount,
  )
where

import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Control.Monad.State.Strict (State, evalState, evalStateT, execState, get, gets, modify', put, runState)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.Trans.Cont (ContT (..), evalContT)
import qualified Data.ByteString as BS
import Data.Complex (Complex)
import Data.Foldable (toList, traverse_)
import Data.Functor.Product (Product (..))
import Data.HKD (FFunctor (..), FTraversable (..))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import Data.List (partition)
import qualified Data.Map.Strict as Map
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Proxy (..), eqT)
import qualified Data.Vector.Storable as VS
import GHC.TypeNats (SomeNat (..), someNatVal)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Tensor.AD.Algebra
  ( addMonoidSpec,
    commMonoidElementWeight,
    commMonoidIsAdd,
    mulMonoidSpec,
    vjpAssocScanIR,
    vjpContractIR,
    vjpReduceWeightIR,
    vjpScatterWeightsIR,
  )
import Janus.Tensor.AD.Forward
  ( adCollectInputNames,
    adSubstInputs,
    collectInputNamesNode,
    desugarCustomReduceExpr,
    freshADInputName,
    maxSTId,
    mkReadRef,
    replaceNodesByDigest,
    substInputNode,
    substInputNodeHetero,
    substIxVarExpr,
    substScalarVarsInExpr,
  )
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    ADVal (..),
    HostVal (..),
    JacBlock (..),
    JacRow (..),
    adExtractGrads,
    adMkSymbolic,
    adRebuildFromNodes,
    adToNodes,
    adToSomeRawNodes,
    zipWithChecked,
  )
import Janus.Tensor.AD.Types
  ( ADConfig (..),
    ADScalar (..),
    CheckpointAttr (..),
    CustomKernelADRule (..),
    CustomNodeADAttr (..),
    CustomNodeADCall (..),
    CustomScalarADRule (..),
    RawNodeDyn (..),
    SomeRawNodeAny (..),
    addCotRawExpr,
    addCotRawNode,
    addRawExpr,
    addRawNode,
    binOpDeriv1,
    binOpDeriv1Diff,
    checkpointAttrKey,
    conjRawExpr,
    customNodeADKey,
    customNodeAllOutDigests,
    defaultADConfig,
    isCheckpointNode,
    isCotAdditiveScalar,
    isZeroRawExpr,
    isZeroRawNode,
    kernelADRuleKey,
    maxVarInExpr,
    maxVarInIx,
    maxVarInNode,
    mkRematBarrierAttrs,
    mulRawExpr,
    normalizeCustomADNodeWith,
    rawExprToExpr,
    rawNodeToTab,
    rebuildCustomAnnotatedOuts,
    scalarADRuleKey,
    scalarUnOp1,
    subRawExpr,
    tabToRawNode,
    unOpDeriv1,
    unOpDeriv1Diff,
    withDiffScalar,
    withFloatScalar,
    withIxSet,
    zeroRawExpr,
    zeroRawNode,
  )
import Janus.Tensor.Algebra
  ( TensorScalar (..),
  )
import Janus.Tensor.Compile.CSE (cseRawNodeStopAt)
import Janus.Tensor.Compile.Fuse (liftScopedNodes)
import Janus.Tensor.Compile.ILP (SomeRawNode (..))
import Janus.Tensor.Custom (HExprs (..), HShapes (..), KernelPrimSpec (..), ScalarPrimSpec (..), outIdxInt)
import qualified Janus.Tensor.Custom as Custom
import Janus.Tensor.DSL
  ( IxExpr (IxOrd, IxPair, IxUnit),
    forIx,
    inputTab,
    ixOrd,
    ixSizeExpr,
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
    affineScanAttrKey,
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
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    Tab (..),
    buildNode,
    ixExprDigest,
    ixExprShape,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    kernelAllOutDigests,
    mapExpr1,
    mapExpr2,
    materialize,
    mkAnnotateExpr,
    mkAnnotateNode,
    mkBinOp,
    mkCast,
    mkCmp,
    mkGuardedAffine,
    mkMkComplex,
    mkFor,
    mkIf,
    mkImagPart,
    mkIndex,
    mkInput,
    mkIterate,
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
    mkRunSTScalar,
    mkScalarPrim,
    mkSelect,
    mkShapeSize,
    mkUnOp,
    nodeIsClosed,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
    stOutSpecsIds,
    structFieldNameKey,
    structPackFieldsKey,
    unExpr,
    validateSTStmts,
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxAffine (..),
    IxKind (..),
    IxMorph (..),
    IxPrism (..),
    IxSet (..),
    SIx (..),
    SomeSIx (..),
    eqSIx,
    invIso,
    isoDigest,
    morphDst,
    morphSrc,
    prismSrc,
    sixStaticSize,
  )
import Janus.Tensor.Lower.CPU
  ( CompileConfig,
    HostInputMap,
    SomeHostOutput,
    bindHostInput,
    emptyHostInputs,
    evalMultiTensorC,
    evalMultiTensorIO,
    unwrapHostOutput,
  )
import Janus.Backend.C.CUDA.Foreign (CUlaunchConfig)
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig,
    evalMultiTensorCUDA,
    evalMultiTensorCUDADejaFu,
    evalMultiTensorCUDAIO,
    showMultiTensorCUDAWithLaunch,
  )
import Janus.Tensor.Types (lookupPrimAttr)
import System.IO.Unsafe (unsafePerformIO)
import Test.DejaFu.Conc (Condition, Trace)

--------------------------------------------------------------------------------
-- 1. Delimited-Continuation Monad Transformer (`RevT`) & Pure `ST` Monad (`RevM`)
--------------------------------------------------------------------------------

-- | Wang et al. (arXiv:1803.10228) delimited-continuation reverse-mode monad
-- transformer with kind @(Type -> Type) -> Type -> Type@ (@instance MonadTrans (RevT s)@).
newtype RevT s (m :: K.Type -> K.Type) (a :: K.Type) = RevT
  { unRevT :: ContT () m a
  }
  deriving newtype (Functor, Applicative, Monad)

instance MonadTrans (RevT s) where
  lift = RevT . lift

-- | Capture the current delimited continuation in 'RevT' (the @shift@ operator
-- of Wang et al. 1803.10228).
shiftRevT :: ((a -> m ()) -> m ()) -> RevT s m a
shiftRevT f = RevT (ContT f)

-- | Delimit a reverse-mode backpropagation scope in 'RevT' (the @reset@ operator).
resetRevT :: (Monad m) => RevT s m () -> m ()
resetRevT = evalContT . unRevT

-- | Pure 'ST'-backed reverse-mode backpropagation monad (zero @unsafePerformIO@).
newtype RevM s a = RevM
  { unRevM :: RevT s (ST s) a
  }
  deriving newtype (Functor, Applicative, Monad)

liftSTRev :: ST s a -> RevM s a
liftSTRev = RevM . lift

shiftRev :: ((a -> ST s ()) -> ST s ()) -> RevM s a
shiftRev = RevM . shiftRevT

resetRev :: RevM s () -> ST s ()
resetRev = resetRevT . unRevM

--------------------------------------------------------------------------------
-- 2. Staged Whole-Tensor IR Reverse Mode (`vjpNodeWith`, Pure `ST` + `ContT`)
--------------------------------------------------------------------------------

data SomeTopoNodeAny where
  SomeTopoNodeAny :: (TensorScalar b) => !(SIx i) -> !(RawNode i b) -> SomeTopoNodeAny

data SomeAdjRefAny s where
  SomeAdjRefAny :: (TensorScalar b) => !(SIx i) -> !(STRef s [RawNode i b]) -> SomeAdjRefAny s

-- | Collect reachable 'RawNode's across all scalar types in topological order
-- (parents before children) starting from a single root.
collectTopoNodes ::
  forall a i.
  (TensorScalar a) =>
  RawNode i a ->
  [SomeTopoNodeAny]
collectTopoNodes root = collectTopoNodesMulti [SomeRawNodeAny (rawNodeShape root) root]

-- | Collect reachable 'RawNode's across all scalar types in topological order
-- (parents before children) across multiple roots, stopping at
-- 'CheckpointRegion' boundaries so interior activations are rematerialized.
collectTopoNodesMulti ::
  [SomeRawNodeAny] ->
  [SomeTopoNodeAny]
collectTopoNodesMulti roots =
  reverse (snd (execState (mapM_ (\(SomeRawNodeAny _ r) -> visitNode r) roots) (Set.empty, [])))
  where
    visitNode :: forall j b. (TensorScalar b) => RawNode j b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitNode n = do
      let d = rawNodeDigest n
      seen <- gets (Set.member d . fst)
      when (not seen) $ do
        modify' (\(s, acc) -> (Set.insert d s, acc))
        case n of
          NAnnotate _ attrs _
            | Just (AffineScanAttr _ asN bsN) <- lookupPrimAttr affineScanAttrKey attrs ->
                visitNode asN >> visitNode bsN
            | Just (CustomNodeADAttr call _) <- lookupPrimAttr customNodeADKey attrs,
              Just _ <- cnacVJP call ->
                mapM_ (\(SomeRawNodeAny _ dep) -> visitNode dep) (cnacInputs call)
          _ ->
            case isCheckpointNode n of
              Just CheckpointRegion ->
                case n of
                  NAnnotate _ _ inner -> mapM_ (\(SomeTopoNodeAny _ dep) -> visitNode dep) (collectBoundaryDeps inner)
                  _ -> pure ()
              _ -> visitChildren n
        modify' (\(s, acc) -> (s, SomeTopoNodeAny (rawNodeShape n) n : acc))

    visitChildren :: forall j b. (TensorScalar b) => RawNode j b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitChildren = \case
      NInput {} -> pure ()
      NFor _ _ _ body -> visitExpr body
      NReindex _ _ inner -> visitNode inner
      NScatter _ _ _ _ _ ix e -> visitIx ix >> visitExpr e
      NRunAccum _ _ _ (AccumProgram stms) -> mapM_ visitAcc stms
      NRunST _ _ (STProgram stms _) -> mapM_ visitST stms
      NRunSTOut _ call _ -> mapM_ visitST (smcStmts call)
      NScan _ _ initE xs _ _ stepE -> visitExpr initE >> visitNode xs >> visitExpr stepE
      NAssocScan _ _ _ xs -> visitNode xs
      NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> visitNode opN) (csOperands spec)
      NKernelPrim _ call _ -> visitHNodes (kcArgs call)
      NIterate _ _ ctxs _ _ initN stepBody -> do
        visitHNodes ctxs
        visitNode initN
        forM_ (collectTopoNodes stepBody) $ \(SomeTopoNodeAny _ subN) ->
          case subN of
            NInput _ nm _ | not (Text.isPrefixOf "__iter_" nm) -> visitNode subN
            _ -> pure ()
      NAnnotate _ _ inner -> visitNode inner

    visitHNodes :: HNodeArgs specs -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitHNodes HNNil = pure ()
    visitHNodes (HNCons n rest) = visitNode n >> visitHNodes rest

    visitIx :: IxExpr k -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitIx = \case
      RIxPair x y -> visitIx x >> visitIx y
      RIxFst p -> visitIx p
      RIxSnd p -> visitIx p
      RIxInL _ x -> visitIx x
      RIxInR _ x -> visitIx x
      RIxTag _ x -> visitIx x
      RIxUntag x -> visitIx x
      RIxApplyIso _ x -> visitIx x
      RIxApplyPrism _ x -> visitIx x
      RIxFromOrd _ e -> visitExpr e
      _ -> pure ()

    visitExpr :: forall b. RawExpr b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitExpr = \case
      EOrd _ ix -> visitIx ix
      EUnOp _ _ x -> visitExpr x
      ERealPart _ x -> visitExpr x
      EImagPart _ x -> visitExpr x
      EMkComplex _ re im -> visitExpr re >> visitExpr im
      EBinOp _ _ x y -> visitExpr x >> visitExpr y
      ECmp _ _ x y -> visitExpr x >> visitExpr y
      ESelect _ c t f -> visitExpr c >> visitExpr t >> visitExpr f
      EIf _ c t f -> visitExpr c >> visitExpr t >> visitExpr f
      ELet _ _ rhs body -> visitExpr rhs >> visitExpr body
      ECast _ x -> visitExpr x
      EIndex _ n ix -> visitNode n >> visitIx ix
      EReduce _ _ _ _ body -> visitExpr body
      EScalarPrim _ _ args -> visitHExprs args
      EAnnotate _ _ x -> visitExpr x
      EReadMTab _ _ _ ix -> visitIx ix
      ERunSTScalar _ (STProgram stms r) -> mapM_ visitST stms >> visitExpr r
      EGuardedAffine _ _ ix _ body -> visitIx ix >> visitExpr body
      _ -> pure ()

    visitHExprs :: HExprArgs ts -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitHExprs HANil = pure ()
    visitHExprs (HACons e rest) = visitExpr e >> visitHExprs rest

    visitAcc :: AccumStmt k b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitAcc = \case
      AccumWrite ix e -> visitIx ix >> visitExpr e
      AccumParFor _ _ body -> mapM_ visitAcc body
      AccumWhen c body -> visitExpr c >> mapM_ visitAcc body

    visitSlice :: STMTabSlice b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitSlice s =
      visitExpr (smsRowOff s)
        >> visitExpr (smsColOff s)
        >> visitExpr (smsRows s)
        >> visitExpr (smsCols s)
        >> visitExpr (smsRowStride s)

    visitST :: STStmt -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitST = \case
      STNewRef _ e -> visitExpr e
      STWriteRef _ e -> visitExpr e
      STNewMTab _ _ n -> visitNode n
      STWriteMTab _ _ ix e -> visitIx ix >> visitExpr e
      STAtomicAddMTab _ _ ix e -> visitIx ix >> visitExpr e
      STFor _ _ body -> mapM_ visitST body
      STWhile c body -> visitExpr c >> mapM_ visitST body
      STWhen c body -> visitExpr c >> mapM_ visitST body
      STParFor _ _ body -> mapM_ visitST body
      STReduce _ _ _ body _ -> visitExpr body
      STContractUpdate _ _ sA sB sC _ -> visitSlice sA >> visitSlice sB >> visitSlice sC

-- | Collect all boundary dependencies reachable from a checkpointed subgraph,
-- stopping at 'NInput' leaves, nested 'CheckpointRegion' boundaries, and
-- atomic 'CustomNodeADAttr' boundaries (ensuring @O(K)@ rather than @O(K^2)@
-- recomputation for chained checkpoints!).
collectBoundaryDeps ::
  forall a i.
  (TensorScalar a) =>
  RawNode i a ->
  [SomeTopoNodeAny]
collectBoundaryDeps root =
  reverse (snd (execState (goNode root) (Set.empty, [])))
  where
    goNode :: forall j b. (TensorScalar b) => RawNode j b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goNode n = do
      let d = rawNodeDigest n
      seen <- gets (Set.member d . fst)
      when (not seen) $ do
        modify' (\(s, acc) -> (Set.insert d s, acc))
        let isBoundary = case n of
              NInput {} -> True
              NAnnotate _ attrs _
                | Just CheckpointRegion <- lookupPrimAttr checkpointAttrKey attrs -> True
                | Just (AffineScanAttr {}) <- lookupPrimAttr affineScanAttrKey attrs -> True
                | Just (CustomNodeADAttr call _) <- lookupPrimAttr customNodeADKey attrs,
                  Just _ <- cnacVJP call ->
                    True
              _ -> False
        if isBoundary
          then modify' (\(s, acc) -> (s, SomeTopoNodeAny (rawNodeShape n) n : acc))
          else goChildren n

    goChildren :: forall j b. (TensorScalar b) => RawNode j b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goChildren = \case
      NInput {} -> pure ()
      NFor _ _ _ body -> goExpr body
      NReindex _ _ inner -> goNode inner
      NScatter _ _ _ _ _ ix e -> goIx ix >> goExpr e
      NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
      NRunST _ _ (STProgram stms _) -> mapM_ goST stms
      NRunSTOut _ call _ -> mapM_ goST (smcStmts call)
      NScan _ _ initE xs _ _ stepE -> goExpr initE >> goNode xs >> goExpr stepE
      NAssocScan _ _ _ xs -> goNode xs
      NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> goNode opN) (csOperands spec)
      NKernelPrim _ call _ -> goHNodes (kcArgs call)
      NIterate _ _ ctxs _ _ initN _ -> goHNodes ctxs >> goNode initN
      NAnnotate _ _ inner -> goNode inner

    goHNodes :: HNodeArgs specs -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = goNode n >> goHNodes rest

    goIx :: IxExpr k -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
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
      RIxFromOrd _ e -> goExpr e
      _ -> pure ()

    goExpr :: forall b. RawExpr b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goExpr = \case
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goExpr x
      ERealPart _ x -> goExpr x
      EImagPart _ x -> goExpr x
      EMkComplex _ re im -> goExpr re >> goExpr im
      EBinOp _ _ x y -> goExpr x >> goExpr y
      ECmp _ _ x y -> goExpr x >> goExpr y
      ESelect _ c t f -> goExpr c >> goExpr t >> goExpr f
      EIf _ c t f -> goExpr c >> goExpr t >> goExpr f
      ELet _ _ rhs body -> goExpr rhs >> goExpr body
      ECast _ x -> goExpr x
      EIndex _ n ix -> goNode n >> goIx ix
      EReduce _ _ _ _ body -> goExpr body
      EScalarPrim _ _ args -> goHExprs args
      EAnnotate _ _ x -> goExpr x
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram stms r) -> mapM_ goST stms >> goExpr r
      EGuardedAffine _ _ ix _ body -> goIx ix >> goExpr body
      _ -> pure ()

    goHExprs :: HExprArgs ts -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goExpr e >> goHExprs rest

    goAcc :: AccumStmt k b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goAcc = \case
      AccumWrite ix e -> goIx ix >> goExpr e
      AccumParFor _ _ body -> mapM_ goAcc body
      AccumWhen c body -> goExpr c >> mapM_ goAcc body

    goSlice :: STMTabSlice b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goSlice s =
      goExpr (smsRowOff s)
        >> goExpr (smsColOff s)
        >> goExpr (smsRows s)
        >> goExpr (smsCols s)
        >> goExpr (smsRowStride s)

    goST :: STStmt -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goST = \case
      STNewRef _ e -> goExpr e
      STWriteRef _ e -> goExpr e
      STNewMTab _ _ n -> goNode n
      STWriteMTab _ _ ix e -> goIx ix >> goExpr e
      STAtomicAddMTab _ _ ix e -> goIx ix >> goExpr e
      STFor _ _ body -> mapM_ goST body
      STWhile c body -> goExpr c >> mapM_ goST body
      STWhen c body -> goExpr c >> mapM_ goST body
      STParFor _ _ body -> mapM_ goST body
      STReduce _ _ _ body _ -> goExpr body
      STContractUpdate _ _ sA sB sC _ -> goSlice sA >> goSlice sB >> goSlice sC

-- | Count the number of IR nodes placed on the reverse-mode AD tape
-- ('collectTopoNodes') for a given 'RawNode' after CSE + custom AD
-- normalization (useful for verifying O(1) atomic custom AD boundaries).
topoNodeCount :: (TensorScalar a) => RawNode i a -> Int
topoNodeCount root0 =
  let isAtomicVJP call = case cnacVJP call of Just _ -> True; Nothing -> False
      stopAtVJP attrs = case lookupPrimAttr customNodeADKey attrs of
        Just (CustomNodeADAttr call _) -> isAtomicVJP call
        Nothing -> False
      cseForVJP :: (TensorScalar b) => RawNode k b -> RawNode k b
      cseForVJP = cseRawNodeStopAt stopAtVJP
   in length (collectTopoNodes (normalizeCustomADNodeWith isAtomicVJP cseForVJP (cseForVJP root0)))

-- | Core pure-'ST' reverse-mode AD over a single 'RawNode' DAG.
vjpNodeHeteroWith ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  RawNode i a ->
  RawNode i a ->
  (RawNode i a, Map.Map Text.Text SomeRawNodeAny)
vjpNodeHeteroWith cfg root0 cotRoot =
  let sh = rawNodeShape root0
      (pRoots, grads) =
        vjpMultiNodeHeteroWith cfg [(SomeRawNodeAny sh root0, SomeRawNodeAny sh cotRoot)]
   in case pRoots of
        [SomeRawNodeAny sh' (pN :: RawNode i' b)]
          | Just Refl <- eqT @a @b,
            Just Refl <- eqSIx sh sh' ->
              (pN, grads)
        _ -> error "vjpNodeHeteroWith: internal root mismatch"

-- | Core pure-'ST' reverse-mode AD over multiple heterogeneous 'RawNode' roots
-- in a SINGLE shared Wang et al. 'shiftRev' \/ 'resetRev' reverse pass.
-- Shared subexpressions across all outputs are backpropagated exactly once.
vjpMultiNodeHeteroWith ::
  ADConfig ->
  [(SomeRawNodeAny, SomeRawNodeAny)] ->
  ([SomeRawNodeAny], Map.Map Text.Text SomeRawNodeAny)
vjpMultiNodeHeteroWith cfg rootCotPairs0 =
  let roots =
        map
          (\(SomeRawNodeAny sh n, _) -> SomeRawNodeAny sh (normalizeCustomADNodeWith isAtomicVJP cseForVJP (cseForVJP (liftScopedNodes n))))
          rootCotPairs0
      rootCotPairs = zip roots (map snd rootCotPairs0)
      topo = collectTopoNodesMulti roots
      stopAtAnyCustom attrs = case lookupPrimAttr customNodeADKey attrs of
        Just _ -> True
        Nothing -> False
      grads = Map.map (\(SomeRawNodeAny sh g) -> SomeRawNodeAny sh (cseRawNodeStopAt stopAtAnyCustom g)) (runST (runRevST rootCotPairs topo))
   in (roots, grads)
  where
    isAtomicVJP call = case cnacVJP call of Just _ -> True; Nothing -> False
    stopAtVJP attrs = case lookupPrimAttr customNodeADKey attrs of
      Just (CustomNodeADAttr call _) -> isAtomicVJP call
      Nothing -> False
    cseForVJP :: (TensorScalar b) => RawNode k b -> RawNode k b
    cseForVJP = cseRawNodeStopAt stopAtVJP
    runRevST :: forall s. [(SomeRawNodeAny, SomeRawNodeAny)] -> [SomeTopoNodeAny] -> ST s (Map.Map Text.Text SomeRawNodeAny)
    runRevST rootCotPairs topo = do
      -- Allocate one STRef adjoint accumulator per node in topological order
      adjMap <-
        fmap Map.fromList $
          mapM
            ( \(SomeTopoNodeAny (sh :: SIx shK) (n :: RawNode shK b)) -> do
                r <- newSTRef ([] :: [RawNode shK b])
                pure (rawNodeDigest n, SomeAdjRefAny sh r)
            )
            topo
      -- For each multi-output KernelCall, find the earliest index in topo
      -- (the LAST one visited during the reverse walk) so ckadVJP fires ONCE
      -- after all downstream consumers of every output have accumulated!
      let earliestKernelIdx :: Map.Map Digest Int
          earliestKernelIdx =
            foldl'
              ( \acc (idx, SomeTopoNodeAny _ n) ->
                  case n of
                    NKernelPrim _ call _ ->
                      Map.insertWith min (kcDigest call) idx acc
                    _ -> acc
              )
              Map.empty
              (zip [0 :: Int ..] topo)

          earliestCustomIdx :: Map.Map Digest Int
          earliestCustomIdx =
            foldl'
              ( \acc (idx, SomeTopoNodeAny _ n) ->
                  case n of
                    NAnnotate _ attrs _
                      | Just (CustomNodeADAttr call _) <- lookupPrimAttr customNodeADKey attrs,
                        Just _ <- cnacVJP call ->
                          Map.insertWith min (cnacId call) idx acc
                    _ -> acc
              )
              Map.empty
              (zip [0 :: Int ..] topo)

          -- Map each CustomNodeADCall id to ALL topo node digests of its outputs
          -- (by output index), so alpha-equivalent copies at different nesting
          -- depths all contribute their accumulated cotangents.
          customOutDigMap :: Map.Map Digest (IM.IntMap [Digest])
          customOutDigMap =
            foldl'
              ( \acc (SomeTopoNodeAny _ n) ->
                  case n of
                    NAnnotate _ attrs _
                      | Just (CustomNodeADAttr call outIdx) <- lookupPrimAttr customNodeADKey attrs,
                        Just _ <- cnacVJP call ->
                          Map.insertWith (IM.unionWith (<>)) (cnacId call) (IM.singleton outIdx [rawNodeDigest n]) acc
                    _ -> acc
              )
              Map.empty
              topo

      let addAdj :: forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()
          addAdj target contrib
            | isZeroRawNode contrib = pure ()
            | otherwise =
                when (isCotAdditiveScalar @b) $
                  case Map.lookup (rawNodeDigest target) adjMap of
                    Just (SomeAdjRefAny sh' (r :: STRef s [RawNode j' b']))
                      | Just Refl <- eqT @b @b', Just Refl <- eqSIx (rawNodeShape target) sh' ->
                          modifySTRef' r (contrib :)
                    _ -> pure ()

          readAdjList :: forall j b. (TensorScalar b) => SIx j -> Digest -> ST s [RawNode j b]
          readAdjList sh d =
            case Map.lookup d adjMap of
              Just (SomeAdjRefAny sh' (r :: STRef s [RawNode j' b']))
                | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh sh' -> reverse <$> readSTRef r
              _ -> pure []

          readAdj :: forall j b. (TensorScalar b) => RawNode j b -> ST s (Maybe (RawNode j b))
          readAdj target = do
            cs <- readAdjList (rawNodeShape target) (rawNodeDigest target)
            pure $ case cs of
              [] -> Nothing
              (c0 : restCs) ->
                withDiffScalar @b
                  (Just (foldl' addCotRawNode c0 restCs))
                  (Just (mergeCotContribs (rawNodeShape target) cs))

          readKernelOutCots ::
            forall outSpecs.
            HShapes outSpecs ->
            [Digest] ->
            ST s (Bool, [SomeRawNodeAny])
          readKernelOutCots HSNil _ = pure (False, [])
          readKernelOutCots h@(HSCons {}) ds = readKernelOutCotsCons h ds

          readKernelOutCotsCons ::
            forall osh ob rs.
            (TensorScalar ob) =>
            HShapes ('(osh, ob) ': rs) ->
            [Digest] ->
            ST s (Bool, [SomeRawNodeAny])
          readKernelOutCotsCons (HSCons sh rest) (d : ds) = do
            (anyRest, restCots) <- readKernelOutCots rest ds
            cs <- readAdjList @osh @ob sh d
            case cs of
              [] -> pure (anyRest, SomeRawNodeAny sh (zeroRawNode sh :: RawNode osh ob) : restCots)
              (c0 : _) ->
                let merged = withDiffScalar @ob c0 (mergeCotContribs sh cs)
                 in pure (True, SomeRawNodeAny sh merged : restCots)
          readKernelOutCotsCons (HSCons sh rest) [] = do
            (anyRest, restCots) <- readKernelOutCots rest []
            pure (anyRest, SomeRawNodeAny sh (zeroRawNode sh :: RawNode osh ob) : restCots)

          readCustomOutCots ::
            [SomeRawNodeAny] ->
            [[Digest]] ->
            ST s (Bool, [SomeRawNodeAny])
          readCustomOutCots [] _ = pure (False, [])
          readCustomOutCots (SomeRawNodeAny (sh :: SIx osh) (_ :: RawNode osh ob) : rest) ds = do
            let (digs, restDs) = case ds of
                  (dList : ds') -> (dList, ds')
                  [] -> ([], [])
                uniqDigs = Set.toList (Set.fromList digs)
            (anyRest, restCots) <- readCustomOutCots rest restDs
            (foundList :: [RawNode osh ob]) <- concat <$> mapM (readAdjList @osh @ob sh) uniqDigs
            case foundList of
              [] -> pure (anyRest, SomeRawNodeAny sh (zeroRawNode sh :: RawNode osh ob) : restCots)
              (c0 : _) ->
                let summed = withDiffScalar @ob c0 (mergeCotContribs sh foundList)
                 in pure (True, SomeRawNodeAny sh summed : restCots)

          -- Wang et al. (1803.10228) shift/reset walk over topological order:
          -- pushing each node's pullback as a delimited continuation callback!
          walk [] = liftSTRev $ mapM_ seedRoot rootCotPairs
            where
              seedRoot :: (SomeRawNodeAny, SomeRawNodeAny) -> ST s ()
              seedRoot (SomeRawNodeAny sh1 (rN :: RawNode i1 a1), SomeRawNodeAny sh2 (cN :: RawNode i2 a2))
                | Just Refl <- eqT @a1 @a2,
                  Just Refl <- eqSIx sh1 sh2 =
                    addAdj rN cN
                | otherwise =
                    error "vjpMultiNodeHeteroWith: output root and cotangent shape/scalar mismatch"
          walk ((idx, SomeTopoNodeAny _ (n :: RawNode shK b)) : rest) = do
            shiftRev $ \k -> do
              k ()
              case n of
                NKernelPrim _ call _ ->
                  when (Map.lookup (kcDigest call) earliestKernelIdx == Just idx) $ do
                    let spec = kcSpec call
                    (hasAny, outCots) <- readKernelOutCots (kpOutShapes spec) (kernelAllOutDigests call)
                    when hasAny $
                      case lookupPrimAttr kernelADRuleKey (kpAttrs spec) of
                        Just rule -> do
                          let pBoxes = hNodeArgsToAny (kcArgs call)
                              barBoxes = ckadVJP rule pBoxes outCots
                          addHNodeAny addAdj (kcArgs call) barBoxes
                        Nothing ->
                          error ("vjpNode: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no ad_kernel_rule in PrimAttrMap")
                NAnnotate _ attrs _
                  | Just (CustomNodeADAttr call _) <- lookupPrimAttr customNodeADKey attrs,
                    Just vjpFn <- cnacVJP call ->
                      when (Map.lookup (cnacId call) earliestCustomIdx == Just idx) $ do
                        let pOuts = rebuildCustomAnnotatedOuts call
                            fallbackDigs = customNodeAllOutDigests call
                            topoOutMap = Map.findWithDefault IM.empty (cnacId call) customOutDigMap
                            outDigs =
                              [ fb : IM.findWithDefault [] outK topoOutMap
                                | (outK, fb) <- zip [0 :: Int ..] fallbackDigs
                              ]
                        (hasAny, outCots) <- readCustomOutCots pOuts outDigs
                        when hasAny $ do
                          let barBoxes = vjpFn (cnacInputs call) pOuts outCots
                          addSomeRawList addAdj (cnacInputs call) barBoxes
                _ ->
                  withDiffScalar @b
                    ( when (isCotAdditiveScalar @b) $ do
                        mCot <- readAdj n
                        case mCot of
                          Nothing -> pure ()
                          Just cot -> backpropCompositeNode addAdj n cot
                    )
                    $ do
                      mCot <- readAdj n
                      case mCot of
                        Nothing -> pure ()
                        Just cot -> backpropNode cfg addAdj n cot
            walk rest

      resetRev (walk (zip [0 :: Int ..] topo))

      -- Extract accumulated input gradients across all scalar types
      fmap Map.fromList $
        fmap concat $
          mapM
            ( \(SomeTopoNodeAny sh (n :: RawNode shK b)) -> case n of
                NInput _ nm _ -> do
                  mG <- readAdj n
                  let g = maybe (zeroRawNode sh) id mG
                  pure [(nm, SomeRawNodeAny sh g)]
                _ -> pure []
            )
            topo

-- | Same-scalar wrapper around 'vjpNodeHeteroWith' returning gradients matching
-- the output scalar type @a@.
vjpNodeWith ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  RawNode i a ->
  RawNode i a ->
  (RawNode i a, Map.Map Text.Text (RawNodeDyn a))
vjpNodeWith cfg root0 cotRoot =
  let (root, gradsAny) = vjpNodeHeteroWith cfg root0 cotRoot
      grads =
        Map.mapMaybe
          ( \(SomeRawNodeAny sh (g :: RawNode shK b)) -> case eqT @a @b of
              Just Refl -> Just (RawNodeDyn sh g)
              Nothing -> Nothing
          )
          gradsAny
   in (root, grads)

-- | Backpropagate a node's accumulated cotangent into its direct parents.
backpropNode ::
  forall i a s.
  (TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  RawNode i a ->
  RawNode i a ->
  ST s ()
backpropNode cfg addAdj node cot = case node of
  NInput {} -> pure ()
  NFor _ sh v body ->
    let cotE = mkIndex cot (RIxVar v sh)
     in backpropExpr addAdj [(SomeSIx sh, v)] [] body cotE
  NReindex _ morph inner ->
    addAdj inner (backpropReindex morph cot)
  NScatter _ cm si sj v dstIx valE -> do
    let w = vjpScatterWeightsIR cm si sj v dstIx valE node
        cotAtDst = mkIndex cot dstIx
        scCot = mulRawExpr cotAtDst (conjRawExpr w)
    backpropExpr addAdj [(SomeSIx sj, v)] [] valE scCot
  NRunAccum _ cm sh (AccumProgram stms) ->
    backpropRunAccum addAdj cm sh stms node cot
  NRunST _ sh prog ->
    withFloatScalar @a
      (pure ())
      (backpropRunST cfg addAdj sh prog cot)
  NRunSTOut _ call idx ->
    withFloatScalar @a
      (pure ())
      ( let resId = stOutSpecsIds (smcOuts call) !! outIdxInt idx
         in backpropRunST cfg addAdj (rawNodeShape node) (STProgram (smcStmts call) resId) cot
      )
  NScan _ sh initE xs cVar xVar stepE ->
    withFloatScalar @a
      (pure ())
      (backpropScan cfg Nothing addAdj sh initE xs cVar xVar stepE node cot)
  NAssocScan _ mon sh xs
    | msFastKind mon == MonoidFastCustom ->
        withFloatScalar @a
          (pure ())
          (backpropScan cfg Nothing addAdj sh (msEmpty mon) xs (msLhsVar mon) (msRhsVar mon) (msCombine mon) node cot)
    | otherwise ->
        addAdj xs (vjpAssocScanIR mon sh xs node cot)
  NContract _ sr spec -> do
    let barOps = vjpContractIR sr spec node cot
    forM_ (zip (csOperands spec) barOps) $ \(ContractOperand opN _, ContractOperand barN _) ->
      case eqSIx (rawNodeShape opN) (rawNodeShape barN) of
        Just Refl -> addAdj opN barN
        Nothing -> pure ()
  NKernelPrim {} ->
    -- Handled collectively once per KernelCall in runRevST!
    pure ()
  NIterate _ steps ctxs stSh diagSh initN stepBody ->
    if any (Text.isPrefixOf "__ad_") (collectInputNamesNode node)
      then backpropIterate cfg addAdj steps ctxs stSh diagSh initN stepBody cot
      else pure ()
  NAnnotate _ attrs _
    | Just (AffineScanAttr shA (asN :: RawNode iA aA) bsN) <- lookupPrimAttr affineScanAttrKey attrs,
      Just Refl <- eqT @a @aA,
      Just Refl <- eqSIx (rawNodeShape node) shA ->
        withDiffScalar @a (pure ()) $
          withIxSet shA $ do
            let lvl = 1 + maximum [maxVarInNode asN, maxVarInNode bsN, maxVarInNode node, maxVarInNode cot]
                nSize = ixSizeExpr shA
                asT = rawNodeToTab asN
                ysT = rawNodeToTab node
                cotT = rawNodeToTab cot
                conjE = mapExpr1 conjRawExpr
                aRev = forIx @i $ \(IxOrd j) ->
                  let hasPrev = j .> 0
                      aIdx = IxOrd (select hasPrev (nSize - j) 0)
                   in select hasPrev (conjE (asT ! aIdx)) 0
                cotRev = forIx @i $ \(IxOrd j) ->
                  let revIdx = IxOrd (select (nSize .> 0) (nSize - 1 - j) 0)
                   in cotT ! revIdx
                bBarRev = koggeStoneAffineScan aRev cotRev
                bBarTab = forIx @i $ \(IxOrd k) ->
                  let revIdx = IxOrd (select (nSize .> 0) (nSize - 1 - k) 0)
                   in bBarRev ! revIdx
                bBarN = tabToRawNode lvl bBarTab
                bBarShared = rawNodeToTab bBarN
                aBarTab = forIx @i $ \ix@(IxOrd k) ->
                  let hasPrev = k .> 0
                      prevIdx = IxOrd (select hasPrev (k - 1) 0)
                   in select hasPrev ((bBarShared ! ix) * conjE (ysT ! prevIdx)) 0
                aBarN = tabToRawNode (1 + max lvl (maxVarInNode bBarN)) aBarTab
            addAdj bsN bBarN
            addAdj asN aBarN
  NAnnotate _ attrs inner ->
    case lookupPrimAttr checkpointAttrKey attrs of
      Just CheckpointRegion -> do
        let boundaryDeps = collectBoundaryDeps inner
            used =
              collectInputNamesNode inner
                <> collectInputNamesNode cot
                <> concatMap (\(SomeTopoNodeAny _ dep) -> collectInputNamesNode dep) boundaryDeps
            allocNames [] _ = []
            allocNames (SomeTopoNodeAny bSh (dep :: RawNode dSh db) : rest) u =
              let nm = freshADInputName "__ad_ckpt" u
                  symN = mkInput nm bSh :: RawNode dSh db
               in (rawNodeDigest dep, nm, SomeRawNodeAny bSh dep, SomeRawNodeAny bSh symN)
                    : allocNames rest (nm : u)
            entries = allocNames boundaryDeps used
            toSymMap = Map.fromList [(d, symBox) | (d, _, _, symBox) <- entries]
            innerSym = replaceNodesByDigest toSymMap inner
            (_, localGrads) = vjpNodeHeteroWith cfg innerSym cot
            scopeTag = Text.pack (show (rawNodeDigest node))
            toTaggedMap =
              Map.fromList
                [ ( nm,
                    case depBox of
                      SomeRawNodeAny sh depN ->
                        SomeRawNodeAny sh (mkAnnotateNode (mkRematBarrierAttrs (scopeTag <> ":" <> nm)) depN)
                  )
                  | (_, nm, depBox, _) <- entries
                ]
        forM_ entries $ \(_, nm, SomeRawNodeAny bSh (depN :: RawNode dSh db), _) ->
          case Map.lookup nm localGrads of
            Just (SomeRawNodeAny sh' (gN :: RawNode gSh gb))
              | Just Refl <- eqT @db @gb,
                Just Refl <- eqSIx bSh sh' ->
                  addAdj depN (substInputNodeHetero toTaggedMap gN)
            _ -> pure ()
      Just (CheckpointScan stride) ->
        case inner of
          NScan _ sh initE xs cVar xVar stepE ->
            withFloatScalar @a
              (addAdj inner cot)
              (backpropScan cfg (Just stride) addAdj sh initE xs cVar xVar stepE inner cot)
          _ -> addAdj inner cot
      Nothing ->
        addAdj inner cot

hNodeArgsToAny :: HNodeArgs specs -> [SomeRawNodeAny]
hNodeArgsToAny HNNil = []
hNodeArgsToAny (HNCons n rest) = SomeRawNodeAny (rawNodeShape n) n : hNodeArgsToAny rest

addHNodeAny ::
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  HNodeArgs specs ->
  [SomeRawNodeAny] ->
  ST s ()
addHNodeAny _ HNNil _ = pure ()
addHNodeAny _ _ [] = pure ()
addHNodeAny addAdj (HNCons (n :: RawNode j a) rest) (SomeRawNodeAny _ (bN :: RawNode j' b) : bs) = do
  case (eqT @a @b, eqSIx (rawNodeShape n) (rawNodeShape bN)) of
    (Just Refl, Just Refl) -> addAdj n bN
    _ -> pure ()
  addHNodeAny addAdj rest bs

addSomeRawList ::
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  [SomeRawNodeAny] ->
  [SomeRawNodeAny] ->
  ST s ()
addSomeRawList _ [] _ = pure ()
addSomeRawList _ _ [] = pure ()
addSomeRawList addAdj (SomeRawNodeAny _ (n :: RawNode j a) : ns) (SomeRawNodeAny _ (bN :: RawNode j' b) : bs) = do
  case (eqT @a @b, eqSIx (rawNodeShape n) (rawNodeShape bN)) of
    (Just Refl, Just Refl) -> addAdj n bN
    _ -> pure ()
  addSomeRawList addAdj ns bs

--------------------------------------------------------------------------------
-- 2A. Reindex Pullbacks (`IxIso`, `IxPrism`, `IxAffine`)
--------------------------------------------------------------------------------

-- | Exact structured partial inverse of an 'IxPrism' @i ↪ j@: given a target
-- index @jIx@, returns @(isValid, srcIx)@ so reverse-mode AD through any
-- 'IxPrism' ('PrismSlice', 'PrismStride', 'PrismInL', 'PrismInR', 'PrismDiag',
-- 'PrismProd', 'PrismComp', 'PrismIso') lowers to a zero-atomic 'NFor' (whose
-- disjoint intervals coalesce in 'mergeDisjointFors'!).
invertPrismIx :: IxPrism i j -> IxExpr j -> (RawExpr Bool, IxExpr i)
invertPrismIx pr jIx = case pr of
  PrismIso iso -> (mkLit True, RIxApplyIso (invIso iso) jIx)
  PrismSlice sa sb off ->
    let jOrd = mkOrd jIx
        off64 = fromIntegral off :: Int64
        sOrd = if off64 == 0 then jOrd else mkBinOp BSub jOrd (mkLit off64)
        ok = case (sixStaticSize sa, sixStaticSize sb) of
          (Just m, Just n) ->
            let lo = off64
                hi = off64 + fromIntegral m
             in case (lo <= 0, hi >= fromIntegral n) of
                  (True, True) -> mkLit True
                  (True, False) -> mkCmp CLt jOrd (mkLit hi)
                  (False, True) -> mkCmp CGe jOrd (mkLit lo)
                  (False, False) ->
                    mkBinOp BAnd (mkCmp CGe jOrd (mkLit lo)) (mkCmp CLt jOrd (mkLit hi))
          _ ->
            let gLo = if off64 == 0 then mkLit True else mkCmp CGe jOrd (mkLit off64)
                gHi = mkCmp CLt sOrd (mkShapeSize sa)
             in andBoolP gLo gHi
     in (ok, RIxFromOrd sa sOrd)
  PrismStride sa _ off st ->
    let jOrd = mkOrd jIx
        off64 = fromIntegral off :: Int64
        st64 = fromIntegral st :: Int64
        d = if off64 == 0 then jOrd else mkBinOp BSub jOrd (mkLit off64)
        q = if st64 == 1 then d else mkBinOp BQuot d (mkLit st64)
        r = mkBinOp BRem d (mkLit st64)
        gLo = if off64 == 0 then mkLit True else mkCmp CGe jOrd (mkLit off64)
        gMod = if st64 == 1 then mkLit True else mkCmp CEq r (mkLit (0 :: Int64))
        gHi = case sixStaticSize sa of
          Just m -> mkCmp CLt q (mkLit (fromIntegral m :: Int64))
          Nothing -> mkCmp CLt q (mkShapeSize sa)
     in (andBoolP gLo (andBoolP gMod gHi), RIxFromOrd sa q)
  PrismInL sa _ ->
    let jOrd = mkOrd jIx
        hiE = case sixStaticSize sa of
          Just m -> mkLit (fromIntegral m :: Int64)
          Nothing -> mkShapeSize sa
     in (mkCmp CLt jOrd hiE, RIxFromOrd sa jOrd)
  PrismInR sa sb ->
    let jOrd = mkOrd jIx
        loE = case sixStaticSize sa of
          Just m -> mkLit (fromIntegral m :: Int64)
          Nothing -> mkShapeSize sa
     in (mkCmp CGe jOrd loE, RIxFromOrd sb (mkBinOp BSub jOrd loE))
  PrismDiag _ ->
    let rIx = RIxFst jIx
        cIx = RIxSnd jIx
     in (mkCmp CEq (mkOrd rIx) (mkOrd cIx), rIx)
  PrismProd f g ->
    let (okA, iA) = invertPrismIx f (RIxFst jIx)
        (okB, iB) = invertPrismIx g (RIxSnd jIx)
     in (andBoolP okA okB, RIxPair iA iB)
  PrismComp g f ->
    let (okG, midIx) = invertPrismIx g jIx
        (okF, srcIx) = invertPrismIx f midIx
     in (andBoolP okG okF, srcIx)
  where
    andBoolP (ELit _ True) b = b
    andBoolP a (ELit _ True) = a
    andBoolP a b = mkBinOp BAnd a b

backpropReindex ::
  forall i j a.
  (TensorScalar a, Floating a, Show a) =>
  IxMorph i j ->
  RawNode i a ->
  RawNode j a
backpropReindex morph cot =
  let srcSh = morphSrc morph
      dstSh = morphDst morph
      lvl = 1 + maxVarInNode cot
   in withIxSet srcSh $
        withIxSet dstSh $
          withAddComm @a (zeroRawNode dstSh) $
            case morph of
              MorphIso iso ->
                -- Exact bijective inverse: zero copies, zero atomics!
                mkReindex (MorphIso (invIso iso)) cot
              MorphPrism pr ->
                -- Exact injective partial inverse: zero-atomic NFor (coalesces
                -- disjoint slice/sum adjoints into one NFor if/else-if ladder!).
                let (okE, srcIx) = invertPrismIx pr (RIxVar lvl dstSh)
                    valE = mkIndex cot srcIx
                    bodyE = case okE of
                      ELit _ True -> valE
                      _ -> mkIf okE valE zeroRawExpr
                 in mkFor dstSh lvl bodyE
              MorphAffine aff ->
                case aff of
                  AffineBroadcast _ ->
                    -- Adjoint of broadcast i -> 1 is exact sum over i!
                    mkFor SIxUnit (lvl + 1) (mkReduce (addMonoidSpec @a) srcSh lvl (mkIndex cot (RIxVar lvl srcSh)))
                  _ ->
                    -- General affine/stencil adjoint (e.g., transposed conv1d for AffineWindow1D!)
                    -- Evaluates (ok, dstOrd) = evalAffineForwardOrdE aff srcOrd using Expr!
                    let cotTab = rawNodeToTab cot
                        stms =
                          [ AccumParFor
                              srcSh
                              lvl
                              ( let srcOrd = ExprConst (mkOrd (RIxVar lvl srcSh))
                                    (okE, dstOrdE) = evalAffineForwardOrdExpr aff srcOrd
                                    dstIx = RIxFromOrd dstSh (unExpr (select okE dstOrdE 0) (lvl + 1))
                                 in [ AccumWhen
                                        (unExpr okE (lvl + 1))
                                        [AccumWrite dstIx (unExpr (cotTab ! RIxVar lvl srcSh) (lvl + 1))]
                                    ]
                              )
                          ]
                     in mkRunAccum (addMonoidSpec @a) dstSh (AccumProgram stms)

-- | Evaluate 'IxAffine' forward map directly inside staged Tensor 'Expr's
-- (used for exact transposed convolution / stencil reverse-mode AD!).
evalAffineForwardOrdExpr :: IxAffine i j -> Expr Int64 -> (Expr Bool, Expr Int64)
evalAffineForwardOrdExpr aff srcOrd = case aff of
  AffineBroadcast _ -> (ExprConst (mkLit True), 0)
  AffineWindow1D _ kSh inSh st dil pad ->
    let kSize = ExprConst (mkShapeSize kSh)
        inSize = ExprConst (mkShapeSize inSh)
        oIdx = mapExpr2 (mkBinOp BQuot) srcOrd kSize
        kIdx = mapExpr2 (mkBinOp BRem) srcOrd kSize
        inIdx =
          oIdx * fromIntegral st
            + kIdx * fromIntegral dil
            - fromIntegral pad
        ge0 = mapExpr2 (mkCmp CGe) inIdx (ExprConst (mkLit (0 :: Int64)))
        ltN = mapExpr2 (mkCmp CLt) inIdx inSize
        ok = mapExpr2 (mkBinOp BAnd) ge0 ltN
     in (ok, inIdx)
  AffineProd f g ->
    let nb1 = ExprConst (mkShapeSize (morphSrc (MorphAffine g)))
        nb2 = ExprConst (mkShapeSize (morphDst (MorphAffine g)))
        ia = mapExpr2 (mkBinOp BQuot) srcOrd nb1
        ib = mapExpr2 (mkBinOp BRem) srcOrd nb1
        (okA, ja) = evalAffineForwardOrdExpr f ia
        (okB, jb) = evalAffineForwardOrdExpr g ib
        ok = mapExpr2 (mkBinOp BAnd) okA okB
     in (ok, ja * nb2 + jb)

withAddComm ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ((Floating a, Show a) => r) ->
  r
withAddComm fb k = withDiffScalar @a fb k

--------------------------------------------------------------------------------
-- 2B. Scalar Expression Reverse AD inside Enclosing Parallel Loop Context
--------------------------------------------------------------------------------

data SomeRawExpr where
  SomeRawExpr :: (TensorScalar b) => !(RawExpr b) -> SomeRawExpr

data SomeExprRef s where
  SomeExprRef :: (TensorScalar b) => !(STRef s (RawExpr b)) -> SomeExprRef s

data SomePackedLoops where
  SomePackedLoops :: !(SIx p) -> !(IxExpr p) -> !(forall c. IxExpr p -> RawExpr c -> RawExpr c) -> SomePackedLoops

packActiveLoops :: [(SomeSIx, Int)] -> SomePackedLoops
packActiveLoops [] = SomePackedLoops SIxUnit (RIxConst 0 SIxUnit) (\_ e -> e)
packActiveLoops [(SomeSIx s, v)] = SomePackedLoops s (RIxVar v s) (\ix e -> substIxVarExpr v ix e)
packActiveLoops ((SomeSIx s, v) : rest) =
  case packActiveLoops rest of
    SomePackedLoops sRest ixRest substRest ->
      SomePackedLoops
        (SIxProd s sRest)
        (RIxPair (RIxVar v s) ixRest)
        (\ixP e -> substRest (RIxSnd ixP) (substIxVarExpr v (RIxFst ixP) e))

-- | Memoized free index- and scalar-variable collector on a 'RawExpr'.
exprFreeVarsAD :: RawExpr a -> (IS.IntSet, IS.IntSet)
exprFreeVarsAD root = fst (runState (goE root) Map.empty)
  where
    u (i1, s1) (i2, s2) = (IS.union i1 i2, IS.union s1 s2)
    emp = (IS.empty, IS.empty)

    goE :: RawExpr b -> State (Map.Map Digest (IS.IntSet, IS.IntSet)) (IS.IntSet, IS.IntSet)
    goE e = do
      let d = rawExprDigest e
      mHit <- gets (Map.lookup d)
      case mHit of
        Just fv -> pure fv
        Nothing -> do
          fv <- case e of
            ELit {} -> pure emp
            EScalarVar _ vid _ -> pure (IS.empty, IS.singleton vid)
            EOrd _ ix -> goIx ix
            EShapeSize {} -> pure emp
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> u <$> goE x <*> goE y
            ECmp _ _ x y -> u <$> goE x <*> goE y
            ESelect _ c t f -> u <$> goE c <*> (u <$> goE t <*> goE f)
            EIf _ c t f -> u <$> goE c <*> (u <$> goE t <*> goE f)
            ELet _ v rhs body -> do
              r <- goE rhs
              (bi, bs) <- goE body
              pure (u r (bi, IS.delete v bs))
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r i -> u <$> goE r <*> goE i
            EIndex _ _ ix -> goIx ix
            EReduce _ _ _ v body -> do
              (bi, bs) <- goE body
              pure (IS.delete v bi, bs)
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> goE x
            EReadSTRef {} -> pure emp
            EReadMTab _ _ _ ix -> goIx ix
            ERunSTScalar {} -> pure emp
            EGuardedAffine _ _ ix dv body -> do
              rix <- goIx ix
              (bi, bs) <- goE body
              pure (u rix (IS.delete dv bi, bs))
          modify' (Map.insert d fv)
          pure fv

    goIx :: IxExpr k -> State (Map.Map Digest (IS.IntSet, IS.IntSet)) (IS.IntSet, IS.IntSet)
    goIx = \case
      RIxVar v _ -> pure (IS.singleton v, IS.empty)
      RIxConst {} -> pure emp
      RIxPair a b -> u <$> goIx a <*> goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e

    goH :: HExprArgs ts -> State (Map.Map Digest (IS.IntSet, IS.IntSet)) (IS.IntSet, IS.IntSet)
    goH HANil = pure emp
    goH (HACons e rest) = u <$> goE e <*> goH rest

-- | Backpropagate a scalar cotangent @cotE@ through a 'RawExpr' inside an
-- enclosing list of parallel loop binders @loops = [(sh, varId)]@ and guard
-- conditions @conds@, emitting cotangent updates into every indexed parent
-- 'RawNode' (supporting mixed real\/complex Wirtinger pullbacks).
backpropExpr ::
  forall a s.
  (TensorScalar a) =>
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  [(SomeSIx, Int)] ->
  [RawExpr Bool] ->
  RawExpr a ->
  RawExpr a ->
  ST s ()
backpropExpr addAdj loops conds rootExpr cotRoot
  | isZeroRawExpr cotRoot = pure ()
  | otherwise = go loops conds [] IM.empty rootExpr cotRoot
  where
    lvlBase = 1 + maximum (0 : map snd loops <> [maxVarInExpr rootExpr, maxVarInExpr cotRoot])

    wrapLets :: (TensorScalar b) => [(Int, SomeRawExpr)] -> RawExpr b -> RawExpr b
    wrapLets lets e = foldr (\(lv, SomeRawExpr r) acc -> mkLet lv r acc) e lets

    wrapNeededLets :: (TensorScalar b) => [(Int, SomeRawExpr)] -> RawExpr b -> RawExpr b
    wrapNeededLets lets e =
      let (_, sc0) = exprFreeVarsAD e
          goRev [] _ acc = acc
          goRev ((lv, SomeRawExpr rhs) : rest) needed acc
            | IS.member lv needed =
                let (_, scR) = exprFreeVarsAD rhs
                 in goRev rest (IS.union (IS.delete lv needed) scR) ((lv, SomeRawExpr rhs) : acc)
            | otherwise = goRev rest needed acc
       in wrapLets (goRev (reverse lets) sc0 []) e

    -- Materialize an enclosing-loop-dependent reduction output into a closed
    -- 'NFor' node indexed by the minimal active subset of @curLoops@ so that
    -- Reverse-AD weights (LogAddExp / Max / Min) are O(N) instead of O(N^2)
    -- and automatically reuse the primal forward 'NFor' via Merkle digest!
    materializeOverLoops ::
      forall b.
      (TensorScalar b, Floating b, Show b) =>
      [(SomeSIx, Int)] ->
      [RawExpr Bool] ->
      [(Int, SomeRawExpr)] ->
      Int ->
      RawExpr b ->
      RawExpr b
    materializeOverLoops curLoops curConds curLets freshLvl targetE =
      let baseE =
            if null curConds
              then wrapNeededLets curLets targetE
              else
                let guarded = foldl' (\acc cond -> mkIf cond acc zeroRawExpr) targetE curConds
                 in wrapNeededLets curLets guarded
          (freeIx, _) = exprFreeVarsAD baseE
          activeLoops = [(sh, v) | (sh, v) <- curLoops, IS.member v freeIx]
          tryLoops :: [(SomeSIx, Int)] -> Maybe (RawExpr b)
          tryLoops ls = case ls of
            [] ->
              let n = mkFor SIxUnit 0 baseE
               in if nodeIsClosed n then Just (mkIndex n (RIxConst 0 SIxUnit)) else Nothing
            [(SomeSIx s1, v1)] ->
              -- Preserve exact loop binder v1 for Merkle hash match with forward NFor!
              let n = mkFor s1 v1 baseE
               in if nodeIsClosed n then Just (mkIndex n (RIxVar v1 s1)) else Nothing
            _ ->
              case packActiveLoops ls of
                SomePackedLoops prodSh ixExpr substFn ->
                  let pVar = max freshLvl (1 + maxVarInExpr baseE)
                      body' = substFn (RIxVar pVar prodSh) baseE
                      n = mkFor prodSh pVar body'
                   in if nodeIsClosed n then Just (mkIndex n ixExpr) else Nothing
       in case tryLoops activeLoops of
            Just e' -> e'
            Nothing -> case tryLoops curLoops of
              Just e' -> e'
              Nothing -> targetE

    wrapLetsIx :: [(Int, SomeRawExpr)] -> IxExpr k -> IxExpr k
    wrapLetsIx [] ix = ix
    wrapLetsIx lets ix = case ix of
      RIxPair x y -> RIxPair (wrapLetsIx lets x) (wrapLetsIx lets y)
      RIxFst p -> RIxFst (wrapLetsIx lets p)
      RIxSnd p -> RIxSnd (wrapLetsIx lets p)
      RIxInL s x -> RIxInL s (wrapLetsIx lets x)
      RIxInR s x -> RIxInR s (wrapLetsIx lets x)
      RIxTag p x -> RIxTag p (wrapLetsIx lets x)
      RIxUntag x -> RIxUntag (wrapLetsIx lets x)
      RIxApplyIso iso x -> RIxApplyIso iso (wrapLetsIx lets x)
      RIxApplyPrism pr x -> RIxApplyPrism pr (wrapLetsIx lets x)
      RIxFromOrd s e -> RIxFromOrd s (wrapNeededLets lets e)
      other -> other

    go ::
      forall b.
      (TensorScalar b) =>
      [(SomeSIx, Int)] ->
      [RawExpr Bool] ->
      [(Int, SomeRawExpr)] ->
      IM.IntMap (Int, Int, SomeExprRef s) ->
      RawExpr b ->
      RawExpr b ->
      ST s ()
    go _ _ _ _ _ c | isZeroRawExpr c = pure ()
    go curLoops curConds curLets letCots expr c = case expr of
      ELit {} -> pure ()
      EScalarVar _ vid _ ->
        case IM.lookup vid letCots of
          Just (nLoops, nConds, SomeExprRef (cotRef :: STRef s (RawExpr b')))
            | Just Refl <- eqT @b @b' ->
                let extraLoops = drop nLoops curLoops
                    extraConds = take (length curConds - nConds) curConds
                    innerLets = case dropWhile ((/= vid) . fst) curLets of
                      (_ : rest) -> rest
                      [] -> []
                    cLet = wrapLets innerLets c
                    cCond = foldl' (\acc cond -> mkIf (wrapLets innerLets cond) acc zeroRawExpr) cLet extraConds
                    cRed =
                      withDiffScalar @b
                        cCond
                        ( withAddComm @b cCond $
                            foldr (\(SomeSIx rSh, rVar) acc -> mkReduce (addMonoidSpec @b) rSh rVar acc) cCond extraLoops
                        )
                 in modifySTRef' cotRef (`addCotRawExpr` cRed)
          _ -> pure ()
      EOrd {} -> pure ()
      EShapeSize {} -> pure ()
      EUnOp _ op x ->
        withDiffScalar @b (pure ()) $
          case op of
            UConj -> go curLoops curConds curLets letCots x (mkUnOp UConj c)
            _ ->
              let fp = unExpr (unOpDeriv1Diff op (rawExprToExpr x)) (1 + max lvlBase (maxVarInExpr x))
               in go curLoops curConds curLets letCots x (mulRawExpr c (conjRawExpr fp))
      ERealPart _ (z :: RawExpr (Complex b)) ->
        withDiffScalar @b (pure ()) $
          withDiffScalar @(Complex b) (pure ()) $
            go curLoops curConds curLets letCots z (mkMkComplex c zeroRawExpr)
      EImagPart _ (z :: RawExpr (Complex b)) ->
        withDiffScalar @b (pure ()) $
          withDiffScalar @(Complex b) (pure ()) $
            go curLoops curConds curLets letCots z (mkMkComplex zeroRawExpr c)
      EMkComplex _ (re :: RawExpr r) im ->
        withDiffScalar @b (pure ()) $
          withDiffScalar @r (pure ()) $ do
            go curLoops curConds curLets letCots re (mkRealPart c)
            go curLoops curConds curLets letCots im (mkImagPart c)
      EBinOp _ op x y ->
        withDiffScalar @b (pure ()) $
          case op of
            BAdd -> go curLoops curConds curLets letCots x c >> go curLoops curConds curLets letCots y c
            BSub -> go curLoops curConds curLets letCots x c >> go curLoops curConds curLets letCots y (subRawExpr zeroRawExpr c)
            BMul ->
              go curLoops curConds curLets letCots x (mulRawExpr c (conjRawExpr y))
                >> go curLoops curConds curLets letCots y (mulRawExpr c (conjRawExpr x))
            _ ->
              let lvl = 1 + maximum [lvlBase, maxVarInExpr x, maxVarInExpr y]
                  (fxE, fyE) = binOpDeriv1Diff op (rawExprToExpr x) (rawExprToExpr y)
               in do
                    go curLoops curConds curLets letCots x (mulRawExpr c (conjRawExpr (unExpr fxE lvl)))
                    go curLoops curConds curLets letCots y (mulRawExpr c (conjRawExpr (unExpr fyE lvl)))
      ECmp {} -> pure ()
      ESelect _ cond t f -> do
        go curLoops (cond : curConds) curLets letCots t (mkSelect cond c zeroRawExpr)
        let notCond = mkSelect cond (mkLit False) (mkLit True)
        go curLoops (notCond : curConds) curLets letCots f (mkSelect cond zeroRawExpr c)
      EIf _ cond t f -> do
        go curLoops (cond : curConds) curLets letCots t c
        go curLoops (mkUnOp UNot cond : curConds) curLets letCots f c
      ELet _ vid (rhs :: RawExpr c) body ->
        let curLets' = curLets <> [(vid, SomeRawExpr rhs)]
         in if isCotAdditiveScalar @c
              then do
                vCotRef <- newSTRef (zeroRawExpr :: RawExpr c)
                let letCots' = IM.insert vid (length curLoops, length curConds, SomeExprRef vCotRef) letCots
                go curLoops curConds curLets' letCots' body c
                vCot <- readSTRef vCotRef
                go curLoops curConds curLets letCots rhs (mkLet vid rhs vCot)
              else go curLoops curConds curLets' letCots body c
      ECast {} -> pure ()
      EIndex _ parentNode ix ->
        let condsW = map (wrapNeededLets curLets) curConds
            ixW = wrapLetsIx curLets ix
            cW = wrapNeededLets curLets c
         in withDiffScalar @b
              (addAdj parentNode (emitIndexedCotComposite curLoops condsW (rawNodeShape parentNode) ixW cW))
              (addAdj parentNode (emitIndexedCot curLoops condsW (rawNodeShape parentNode) ixW cW))
      EReduce _ mon rSh rVar rBody ->
        withDiffScalar @b (pure ()) $
          if msFastKind mon == MonoidFastCustom
            then go curLoops curConds curLets letCots (desugarCustomReduceExpr mon rSh rVar rBody) c
            else
              if msFastKind mon == MonoidFastAdd
                then go (curLoops <> [(SomeSIx rSh, rVar)]) curConds curLets letCots rBody c
                else
                  if msFastKind mon == MonoidFastLogAddExp
                    then
                      let lvl = 1 + maximum [lvlBase, rVar, maxVarInExpr rBody]
                          outMat = materializeOverLoops curLoops curConds curLets lvl expr
                          fFn ix = rawExprToExpr (substIxVarExpr rVar ix rBody)
                          w = unExpr (vjpReduceWeightIR mon rSh fFn (rawExprToExpr outMat) (RIxVar rVar rSh)) lvl
                       in go (curLoops <> [(SomeSIx rSh, rVar)]) curConds curLets letCots rBody (mulRawExpr c (conjRawExpr w))
                    else
                      if msFastKind mon == MonoidFastMax || msFastKind mon == MonoidFastMin
                        then
                          let lvl = 1 + maximum [lvlBase, rVar, maxVarInExpr rBody]
                              outMat = materializeOverLoops curLoops curConds curLets lvl expr
                              w =
                                withFloatScalar @b
                                  ( let fFn ix = rawExprToExpr (substIxVarExpr rVar ix rBody)
                                     in unExpr (vjpReduceWeightIR mon rSh fFn (rawExprToExpr outMat) (RIxVar rVar rSh)) lvl
                                  )
                                  ( let eqE = mkCmp CEq rBody outMat
                                        tiesRaw = mkReduce (addMonoidSpec @b) rSh rVar (mkSelect eqE (mkLit 1) zeroRawExpr)
                                        tiesMat = materializeOverLoops curLoops curConds curLets (lvl + 1) tiesRaw
                                        safeTies = mkSelect (mkCmp CGt tiesMat zeroRawExpr) tiesMat (mkLit 1)
                                     in mkSelect eqE (mkBinOp BDiv (mkLit 1) safeTies) zeroRawExpr
                                  )
                           in go (curLoops <> [(SomeSIx rSh, rVar)]) curConds curLets letCots rBody (mulRawExpr c (conjRawExpr w))
                        else
                          let lvl = 1 + maximum [lvlBase, rVar, maxVarInExpr rBody]
                              fFn ix = rawExprToExpr (substIxVarExpr rVar ix rBody)
                              w = unExpr (vjpReduceWeightIR mon rSh fFn (rawExprToExpr expr) (RIxVar rVar rSh)) lvl
                           in go (curLoops <> [(SomeSIx rSh, rVar)]) curConds curLets letCots rBody (mulRawExpr c (conjRawExpr w))
      EScalarPrim _ spec args
        | Just fname <- lookupPrimAttr structFieldNameKey (spAttrs spec),
          HACons (sExpr :: RawExpr st) HANil <- args ->
            when (isCotAdditiveScalar @st) $
              let injSpec =
                    Custom.mkScalarPrim
                      ("struct_inject:" <> scalarName (Proxy @st) <> "." <> Text.pack fname)
                      (\(HECons cVal HENil) -> scalarInjectFieldE (Proxy @st) fname cVal)
                  sCot = mkScalarPrim injSpec (HACons c HANil)
               in go curLoops curConds curLets letCots sExpr sCot
        | Just fnames <- lookupPrimAttr structPackFieldsKey (spAttrs spec) ->
            let goFields :: [String] -> HExprArgs ts -> ST s ()
                goFields [] _ = pure ()
                goFields _ HANil = pure ()
                goFields (fn : fns) (HACons (argE :: RawExpr ft) restArgs) = do
                  when (isCotAdditiveScalar @ft) $
                    let projSpec =
                          Custom.mkScalarPrim
                            ("struct_proj:" <> scalarName (Proxy @b) <> "." <> Text.pack fn)
                            (\(HECons sVal HENil) -> scalarProjectFieldE (Proxy @b) fn sVal)
                        argCot = mkScalarPrim projSpec (HACons c HANil)
                     in go curLoops curConds curLets letCots argE argCot
                  goFields fns restArgs
             in goFields fnames args
        | otherwise ->
            case lookupPrimAttr scalarADRuleKey (spAttrs spec) of
              Just rule ->
                withFloatScalar @b
                  (error ("vjpExpr: ScalarPrimSpec " <> Text.unpack (spName spec) <> " not supported on non-real scalar"))
                  ( let (pEs, matchArgs) = extractSameScalarArgs args
                        cots = csadVJP rule pEs (rawExprToExpr c)
                        lvl = 1 + max lvlBase (maxVarInExpr expr)
                     in forM_ (zip matchArgs cots) $ \(argExpr, argCot) ->
                          go curLoops curConds curLets letCots argExpr (unExpr argCot lvl)
                  )
              Nothing ->
                error ("vjpExpr: ScalarPrimSpec " <> Text.unpack (spName spec) <> " has no ad_scalar_rule in PrimAttrMap")
      EAnnotate _ _ x -> go curLoops curConds curLets letCots x c
      EReadSTRef {} -> pure ()
      EReadMTab {} -> pure ()
      ERunSTScalar _ prog ->
        withFloatScalar @b
          (pure ())
          (backpropRunSTScalar defaultADConfig addAdj curLoops (map (wrapLets curLets) curConds) prog (wrapLets curLets c))
      EGuardedAffine _ aff ix dv body ->
        let srcOrd = ExprConst (mkOrd ix)
            (okE, dstOrdE) = evalAffineForwardOrdExpr aff srcOrd
            lvl = 1 + maximum [lvlBase, dv, maxVarInIx ix, maxVarInExpr body]
            dstSh = morphDst (MorphAffine aff)
            dstIx = RIxFromOrd dstSh (unExpr (select okE dstOrdE 0) lvl)
            okRaw = unExpr okE lvl
            bodySubst = substIxVarExpr dv dstIx body
         in go curLoops (okRaw : curConds) curLets letCots bodySubst (mkSelect okRaw c zeroRawExpr)

    extractSameScalarArgs :: forall b ts. (TensorScalar b) => HExprArgs ts -> ([Expr b], [RawExpr b])
    extractSameScalarArgs HANil = ([], [])
    extractSameScalarArgs (HACons (e :: RawExpr c) rest) =
      let (es, rs) = extractSameScalarArgs rest
       in case eqT @b @c of
            Just Refl -> (rawExprToExpr e : es, e : rs)
            Nothing -> (es, rs)

-- | Substitute index variable @oldV@ with @replIx@ inside an 'IxExpr'.
substIxVarInIxAD :: Int -> IxExpr k -> IxExpr m -> IxExpr m
substIxVarInIxAD oldV replIx = go
  where
    go :: IxExpr p -> IxExpr p
    go = \case
      ix@(RIxVar v s)
        | v == oldV ->
            case eqSIx (ixExprShape replIx) s of
              Just Refl -> replIx
              Nothing -> ix
        | otherwise -> ix
      RIxPair a b -> RIxPair (go a) (go b)
      RIxFst p -> case go p of
        RIxPair a _ -> a
        p' -> RIxFst p'
      RIxSnd p -> case go p of
        RIxPair _ b -> b
        p' -> RIxSnd p'
      RIxInL sb a -> RIxInL sb (go a)
      RIxInR sa b -> RIxInR sa (go b)
      RIxTag p a -> RIxTag p (go a)
      RIxUntag a -> case go a of
        RIxTag _ inner -> inner
        a' -> RIxUntag a'
      RIxApplyIso iso a -> RIxApplyIso iso (go a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (go a)
      RIxFromOrd s e -> RIxFromOrd s (substIxVarExpr oldV replIx e)
      other -> other

substIxVarInAccumStmt :: Int -> IxExpr k -> AccumStmt i a -> AccumStmt i a
substIxVarInAccumStmt oldV replIx = \case
  AccumWrite ix e -> AccumWrite (substIxVarInIxAD oldV replIx ix) (substIxVarExpr oldV replIx e)
  AccumParFor sh v body
    | v == oldV -> AccumParFor sh v body
    | otherwise -> AccumParFor sh v (map (substIxVarInAccumStmt oldV replIx) body)
  AccumWhen c body ->
    AccumWhen (substIxVarExpr oldV replIx c) (map (substIxVarInAccumStmt oldV replIx) body)

maxVarInAccumStmts :: [AccumStmt i a] -> Int
maxVarInAccumStmts = foldl' (\acc s -> max acc (go s)) 0
  where
    go = \case
      AccumWrite ix e -> max (maxVarInIx ix) (maxVarInExpr e)
      AccumParFor _ v body -> max v (maxVarInAccumStmts body)
      AccumWhen c body -> max (maxVarInExpr c) (maxVarInAccumStmts body)

-- | Merge two commutative-addition 'AccumStmt' lists, coalescing:
--   1. Same-shape 'AccumParFor' loops into ONE shared parallel loop.
--   2. Same-condition 'AccumWhen' guards into ONE guarded block.
--   3. Same-target-index 'AccumWrite' statements into ONE summed write.
mergeAccumStmts ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  [AccumStmt i a] ->
  [AccumStmt i a] ->
  [AccumStmt i a]
mergeAccumStmts xs ys = foldl' insertStmt [] (xs <> ys)
  where
    insertStmt :: [AccumStmt i a] -> AccumStmt i a -> [AccumStmt i a]
    insertStmt acc stm = case stm of
      AccumWrite ix valE ->
        let key = rawExprDigest (mkOrd ix)
            go [] = [stm]
            go (AccumWrite ix0 val0 : rest)
              | rawExprDigest (mkOrd ix0) == key =
                  AccumWrite ix0 (addRawExpr val0 valE) : rest
            go (s : rest) = s : go rest
         in go acc
      AccumParFor sh v body ->
        let go [] = [stm]
            go (AccumParFor sh0 v0 body0 : rest)
              | Just Refl <- eqSIx sh0 sh =
                  if v0 == v
                    then AccumParFor sh0 v0 (mergeAccumStmts body0 body) : rest
                    else
                      let vFresh = 1 + maximum [v0, v, maxVarInAccumStmts body0, maxVarInAccumStmts body]
                          b0' = map (substIxVarInAccumStmt v0 (RIxVar vFresh sh0)) body0
                          b1' = map (substIxVarInAccumStmt v (RIxVar vFresh sh0)) body
                       in AccumParFor sh0 vFresh (mergeAccumStmts b0' b1') : rest
            go (s : rest) = s : go rest
         in go acc
      AccumWhen c body ->
        let key = rawExprDigest c
            go [] = [stm]
            go (AccumWhen c0 body0 : rest)
              | rawExprDigest c0 == key =
                  AccumWhen c0 (mergeAccumStmts body0 body) : rest
            go (s : rest) = s : go rest
         in go acc

-- | Extract a half-open integer ordinal interval @[lo, hi)@ guaranteed by a
-- boolean guard condition @cond@ on index variable @v@ of shape @sh@.
matchOrdInterval :: Int -> SIx j -> RawExpr Bool -> Maybe (Int64, Int64)
matchOrdInterval v sh = go
  where
    mSz = fromIntegral <$> sixStaticSize sh :: Maybe Int64
    isOrdV :: RawExpr c -> Bool
    isOrdV (EOrd _ (RIxVar v' _)) = v == v'
    isOrdV _ = False
    go = \case
      ECmp _ CEq a (ELit _ (k :: c))
        | isOrdV a, Just Refl <- eqT @c @Int64 -> Just (k, k + 1)
      ECmp _ CEq (ELit _ (k :: c)) a
        | isOrdV a, Just Refl <- eqT @c @Int64 -> Just (k, k + 1)
      ECmp _ CLt a (ELit _ (hi :: c))
        | isOrdV a, Just Refl <- eqT @c @Int64 -> Just (0, hi)
      ECmp _ CLe a (ELit _ (hi :: c))
        | isOrdV a, Just Refl <- eqT @c @Int64 -> Just (0, hi + 1)
      ECmp _ CGe a (ELit _ (lo :: c))
        | isOrdV a, Just Refl <- eqT @c @Int64, Just n <- mSz -> Just (lo, n)
      ECmp _ CGt a (ELit _ (lo :: c))
        | isOrdV a, Just Refl <- eqT @c @Int64, Just n <- mSz -> Just (lo + 1, n)
      EBinOp _ BAnd c1 c2 -> do
        (l1, h1) <- go c1
        (l2, h2) <- go c2
        pure (max l1 l2, min h1 h2)
      _ -> Nothing

-- | Coalesce all cotangent contributions to a single parent node:
--   1. Merge ALL additive 'NRunAccum' contributions into ONE 'NRunAccum'
--      (coalescing sibling 'AccumParFor' loops and same-index 'AccumWrite's).
--   2. Merge provably disjoint slice/point 'NFor' contributions into ONE 'NFor'
--      with a nested @if/else if@ chain instead of an N-way sum tree.
--   3. Sum the (few) remaining nodes with 'addRawNode'.
mergeCotContribs ::
  forall j a.
  (TensorScalar a, Floating a, Show a) =>
  SIx j ->
  [RawNode j a] ->
  RawNode j a
mergeCotContribs sh [] = zeroRawNode sh
mergeCotContribs _ [single] = single
mergeCotContribs sh contribs =
  let (accStmsList, nonAccs) = partitionAccums contribs
      mergedAcc = case accStmsList of
        [] -> []
        (s0 : ss) ->
          let allStms = foldl' mergeAccumStmts s0 ss
           in [mkRunAccum (addMonoidSpec @a) sh (AccumProgram allStms)]
      mergedFors = mergeDisjointFors nonAccs
      allParts = mergedAcc <> mergedFors
   in case allParts of
        [] -> zeroRawNode sh
        (p0 : ps) -> foldl' addRawNode p0 ps
  where
    partitionAccums [] = ([], [])
    partitionAccums (n : rest) =
      let (as, os) = partitionAccums rest
       in case n of
            NRunAccum _ cm _ (AccumProgram stms)
              | msFastKind cm == MonoidFastAdd -> (stms : as, os)
            _ -> (as, n : os)

    mergeDisjointFors :: [RawNode j a] -> [RawNode j a]
    mergeDisjointFors ns =
      let maxV = foldl' (\acc n -> max acc (maxVarInNode n)) 0 ns
          v0 = maxV + 1
          step (mLadder, others) n = case n of
            NFor _ _ v (EIf _ cond t f)
              | isZeroRawExpr f,
                Just iv@(lo, hi) <- matchOrdInterval v sh cond,
                lo < hi ->
                  let cond' = substIxVarExpr v (RIxVar v0 sh) cond
                      t' = substIxVarExpr v (RIxVar v0 sh) t
                   in case mLadder of
                        Nothing -> (Just ([iv], mkIf cond' t' zeroRawExpr), others)
                        Just (ivs, accE)
                          | all (\(a, b) -> hi <= a || b <= lo) ivs ->
                              (Just (iv : ivs, mkIf cond' t' accE), others)
                          | otherwise -> (mLadder, n : others)
            _ -> (mLadder, n : others)
          (mFin, revOthers) = foldl' step (Nothing, []) ns
       in case mFin of
            Nothing -> reverse revOthers
            Just (_, bodyE) -> mkFor sh v0 bodyE : reverse revOthers

-- | Capture-safe bounded beta-inlining of scalar 'ELet' wrappers inside boolean
-- guards and integer index expressions (exposes CSE'd @hasPrev@ / @o = ord i@
-- bindings to 'simplifyIxUnderConds' and affine/circular index inversion!).
-- Invariant: once a variable @vid@ is removed from an 'ELet' and placed in @env@,
-- every occurrence in @body@ is guaranteed to be substituted (never cut off at
-- @depth <= 0@).
stripLetsExpr :: forall c. Int -> IM.IntMap SomeRawExpr -> RawExpr c -> RawExpr c
stripLetsExpr depth env expr
  | depth <= 0 && IM.null env = expr
  | otherwise = case expr of
      EScalarVar _ vid _ ->
        case IM.lookup vid env of
          Just (SomeRawExpr (e :: RawExpr d))
            | Just Refl <- eqT @c @d -> e
          _ -> expr
      ELet _ vid (rhs :: RawExpr r) body ->
        let rhs' = stripLetsExpr depth env rhs
            (_, bodyFreeSc) = exprFreeVarsAD body
            canInline =
              depth > 0
                && (isJust (eqT @r @Int64) || isJust (eqT @r @Bool))
         in if not (IS.member vid bodyFreeSc)
              then stripLetsExpr depth (IM.delete vid env) body
              else
                if canInline
                  then stripLetsExpr (depth - 1) (IM.insert vid (SomeRawExpr rhs') env) body
                  else mkLet vid rhs' (stripLetsExpr depth (IM.delete vid env) body)
      EOrd _ ix -> mkOrd (stripLetsIx depth env ix)
      EUnOp _ op x -> mkUnOp op (stripLetsExpr depth env x)
      EBinOp _ op x y -> mkBinOp op (stripLetsExpr depth env x) (stripLetsExpr depth env y)
      ECmp _ op x y -> mkCmp op (stripLetsExpr depth env x) (stripLetsExpr depth env y)
      ESelect _ c t f ->
        mkSelect
          (stripLetsExpr depth env c)
          (stripLetsExpr depth env t)
          (stripLetsExpr depth env f)
      EIf _ c t f ->
        mkIf
          (stripLetsExpr depth env c)
          (stripLetsExpr depth env t)
          (stripLetsExpr depth env f)
      ECast _ x -> mkCast (stripLetsExpr depth env x)
      ERealPart _ x -> mkRealPart (stripLetsExpr depth env x)
      EImagPart _ x -> mkImagPart (stripLetsExpr depth env x)
      EMkComplex _ re im -> mkMkComplex (stripLetsExpr depth env re) (stripLetsExpr depth env im)
      EIndex _ n ix -> mkIndex n (stripLetsIx depth env ix)
      EReduce _ mon s v body -> mkReduce mon s v (stripLetsExpr depth env body)
      EScalarPrim _ spec args -> mkScalarPrim spec (goH args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (stripLetsExpr depth env x)
      EReadMTab _ tid s ix -> mkReadMTab tid s (stripLetsIx depth env ix)
      EGuardedAffine _ aff ix dv body ->
        mkGuardedAffine aff (stripLetsIx depth env ix) dv (stripLetsExpr depth env body)
      other -> other
  where
    isJust (Just _) = True
    isJust Nothing = False
    goH :: HExprArgs ts -> HExprArgs ts
    goH HANil = HANil
    goH (HACons e rest) = HACons (stripLetsExpr depth env e) (goH rest)

stripLetsIx :: Int -> IM.IntMap SomeRawExpr -> IxExpr k -> IxExpr k
stripLetsIx depth env ix
  | depth <= 0 && IM.null env = ix
  | otherwise = case ix of
      RIxPair a b -> RIxPair (stripLetsIx depth env a) (stripLetsIx depth env b)
      RIxFst p -> case stripLetsIx depth env p of
        RIxPair a _ -> a
        p' -> RIxFst p'
      RIxSnd p -> case stripLetsIx depth env p of
        RIxPair _ b -> b
        p' -> RIxSnd p'
      RIxInL sb a -> RIxInL sb (stripLetsIx depth env a)
      RIxInR sa b -> RIxInR sa (stripLetsIx depth env b)
      RIxTag p a -> RIxTag p (stripLetsIx depth env a)
      RIxUntag a -> case stripLetsIx depth env a of
        RIxTag _ inner -> inner
        a' -> RIxUntag a'
      RIxApplyIso iso a -> RIxApplyIso iso (stripLetsIx depth env a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (stripLetsIx depth env a)
      RIxFromOrd s e -> RIxFromOrd s (stripLetsExpr depth env e)
      other -> other

-- | Algebraic simplification of ordinal projections over 'RIxPair' / 'RIxFromOrd'
-- (e.g., @ord (a, b) % |b| -> ord b@, @ord (a, b) / |b| -> ord a@,
-- @fromOrd s (ord ix) -> ix@ on matching shape).
simplifyIxOrdPairs :: IxExpr k -> IxExpr k
simplifyIxOrdPairs = goIx
  where
    goIx :: IxExpr m -> IxExpr m
    goIx = \case
      RIxPair a b -> RIxPair (goIx a) (goIx b)
      RIxFst p -> case goIx p of
        RIxPair a _ -> a
        p' -> RIxFst p'
      RIxSnd p -> case goIx p of
        RIxPair _ b -> b
        p' -> RIxSnd p'
      RIxInL sb a -> RIxInL sb (goIx a)
      RIxInR sa b -> RIxInR sa (goIx b)
      RIxTag p a -> RIxTag p (goIx a)
      RIxUntag a -> case goIx a of
        RIxTag _ inner -> inner
        a' -> RIxUntag a'
      RIxApplyIso iso a -> RIxApplyIso iso (goIx a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (goIx a)
      RIxFromOrd s e -> case goE e of
        EOrd _ innerIx
          | Just Refl <- eqSIx s (ixExprShape innerIx) -> innerIx
        e' -> RIxFromOrd s e'
      other -> other

    goE :: RawExpr c -> RawExpr c
    goE = \case
      EOrd _ ix -> case goIx ix of
        RIxFromOrd _ inner -> inner
        ix' -> mkOrd ix'
      EBinOp _ BRem x y ->
        case (goE x, goE y) of
          (EOrd _ (RIxPair _ b), ELit _ k)
            | Just nB <- sixStaticSize (ixExprShape b),
              fromIntegral nB == k ->
                mkOrd b
          (x', y') -> mkBinOp BRem x' y'
      EBinOp _ BQuot x y ->
        case (goE x, goE y) of
          (EOrd _ (RIxPair a b), ELit _ k)
            | Just nB <- sixStaticSize (ixExprShape b),
              fromIntegral nB == k ->
                mkOrd a
          (x', y') -> mkBinOp BQuot x' y'
      EBinOp _ op x y -> mkBinOp op (goE x) (goE y)
      EUnOp _ op x -> mkUnOp op (goE x)
      ECmp _ op x y -> mkCmp op (goE x) (goE y)
      ESelect _ c t f -> mkSelect (goE c) (goE t) (goE f)
      EIf _ c t f -> mkIf (goE c) (goE t) (goE f)
      other -> other

-- | Collect all free index variable IDs occurring inside an 'IxExpr'.
ixExprFreeVars :: IxExpr k -> IS.IntSet
ixExprFreeVars = \case
  RIxVar v _ -> IS.singleton v
  RIxConst {} -> IS.empty
  RIxPair a b -> IS.union (ixExprFreeVars a) (ixExprFreeVars b)
  RIxFst p -> ixExprFreeVars p
  RIxSnd p -> ixExprFreeVars p
  RIxInL _ a -> ixExprFreeVars a
  RIxInR _ b -> ixExprFreeVars b
  RIxTag _ a -> ixExprFreeVars a
  RIxUntag a -> ixExprFreeVars a
  RIxApplyIso _ a -> ixExprFreeVars a
  RIxApplyPrism _ a -> ixExprFreeVars a
  RIxFromOrd _ e -> fst (exprFreeVarsAD e)

-- | Memoized check whether a 'RawExpr' contains any heavy nested 'EReduce'
-- (size > 4 or dynamic) or 'ERunSTScalar' (used to avoid duplicating heavy
-- inner reductions when inverting projection/broadcast adjoints into
-- 'NFor' + 'EReduce', while still allowing tiny directional reductions such as
-- 2D/3D Forward DOF/Laplacian sums to avoid high-contention @atomicAdd@s).
exprHasReduceAD :: RawExpr a -> Bool
exprHasReduceAD root = fst (runState (goE root) Map.empty)
  where
    goE :: RawExpr b -> State (Map.Map Digest Bool) Bool
    goE e = do
      let d = rawExprDigest e
      mHit <- gets (Map.lookup d)
      case mHit of
        Just b -> pure b
        Nothing -> do
          b <- case e of
            EReduce _ _ rSh _ body ->
              case sixStaticSize rSh of
                Just n | n <= 4 -> goE body
                _ -> pure True
            ERunSTScalar {} -> pure True
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> (||) <$> goE x <*> goE y
            ECmp _ _ x y -> (||) <$> goE x <*> goE y
            ESelect _ c t f -> do
              bc <- goE c
              if bc then pure True else (||) <$> goE t <*> goE f
            EIf _ c t f -> do
              bc <- goE c
              if bc then pure True else (||) <$> goE t <*> goE f
            ELet _ _ rhs body -> (||) <$> goE rhs <*> goE body
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r i -> (||) <$> goE r <*> goE i
            EAnnotate _ _ x -> goE x
            EGuardedAffine _ _ _ _ body -> goE body
            EScalarPrim _ _ args -> goH args
            _ -> pure False
          modify' (Map.insert d b)
          pure b

    goH :: HExprArgs ts -> State (Map.Map Digest Bool) Bool
    goH HANil = pure False
    goH (HACons e rest) = do
      b <- goE e
      if b then pure True else goH rest

-- | Simplify 'ESelect'/'EIf' expressions inside 'RIxFromOrd' using enclosing
-- guard conditions @conds@ (e.g., unwrapping @shiftRightTab@'s or
-- @batchedAffineScan@'s @select (o >= d) (o - d) 0@ under @o >= d@ to plain
-- @o - d@!). Strips CSE'd scalar 'ELet' wrappers first so digests match!
simplifyIxUnderConds :: [RawExpr Bool] -> IxExpr k -> IxExpr k
simplifyIxUnderConds conds ix0 =
  let ixStripped = simplifyIxOrdPairs (stripLetsIx 16 IM.empty ix0)
      condsStripped = map (stripLetsExpr 16 IM.empty) conds
      trueDigs = Set.fromList (map rawExprDigest condsStripped)
      falseDigs =
        Set.fromList $
          [rawExprDigest c | EUnOp _ UNot c <- condsStripped]
            <> [rawExprDigest c | ESelect _ c (ELit _ False) (ELit _ True) <- condsStripped]
      goIx :: IxExpr m -> IxExpr m
      goIx = \case
        RIxPair a b -> RIxPair (goIx a) (goIx b)
        RIxFst p -> RIxFst (goIx p)
        RIxSnd p -> RIxSnd (goIx p)
        RIxInL sb a -> RIxInL sb (goIx a)
        RIxInR sa b -> RIxInR sa (goIx b)
        RIxTag p a -> RIxTag p (goIx a)
        RIxUntag a -> RIxUntag (goIx a)
        RIxApplyIso iso a -> RIxApplyIso iso (goIx a)
        RIxApplyPrism pr a -> RIxApplyPrism pr (goIx a)
        RIxFromOrd s e -> RIxFromOrd s (goE e)
        other -> other
      goE :: RawExpr c -> RawExpr c
      goE = \case
        ESelect _ c t f
          | Set.member (rawExprDigest c) trueDigs -> goE t
          | Set.member (rawExprDigest c) falseDigs -> goE f
          | otherwise -> mkSelect (goE c) (goE t) (goE f)
        EIf _ c t f
          | Set.member (rawExprDigest c) trueDigs -> goE t
          | Set.member (rawExprDigest c) falseDigs -> goE f
          | otherwise -> mkIf (goE c) (goE t) (goE f)
        EBinOp _ op x y -> mkBinOp op (goE x) (goE y)
        EUnOp _ op x -> mkUnOp op (goE x)
        other -> other
   in if null conds then ixStripped else simplifyIxOrdPairs (goIx ixStripped)

-- | Match a 1D integer ordinal expression @ordE@ as an affine shift
-- @targetOrd + delta@ (for constant @delta :: Int64@).
extractAffineShift :: Digest -> RawExpr Int64 -> Maybe Int64
extractAffineShift srcDig = go
  where
    go e
      | rawExprDigest e == srcDig = Just 0
      | otherwise = case e of
          EBinOp _ BAdd x (ELit _ k) -> (+ k) <$> go x
          EBinOp _ BAdd (ELit _ k) y -> (+ k) <$> go y
          EBinOp _ BSub x (ELit _ k) -> subtract k <$> go x
          _ -> Nothing

-- | Match a reversed ordinal expression @k - targetOrd@ (e.g. @reverseTab@).
extractNegAffine :: Digest -> RawExpr Int64 -> Maybe Int64
extractNegAffine srcDig = \case
  EBinOp _ BSub (ELit _ k) x -> (\d -> k - d) <$> extractAffineShift srcDig x
  _ -> Nothing

-- | Invert a 1D index expression @dstIx@ driven by source index @srcExpr@
-- (of shape @srcSh@) targeting @dstSh@. Returns @Just (dstIx -> (guard, srcIx))@
-- when the map is provably injective (identity, affine shift, slice offset,
-- circular shift, or reversal).
invert1DIx ::
  SIx src ->
  IxExpr src ->
  SIx dst ->
  IxExpr dst ->
  Maybe (IxExpr dst -> (RawExpr Bool, IxExpr src))
invert1DIx srcSh srcExpr dstSh dstIx =
  let srcOrdDig = rawExprDigest (mkOrd srcExpr)
      mSrcN = fromIntegral <$> sixStaticSize srcSh :: Maybe Int64
      mDstN = fromIntegral <$> sixStaticSize dstSh :: Maybe Int64
   in case dstIx of
        -- Direct identity on matching shape
        _
          | rawExprDigest (mkOrd dstIx) == srcOrdDig,
            Just Refl <- eqSIx srcSh dstSh ->
              Just (\dIx -> (mkLit True, dIx))
        RIxFromOrd _ ordE
          -- 1. Affine shift: dst = src + delta  =>  src = dst - delta
          | Just delta <- extractAffineShift srcOrdDig ordE ->
              Just $ \dIx ->
                let dOrd = mkOrd dIx
                    sOrd =
                      if delta == 0
                        then dOrd
                        else
                          if delta > 0
                            then mkBinOp BSub dOrd (mkLit delta)
                            else mkBinOp BAdd dOrd (mkLit (negate delta))
                    guardE = case (mSrcN, mDstN) of
                      (Just nS, Just nD) ->
                        let lo = max 0 delta
                            hi = min nD (nS + delta)
                         in if lo >= hi
                              then mkLit False
                              else case (lo == 0, hi == nD) of
                                (True, True) -> mkLit True
                                (True, False) -> mkCmp CLt dOrd (mkLit hi)
                                (False, True) -> mkCmp CGe dOrd (mkLit lo)
                                (False, False) ->
                                  mkBinOp BAnd (mkCmp CGe dOrd (mkLit lo)) (mkCmp CLt dOrd (mkLit hi))
                      _ ->
                        let gLo = if delta > 0 then mkCmp CGe dOrd (mkLit delta) else mkLit True
                            gHi = mkCmp CLt sOrd (mkShapeSize srcSh)
                         in if delta > 0 then mkBinOp BAnd gLo gHi else gHi
                 in (guardE, RIxFromOrd srcSh sOrd)
          -- 2. Circular shift: dst = (src + c) % N  (when |src| == |dst| == N)
          | EBinOp _ BRem inner (ELit _ modN) <- ordE,
            Just nS <- mSrcN,
            Just nD <- mDstN,
            nS == nD,
            modN == nD,
            nD > 0,
            Just shiftRaw <- extractAffineShift srcOrdDig inner ->
              let shift = ((shiftRaw `mod` nD) + nD) `mod` nD
                  invShift = (nD - shift) `mod` nD
               in Just $ \dIx ->
                    let dOrd = mkOrd dIx
                        sOrd =
                          if invShift == 0
                            then dOrd
                            else mkBinOp BRem (mkBinOp BAdd dOrd (mkLit invShift)) (mkLit nD)
                     in (mkLit True, RIxFromOrd srcSh sOrd)
          -- 3. Reversal: dst = (N - 1) - src  (reverseTab, when |src| == |dst| == N)
          | Just k <- extractNegAffine srcOrdDig ordE,
            Just nS <- mSrcN,
            Just nD <- mDstN,
            nS == nD,
            k == nD - 1 ->
              Just $ \dIx ->
                let sOrd = mkBinOp BSub (mkLit k) (mkOrd dIx)
                 in (mkLit True, RIxFromOrd srcSh sOrd)
        _ -> Nothing

-- | General single-loop injective index inverter (handles 1D affine/circular/
-- reversal, 2D separable/swapped product maps, 'RIxInL'/'RIxInR' sum slices,
-- fixed-axis 'RIxPair' slices, and 'RIxTag'/'RIxApplyIso' wrappers).
invertSingleLoopIx ::
  forall src dst.
  SIx src ->
  Int ->
  SIx dst ->
  IxExpr dst ->
  Maybe (IxExpr dst -> (RawExpr Bool, IxExpr src))
invertSingleLoopIx srcSh v = go
  where
    vIx = RIxVar v srcSh
    andBool (ELit _ True) b = b
    andBool a (ELit _ True) = a
    andBool a b = mkBinOp BAnd a b

    constOrdOf :: IxExpr k -> Maybe Int64
    constOrdOf (RIxConst k _) = Just (fromIntegral k)
    constOrdOf (RIxFromOrd _ (ELit _ k)) = Just k
    constOrdOf _ = Nothing

    go :: SIx d -> IxExpr d -> Maybe (IxExpr d -> (RawExpr Bool, IxExpr src))
    go dSh dIx
      | Just inv <- invert1DIx srcSh vIx dSh dIx = Just inv
      | otherwise = case (dSh, dIx) of
          (SIxTagged _ innerSh, RIxTag _ innerIx) -> do
            inv <- go innerSh innerIx
            Just (\pIx -> inv (RIxUntag pIx))
          (_, RIxApplyIso iso innerIx) -> do
            inv <- go (morphSrc (MorphIso iso)) innerIx
            Just (\pIx -> inv (RIxApplyIso (invIso iso) pIx))
          (_, RIxApplyPrism pr innerIx) -> do
            inv <- go (prismSrc pr) innerIx
            Just $ \pIx ->
              let (okP, midIx) = invertPrismIx pr pIx
                  (okI, sIx) = inv midIx
               in (andBool okP okI, sIx)
          (SIxSum shL _, RIxInL _ innerIx) -> do
            inv <- go shL innerIx
            let nL = mkShapeSize shL
            Just $ \pIx ->
              let pOrd = mkOrd pIx
                  (ok, sIx) = inv (RIxFromOrd shL pOrd)
               in (andBool (mkCmp CLt pOrd nL) ok, sIx)
          (SIxSum shL shR, RIxInR _ innerIx) -> do
            inv <- go shR innerIx
            let nL = mkShapeSize shL
            Just $ \pIx ->
              let pOrd = mkOrd pIx
                  (ok, sIx) = inv (RIxFromOrd shR (mkBinOp BSub pOrd nL))
               in (andBool (mkCmp CGe pOrd nL) ok, sIx)
          (SIxProd sh1 sh2, RIxPair ix1 ix2) ->
            -- Case A: fixed first axis (k, f(v))
            case constOrdOf ix1 of
              Just k -> do
                inv2 <- go sh2 ix2
                Just $ \pIx ->
                  let (ok2, sIx) = inv2 (RIxSnd pIx)
                   in (andBool (mkCmp CEq (mkOrd (RIxFst pIx)) (mkLit k)) ok2, sIx)
              Nothing ->
                -- Case B: fixed second axis (f(v), k)
                case constOrdOf ix2 of
                  Just k -> do
                    inv1 <- go sh1 ix1
                    Just $ \pIx ->
                      let (ok1, sIx) = inv1 (RIxFst pIx)
                       in (andBool (mkCmp CEq (mkOrd (RIxSnd pIx)) (mkLit k)) ok1, sIx)
                  Nothing ->
                    -- Case C: 2D separable product map on srcSh = SIxProd s1 s2
                    case srcSh of
                      SIxProd s1 s2 ->
                        case (invert1DIx s1 (RIxFst vIx) sh1 ix1, invert1DIx s2 (RIxSnd vIx) sh2 ix2) of
                          (Just inv1, Just inv2) ->
                            Just $ \pIx ->
                              let (ok1, aIx) = inv1 (RIxFst pIx)
                                  (ok2, bIx) = inv2 (RIxSnd pIx)
                               in (andBool ok1 ok2, RIxPair aIx bIx)
                          _ ->
                            case (invert1DIx s2 (RIxSnd vIx) sh1 ix1, invert1DIx s1 (RIxFst vIx) sh2 ix2) of
                              (Just inv1, Just inv2) ->
                                Just $ \pIx ->
                                  let (ok1, bIx) = inv1 (RIxFst pIx)
                                      (ok2, aIx) = inv2 (RIxSnd pIx)
                                   in (andBool ok1 ok2, RIxPair aIx bIx)
                              _ -> Nothing
                      _ -> Nothing
          _ -> Nothing

-- | Materialize a scalar cotangent contribution @c@ at target index @dstIx@
-- inside enclosing parallel loops @loops@ and conditions @conds@ as a
-- 'RawNode' of shape @targetSh@.
-- Uses zero-atomic direct 'NFor' / 'invIso' when injective (including affine
-- shifts, circular shifts, reversals, slices, 2D separable shifts, unit targets,
-- and scalar point writes), and Dex-style parallel 'NRunAccum' ('AccumM') in
-- the general case!
emitIndexedCot ::
  forall j a.
  (TensorScalar a, Floating a, Show a) =>
  [(SomeSIx, Int)] ->
  [RawExpr Bool] ->
  SIx j ->
  IxExpr j ->
  RawExpr a ->
  RawNode j a
emitIndexedCot loops conds targetSh dstIx valE =
  let dstIx0 = simplifyIxUnderConds conds dstIx
      guardedVal =
        foldl' (\acc cond -> mkIf cond acc zeroRawExpr) valE conds
   in case (loops, dstIx0) of
        -- Fast path 0: 1-element target -> pure scalar/reduction NFor (zero atomics!)
        _
          | Just 1 <- sixStaticSize targetSh ->
              withAddComm @a (zeroRawNode targetSh) $
                let valRed =
                      foldr
                        (\(SomeSIx lSh, lVar) acc -> mkReduce (addMonoidSpec @a) lSh lVar acc)
                        guardedVal
                        loops
                    pVar = 1 + maximum (0 : map snd loops <> [maxVarInExpr valRed])
                 in mkFor targetSh pVar valRed
        -- Fast path 0B: 0 enclosing loops (scalar point write -> zero-atomic NFor!)
        ([], _) ->
          let pVar = 1 + maximum [0, maxVarInExpr guardedVal, maxVarInIx dstIx0]
              pIx = RIxVar pVar targetSh
           in mkFor targetSh pVar (mkIf (mkCmp CEq (mkOrd pIx) (mkOrd dstIx0)) guardedVal zeroRawExpr)
        -- Fast path 1: single loop variable matches target index directly (zero atomics!)
        ([(SomeSIx sh, v)], RIxVar v' _)
          | v == v', Just Refl <- eqSIx sh targetSh ->
              mkFor targetSh v guardedVal
        -- Fast path 1A: single product loop variable indexed as (fst v, snd v) or (snd v, fst v)
        ([(SomeSIx sh, v)], RIxPair (RIxFst (RIxVar v1 _)) (RIxSnd (RIxVar v2 _)))
          | v == v1, v == v2, Just Refl <- eqSIx sh targetSh ->
              mkFor targetSh v guardedVal
        ([(SomeSIx (SIxProd sh1 sh2), v)], RIxPair (RIxSnd (RIxVar v1 _)) (RIxFst (RIxVar v2 _)))
          | v == v1,
            v == v2,
            Just Refl <- eqSIx (SIxProd sh2 sh1) targetSh ->
              let pVar = 1 + max (maxVarInExpr guardedVal) v
                  pIx = RIxVar pVar targetSh
                  body' = substIxVarExpr v (RIxPair (RIxSnd pIx) (RIxFst pIx)) guardedVal
               in mkFor targetSh pVar body'
        -- Fast path 1B: 2-nested loops match IxProd target index directly or separably (zero atomics!)
        ([(SomeSIx sh2, v2), (SomeSIx sh1, v1)], RIxPair ixA ixB)
          | SIxProd tA tB <- targetSh,
            Just invA <- invert1DIx sh1 (RIxVar v1 sh1) tA ixA,
            Just invB <- invert1DIx sh2 (RIxVar v2 sh2) tB ixB ->
              let pVar = 1 + maximum [maxVarInExpr guardedVal, v1, v2, maxVarInIx dstIx0]
                  pIx = RIxVar pVar targetSh
                  (okA, sA) = invA (RIxFst pIx)
                  (okB, sB) = invB (RIxSnd pIx)
                  bodySub = substIxVarExpr v2 sB (substIxVarExpr v1 sA guardedVal)
                  body' = case (okA, okB) of
                    (ELit _ True, ELit _ True) -> bodySub
                    (ELit _ True, _) -> mkIf okB bodySub zeroRawExpr
                    (_, ELit _ True) -> mkIf okA bodySub zeroRawExpr
                    _ -> mkIf (mkBinOp BAnd okA okB) bodySub zeroRawExpr
               in mkFor targetSh pVar body'
        ([(SomeSIx sh2, v2), (SomeSIx sh1, v1)], RIxPair ixA ixB)
          | SIxProd tA tB <- targetSh,
            Just invA <- invert1DIx sh2 (RIxVar v2 sh2) tA ixA,
            Just invB <- invert1DIx sh1 (RIxVar v1 sh1) tB ixB ->
              let pVar = 1 + maximum [maxVarInExpr guardedVal, v1, v2, maxVarInIx dstIx0]
                  pIx = RIxVar pVar targetSh
                  (okA, sB) = invA (RIxFst pIx)
                  (okB, sA) = invB (RIxSnd pIx)
                  bodySub = substIxVarExpr v1 sA (substIxVarExpr v2 sB guardedVal)
                  body' = case (okA, okB) of
                    (ELit _ True, ELit _ True) -> bodySub
                    (ELit _ True, _) -> mkIf okB bodySub zeroRawExpr
                    (_, ELit _ True) -> mkIf okA bodySub zeroRawExpr
                    _ -> mkIf (mkBinOp BAnd okA okB) bodySub zeroRawExpr
               in mkFor targetSh pVar body'
        -- Fast path 2: single loop variable mapped through an IxIso (zero atomics!)
        ([(SomeSIx sh, v)], RIxApplyIso iso (RIxVar v' _))
          | v == v', Just Refl <- eqSIx sh (morphSrc (MorphIso iso)) ->
              mkReindex (MorphIso (invIso iso)) (mkFor sh v guardedVal)
        -- Fast path 1C: general injective single-loop inversion (affine shifts,
        -- circular shifts, reversals, disjoint slices, sum injections, 2D separable maps!)
        ([(SomeSIx sh, v)], _)
          | Just inv <- invertSingleLoopIx sh v targetSh dstIx0 ->
              let pVar = 1 + maximum [maxVarInExpr guardedVal, v, maxVarInIx dstIx0]
                  pIx = RIxVar pVar targetSh
                  (okE, srcIx) = inv pIx
                  bodySub = substIxVarExpr v srcIx guardedVal
                  body' = case okE of
                    ELit _ True -> bodySub
                    _ -> mkIf okE bodySub zeroRawExpr
               in mkFor targetSh pVar body'
        -- Fast path 1D: single-loop IxProd projection / broadcast adjoint
        -- (e.g., dstIx depends only on fst or snd of (s1, s2) -> zero-atomic
        -- NFor + EReduce over the projected-out axis, or zero-EReduce when |other|==1!)
        ([(SomeSIx (SIxProd s1 s2), v)], _)
          | Just node <- tryProjectProdSingle s1 s2 v dstIx0 guardedVal -> node
        -- Fast path 1E: general multi-loop / nested-IxProd projection & broadcast adjoint
        -- (recursively flattens nested SIxProd axes so e.g. ((2, (16, 16)), 8) -> b!h
        -- or w1!(h, 0) lowers to a lock-free NFor + single flat EReduce instead of
        -- high-contention NRunAccum/atomicAdd!).
        (_ : _, _)
          | Just node <- tryProjectFlattenedLoops loops dstIx0 guardedVal -> node
        -- General case: Dex-style parallel commutative-monoid AccumM!
        _ ->
          withAddComm @a (zeroRawNode targetSh) $
            let baseStmt =
                  foldr
                    (\cond inner -> [AccumWhen cond inner])
                    [AccumWrite dstIx0 valE]
                    conds
                wrapped =
                  foldr
                    (\(SomeSIx lSh, lVar) inner -> [AccumParFor lSh lVar inner])
                    baseStmt
                    loops
             in mkRunAccum (addMonoidSpec @a) targetSh (AccumProgram wrapped)
  where
    tryProjectProdSingle ::
      SIx s1 ->
      SIx s2 ->
      Int ->
      IxExpr j ->
      RawExpr a ->
      Maybe (RawNode j a)
    tryProjectProdSingle s1 s2 v dIx gVal =
      let vBase = 1 + maximum [v, maxVarInExpr gVal, maxVarInIx dIx]
          v1 = vBase
          v2 = vBase + 1
          pVar = vBase + 2
          pIx = RIxVar pVar targetSh
          splitIx = simplifyIxOrdPairs (substIxVarInIxAD v (RIxPair (RIxVar v1 s1) (RIxVar v2 s2)) dIx)
          fvs = ixExprFreeVars splitIx
          maxProjOtherSz :: Int
          maxProjOtherSz =
            case sixStaticSize targetSh of
              Just tSz | tSz <= 64 -> 4096
              _ -> 256
          wrapGuard ok body = case ok of
            ELit _ True -> body
            _ -> mkIf ok body zeroRawExpr
       in if not (IS.member v1 fvs)
            then case invertSingleLoopIx s2 v2 targetSh splitIx of
              Just inv2 ->
                let (ok2, s2Ix) = inv2 pIx
                 in case sixStaticSize s1 of
                      Just 1 ->
                        let bSub = substIxVarExpr v (RIxPair (RIxConst 0 s1) s2Ix) gVal
                         in Just (mkFor targetSh pVar (wrapGuard ok2 bSub))
                      Just n1
                        | n1 <= maxProjOtherSz, not (exprHasReduceAD gVal) ->
                            withAddComm @a Nothing $
                              let bSub = substIxVarExpr v (RIxPair (RIxVar v1 s1) s2Ix) gVal
                                  redE = mkReduce (addMonoidSpec @a) s1 v1 bSub
                               in Just (mkFor targetSh pVar (wrapGuard ok2 redE))
                      _ -> Nothing
              Nothing -> Nothing
            else
              if not (IS.member v2 fvs)
                then case invertSingleLoopIx s1 v1 targetSh splitIx of
                  Just inv1 ->
                    let (ok1, s1Ix) = inv1 pIx
                     in case sixStaticSize s2 of
                          Just 1 ->
                            let bSub = substIxVarExpr v (RIxPair s1Ix (RIxConst 0 s2)) gVal
                             in Just (mkFor targetSh pVar (wrapGuard ok1 bSub))
                          Just n2
                            | n2 <= maxProjOtherSz, not (exprHasReduceAD gVal) ->
                                withAddComm @a Nothing $
                                  let bSub = substIxVarExpr v (RIxPair s1Ix (RIxVar v2 s2)) gVal
                                      redE = mkReduce (addMonoidSpec @a) s2 v2 bSub
                                   in Just (mkFor targetSh pVar (wrapGuard ok1 redE))
                          _ -> Nothing
                  Nothing -> Nothing
                else Nothing

    flattenProdLoops ::
      Int ->
      [(SomeSIx, Int)] ->
      IxExpr j ->
      RawExpr a ->
      ([(SomeSIx, Int)], IxExpr j, RawExpr a, Int)
    flattenProdLoops nv0 [] dIx gVal = ([], dIx, gVal, nv0)
    flattenProdLoops nv0 ((SomeSIx (SIxProd s1 s2), v) : rest) dIx gVal =
      let v1 = nv0
          v2 = nv0 + 1
          pairIx = RIxPair (RIxVar v1 s1) (RIxVar v2 s2)
          dIx' = simplifyIxOrdPairs (substIxVarInIxAD v pairIx dIx)
          gVal' = substIxVarExpr v pairIx gVal
       in flattenProdLoops (nv0 + 2) ((SomeSIx s1, v1) : (SomeSIx s2, v2) : rest) dIx' gVal'
    flattenProdLoops nv0 (l : rest) dIx gVal =
      let (rest', dIx', gVal', nv1) = flattenProdLoops nv0 rest dIx gVal
       in (l : rest', dIx', gVal', nv1)

    -- Combine a non-empty list of loop axes into one flat product SIx and
    -- substitute each axis variable with its projection from @uVar@.
    reduceUnusedLoops ::
      Int ->
      [(SomeSIx, Int)] ->
      RawExpr a ->
      Maybe (RawExpr a)
    reduceUnusedLoops uVar unused0 body0 =
      let (unitAxes, nonUnitAxes) = partition (\(SomeSIx s, _) -> sixStaticSize s == Just 1) unused0
          body1 =
            foldl'
              (\acc (SomeSIx uSh, uv) -> substIxVarExpr uv (RIxConst 0 uSh) acc)
              body0
              unitAxes
       in case nonUnitAxes of
            [] -> Just body1
            [(SomeSIx uSh, uv)] ->
              withAddComm @a Nothing $
                Just (mkReduce (addMonoidSpec @a) uSh uv body1)
            _ ->
              withAddComm @a Nothing $
                Just (combineAndReduce uVar nonUnitAxes body1)
      where
        combineAndReduce :: Int -> [(SomeSIx, Int)] -> RawExpr a -> RawExpr a
        combineAndReduce _ [] b = b
        combineAndReduce _ [(SomeSIx s, uv)] b = mkReduce (addMonoidSpec @a) s uv b
        combineAndReduce prodV axes b =
          withBuiltProd axes $ \prodSh substFn ->
            mkReduce (addMonoidSpec @a) prodSh prodV (substFn (RIxVar prodV prodSh) b)
          where
            withBuiltProd ::
              [(SomeSIx, Int)] ->
              (forall p. SIx p -> (IxExpr p -> RawExpr a -> RawExpr a) -> r) ->
              r
            withBuiltProd [(SomeSIx s, uv)] k =
              k s (\pIx expr -> substIxVarExpr uv pIx expr)
            withBuiltProd ((SomeSIx s1, uv1) : rest) k =
              withBuiltProd rest $ \sRest substRest ->
                k (SIxProd s1 sRest) (\pIx expr -> substRest (RIxSnd pIx) (substIxVarExpr uv1 (RIxFst pIx) expr))
            withBuiltProd [] k = k SIxUnit (\_ expr -> expr)

    tryProjectFlattenedLoops ::
      [(SomeSIx, Int)] ->
      IxExpr j ->
      RawExpr a ->
      Maybe (RawNode j a)
    tryProjectFlattenedLoops ls0 dIx0 gVal0 =
      let nv0 = 1 + maximum (0 : map snd ls0 <> [maxVarInExpr gVal0, maxVarInIx dIx0])
          (ls, dIx, gVal, nv1) = flattenProdLoops nv0 ls0 dIx0 gVal0
          dstVars = ixExprFreeVars dIx
          (usedLs, unusedLs) = partition (\(_, lv) -> IS.member lv dstVars) ls
          maxOtherSz = case sixStaticSize targetSh of
            Just tSz | tSz <= 64 -> 4096
            _ -> 256
          wrapGuard ok body = case ok of
            ELit _ True -> body
            _ -> mkIf ok body zeroRawExpr
          emitWithInv :: forall k. Int -> (IxExpr j -> (RawExpr Bool, IxExpr k)) -> RawExpr a -> Maybe (RawNode j a)
          emitWithInv dVar inv bG =
            let pVar = nv1 + 1
                uVar = nv1 + 2
                pIx = RIxVar pVar targetSh
                (okE, srcIx) = inv pIx
                bSub = substIxVarExpr dVar srcIx bG
                mOtherSz = product <$> mapM (\(SomeSIx s, _) -> sixStaticSize s) unusedLs
             in case mOtherSz of
                  Just 1 ->
                    let bSub' =
                          foldl'
                            (\acc (SomeSIx uSh, uv) -> substIxVarExpr uv (RIxConst 0 uSh) acc)
                            bSub
                            unusedLs
                     in Just (mkFor targetSh pVar (wrapGuard okE bSub'))
                  Just otherSz
                    | otherSz <= maxOtherSz, not (exprHasReduceAD bG) ->
                        case reduceUnusedLoops uVar unusedLs bSub of
                          Just redE -> Just (mkFor targetSh pVar (wrapGuard okE redE))
                          Nothing -> Nothing
                  _ -> Nothing
       in case usedLs of
            [(SomeSIx dSh, dVar)]
              | Just inv <- invertSingleLoopIx dSh dVar targetSh dIx ->
                  emitWithInv dVar inv gVal
            [(SomeSIx sA, vA), (SomeSIx sB, vB)] ->
              let pairV = nv1
                  prodSh = SIxProd sA sB
                  pVarIx = RIxVar pairV prodSh
                  dIx2 = simplifyIxOrdPairs (substIxVarInIxAD vB (RIxSnd pVarIx) (substIxVarInIxAD vA (RIxFst pVarIx) dIx))
                  gVal2 = substIxVarExpr vB (RIxSnd pVarIx) (substIxVarExpr vA (RIxFst pVarIx) gVal)
               in case invertSingleLoopIx prodSh pairV targetSh dIx2 of
                    Just inv -> emitWithInv pairV inv gVal2
                    Nothing -> Nothing
            _ -> Nothing

--------------------------------------------------------------------------------
-- 2C. `NRunAccum` (`AccumM`) Pullback — Dex `for` / `accum` Duality
--------------------------------------------------------------------------------

backpropRunAccum ::
  forall i a s.
  (TensorScalar a, Floating a, Show a) =>
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  MonoidSpec a ->
  SIx i ->
  [AccumStmt i a] ->
  RawNode i a ->
  RawNode i a ->
  ST s ()
backpropRunAccum addAdj cm sh stms primalOut cot =
  withIxSet sh $
    withAddComm @a (pure ()) $ do
      let outTab = rawNodeToTab primalOut
          cotTab = rawNodeToTab cot
          weightOf :: IxExpr i -> RawExpr a -> RawExpr a
          weightOf ix vE
            | commMonoidIsAdd cm = mkLit 1
            | otherwise =
                withFloatScalar @a (mkLit 1) $
                  if msFastKind cm == MonoidFastMax || msFastKind cm == MonoidFastMin
                    then
                      let lvl = 1 + max (maxVarInIx ix) (maxVarInExpr vE)
                          cntStms = map (mapAcc (\i0 v0 -> unExpr (select (rawExprToExpr v0 .== (outTab ! i0)) 1 0) (1 + maxVarInExpr v0))) stms
                          cntTab = rawNodeToTab (mkRunAccum (addMonoidSpec @a) sh (AccumProgram cntStms))
                          c = cntTab ! ix
                       in unExpr (select (rawExprToExpr vE .== (outTab ! ix)) (1 / select (c .> 0) c 1) 0) lvl
                    else
                      if msFastKind cm == MonoidFastMul
                        then
                          let lvl = 1 + max (maxVarInIx ix) (maxVarInExpr vE)
                              nzStms = map (mapAcc (\_ v0 -> unExpr (select (rawExprToExpr v0 .== 0) 1 (rawExprToExpr v0)) (1 + maxVarInExpr v0))) stms
                              zcStms = map (mapAcc (\_ v0 -> unExpr (select (rawExprToExpr v0 .== 0) 1 0) (1 + maxVarInExpr v0))) stms
                              nzTab = rawNodeToTab (mkRunAccum (mulMonoidSpec @a) sh (AccumProgram nzStms))
                              zcTab = rawNodeToTab (mkRunAccum (addMonoidSpec @a) sh (AccumProgram zcStms))
                              ve = rawExprToExpr vE
                              nzP = nzTab ! ix
                              zc = zcTab ! ix
                              andB = mapExpr2 (mkBinOp BAnd)
                           in unExpr (select (zc .== 0) (nzP / select (ve .== 0) 1 ve) (select ((zc .== 1) `andB` (ve .== 0)) nzP 0)) lvl
                        else
                          let lvl = 1 + max (maxVarInIx ix) (maxVarInExpr vE)
                           in unExpr (commMonoidElementWeight cm (rawExprToExpr vE) (outTab ! ix)) lvl

          goStms loops conds = mapM_ (goStmt loops conds)
          goStmt loops conds = \case
            AccumWrite ix valE ->
              let lvl = 1 + max (maxVarInIx ix) (maxVarInExpr valE)
                  cAtIx = unExpr (cotTab ! ix) lvl
                  w = weightOf ix valE
               in backpropExpr addAdj loops conds valE (mulRawExpr cAtIx (conjRawExpr w))
            AccumParFor jSh v body ->
              goStms (loops <> [(SomeSIx jSh, v)]) conds body
            AccumWhen cond body ->
              goStms loops (cond : conds) body
      goStms [] [] stms
  where
    mapAcc f = \case
      AccumWrite ix v -> AccumWrite ix (f ix v)
      AccumParFor s v body -> AccumParFor s v (map (mapAcc f) body)
      AccumWhen c body -> AccumWhen c (map (mapAcc f) body)

--------------------------------------------------------------------------------
-- 2D. Sequential `NScan` Pullback (Uncheckpointed & `CheckpointScan B` O(sqrt T)!)
--------------------------------------------------------------------------------

backpropScan ::
  forall i a s.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  Maybe Int -> -- explicit CheckpointScan stride override
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  SIx i ->
  RawExpr a ->
  RawNode i a ->
  Int ->
  Int ->
  RawExpr a ->
  RawNode i a ->
  RawNode i a ->
  ST s ()
backpropScan cfg mStride addAdj sh initE xs cVar xVar stepE primalYs cot =
  withIxSet sh $ do
    let strideOpt = case mStride of
          Just b -> Just b
          Nothing -> adScanCheckpointStride cfg
        -- Symbolic partials d(step)/dc and d(step)/dx!
        (dStepDc, dStepDx) = scalarPartials2 cVar xVar stepE
        nExpr = mkShapeSize sh
        lvl = 1 + maximum [cVar, xVar, maxVarInExpr initE, maxVarInNode xs, maxVarInExpr stepE, maxVarInNode cot]
        -- Build reverse TensorST computing both barX (MTab) and barInit (TRef -> scalar)!
        barXNode = case strideOpt of
          Just b | b > 1 -> buildCheckpointedScanRev b sh initE xs primalYs cot cVar xVar stepE dStepDc dStepDx nExpr lvl
          _ -> buildDirectScanRev sh initE xs primalYs cot cVar xVar dStepDc dStepDx nExpr lvl
        barInitExpr = buildScanBarInit sh initE xs primalYs cot cVar xVar dStepDc nExpr lvl
    addAdj xs barXNode
    backpropExpr addAdj [] [] initE barInitExpr

-- | Compute exact symbolic partial derivatives @(dE/dv1, dE/dv2)@ of a scalar
-- 'RawExpr' with respect to two 'EScalarVar' IDs (pure reverse-mode over AST,
-- preserving 'ELet' sharing via local cotangent accumulators).
scalarPartials2 ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  Int ->
  Int ->
  RawExpr a ->
  (RawExpr a, RawExpr a)
scalarPartials2 v1 v2 expr =
  runST $ do
    r1 <- newSTRef (zeroRawExpr :: RawExpr a)
    r2 <- newSTRef (zeroRawExpr :: RawExpr a)
    let wrapLets :: [(Int, RawExpr a)] -> RawExpr a -> RawExpr a
        wrapLets ls body = foldr (\(vid, rhs) acc -> mkLet vid rhs acc) body ls
        go curLets letCots e c
          | isZeroRawExpr c = pure ()
          | otherwise = case e of
              EScalarVar _ vid _
                | vid == v1 -> modifySTRef' r1 (`addRawExpr` wrapLets curLets c)
                | vid == v2 -> modifySTRef' r2 (`addRawExpr` wrapLets curLets c)
                | Just cotRef <- IM.lookup vid letCots ->
                    let innerLets = case dropWhile ((/= vid) . fst) curLets of
                          (_ : rest) -> rest
                          [] -> []
                     in modifySTRef' cotRef (`addRawExpr` wrapLets innerLets c)
                | otherwise -> pure ()
              EUnOp _ op x ->
                let fp = unExpr (unOpDeriv1 op (rawExprToExpr x)) (1 + maxVarInExpr x)
                 in go curLets letCots x (mulRawExpr c fp)
              EBinOp _ op x y -> case op of
                BAdd -> go curLets letCots x c >> go curLets letCots y c
                BSub -> go curLets letCots x c >> go curLets letCots y (subRawExpr zeroRawExpr c)
                BMul -> go curLets letCots x (mulRawExpr c y) >> go curLets letCots y (mulRawExpr c x)
                _ ->
                  let l = 1 + max (maxVarInExpr x) (maxVarInExpr y)
                      (fxE, fyE) = binOpDeriv1 op (rawExprToExpr x) (rawExprToExpr y)
                   in go curLets letCots x (mulRawExpr c (unExpr fxE l)) >> go curLets letCots y (mulRawExpr c (unExpr fyE l))
              ESelect _ cond t f -> do
                go curLets letCots t (mkSelect cond c zeroRawExpr)
                go curLets letCots f (mkSelect cond zeroRawExpr c)
              EIf _ cond t f -> do
                go curLets letCots t (mkIf cond c zeroRawExpr)
                go curLets letCots f (mkIf cond zeroRawExpr c)
              ELet _ vid (rhs :: RawExpr b) body ->
                case eqT @a @b of
                  Just Refl -> do
                    vCotRef <- newSTRef (zeroRawExpr :: RawExpr a)
                    let curLets' = curLets <> [(vid, rhs)]
                        letCots' = IM.insert vid vCotRef letCots
                    go curLets' letCots' body c
                    vCot <- readSTRef vCotRef
                    go curLets letCots rhs (mkLet vid rhs vCot)
                  Nothing -> go curLets letCots body c
              EAnnotate _ _ x -> go curLets letCots x c
              _ -> pure ()
    go [] IM.empty expr (mkLit 1)
    (,) <$> readSTRef r1 <*> readSTRef r2

mkReadMTabA :: forall a j. (TensorScalar a) => Int -> SIx j -> IxExpr j -> RawExpr a
mkReadMTabA = mkReadMTab

zeroNodeA :: forall a j. (TensorScalar a) => SIx j -> RawNode j a
zeroNodeA = zeroRawNode

-- | Standard O(T) reverse scan using saved primal carries @primalYs@.
buildDirectScanRev ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  SIx i ->
  RawExpr a ->
  RawNode i a ->
  RawNode i a ->
  RawNode i a ->
  Int ->
  Int ->
  RawExpr a ->
  RawExpr a ->
  RawExpr Int64 ->
  Int ->
  RawNode i a
buildDirectScanRev sh initE xs primalYs cot cVar xVar dStepDc dStepDx nExpr lvl =
  let barCId = 0
      barXId = 1
      kVar = lvl
      tOrd = mkBinOp BSub (mkBinOp BSub nExpr (mkLit (1 :: Int64))) (mkOrd (RIxVar kVar sh))
      tIx = RIxFromOrd sh tOrd
      isZero = mkCmp CEq tOrd (mkLit (0 :: Int64))
      prevIx = RIxFromOrd sh (mkSelect isZero (mkLit (0 :: Int64)) (mkBinOp BSub tOrd (mkLit (1 :: Int64))))
      cPrev = mkSelect isZero initE (mkIndex primalYs prevIx)
      xCur = mkIndex xs tIx
      envSub = IM.fromList [(cVar, cPrev), (xVar, xCur)]
      dcE = substScalarVarsInExpr envSub dStepDc
      dxE = substScalarVarsInExpr envSub dStepDx
      totCot = addRawExpr (mkReadRef @a barCId) (mkIndex cot tIx)
      stms =
        [ STNewRef barCId (mkLit (0 :: a)),
          STNewMTab barXId sh (zeroNodeA @a sh),
          STFor
            sh
            kVar
            [ STNewRef 2 totCot,
              STWriteMTab barXId sh tIx (mulRawExpr (mkReadRef @a 2) dxE),
              STWriteRef barCId (mulRawExpr (mkReadRef @a 2) dcE)
            ]
        ]
   in mkRunST sh (STProgram stms barXId)

-- | Segmented O(sqrt T) checkpointed reverse scan: recomputes each B-element
-- segment locally from boundary carries stored every B steps!
buildCheckpointedScanRev ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Int ->
  SIx i ->
  RawExpr a ->
  RawNode i a ->
  RawNode i a ->
  RawNode i a ->
  Int ->
  Int ->
  RawExpr a ->
  RawExpr a ->
  RawExpr a ->
  RawExpr Int64 ->
  Int ->
  RawNode i a
buildCheckpointedScanRev stride sh initE xs primalYs cot cVar xVar stepE dStepDc dStepDx nExpr lvl =
  case sixStaticSize sh of
    Just n | n > 0 ->
      let b = max 1 (min stride n)
          nBlocks = (n + b - 1) `div` b
       in case (someNatVal (fromIntegral nBlocks), someNatVal (fromIntegral b)) of
            (SomeNat pNB, SomeNat pB) ->
              let nbSh = SIxFin pNB
                  bSh = SIxFin pB
                  barCId = 0
                  barXId = 1
                  segId = 3  -- tiny local segment carries (size b!)
                  curCId = 4
                  bVar = lvl
                  jVar = lvl + 1
                  -- Extract ONLY the O(sqrt T) block-boundary carries from the
                  -- already-computed forward scan `primalYs` (eliminating a
                  -- duplicate full T-step forward pass while letting `primalYs`
                  -- be freed before backward rematerialization!).
                  blkOrd = mkOrd (RIxVar bVar nbSh)
                  isBlk0 = mkCmp CEq blkOrd (mkLit (0 :: Int64))
                  prevBlkOrd = mkBinOp BSub (mkBinOp BMul blkOrd (mkLit (fromIntegral b :: Int64))) (mkLit (1 :: Int64))
                  prevBlkIx = RIxFromOrd sh (mkSelect isBlk0 (mkLit (0 :: Int64)) prevBlkOrd)
                  ckptNode = mkFor nbSh bVar (mkSelect isBlk0 initE (mkIndex primalYs prevBlkIx))
                  -- Reverse pass over blocks: rematerialize local segment segId of size b, then backprop!
                  revBOrd = mkBinOp BSub (mkLit (fromIntegral (nBlocks - 1) :: Int64)) (mkOrd (RIxVar bVar nbSh))
                  revBIx = RIxFromOrd nbSh revBOrd
                  segStartOrd = mkBinOp BMul revBOrd (mkLit (fromIntegral b :: Int64))
                  rematOrd = mkBinOp BAdd segStartOrd (mkOrd (RIxVar jVar bSh))
                  inRangeRemat = mkCmp CLt rematOrd nExpr
                  rematIx = RIxFromOrd sh (mkSelect inRangeRemat rematOrd (mkLit (0 :: Int64)))
                  rematStepSub = substScalarVarsInExpr (IM.fromList [(cVar, mkReadRef @a curCId), (xVar, mkIndex xs rematIx)]) stepE
                  revJOrd = mkBinOp BSub (mkLit (fromIntegral (b - 1) :: Int64)) (mkOrd (RIxVar jVar bSh))
                  revJIx = RIxFromOrd bSh revJOrd
                  revGlobalOrd = mkBinOp BAdd segStartOrd revJOrd
                  inRangeRev = mkCmp CLt revGlobalOrd nExpr
                  revGlobalIx = RIxFromOrd sh (mkSelect inRangeRev revGlobalOrd (mkLit (0 :: Int64)))
                  cPrevHere = mkReadMTabA @a segId bSh revJIx
                  xHere = mkIndex xs revGlobalIx
                  revSub = IM.fromList [(cVar, cPrevHere), (xVar, xHere)]
                  dcE = substScalarVarsInExpr revSub dStepDc
                  dxE = substScalarVarsInExpr revSub dStepDx
                  totCot = addRawExpr (mkReadRef @a barCId) (mkIndex cot revGlobalIx)
                  revStms =
                    [ STNewRef curCId initE,
                      STNewRef barCId (mkLit (0 :: a)),
                      STNewMTab barXId sh (zeroNodeA @a sh),
                      STNewMTab segId bSh (zeroNodeA @a bSh),
                      STFor
                        nbSh
                        bVar
                        [ STWriteRef curCId (mkIndex ckptNode revBIx),
                          -- Local rematerialization of this B-step block
                          STFor
                            bSh
                            jVar
                            [ STWriteMTab segId bSh (RIxVar jVar bSh) (mkReadRef @a curCId),
                              STWhen
                                inRangeRemat
                                [ STNewRef 6 rematStepSub,
                                  STWriteRef curCId (mkReadRef @a 6)
                                ]
                            ],
                          -- Local reverse pass through the B-step block
                          STFor
                            bSh
                            jVar
                            [ STWhen
                                inRangeRev
                                [ STNewRef 7 totCot,
                                  STWriteMTab barXId sh revGlobalIx (mulRawExpr (mkReadRef @a 7) dxE),
                                  STWriteRef barCId (mulRawExpr (mkReadRef @a 7) dcE)
                                ]
                            ]
                        ]
                    ]
               in mkRunST sh (STProgram revStms barXId)
    _ ->
      -- Dynamic or empty shapes: fall back to direct scan
      buildDirectScanRev sh initE xs primalYs cot cVar xVar dStepDc dStepDx nExpr lvl

buildScanBarInit ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  SIx i ->
  RawExpr a ->
  RawNode i a ->
  RawNode i a ->
  RawNode i a ->
  Int ->
  Int ->
  RawExpr a ->
  RawExpr Int64 ->
  Int ->
  RawExpr a
buildScanBarInit sh initE xs primalYs cot cVar xVar dStepDc nExpr lvl =
  let barCId = 0
      kVar = lvl
      tOrd = mkBinOp BSub (mkBinOp BSub nExpr (mkLit (1 :: Int64))) (mkOrd (RIxVar kVar sh))
      tIx = RIxFromOrd sh tOrd
      isZero = mkCmp CEq tOrd (mkLit (0 :: Int64))
      prevIx = RIxFromOrd sh (mkSelect isZero (mkLit (0 :: Int64)) (mkBinOp BSub tOrd (mkLit (1 :: Int64))))
      cPrev = mkSelect isZero initE (mkIndex primalYs prevIx)
      xCur = mkIndex xs tIx
      dcE = substScalarVarsInExpr (IM.fromList [(cVar, cPrev), (xVar, xCur)]) dStepDc
      totCot = addRawExpr (mkReadRef @a barCId) (mkIndex cot tIx)
      stms =
        [ STNewRef barCId (mkLit (0 :: a)),
          STFor
            sh
            kVar
            [ STNewRef 2 totCot,
              STWriteRef barCId (mulRawExpr (mkReadRef @a 2) dcE)
            ]
        ]
   in mkRunSTScalar (STProgram stms (mkReadRef @a barCId))

--------------------------------------------------------------------------------
-- 2E. General `TensorST` Reverse Mode (`NRunST` & `ERunSTScalar`)
--------------------------------------------------------------------------------

data STExtDep a where
  STExtDep :: !(SIx j) -> !(RawNode j a) -> STExtDep a

-- | Collect all unique external 'RawNode' dependencies read inside an 'STProgram'.
collectSTExtDeps :: forall a. (TensorScalar a) => [STStmt] -> Map.Map Digest (STExtDep a)
collectSTExtDeps = foldl' goStmt Map.empty
  where
    goStmt m = \case
      STNewRef _ e -> goE m e
      STWriteRef _ e -> goE m e
      STNewMTab _ s (n :: RawNode j b) ->
        case eqT @a @b of
          Just Refl -> Map.insert (rawNodeDigest n) (STExtDep s n) m
          Nothing -> m
      STWriteMTab _ _ ix e -> goE (goIx m ix) e
      STAtomicAddMTab _ _ ix e -> goE (goIx m ix) e
      STFor _ _ body -> foldl' goStmt m body
      STWhile c body -> foldl' goStmt (goE m c) body
      STWhen c body -> foldl' goStmt (goE m c) body
      STParFor _ _ body -> foldl' goStmt m body
      STReduce _ _ _ body _ -> goE m body
      STContractUpdate _ _ sA sB sC _ ->
        foldl' goE m (concatMap (\s -> [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]) [sA, sB, sC])
    goIx :: forall k. Map.Map Digest (STExtDep a) -> IxExpr k -> Map.Map Digest (STExtDep a)
    goIx m = \case
      RIxPair x y -> goIx (goIx m x) y
      RIxFst p -> goIx m p
      RIxSnd p -> goIx m p
      RIxInL _ x -> goIx m x
      RIxInR _ x -> goIx m x
      RIxTag _ x -> goIx m x
      RIxUntag x -> goIx m x
      RIxApplyIso _ x -> goIx m x
      RIxApplyPrism _ x -> goIx m x
      RIxFromOrd _ e -> goE m e
      _ -> m
    goE :: forall b. Map.Map Digest (STExtDep a) -> RawExpr b -> Map.Map Digest (STExtDep a)
    goE m = \case
      EOrd _ ix -> goIx m ix
      EUnOp _ _ x -> goE m x
      ERealPart _ x -> goE m x
      EImagPart _ x -> goE m x
      EMkComplex _ re im -> goE (goE m re) im
      EBinOp _ _ x y -> goE (goE m x) y
      ECmp _ _ x y -> goE (goE m x) y
      ESelect _ c t f -> goE (goE (goE m c) t) f
      EIf _ c t f -> goE (goE (goE m c) t) f
      ELet _ _ rhs body -> goE (goE m rhs) body
      ECast _ x -> goE m x
      EIndex _ (n :: RawNode j b) ix ->
        let m1 = goIx m ix
         in case eqT @a @b of
              Just Refl -> Map.insert (rawNodeDigest n) (STExtDep (rawNodeShape n) n) m1
              Nothing -> m1
      EReduce _ _ _ _ body -> goE m body
      EScalarPrim _ _ args -> goH m args
      EAnnotate _ _ x -> goE m x
      EReadMTab _ _ _ ix -> goIx m ix
      ERunSTScalar _ (STProgram stms r) -> goE (foldl' goStmt m stms) r
      EGuardedAffine _ _ ix _ body -> goE (goIx m ix) body
      _ -> m
    goH :: Map.Map Digest (STExtDep a) -> HExprArgs ts -> Map.Map Digest (STExtDep a)
    goH m HANil = m
    goH m (HACons e rest) = goH (goE m e) rest

data TapeBuildState a = TapeBuildState
  { tbNextId :: !Int,
    tbNextVar :: !Int,
    tbInitStmts :: ![STStmt], -- tape & adjoint MTab/TRef allocations before forward pass
    tbBarOffset :: !Int,
    tbExtBarIds :: !(Map.Map Digest Int),
    tbMTabInitDeps :: !(IM.IntMap Digest), -- mtabId -> digest of initNode
    tbRefShapes :: !(IM.IntMap (SomeSIx)) -- mtabId -> shape
  }

type TapeM a = State (TapeBuildState a)

allocTBId :: TapeM a Int
allocTBId = do
  i <- gets tbNextId
  modify' (\st -> st {tbNextId = i + 1})
  pure i

allocTBVar :: TapeM a Int
allocTBVar = do
  v <- gets tbNextVar
  modify' (\st -> st {tbNextVar = v + 1})
  pure v

emitTBInit :: STStmt -> TapeM a ()
emitTBInit s = modify' (\st -> st {tbInitStmts = tbInitStmts st <> [s]})

-- | Represent the active loop-history shape and current forward/reverse index
-- expression for saving overwritten STRef/MTab/STWhen values inside loops.
data HistCtx where
  HistEmpty :: HistCtx
  HistLoop :: !(SIx h) -> !(IxExpr h) -> !(IxExpr h) -> HistCtx

extendHist :: HistCtx -> SIx l -> IxExpr l -> IxExpr l -> HistCtx
extendHist HistEmpty lSh fIx rIx = HistLoop lSh fIx rIx
extendHist (HistLoop hSh hFIx hRIx) lSh fIx rIx =
  HistLoop (SIxProd hSh lSh) (RIxPair hFIx fIx) (RIxPair hRIx rIx)

-- | Reverse-mode AD for 'NRunST' ('TensorST'): executes a taped forward pass
-- saving overwritten 'TRef'/'MTab' values and 'STWhile' trip counts, seeds the
-- frozen result's adjoint MTab with @cot@, executes statements in exact reverse
-- order restoring pre-write primal values, and returns the accumulated gradient
-- for every external 'RawNode' dependency.
backpropRunST ::
  forall i a s.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  SIx i ->
  STProgram Int ->
  RawNode i a ->
  ST s ()
backpropRunST cfg addAdj _outSh (STProgram stms resId) cot = do
  let extDeps = collectSTExtDeps @a stms
  when (not (Map.null extDeps)) $ do
    let barOff = 1 + maxSTId stms
        initNextId = 2 * barOff + 10
        initNextVar = 2 + maximum (0 : maxVarInNode cot : [maxVarInNode n | STExtDep _ n <- Map.elems extDeps])
        (extPairs, st0) =
          runState
            ( mapM
                ( \(dig, STExtDep sh _) -> do
                    eid <- allocTBId
                    emitTBInit (STNewMTab eid sh (zeroNodeA @a sh))
                    pure (dig, eid)
                )
                (Map.toList extDeps)
            )
            TapeBuildState
              { tbNextId = initNextId,
                tbNextVar = initNextVar,
                tbInitStmts = [],
                tbBarOffset = barOff,
                tbExtBarIds = Map.empty,
                tbMTabInitDeps = IM.empty,
                tbRefShapes = IM.empty
              }
        extBarMap = Map.fromList extPairs
        st1 = st0 {tbExtBarIds = extBarMap}
        ((fwdStms, revStms), stFinal) =
          runState (compileSTPair @a cfg HistEmpty stms) st1
        -- Seed barMTab[resId] with cot before reverse pass
        seedVar = tbNextVar stFinal
        seedResStmts =
          [ STParFor
              (rawNodeShape cot)
              seedVar
              [ STWriteMTab (resId + barOff) (rawNodeShape cot) (RIxVar seedVar (rawNodeShape cot)) (mkIndex cot (RIxVar seedVar (rawNodeShape cot)))
              ]
          ]
        -- After reverse pass, fold each STNewMTab's final barMTab into its initNode's extBarMTab!
        foldInitBarStmts =
          concat
            [ case (IM.lookup tid (tbRefShapes stFinal), Map.lookup initDig extBarMap) of
                (Just (SomeSIx mSh), Just extBarId) ->
                  let v = tbNextVar stFinal + 1 + tid
                      ix = RIxVar v mSh
                      prevE = mkReadMTabA @a extBarId mSh ix
                      barE = mkReadMTabA @a (tid + barOff) mSh ix
                   in [ STParFor mSh v [STWriteMTab extBarId mSh ix (addRawExpr prevE barE)] ]
                _ -> []
              | (tid, initDig) <- IM.toList (tbMTabInitDeps stFinal)
            ]
        fullStms = tbInitStmts stFinal <> fwdStms <> seedResStmts <> revStms <> foldInitBarStmts
    -- Emit one frozen gradient MTab per external dependency node!
    forM_ (Map.toList extDeps) $ \(dig, STExtDep sh extNode) ->
      case Map.lookup dig extBarMap of
        Just extBarId -> addAdj extNode (mkRunST sh (STProgram fullStms extBarId))
        Nothing -> pure ()

-- | Reverse-mode AD for 'ERunSTScalar' inside a scalar expression context.
backpropRunSTScalar ::
  forall a s.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  [(SomeSIx, Int)] ->
  [RawExpr Bool] ->
  STProgram (RawExpr a) ->
  RawExpr a ->
  ST s ()
backpropRunSTScalar cfg addAdj loops conds (STProgram stms resE) cotScalar0 = do
  -- Close any trivial SIxUnit enclosing loop variables to IxConst 0 SIxUnit so
  -- the emitted reverse NRunST is completely closed even without beta-fusion.
  let (unitVars, nonUnitLoops) =
        foldr
          ( \lv@(SomeSIx lSh, v0) (us, ns) ->
              case lSh of
                SIxUnit -> (v0 : us, ns)
                _ -> (us, lv : ns)
          )
          ([] :: [Int], [] :: [(SomeSIx, Int)])
          loops
      closeUnitE :: forall b. RawExpr b -> RawExpr b
      closeUnitE e =
        foldl' (\acc v0 -> substIxVarExpr v0 (RIxConst 0 SIxUnit) acc) e unitVars
      cotScalar = closeUnitE cotScalar0
      conds' = map closeUnitE conds
  let extDeps = collectSTExtDeps @a (stms <> [STNewRef (-1) resE])
  when (not (Map.null extDeps)) $ do
    let barOff = 1 + maxSTId stms
        initNextId = 2 * barOff + 10
        initNextVar = 2 + maximum (0 : map snd nonUnitLoops <> [maxVarInExpr resE, maxVarInExpr cotScalar])
        (extPairs, st0) =
          runState
            ( mapM
                ( \(dig, STExtDep sh _) -> do
                    eid <- allocTBId
                    emitTBInit (STNewMTab eid sh (zeroNodeA @a sh))
                    pure (dig, eid)
                )
                (Map.toList extDeps)
            )
            TapeBuildState
              { tbNextId = initNextId,
                tbNextVar = initNextVar,
                tbInitStmts = [],
                tbBarOffset = barOff,
                tbExtBarIds = Map.empty,
                tbMTabInitDeps = IM.empty,
                tbRefShapes = IM.empty
              }
        extBarMap = Map.fromList extPairs
        st1 = st0 {tbExtBarIds = extBarMap}
        ((fwdStms, revStms, seedResStms), stFinal) =
          runState
            ( do
                (fS, rS) <- compileSTPair @a cfg HistEmpty stms
                sS <- backpropSTExprM resE cotScalar
                pure (fS, rS, sS)
            )
            st1
        foldInitBarStmts =
          concat
            [ case (IM.lookup tid (tbRefShapes stFinal), Map.lookup initDig extBarMap) of
                (Just (SomeSIx mSh), Just extBarId) ->
                  let v = tbNextVar stFinal + 1 + tid
                      ix = RIxVar v mSh
                      prevE = mkReadMTabA @a extBarId mSh ix
                      barE = mkReadMTabA @a (tid + barOff) mSh ix
                   in [ STFor mSh v [STWriteMTab extBarId mSh ix (addRawExpr prevE barE)] ]
                _ -> []
              | (tid, initDig) <- IM.toList (tbMTabInitDeps stFinal)
            ]
        fullStms = tbInitStmts stFinal <> fwdStms <> seedResStms <> revStms <> foldInitBarStmts
        -- P3.5: When nonUnitLoops or conds' is non-empty, bind nonUnitLoops INSIDE
        -- the NRunST via STFor (resetting local refs/adjoint MTabs each iteration)
        -- so the emitted NRunST is 100% closed with zero leaked outer loop vars or STRefs!
        extBarIdSet = IS.fromList (Map.elems extBarMap)
        resetLocalInit = \case
          STNewRef rid initVal -> [STWriteRef rid initVal]
          STNewMTab tid mSh initNode
            | not (IS.member tid extBarIdSet) ->
                let rv = tbNextVar stFinal + 10000 + tid
                 in [STFor mSh rv [STWriteMTab tid mSh (RIxVar rv mSh) (mkIndex initNode (RIxVar rv mSh))]]
          _ -> []
        perIterBody =
          let coreBody = concatMap resetLocalInit (tbInitStmts stFinal) <> fwdStms <> seedResStms <> revStms <> foldInitBarStmts
           in foldr (\c acc -> [STWhen c acc]) coreBody conds'
        loopWrappedStms =
          tbInitStmts stFinal
            <> foldr (\(SomeSIx lSh, lVar) acc -> [STFor lSh lVar acc]) perIterBody nonUnitLoops
    -- For each external dep, emit a 100% closed mkRunST directly!
    forM_ (Map.toList extDeps) $ \(dig, STExtDep sh extNode) ->
      case Map.lookup dig extBarMap of
        Just extBarId ->
          let progStms = if null nonUnitLoops && null conds' then fullStms else loopWrappedStms
              innerNode = mkRunST sh (STProgram progStms extBarId)
           in addAdj extNode innerNode
        Nothing -> pure ()

-- | Compile a list of 'STStmt's into @(tapedForwardStmts, adjointReverseStmts)@.
compileSTPair ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  HistCtx ->
  [STStmt] ->
  TapeM a ([STStmt], [STStmt])
compileSTPair cfg hist = go [] []
  where
    go fAcc rAcc [] = pure (fAcc, rAcc)
    go fAcc rAcc (s : ss) = do
      (f1, r1) <- compileOneST cfg hist s
      go (fAcc <> f1) (r1 <> rAcc) ss

compileOneST ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  HistCtx ->
  STStmt ->
  TapeM a ([STStmt], [STStmt])
compileOneST cfg hist stmt = do
  barOff <- gets tbBarOffset
  case stmt of
    STNewRef rid (e :: RawExpr b) ->
      case eqT @a @b of
        Just Refl -> do
          -- Pre-allocate ref + adjoint ref outside loops so reverse pass can read/write them!
          emitTBInit (STNewRef rid (mkLit (0 :: a)))
          emitTBInit (STNewRef (rid + barOff) (mkLit (0 :: a)))
          (saveFwd, restoreRev) <- saveRefTape hist rid
          let fwd = saveFwd <> [STWriteRef rid e]
          cotSnapId <- allocTBId
          bpStmts <- backpropSTExprM e (mkReadRef @a cotSnapId)
          let rev =
                [ STNewRef cotSnapId (mkReadRef @a (rid + barOff)),
                  STWriteRef (rid + barOff) (mkLit (0 :: a))
                ]
                  <> restoreRev
                  <> bpStmts
          pure (fwd, rev)
        Nothing -> do
          -- Non-floating ref (e.g. Int64 counter or Bool): hoist zero-init outside loop
          emitTBInit (STNewRef rid (zeroRawExpr @b))
          pure ([STWriteRef rid e], [])
    STWriteRef rid (e :: RawExpr b) ->
      case eqT @a @b of
        Just Refl -> do
          (saveFwd, restoreRev) <- saveRefTape hist rid
          let fwd = saveFwd <> [STWriteRef rid e]
          cotSnapId <- allocTBId
          bpStmts <- backpropSTExprM e (mkReadRef @a cotSnapId)
          let rev =
                [ STNewRef cotSnapId (mkReadRef @a (rid + barOff)),
                  STWriteRef (rid + barOff) (mkLit (0 :: a))
                ]
                  <> restoreRev
                  <> bpStmts
          pure (fwd, rev)
        Nothing -> pure ([STWriteRef rid e], [])
    STNewMTab tid sh (initNode :: RawNode j b) ->
      case eqT @a @b of
        Just Refl -> do
          emitTBInit (STNewMTab tid sh initNode)
          emitTBInit (STNewMTab (tid + barOff) sh (zeroNodeA @a sh))
          modify' $ \st ->
            st
              { tbMTabInitDeps = IM.insert tid (rawNodeDigest initNode) (tbMTabInitDeps st),
                tbRefShapes = IM.insert tid (SomeSIx sh) (tbRefShapes st)
              }
          pure ([], [])
        Nothing -> do
          emitTBInit (STNewMTab tid sh initNode)
          pure ([], [])
    STWriteMTab tid sh ix (e :: RawExpr b) ->
      case eqT @a @b of
        Just Refl -> do
          (saveFwd, restoreRev, revIx) <- saveMTabElemTape hist tid sh ix
          let fwd = saveFwd <> [STWriteMTab tid sh ix e]
          cotSnapId <- allocTBId
          bpStmts <- backpropSTExprM e (mkReadRef @a cotSnapId)
          let rev =
                [ STNewRef cotSnapId (mkReadMTabA @a (tid + barOff) sh revIx),
                  STWriteMTab (tid + barOff) sh revIx (mkLit (0 :: a))
                ]
                  <> restoreRev
                  <> bpStmts
          pure (fwd, rev)
        Nothing -> pure ([STWriteMTab tid sh ix e], [])
    STAtomicAddMTab tid sh ix (e :: RawExpr b) ->
      case eqT @a @b of
        Just Refl -> do
          (saveFwd, restoreRev, revIx) <- saveMTabElemTape hist tid sh ix
          let fwd = saveFwd <> [STAtomicAddMTab tid sh ix e]
          cotSnapId <- allocTBId
          bpStmts <- backpropSTExprM e (mkReadRef @a cotSnapId)
          let rev =
                [ STNewRef cotSnapId (mkReadMTabA @a (tid + barOff) sh revIx)
                ]
                  <> restoreRev
                  <> bpStmts
          pure (fwd, rev)
        Nothing -> pure ([STAtomicAddMTab tid sh ix e], [])
    STFor sh v body -> do
      revLoopVar <- allocTBVar
      let nExpr = mkShapeSize sh
          revOrd = mkBinOp BSub (mkBinOp BSub nExpr (mkLit (1 :: Int64))) (mkOrd (RIxVar revLoopVar sh))
          revIx = RIxFromOrd sh revOrd
          hist' = extendHist hist sh (RIxVar v sh) revIx
      (fBody, rBody0) <- compileSTPair cfg hist' body
      -- Substitute loop variable v -> revIx in the reverse body!
      let rBody = map (substIxVarInSTStmt v revIx) rBody0
      pure ([STFor sh v fBody], [STFor sh revLoopVar rBody])
    STWhen cond body -> do
      (saveCondFwd, condRevExpr) <- saveBoolTape hist cond
      (fBody, rBody) <- compileSTPair cfg hist body
      pure
        ( saveCondFwd <> [STWhen cond fBody],
          [STWhen condRevExpr rBody]
        )
    STWhile cond body -> do
      let maxW = max 1 (adMaxWhileIters cfg)
      case someNatVal (fromIntegral maxW) of
        SomeNat pW -> do
          let wSh = SIxFin pW
          cntRefId <- allocTBId
          emitTBInit (STNewRef cntRefId (mkLit (0 :: Int64)))
          (saveCntFwd, restoreCntRev) <- saveInt64Tape hist cntRefId
          revKVar <- allocTBVar
          let curIter = mkReadRef @Int64 cntRefId
              fwdIterIx = RIxFromOrd wSh curIter
              revCnt = mkReadRef @Int64 cntRefId
              revIterOrd = mkBinOp BSub (mkBinOp BSub revCnt (mkLit (1 :: Int64))) (mkOrd (RIxVar revKVar wSh))
              inBoundsRev = mkCmp CLt (mkOrd (RIxVar revKVar wSh)) revCnt
              revIterIx = RIxFromOrd wSh (mkSelect inBoundsRev revIterOrd (mkLit (0 :: Int64)))
              hist' = extendHist hist wSh fwdIterIx revIterIx
          (fBody, rBody) <- compileSTPair cfg hist' body
          let guardCond = mkBinOp BAnd cond (mkCmp CLt curIter (mkLit (fromIntegral maxW :: Int64)))
              fwd =
                saveCntFwd
                  <> [ STWriteRef cntRefId (mkLit (0 :: Int64)),
                       STWhile
                         guardCond
                         ( fBody
                             <> [STWriteRef cntRefId (mkBinOp BAdd curIter (mkLit (1 :: Int64)))]
                         )
                     ]
              rev =
                [ STFor wSh revKVar [STWhen inBoundsRev rBody]
                ]
                  <> restoreCntRev
          pure (fwd, rev)
    STParFor sh v body ->
      case validateSTStmts True IS.empty body of
        Left _ -> compileSTPair cfg hist [STFor sh v body]
        Right () -> compileParForST @a cfg hist sh v body
    STReduce (mon :: MonoidSpec b) sh v body rid ->
      if msFastKind mon == MonoidFastCustom
        then
          let stepE =
                substScalarVarsInExpr
                  (IM.fromList [(msLhsVar mon, mkReadRef @b rid), (msRhsVar mon, body)])
                  (msCombine mon)
           in compileSTPair cfg hist [STWriteRef rid (msEmpty mon), STFor sh v [STWriteRef rid stepE]]
        else compileSTPair cfg hist [STWriteRef rid (mkReduce mon sh v body)]
    STContractUpdate {} ->
      error "Janus.Tensor.AD.Reverse: direct reverse-mode AD through STContractUpdate requires a custom AD boundary (callADPrim)"

saveRefTape ::
  forall a.
  (TensorScalar a, Floating a, Show a) =>
  HistCtx ->
  Int ->
  TapeM a ([STStmt], [STStmt])
saveRefTape HistEmpty rid = do
  snapId <- allocTBId
  emitTBInit (STNewRef snapId (mkLit (0 :: a)))
  pure ([STWriteRef snapId (mkReadRef @a rid)], [STWriteRef rid (mkReadRef @a snapId)])
saveRefTape (HistLoop hSh fIx rIx) rid = do
  tapeId <- allocTBId
  emitTBInit (STNewMTab tapeId hSh (zeroNodeA @a hSh))
  pure
    ( [STWriteMTab tapeId hSh fIx (mkReadRef @a rid)],
      [STWriteRef rid (mkReadMTabA @a tapeId hSh rIx)]
    )

saveInt64Tape :: HistCtx -> Int -> TapeM a ([STStmt], [STStmt])
saveInt64Tape HistEmpty rid = do
  snapId <- allocTBId
  emitTBInit (STNewRef snapId (mkLit (0 :: Int64)))
  pure ([STWriteRef snapId (mkReadRef @Int64 rid)], [STWriteRef rid (mkReadRef @Int64 snapId)])
saveInt64Tape (HistLoop hSh fIx rIx) rid = do
  tapeId <- allocTBId
  emitTBInit (STNewMTab tapeId hSh (mkFor hSh 0 (mkLit (0 :: Int64))))
  pure
    ( [STWriteMTab tapeId hSh fIx (mkReadRef @Int64 rid)],
      [STWriteRef rid (mkReadMTabA @Int64 tapeId hSh rIx)]
    )

saveBoolTape :: HistCtx -> RawExpr Bool -> TapeM a ([STStmt], RawExpr Bool)
saveBoolTape HistEmpty cond = do
  snapId <- allocTBId
  emitTBInit (STNewRef snapId (mkLit False))
  pure ([STWriteRef snapId cond], mkReadRef @Bool snapId)
saveBoolTape (HistLoop hSh fIx rIx) cond = do
  tapeId <- allocTBId
  emitTBInit (STNewMTab tapeId hSh (mkFor hSh 0 (mkLit False)))
  pure
    ( [STWriteMTab tapeId hSh fIx cond],
      mkReadMTabA @Bool tapeId hSh rIx
    )

saveMTabElemTape ::
  forall j a.
  (TensorScalar a, Floating a, Show a) =>
  HistCtx ->
  Int ->
  SIx j ->
  IxExpr j ->
  TapeM a ([STStmt], [STStmt], IxExpr j)
saveMTabElemTape HistEmpty tid sh ix
  | ixHasNoSTReads ix = do
      snapValId <- allocTBId
      emitTBInit (STNewRef snapValId (mkLit (0 :: a)))
      pure
        ( [STWriteRef snapValId (mkReadMTabA @a tid sh ix)],
          [STWriteMTab tid sh ix (mkReadRef @a snapValId)],
          ix
        )
  | otherwise = do
      snapValId <- allocTBId
      snapOrdId <- allocTBId
      emitTBInit (STNewRef snapValId (mkLit (0 :: a)))
      emitTBInit (STNewRef snapOrdId (mkLit (0 :: Int64)))
      let revIx = RIxFromOrd sh (mkReadRef @Int64 snapOrdId)
      pure
        ( [ STWriteRef snapOrdId (mkOrd ix),
            STWriteRef snapValId (mkReadMTabA @a tid sh ix)
          ],
          [ STWriteMTab tid sh revIx (mkReadRef @a snapValId)
          ],
          revIx
        )
saveMTabElemTape (HistLoop hSh fIx rIx) tid sh ix
  | ixHasNoSTReads ix = do
      tapeValId <- allocTBId
      emitTBInit (STNewMTab tapeValId hSh (zeroNodeA @a hSh))
      let revVal = mkReadMTabA @a tapeValId hSh rIx
      pure
        ( [STWriteMTab tapeValId hSh fIx (mkReadMTabA @a tid sh ix)],
          [STWriteMTab tid sh ix revVal],
          ix
        )
  | otherwise = do
      tapeValId <- allocTBId
      tapeOrdId <- allocTBId
      emitTBInit (STNewMTab tapeValId hSh (zeroNodeA @a hSh))
      emitTBInit (STNewMTab tapeOrdId hSh (mkFor hSh 0 (mkLit (0 :: Int64))))
      let revOrd = mkReadMTabA @Int64 tapeOrdId hSh rIx
          revIx = RIxFromOrd sh revOrd
          revVal = mkReadMTabA @a tapeValId hSh rIx
      pure
        ( [ STWriteMTab tapeOrdId hSh fIx (mkOrd ix),
            STWriteMTab tapeValId hSh fIx (mkReadMTabA @a tid sh ix)
          ],
          [ STWriteMTab tid sh revIx revVal
          ],
          revIx
        )

-- | True when an index expression reads no mutable 'TRef' or 'MTab' (and
-- contains no 'ERunSTScalar'), so its value in the reverse pass after loop-var
-- substitution is identical to the forward pass without taping its ordinal.
ixHasNoSTReads :: IxExpr k -> Bool
ixHasNoSTReads = goIx
  where
    goIx :: IxExpr m -> Bool
    goIx = \case
      RIxPair a b -> goIx a && goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e
      _ -> True

    goE :: RawExpr b -> Bool
    goE = \case
      EReadSTRef {} -> False
      EReadMTab {} -> False
      ERunSTScalar {} -> False
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x && goE y
      ECmp _ _ x y -> goE x && goE y
      ESelect _ c t f -> goE c && goE t && goE f
      EIf _ c t f -> goE c && goE t && goE f
      ELet _ _ r b -> goE r && goE b
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r && goE i
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ _ b -> goE b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EGuardedAffine _ _ ix _ b -> goIx ix && goE b
      _ -> True

    goH :: HExprArgs ts -> Bool
    goH HANil = True
    goH (HACons e r) = goE e && goH r

data VarPosStep
  = VP_Fst
  | VP_Snd
  | VP_InL
  | VP_InR
  | VP_Tag
  | VP_Untag
  | VP_Iso !BS.ByteString
  deriving stock (Eq)

isEtaVar :: Int -> IxExpr k -> Bool
isEtaVar v = \case
  RIxVar v' _ -> v' == v
  RIxPair (RIxFst a) (RIxSnd b) -> isEtaVar v a && isEtaVar v b
  _ -> False

-- | Extract a fixed injective projection path locating loop variable @v@
-- inside @ix@. If every write to a given 'MTab' in an 'STParFor' shares the
-- exact same @Just path@, writes from distinct iterations @v1 /= v2@ are
-- guaranteed disjoint (zero atomics needed).
extractVarPos :: Int -> IxExpr k -> Maybe [VarPosStep]
extractVarPos v ix0
  | isEtaVar v ix0 = Just []
  | otherwise = case ix0 of
      RIxPair a b ->
        case extractVarPos v a of
          Just p -> Just (VP_Fst : p)
          Nothing -> (VP_Snd :) <$> extractVarPos v b
      RIxInL _ a -> (VP_InL :) <$> extractVarPos v a
      RIxInR _ b -> (VP_InR :) <$> extractVarPos v b
      RIxTag _ a -> (VP_Tag :) <$> extractVarPos v a
      RIxUntag a -> (VP_Untag :) <$> extractVarPos v a
      RIxApplyIso iso a -> (VP_Iso (isoDigest iso) :) <$> extractVarPos v a
      _ -> Nothing

-- | Compile a validated 'STParFor' into a parallel taped forward 'STParFor'
-- and a parallel reverse 'STParFor' (privatizing thread-local 'TRef's via
-- end-of-iteration tapes, reducing outer 'TRef' adjoints via parallel
-- 'STReduce', keeping provably disjoint 'MTab' adjoints zero-atomic, and
-- lowering potentially colliding 'MTab' adjoint accumulations to
-- 'STAtomicAddMTab').
compileParForST ::
  forall a i.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  HistCtx ->
  SIx i ->
  Int ->
  [STStmt] ->
  TapeM a ([STStmt], [STStmt])
compileParForST cfg hist sh v body = do
  barOff <- gets tbBarOffset
  revLoopVar <- allocTBVar
  let revVarIx = RIxVar revLoopVar sh
      hist' = extendHist hist sh (RIxVar v sh) revVarIx
  initsBefore <- gets tbInitStmts
  modify' (\st -> st {tbInitStmts = []})
  (fBody0, rBody0) <- compileSTPair @a cfg hist' body
  newInits <- gets tbInitStmts
  modify' (\st -> st {tbInitStmts = initsBefore})
  -- Separate outer MTab tape allocations from local TRef inits created for `body`.
  let isRefInit = \case
        STNewRef {} -> True
        _ -> False
      (refInitsRaw, mtabInits) = partition isRefInit newInits
      dedupRefInits _ [] = []
      dedupRefInits seen (s@(STNewRef rid _) : rest)
        | IS.member rid seen = dedupRefInits seen rest
        | otherwise = s : dedupRefInits (IS.insert rid seen) rest
      dedupRefInits seen (s : rest) = s : dedupRefInits seen rest
      refInits = dedupRefInits IS.empty refInitsRaw
      refInitIds = IS.fromList [rid | STNewRef rid _ <- refInits]
      -- A ref init `rid` is a local adjoint ref iff `rid >= barOff` and
      -- `rid - barOff` is also a local ref init created inside this parFor.
      isLocalBarRef rid = rid >= barOff && IS.member (rid - barOff) refInitIds
  mapM_ emitTBInit mtabInits
  let rBody1 = map (substIxVarInSTStmt v revVarIx) rBody0
      rBodyReadRefs = stStmtsReadRefs rBody1
  -- Privatize local TRef inits into fInit / fEnd / rInit.
  (fInit, fEnd, rInitLocal) <-
    case hist' of
      HistEmpty -> error "compileParForST: extendHist returned HistEmpty"
      HistLoop hSh fIx' rIx' -> do
        let goRef :: ([STStmt], [STStmt], [STStmt]) -> STStmt -> TapeM a ([STStmt], [STStmt], [STStmt])
            goRef (fiAcc, feAcc, riAcc) = \case
              STNewRef rid (initE :: RawExpr b)
                | isLocalBarRef rid ->
                    pure (fiAcc, feAcc, riAcc <> [STNewRef rid initE])
                | otherwise -> do
                    let fInit1 = [STNewRef rid initE]
                    if IS.member rid rBodyReadRefs
                      then do
                        endTapeId <- allocTBId
                        emitTBInit (STNewMTab endTapeId hSh (mkFor hSh 0 (zeroRawExpr @b)))
                        let fEnd1 = [STWriteMTab endTapeId hSh fIx' (mkReadRef @b rid)]
                            rInit1 = [STNewRef rid (mkReadMTab endTapeId hSh rIx' :: RawExpr b)]
                        pure (fiAcc <> fInit1, feAcc <> fEnd1, riAcc <> rInit1)
                      else pure (fiAcc <> fInit1, feAcc, riAcc <> [STNewRef rid initE])
              _ -> pure (fiAcc, feAcc, riAcc)
        foldM goRef ([], [], []) refInits
  let fwdStmt = STParFor sh v (fInit <> fBody0 <> fEnd)
      -- Local refs in rBody1: those initialized in rInitLocal plus any STNewRef inside rBody1.
      rLocalRefs = IS.union (IS.fromList [rid | STNewRef rid _ <- rInitLocal]) (stStmtsDeclRefs rBody1)
      (outerRefIds, allOuterRefsFloat) = collectOuterRefWritesA @a rLocalRefs rBody1
  -- Plan parallelization of outer MTab adjoints in rBody1.
  case (allOuterRefsFloat, planRevParForMTabs barOff revLoopVar rBody1) of
    (True, Just atomicTids) -> do
      -- Privatize each outer TRef adjoint write via local accumulator + scratch MTab + STReduce.
      let goOuterRef (rInitAcc, rEndAcc, postAcc, refSubMap) outerBarRid = do
            locAccId <- allocTBId
            tmpTabId <- allocTBId
            redResId <- allocTBId
            redVar <- allocTBVar
            emitTBInit (STNewMTab tmpTabId sh (zeroNodeA @a sh))
            emitTBInit (STNewRef redResId (mkLit (0 :: a)))
            let rInit1 = [STNewRef locAccId (mkLit (0 :: a))]
                rEnd1 = [STWriteMTab tmpTabId sh revVarIx (mkReadRef @a locAccId)]
                post1 =
                  [ STReduce (addMonoidSpec @a) sh redVar (mkReadMTabA @a tmpTabId sh (RIxVar redVar sh)) redResId,
                    STWriteRef outerBarRid (addRawExpr (mkReadRef @a outerBarRid) (mkReadRef @a redResId))
                  ]
            pure (rInitAcc <> rInit1, rEndAcc <> rEnd1, postAcc <> post1, IM.insert outerBarRid locAccId refSubMap)
      (rInitOuter, rEndOuter, postRedStmts, refSubMap) <-
        foldM goOuterRef ([], [], [], IM.empty) (IS.toList outerRefIds)
      let rBodySub =
            if IM.null refSubMap
              then rBody1
              else rewriteRefIdsInSTStmts refSubMap rBody1
          rBodyAtom =
            if IS.null atomicTids
              then rBodySub
              else rewriteAtomicMTabsInSTStmts atomicTids rBodySub
          revStmts =
            [STParFor sh revLoopVar (rInitLocal <> rInitOuter <> rBodyAtom <> rEndOuter)]
              <> postRedStmts
      pure ([fwdStmt], revStmts)
    _ ->
      -- Defensive fallback: keep forward STParFor parallel, serialize reverse STFor.
      pure ([fwdStmt], [STFor sh revLoopVar (rInitLocal <> rBody1)])

stStmtsDeclRefs :: [STStmt] -> IS.IntSet
stStmtsDeclRefs = foldl' go IS.empty
  where
    go acc = \case
      STNewRef rid _ -> IS.insert rid acc
      STFor _ _ b -> IS.union acc (stStmtsDeclRefs b)
      STWhile _ b -> IS.union acc (stStmtsDeclRefs b)
      STWhen _ b -> IS.union acc (stStmtsDeclRefs b)
      STParFor _ _ b -> IS.union acc (stStmtsDeclRefs b)
      _ -> acc

stStmtsReadRefs :: [STStmt] -> IS.IntSet
stStmtsReadRefs = foldl' goS IS.empty
  where
    goS acc = \case
      STNewRef _ e -> IS.union acc (goE e)
      STWriteRef _ e -> IS.union acc (goE e)
      STWriteMTab _ _ ix e -> IS.union acc (IS.union (goIx ix) (goE e))
      STAtomicAddMTab _ _ ix e -> IS.union acc (IS.union (goIx ix) (goE e))
      STFor _ _ b -> IS.union acc (stStmtsReadRefs b)
      STWhile c b -> IS.union acc (IS.union (goE c) (stStmtsReadRefs b))
      STWhen c b -> IS.union acc (IS.union (goE c) (stStmtsReadRefs b))
      STParFor _ _ b -> IS.union acc (stStmtsReadRefs b)
      STReduce _ _ _ e _ -> IS.union acc (goE e)
      STContractUpdate _ _ sA sB sC _ ->
        IS.union acc (IS.unions (map goSl [sA, sB, sC]))
      STNewMTab {} -> acc
    goSl :: forall b. STMTabSlice b -> IS.IntSet
    goSl s = IS.unions (map goE [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s])
    goIx :: IxExpr k -> IS.IntSet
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
    goE :: RawExpr b -> IS.IntSet
    goE = \case
      EReadSTRef _ rid -> IS.singleton rid
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> IS.union (goE x) (goE y)
      ECmp _ _ x y -> IS.union (goE x) (goE y)
      ESelect _ c t f -> IS.union (goE c) (IS.union (goE t) (goE f))
      EIf _ c t f -> IS.union (goE c) (IS.union (goE t) (goE f))
      ELet _ _ r b -> IS.union (goE r) (goE b)
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> IS.union (goE r) (goE i)
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ _ b -> goE b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram stms r) -> IS.union (stStmtsReadRefs stms) (goE r)
      EGuardedAffine _ _ ix _ b -> IS.union (goIx ix) (goE b)
      _ -> IS.empty
    goH :: HExprArgs ts -> IS.IntSet
    goH HANil = IS.empty
    goH (HACons e r) = IS.union (goE e) (goH r)

collectOuterRefWritesA ::
  forall a.
  (TensorScalar a) =>
  IS.IntSet ->
  [STStmt] ->
  (IS.IntSet, Bool)
collectOuterRefWritesA localRefs = foldl' go (IS.empty, True)
  where
    go (acc, ok) = \case
      STWriteRef rid (_ :: RawExpr b)
        | IS.member rid localRefs -> (acc, ok)
        | Just Refl <- eqT @a @b -> (IS.insert rid acc, ok)
        | otherwise -> (IS.insert rid acc, False)
      STFor _ _ b ->
        let (a1, o1) = collectOuterRefWritesA @a localRefs b
         in (IS.union acc a1, ok && o1)
      STWhile _ b ->
        let (a1, o1) = collectOuterRefWritesA @a localRefs b
         in (IS.union acc a1, ok && o1)
      STWhen _ b ->
        let (a1, o1) = collectOuterRefWritesA @a localRefs b
         in (IS.union acc a1, ok && o1)
      STParFor _ _ b ->
        let (a1, o1) = collectOuterRefWritesA @a localRefs b
         in (IS.union acc a1, ok && o1)
      STReduce _ _ _ _ rid
        | IS.member rid localRefs -> (acc, ok)
        | otherwise -> (IS.insert rid acc, False)
      _ -> (acc, ok)

rewriteRefIdsInSTStmts :: IM.IntMap Int -> [STStmt] -> [STStmt]
rewriteRefIdsInSTStmts mp = map goST
  where
    subR rid = IM.findWithDefault rid rid mp
    goST = \case
      STNewRef rid e -> STNewRef rid (goE e)
      STWriteRef rid e -> STWriteRef (subR rid) (goE e)
      STNewMTab t s n -> STNewMTab t s n
      STWriteMTab t s ix e -> STWriteMTab t s (goIx ix) (goE e)
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s (goIx ix) (goE e)
      STFor s v b -> STFor s v (map goST b)
      STWhile c b -> STWhile (goE c) (map goST b)
      STWhen c b -> STWhen (goE c) (map goST b)
      STParFor s v b -> STParFor s v (map goST b)
      STReduce m s v e rid -> STReduce m s v (goE e) (subR rid)
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode (goSl sA) (goSl sB) (goSl sC) tri
    goSl :: forall b. STMTabSlice b -> STMTabSlice b
    goSl s =
      s
        { smsRowOff = goE (smsRowOff s),
          smsColOff = goE (smsColOff s),
          smsRows = goE (smsRows s),
          smsCols = goE (smsCols s),
          smsRowStride = goE (smsRowStride s)
        }
    goIx :: IxExpr k -> IxExpr k
    goIx = \case
      RIxPair a b -> RIxPair (goIx a) (goIx b)
      RIxFst p -> RIxFst (goIx p)
      RIxSnd p -> RIxSnd (goIx p)
      RIxInL s a -> RIxInL s (goIx a)
      RIxInR s b -> RIxInR s (goIx b)
      RIxTag p a -> RIxTag p (goIx a)
      RIxUntag a -> RIxUntag (goIx a)
      RIxApplyIso iso a -> RIxApplyIso iso (goIx a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (goIx a)
      RIxFromOrd s e -> RIxFromOrd s (goE e)
      other -> other
    goE :: RawExpr b -> RawExpr b
    goE = \case
      EReadSTRef _ rid -> mkReadRef (subR rid)
      EOrd _ ix -> mkOrd (goIx ix)
      EUnOp _ op x -> mkUnOp op (goE x)
      EBinOp _ op x y -> mkBinOp op (goE x) (goE y)
      ECmp _ op x y -> mkCmp op (goE x) (goE y)
      ESelect _ c t f -> mkSelect (goE c) (goE t) (goE f)
      EIf _ c t f -> mkIf (goE c) (goE t) (goE f)
      ELet _ v r b -> mkLet v (goE r) (goE b)
      ECast _ x -> mkCast (goE x)
      ERealPart _ x -> mkRealPart (goE x)
      EImagPart _ x -> mkImagPart (goE x)
      EMkComplex _ r i -> mkMkComplex (goE r) (goE i)
      EIndex _ n ix -> mkIndex n (goIx ix)
      EReduce _ mon s v b -> mkReduce mon s v (goE b)
      EScalarPrim _ sp args -> mkScalarPrim sp (goH args)
      EAnnotate _ a x -> mkAnnotateExpr a (goE x)
      EReadMTab _ t s ix -> mkReadMTab t s (goIx ix)
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar (STProgram (map goST stms) (goE r))
      EGuardedAffine _ aff ix dv b -> mkGuardedAffine aff (goIx ix) dv (goE b)
      other -> other
    goH :: HExprArgs ts -> HExprArgs ts
    goH HANil = HANil
    goH (HACons e r) = HACons (goE e) (goH r)

data MTabWriteKind
  = MWZero !(Maybe [VarPosStep])
  | MWAdd !(Maybe [VarPosStep])
  | MWOther !(Maybe [VarPosStep])

matchMTabAddUpdate :: Int -> IxExpr i -> RawExpr b -> Maybe (RawExpr b)
matchMTabAddUpdate tid ix = \case
  EBinOp _ BAdd (EReadMTab _ t' _ ix') delta
    | t' == tid && ixExprDigest ix' == ixExprDigest ix -> Just delta
  EBinOp _ BAdd delta (EReadMTab _ t' _ ix')
    | t' == tid && ixExprDigest ix' == ixExprDigest ix -> Just delta
  _ -> Nothing

-- | Analyze all adjoint 'MTab' writes (@tid >= barOff@) in a reverse 'STParFor'
-- body and determine which 'MTab's require 'STAtomicAddMTab' vs zero-atomic
-- direct 'STWriteMTab'. Returns 'Nothing' if any 'MTab' has an unsafe mix of
-- non-disjoint zeroing and accumulation.
planRevParForMTabs :: Int -> Int -> [STStmt] -> Maybe IS.IntSet
planRevParForMTabs barOff revLoopVar stms =
  let wMap = collect IM.empty stms
      decide kinds
        | all isZero kinds = Just False
        | allSameJustPos kinds = Just False
        | all isAdd kinds = Just True
        | otherwise = Nothing
      isZero (MWZero _) = True
      isZero _ = False
      isAdd (MWAdd _) = True
      isAdd _ = False
      posOf = \case
        MWZero p -> p
        MWAdd p -> p
        MWOther p -> p
      allSameJustPos ks = case map posOf ks of
        (Just p0 : ps) -> all (== Just p0) ps
        _ -> False
      goMap acc [] = Just acc
      goMap acc ((tid, ks) : rest) =
        case decide ks of
          Nothing -> Nothing
          Just True -> goMap (IS.insert tid acc) rest
          Just False -> goMap acc rest
   in goMap IS.empty (IM.toList wMap)
  where
    collect = foldl' goS
    addW tid k mp = IM.insertWith (<>) tid [k] mp
    goS mp = \case
      STWriteMTab tid _ ix rhs
        | tid >= barOff ->
            let p = extractVarPos revLoopVar ix
                wk
                  | Just _ <- matchMTabAddUpdate tid ix rhs = MWAdd p
                  | isZeroRawExpr rhs = MWZero p
                  | otherwise = MWOther p
             in addW tid wk mp
        | otherwise -> mp
      STAtomicAddMTab tid _ ix _
        | tid >= barOff -> addW tid (MWAdd (extractVarPos revLoopVar ix)) mp
        | otherwise -> mp
      STFor _ _ b -> collect mp b
      STWhile _ b -> collect mp b
      STWhen _ b -> collect mp b
      STParFor _ _ b -> collect mp b
      _ -> mp

rewriteAtomicMTabsInSTStmts :: IS.IntSet -> [STStmt] -> [STStmt]
rewriteAtomicMTabsInSTStmts atomicTids = map goST
  where
    goST = \case
      s@(STWriteMTab tid sh ix rhs)
        | IS.member tid atomicTids,
          Just delta <- matchMTabAddUpdate tid ix rhs ->
            STAtomicAddMTab tid sh ix delta
        | otherwise -> s
      STFor s v b -> STFor s v (map goST b)
      STWhile c b -> STWhile c (map goST b)
      STWhen c b -> STWhen c (map goST b)
      STParFor s v b -> STParFor s v (map goST b)
      other -> other

-- | Emit linear-time DAG reverse-mode 'STStmt's backpropagating @cot0@ through
-- a scalar expression inside 'TensorST', preserving both Merkle-DAG sharing
-- (e.g. nested @logAddExp@ / @select@ / @ifT@ chains in CTC DP) and 'ELet'
-- bindings via local adjoint 'TRef's, updating @barTRef@, @barMTab@, and
-- @barExtMTab@ accumulators in place!
backpropSTExprM ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  RawExpr a ->
  RawExpr a ->
  TapeM a [STStmt]
backpropSTExprM = backpropSTExprMDAG Map.empty IM.empty IM.empty

data STLetVal where
  STLetVal :: (TensorScalar b) => !(RawExpr b) -> STLetVal

backpropSTExprMDAG ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  Map.Map Digest Int -> -- enclosing scope shared node digest -> barRef ID
  IM.IntMap STLetVal -> -- ELet vid -> primal TRef read expr (any scalar type, for derivatives)
  IM.IntMap Int -> -- ELet vid -> barRef ID
  RawExpr a ->
  RawExpr a ->
  TapeM a [STStmt]
backpropSTExprMDAG outerBars letVals letBars expr0 cot0
  | isZeroRawExpr cot0 = pure []
  | Just barId <- Map.lookup (rawExprDigest expr0) outerBars =
      pure [STWriteRef barId (addRawExpr (mkReadRef @a barId) cot0)]
  | otherwise = do
      barOff <- gets tbBarOffset
      extMap <- gets tbExtBarIds
      let -- Substitute letVals into arbitrary-type primal subexpressions
          subPrimal :: forall c. (TensorScalar c) => RawExpr c -> RawExpr c
          subPrimal e
            | IM.null letVals = e
            | otherwise = goSub e
          goSub :: forall c. (TensorScalar c) => RawExpr c -> RawExpr c
          goSub = \case
            v@(EScalarVar _ vid _)
              | Just (STLetVal (repl :: RawExpr b)) <- IM.lookup vid letVals,
                Just Refl <- eqT @c @b -> repl
              | otherwise -> v
            EOrd _ ix -> mkOrd (goSubIx ix)
            EUnOp _ op x -> mkUnOp op (goSub x)
            EBinOp _ op x y -> mkBinOp op (goSub x) (goSub y)
            ECmp _ op x y -> mkCmp op (goSub x) (goSub y)
            ESelect _ c t f -> mkSelect (goSub c) (goSub t) (goSub f)
            EIf _ c t f -> mkIf (goSub c) (goSub t) (goSub f)
            ELet _ v r b ->
              if IM.member v letVals
                then mkLet v (goSub r) b
                else mkLet v (goSub r) (goSub b)
            ECast _ x -> mkCast (goSub x)
            ERealPart _ x -> mkRealPart (goSub x)
            EImagPart _ x -> mkImagPart (goSub x)
            EMkComplex _ r i -> mkMkComplex (goSub r) (goSub i)
            EIndex _ nd ix -> mkIndex nd (goSubIx ix)
            EReduce _ mon sh v b -> mkReduce mon sh v (goSub b)
            EScalarPrim _ sp args -> mkScalarPrim sp (goSubH args)
            EAnnotate _ attrs x -> mkAnnotateExpr attrs (goSub x)
            EReadMTab _ tid sh ix -> mkReadMTab tid sh (goSubIx ix)
            EGuardedAffine _ aff ix dv b -> mkGuardedAffine aff (goSubIx ix) dv (goSub b)
            other -> other
          goSubIx :: forall k. IxExpr k -> IxExpr k
          goSubIx = \case
            RIxPair x y -> RIxPair (goSubIx x) (goSubIx y)
            RIxFst p -> RIxFst (goSubIx p)
            RIxSnd p -> RIxSnd (goSubIx p)
            RIxInL s x -> RIxInL s (goSubIx x)
            RIxInR s x -> RIxInR s (goSubIx x)
            RIxTag p x -> RIxTag p (goSubIx x)
            RIxUntag x -> RIxUntag (goSubIx x)
            RIxApplyIso iso x -> RIxApplyIso iso (goSubIx x)
            RIxApplyPrism pr x -> RIxApplyPrism pr (goSubIx x)
            RIxFromOrd s e -> RIxFromOrd s (goSub e)
            other -> other
          goSubH :: forall ts. HExprArgs ts -> HExprArgs ts
          goSubH HANil = HANil
          goSubH (HACons e r) = HACons (goSub e) (goSubH r)
          isAtomicLeaf :: RawExpr a -> Bool
          isAtomicLeaf = \case
            ELit {} -> True
            EScalarVar {} -> True
            EOrd {} -> True
            EShapeSize {} -> True
            ECmp {} -> True
            ECast {} -> True
            EReadSTRef {} -> True
            EReadMTab {} -> True
            EIndex {} -> True
            _ -> False
          -- Pass 1: collect differentiable nodes reachable in this straight-line
          -- scope (never descending into EIf branches, EReduce bodies, or ELet bodies).
          collectOuter :: RawExpr a -> Set.Set Digest -> Set.Set Digest
          collectOuter e vis =
            let d = rawExprDigest e
             in if Set.member d vis || Map.member d outerBars
                  then vis
                  else
                    let vis1 = Set.insert d vis
                     in case e of
                          EUnOp _ _ x -> collectOuter x vis1
                          EBinOp _ _ x y -> collectOuter y (collectOuter x vis1)
                          ESelect _ _ t f -> collectOuter f (collectOuter t vis1)
                          EAnnotate _ _ x -> collectOuter x vis1
                          _ -> vis1
          outerSet = collectOuter expr0 Set.empty
          -- Pass 2: post-order DFS over outerSet, also discovering dependencies
          -- from EIf/EReduce/ELet bodies onto nodes already in outerSet so
          -- reverse topological order always differentiates consumers BEFORE producers.
          visitInnerRefs ::
            forall c.
            (TensorScalar c) =>
            RawExpr c ->
            (Set.Set Digest, [RawExpr a], Map.Map Digest Int, Set.Set Digest) ->
            (Set.Set Digest, [RawExpr a], Map.Map Digest Int, Set.Set Digest)
          visitInnerRefs e st@(vis, po, cnts, innerVis) =
            let d = rawExprDigest e
             in if Set.member d innerVis || Map.member d outerBars
                  then st
                  else case eqT @c @a of
                    Just Refl
                      | Set.member d outerSet ->
                          let (vis', po', cnts') = visitOuter e (vis, po, cnts)
                           in (vis', po', cnts', Set.insert d innerVis)
                    _ ->
                      let st1 = (vis, po, cnts, Set.insert d innerVis)
                       in case e of
                            EUnOp _ _ x -> visitInnerRefs x st1
                            EBinOp _ _ x y -> visitInnerRefs y (visitInnerRefs x st1)
                            ESelect _ _ t f -> visitInnerRefs f (visitInnerRefs t st1)
                            EIf _ _ t f -> visitInnerRefs f (visitInnerRefs t st1)
                            ELet _ _ r b -> visitInnerRefs b (visitInnerRefs r st1)
                            EReduce _ _ _ _ b -> visitInnerRefs b st1
                            EAnnotate _ _ x -> visitInnerRefs x st1
                            _ -> st1
          visitOuter ::
            RawExpr a ->
            (Set.Set Digest, [RawExpr a], Map.Map Digest Int) ->
            (Set.Set Digest, [RawExpr a], Map.Map Digest Int)
          visitOuter e (vis, po, cnts) =
            let d = rawExprDigest e
                cnts1 = Map.insertWith (+) d 1 cnts
             in if Set.member d vis || Map.member d outerBars
                  then (vis, po, cnts1)
                  else
                    let vis1 = Set.insert d vis
                        (vis2, po2, cnts2) = case e of
                          EUnOp _ _ x -> visitOuter x (vis1, po, cnts1)
                          EBinOp _ _ x y -> visitOuter y (visitOuter x (vis1, po, cnts1))
                          ESelect _ _ t f -> visitOuter f (visitOuter t (vis1, po, cnts1))
                          EIf _ _ t f ->
                            let (vA, pA, cA, _) = visitInnerRefs f (visitInnerRefs t (vis1, po, cnts1, Set.empty))
                             in (vA, pA, cA)
                          EReduce _ _ _ _ b ->
                            let (vA, pA, cA, _) = visitInnerRefs b (vis1, po, cnts1, Set.empty)
                             in (vA, pA, cA)
                          ELet _ _ (r :: RawExpr b) b ->
                            let (v0, p0, c0, i0) = visitInnerRefs r (vis1, po, cnts1, Set.empty)
                                (vA, pA, cA, _) = visitInnerRefs b (v0, p0, c0, i0)
                             in (vA, pA, cA)
                          EAnnotate _ _ x -> visitOuter x (vis1, po, cnts1)
                          _ -> (vis1, po, cnts1)
                     in (vis2, e : po2, cnts2)
          (_, topoNodes, edgeCounts) = visitOuter expr0 (Set.empty, [], Map.empty)
          -- Allocate a local barRef for any non-atomic node with >= 2 incoming edges
          -- (excluding root expr0 which receives cot0 directly).
          rootDig = rawExprDigest expr0
          sharedNodes =
            [ e
              | e <- topoNodes,
                let d = rawExprDigest e,
                d /= rootDig,
                not (isAtomicLeaf e),
                Map.findWithDefault 0 d edgeCounts >= 2
            ]
      sharedPairs <-
        mapM
          ( \e -> do
              bid <- allocTBId
              pure (rawExprDigest e, bid, e)
          )
          sharedNodes
      let localBars = Map.fromList [(d, bid) | (d, bid, _) <- sharedPairs]
          allBars = Map.union localBars outerBars
          initStms = [STNewRef bid (zeroRawExpr :: RawExpr a) | (_, bid, _) <- sharedPairs]
          -- Accumulate cotangent into a child expression: if it's in allBars,
          -- just add to its barRef; otherwise differentiate inline immediately!
          pushCot :: RawExpr a -> RawExpr a -> TapeM a [STStmt]
          pushCot e c
            | isZeroRawExpr c = pure []
            | Just bid <- Map.lookup (rawExprDigest e) allBars =
                pure [STWriteRef bid (addRawExpr (mkReadRef @a bid) c)]
            | otherwise = diffNode e c
          diffNode :: RawExpr a -> RawExpr a -> TapeM a [STStmt]
          diffNode expr c
            | isZeroRawExpr c = pure []
            | otherwise = case expr of
                ELit {} -> pure []
                EScalarVar _ vid _ ->
                  case IM.lookup vid letBars of
                    Just bid -> pure [STWriteRef bid (addRawExpr (mkReadRef @a bid) c)]
                    Nothing -> pure []
                EOrd {} -> pure []
                EShapeSize {} -> pure []
                EUnOp _ op x ->
                  let xP = subPrimal x
                      fp = unExpr (unOpDeriv1 op (rawExprToExpr xP)) (1 + maxVarInExpr xP)
                   in pushCot x (mulRawExpr c fp)
                EBinOp _ op x y -> case op of
                  BAdd -> (<>) <$> pushCot x c <*> pushCot y c
                  BSub -> (<>) <$> pushCot x c <*> pushCot y (subRawExpr zeroRawExpr c)
                  BMul -> (<>) <$> pushCot x (mulRawExpr c (subPrimal y)) <*> pushCot y (mulRawExpr c (subPrimal x))
                  _ ->
                    let xP = subPrimal x
                        yP = subPrimal y
                        l = 1 + max (maxVarInExpr xP) (maxVarInExpr yP)
                        (fxE, fyE) = binOpDeriv1 op (rawExprToExpr xP) (rawExprToExpr yP)
                     in (<>) <$> pushCot x (mulRawExpr c (unExpr fxE l)) <*> pushCot y (mulRawExpr c (unExpr fyE l))
                ECmp {} -> pure []
                ESelect _ cond t f ->
                  let condP = subPrimal cond
                   in (<>) <$> pushCot t (mkSelect condP c zeroRawExpr) <*> pushCot f (mkSelect condP zeroRawExpr c)
                EIf _ cond t f -> do
                  let condP = subPrimal cond
                  tStms <- backpropSTExprMDAG allBars letVals letBars t c
                  fStms <- backpropSTExprMDAG allBars letVals letBars f c
                  pure $
                    [STWhen condP tStms | not (null tStms)]
                      <> [STWhen (mkUnOp UNot condP) fStms | not (null fStms)]
                ELet _ vid (rhs :: RawExpr b) body -> do
                  valId <- allocTBId
                  let rhsP = subPrimal rhs
                      letVals' = IM.insert vid (STLetVal (mkReadRef @b valId)) letVals
                  case eqT @a @b of
                    Just Refl -> do
                      bid <- allocTBId
                      let letBars' = IM.insert vid bid letBars
                      bodyStms <- backpropSTExprMDAG allBars letVals' letBars' body c
                      rhsStms <- backpropSTExprMDAG allBars letVals letBars rhs (mkReadRef @a bid)
                      pure ([STNewRef valId rhsP, STNewRef bid (zeroRawExpr :: RawExpr a)] <> bodyStms <> rhsStms)
                    Nothing -> do
                      bodyStms <- backpropSTExprMDAG allBars letVals' letBars body c
                      pure (STNewRef valId rhsP : bodyStms)
                ECast {} -> pure []
                EReadSTRef _ rid ->
                  pure [STWriteRef (rid + barOff) (addRawExpr (mkReadRef @a (rid + barOff)) c)]
                EReadMTab _ tid sh ix ->
                  let prev = mkReadMTabA @a (tid + barOff) sh ix
                   in pure [STWriteMTab (tid + barOff) sh ix (addRawExpr prev c)]
                EIndex _ extNode ix ->
                  case Map.lookup (rawNodeDigest extNode) extMap of
                    Just extBarId ->
                      let sh = rawNodeShape extNode
                          prev = mkReadMTabA @a extBarId sh ix
                       in pure [STWriteMTab extBarId sh ix (addRawExpr prev c)]
                    Nothing -> pure []
                EReduce _ mon rSh rVar rBody -> do
                  let exprP = subPrimal expr
                      rBodyP = subPrimal rBody
                      l = 1 + max rVar (maxVarInExpr rBodyP)
                      fFn ix = rawExprToExpr (substIxVarExpr rVar ix rBodyP)
                      w = unExpr (vjpReduceWeightIR mon rSh fFn (rawExprToExpr exprP) (RIxVar rVar rSh)) l
                  inner <- backpropSTExprMDAG allBars letVals letBars rBody (mulRawExpr c w)
                  pure [STFor rSh rVar inner | not (null inner)]
                EAnnotate _ _ x -> pushCot x c
                _ -> pure []
      -- Reverse sweep in topological order: root first, then each shared node
      -- in reverse post-order (consumers strictly before producers)!
      rootStms <- diffNode expr0 cot0
      sharedStms <-
        concat
          <$> mapM
            (\(_, bid, e) -> diffNode e (mkReadRef @a bid))
            sharedPairs
      pure (initStms <> rootStms <> sharedStms)

substIxVarInSTStmt :: forall k. Int -> IxExpr k -> STStmt -> STStmt
substIxVarInSTStmt targetVar repl = goST
  where
    goIx :: forall j. IxExpr j -> IxExpr j
    goIx = \case
      v@(RIxVar vid s)
        | vid == targetVar, Just Refl <- eqSIx (ixExprShape repl) s -> repl
        | otherwise -> v
      RIxPair x y -> RIxPair (goIx x) (goIx y)
      RIxFst p -> RIxFst (goIx p)
      RIxSnd p -> RIxSnd (goIx p)
      RIxInL s x -> RIxInL s (goIx x)
      RIxInR s x -> RIxInR s (goIx x)
      RIxTag p x -> RIxTag p (goIx x)
      RIxUntag x -> RIxUntag (goIx x)
      RIxApplyIso iso x -> RIxApplyIso iso (goIx x)
      RIxApplyPrism pr x -> RIxApplyPrism pr (goIx x)
      RIxFromOrd s e -> RIxFromOrd s (substIxVarExpr targetVar repl e)
      other -> other

    goSlice :: forall b. STMTabSlice b -> STMTabSlice b
    goSlice s =
      STMTabSlice
        (smsTabId s)
        (substIxVarExpr targetVar repl (smsRowOff s))
        (substIxVarExpr targetVar repl (smsColOff s))
        (substIxVarExpr targetVar repl (smsRows s))
        (substIxVarExpr targetVar repl (smsCols s))
        (substIxVarExpr targetVar repl (smsRowStride s))
        (smsOp s)

    goST = \case
      STNewRef r e -> STNewRef r (substIxVarExpr targetVar repl e)
      STWriteRef r e -> STWriteRef r (substIxVarExpr targetVar repl e)
      STNewMTab t s n -> STNewMTab t s n
      STWriteMTab t s ix e -> STWriteMTab t s (goIx ix) (substIxVarExpr targetVar repl e)
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s (goIx ix) (substIxVarExpr targetVar repl e)
      STFor s v body ->
        if v == targetVar then STFor s v body else STFor s v (map goST body)
      STWhile c body -> STWhile (substIxVarExpr targetVar repl c) (map goST body)
      STWhen c body -> STWhen (substIxVarExpr targetVar repl c) (map goST body)
      STParFor s v body ->
        if v == targetVar then STParFor s v body else STParFor s v (map goST body)
      STReduce m s v body rid ->
        if v == targetVar then STReduce m s v body rid else STReduce m s v (substIxVarExpr targetVar repl body) rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode (goSlice sA) (goSlice sB) (goSlice sC) tri

--------------------------------------------------------------------------------
-- 3. Pure High-Level Surface Reverse-Mode AD API (Composable & Higher-Order!)
--------------------------------------------------------------------------------

-- | Vector-Jacobian product @(f(x), J_f(x)^T * dy)@ with custom 'ADConfig'
-- over any structured 'ADArg's ('Tab', 'Expr', 'FTraversable' HKD records
-- @t ADVal@, tuples, 'V2'\/'V3'\/'V4', lists, 'Maybe').
vjpWith ::
  forall x y.
  (ADArg x, ADArg y) =>
  ADConfig ->
  (x -> y) ->
  x ->
  y ->
  (y, x)
vjpWith cfg f x dy =
  let dyBoxes = adToNodes dy
      used = adCollectInputNames x <> adCollectInputNames dy
      (symX, namedX) = adMkSymbolic "__ad_rev" used x
      inNms = map fst namedX
      replMap = Map.fromList namedX
      ySym = f symX
      yBoxes = adToNodes ySym
      rootCotPairs = zipWithChecked "vjp: output and cotangent structures differ" yBoxes dyBoxes
      (pOutBoxes0, grads0) = vjpMultiNodeHeteroWith cfg rootCotPairs
      pOutBoxes = map (\(SomeRawNodeAny sh pN) -> SomeRawNodeAny sh (substInputNodeHetero replMap pN)) pOutBoxes0
      pOut = adRebuildFromNodes "vjp(primal)" pOutBoxes ySym
      barX0 = adExtractGrads grads0 inNms x
      barX = adSubstInputs replMap barX0
   in (pOut, barX)

-- | Direct 'FTraversable'-constrained 'vjpWith' on HKD records.
vjpWithF ::
  forall t u.
  (FTraversable t, FTraversable u) =>
  ADConfig ->
  (t ADVal -> u ADVal) ->
  t ADVal ->
  u ADVal ->
  (u ADVal, t ADVal)
vjpWithF = vjpWith

-- | Vector-Jacobian product @(f(x), J_f(x)^T * dy)@ for any pure Tensor DSL
-- function @f :: x -> y@ over structured 'ADArg's.
vjp ::
  forall x y.
  (ADArg x, ADArg y) =>
  (x -> y) ->
  x ->
  y ->
  (y, x)
vjp = vjpWith defaultADConfig

-- | Direct 'FTraversable'-constrained 'vjp' on HKD records.
vjpF ::
  forall t u.
  (FTraversable t, FTraversable u) =>
  (t ADVal -> u ADVal) ->
  t ADVal ->
  u ADVal ->
  (u ADVal, t ADVal)
vjpF = vjp

vjpScalarWith ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (x -> Expr a) ->
  x ->
  Expr a ->
  (Expr a, x)
vjpScalarWith = vjpWith

vjpScalar ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  (x -> Expr a) ->
  x ->
  Expr a ->
  (Expr a, x)
vjpScalar = vjpWith defaultADConfig

-- | Direct 'FTraversable'-constrained scalar-output VJP on HKD records.
vjpScalarF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  Expr a ->
  (Expr a, t ADVal)
vjpScalarF = vjpScalar

-- | Value and gradient @(f(x), nabla f(x))@ with custom 'ADConfig' over any
-- structured 'ADArg'.
valueAndGradWith ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (x -> Expr a) ->
  x ->
  (Expr a, x)
valueAndGradWith cfg f x = vjpScalarWith cfg f x 1

-- | Direct 'FTraversable'-constrained 'valueAndGradWith' on HKD records.
valueAndGradWithF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (t ADVal -> Expr a) ->
  t ADVal ->
  (Expr a, t ADVal)
valueAndGradWithF = valueAndGradWith

-- | Value and gradient @(f(x), nabla f(x))@ of a pure scalar-valued tensor
-- function over any structured 'ADArg'.
valueAndGrad ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  (x -> Expr a) ->
  x ->
  (Expr a, x)
valueAndGrad = valueAndGradWith defaultADConfig

-- | Direct 'FTraversable'-constrained 'valueAndGrad' on HKD records.
valueAndGradF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  (Expr a, t ADVal)
valueAndGradF = valueAndGrad

-- | Gradient @nabla f(x)@ with custom 'ADConfig' over any structured 'ADArg'.
gradWith ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (x -> Expr a) ->
  x ->
  x
gradWith cfg f x = snd (valueAndGradWith cfg f x)

-- | Direct 'FTraversable'-constrained 'gradWith' on HKD records.
gradWithF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (t ADVal -> Expr a) ->
  t ADVal ->
  t ADVal
gradWithF = gradWith

-- | Gradient @nabla f(x)@ of a pure scalar-valued tensor function over any
-- structured 'ADArg' ('Tab', 'Expr', 'FTraversable' HKD records @t ADVal@,
-- tuples, 'V2'\/'V3'\/'V4', lists, 'Maybe'). Output has the exact same type
-- @x@, composing freely with 'jvp', 'vjp', 'grad', 'forwardLaplacian', and
-- 'ihvp'!
grad ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Show a) =>
  (x -> Expr a) ->
  x ->
  x
grad = gradWith defaultADConfig

-- | Direct 'FTraversable'-constrained 'grad' on HKD records.
gradF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  t ADVal
gradF = grad

-- | Scalar-to-scalar reverse-mode derivative @f'(x)@.
gradScalar ::
  forall a.
  (TensorScalar a, Floating a, Show a) =>
  (Expr a -> Expr a) ->
  Expr a ->
  Expr a
gradScalar = grad

-- | Two-argument reverse-mode VJP @(f(x, y), (bar_x, bar_y))@.
vjp2 ::
  forall i j k a.
  (IxSet i, IxSet j, IxSet k, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a) -> Tab k (Expr a)) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  Tab k (Expr a) ->
  (Tab k (Expr a), (Tab i (Expr a), Tab j (Expr a)))
vjp2 f = vjp (\(a, b) -> f a b)

-- | Two-argument scalar-output gradient @(dL/dx, dL/dy)@.
grad2 ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab j (Expr a) ->
  (Tab i (Expr a), Tab j (Expr a))
grad2 f x y = grad (\(a, b) -> f a b) (x, y)

-- | Full reverse-mode Jacobian @J[j, i] = d(f(x)[j]) / d(x[i])@ computed by
-- sweeping unit cotangents over output index @j@.
jacobianRev ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  Tab (IxProd j i) (Expr a)
jacobianRev f x =
  case sixStaticSize (six @j) of
    Just m ->
      let xNode = buildNode (materialize x)
          used = collectInputNamesNode xNode
          nmX = freshADInputName "__ad_jrv_x" used
          nmC = freshADInputName "__ad_jrv_c" (nmX : used)
          rawOut = buildNode (materialize (f (inputTab @i @a nmX)))
          cotSym = buildNode (materialize (inputTab @j @a nmC))
          (_, gradsSym) = vjpNodeWith defaultADConfig rawOut cotSym
          gSym0 = case Map.lookup nmX gradsSym of
            Just (RawNodeDyn sh' gN) | Just Refl <- eqSIx (six @i) sh' -> gN
            _ -> zeroRawNode (six @i)
          gSym = substInputNode (Map.singleton nmX (RawNodeDyn (six @i) xNode)) gSym0
          oneHot r =
            mkFor (six @j) 0 (mkSelect (mkCmp CEq (mkOrd (RIxVar 0 (six @j))) (mkLit (fromIntegral r :: Int64))) (mkLit 1) (mkLit 0))
          rows =
            [ rawNodeToTab (substInputNode (Map.singleton nmC (RawNodeDyn (six @j) (oneHot r))) gSym)
              | r <- [0 .. m - 1]
            ]
       in forIx @(IxProd j i) $ \(IxPair jIx iIx) ->
            let jOrd = ixOrd jIx
             in foldr
                  (\(r, rowTab) acc -> select (jOrd .== lit (fromIntegral r :: Int64)) (rowTab ! iIx) acc)
                  0
                  (zip [0 :: Int ..] rows)
    Nothing ->
      forIx @(IxProd j i) $ \(IxPair jIx iIx) ->
        let cotBasis = forIx @j (\k -> select (ixOrd k .== ixOrd jIx) 1 0)
         in snd (vjp f x cotBasis) ! iIx

-- | Structured reverse-mode block Jacobian @u (JacRow t)@ for any pure HKD
-- function @f :: t ADVal -> u ADVal@ (sweeping unit cotangents over each
-- output leaf; O(1) reverse pass per scalar output leaf!).
jacobianRevF ::
  forall t u.
  (FTraversable t, FTraversable u) =>
  (t ADVal -> u ADVal) ->
  t ADVal ->
  u (JacRow t)
jacobianRevF f x =
  let used0 = adCollectInputNames x
      (symX, namedX) = adMkSymbolic "__ad_jrvf_x" used0 x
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
          shJ = six @j
       in case sixStaticSize shJ of
            Just m ->
              let nmC = freshADInputName "__ad_jrvf_c" used1
                  cotSym = buildNode (materialize (inputTab @j @b nmC))
                  (_, gradsSym) = vjpNodeHeteroWith defaultADConfig yNode cotSym
                  oneHot r =
                    mkFor shJ 0 (mkSelect (mkCmp CEq (mkOrd (RIxVar 0 shJ)) (mkLit (fromIntegral r :: Int64))) (mkLit 1) (mkLit 0)) :: RawNode j b
                  blocks = evalState (ftraverse (buildStaticBlock @j @b nmC m oneHot replMap gradsSym) x) inNms
               in JacRowTab blocks
            Nothing ->
              let blocks = evalState (ftraverse (buildDynBlock @j @b replMap yNode) x) inNms
               in JacRowTab blocks
    buildRow _ inNms replMap (ADExpr (yExpr :: Expr b)) =
      let yNode = buildNode (materialize (forIx @IxUnit (const yExpr)))
          oneCot = mkFor SIxUnit 0 (mkLit (1 :: b))
          (_, grads0) = vjpNodeHeteroWith defaultADConfig yNode oneCot
          gRaw = adExtractGrads grads0 inNms x
          gClosed = adSubstInputs replMap gRaw
       in JacRowExpr gClosed

    buildStaticBlock ::
      forall j b a.
      (IxSet j, TensorScalar b, Floating b, Show b) =>
      Text.Text ->
      Int ->
      (Int -> RawNode j b) ->
      Map.Map Text.Text SomeRawNodeAny ->
      Map.Map Text.Text SomeRawNodeAny ->
      ADVal a ->
      State [Text.Text] (JacBlock j b a)
    buildStaticBlock nmC m oneHot replMap gradsSym leaf = do
      nms <- get
      let (nmI, rest) = case nms of
            (h : tl) -> (h, tl)
            [] -> error "jacobianRevF: internal input name underflow"
      put rest
      let getRowTab ::
            forall i s.
            (IxSet i, TensorScalar s, Floating s, Show s) =>
            Int ->
            Tab i (Expr b)
          getRowTab r =
            case Map.lookup nmI gradsSym of
              Just (SomeRawNodeAny sh' (gN :: RawNode i' sb))
                | Just Refl <- eqT @b @sb,
                  Just Refl <- eqSIx (six @i) sh' ->
                    let gClosed = substInputNodeHetero (Map.insert nmC (SomeRawNodeAny (six @j) (oneHot r)) replMap) gN
                     in rawNodeToTab gClosed
              _ -> rawNodeToTab (zeroRawNode (six @i))
      case leaf of
        ADTab (_ :: Tab i (Expr s)) ->
          let rows = [getRowTab @i @s r | r <- [0 .. m - 1]]
              blk =
                forIx @(IxProd j i) $ \(IxPair jIx iIx) ->
                  let jOrd = ixOrd jIx
                   in foldr
                        (\(r, rowTab) acc -> select (jOrd .== lit (fromIntegral r :: Int64)) (rowTab ! iIx) acc)
                        0
                        (zip [0 :: Int ..] rows)
           in pure (JacBlockTab blk)
        ADExpr (_ :: Expr s) ->
          let rows = [getRowTab @IxUnit @s r ! IxUnit | r <- [0 .. m - 1]]
              blk =
                forIx @j $ \jIx ->
                  let jOrd = ixOrd jIx
                   in foldr
                        (\(r, v) acc -> select (jOrd .== lit (fromIntegral r :: Int64)) v acc)
                        0
                        (zip [0 :: Int ..] rows)
           in pure (JacBlockExpr blk)

    buildDynBlock ::
      forall j b a.
      (IxSet j, TensorScalar b, Floating b, Show b) =>
      Map.Map Text.Text SomeRawNodeAny ->
      RawNode j b ->
      ADVal a ->
      State [Text.Text] (JacBlock j b a)
    buildDynBlock replMap yNode leaf = do
      nms <- get
      let (nmI, rest) = case nms of
            (h : tl) -> (h, tl)
            [] -> error "jacobianRevF: internal input name underflow"
      put rest
      case leaf of
        ADTab (_ :: Tab i (Expr s)) ->
          let blk =
                forIx @(IxProd j i) $ \(IxPair jIx iIx) ->
                  let cotBasis = tabToRawNode (1 + maxVarInIx jIx) (forIx @j (\k -> select (ixOrd k .== ixOrd jIx) (1 :: Expr b) 0))
                      (_, grads0) = vjpNodeHeteroWith defaultADConfig yNode cotBasis
                   in case Map.lookup nmI grads0 of
                        Just (SomeRawNodeAny sh' (gN :: RawNode i' sb))
                          | Just Refl <- eqT @b @sb,
                            Just Refl <- eqSIx (six @i) sh' ->
                              rawNodeToTab (substInputNodeHetero replMap gN) ! iIx
                        _ -> 0
           in pure (JacBlockTab blk)
        ADExpr (_ :: Expr s) ->
          let blk =
                forIx @j $ \jIx ->
                  let cotBasis = tabToRawNode (1 + maxVarInIx jIx) (forIx @j (\k -> select (ixOrd k .== ixOrd jIx) (1 :: Expr b) 0))
                      (_, grads0) = vjpNodeHeteroWith defaultADConfig yNode cotBasis
                   in case Map.lookup nmI grads0 of
                        Just (SomeRawNodeAny sh' (gN :: RawNode i' sb))
                          | Just Refl <- eqT @b @sb,
                            Just Refl <- eqSIx SIxUnit sh' ->
                              rawNodeToTab (substInputNodeHetero replMap gN) ! IxUnit
                        _ -> 0
           in pure (JacBlockExpr blk)

--------------------------------------------------------------------------------
-- 4. Joint Multi-Output Primal + Gradient Runners (Shared Forward Pass + Checkmate!)
--------------------------------------------------------------------------------

buildJointValueAndGradNodes ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  (Tab i (Expr a) -> Expr a) ->
  [SomeRawNode]
buildJointValueAndGradNodes cfg f =
  let xTab = inputTab @i @a "__vg_x"
      (valE, gradTab) = valueAndGradWith cfg f xTab
      valNode = buildNode (materialize (forIx @IxUnit (\_ -> valE)))
      gradNode = buildNode (materialize gradTab)
   in [SomeRawNode valNode, SomeRawNode gradNode]

unwrapVec :: forall a. (TensorScalar a) => SomeHostOutput -> VS.Vector a
unwrapVec o =
  case unwrapHostOutput @a o of
    Just v -> v
    Nothing -> error "runValueAndGrad: scalar output type mismatch"

-- | Execute primal value and gradient together in a single fused multi-output
-- ILP / Checkmate-rematerialized pass on the IO oracle backend.
runValueAndGradIO ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  CompileConfig ->
  DimEnv ->
  (Tab i (Expr a) -> Expr a) ->
  VS.Vector a ->
  IO (a, VS.Vector a)
runValueAndGradIO cfg dEnv f xVec = do
  let nodes = buildJointValueAndGradNodes defaultADConfig f
      hIn = bindHostInput @i "__vg_x" xVec emptyHostInputs
  outs <- evalMultiTensorIO cfg dEnv hIn nodes
  case outs of
    [vOut, gOut] ->
      let vVec = unwrapVec @a vOut
          gVec = unwrapVec @a gOut
       in pure (vVec VS.! 0, gVec)
    _ -> error "runValueAndGradIO: expected 2 outputs"

-- | Execute primal value and gradient together in a single fused multi-output
-- Argobots C pass (supports 'withMemoryBudget' Checkmate MILP rematerialization!).
runValueAndGradC ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  (Tab i (Expr a) -> Expr a) ->
  VS.Vector a ->
  IO (a, VS.Vector a)
runValueAndGradC bCfg cfg dEnv f xVec = do
  let nodes = buildJointValueAndGradNodes defaultADConfig f
      hIn = bindHostInput @i "__vg_x" xVec emptyHostInputs
  outs <- evalMultiTensorC bCfg cfg dEnv hIn nodes
  case outs of
    [vOut, gOut] ->
      let vVec = unwrapVec @a vOut
          gVec = unwrapVec @a gOut
       in pure (vVec VS.! 0, gVec)
    _ -> error "runValueAndGradC: expected 2 outputs"

-- | Execute primal value and gradient together in a single fused multi-output
-- native CUDA GPU pass.
runValueAndGradCUDA ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  (Tab i (Expr a) -> Expr a) ->
  VS.Vector a ->
  IO (a, VS.Vector a)
runValueAndGradCUDA bCfg cfg dEnv f xVec = do
  let nodes = buildJointValueAndGradNodes defaultADConfig f
      hIn = bindHostInput @i "__vg_x" xVec emptyHostInputs
  outs <- evalMultiTensorCUDA bCfg cfg dEnv hIn nodes
  case outs of
    [vOut, gOut] ->
      let vVec = unwrapVec @a vOut
          gVec = unwrapVec @a gOut
       in pure (vVec VS.! 0, gVec)
    _ -> error "runValueAndGradCUDA: expected 2 outputs"

-- | Render native CUDA kernels and launch configurations for a joint
-- value-and-gradient computation.
showValueAndGradCUDAWithLaunch ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  CUDACompileConfig ->
  DimEnv ->
  (Tab i (Expr a) -> Expr a) ->
  [(CUlaunchConfig, Maybe (Int, Int), String)]
showValueAndGradCUDAWithLaunch cfg dEnv f =
  let nodes = buildJointValueAndGradNodes defaultADConfig f
   in showMultiTensorCUDAWithLaunch cfg dEnv ["__vg_x"] nodes

-- | Execute primal value and gradient together in a single fused multi-output
-- CUDAIO pass.
runValueAndGradCUDAIO ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  CUDACompileConfig ->
  DimEnv ->
  (Tab i (Expr a) -> Expr a) ->
  VS.Vector a ->
  IO (a, VS.Vector a)
runValueAndGradCUDAIO cfg dEnv f xVec = do
  let nodes = buildJointValueAndGradNodes defaultADConfig f
      hIn = bindHostInput @i "__vg_x" xVec emptyHostInputs
  outs <- evalMultiTensorCUDAIO cfg dEnv hIn nodes
  case outs of
    [vOut, gOut] ->
      let vVec = unwrapVec @a vOut
          gVec = unwrapVec @a gOut
       in pure (vVec VS.! 0, gVec)
    _ -> error "runValueAndGradCUDAIO: expected 2 outputs"

-- | Execute primal value and gradient together in a single fused multi-output
-- CUDADejaFu concurrency-verified pass.
runValueAndGradCUDADejaFu ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  CUDACompileConfig ->
  DimEnv ->
  (Tab i (Expr a) -> Expr a) ->
  VS.Vector a ->
  IO (Either Condition (a, VS.Vector a), Trace)
runValueAndGradCUDADejaFu cfg dEnv f xVec = do
  let nodes = buildJointValueAndGradNodes defaultADConfig f
      hIn = bindHostInput @i "__vg_x" xVec emptyHostInputs
  (eOuts, tr) <- evalMultiTensorCUDADejaFu cfg dEnv hIn nodes
  pure
    ( fmap
        ( \case
            [vOut, gOut] -> (unwrapVec @a vOut VS.! 0, unwrapVec @a gOut)
            _ -> error "runValueAndGradCUDADejaFu: expected 2 outputs"
        )
        eOuts,
      tr
    )

buildJointValueAndGradF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  (t ADVal -> Expr a) ->
  t HostVal ->
  (HostInputMap, [SomeRawNode])
buildJointValueAndGradF cfg f xHost =
  let (symX, (_, hIn)) = runState (ftraverse bindLeaf xHost) (0 :: Int, emptyHostInputs)
      (valE, gradT) = valueAndGradWith cfg f symX
      valNode = buildNode (materialize (forIx @IxUnit (const valE)))
   in (hIn, SomeRawNode valNode : adToSomeRawNodes gradT)
  where
    bindLeaf :: HostVal b -> State (Int, HostInputMap) (ADVal b)
    bindLeaf = \case
      HostTab vec -> goTab vec
      HostExpr val -> goExpr val
      where
        goTab :: forall i s. (IxSet i, TensorScalar s, Floating s, Show s) => VS.Vector s -> State (Int, HostInputMap) (ADVal (Tab i (Expr s)))
        goTab vec = do
          (k, hIn) <- get
          let nm = "__vg_f_" <> Text.pack (show k)
          put (k + 1, bindHostInput @i nm vec hIn)
          pure (ADTab (inputTab @i @s nm))

        goExpr :: forall s. (TensorScalar s, Floating s, Show s) => s -> State (Int, HostInputMap) (ADVal (Expr s))
        goExpr val = do
          (k, hIn) <- get
          let nm = "__vg_f_" <> Text.pack (show k)
          put (k + 1, bindHostInput @IxUnit nm (VS.singleton val) hIn)
          pure (ADExpr (inputTab @IxUnit @s nm ! IxUnit))

unpackHostGradF ::
  forall t a.
  (FTraversable t, TensorScalar a) =>
  String ->
  t HostVal ->
  [SomeHostOutput] ->
  (a, t HostVal)
unpackHostGradF lbl xHost outs =
  case outs of
    (vOut : gOuts) ->
      let vVal = unwrapVec @a vOut VS.! 0
          (gHost, remOuts) = runState (ftraverse unpackLeaf xHost) gOuts
       in case remOuts of
            [] -> (vVal, gHost)
            _ -> error (lbl <> ": unexpected extra gradient outputs")
    [] -> error (lbl <> ": missing primal value output")
  where
    unpackLeaf :: HostVal b -> State [SomeHostOutput] (HostVal b)
    unpackLeaf = \case
      HostTab vec -> goTab vec
      HostExpr val -> goExpr val
      where
        goTab :: forall i s. (IxSet i, TensorScalar s, Floating s, Show s) => VS.Vector s -> State [SomeHostOutput] (HostVal (Tab i (Expr s)))
        goTab _ = do
          remOuts <- get
          case remOuts of
            (o : rest) -> do
              put rest
              pure (HostTab (unwrapVec @s o))
            [] -> error (lbl <> ": too few gradient outputs")

        goExpr :: forall s. (TensorScalar s, Floating s, Show s) => s -> State [SomeHostOutput] (HostVal (Expr s))
        goExpr _ = do
          remOuts <- get
          case remOuts of
            (o : rest) -> do
              put rest
              pure (HostExpr (unwrapVec @s o VS.! 0))
            [] -> error (lbl <> ": too few gradient outputs")

-- | Execute primal value and structured HKD gradient together in ONE fused
-- multi-output IO pass.
runValueAndGradFIO ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  CompileConfig ->
  DimEnv ->
  (t ADVal -> Expr a) ->
  t HostVal ->
  IO (a, t HostVal)
runValueAndGradFIO cfg dEnv f xHost = do
  let (hIn, nodes) = buildJointValueAndGradF defaultADConfig f xHost
  outs <- evalMultiTensorIO cfg dEnv hIn nodes
  pure (unpackHostGradF "runValueAndGradFIO" xHost outs)

-- | Execute primal value and structured HKD gradient together in ONE fused
-- multi-output Argobots C pass (supports Checkmate MILP 'withMemoryBudget'!).
runValueAndGradFC ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  CBuildConfig ->
  CompileConfig ->
  DimEnv ->
  (t ADVal -> Expr a) ->
  t HostVal ->
  IO (a, t HostVal)
runValueAndGradFC bCfg cfg dEnv f xHost = do
  let (hIn, nodes) = buildJointValueAndGradF defaultADConfig f xHost
  outs <- evalMultiTensorC bCfg cfg dEnv hIn nodes
  pure (unpackHostGradF "runValueAndGradFC" xHost outs)

-- | Execute primal value and structured HKD gradient together in ONE fused
-- multi-output native CUDA GPU pass.
runValueAndGradFCUDA ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  CBuildConfig ->
  CUDACompileConfig ->
  DimEnv ->
  (t ADVal -> Expr a) ->
  t HostVal ->
  IO (a, t HostVal)
runValueAndGradFCUDA bCfg cfg dEnv f xHost = do
  let (hIn, nodes) = buildJointValueAndGradF defaultADConfig f xHost
  outs <- evalMultiTensorCUDA bCfg cfg dEnv hIn nodes
  pure (unpackHostGradF "runValueAndGradFCUDA" xHost outs)

-- | Execute primal value and structured HKD gradient together in ONE fused
-- multi-output CUDAIO pass.
runValueAndGradFCUDAIO ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  CUDACompileConfig ->
  DimEnv ->
  (t ADVal -> Expr a) ->
  t HostVal ->
  IO (a, t HostVal)
runValueAndGradFCUDAIO cfg dEnv f xHost = do
  let (hIn, nodes) = buildJointValueAndGradF defaultADConfig f xHost
  outs <- evalMultiTensorCUDAIO cfg dEnv hIn nodes
  pure (unpackHostGradF "runValueAndGradFCUDAIO" xHost outs)

-- | Execute primal value and structured HKD gradient together in ONE fused
-- multi-output CUDADejaFu concurrency-verified pass.
runValueAndGradFCUDADejaFu ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  CUDACompileConfig ->
  DimEnv ->
  (t ADVal -> Expr a) ->
  t HostVal ->
  IO (Either Condition (a, t HostVal), Trace)
runValueAndGradFCUDADejaFu cfg dEnv f xHost = do
  let (hIn, nodes) = buildJointValueAndGradF defaultADConfig f xHost
  (eOuts, tr) <- evalMultiTensorCUDADejaFu cfg dEnv hIn nodes
  pure (fmap (unpackHostGradF "runValueAndGradFCUDADejaFu" xHost) eOuts, tr)

--------------------------------------------------------------------------------
-- 5. Polymorphic Value-Level `Rev s a` (1803.10228 Continuation Callbacks,
--    Benign Rank-2 Scoped Tape — Arbitrary Nesting with `Dual` & `Rev`!)
--------------------------------------------------------------------------------

-- | Rank-2 @s@-scoped continuation-callback tape (strictly private to a single
-- 'gradRev' / 'vjpRev' call; never escapes the @forall s.@ scope).
newtype RevTape s a = RevTape (IORef [IO ()])

-- | Polymorphic reverse-mode number carrying its primal @a@ and a rank-2
-- @s@-scoped adjoint accumulator. Composes freely with 'Dual' and itself
-- (@Dual s1 (Rev s2 a)@, @Rev s1 (Dual s2 a)@, @Rev s1 (Rev s2 a)@).
data Rev s a
  = RevConst !a
  | RevVar !a !(IORef a) !(RevTape s a)

revPrimalVal :: Rev s a -> a
revPrimalVal (RevConst x) = x
revPrimalVal (RevVar x _ _) = x

revConst :: a -> Rev s a
revConst = RevConst

{-# NOINLINE recordUnary #-}
recordUnary :: (Num a) => a -> a -> Rev s a -> Rev s a
recordUnary !outVal !dfdx !x = case x of
  RevConst _ -> RevConst outVal
  RevVar _ xRef tape@(RevTape cbsRef) ->
    unsafePerformIO $ do
      outRef <- newIORef 0
      modifyIORef' cbsRef $ (:) $ do
        dz <- readIORef outRef
        modifyIORef' xRef (\cur -> cur + dz * dfdx)
      pure (RevVar outVal outRef tape)

{-# NOINLINE recordBinary #-}
recordBinary :: (Num a) => a -> a -> a -> Rev s a -> Rev s a -> Rev s a
recordBinary !outVal !dfdx !dfdy !x !y = case (x, y) of
  (RevConst _, RevConst _) -> RevConst outVal
  (RevVar _ xRef tape@(RevTape cbsRef), RevConst _) ->
    unsafePerformIO $ do
      outRef <- newIORef 0
      modifyIORef' cbsRef $ (:) $ do
        dz <- readIORef outRef
        modifyIORef' xRef (\cur -> cur + dz * dfdx)
      pure (RevVar outVal outRef tape)
  (RevConst _, RevVar _ yRef tape@(RevTape cbsRef)) ->
    unsafePerformIO $ do
      outRef <- newIORef 0
      modifyIORef' cbsRef $ (:) $ do
        dz <- readIORef outRef
        modifyIORef' yRef (\cur -> cur + dz * dfdy)
      pure (RevVar outVal outRef tape)
  (RevVar _ xRef tape@(RevTape cbsRef), RevVar _ yRef _) ->
    unsafePerformIO $ do
      outRef <- newIORef 0
      modifyIORef' cbsRef $ (:) $ do
        dz <- readIORef outRef
        modifyIORef' xRef (\cur -> cur + dz * dfdx)
        modifyIORef' yRef (\cur -> cur + dz * dfdy)
      pure (RevVar outVal outRef tape)

instance (Num a) => Num (Rev s a) where
  fromInteger n = RevConst (fromInteger n)
  x + y = recordBinary (revPrimalVal x + revPrimalVal y) 1 1 x y
  x - y = recordBinary (revPrimalVal x - revPrimalVal y) 1 (negate 1) x y
  x * y =
    let px = revPrimalVal x
        py = revPrimalVal y
     in recordBinary (px * py) py px x y
  negate x = recordUnary (negate (revPrimalVal x)) (negate 1) x
  abs x =
    let px = revPrimalVal x
     in recordUnary (abs px) (signum px) x
  signum x = RevConst (signum (revPrimalVal x))

instance (Fractional a) => Fractional (Rev s a) where
  fromRational q = RevConst (fromRational q)
  x / y =
    let px = revPrimalVal x
        py = revPrimalVal y
     in recordBinary (px / py) (1 / py) (negate px / (py * py)) x y
  recip x =
    let px = revPrimalVal x
     in recordUnary (recip px) (negate (1 / (px * px))) x

instance (Floating a) => Floating (Rev s a) where
  pi = RevConst pi
  exp x = let ex = exp (revPrimalVal x) in recordUnary ex ex x
  log x = let px = revPrimalVal x in recordUnary (log px) (1 / px) x
  sqrt x = let sx = sqrt (revPrimalVal x) in recordUnary sx (0.5 / sx) x
  x ** y =
    let px = revPrimalVal x
        py = revPrimalVal y
        p = px ** py
     in recordBinary p (py * (px ** (py - 1))) (p * log px) x y
  sin x = let px = revPrimalVal x in recordUnary (sin px) (cos px) x
  cos x = let px = revPrimalVal x in recordUnary (cos px) (negate (sin px)) x
  tan x = let tx = tan (revPrimalVal x) in recordUnary tx (1 + tx * tx) x
  asin x = let px = revPrimalVal x in recordUnary (asin px) (1 / sqrt (1 - px * px)) x
  acos x = let px = revPrimalVal x in recordUnary (acos px) (negate (1 / sqrt (1 - px * px))) x
  atan x = let px = revPrimalVal x in recordUnary (atan px) (1 / (1 + px * px)) x
  sinh x = let px = revPrimalVal x in recordUnary (sinh px) (cosh px) x
  cosh x = let px = revPrimalVal x in recordUnary (cosh px) (sinh px) x
  tanh x = let tx = tanh (revPrimalVal x) in recordUnary tx (1 - tx * tx) x
  asinh x = let px = revPrimalVal x in recordUnary (asinh px) (1 / sqrt (1 + px * px)) x
  acosh x = let px = revPrimalVal x in recordUnary (acosh px) (1 / sqrt (px * px - 1)) x
  atanh x = let px = revPrimalVal x in recordUnary (atanh px) (1 / (1 - px * px)) x

instance (ADScalar a) => ADScalar (Rev s a) where
  adLGamma x = let px = revPrimalVal x in recordUnary (adLGamma px) (adDigamma px) x
  adDigamma x = let px = revPrimalVal x in recordUnary (adDigamma px) (adTrigamma px) x
  adTrigamma x = let px = revPrimalVal x in recordUnary (adTrigamma px) (adTetragamma px) x
  adTetragamma x = let px = revPrimalVal x in recordUnary (adTetragamma px) (adPentagamma px) x
  adPentagamma x = let px = revPrimalVal x in recordUnary (adPentagamma px) (scalarUnOp1 "pentagamma" px) x
  adErf x = let px = revPrimalVal x in recordUnary (adErf px) (scalarUnOp1 "erf" px) x
  adErfc x = let px = revPrimalVal x in recordUnary (adErfc px) (scalarUnOp1 "erfc" px) x
  adErfInv x = let px = revPrimalVal x in recordUnary (adErfInv px) (scalarUnOp1 "erfinv" px) x
  adLog1p x = let px = revPrimalVal x in recordUnary (adLog1p px) (1 / (1 + px)) x
  adExpm1 x = let px = revPrimalVal x in recordUnary (adExpm1 px) (exp px) x
  adRsqrt x = let px = revPrimalVal x in recordUnary (adRsqrt px) (scalarUnOp1 "rsqrt" px) x

-- | Differentiate a pure scalar function @f :: forall s. Rev s a -> Rev s a@
-- via Wang et al. continuation callbacks (benign rank-2 scoped tape).
{-# NOINLINE gradRev1 #-}
gradRev1 :: (Num a) => (forall s. Rev s a -> Rev s a) -> a -> a
gradRev1 f x =
  unsafePerformIO $ do
    cbsRef <- newIORef []
    let tape = RevTape cbsRef
    xRef <- newIORef 0
    let !out = f (RevVar x xRef tape)
    case out of
      RevConst _ -> pure 0
      RevVar _ outRef _ -> do
        writeIORef outRef 1
        cbs <- readIORef cbsRef
        sequence_ cbs
        readIORef xRef

-- | Gradient of a pure polymorphic function over any 'Traversable' container
-- (e.g. '[]', 'V2', 'V3', 'V4', 'Linear.V.V').
{-# NOINLINE gradRev #-}
gradRev :: (Traversable f, Num a) => (forall s. f (Rev s a) -> Rev s a) -> f a -> f a
gradRev f xs =
  unsafePerformIO $ do
    cbsRef <- newIORef []
    let tape = RevTape cbsRef
    inVars <-
      traverse
        ( \x -> do
            r <- newIORef 0
            pure (RevVar x r tape, r)
        )
        xs
    let !out = f (fmap fst inVars)
    case out of
      RevConst _ -> pure (fmap (const 0) xs)
      RevVar _ outRef _ -> do
        writeIORef outRef 1
        cbs <- readIORef cbsRef
        sequence_ cbs
        traverse (readIORef . snd) inVars

-- | Vector-Jacobian product @(f(xs), J^T * cot)@ for a pure polymorphic
-- function over 'Traversable' containers.
{-# NOINLINE vjpRev #-}
vjpRev ::
  (Traversable f, Traversable g, Applicative g, Num a) =>
  (forall s. f (Rev s a) -> g (Rev s a)) ->
  f a ->
  g a ->
  (g a, f a)
vjpRev f xs cots =
  unsafePerformIO $ do
    cbsRef <- newIORef []
    let tape = RevTape cbsRef
    inVars <-
      traverse
        ( \x -> do
            r <- newIORef 0
            pure (RevVar x r tape, r)
        )
        xs
    let outs = f (fmap fst inVars)
    -- Force all outputs and seed their adjoint refs with cots
    let seeded = (,) <$> outs <*> cots
    mapM_
      ( \case
          (RevVar _ outRef _, c) -> modifyIORef' outRef (+ c)
          (RevConst _, _) -> pure ()
      )
      seeded
    cbs <- readIORef cbsRef
    sequence_ cbs
    grads <- traverse (readIORef . snd) inVars
    pure (fmap revPrimalVal outs, grads)

-- | Gradient plus diagnostic statistics @(primalValue, gradient, tapeEntries)@
-- for a polymorphic 'Rev' function, reporting the exact number of callbacks
-- recorded on 'RevTape' during the forward pass.
{-# NOINLINE gradRevWithStats #-}
gradRevWithStats :: (Traversable f, Num a) => (forall s. f (Rev s a) -> Rev s a) -> f a -> (a, f a, Int)
gradRevWithStats f xs =
  unsafePerformIO $ do
    cbsRef <- newIORef []
    let tape = RevTape cbsRef
    inVars <-
      traverse
        ( \x -> do
            r <- newIORef 0
            pure (RevVar x r tape, r)
        )
        xs
    let !out = f (fmap fst inVars)
    cbs <- readIORef cbsRef
    let !tapeLen = length cbs
    case out of
      RevConst v -> pure (v, fmap (const 0) xs, tapeLen)
      RevVar v outRef _ -> do
        writeIORef outRef 1
        sequence_ cbs
        grads <- traverse (readIORef . snd) inVars
        pure (v, grads, tapeLen)

-- | Strictly force every element of a 'Foldable' container of 'Rev' values to
-- WHNF (preserving topological callback order under Haskell laziness) and
-- return the shared 'RevTape' if at least one element is an active 'RevVar'.
forceRevTape :: (Foldable f) => f (Rev s a) -> Maybe (RevTape s a)
forceRevTape = foldl' step Nothing
  where
    step !acc r = case r of
      RevConst _ -> acc
      RevVar _ _ t -> case acc of
        Nothing -> Just t
        Just _ -> acc

accumulateRevCots :: (Traversable f, Num a) => f (Rev s a) -> f a -> IO ()
accumulateRevCots xs cots =
  evalStateT (traverse_ step xs) (toList cots)
  where
    step (RevConst _) = do
      cs <- get
      case cs of
        (_ : rest) -> put rest
        [] -> pure ()
    step (RevVar _ ref _) = do
      cs <- get
      case cs of
        (c : rest) -> do
          put rest
          lift (modifyIORef' ref (+ c))
        [] -> pure ()

-- | Define a custom scalar-output reverse-mode AD primitive on 'Rev s a':
--
-- * Evaluates @fwd :: f a -> a@ on plain primals (recording ZERO intermediate
--   operations on 'RevTape').
-- * Stores ONLY ONE scalar ('RevVar') and ONE pullback callback on 'RevTape'.
-- * During backpropagation, invokes @bwd :: f a -> a -> a -> f a@ with
--   @(primalInputs, primalOutput, outCotangent)@ and accumulates the resulting
--   cotangents into all active input 'RevVar's.
-- * Composes freely with nested 'Dual' and 'Rev' because @a@ is polymorphic.
{-# NOINLINE customPrimRevScalar #-}
customPrimRevScalar ::
  (Traversable f, Num a) =>
  (f a -> a) ->
  (f a -> a -> a -> f a) ->
  f (Rev s a) ->
  Rev s a
customPrimRevScalar fwd bwd xs =
  case forceRevTape xs of
    Nothing -> RevConst (fwd (fmap revPrimalVal xs))
    Just tape@(RevTape cbsRef) ->
      let !primals = fmap revPrimalVal xs
          !outVal = fwd primals
       in unsafePerformIO $ do
            outRef <- newIORef 0
            modifyIORef' cbsRef $ (:) $ do
              dz <- readIORef outRef
              let !inCots = bwd primals outVal dz
              accumulateRevCots xs inCots
            pure (RevVar outVal outRef tape)

-- | Two-container scalar-output reverse-mode AD primitive on 'Rev s a'
-- (e.g., matrix @A@ and vector @x@ for @x^T A^{-1} x@), recording strictly ONE
-- scalar and ONE callback on 'RevTape'.
{-# NOINLINE customPrimRev2Scalar #-}
customPrimRev2Scalar ::
  (Traversable f, Traversable g, Num a) =>
  (f a -> g a -> a) ->
  (f a -> g a -> a -> a -> (f a, g a)) ->
  f (Rev s a) ->
  g (Rev s a) ->
  Rev s a
customPrimRev2Scalar fwd bwd xs ys =
  customPrimRevScalar
    (\(Pair px py) -> fwd px py)
    ( \(Pair px py) outVal dz ->
        let (bx, by) = bwd px py outVal dz
         in Pair bx by
    )
    (Pair xs ys)

-- | Multi-output custom reverse-mode AD primitive mapping @f (Rev s a) -> g (Rev s a)@.
-- Allocates one adjoint scalar per output element and pushes ONE collective
-- pullback callback onto 'RevTape'.
{-# NOINLINE customPrimRev #-}
customPrimRev ::
  (Traversable f, Traversable g, Num a) =>
  (f a -> g a) ->
  (f a -> g a -> g a -> f a) ->
  f (Rev s a) ->
  g (Rev s a)
customPrimRev fwd bwd xs =
  case forceRevTape xs of
    Nothing -> fmap RevConst (fwd (fmap revPrimalVal xs))
    Just tape@(RevTape cbsRef) ->
      let !primals = fmap revPrimalVal xs
          !outVals = fwd primals
       in unsafePerformIO $ do
            outPairs <-
              traverse
                ( \v -> do
                    r <- newIORef 0
                    pure (RevVar v r tape, r)
                )
                outVals
            modifyIORef' cbsRef $ (:) $ do
              outCots <- traverse (readIORef . snd) outPairs
              let !inCots = bwd primals outVals outCots
              accumulateRevCots xs inCots
            pure (fmap fst outPairs)

--------------------------------------------------------------------------------
-- 9. Composite Struct/Pair VJP (P3.1) & Direct NIterate Reverse-AD (P3.2)
--------------------------------------------------------------------------------

-- | Emit cotangent scatter/pullback for a composite cotangent-additive scalar
-- ('CStruct' or 'SIMDPair') when 'withDiffScalar' is unavailable.
emitIndexedCotComposite ::
  forall j a.
  (TensorScalar a) =>
  [(SomeSIx, Int)] ->
  [RawExpr Bool] ->
  SIx j ->
  IxExpr j ->
  RawExpr a ->
  RawNode j a
emitIndexedCotComposite loops conds targetSh dstIx valE =
  let guardedVal = foldl' (\acc cond -> mkIf cond acc zeroRawExpr) valE conds
   in case (loops, dstIx) of
        ([(SomeSIx lSh, lVar)], RIxVar v' _)
          | v' == lVar,
            Just Refl <- eqSIx lSh targetSh ->
              mkFor targetSh lVar guardedVal
        _ ->
          let outId = 0
              updStmt =
                STWriteMTab
                  outId
                  targetSh
                  dstIx
                  (addCotRawExpr (mkReadMTab outId targetSh dstIx) guardedVal)
              loopStmts =
                foldr (\(SomeSIx lSh, lVar) acc -> [STFor lSh lVar acc]) [updStmt] loops
           in mkRunST targetSh (STProgram (STNewMTab outId targetSh (zeroRawNode targetSh :: RawNode j a) : loopStmts) outId)

-- | Backpropagate a composite cotangent-additive node ('CStruct' or 'SIMDPair'),
-- supporting 'NFor', 'NReindex', 'NAnnotate', and custom-monoid 'NAssocScan'.
backpropCompositeNode ::
  forall i a s.
  (TensorScalar a) =>
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  RawNode i a ->
  RawNode i a ->
  ST s ()
backpropCompositeNode addAdj node cot = case node of
  NInput {} -> pure ()
  NFor _ sh v body ->
    backpropExpr addAdj [(SomeSIx sh, v)] [] body (mkIndex cot (RIxVar v sh))
  NReindex _ (MorphIso iso) inner ->
    let dstSh = morphDst (MorphIso iso)
        v = 1 + maxVarInNode cot
     in addAdj inner (mkFor dstSh v (mkIndex cot (RIxApplyIso (invIso iso) (RIxVar v dstSh))))
  NAnnotate _ _ inner ->
    addAdj inner cot
  NAssocScan _ mon sh xs
    | msFastKind mon == MonoidFastCustom ->
        backpropCompositeScan addAdj mon sh xs node cot
  _ -> pure ()

-- | Reverse-mode AD through a custom-monoid 'NAssocScan' over a composite
-- 'CStruct' / 'SIMDPair' carrier via sequential reverse-scan 'NRunST'.
backpropCompositeScan ::
  forall i a s.
  (TensorScalar a) =>
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  MonoidSpec a ->
  SIx i ->
  RawNode i a ->
  RawNode i a ->
  RawNode i a ->
  ST s ()
backpropCompositeScan addAdj mon sh xs primalYs cot = do
  let cVar = msLhsVar mon
      xVar = msRhsVar mon
      combE = msCombine mon
      lvl = 1 + maximum [cVar, xVar, maxVarInExpr (msEmpty mon), maxVarInExpr combE, maxVarInNode xs, maxVarInNode cot]
      kVar = lvl
      barCId = 0
      barXId = 1
      nExpr = mkShapeSize sh
      tOrd = mkBinOp BSub (mkBinOp BSub nExpr (mkLit (1 :: Int64))) (mkOrd (RIxVar kVar sh))
      tIx = RIxFromOrd sh tOrd
      isZero = mkCmp CEq tOrd (mkLit (0 :: Int64))
      prevIx = RIxFromOrd sh (mkSelect isZero (mkLit (0 :: Int64)) (mkBinOp BSub tOrd (mkLit (1 :: Int64))))
      cPrev = mkSelect isZero (msEmpty mon) (mkIndex primalYs prevIx)
      xCur = mkIndex xs tIx
      totalCot = addCotRawExpr (mkIndex cot tIx) (mkReadSTRef barCId)
      (dC0, dX0) = vjpLocalPair cVar xVar combE totalCot
      subMap = IM.fromList [(cVar, cPrev), (xVar, xCur)]
      nextBarC = substScalarVarsInExpr subMap dC0
      barXAtT = substScalarVarsInExpr subMap dX0
      prog =
        STProgram
          { stStmts =
              [ STNewRef barCId (zeroRawExpr :: RawExpr a),
                STNewMTab barXId sh (zeroRawNode sh :: RawNode i a),
                STFor
                  sh
                  kVar
                  [ STWriteMTab barXId sh tIx barXAtT,
                    STWriteRef barCId nextBarC
                  ]
              ],
            stResult = barXId
          }
  addAdj xs (mkRunST sh prog)

-- | Pure symbolic VJP of a scalar/struct binary combine expression w.r.t.
-- two 'EScalarVar' IDs @(v1, v2)@ given output cotangent @cotOut@, handling
-- @struct_field@, @struct_pack@, @ELet@, @ESelect@, @EIf@, and primitive ops.
vjpLocalPair ::
  forall a.
  (TensorScalar a) =>
  Int ->
  Int ->
  RawExpr a ->
  RawExpr a ->
  (RawExpr a, RawExpr a)
vjpLocalPair v1 v2 expr0 cotOut = runST runLocal
  where
    runLocal :: forall s. ST s (RawExpr a, RawExpr a)
    runLocal = do
      r1 <- newSTRef (zeroRawExpr :: RawExpr a)
      r2 <- newSTRef (zeroRawExpr :: RawExpr a)
      let wrapLets :: (TensorScalar b) => [(Int, SomeRawExpr)] -> RawExpr b -> RawExpr b
          wrapLets ls body = foldr (\(vid, SomeRawExpr rhs) acc -> mkLet vid rhs acc) body ls
          go ::
            forall b.
            (TensorScalar b) =>
            [(Int, SomeRawExpr)] ->
            IM.IntMap (SomeExprRef s) ->
            RawExpr b ->
            RawExpr b ->
            ST s ()
          go _ _ _ c | isZeroRawExpr c = pure ()
          go curLets letCots e c = case e of
            EScalarVar _ vid _
              | vid == v1, Just Refl <- eqT @a @b ->
                  modifySTRef' r1 (`addCotRawExpr` wrapLets curLets c)
              | vid == v2, Just Refl <- eqT @a @b ->
                  modifySTRef' r2 (`addCotRawExpr` wrapLets curLets c)
              | Just (SomeExprRef (cotRef :: STRef s (RawExpr b'))) <- IM.lookup vid letCots,
                Just Refl <- eqT @b @b' ->
                  let innerLets = case dropWhile ((/= vid) . fst) curLets of
                        (_ : rest) -> rest
                        [] -> []
                   in modifySTRef' cotRef (`addCotRawExpr` wrapLets innerLets c)
              | otherwise -> pure ()
            EUnOp _ op x ->
              withDiffScalar @b (pure ()) $
                let fp = unExpr (unOpDeriv1Diff op (rawExprToExpr x)) (1 + maxVarInExpr x)
                 in go curLets letCots x (mulRawExpr c (conjRawExpr fp))
            EBinOp _ op x y ->
              withDiffScalar @b (pure ()) $
                case op of
                  BAdd -> go curLets letCots x c >> go curLets letCots y c
                  BSub -> go curLets letCots x c >> go curLets letCots y (subRawExpr zeroRawExpr c)
                  BMul ->
                    go curLets letCots x (mulRawExpr c (conjRawExpr y))
                      >> go curLets letCots y (mulRawExpr c (conjRawExpr x))
                  _ ->
                    let l = 1 + max (maxVarInExpr x) (maxVarInExpr y)
                        (fxE, fyE) = binOpDeriv1Diff op (rawExprToExpr x) (rawExprToExpr y)
                     in go curLets letCots x (mulRawExpr c (conjRawExpr (unExpr fxE l)))
                          >> go curLets letCots y (mulRawExpr c (conjRawExpr (unExpr fyE l)))
            ESelect _ cond t f -> do
              go curLets letCots t (mkSelect cond c zeroRawExpr)
              go curLets letCots f (mkSelect cond zeroRawExpr c)
            EIf _ cond t f -> do
              go curLets letCots t (mkIf cond c zeroRawExpr)
              go curLets letCots f (mkIf cond zeroRawExpr c)
            ELet _ vid (rhs :: RawExpr c) body ->
              let curLets' = curLets <> [(vid, SomeRawExpr rhs)]
               in if isCotAdditiveScalar @c
                    then do
                      vCotRef <- newSTRef (zeroRawExpr :: RawExpr c)
                      go curLets' (IM.insert vid (SomeExprRef vCotRef) letCots) body c
                      vCot <- readSTRef vCotRef
                      go curLets letCots rhs (mkLet vid rhs vCot)
                    else go curLets' letCots body c
            EScalarPrim _ spec args
              | Just fname <- lookupPrimAttr structFieldNameKey (spAttrs spec),
                HACons (sExpr :: RawExpr st) HANil <- args ->
                  when (isCotAdditiveScalar @st) $
                    let injSpec =
                          Custom.mkScalarPrim
                            ("struct_inject:" <> scalarName (Proxy @st) <> "." <> Text.pack fname)
                            (\(HECons cVal HENil) -> scalarInjectFieldE (Proxy @st) fname cVal)
                     in go curLets letCots sExpr (mkScalarPrim injSpec (HACons c HANil))
              | Just fnames <- lookupPrimAttr structPackFieldsKey (spAttrs spec) ->
                  let goF :: forall ts. [String] -> HExprArgs ts -> ST s ()
                      goF [] _ = pure ()
                      goF _ HANil = pure ()
                      goF (fn : fns) (HACons (argE :: RawExpr ft) restArgs) = do
                        when (isCotAdditiveScalar @ft) $
                          let projSpec =
                                Custom.mkScalarPrim
                                  ("struct_proj:" <> scalarName (Proxy @b) <> "." <> Text.pack fn)
                                  (\(HECons sVal HENil) -> scalarProjectFieldE (Proxy @b) fn sVal)
                           in go curLets letCots argE (mkScalarPrim projSpec (HACons c HANil))
                        goF fns restArgs
                   in goF fnames args
              | otherwise -> pure ()
            EAnnotate _ _ x -> go curLets letCots x c
            _ -> pure ()
      go [] IM.empty expr0 cotOut
      (,) <$> readSTRef r1 <*> readSTRef r2

data SomeHNodeArgs where
  SomeHNodeArgs :: !(HNodeArgs specs) -> SomeHNodeArgs

appendHNodeArgs :: HNodeArgs xs -> HNodeArgs ys -> SomeHNodeArgs
appendHNodeArgs HNNil ys = SomeHNodeArgs ys
appendHNodeArgs (HNCons x rest) ys =
  case appendHNodeArgs rest ys of
    SomeHNodeArgs rest' -> SomeHNodeArgs (HNCons x rest')

hNodeArgsLen :: HNodeArgs xs -> Int
hNodeArgsLen HNNil = 0
hNodeArgsLen (HNCons _ rest) = 1 + hNodeArgsLen rest

data IterCotPack s st diag a where
  IterCotPack ::
    !(SIx revSt) ->
    !(RawNode revSt a) ->
    !(RawNode revSt a -> RawNode st a) ->
    !(RawNode revSt a -> RawNode st a -> RawNode (IxSum st diag) a -> RawNode IxUnit Int64 -> RawNode revSt a) ->
    !(RawNode revSt a -> ST s ()) ->
    IterCotPack s st diag a

-- | Direct reverse-mode AD through 'NIterate' (P3.2):
--   1. Runs a forward state-trajectory 'NIterate' saving @state_t@ for @t = 0..T-1@.
--   2. Computes the symbolic 1-step VJP of @stepBody@ via 'vjpMultiNodeHeteroWith'.
--   3. Runs a backward 'NIterate' accumulating @stCot@ and all differentiable
--      context cotangents in @O(1)@ IR size (zero unrolling!).
backpropIterate ::
  forall steps ctxSpecs st diag a s.
  (TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (forall j b. (TensorScalar b) => RawNode j b -> RawNode j b -> ST s ()) ->
  SIx steps ->
  HNodeArgs ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode st a ->
  RawNode (IxSum st diag) a ->
  RawNode (IxSum st (IxProd steps diag)) a ->
  ST s ()
backpropIterate cfg addAdj steps ctxs stSh diagSh initN stepBody cot = do
  let concatNodes :: forall p q. SIx p -> SIx q -> RawNode p a -> RawNode q a -> RawNode (IxSum p q) a
      concatNodes sp sq nL nR =
        let sumSh = SIxSum sp sq
            v = 1 + max (maxVarInNode nL) (maxVarInNode nR)
            o = mkOrd (RIxVar v sumSh)
            nLSize = mkShapeSize sp
            inL = mkCmp CLt o nLSize
            lIx = RIxFromOrd sp (mkSelect inL o (mkLit (0 :: Int64)))
            rIx = RIxFromOrd sq (mkSelect inL (mkLit (0 :: Int64)) (mkBinOp BSub o nLSize))
         in mkFor sumSh v (mkIf inL (mkIndex nL lIx) (mkIndex nR rIx))
      leftHalf :: forall p q. SIx p -> SIx q -> RawNode (IxSum p q) a -> RawNode p a
      leftHalf sp sq n =
        let v = 1 + maxVarInNode n
         in mkFor sp v (mkIndex n (RIxInL sq (RIxVar v sp)))
      rightHalf :: forall p q. SIx p -> SIx q -> RawNode (IxSum p q) a -> RawNode q a
      rightHalf sp sq n =
        let v = 1 + maxVarInNode n
         in mkFor sq v (mkIndex n (RIxInR sp (RIxVar v sq)))

      -- 1. Forward state trajectory saving state_t at each step t in 0..steps-1
      curStIn = mkInput iterStateInputName stSh :: RawNode st a
      nextStFromStep = leftHalf stSh diagSh stepBody
      trajStepBody = concatNodes stSh stSh nextStFromStep curStIn
      trajNode = mkIterate steps ctxs stSh stSh initN trajStepBody

      -- 2. Symbolic 1-step VJP of stepBody
      stepCotName = "__ad_iter_step_cot"
      stepCotSym = mkInput stepCotName (SIxSum stSh diagSh) :: RawNode (IxSum st diag) a
      (_, stepGrads) =
        vjpMultiNodeHeteroWith
          cfg
          [(SomeRawNodeAny (SIxSum stSh diagSh) stepBody, SomeRawNodeAny (SIxSum stSh diagSh) stepCotSym)]
      barState0 :: RawNode st a
      barState0 = case Map.lookup iterStateInputName stepGrads of
        Just (SomeRawNodeAny sh' (g :: RawNode sh' b'))
          | Just Refl <- eqT @a @b', Just Refl <- eqSIx stSh sh' -> g
        _ -> zeroRawNode stSh

      substStep ::
        forall j b.
        (TensorScalar b) =>
        RawNode IxUnit Int64 ->
        RawNode st a ->
        RawNode (IxSum st diag) a ->
        RawNode j b ->
        RawNode j b
      substStep tNode stT stepCotT =
        substInputNodeHetero
          ( Map.fromList
              [ (iterStepInputName, SomeRawNodeAny SIxUnit tNode),
                (iterStateInputName, SomeRawNodeAny stSh stT),
                (stepCotName, SomeRawNodeAny (SIxSum stSh diagSh) stepCotT)
              ]
          )

      -- 3. Pack (stCot, accCtx_0, accCtx_1, ...) into right-nested IxSum reverse iterate state
      cotFinalSt = leftHalf stSh (SIxProd steps diagSh) cot
      basePack :: IterCotPack s st diag a
      basePack =
        IterCotPack
          stSh
          cotFinalSt
          id
          (\_ stT stepCotT tNode -> substStep tNode stT stepCotT barState0)
          (addAdj initN)

      extendPack :: Int -> HNodeArgs cs -> IterCotPack s st diag a -> IterCotPack s st diag a
      extendPack _ HNNil pack = pack
      extendPack k (HNCons (ctxN :: RawNode cSh cA) rest) pack =
        let cSh = rawNodeShape ctxN
            pack' = case (eqT @a @cA, Map.lookup (iterCtxInputName k) stepGrads) of
              (Just Refl, Just (SomeRawNodeAny gSh (barCtxK :: RawNode gSh gA)))
                | Just Refl <- eqT @a @gA,
                  Just Refl <- eqSIx cSh gSh,
                  not (isZeroRawNode barCtxK) ->
                    case pack of
                      IterCotPack prevSh prevInit prevGetSt prevUpd prevCommit ->
                        IterCotPack
                          (SIxSum prevSh cSh)
                          (concatNodes prevSh cSh prevInit (zeroRawNode cSh))
                          (\curR -> prevGetSt (leftHalf prevSh cSh curR))
                          ( \curR stT stepCotT tNode ->
                              let pCur = leftHalf prevSh cSh curR
                                  aCur = rightHalf prevSh cSh curR
                                  pNxt = prevUpd pCur stT stepCotT tNode
                                  barK = substStep tNode stT stepCotT barCtxK
                                  aNxt = addRawNode aCur barK
                               in concatNodes prevSh cSh pNxt aNxt
                          )
                          ( \finR -> do
                              prevCommit (leftHalf prevSh cSh finR)
                              addAdj ctxN (rightHalf prevSh cSh finR)
                          )
              _ -> pack
         in extendPack (k + 1) rest pack'

      extendPackFree :: [(Text.Text, SomeRawNodeAny)] -> IterCotPack s st diag a -> IterCotPack s st diag a
      extendPackFree [] pack = pack
      extendPackFree ((nm, SomeRawNodeAny gSh (barIn :: RawNode gSh gA)) : rest) pack =
        let pack'
              | Text.isPrefixOf "__iter_" nm || nm == stepCotName = pack
              | Just Refl <- eqT @a @gA,
                not (isZeroRawNode barIn) =
                  let inN = mkInput nm gSh :: RawNode gSh a
                   in case pack of
                        IterCotPack prevSh prevInit prevGetSt prevUpd prevCommit ->
                          IterCotPack
                            (SIxSum prevSh gSh)
                            (concatNodes prevSh gSh prevInit (zeroRawNode gSh))
                            (\curR -> prevGetSt (leftHalf prevSh gSh curR))
                            ( \curR stT stepCotT tNode ->
                                let pCur = leftHalf prevSh gSh curR
                                    aCur = rightHalf prevSh gSh curR
                                    pNxt = prevUpd pCur stT stepCotT tNode
                                    barK = substStep tNode stT stepCotT barIn
                                    aNxt = addRawNode aCur barK
                                 in concatNodes prevSh gSh pNxt aNxt
                            )
                            ( \finR -> do
                                prevCommit (leftHalf prevSh gSh finR)
                                addAdj inN (rightHalf prevSh gSh finR)
                            )
              | otherwise = pack
         in extendPackFree rest pack'

  case extendPackFree (Map.toList stepGrads) (extendPack 0 ctxs basePack) of
    IterCotPack revStSh revInit getStCot updRev commitRev ->
      case appendHNodeArgs ctxs (HNCons trajNode (HNCons cot HNNil)) of
        SomeHNodeArgs revCtxs -> do
          let nCtx = hNodeArgsLen ctxs
              trajIn = mkInput (iterCtxInputName nCtx) (SIxSum stSh (SIxProd steps stSh)) :: RawNode (IxSum st (IxProd steps st)) a
              cotIn = mkInput (iterCtxInputName (nCtx + 1)) (SIxSum stSh (SIxProd steps diagSh)) :: RawNode (IxSum st (IxProd steps diag)) a
              revTIn = mkInput iterStepInputName SIxUnit :: RawNode IxUnit Int64
              tOrdExpr = mkBinOp BSub (mkBinOp BSub (mkShapeSize steps) (mkLit (1 :: Int64))) (mkIndex revTIn (RIxConst 0 SIxUnit))
              tNode = mkFor SIxUnit 0 tOrdExpr
              tIx = RIxFromOrd steps (mkIndex tNode (RIxConst 0 SIxUnit))
              stT = mkFor stSh 1 (mkIndex trajIn (RIxInR stSh (RIxPair tIx (RIxVar 1 stSh))))
              diagCotT = mkFor diagSh 1 (mkIndex cotIn (RIxInR stSh (RIxPair tIx (RIxVar 1 diagSh))))
              curRevSt = mkInput iterStateInputName revStSh
              curStCot = getStCot curRevSt
              stepCotT = concatNodes stSh diagSh curStCot diagCotT
              nextRevSt = updRev curRevSt stT stepCotT tNode
              revStepBody = concatNodes revStSh SIxUnit nextRevSt (zeroRawNode SIxUnit)
              revIter = mkIterate steps revCtxs revStSh SIxUnit revInit revStepBody
              finRevSt = leftHalf revStSh (SIxProd steps SIxUnit) revIter
          commitRev finRevSt
