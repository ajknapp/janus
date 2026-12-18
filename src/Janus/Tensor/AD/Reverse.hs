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
    adSubstInputsT,
    collectInputNamesNode,
    freshADInputName,
    replaceNodesByDigest,
    substInputNode,
    substInputNodeHetero,
    substInputTNodeHetero,
  )
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    ADVal (..),
    HostVal (..),
    JacBlock (..),
    JacRow (..),
    SomeTNodeAny (..),
    adExtractGrads,
    adMkSymbolic,
    adMkSymbolicT,
    adRebuildFromTNodes,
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
    maxVarInNode,
    mkRematBarrierAttrs,
    mulRawExpr,
    normalizeCustomADNodeWith,
    rawNodeToTab,
    rebuildCustomAnnotatedOuts,
    scalarADRuleKey,
    scalarUnOp1,
    subRawExpr,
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
import Janus.Tensor.Compile.DagWalk (maxBinderIdExpr)
import Janus.Tensor.Compile.Fuse (liftScopedNodes, lowerSymbolicKernelContracts)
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
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder (..),
    S (VoidS),
    Scope,
    VarRole (..),
    binderExt,
    binderId,
    dExtRefl,
    dExtTrans,
    emptyScope,
    extendScope,
    extendScopeTo,
    nameId,
    nameOf,
    sinkName,
    unsafeAdvanceScope,
    unsafeFreshBinderIn,
    unsafeNameInScope,
    withDistinctExt,
    withFresh,
    withFresh2,
    withOpenedScope,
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
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    Tab (..),
    affineScanAttrKey,
    buildNode,
    evalIxExpr,
    hNodeArgsLen,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    ixExprFromVar,
    kernelAllOutDigests,
    leviCivitaDimAttrKey,
    mapExpr1,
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
    mkInput,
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
    mkScan,
    mkScatter,
    mkSelect,
    mkShapeSize,
    mkUnOp,
    rawExprDigest,
    rawIxDigest,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    sinkClosedExpr,
    sinkClosedIx,
    sinkClosedNode,
    sinkExpr,
    sinkIx,
    sinkNode,
    stOutSpecsNames,
    structFieldNameKey,
    structPackFieldsKey,
    tryCloseExpr,
    tryCloseIx,
    tryCloseNode,
    unExpr,
    validateSTStmts,
  )
import Janus.Tensor.Subst
  ( Sub,
    addRenameIx,
    addRenameRef,
    addRenameSc,
    addSubstIx,
    addSubstSc,
    alphaCanonNode,
    emptyVoidSub,
    extendSubBinderIx,
    extendSubBinderSc,
    extendSubSubstIx,
    extendSubSubstSc,
    idSub,
    sinkSub,
    substAccumStmts,
    substDualSc,
    substExpr,
    substIx,
    substSTStmts,
    substSingleIx,
    substSingleSc,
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
import Unsafe.Coerce (unsafeCoerce)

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

openRawExpr :: RawExpr n a -> Expr a
openRawExpr e =
  case tryCloseExpr e of
    Just closed -> ExprConst closed
    Nothing -> ExprOpen (\_ -> unsafeCoerce e)

openRawIx :: RawIx n i -> IxExpr i
openRawIx ix =
  case tryCloseIx ix of
    Just closed -> IxExprConst closed
    Nothing -> IxExprOpen (rawIxShape ix) (\_ -> unsafeCoerce ix)

openIxLambda ::
  (TensorScalar a) =>
  NameBinder IxR n l ->
  RawExpr l a ->
  IxExpr i ->
  Expr a
openIxLambda b@(Binder _) body ix =
  ExprOpen $ \sc' ->
    let ixRaw = evalIxExpr sc' ix
        sub = extendSubSubstIx b ixRaw (unsafeCoerce (idSub @VoidS))
     in substExpr sc' sub body

-- | Narrow a 'RawExpr' from an inner scope @m@ back to an outer scope @l@
-- after all binders introduced between @l@ and @m@ have been closed.
unsafeNarrowExpr :: RawExpr m a -> RawExpr l a
unsafeNarrowExpr = unsafeCoerce

withDExt2 :: NameBinder r1 n l1 -> NameBinder r2 l1 l2 -> ((DExt n l2) => a) -> a
withDExt2 b1 b2 k = case dExtTrans (binderExt b1) (binderExt b2) of Ext -> k

closeLet ::
  forall n c b.
  (Distinct n, TensorScalar c, TensorScalar b) =>
  Scope n ->
  Name ScR n ->
  RawExpr n c ->
  RawExpr n b ->
  RawExpr n b
closeLet sc v rhs e =
  withFresh sc $ \b' sc' ->
    let sub = addRenameSc v (nameOf b') (sinkSub (idSub @n))
     in mkLet b' rhs (substExpr sc' sub e)

closeLoopFor ::
  forall n i a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  SIx i ->
  Name IxR n ->
  RawExpr n a ->
  RawNode n i a
closeLoopFor sc sh v body =
  withFresh sc $ \b' sc' ->
    let sub = addRenameIx v (nameOf b') (sinkSub (idSub @n))
     in mkFor sh b' (substExpr sc' sub body)

closeLoopReduce ::
  forall n i a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  MonoidSpec a ->
  SIx i ->
  Name IxR n ->
  RawExpr n a ->
  RawExpr n a
closeLoopReduce sc mon sh v body =
  withFresh sc $ \b' sc' ->
    let sub = addRenameIx v (nameOf b') (sinkSub (idSub @n))
     in mkReduce mon sh b' (substExpr sc' sub body)

closeLoopAccumParFor ::
  forall n j i a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  SIx j ->
  Name IxR n ->
  [AccumStmt n i a] ->
  AccumStmt n i a
closeLoopAccumParFor sc sh v body =
  withFresh sc $ \b' sc' ->
    let sub = addRenameIx v (nameOf b') (sinkSub (idSub @n))
     in AccumParFor sh b' (substAccumStmts sc' sub body)

closeLoopSTFor ::
  forall n j.
  (Distinct n) =>
  Scope n ->
  SIx j ->
  Name IxR n ->
  [STStmt n] ->
  STStmt n
closeLoopSTFor sc sh v body =
  withFresh sc $ \b' sc' ->
    let sub = addRenameIx v (nameOf b') (sinkSub (idSub @n))
     in STFor sh b' (substSTStmts sc' sub body)

desugarCustomReduceExprAD ::
  forall n l i a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  MonoidSpec a ->
  SIx i ->
  NameBinder IxR n l ->
  RawExpr l a ->
  RawExpr n a
desugarCustomReduceExprAD sc (MonoidSpec _ emptyE bL bR combE _ _ _) sh b@(Binder _) body =
  withOpenedScope sc $ \scST ->
    let (rid, scST1) = unsafeFreshBinderIn scST
        loopStmt = withFresh scST1 $ \b' scLoop ->
          let body' = substExpr scLoop (extendSubBinderIx b b' (sinkSub (idSub @n))) body
              subStep = extendSubSubstSc bR body' (extendSubSubstSc bL (mkReadSTRef @a (sinkName rid)) emptyVoidSub)
              stepE = substExpr scLoop subStep combE
           in STFor sh b' [STWriteRef (sinkName rid) stepE]
     in mkRunSTScalar
          ( STProgram
              [ STNewRef rid (sinkClosedExpr emptyE),
                loopStmt
              ]
              (RawExprS (mkReadSTRef @a rid))
          )

maxSTId :: [STStmt m] -> Int
maxSTId = foldl' (\acc s -> max acc (goST s)) 0
  where
    goST :: STStmt k -> Int
    goST = \case
      STNewRef r e -> max (nameId r) (goE e)
      STWriteRef r e -> max (nameId r) (goE e)
      STNewMTab t _ _ -> nameId t
      STWriteMTab t _ ix e -> maximum [nameId t, goIx ix, goE e]
      STAtomicAddMTab t _ ix e -> maximum [nameId t, goIx ix, goE e]
      STFor _ _ b -> maxSTId b
      STWhile c b -> max (goE c) (maxSTId b)
      STWhen c b -> max (goE c) (maxSTId b)
      STParFor _ _ b -> maxSTId b
      STReduce _ _ _ b r -> max (nameId r) (goE b)
      STContractUpdate _ _ sA sB sC _ ->
        maximum [goSl sA, goSl sB, goSl sC]
    goSl :: STMTabSlice k b -> Int
    goSl s =
      maximum [nameId (smsTabId s), goE (smsRowOff s), goE (smsColOff s), goE (smsRows s), goE (smsCols s), goE (smsRowStride s)]
    goIx :: RawIx k j -> Int
    goIx = \case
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
      _ -> 0
    goE :: RawExpr k b -> Int
    goE = \case
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> max (goE x) (goE y)
      ECmp _ _ x y -> max (goE x) (goE y)
      ESelect _ c t f -> maximum [goE c, goE t, goE f]
      EIf _ c t f -> maximum [goE c, goE t, goE f]
      ELet _ _ r b -> max (goE r) (goE b)
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> max (goE r) (goE i)
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ _ b -> goE b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadSTRef _ r -> nameId r
      EReadMTab _ t _ ix -> max (nameId t) (goIx ix)
      ERunSTScalar _ (STProgram stms (RawExprS r)) -> max (maxSTId stms) (goE r)
      EGuardedAffine _ _ ix _ b -> max (goIx ix) (goE b)
      _ -> 0
    goH :: HExprArgs k ts -> Int
    goH HANil = 0
    goH (HACons e r) = max (goE e) (goH r)

data SomeTopoNodeAny where
  SomeTopoNodeAny :: (TensorScalar b) => !(SIx i) -> !(RawNode VoidS i b) -> SomeTopoNodeAny

data SomeAdjRefAny s where
  SomeAdjRefAny :: (TensorScalar b) => !(SIx i) -> !(STRef s [RawNode VoidS i b]) -> SomeAdjRefAny s

-- | Collect reachable closed 'RawNode's across all scalar types in topological order
-- (parents before children) starting from a single root.
collectTopoNodes ::
  forall a i.
  (TensorScalar a) =>
  RawNode VoidS i a ->
  [SomeTopoNodeAny]
collectTopoNodes root = collectTopoNodesMulti [SomeRawNodeAny (rawNodeShape root) root]

-- | Collect reachable closed 'RawNode's across all scalar types in topological order
-- (parents before children) across multiple roots, stopping at
-- 'CheckpointRegion' boundaries so interior activations are rematerialized.
collectTopoNodesMulti ::
  [SomeRawNodeAny] ->
  [SomeTopoNodeAny]
collectTopoNodesMulti roots =
  reverse (snd (execState (mapM_ (\(SomeRawNodeAny _ r) -> visitNode r) roots) (Set.empty, [])))
  where
    visitNode :: forall m j b. (TensorScalar b) => RawNode m j b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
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
        case tryCloseNode n of
          Just nClosed -> modify' (\(s, acc) -> (s, SomeTopoNodeAny (rawNodeShape nClosed) nClosed : acc))
          Nothing -> pure ()

    visitChildren :: forall m j b. (TensorScalar b) => RawNode m j b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitChildren = \case
      NInput {} -> pure ()
      NFor _ _ _ body -> visitExpr body
      NReindex _ _ inner -> visitNode inner
      NScatter _ _ _ _ _ ix e -> visitIx ix >> visitExpr e
      NRunAccum _ _ _ (AccumProgram stms) -> mapM_ visitAcc stms
      NRunST _ _ (STProgram stms _) -> mapM_ visitST stms
      NRunSTOut _ (STMultiCall _ stms _) _ -> mapM_ visitST stms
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

    visitHNodes :: forall m specs. HNodeArgs m specs -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitHNodes HNNil = pure ()
    visitHNodes (HNCons n rest) = visitNode n >> visitHNodes rest

    visitIx :: forall m k. RawIx m k -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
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

    visitExpr :: forall m b. RawExpr m b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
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
      ERunSTScalar _ (STProgram stms (RawExprS r)) -> mapM_ visitST stms >> visitExpr r
      EGuardedAffine _ _ ix _ body -> visitIx ix >> visitExpr body
      _ -> pure ()

    visitHExprs :: forall m ts. HExprArgs m ts -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitHExprs HANil = pure ()
    visitHExprs (HACons e rest) = visitExpr e >> visitHExprs rest

    visitAcc :: forall m k b. AccumStmt m k b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitAcc = \case
      AccumWrite ix e -> visitIx ix >> visitExpr e
      AccumParFor _ _ body -> mapM_ visitAcc body
      AccumWhen c body -> visitExpr c >> mapM_ visitAcc body

    visitSlice :: forall m b. STMTabSlice m b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitSlice s =
      visitExpr (smsRowOff s)
        >> visitExpr (smsColOff s)
        >> visitExpr (smsRows s)
        >> visitExpr (smsCols s)
        >> visitExpr (smsRowStride s)

    visitST :: forall m. STStmt m -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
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
  forall m a i.
  (TensorScalar a) =>
  RawNode m i a ->
  [SomeTopoNodeAny]
collectBoundaryDeps root =
  reverse (snd (execState (goNode root) (Set.empty, [])))
  where
    goNode :: forall m0 j b. (TensorScalar b) => RawNode m0 j b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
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
          then case tryCloseNode n of
            Just nClosed -> modify' (\(s, acc) -> (s, SomeTopoNodeAny (rawNodeShape nClosed) nClosed : acc))
            Nothing -> goChildren n
          else goChildren n

    goChildren :: forall m0 j b. (TensorScalar b) => RawNode m0 j b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goChildren = \case
      NInput {} -> pure ()
      NFor _ _ _ body -> goExpr body
      NReindex _ _ inner -> goNode inner
      NScatter _ _ _ _ _ ix e -> goIx ix >> goExpr e
      NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
      NRunST _ _ (STProgram stms _) -> mapM_ goST stms
      NRunSTOut _ (STMultiCall _ stms _) _ -> mapM_ goST stms
      NScan _ _ initE xs _ _ stepE -> goExpr initE >> goNode xs >> goExpr stepE
      NAssocScan _ _ _ xs -> goNode xs
      NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> goNode opN) (csOperands spec)
      NKernelPrim _ call _ -> goHNodes (kcArgs call)
      NIterate _ _ ctxs _ _ initN _ -> goHNodes ctxs >> goNode initN
      NAnnotate _ _ inner -> goNode inner

    goHNodes :: forall m0 specs. HNodeArgs m0 specs -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = goNode n >> goHNodes rest

    goIx :: forall m0 k. RawIx m0 k -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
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

    goExpr :: forall m0 b. RawExpr m0 b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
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
      ERunSTScalar _ (STProgram stms (RawExprS r)) -> mapM_ goST stms >> goExpr r
      EGuardedAffine _ _ ix _ body -> goIx ix >> goExpr body
      _ -> pure ()

    goHExprs :: forall m0 ts. HExprArgs m0 ts -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goExpr e >> goHExprs rest

    goAcc :: forall m0 k b. AccumStmt m0 k b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goAcc = \case
      AccumWrite ix e -> goIx ix >> goExpr e
      AccumParFor _ _ body -> mapM_ goAcc body
      AccumWhen c body -> goExpr c >> mapM_ goAcc body

    goSlice :: forall m0 b. STMTabSlice m0 b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    goSlice s =
      goExpr (smsRowOff s)
        >> goExpr (smsColOff s)
        >> goExpr (smsRows s)
        >> goExpr (smsCols s)
        >> goExpr (smsRowStride s)

    goST :: forall m0. STStmt m0 -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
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
topoNodeCount :: (TensorScalar a) => RawNode VoidS i a -> Int
topoNodeCount root0 =
  let isAtomicVJP call = case cnacVJP call of Just _ -> True; Nothing -> False
      stopAtVJP attrs = case lookupPrimAttr customNodeADKey attrs of
        Just (CustomNodeADAttr call _) -> isAtomicVJP call
        Nothing -> False
      cseForVJP :: (TensorScalar b) => RawNode VoidS k b -> RawNode VoidS k b
      cseForVJP = cseRawNodeStopAt stopAtVJP
   in length (collectTopoNodes (normalizeCustomADNodeWith isAtomicVJP cseForVJP (cseForVJP root0)))

-- | Core pure-'ST' reverse-mode AD over a single 'RawNode' DAG.
vjpNodeHeteroWith ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  (RawNode VoidS i a, Map.Map Text.Text SomeRawNodeAny)
vjpNodeHeteroWith cfg root0 cotRoot =
  let sh = rawNodeShape root0
      (pRoots, grads) =
        vjpMultiNodeHeteroWith cfg [(SomeRawNodeAny sh root0, SomeRawNodeAny sh cotRoot)]
   in case pRoots of
        [SomeRawNodeAny sh' (pN :: RawNode VoidS i' b)]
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
          (\(SomeRawNodeAny sh n, _) -> SomeRawNodeAny sh (normalizeCustomADNodeWith isAtomicVJP cseForVJP (cseForVJP (liftScopedNodes (lowerSymbolicKernelContracts n)))))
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
    cseForVJP :: (TensorScalar b) => RawNode VoidS k b -> RawNode VoidS k b
    cseForVJP = cseRawNodeStopAt stopAtVJP
    runRevST :: forall s. [(SomeRawNodeAny, SomeRawNodeAny)] -> [SomeTopoNodeAny] -> ST s (Map.Map Text.Text SomeRawNodeAny)
    runRevST rootCotPairs topo = do
      -- Allocate one STRef adjoint accumulator per node in topological order
      adjMap <-
        fmap Map.fromList $
          mapM
            ( \(SomeTopoNodeAny (sh :: SIx shK) (n :: RawNode VoidS shK b)) -> do
                r <- newSTRef ([] :: [RawNode VoidS shK b])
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

      let addAdj :: forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()
          addAdj target contrib
            | isZeroRawNode contrib = pure ()
            | otherwise =
                when (isCotAdditiveScalar @b) $
                  case Map.lookup (rawNodeDigest target) adjMap of
                    Just (SomeAdjRefAny sh' (r :: STRef s [RawNode VoidS j' b']))
                      | Just Refl <- eqT @b @b', Just Refl <- eqSIx (rawNodeShape target) sh' ->
                          modifySTRef' r (contrib :)
                    _ -> pure ()

          readAdjList :: forall j b. (TensorScalar b) => SIx j -> Digest -> ST s [RawNode VoidS j b]
          readAdjList sh d =
            case Map.lookup d adjMap of
              Just (SomeAdjRefAny sh' (r :: STRef s [RawNode VoidS j' b']))
                | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh sh' -> reverse <$> readSTRef r
              _ -> pure []

          readAdj :: forall j b. (TensorScalar b) => RawNode VoidS j b -> ST s (Maybe (RawNode VoidS j b))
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
              [] -> pure (anyRest, SomeRawNodeAny sh (zeroRawNode sh :: RawNode VoidS osh ob) : restCots)
              (c0 : _) ->
                let merged = withDiffScalar @ob c0 (mergeCotContribs sh cs)
                 in pure (True, SomeRawNodeAny sh merged : restCots)
          readKernelOutCotsCons (HSCons sh rest) [] = do
            (anyRest, restCots) <- readKernelOutCots rest []
            pure (anyRest, SomeRawNodeAny sh (zeroRawNode sh :: RawNode VoidS osh ob) : restCots)

          readCustomOutCots ::
            [SomeRawNodeAny] ->
            [[Digest]] ->
            ST s (Bool, [SomeRawNodeAny])
          readCustomOutCots [] _ = pure (False, [])
          readCustomOutCots (SomeRawNodeAny (sh :: SIx osh) (_ :: RawNode VoidS osh ob) : rest) ds = do
            let (digs, restDs) = case ds of
                  (dList : ds') -> (dList, ds')
                  [] -> ([], [])
                uniqDigs = Set.toList (Set.fromList digs)
            (anyRest, restCots) <- readCustomOutCots rest restDs
            (foundList :: [RawNode VoidS osh ob]) <- concat <$> mapM (readAdjList @osh @ob sh) uniqDigs
            case foundList of
              [] -> pure (anyRest, SomeRawNodeAny sh (zeroRawNode sh :: RawNode VoidS osh ob) : restCots)
              (c0 : _) ->
                let summed = withDiffScalar @ob c0 (mergeCotContribs sh foundList)
                 in pure (True, SomeRawNodeAny sh summed : restCots)

          -- Wang et al. (1803.10228) shift/reset walk over topological order:
          -- pushing each node's pullback as a delimited continuation callback!
          walk [] = liftSTRev $ mapM_ seedRoot rootCotPairs
            where
              seedRoot :: (SomeRawNodeAny, SomeRawNodeAny) -> ST s ()
              seedRoot (SomeRawNodeAny sh1 (rN :: RawNode VoidS i1 a1), SomeRawNodeAny sh2 (cN :: RawNode VoidS i2 a2))
                | Just Refl <- eqT @a1 @a2,
                  Just Refl <- eqSIx sh1 sh2 =
                    addAdj rN cN
                | otherwise =
                    error "vjpMultiNodeHeteroWith: output root and cotangent shape/scalar mismatch"
          walk ((idx, SomeTopoNodeAny _ (n :: RawNode VoidS shK b)) : rest) = do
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
            ( \(SomeTopoNodeAny sh (n :: RawNode VoidS shK b)) -> case n of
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
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  (RawNode VoidS i a, Map.Map Text.Text (RawNodeDyn a))
vjpNodeWith cfg root0 cotRoot =
  let (root, gradsAny) = vjpNodeHeteroWith cfg root0 cotRoot
      grads =
        Map.mapMaybe
          ( \(SomeRawNodeAny sh (g :: RawNode VoidS shK b)) -> case eqT @a @b of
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
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  ST s ()
backpropNode cfg addAdj node cot = case node of
  NInput {} -> pure ()
  NFor _ sh b@(Binder v) body ->
    withDistinctExt (binderExt b) $
      let sc = unsafeAdvanceScope (extendScope emptyScope b) (1 + maxBinderIdExpr body)
          cotE = mkIndex (sinkClosedNode cot) (RIxVar v sh)
       in backpropExpr addAdj sc [(SomeSIx sh, v)] [] body cotE
  NReindex _ morph inner ->
    addAdj inner (backpropReindex morph cot)
  NScatter _ cm si sj b@(Binder v) dstIx valE ->
    withDistinctExt (binderExt b) $ do
      let sc = unsafeAdvanceScope (extendScope emptyScope b) (1 + maxBinderIdExpr valE)
          w = vjpScatterWeightsIR cm si sj b dstIx valE node
          cotAtDst = mkIndex (sinkClosedNode cot) dstIx
          scCot = mulRawExpr cotAtDst (conjRawExpr w)
      backpropExpr addAdj sc [(SomeSIx sj, v)] [] valE scCot
  NRunAccum _ cm sh (AccumProgram stms) ->
    backpropRunAccum addAdj cm sh stms node cot
  NRunST _ sh prog ->
    withFloatScalar @a
      (pure ())
      (backpropRunST cfg addAdj sh prog cot)
  NRunSTOut _ (STMultiCall _ stms outs) idx ->
    withFloatScalar @a
      (pure ())
      ( let resMTab = stOutSpecsNames outs !! outIdxInt idx
         in backpropRunST cfg addAdj (rawNodeShape node) (STProgram stms resMTab) cot
      )
  NScan _ sh initE xs bC bX stepE ->
    withFloatScalar @a
      (pure ())
      (backpropScan cfg Nothing addAdj sh initE xs bC bX stepE node cot)
  NAssocScan _ mon sh xs
    | msFastKind mon == MonoidFastCustom ->
        withFloatScalar @a
          (pure ())
          ( case mon of
              MonoidSpec {msEmpty = emptyE, msLhsBinder = bL, msRhsBinder = bR, msCombine = combE} ->
                backpropScan cfg Nothing addAdj sh emptyE xs bL bR combE node cot
          )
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
    | Just (AffineScanAttr shA (asN :: RawNode VoidS iA aA) bsN) <- lookupPrimAttr affineScanAttrKey attrs,
      Just Refl <- eqT @a @aA,
      Just Refl <- eqSIx (rawNodeShape node) shA ->
        withDiffScalar @a (pure ()) $
          withIxSet shA $ do
            let nSize = ixSizeExpr shA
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
                bBarN = buildNode (materialize bBarTab)
                bBarShared = rawNodeToTab bBarN
                aBarTab = forIx @i $ \ix@(IxOrd k) ->
                  let hasPrev = k .> 0
                      prevIdx = IxOrd (select hasPrev (k - 1) 0)
                   in select hasPrev ((bBarShared ! ix) * conjE (ysT ! prevIdx)) 0
                aBarN = buildNode (materialize aBarTab)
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
            allocNames (SomeTopoNodeAny bSh (dep :: RawNode VoidS dSh db) : rest) u =
              let nm = freshADInputName "__ad_ckpt" u
                  symN = mkInput nm bSh :: RawNode VoidS dSh db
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
        forM_ entries $ \(_, nm, SomeRawNodeAny bSh (depN :: RawNode VoidS dSh db), _) ->
          case Map.lookup nm localGrads of
            Just (SomeRawNodeAny sh' (gN :: RawNode VoidS gSh gb))
              | Just Refl <- eqT @db @gb,
                Just Refl <- eqSIx bSh sh' ->
                  addAdj depN (substInputNodeHetero toTaggedMap gN)
            _ -> pure ()
      Just (CheckpointScan stride) ->
        case inner of
          NScan _ sh initE xs bC bX stepE ->
            withFloatScalar @a
              (addAdj inner cot)
              (backpropScan cfg (Just stride) addAdj sh initE xs bC bX stepE inner cot)
          _ -> addAdj inner cot
      Nothing ->
        addAdj inner cot

hNodeArgsToAny :: HNodeArgs VoidS specs -> [SomeRawNodeAny]
hNodeArgsToAny HNNil = []
hNodeArgsToAny (HNCons n rest) = SomeRawNodeAny (rawNodeShape n) n : hNodeArgsToAny rest

addHNodeAny ::
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  HNodeArgs VoidS specs ->
  [SomeRawNodeAny] ->
  ST s ()
addHNodeAny _ HNNil _ = pure ()
addHNodeAny _ _ [] = pure ()
addHNodeAny addAdj (HNCons (n :: RawNode VoidS j a) rest) (SomeRawNodeAny _ (bN :: RawNode VoidS j' b) : bs) = do
  case (eqT @a @b, eqSIx (rawNodeShape n) (rawNodeShape bN)) of
    (Just Refl, Just Refl) -> addAdj n bN
    _ -> pure ()
  addHNodeAny addAdj rest bs

addSomeRawList ::
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  [SomeRawNodeAny] ->
  [SomeRawNodeAny] ->
  ST s ()
addSomeRawList _ [] _ = pure ()
addSomeRawList _ _ [] = pure ()
addSomeRawList addAdj (SomeRawNodeAny _ (n :: RawNode VoidS j a) : ns) (SomeRawNodeAny _ (bN :: RawNode VoidS j' b) : bs) = do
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
invertPrismIx :: IxPrism i j -> RawIx n j -> (RawExpr n Bool, RawIx n i)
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
  RawNode VoidS i a ->
  RawNode VoidS j a
backpropReindex morph cot =
  let srcSh = morphSrc morph
      dstSh = morphDst morph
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
                withFresh emptyScope $ \b _ ->
                  let (okE, srcIx) = invertPrismIx pr (RIxVar (nameOf b) dstSh)
                      valE = mkIndex (sinkClosedNode cot) srcIx
                      bodyE = case okE of
                        ELit _ True -> valE
                        _ -> mkIf okE valE zeroRawExpr
                   in mkFor dstSh b bodyE
              MorphAffine aff ->
                case aff of
                  AffineBroadcast _ ->
                    -- Adjoint of broadcast i -> 1 is exact sum over i!
                    withFresh2 emptyScope $ \bUnit bSrc _ ->
                      mkFor SIxUnit bUnit (mkReduce (addMonoidSpec @a) srcSh bSrc (mkIndex (sinkClosedNode cot) (RIxVar (nameOf bSrc) srcSh)))
                  _ ->
                    -- General affine/stencil adjoint (e.g., transposed conv1d for AffineWindow1D!)
                    -- Evaluates (ok, dstOrd) = evalAffineForwardOrdE aff srcOrd using Expr!
                    let cotTab = rawNodeToTab cot
                        stms =
                          [ withFresh emptyScope $ \b sc1 ->
                              let srcIxH = ixExprFromVar (nameOf b) srcSh
                                  srcOrd = ixOrd srcIxH
                                  (okE, dstOrdE) = evalAffineForwardOrdExpr aff srcOrd
                                  dstIx = RIxFromOrd dstSh (unExpr (select okE dstOrdE 0) sc1)
                               in AccumParFor
                                    srcSh
                                    b
                                    [ AccumWhen
                                        (unExpr okE sc1)
                                        [AccumWrite dstIx (unExpr (cotTab ! srcIxH) sc1)]
                                    ]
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

data LetEntry (n :: S) where
  LetEntry :: (TensorScalar c) => !(Name ScR n) -> !(RawExpr n c) -> LetEntry n

sinkLetEntry :: (DExt n l) => LetEntry n -> LetEntry l
sinkLetEntry (LetEntry v rhs) = LetEntry (sinkName v) (sinkExpr rhs)

data SomeExprRef s where
  SomeExprRef :: (TensorScalar b) => !(STRef s (RawExpr l b)) -> SomeExprRef s

data SomePackedLoops (n :: S) where
  SomePackedLoops ::
    !(SIx p) ->
    !(RawIx n p) ->
    !(forall o. RawIx o p -> Sub n o -> Sub n o) ->
    SomePackedLoops n

packActiveLoops :: [(SomeSIx, Name IxR n)] -> SomePackedLoops n
packActiveLoops [] = SomePackedLoops SIxUnit (RIxConst 0 SIxUnit) (\_ s -> s)
packActiveLoops [(SomeSIx s, v)] = SomePackedLoops s (RIxVar v s) (\ix sub -> addSubstIx v ix sub)
packActiveLoops ((SomeSIx s, v) : rest) =
  case packActiveLoops rest of
    SomePackedLoops sRest ixRest addRest ->
      SomePackedLoops
        (SIxProd s sRest)
        (RIxPair (RIxVar v s) ixRest)
        (\ixP sub -> addRest (RIxSnd ixP) (addSubstIx v (RIxFst ixP) sub))

-- | Memoized free index- and scalar-variable collector on a 'RawExpr'.
exprFreeVarsAD :: RawExpr n a -> (IS.IntSet, IS.IntSet)
exprFreeVarsAD root = fst (runState (goE root) Map.empty)
  where
    u (i1, s1) (i2, s2) = (IS.union i1 i2, IS.union s1 s2)
    emp = (IS.empty, IS.empty)

    goE :: forall m b. RawExpr m b -> State (Map.Map Digest (IS.IntSet, IS.IntSet)) (IS.IntSet, IS.IntSet)
    goE e = do
      let d = rawExprDigest e
      mHit <- gets (Map.lookup d)
      case mHit of
        Just fv -> pure fv
        Nothing -> do
          fv <- case e of
            ELit {} -> pure emp
            EScalarVar _ vid _ -> pure (IS.empty, IS.singleton (nameId vid))
            EOrd _ ix -> goIx ix
            EShapeSize {} -> pure emp
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> u <$> goE x <*> goE y
            ECmp _ _ x y -> u <$> goE x <*> goE y
            ESelect _ c t f -> u <$> goE c <*> (u <$> goE t <*> goE f)
            EIf _ c t f -> u <$> goE c <*> (u <$> goE t <*> goE f)
            ELet _ b rhs body -> do
              r <- goE rhs
              (bi, bs) <- goE body
              pure (u r (bi, IS.delete (binderId b) bs))
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r i -> u <$> goE r <*> goE i
            EIndex _ _ ix -> goIx ix
            EReduce _ _ _ b body -> do
              (bi, bs) <- goE body
              pure (IS.delete (binderId b) bi, bs)
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> goE x
            EReadSTRef {} -> pure emp
            EReadMTab _ _ _ ix -> goIx ix
            ERunSTScalar {} -> pure emp
            EGuardedAffine _ _ ix dv body -> do
              rix <- goIx ix
              (bi, bs) <- goE body
              pure (u rix (IS.delete (binderId dv) bi, bs))
          modify' (Map.insert d fv)
          pure fv

    goIx :: forall m k. RawIx m k -> State (Map.Map Digest (IS.IntSet, IS.IntSet)) (IS.IntSet, IS.IntSet)
    goIx = \case
      RIxVar v _ -> pure (IS.singleton (nameId v), IS.empty)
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

    goH :: forall m ts. HExprArgs m ts -> State (Map.Map Digest (IS.IntSet, IS.IntSet)) (IS.IntSet, IS.IntSet)
    goH HANil = pure emp
    goH (HACons e rest) = u <$> goE e <*> goH rest

-- | Backpropagate a scalar cotangent @cotE@ through a 'RawExpr' inside an
-- enclosing list of parallel loop binders @loops = [(sh, ixName)]@ and guard
-- conditions @conds@, emitting cotangent updates into every indexed parent
-- 'RawNode' (supporting mixed real\/complex Wirtinger pullbacks).
backpropExpr ::
  forall n a s.
  (Distinct n, TensorScalar a) =>
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  Scope n ->
  [(SomeSIx, Name IxR n)] ->
  [RawExpr n Bool] ->
  RawExpr n a ->
  RawExpr n a ->
  ST s ()
backpropExpr addAdj sc0 loops0 conds0 rootExpr cotRoot
  | isZeroRawExpr cotRoot = pure ()
  | otherwise = go sc0 loops0 conds0 [] IM.empty rootExpr cotRoot
  where
    wrapLets :: (Distinct m, TensorScalar b) => Scope m -> [LetEntry m] -> RawExpr m b -> RawExpr m b
    wrapLets sc lets e = foldr (\(LetEntry lv r) acc -> closeLet sc lv r acc) e lets

    wrapNeededLets :: (Distinct m, TensorScalar b) => Scope m -> [LetEntry m] -> RawExpr m b -> RawExpr m b
    wrapNeededLets sc lets e =
      let (_, scFree0) = exprFreeVarsAD e
          goRev [] _ acc = acc
          goRev (ent@(LetEntry lv rhs) : rest) needed acc
            | IS.member (nameId lv) needed =
                let (_, scR) = exprFreeVarsAD rhs
                 in goRev rest (IS.union (IS.delete (nameId lv) needed) scR) (ent : acc)
            | otherwise = goRev rest needed acc
       in wrapLets sc (goRev (reverse lets) scFree0 []) e

    -- Materialize an enclosing-loop-dependent reduction output into a closed
    -- 'NFor' node indexed by the minimal active subset of @curLoops@ so that
    -- Reverse-AD weights (LogAddExp / Max / Min) are O(N) instead of O(N^2)
    -- and automatically reuse the primal forward 'NFor' via Merkle digest!
    materializeOverLoops ::
      forall m b.
      (Distinct m, TensorScalar b, Floating b, Show b) =>
      Scope m ->
      [(SomeSIx, Name IxR m)] ->
      [RawExpr m Bool] ->
      [LetEntry m] ->
      RawExpr m b ->
      RawExpr m b
    materializeOverLoops sc curLoops curConds curLets targetE =
      let baseE =
            if null curConds
              then wrapNeededLets sc curLets targetE
              else
                let guarded = foldl' (\acc cond -> mkIf cond acc zeroRawExpr) targetE curConds
                 in wrapNeededLets sc curLets guarded
          (freeIx, _) = exprFreeVarsAD baseE
          activeLoops = [(sh, v) | (sh, v) <- curLoops, IS.member (nameId v) freeIx]
          tryLoops :: [(SomeSIx, Name IxR m)] -> Maybe (RawExpr m b)
          tryLoops ls = case ls of
            [] ->
              let n = withFresh sc $ \bUnit _ -> mkFor SIxUnit bUnit (sinkExpr baseE)
               in case tryCloseNode n of
                    Just cl -> Just (mkIndex (sinkClosedNode (alphaCanonNode cl)) (RIxConst 0 SIxUnit))
                    Nothing -> Nothing
            [(SomeSIx s1, v1)] ->
              let n = closeLoopFor sc s1 v1 baseE
               in case tryCloseNode n of
                    Just cl -> Just (mkIndex (sinkClosedNode (alphaCanonNode cl)) (RIxVar v1 s1))
                    Nothing -> Nothing
            _ ->
              case packActiveLoops ls of
                SomePackedLoops prodSh ixExpr addSubs ->
                  let n = withFresh sc $ \bP scP ->
                        let sub = addSubs (RIxVar (nameOf bP) prodSh) (sinkSub (idSub @m))
                         in mkFor prodSh bP (substExpr scP sub baseE)
                   in case tryCloseNode n of
                        Just cl -> Just (mkIndex (sinkClosedNode (alphaCanonNode cl)) ixExpr)
                        Nothing -> Nothing
       in case tryLoops activeLoops of
            Just e' -> e'
            Nothing -> case tryLoops curLoops of
              Just e' -> e'
              Nothing -> targetE

    wrapLetsIx :: (Distinct m) => Scope m -> [LetEntry m] -> RawIx m k -> RawIx m k
    wrapLetsIx _ [] ix = ix
    wrapLetsIx sc lets ix = case ix of
      RIxPair x y -> RIxPair (wrapLetsIx sc lets x) (wrapLetsIx sc lets y)
      RIxFst p -> RIxFst (wrapLetsIx sc lets p)
      RIxSnd p -> RIxSnd (wrapLetsIx sc lets p)
      RIxInL s x -> RIxInL s (wrapLetsIx sc lets x)
      RIxInR s x -> RIxInR s (wrapLetsIx sc lets x)
      RIxTag p x -> RIxTag p (wrapLetsIx sc lets x)
      RIxUntag x -> RIxUntag (wrapLetsIx sc lets x)
      RIxApplyIso iso x -> RIxApplyIso iso (wrapLetsIx sc lets x)
      RIxApplyPrism pr x -> RIxApplyPrism pr (wrapLetsIx sc lets x)
      RIxFromOrd s e -> RIxFromOrd s (wrapNeededLets sc lets e)
      other -> other

    go ::
      forall m b.
      (Distinct m, TensorScalar b) =>
      Scope m ->
      [(SomeSIx, Name IxR m)] ->
      [RawExpr m Bool] ->
      [LetEntry m] ->
      IM.IntMap (Int, Int, SomeExprRef s) ->
      RawExpr m b ->
      RawExpr m b ->
      ST s ()
    go _ _ _ _ _ _ c | isZeroRawExpr c = pure ()
    go sc curLoops curConds curLets letCots expr c = case expr of
      ELit {} -> pure ()
      EScalarVar _ vid _ ->
        case IM.lookup (nameId vid) letCots of
          Just (nLoops, nConds, SomeExprRef (cotRef :: STRef s (RawExpr l0 b')))
            | Just Refl <- eqT @b @b' ->
                let extraLoops = drop nLoops curLoops
                    extraConds = take (length curConds - nConds) curConds
                    innerLets = case dropWhile (\(LetEntry v _) -> nameId v /= nameId vid) curLets of
                      (_ : rest) -> rest
                      [] -> []
                    cLet = wrapLets sc innerLets c
                    cCond = foldl' (\acc cond -> mkIf (wrapLets sc innerLets cond) acc zeroRawExpr) cLet extraConds
                    cRed =
                      withDiffScalar @b
                        cCond
                        ( withAddComm @b cCond $
                            foldr (\(SomeSIx rSh, rVar) acc -> closeLoopReduce sc (addMonoidSpec @b) rSh rVar acc) cCond extraLoops
                        )
                 in modifySTRef' cotRef (`addCotRawExpr` unsafeNarrowExpr cRed)
          _ -> pure ()
      EOrd {} -> pure ()
      EShapeSize {} -> pure ()
      EUnOp _ op x ->
        withDiffScalar @b (pure ()) $
          case op of
            UConj -> go sc curLoops curConds curLets letCots x (mkUnOp UConj c)
            _ ->
              let fp = unExpr (unOpDeriv1Diff op (openRawExpr x)) sc
               in go sc curLoops curConds curLets letCots x (mulRawExpr c (conjRawExpr fp))
      ERealPart _ (z :: RawExpr m (Complex b)) ->
        withDiffScalar @b (pure ()) $
          withDiffScalar @(Complex b) (pure ()) $
            go sc curLoops curConds curLets letCots z (mkMkComplex c zeroRawExpr)
      EImagPart _ (z :: RawExpr m (Complex b)) ->
        withDiffScalar @b (pure ()) $
          withDiffScalar @(Complex b) (pure ()) $
            go sc curLoops curConds curLets letCots z (mkMkComplex zeroRawExpr c)
      EMkComplex _ (re :: RawExpr m r) im ->
        withDiffScalar @b (pure ()) $
          withDiffScalar @r (pure ()) $ do
            go sc curLoops curConds curLets letCots re (mkRealPart c)
            go sc curLoops curConds curLets letCots im (mkImagPart c)
      EBinOp _ op x y ->
        withDiffScalar @b (pure ()) $
          case op of
            BAdd -> go sc curLoops curConds curLets letCots x c >> go sc curLoops curConds curLets letCots y c
            BSub -> go sc curLoops curConds curLets letCots x c >> go sc curLoops curConds curLets letCots y (subRawExpr zeroRawExpr c)
            BMul ->
              go sc curLoops curConds curLets letCots x (mulRawExpr c (conjRawExpr y))
                >> go sc curLoops curConds curLets letCots y (mulRawExpr c (conjRawExpr x))
            _ ->
              let (fxE, fyE) = binOpDeriv1Diff op (openRawExpr x) (openRawExpr y)
               in do
                    go sc curLoops curConds curLets letCots x (mulRawExpr c (conjRawExpr (unExpr fxE sc)))
                    go sc curLoops curConds curLets letCots y (mulRawExpr c (conjRawExpr (unExpr fyE sc)))
      ECmp {} -> pure ()
      ESelect _ cond t f -> do
        go sc curLoops (cond : curConds) curLets letCots t (mkSelect cond c zeroRawExpr)
        let notCond = mkSelect cond (mkLit False) (mkLit True)
        go sc curLoops (notCond : curConds) curLets letCots f (mkSelect cond zeroRawExpr c)
      EIf _ cond t f -> do
        go sc curLoops (cond : curConds) curLets letCots t c
        go sc curLoops (mkUnOp UNot cond : curConds) curLets letCots f c
      ELet _ b@(Binder vid) (rhs :: RawExpr m c) (body :: RawExpr l b) ->
        withDistinctExt (binderExt b) $
          let sc' = extendScope sc b
              curLoops' = [(s, sinkName lv) | (s, lv) <- curLoops]
              curConds' = map sinkExpr curConds
              curLets' = map sinkLetEntry curLets <> [LetEntry vid (sinkExpr rhs)]
           in if isCotAdditiveScalar @c
                then do
                  vCotRef <- newSTRef (zeroRawExpr :: RawExpr l c)
                  let letCots' = IM.insert (nameId vid) (length curLoops, length curConds, SomeExprRef vCotRef) letCots
                  go sc' curLoops' curConds' curLets' letCots' body (sinkExpr c)
                  vCot <- readSTRef vCotRef
                  go sc curLoops curConds curLets letCots rhs (mkLet b rhs vCot)
                else go sc' curLoops' curConds' curLets' letCots body (sinkExpr c)
      ECast {} -> pure ()
      EIndex _ parentNode ix ->
        case tryCloseNode parentNode of
          Nothing -> pure ()
          Just parentClosed ->
            let condsW = map (wrapNeededLets sc curLets) curConds
                ixW = wrapLetsIx sc curLets ix
                cW = wrapNeededLets sc curLets c
                cotOpen =
                  withDiffScalar @b
                    (emitIndexedCotComposite sc curLoops condsW (rawNodeShape parentClosed) ixW cW)
                    (emitIndexedCot sc curLoops condsW (rawNodeShape parentClosed) ixW cW)
             in case tryCloseNode cotOpen of
                  Just cotClosed -> addAdj parentClosed cotClosed
                  Nothing -> error "backpropExpr(EIndex): emitted non-closed cotangent node"
      EReduce _ mon rSh rB@(Binder rVar) rBody ->
        withDiffScalar @b (pure ()) $
          if msFastKind mon == MonoidFastCustom
            then go sc curLoops curConds curLets letCots (desugarCustomReduceExprAD sc mon rSh rB rBody) c
            else
              if msFastKind mon == MonoidFastAdd
                then
                  withDistinctExt (binderExt rB) $
                    go
                      (extendScope sc rB)
                      ([(s, sinkName lv) | (s, lv) <- curLoops] <> [(SomeSIx rSh, rVar)])
                      (map sinkExpr curConds)
                      (map sinkLetEntry curLets)
                      letCots
                      rBody
                      (sinkExpr c)
                else
                  if msFastKind mon == MonoidFastLogAddExp
                    then
                      let outMat = materializeOverLoops sc curLoops curConds curLets expr
                       in withDistinctExt (binderExt rB) $
                            let sc' = extendScope sc rB
                                fFn = openIxLambda rB rBody
                                w = unExpr (vjpReduceWeightIR mon rSh fFn (openRawExpr outMat) (ixExprFromVar rVar rSh)) sc'
                             in go
                                  sc'
                                  ([(s, sinkName lv) | (s, lv) <- curLoops] <> [(SomeSIx rSh, rVar)])
                                  (map sinkExpr curConds)
                                  (map sinkLetEntry curLets)
                                  letCots
                                  rBody
                                  (mulRawExpr (sinkExpr c) (conjRawExpr w))
                    else
                      if msFastKind mon == MonoidFastMax || msFastKind mon == MonoidFastMin
                        then
                          let outMat = materializeOverLoops sc curLoops curConds curLets expr
                           in withDistinctExt (binderExt rB) $
                                let sc' = extendScope sc rB
                                    w =
                                      withFloatScalar @b
                                        (unExpr (vjpReduceWeightIR mon rSh (openIxLambda rB rBody) (openRawExpr outMat) (ixExprFromVar rVar rSh)) sc')
                                        ( let eqE = mkCmp CEq rBody (sinkExpr outMat)
                                              tiesRaw = mkReduce (addMonoidSpec @b) rSh rB (mkSelect eqE (mkLit 1) zeroRawExpr)
                                              tiesMat = materializeOverLoops sc curLoops curConds curLets tiesRaw
                                              safeTies = mkSelect (mkCmp CGt (sinkExpr tiesMat) zeroRawExpr) (sinkExpr tiesMat) (mkLit 1)
                                           in mkSelect eqE (mkBinOp BDiv (mkLit 1) safeTies) zeroRawExpr
                                        )
                                 in go
                                      sc'
                                      ([(s, sinkName lv) | (s, lv) <- curLoops] <> [(SomeSIx rSh, rVar)])
                                      (map sinkExpr curConds)
                                      (map sinkLetEntry curLets)
                                      letCots
                                      rBody
                                      (mulRawExpr (sinkExpr c) (conjRawExpr w))
                        else
                          withDistinctExt (binderExt rB) $
                            let sc' = extendScope sc rB
                                fFn = openIxLambda rB rBody
                                w = unExpr (vjpReduceWeightIR mon rSh fFn (openRawExpr expr) (ixExprFromVar rVar rSh)) sc'
                             in go
                                  sc'
                                  ([(s, sinkName lv) | (s, lv) <- curLoops] <> [(SomeSIx rSh, rVar)])
                                  (map sinkExpr curConds)
                                  (map sinkLetEntry curLets)
                                  letCots
                                  rBody
                                  (mulRawExpr (sinkExpr c) (conjRawExpr w))
      EScalarPrim _ spec args
        | Just _ <- lookupPrimAttr leviCivitaDimAttrKey (spAttrs spec) ->
            pure ()
        | Just fname <- lookupPrimAttr structFieldNameKey (spAttrs spec),
          HACons (sExpr :: RawExpr m st) HANil <- args ->
            when (isCotAdditiveScalar @st) $
              let injSpec =
                    Custom.mkScalarPrim
                      ("struct_inject:" <> scalarName (Proxy @st) <> "." <> Text.pack fname)
                      (\(HECons cVal HENil) -> scalarInjectFieldE (Proxy @st) fname cVal)
                  sCot = mkScalarPrim injSpec (HACons c HANil)
               in go sc curLoops curConds curLets letCots sExpr sCot
        | Just fnames <- lookupPrimAttr structPackFieldsKey (spAttrs spec) ->
            let goFields :: [String] -> HExprArgs m ts -> ST s ()
                goFields [] _ = pure ()
                goFields _ HANil = pure ()
                goFields (fn : fns) (HACons (argE :: RawExpr m ft) restArgs) = do
                  when (isCotAdditiveScalar @ft) $
                    let projSpec =
                          Custom.mkScalarPrim
                            ("struct_proj:" <> scalarName (Proxy @b) <> "." <> Text.pack fn)
                            (\(HECons sVal HENil) -> scalarProjectFieldE (Proxy @b) fn sVal)
                        argCot = mkScalarPrim projSpec (HACons c HANil)
                     in go sc curLoops curConds curLets letCots argE argCot
                  goFields fns restArgs
             in goFields fnames args
        | otherwise ->
            case lookupPrimAttr scalarADRuleKey (spAttrs spec) of
              Just rule ->
                withFloatScalar @b
                  (error ("vjpExpr: ScalarPrimSpec " <> Text.unpack (spName spec) <> " not supported on non-real scalar"))
                  ( let (pEs, matchArgs) = extractSameScalarArgs args
                        cots = csadVJP rule pEs (openRawExpr c)
                     in forM_ (zip matchArgs cots) $ \(argExpr, argCot) ->
                          go sc curLoops curConds curLets letCots argExpr (unExpr argCot sc)
                  )
              Nothing ->
                error ("vjpExpr: ScalarPrimSpec " <> Text.unpack (spName spec) <> " has no ad_scalar_rule in PrimAttrMap")
      EAnnotate _ _ x -> go sc curLoops curConds curLets letCots x c
      EReadSTRef {} -> pure ()
      EReadMTab {} -> pure ()
      ERunSTScalar _ prog ->
        withFloatScalar @b
          (pure ())
          (backpropRunSTScalar defaultADConfig addAdj sc curLoops (map (wrapLets sc curLets) curConds) prog (wrapLets sc curLets c))
      EGuardedAffine _ aff ix dv body ->
        let srcOrd = openRawExpr (mkOrd ix)
            (okE, dstOrdE) = evalAffineForwardOrdExpr aff srcOrd
            dstSh = morphDst (MorphAffine aff)
            dstIx = RIxFromOrd dstSh (unExpr (select okE dstOrdE 0) sc)
            okRaw = unExpr okE sc
            bodySubst = substSingleIx sc dv dstIx body
         in go sc curLoops (okRaw : curConds) curLets letCots bodySubst (mkSelect okRaw c zeroRawExpr)

    extractSameScalarArgs :: forall m b ts. (TensorScalar b) => HExprArgs m ts -> ([Expr b], [RawExpr m b])
    extractSameScalarArgs HANil = ([], [])
    extractSameScalarArgs (HACons (e :: RawExpr m c) rest) =
      let (es, rs) = extractSameScalarArgs rest
       in case eqT @b @c of
            Just Refl -> (openRawExpr e : es, e : rs)
            Nothing -> (es, rs)

-- | Merge two commutative-addition 'AccumStmt' lists, coalescing:
--   1. Same-shape 'AccumParFor' loops into ONE shared parallel loop.
--   2. Same-condition 'AccumWhen' guards into ONE guarded block.
--   3. Same-target-index 'AccumWrite' statements into ONE summed write.
mergeAccumStmts ::
  forall n i a.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  [AccumStmt n i a] ->
  [AccumStmt n i a] ->
  [AccumStmt n i a]
mergeAccumStmts sc xs ys = foldl' insertStmt [] (xs <> ys)
  where
    insertStmt :: [AccumStmt n i a] -> AccumStmt n i a -> [AccumStmt n i a]
    insertStmt acc stm = case stm of
      AccumWrite ix valE ->
        let key = rawExprDigest (mkOrd ix)
            go [] = [stm]
            go (AccumWrite ix0 val0 : rest)
              | rawExprDigest (mkOrd ix0) == key =
                  AccumWrite ix0 (addRawExpr val0 valE) : rest
            go (s : rest) = s : go rest
         in go acc
      AccumParFor sh b@(Binder _) body ->
        let go [] = [stm]
            go (AccumParFor sh0 b0@(Binder _) body0 : rest)
              | Just Refl <- eqSIx sh0 sh =
                  let merged = withFresh sc $ \bFresh sc' ->
                        let b0' = substAccumStmts sc' (extendSubBinderIx b0 bFresh (idSub @n)) body0
                            b1' = substAccumStmts sc' (extendSubBinderIx b bFresh (idSub @n)) body
                         in AccumParFor sh0 bFresh (mergeAccumStmts sc' b0' b1')
                   in merged : rest
            go (s : rest) = s : go rest
         in go acc
      AccumWhen c body ->
        let key = rawExprDigest c
            go [] = [stm]
            go (AccumWhen c0 body0 : rest)
              | rawExprDigest c0 == key =
                  AccumWhen c0 (mergeAccumStmts sc body0 body) : rest
            go (s : rest) = s : go rest
         in go acc

-- | Extract a half-open integer ordinal interval @[lo, hi)@ guaranteed by a
-- boolean guard condition @cond@ on index variable @v@ of shape @sh@.
matchOrdInterval :: Name IxR n -> SIx j -> RawExpr n Bool -> Maybe (Int64, Int64)
matchOrdInterval v sh = go
  where
    mSz = fromIntegral <$> sixStaticSize sh :: Maybe Int64
    isOrdV :: RawExpr n c -> Bool
    isOrdV (EOrd _ (RIxVar v' _)) = nameId v == nameId v'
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
  [RawNode VoidS j a] ->
  RawNode VoidS j a
mergeCotContribs sh [] = zeroRawNode sh
mergeCotContribs _ [single] = single
mergeCotContribs sh contribs =
  let (accStmsList, nonAccs) = partitionAccums contribs
      mergedAcc = case accStmsList of
        [] -> []
        (s0 : ss) ->
          let allStms = foldl' (mergeAccumStmts emptyScope) s0 ss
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

    mergeDisjointFors :: [RawNode VoidS j a] -> [RawNode VoidS j a]
    mergeDisjointFors ns =
      withFresh emptyScope $ \b0 sc0 ->
        let step (mLadder, others) n = case n of
              NFor _ _ b@(Binder v) (EIf _ cond t f)
                | isZeroRawExpr f,
                  Just iv@(lo, hi) <- matchOrdInterval v sh cond,
                  lo < hi ->
                    let sub = extendSubBinderIx b b0 (idSub @VoidS)
                        cond' = substExpr sc0 sub cond
                        t' = substExpr sc0 sub t
                     in case mLadder of
                          Nothing -> (Just ([iv], mkIf cond' t' zeroRawExpr), others)
                          Just (ivs, accE)
                            | all (\(a, bnd) -> hi <= a || bnd <= lo) ivs ->
                                (Just (iv : ivs, mkIf cond' t' accE), others)
                            | otherwise -> (mLadder, n : others)
              _ -> (mLadder, n : others)
            (mFin, revOthers) = foldl' step (Nothing, []) ns
         in case mFin of
              Nothing -> reverse revOthers
              Just (_, bodyE) -> mkFor sh b0 bodyE : reverse revOthers

-- | Capture-safe bounded beta-inlining of scalar 'ELet' wrappers inside boolean
-- guards and integer index expressions (exposes CSE'd @hasPrev@ / @o = ord i@
-- bindings to 'simplifyIxUnderConds' and affine/circular index inversion!).
stripLetsExpr :: forall n c. (Distinct n, TensorScalar c) => Scope n -> Int -> RawExpr n c -> RawExpr n c
stripLetsExpr sc depth expr
  | depth <= 0 = expr
  | otherwise = case expr of
      ELet _ b@(Binder vid) (rhs :: RawExpr n r) body ->
        let rhs' = stripLetsExpr sc depth rhs
            (_, bodyFreeSc) = exprFreeVarsAD body
            unused = not (IS.member (nameId vid) bodyFreeSc)
            canInline =
              depth > 0
                && (isJust (eqT @r @Int64) || isJust (eqT @r @Bool))
         in if unused
              then stripLetsExpr sc depth (substSingleSc sc b rhs' body)
              else
                if canInline
                  then stripLetsExpr sc (depth - 1) (substSingleSc sc b rhs' body)
                  else withDistinctExt (binderExt b) $ mkLet b rhs' (stripLetsExpr (extendScope sc b) depth body)
      EOrd _ ix -> mkOrd (stripLetsIx sc depth ix)
      EUnOp _ op x -> mkUnOp op (stripLetsExpr sc depth x)
      EBinOp _ op x y -> mkBinOp op (stripLetsExpr sc depth x) (stripLetsExpr sc depth y)
      ECmp _ op x y -> mkCmp op (stripLetsExpr sc depth x) (stripLetsExpr sc depth y)
      ESelect _ c t f ->
        mkSelect
          (stripLetsExpr sc depth c)
          (stripLetsExpr sc depth t)
          (stripLetsExpr sc depth f)
      EIf _ c t f ->
        mkIf
          (stripLetsExpr sc depth c)
          (stripLetsExpr sc depth t)
          (stripLetsExpr sc depth f)
      ECast _ x -> mkCast (stripLetsExpr sc depth x)
      ERealPart _ x -> mkRealPart (stripLetsExpr sc depth x)
      EImagPart _ x -> mkImagPart (stripLetsExpr sc depth x)
      EMkComplex _ re im -> mkMkComplex (stripLetsExpr sc depth re) (stripLetsExpr sc depth im)
      EIndex _ n ix -> mkIndex n (stripLetsIx sc depth ix)
      EReduce _ mon s b body ->
        withDistinctExt (binderExt b) $
          mkReduce mon s b (stripLetsExpr (extendScope sc b) depth body)
      EScalarPrim _ spec args -> mkScalarPrim spec (goH args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (stripLetsExpr sc depth x)
      EReadMTab _ tid s ix -> mkReadMTab tid s (stripLetsIx sc depth ix)
      EGuardedAffine _ aff ix dv body ->
        withDistinctExt (binderExt dv) $
          mkGuardedAffine aff (stripLetsIx sc depth ix) dv (stripLetsExpr (extendScope sc dv) depth body)
      other -> other
  where
    isJust (Just _) = True
    isJust Nothing = False
    goH :: HExprArgs n ts -> HExprArgs n ts
    goH HANil = HANil
    goH (HACons e rest) = HACons (stripLetsExpr sc depth e) (goH rest)

stripLetsIx :: (Distinct n) => Scope n -> Int -> RawIx n k -> RawIx n k
stripLetsIx sc depth ix
  | depth <= 0 = ix
  | otherwise = case ix of
      RIxPair a b -> RIxPair (stripLetsIx sc depth a) (stripLetsIx sc depth b)
      RIxFst p -> case stripLetsIx sc depth p of
        RIxPair a _ -> a
        p' -> RIxFst p'
      RIxSnd p -> case stripLetsIx sc depth p of
        RIxPair _ b -> b
        p' -> RIxSnd p'
      RIxInL sb a -> RIxInL sb (stripLetsIx sc depth a)
      RIxInR sa b -> RIxInR sa (stripLetsIx sc depth b)
      RIxTag p a -> RIxTag p (stripLetsIx sc depth a)
      RIxUntag a -> case stripLetsIx sc depth a of
        RIxTag _ inner -> inner
        a' -> RIxUntag a'
      RIxApplyIso iso a -> RIxApplyIso iso (stripLetsIx sc depth a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (stripLetsIx sc depth a)
      RIxFromOrd s e -> RIxFromOrd s (stripLetsExpr sc depth e)
      other -> other

-- | Algebraic simplification of ordinal projections over 'RIxPair' / 'RIxFromOrd'
-- (e.g., @ord (a, b) % |b| -> ord b@, @ord (a, b) / |b| -> ord a@,
-- @fromOrd s (ord ix) -> ix@ on matching shape).
simplifyIxOrdPairs :: RawIx n k -> RawIx n k
simplifyIxOrdPairs = goIx
  where
    goIx :: RawIx n m -> RawIx n m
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
          | Just Refl <- eqSIx s (rawIxShape innerIx) -> innerIx
        e' -> RIxFromOrd s e'
      other -> other

    goE :: RawExpr n c -> RawExpr n c
    goE = \case
      EOrd _ ix -> case goIx ix of
        RIxFromOrd _ inner -> inner
        ix' -> mkOrd ix'
      EBinOp _ BRem x y ->
        case (goE x, goE y) of
          (EOrd _ (RIxPair _ b), ELit _ k)
            | Just nB <- sixStaticSize (rawIxShape b),
              fromIntegral nB == k ->
                mkOrd b
          (x', y') -> mkBinOp BRem x' y'
      EBinOp _ BQuot x y ->
        case (goE x, goE y) of
          (EOrd _ (RIxPair a b), ELit _ k)
            | Just nB <- sixStaticSize (rawIxShape b),
              fromIntegral nB == k ->
                mkOrd a
          (x', y') -> mkBinOp BQuot x' y'
      EBinOp _ op x y -> mkBinOp op (goE x) (goE y)
      EUnOp _ op x -> mkUnOp op (goE x)
      ECmp _ op x y -> mkCmp op (goE x) (goE y)
      ESelect _ c t f -> mkSelect (goE c) (goE t) (goE f)
      EIf _ c t f -> mkIf (goE c) (goE t) (goE f)
      other -> other

-- | Collect all free index variable IDs occurring inside a 'RawIx'.
rawIxFreeVars :: RawIx n k -> IS.IntSet
rawIxFreeVars = \case
  RIxVar v _ -> IS.singleton (nameId v)
  RIxConst {} -> IS.empty
  RIxPair a b -> IS.union (rawIxFreeVars a) (rawIxFreeVars b)
  RIxFst p -> rawIxFreeVars p
  RIxSnd p -> rawIxFreeVars p
  RIxInL _ a -> rawIxFreeVars a
  RIxInR _ b -> rawIxFreeVars b
  RIxTag _ a -> rawIxFreeVars a
  RIxUntag a -> rawIxFreeVars a
  RIxApplyIso _ a -> rawIxFreeVars a
  RIxApplyPrism _ a -> rawIxFreeVars a
  RIxFromOrd _ e -> fst (exprFreeVarsAD e)

-- | Memoized check whether a 'RawExpr' contains any heavy nested 'EReduce'
-- (size > 4 or dynamic) or 'ERunSTScalar'.
exprHasReduceAD :: RawExpr n a -> Bool
exprHasReduceAD root = fst (runState (goE root) Map.empty)
  where
    goE :: forall m b. RawExpr m b -> State (Map.Map Digest Bool) Bool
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

    goH :: forall m ts. HExprArgs m ts -> State (Map.Map Digest Bool) Bool
    goH HANil = pure False
    goH (HACons e rest) = do
      b <- goE e
      if b then pure True else goH rest

-- | Simplify 'ESelect'/'EIf' expressions inside 'RIxFromOrd' using enclosing
-- guard conditions @conds@ (e.g., unwrapping @shiftRightTab@'s or
-- @batchedAffineScan@'s @select (o >= d) (o - d) 0@ under @o >= d@ to plain
-- @o - d@!). Strips CSE'd scalar 'ELet' wrappers first so digests match!
simplifyIxUnderConds :: (Distinct n) => Scope n -> [RawExpr n Bool] -> RawIx n k -> RawIx n k
simplifyIxUnderConds sc conds ix0 =
  let ixStripped = simplifyIxOrdPairs (stripLetsIx sc 16 ix0)
      condsStripped = map (stripLetsExpr sc 16) conds
      trueDigs = Set.fromList (map rawExprDigest condsStripped)
      falseDigs =
        Set.fromList $
          [rawExprDigest c | EUnOp _ UNot c <- condsStripped]
            <> [rawExprDigest c | ESelect _ c (ELit _ False) (ELit _ True) <- condsStripped]
      goIx :: RawIx n m -> RawIx n m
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
      goE :: RawExpr n c -> RawExpr n c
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
extractAffineShift :: Digest -> RawExpr n Int64 -> Maybe Int64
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
extractNegAffine :: Digest -> RawExpr n Int64 -> Maybe Int64
extractNegAffine srcDig = \case
  EBinOp _ BSub (ELit _ k) x -> (\d -> k - d) <$> extractAffineShift srcDig x
  _ -> Nothing

-- | Scope-polymorphic inverse of an injective index mapping.
newtype IxInverse dst src = IxInverse (forall m. RawIx m dst -> (RawExpr m Bool, RawIx m src))

-- | Invert a 1D index expression @dstIx@ driven by source index @srcExpr@
-- (of shape @srcSh@) targeting @dstSh@. Returns @Just (IxInverse fn)@
-- when the map is provably injective (identity, affine shift, slice offset,
-- circular shift, or reversal).
invert1DIx ::
  SIx src ->
  RawIx n src ->
  SIx dst ->
  RawIx n dst ->
  Maybe (IxInverse dst src)
invert1DIx srcSh srcExpr dstSh dstIx =
  let srcOrdDig = rawExprDigest (mkOrd srcExpr)
      mSrcN = fromIntegral <$> sixStaticSize srcSh :: Maybe Int64
      mDstN = fromIntegral <$> sixStaticSize dstSh :: Maybe Int64
   in case dstIx of
        -- Direct identity on matching shape
        _
          | rawExprDigest (mkOrd dstIx) == srcOrdDig,
            Just Refl <- eqSIx srcSh dstSh ->
              Just (IxInverse (\dIx -> (mkLit True, dIx)))
        RIxFromOrd _ ordE
          -- 1. Affine shift: dst = src + delta  =>  src = dst - delta
          | Just delta <- extractAffineShift srcOrdDig ordE ->
              Just $ IxInverse $ \dIx ->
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
               in Just $ IxInverse $ \dIx ->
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
              Just $ IxInverse $ \dIx ->
                let sOrd = mkBinOp BSub (mkLit k) (mkOrd dIx)
                 in (mkLit True, RIxFromOrd srcSh sOrd)
        _ -> Nothing

-- | General single-loop injective index inverter (handles 1D affine/circular/
-- reversal, 2D separable/swapped product maps, 'RIxInL'/'RIxInR' sum slices,
-- fixed-axis 'RIxPair' slices, and 'RIxTag'/'RIxApplyIso' wrappers).
invertSingleLoopIx ::
  forall n src dst.
  SIx src ->
  Name IxR n ->
  SIx dst ->
  RawIx n dst ->
  Maybe (IxInverse dst src)
invertSingleLoopIx srcSh v = go
  where
    vIx = RIxVar v srcSh
    andBool :: RawExpr m Bool -> RawExpr m Bool -> RawExpr m Bool
    andBool (ELit _ True) b = b
    andBool a (ELit _ True) = a
    andBool a b = mkBinOp BAnd a b

    constOrdOf :: RawIx n k -> Maybe Int64
    constOrdOf (RIxConst k _) = Just (fromIntegral k)
    constOrdOf (RIxFromOrd _ (ELit _ k)) = Just k
    constOrdOf _ = Nothing

    go :: SIx d -> RawIx n d -> Maybe (IxInverse d src)
    go dSh dIx
      | Just inv <- invert1DIx srcSh vIx dSh dIx = Just inv
      | otherwise = case (dSh, dIx) of
          (SIxTagged _ innerSh, RIxTag _ innerIx) -> do
            IxInverse inv <- go innerSh innerIx
            Just (IxInverse (\pIx -> inv (RIxUntag pIx)))
          (_, RIxApplyIso iso innerIx) -> do
            IxInverse inv <- go (morphSrc (MorphIso iso)) innerIx
            Just (IxInverse (\pIx -> inv (RIxApplyIso (invIso iso) pIx)))
          (_, RIxApplyPrism pr innerIx) -> do
            IxInverse inv <- go (prismSrc pr) innerIx
            Just $ IxInverse $ \pIx ->
              let (okP, midIx) = invertPrismIx pr pIx
                  (okI, sIx) = inv midIx
               in (andBool okP okI, sIx)
          (SIxSum shL _, RIxInL _ innerIx) -> do
            IxInverse inv <- go shL innerIx
            Just $ IxInverse $ \pIx ->
              let pOrd = mkOrd pIx
                  nL = mkShapeSize shL
                  (ok, sIx) = inv (RIxFromOrd shL pOrd)
               in (andBool (mkCmp CLt pOrd nL) ok, sIx)
          (SIxSum shL shR, RIxInR _ innerIx) -> do
            IxInverse inv <- go shR innerIx
            Just $ IxInverse $ \pIx ->
              let pOrd = mkOrd pIx
                  nL = mkShapeSize shL
                  (ok, sIx) = inv (RIxFromOrd shR (mkBinOp BSub pOrd nL))
               in (andBool (mkCmp CGe pOrd nL) ok, sIx)
          (SIxProd sh1 sh2, RIxPair ix1 ix2) ->
            -- Case A: fixed first axis (k, f(v))
            case constOrdOf ix1 of
              Just k -> do
                IxInverse inv2 <- go sh2 ix2
                Just $ IxInverse $ \pIx ->
                  let (ok2, sIx) = inv2 (RIxSnd pIx)
                   in (andBool (mkCmp CEq (mkOrd (RIxFst pIx)) (mkLit k)) ok2, sIx)
              Nothing ->
                -- Case B: fixed second axis (f(v), k)
                case constOrdOf ix2 of
                  Just k -> do
                    IxInverse inv1 <- go sh1 ix1
                    Just $ IxInverse $ \pIx ->
                      let (ok1, sIx) = inv1 (RIxFst pIx)
                       in (andBool (mkCmp CEq (mkOrd (RIxSnd pIx)) (mkLit k)) ok1, sIx)
                  Nothing ->
                    -- Case C: 2D separable product map on srcSh = SIxProd s1 s2
                    case srcSh of
                      SIxProd s1 s2 ->
                        case (invert1DIx s1 (RIxFst vIx) sh1 ix1, invert1DIx s2 (RIxSnd vIx) sh2 ix2) of
                          (Just (IxInverse inv1), Just (IxInverse inv2)) ->
                            Just $ IxInverse $ \pIx ->
                              let (ok1, aIx) = inv1 (RIxFst pIx)
                                  (ok2, bIx) = inv2 (RIxSnd pIx)
                               in (andBool ok1 ok2, RIxPair aIx bIx)
                          _ ->
                            case (invert1DIx s2 (RIxSnd vIx) sh1 ix1, invert1DIx s1 (RIxFst vIx) sh2 ix2) of
                              (Just (IxInverse inv1), Just (IxInverse inv2)) ->
                                Just $ IxInverse $ \pIx ->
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
  forall n j a.
  (Distinct n, TensorScalar a, Floating a, Show a) =>
  Scope n ->
  [(SomeSIx, Name IxR n)] ->
  [RawExpr n Bool] ->
  SIx j ->
  RawIx n j ->
  RawExpr n a ->
  RawNode n j a
emitIndexedCot sc loops conds targetSh dstIx valE =
  let dstIx0 = simplifyIxUnderConds sc conds dstIx
      guardedVal =
        foldl' (\acc cond -> mkIf cond acc zeroRawExpr) valE conds
   in case (loops, dstIx0) of
        -- Fast path 0: 1-element target -> pure scalar/reduction NFor (zero atomics!)
        _
          | Just 1 <- sixStaticSize targetSh ->
              withAddComm @a (zeroRawNode targetSh) $
                let valRed =
                      foldr
                        (\(SomeSIx lSh, lVar) acc -> closeLoopReduce sc (addMonoidSpec @a) lSh lVar acc)
                        guardedVal
                        loops
                 in withFresh sc $ \bP _ -> mkFor targetSh bP (sinkExpr valRed)
        -- Fast path 0B: 0 enclosing loops (scalar point write -> zero-atomic NFor!)
        ([], _) ->
          withFresh sc $ \bP _ ->
            let pIx = RIxVar (nameOf bP) targetSh
             in mkFor targetSh bP (mkIf (mkCmp CEq (mkOrd pIx) (mkOrd (sinkIx dstIx0))) (sinkExpr guardedVal) zeroRawExpr)
        -- Fast path 1: single loop variable matches target index directly (zero atomics!)
        ([(SomeSIx sh, v)], RIxVar v' _)
          | nameId v == nameId v', Just Refl <- eqSIx sh targetSh ->
              closeLoopFor sc targetSh v guardedVal
        -- Fast path 1A: single product loop variable indexed as (fst v, snd v) or (snd v, fst v)
        ([(SomeSIx sh, v)], RIxPair (RIxFst (RIxVar v1 _)) (RIxSnd (RIxVar v2 _)))
          | nameId v == nameId v1, nameId v == nameId v2, Just Refl <- eqSIx sh targetSh ->
              closeLoopFor sc targetSh v guardedVal
        ([(SomeSIx (SIxProd sh1 sh2), v)], RIxPair (RIxSnd (RIxVar v1 _)) (RIxFst (RIxVar v2 _)))
          | nameId v == nameId v1,
            nameId v == nameId v2,
            Just Refl <- eqSIx (SIxProd sh2 sh1) targetSh ->
              withFresh sc $ \bP scP ->
                let pIx = RIxVar (nameOf bP) targetSh
                    sub = addSubstIx v (RIxPair (RIxSnd pIx) (RIxFst pIx)) (sinkSub (idSub @n))
                 in mkFor targetSh bP (substExpr scP sub guardedVal)
        -- Fast path 1B: 2-nested loops match IxProd target index directly or separably (zero atomics!)
        ([(SomeSIx sh2, v2), (SomeSIx sh1, v1)], RIxPair ixA ixB)
          | SIxProd tA tB <- targetSh,
            Just (IxInverse invA) <- invert1DIx sh1 (RIxVar v1 sh1) tA ixA,
            Just (IxInverse invB) <- invert1DIx sh2 (RIxVar v2 sh2) tB ixB ->
              withFresh sc $ \bP scP ->
                let pIx = RIxVar (nameOf bP) targetSh
                    (okA, sA) = invA (RIxFst pIx)
                    (okB, sB) = invB (RIxSnd pIx)
                    sub = addSubstIx v2 sB (addSubstIx v1 sA (sinkSub (idSub @n)))
                    bodySub = substExpr scP sub guardedVal
                    body' = case (okA, okB) of
                      (ELit _ True, ELit _ True) -> bodySub
                      (ELit _ True, _) -> mkIf okB bodySub zeroRawExpr
                      (_, ELit _ True) -> mkIf okA bodySub zeroRawExpr
                      _ -> mkIf (mkBinOp BAnd okA okB) bodySub zeroRawExpr
                 in mkFor targetSh bP body'
        ([(SomeSIx sh2, v2), (SomeSIx sh1, v1)], RIxPair ixA ixB)
          | SIxProd tA tB <- targetSh,
            Just (IxInverse invA) <- invert1DIx sh2 (RIxVar v2 sh2) tA ixA,
            Just (IxInverse invB) <- invert1DIx sh1 (RIxVar v1 sh1) tB ixB ->
              withFresh sc $ \bP scP ->
                let pIx = RIxVar (nameOf bP) targetSh
                    (okA, sB) = invA (RIxFst pIx)
                    (okB, sA) = invB (RIxSnd pIx)
                    sub = addSubstIx v1 sA (addSubstIx v2 sB (sinkSub (idSub @n)))
                    bodySub = substExpr scP sub guardedVal
                    body' = case (okA, okB) of
                      (ELit _ True, ELit _ True) -> bodySub
                      (ELit _ True, _) -> mkIf okB bodySub zeroRawExpr
                      (_, ELit _ True) -> mkIf okA bodySub zeroRawExpr
                      _ -> mkIf (mkBinOp BAnd okA okB) bodySub zeroRawExpr
                 in mkFor targetSh bP body'
        -- Fast path 2: single loop variable mapped through an IxIso (zero atomics!)
        ([(SomeSIx sh, v)], RIxApplyIso iso (RIxVar v' _))
          | nameId v == nameId v', Just Refl <- eqSIx sh (morphSrc (MorphIso iso)) ->
              mkReindex (MorphIso (invIso iso)) (closeLoopFor sc sh v guardedVal)
        -- Fast path 1C: general injective single-loop inversion (affine shifts,
        -- circular shifts, reversals, disjoint slices, sum injections, 2D separable maps!)
        ([(SomeSIx sh, v)], _)
          | Just (IxInverse inv) <- invertSingleLoopIx sh v targetSh dstIx0 ->
              withFresh sc $ \bP scP ->
                let pIx = RIxVar (nameOf bP) targetSh
                    (okE, srcIx) = inv pIx
                    sub = addSubstIx v srcIx (sinkSub (idSub @n))
                    bodySub = substExpr scP sub guardedVal
                    body' = case okE of
                      ELit _ True -> bodySub
                      _ -> mkIf okE bodySub zeroRawExpr
                 in mkFor targetSh bP body'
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
          | Just node <- tryProjectFlattenedLoops loops dstIx0 guardedVal -> sinkClosedNode node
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
                    (\(SomeSIx lSh, lVar) inner -> [closeLoopAccumParFor sc lSh lVar inner])
                    baseStmt
                    loops
             in mkRunAccum (addMonoidSpec @a) targetSh (AccumProgram wrapped)
  where
    tryProjectProdSingle ::
      SIx s1 ->
      SIx s2 ->
      Name IxR n ->
      RawIx n j ->
      RawExpr n a ->
      Maybe (RawNode n j a)
    tryProjectProdSingle s1 s2 v dIx gVal =
      withFresh2 sc $ \b1 b2 sc2 ->
        withDExt2 b1 b2 $
          let v1 = sinkName (nameOf b1)
              v2 = nameOf b2
              splitSub = addSubstIx v (RIxPair (RIxVar v1 s1) (RIxVar v2 s2)) (sinkSub (idSub @n))
              splitIx = simplifyIxOrdPairs (substIx sc2 splitSub dIx)
              fvs = rawIxFreeVars splitIx
              maxProjOtherSz :: Int
              maxProjOtherSz =
                case sixStaticSize targetSh of
                  Just tSz | tSz <= 64 -> 4096
                  _ -> 256
              wrapGuard :: RawExpr m Bool -> RawExpr m a -> RawExpr m a
              wrapGuard ok body = case ok of
                ELit _ True -> body
                _ -> mkIf ok body zeroRawExpr
           in if not (IS.member (nameId v1) fvs)
                then case invertSingleLoopIx s2 v2 targetSh splitIx of
                  Just (IxInverse inv2) ->
                    case sixStaticSize s1 of
                      Just 1 ->
                        Just $ withFresh sc $ \bP scP ->
                          let (ok2, s2Ix) = inv2 (RIxVar (nameOf bP) targetSh)
                              sub = addSubstIx v (RIxPair (RIxConst 0 s1) s2Ix) (sinkSub (idSub @n))
                           in mkFor targetSh bP (wrapGuard ok2 (substExpr scP sub gVal))
                      Just n1
                        | n1 <= maxProjOtherSz, not (exprHasReduceAD gVal) ->
                            withAddComm @a Nothing $
                              Just $ withFresh2 sc $ \bP bR scR ->
                                withDExt2 bP bR $
                                  let (_, s2Ix) = inv2 (RIxVar (sinkName (nameOf bP)) targetSh)
                                      sub = addSubstIx v (RIxPair (RIxVar (nameOf bR) s1) s2Ix) (sinkSub (idSub @n))
                                      redE = mkReduce (addMonoidSpec @a) s1 bR (substExpr scR sub gVal)
                                      (ok2P, _) = inv2 (RIxVar (nameOf bP) targetSh)
                                   in mkFor targetSh bP (wrapGuard ok2P redE)
                      _ -> Nothing
                  Nothing -> Nothing
                else
                  if not (IS.member (nameId v2) fvs)
                    then case invertSingleLoopIx s1 v1 targetSh splitIx of
                      Just (IxInverse inv1) ->
                        case sixStaticSize s2 of
                          Just 1 ->
                            Just $ withFresh sc $ \bP scP ->
                              let (ok1, s1Ix) = inv1 (RIxVar (nameOf bP) targetSh)
                                  sub = addSubstIx v (RIxPair s1Ix (RIxConst 0 s2)) (sinkSub (idSub @n))
                               in mkFor targetSh bP (wrapGuard ok1 (substExpr scP sub gVal))
                          Just n2
                            | n2 <= maxProjOtherSz, not (exprHasReduceAD gVal) ->
                                withAddComm @a Nothing $
                                  Just $ withFresh2 sc $ \bP bR scR ->
                                    withDExt2 bP bR $
                                      let (_, s1Ix) = inv1 (RIxVar (sinkName (nameOf bP)) targetSh)
                                          sub = addSubstIx v (RIxPair s1Ix (RIxVar (nameOf bR) s2)) (sinkSub (idSub @n))
                                          redE = mkReduce (addMonoidSpec @a) s2 bR (substExpr scR sub gVal)
                                          (ok1P, _) = inv1 (RIxVar (nameOf bP) targetSh)
                                       in mkFor targetSh bP (wrapGuard ok1P redE)
                          _ -> Nothing
                      Nothing -> Nothing
                    else Nothing

    flattenProdLoops ::
      forall m r.
      (Distinct m) =>
      Scope m ->
      [(SomeSIx, Name IxR m)] ->
      RawIx m j ->
      RawExpr m a ->
      (forall m'. (Distinct m') => Scope m' -> [(SomeSIx, Name IxR m')] -> RawIx m' j -> RawExpr m' a -> r) ->
      r
    flattenProdLoops scM [] dIx gVal k = k scM [] dIx gVal
    flattenProdLoops scM ((SomeSIx (SIxProd s1 s2), v) : rest) dIx gVal k =
      withFresh2 scM $ \b1 b2 sc2 ->
        withDExt2 b1 b2 $
          let v1 = sinkName (nameOf b1)
              v2 = nameOf b2
              pairIx = RIxPair (RIxVar v1 s1) (RIxVar v2 s2)
              sub = addSubstIx v pairIx (sinkSub (idSub @m))
              dIx' = simplifyIxOrdPairs (substIx sc2 sub dIx)
              gVal' = substExpr sc2 sub gVal
              rest' = [(s, sinkName lv) | (s, lv) <- rest]
           in flattenProdLoops sc2 ((SomeSIx s1, v1) : (SomeSIx s2, v2) : rest') dIx' gVal' k
    flattenProdLoops scM ((s0, v0) : rest) dIx gVal k =
      flattenProdLoops scM rest dIx gVal $ \scEnd restEnd dIxEnd gValEnd ->
        -- v0 was allocated before scM so it remains valid in scEnd (which extends scM)
        k scEnd ((s0, unsafeNameInScope (nameId v0)) : restEnd) dIxEnd gValEnd

    -- Combine a non-empty list of loop axes into one flat product SIx and
    -- substitute each axis variable with its projection from a fresh binder.
    reduceUnusedLoops ::
      forall m.
      (Distinct m) =>
      Scope m ->
      [(SomeSIx, Name IxR m)] ->
      RawExpr m a ->
      Maybe (RawExpr m a)
    reduceUnusedLoops scM unused0 body0 =
      let (unitAxes, nonUnitAxes) = partition (\(SomeSIx s, _) -> sixStaticSize s == Just 1) unused0
          unitSub = foldl' (\s (SomeSIx uSh, uv) -> addSubstIx uv (RIxConst 0 uSh) s) (idSub @m) unitAxes
          body1 = if null unitAxes then body0 else substExpr scM unitSub body0
       in case nonUnitAxes of
            [] -> Just body1
            [(SomeSIx uSh, uv)] ->
              withAddComm @a Nothing $
                Just (closeLoopReduce scM (addMonoidSpec @a) uSh uv body1)
            _ ->
              withAddComm @a Nothing $
                case packActiveLoops nonUnitAxes of
                  SomePackedLoops prodSh _ addSubs ->
                    Just $ withFresh scM $ \bProd scProd ->
                      let sub = addSubs (RIxVar (nameOf bProd) prodSh) (sinkSub (idSub @m))
                       in mkReduce (addMonoidSpec @a) prodSh bProd (substExpr scProd sub body1)

    tryProjectFlattenedLoops ::
      [(SomeSIx, Name IxR n)] ->
      RawIx n j ->
      RawExpr n a ->
      Maybe (RawNode VoidS j a)
    tryProjectFlattenedLoops ls0 dIx0 gVal0 =
      flattenProdLoops sc ls0 dIx0 gVal0 $ \sc1 ls dIx gVal ->
        let dstVars = rawIxFreeVars dIx
            (usedLs, unusedLs) = partition (\(_, lv) -> IS.member (nameId lv) dstVars) ls
            maxOtherSz = case sixStaticSize targetSh of
              Just tSz | tSz <= 64 -> 4096
              _ -> 256
            wrapGuard :: RawExpr m Bool -> RawExpr m a -> RawExpr m a
            wrapGuard ok body = case ok of
              ELit _ True -> body
              _ -> mkIf ok body zeroRawExpr
            emitWithInv ::
              forall m k.
              (Distinct m) =>
              Scope m ->
              Name IxR m ->
              [(SomeSIx, Name IxR m)] ->
              IxInverse j k ->
              RawExpr m a ->
              Maybe (RawNode VoidS j a)
            emitWithInv scM dVar unusedHere (IxInverse inv) bG =
              let mOtherSz = product <$> mapM (\(SomeSIx s, _) -> sixStaticSize s) unusedHere
               in case mOtherSz of
                    Just 1 ->
                      tryCloseNode $ withFresh scM $ \bP scP ->
                        let (okE, srcIx) = inv (RIxVar (nameOf bP) targetSh)
                            sub0 = addSubstIx dVar srcIx (sinkSub (idSub @m))
                            sub = foldl' (\s (SomeSIx uSh, uv) -> addSubstIx uv (RIxConst 0 uSh) s) sub0 unusedHere
                         in mkFor targetSh bP (wrapGuard okE (substExpr scP sub bG))
                    Just otherSz
                      | otherSz <= maxOtherSz, not (exprHasReduceAD bG) ->
                          withFresh scM $ \bP scP ->
                            let (okE, srcIx) = inv (RIxVar (nameOf bP) targetSh)
                                sub = addSubstIx dVar srcIx (sinkSub (idSub @m))
                                bSub = substExpr scP sub bG
                                unusedP = [(s, sinkName lv) | (s, lv) <- unusedHere]
                             in case reduceUnusedLoops scP unusedP bSub of
                                  Just redE -> tryCloseNode (mkFor targetSh bP (wrapGuard okE redE))
                                  Nothing -> Nothing
                    _ -> Nothing
         in case usedLs of
              [(SomeSIx dSh, dVar)]
                | Just inv <- invertSingleLoopIx dSh dVar targetSh dIx ->
                    emitWithInv sc1 dVar unusedLs inv gVal
              [(SomeSIx sA, vA), (SomeSIx sB, vB)] ->
                withFresh sc1 $ \bPair sc2 ->
                  let prodSh = SIxProd sA sB
                      pVarIx = RIxVar (nameOf bPair) prodSh
                      sub = addSubstIx vB (RIxSnd pVarIx) (addSubstIx vA (RIxFst pVarIx) (sinkSub (idSub)))
                      dIx2 = simplifyIxOrdPairs (substIx sc2 sub dIx)
                      gVal2 = substExpr sc2 sub gVal
                      unused2 = [(s, sinkName lv) | (s, lv) <- unusedLs]
                   in case invertSingleLoopIx prodSh (nameOf bPair) targetSh dIx2 of
                        Just inv -> emitWithInv sc2 (nameOf bPair) unused2 inv gVal2
                        Nothing -> Nothing
              _ -> Nothing

--------------------------------------------------------------------------------
-- 2C. `NRunAccum` (`AccumM`) Pullback — Dex `for` / `accum` Duality
--------------------------------------------------------------------------------

backpropRunAccum ::
  forall i a s.
  (TensorScalar a, Floating a, Show a) =>
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  MonoidSpec a ->
  SIx i ->
  [AccumStmt VoidS i a] ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  ST s ()
backpropRunAccum addAdj cm sh stms primalOut cot =
  withIxSet sh $
    withAddComm @a (pure ()) $ do
      let outTab = rawNodeToTab primalOut
          weightOf :: forall m. (Distinct m) => Scope m -> RawIx m i -> RawExpr m a -> RawExpr m a
          weightOf sc ix vE
            | commMonoidIsAdd cm = mkLit 1
            | otherwise =
                withFloatScalar @a (mkLit 1) $
                  if msFastKind cm == MonoidFastMax || msFastKind cm == MonoidFastMin
                    then
                      let cntStms = map (mapAcc emptyScope (\scA i0 v0 -> unExpr (select (openRawExpr v0 .== (outTab ! openRawIx i0)) 1 0) scA)) stms
                          cntTab = rawNodeToTab (mkRunAccum (addMonoidSpec @a) sh (AccumProgram cntStms))
                          ixH = openRawIx ix
                          c = cntTab ! ixH
                       in unExpr (select (openRawExpr vE .== (outTab ! ixH)) (1 / select (c .> 0) c 1) 0) sc
                    else
                      if msFastKind cm == MonoidFastMul
                        then
                          let nzStms = map (mapAcc emptyScope (\scA _ v0 -> unExpr (select (openRawExpr v0 .== 0) 1 (openRawExpr v0)) scA)) stms
                              zcStms = map (mapAcc emptyScope (\scA _ v0 -> unExpr (select (openRawExpr v0 .== 0) 1 0) scA)) stms
                              nzTab = rawNodeToTab (mkRunAccum (mulMonoidSpec @a) sh (AccumProgram nzStms))
                              zcTab = rawNodeToTab (mkRunAccum (addMonoidSpec @a) sh (AccumProgram zcStms))
                              ve = openRawExpr vE
                              ixH = openRawIx ix
                              nzP = nzTab ! ixH
                              zc = zcTab ! ixH
                              andB = mapExpr2 (mkBinOp BAnd)
                           in unExpr (select (zc .== 0) (nzP / select (ve .== 0) 1 ve) (select ((zc .== 1) `andB` (ve .== 0)) nzP 0)) sc
                        else
                          unExpr (commMonoidElementWeight cm (openRawExpr vE) (outTab ! openRawIx ix)) sc

          goStms :: forall m. (Distinct m) => Scope m -> [(SomeSIx, Name IxR m)] -> [RawExpr m Bool] -> [AccumStmt m i a] -> ST s ()
          goStms sc loops conds = mapM_ (goStmt sc loops conds)

          goStmt :: forall m. (Distinct m) => Scope m -> [(SomeSIx, Name IxR m)] -> [RawExpr m Bool] -> AccumStmt m i a -> ST s ()
          goStmt sc loops conds = \case
            AccumWrite ix valE ->
              let cAtIx = mkIndex (sinkClosedNode cot) ix
                  w = weightOf sc ix valE
               in backpropExpr addAdj sc loops conds valE (mulRawExpr cAtIx (conjRawExpr w))
            AccumParFor jSh b@(Binder v) body ->
              withDistinctExt (binderExt b) $
                goStms
                  (extendScope sc b)
                  ([(s, sinkName lv) | (s, lv) <- loops] <> [(SomeSIx jSh, v)])
                  (map sinkExpr conds)
                  body
            AccumWhen cond body ->
              goStms sc loops (cond : conds) body
      goStms emptyScope [] [] stms
  where
    mapAcc ::
      forall m.
      (Distinct m) =>
      Scope m ->
      (forall p. (Distinct p) => Scope p -> RawIx p i -> RawExpr p a -> RawExpr p a) ->
      AccumStmt m i a ->
      AccumStmt m i a
    mapAcc sc f = \case
      AccumWrite ix v -> AccumWrite ix (f sc ix v)
      AccumParFor s b body ->
        withDistinctExt (binderExt b) $
          AccumParFor s b (map (mapAcc (extendScope sc b) f) body)
      AccumWhen c body -> AccumWhen c (map (mapAcc sc f) body)

--------------------------------------------------------------------------------
-- 2D. Sequential `NScan` Pullback (Uncheckpointed & `CheckpointScan B` O(sqrt T)!)
--------------------------------------------------------------------------------

backpropScan ::
  forall i l1 l2 a s.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  Maybe Int -> -- explicit CheckpointScan stride override
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  SIx i ->
  RawExpr VoidS a ->
  RawNode VoidS i a ->
  NameBinder ScR VoidS l1 ->
  NameBinder ScR l1 l2 ->
  RawExpr l2 a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  ST s ()
backpropScan cfg mStride addAdj sh initE xs bC@(Binder vC) bX@(Binder vX) stepE primalYs cot =
  withIxSet sh $
    withDistinctExt (binderExt bC) $
      withDistinctExt (binderExt bX) $ do
        let strideOpt = case mStride of
              Just b -> Just b
              Nothing -> adScanCheckpointStride cfg
            sc2 = unsafeAdvanceScope (extendScope (extendScope emptyScope bC) bX) (1 + maxBinderIdExpr stepE)
            -- Symbolic partials d(step)/dc and d(step)/dx!
            (dStepDc, dStepDx) = scalarPartials2 sc2 (sinkName vC) vX stepE
            nExpr = mkShapeSize sh
            -- Build reverse TensorST computing both barX (MTab) and barInit (TRef -> scalar)!
            barXNode = case strideOpt of
              Just b | b > 1 -> buildCheckpointedScanRev b sh initE xs primalYs cot bC bX stepE dStepDc dStepDx nExpr
              _ -> buildDirectScanRev sh initE xs primalYs cot bC bX dStepDc dStepDx nExpr
            barInitExpr = buildScanBarInit sh initE xs primalYs cot bC bX dStepDc nExpr
        addAdj xs barXNode
        let scInit = unsafeAdvanceScope emptyScope (1 + max (maxBinderIdExpr initE) (maxBinderIdExpr barInitExpr))
        backpropExpr addAdj scInit [] [] initE barInitExpr

-- | Compute exact symbolic partial derivatives @(dE/dv1, dE/dv2)@ of a scalar
-- 'RawExpr' with respect to two 'EScalarVar' names (pure reverse-mode over AST,
-- preserving 'ELet' sharing via local cotangent accumulators).
scalarPartials2 ::
  forall n a.
  (Distinct n, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  Name ScR n ->
  Name ScR n ->
  RawExpr n a ->
  (RawExpr n a, RawExpr n a)
scalarPartials2 sc0 v1 v2 expr =
  runST goST
  where
    goST :: forall s. ST s (RawExpr n a, RawExpr n a)
    goST = do
      r1 <- newSTRef (zeroRawExpr :: RawExpr n a)
      r2 <- newSTRef (zeroRawExpr :: RawExpr n a)
      let wrapLets :: (Distinct m) => Scope m -> [LetEntry m] -> RawExpr m a -> RawExpr m a
          wrapLets sc ls body = foldr (\(LetEntry vid rhs) acc -> closeLet sc vid rhs acc) body ls

          go ::
            forall m.
            (Distinct m) =>
            Scope m ->
            [LetEntry m] ->
            IM.IntMap (SomeExprRef s) ->
            RawExpr m a ->
            RawExpr m a ->
            ST s ()
          go _ _ _ _ c | isZeroRawExpr c = pure ()
          go sc curLets letCots e c = case e of
            EScalarVar _ vid _
              | nameId vid == nameId v1 -> modifySTRef' r1 (`addRawExpr` unsafeNarrowExpr (wrapLets sc curLets c))
              | nameId vid == nameId v2 -> modifySTRef' r2 (`addRawExpr` unsafeNarrowExpr (wrapLets sc curLets c))
              | Just (SomeExprRef (cotRef :: STRef s (RawExpr l0 b'))) <- IM.lookup (nameId vid) letCots,
                Just Refl <- eqT @a @b' ->
                  let innerLets = case dropWhile (\(LetEntry lv _) -> nameId lv /= nameId vid) curLets of
                        (_ : rest) -> rest
                        [] -> []
                   in modifySTRef' cotRef (`addRawExpr` unsafeNarrowExpr (wrapLets sc innerLets c))
              | otherwise -> pure ()
            EUnOp _ op x ->
              let fp = unExpr (unOpDeriv1 op (openRawExpr x)) sc
               in go sc curLets letCots x (mulRawExpr c fp)
            EBinOp _ op x y -> case op of
              BAdd -> go sc curLets letCots x c >> go sc curLets letCots y c
              BSub -> go sc curLets letCots x c >> go sc curLets letCots y (subRawExpr zeroRawExpr c)
              BMul -> go sc curLets letCots x (mulRawExpr c y) >> go sc curLets letCots y (mulRawExpr c x)
              _ ->
                let (fxE, fyE) = binOpDeriv1 op (openRawExpr x) (openRawExpr y)
                 in go sc curLets letCots x (mulRawExpr c (unExpr fxE sc)) >> go sc curLets letCots y (mulRawExpr c (unExpr fyE sc))
            ESelect _ cond t f -> do
              go sc curLets letCots t (mkSelect cond c zeroRawExpr)
              go sc curLets letCots f (mkSelect cond zeroRawExpr c)
            EIf _ cond t f -> do
              go sc curLets letCots t (mkIf cond c zeroRawExpr)
              go sc curLets letCots f (mkIf cond zeroRawExpr c)
            ELet _ b@(Binder vid) (rhs :: RawExpr m b) (body :: RawExpr l a) ->
              withDistinctExt (binderExt b) $
                let sc' = extendScope sc b
                    curLets' = map sinkLetEntry curLets <> [LetEntry vid (sinkExpr rhs)]
                 in case eqT @a @b of
                      Just Refl -> do
                        vCotRef <- newSTRef (zeroRawExpr :: RawExpr l a)
                        let letCots' = IM.insert (nameId vid) (SomeExprRef vCotRef) letCots
                        go sc' curLets' letCots' body (sinkExpr c)
                        vCot <- readSTRef vCotRef
                        go sc curLets letCots rhs (mkLet b rhs vCot)
                      Nothing -> go sc' curLets' letCots body (sinkExpr c)
            EAnnotate _ _ x -> go sc curLets letCots x c
            _ -> pure ()
      go sc0 [] IM.empty expr (mkLit 1)
      (,) <$> readSTRef r1 <*> readSTRef r2

mkReadMTabA :: forall a n j. (TensorScalar a) => Name MTabR n -> SIx j -> RawIx n j -> RawExpr n a
mkReadMTabA = mkReadMTab

zeroExprA :: forall a n. (TensorScalar a) => RawExpr n a
zeroExprA = zeroRawExpr

zeroNodeA :: forall a n j. (TensorScalar a) => SIx j -> RawNode n j a
zeroNodeA = zeroRawNode

-- | Standard O(T) reverse scan using saved primal carries @primalYs@.
buildDirectScanRev ::
  forall i l1 l2 a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  SIx i ->
  RawExpr VoidS a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  NameBinder ScR VoidS l1 ->
  NameBinder ScR l1 l2 ->
  RawExpr l2 a ->
  RawExpr l2 a ->
  RawExpr VoidS Int64 ->
  RawNode VoidS i a
buildDirectScanRev sh initE xs primalYs cot bC@(Binder _) bX@(Binder _) dStepDc dStepDx nExpr =
  withOpenedScope emptyScope $ \scST ->
    let (barCId, scST1) = unsafeFreshBinderIn scST
        (barXId, scST2) = unsafeFreshBinderIn scST1
        (tmpCotId, scST3) = unsafeFreshBinderIn scST2
        loopStmt = withFresh scST3 $ \bK scK ->
          let tOrd = mkBinOp BSub (mkBinOp BSub (sinkClosedExpr nExpr) (mkLit (1 :: Int64))) (mkOrd (RIxVar (nameOf bK) sh))
              tIx = RIxFromOrd sh tOrd
              isZero = mkCmp CEq tOrd (mkLit (0 :: Int64))
              prevIx = RIxFromOrd sh (mkSelect isZero (mkLit (0 :: Int64)) (mkBinOp BSub tOrd (mkLit (1 :: Int64))))
              cPrev = mkSelect isZero (sinkClosedExpr initE) (mkIndex (sinkClosedNode primalYs) prevIx)
              xCur = mkIndex (sinkClosedNode xs) tIx
              subStep = extendSubSubstSc bX xCur (extendSubSubstSc bC cPrev emptyVoidSub)
              dcE = substExpr scK subStep dStepDc
              dxE = substExpr scK subStep dStepDx
              barCK = sinkName barCId
              barXK = sinkName barXId
              tmpK = sinkName tmpCotId
              totCot = addRawExpr (mkReadSTRef @a barCK) (mkIndex (sinkClosedNode cot) tIx)
           in STFor
                sh
                bK
                [ STNewRef tmpK totCot,
                  STWriteMTab barXK sh tIx (mulRawExpr (mkReadSTRef @a tmpK) dxE),
                  STWriteRef barCK (mulRawExpr (mkReadSTRef @a tmpK) dcE)
                ]
        stms =
          [ STNewRef barCId (mkLit (0 :: a)),
            STNewMTab barXId sh (zeroNodeA @a sh),
            loopStmt
          ]
     in mkRunST sh (STProgram stms barXId)

-- | Segmented O(sqrt T) checkpointed reverse scan: recomputes each B-element
-- segment locally from boundary carries stored every B steps!
buildCheckpointedScanRev ::
  forall i l1 l2 a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Int ->
  SIx i ->
  RawExpr VoidS a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  NameBinder ScR VoidS l1 ->
  NameBinder ScR l1 l2 ->
  RawExpr l2 a ->
  RawExpr l2 a ->
  RawExpr l2 a ->
  RawExpr VoidS Int64 ->
  RawNode VoidS i a
buildCheckpointedScanRev stride sh initE xs primalYs cot bC@(Binder _) bX@(Binder _) stepE dStepDc dStepDx nExpr =
  case sixStaticSize sh of
    Just n | n > 0 ->
      let b = max 1 (min stride n)
          nBlocks = (n + b - 1) `div` b
       in case (someNatVal (fromIntegral nBlocks), someNatVal (fromIntegral b)) of
            (SomeNat pNB, SomeNat pB) ->
              let nbSh = SIxFin pNB
                  bSh = SIxFin pB
                  -- Extract ONLY the O(sqrt T) block-boundary carries from the
                  -- already-computed forward scan `primalYs`.
                  ckptNode = withFresh emptyScope $ \bBlk _ ->
                    let blkOrd = mkOrd (RIxVar (nameOf bBlk) nbSh)
                        isBlk0 = mkCmp CEq blkOrd (mkLit (0 :: Int64))
                        prevBlkOrd = mkBinOp BSub (mkBinOp BMul blkOrd (mkLit (fromIntegral b :: Int64))) (mkLit (1 :: Int64))
                        prevBlkIx = RIxFromOrd sh (mkSelect isBlk0 (mkLit (0 :: Int64)) prevBlkOrd)
                     in mkFor nbSh bBlk (mkSelect isBlk0 (sinkClosedExpr initE) (mkIndex (sinkClosedNode primalYs) prevBlkIx))
               in withOpenedScope emptyScope $ \scST ->
                    let (barCId, scST1) = unsafeFreshBinderIn scST
                        (barXId, scST2) = unsafeFreshBinderIn scST1
                        (segId, scST3) = unsafeFreshBinderIn scST2
                        (curCId, scST4) = unsafeFreshBinderIn scST3
                        (tmpRematId, scST5) = unsafeFreshBinderIn scST4
                        (tmpRevId, scST6) = unsafeFreshBinderIn scST5
                        outerLoop = withFresh scST6 $ \bB scB ->
                          let revBOrd = mkBinOp BSub (mkLit (fromIntegral (nBlocks - 1) :: Int64)) (mkOrd (RIxVar (nameOf bB) nbSh))
                              revBIx = RIxFromOrd nbSh revBOrd
                              segStartOrd = mkBinOp BMul revBOrd (mkLit (fromIntegral b :: Int64))
                              rematLoop = withFresh scB $ \bJ scJ ->
                                withDExt2 bB bJ $
                                  let rematOrd = mkBinOp BAdd (sinkExpr segStartOrd) (mkOrd (RIxVar (nameOf bJ) bSh))
                                      inRangeRemat = mkCmp CLt rematOrd (sinkClosedExpr nExpr)
                                      rematIx = RIxFromOrd sh (mkSelect inRangeRemat rematOrd (mkLit (0 :: Int64)))
                                      curCJ = sinkName curCId
                                      segJ = sinkName segId
                                      tmpRematJ = sinkName tmpRematId
                                      subRemat = extendSubSubstSc bX (mkIndex (sinkClosedNode xs) rematIx) (extendSubSubstSc bC (mkReadSTRef @a curCJ) emptyVoidSub)
                                      rematStepSub = substExpr scJ subRemat stepE
                                   in STFor
                                        bSh
                                        bJ
                                        [ STWriteMTab segJ bSh (RIxVar (nameOf bJ) bSh) (mkReadSTRef @a curCJ),
                                          STWhen
                                            inRangeRemat
                                            [ STNewRef tmpRematJ rematStepSub,
                                              STWriteRef curCJ (mkReadSTRef @a tmpRematJ)
                                            ]
                                        ]
                              revLoop = withFresh scB $ \bJ scJ ->
                                withDExt2 bB bJ $
                                  let revJOrd = mkBinOp BSub (mkLit (fromIntegral (b - 1) :: Int64)) (mkOrd (RIxVar (nameOf bJ) bSh))
                                      revJIx = RIxFromOrd bSh revJOrd
                                      revGlobalOrd = mkBinOp BAdd (sinkExpr segStartOrd) revJOrd
                                      inRangeRev = mkCmp CLt revGlobalOrd (sinkClosedExpr nExpr)
                                      revGlobalIx = RIxFromOrd sh (mkSelect inRangeRev revGlobalOrd (mkLit (0 :: Int64)))
                                      segJ = sinkName segId
                                      barCJ = sinkName barCId
                                      barXJ = sinkName barXId
                                      tmpRevJ = sinkName tmpRevId
                                      cPrevHere = mkReadMTabA @a segJ bSh revJIx
                                      xHere = mkIndex (sinkClosedNode xs) revGlobalIx
                                      revSub = extendSubSubstSc bX xHere (extendSubSubstSc bC cPrevHere emptyVoidSub)
                                      dcE = substExpr scJ revSub dStepDc
                                      dxE = substExpr scJ revSub dStepDx
                                      totCot = addRawExpr (mkReadSTRef @a barCJ) (mkIndex (sinkClosedNode cot) revGlobalIx)
                                   in STFor
                                        bSh
                                        bJ
                                        [ STWhen
                                            inRangeRev
                                            [ STNewRef tmpRevJ totCot,
                                              STWriteMTab barXJ sh revGlobalIx (mulRawExpr (mkReadSTRef @a tmpRevJ) dxE),
                                              STWriteRef barCJ (mulRawExpr (mkReadSTRef @a tmpRevJ) dcE)
                                            ]
                                        ]
                           in STFor
                                nbSh
                                bB
                                [ STWriteRef (sinkName curCId) (mkIndex (sinkClosedNode ckptNode) revBIx),
                                  rematLoop,
                                  revLoop
                                ]
                        revStms =
                          [ STNewRef curCId (sinkClosedExpr initE),
                            STNewRef barCId (mkLit (0 :: a)),
                            STNewMTab barXId sh (zeroNodeA @a sh),
                            STNewMTab segId bSh (zeroNodeA @a bSh),
                            outerLoop
                          ]
                     in mkRunST sh (STProgram revStms barXId)
    _ ->
      -- Dynamic or empty shapes: fall back to direct scan
      buildDirectScanRev sh initE xs primalYs cot bC bX dStepDc dStepDx nExpr

buildScanBarInit ::
  forall i l1 l2 a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  SIx i ->
  RawExpr VoidS a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  NameBinder ScR VoidS l1 ->
  NameBinder ScR l1 l2 ->
  RawExpr l2 a ->
  RawExpr VoidS Int64 ->
  RawExpr VoidS a
buildScanBarInit sh initE xs primalYs cot bC@(Binder _) bX@(Binder _) dStepDc nExpr =
  withOpenedScope emptyScope $ \scST ->
    let (barCId, scST1) = unsafeFreshBinderIn scST
        (tmpCotId, scST2) = unsafeFreshBinderIn scST1
        loopStmt = withFresh scST2 $ \bK scK ->
          let tOrd = mkBinOp BSub (mkBinOp BSub (sinkClosedExpr nExpr) (mkLit (1 :: Int64))) (mkOrd (RIxVar (nameOf bK) sh))
              tIx = RIxFromOrd sh tOrd
              isZero = mkCmp CEq tOrd (mkLit (0 :: Int64))
              prevIx = RIxFromOrd sh (mkSelect isZero (mkLit (0 :: Int64)) (mkBinOp BSub tOrd (mkLit (1 :: Int64))))
              cPrev = mkSelect isZero (sinkClosedExpr initE) (mkIndex (sinkClosedNode primalYs) prevIx)
              xCur = mkIndex (sinkClosedNode xs) tIx
              subStep = extendSubSubstSc bX xCur (extendSubSubstSc bC cPrev emptyVoidSub)
              dcE = substExpr scK subStep dStepDc
              barCK = sinkName barCId
              tmpK = sinkName tmpCotId
              totCot = addRawExpr (mkReadSTRef @a barCK) (mkIndex (sinkClosedNode cot) tIx)
           in STFor
                sh
                bK
                [ STNewRef tmpK totCot,
                  STWriteRef barCK (mulRawExpr (mkReadSTRef @a tmpK) dcE)
                ]
        stms =
          [ STNewRef barCId (mkLit (0 :: a)),
            loopStmt
          ]
     in mkRunSTScalar (STProgram stms (RawExprS (mkReadSTRef @a barCId)))

--------------------------------------------------------------------------------
-- 2E. General `TensorST` Reverse Mode (`NRunST` & `ERunSTScalar`)
--------------------------------------------------------------------------------

data STExtDep a where
  STExtDep :: !(SIx j) -> !(RawNode VoidS j a) -> STExtDep a

-- | Collect all unique closed external 'RawNode' dependencies read inside an 'STProgram'.
collectSTExtDeps :: forall m a. (TensorScalar a) => [STStmt m] -> Map.Map Digest (STExtDep a)
collectSTExtDeps = foldl' goStmt Map.empty
  where
    goStmt :: forall k. Map.Map Digest (STExtDep a) -> STStmt k -> Map.Map Digest (STExtDep a)
    goStmt m = \case
      STNewRef _ e -> goE m e
      STWriteRef _ e -> goE m e
      STNewMTab _ s (n :: RawNode k j b) ->
        case (eqT @a @b, tryCloseNode n) of
          (Just Refl, Just nCl) -> Map.insert (rawNodeDigest nCl) (STExtDep s nCl) m
          _ -> m
      STWriteMTab _ _ ix e -> goE (goIx m ix) e
      STAtomicAddMTab _ _ ix e -> goE (goIx m ix) e
      STFor _ _ body -> foldl' goStmt m body
      STWhile c body -> foldl' goStmt (goE m c) body
      STWhen c body -> foldl' goStmt (goE m c) body
      STParFor _ _ body -> foldl' goStmt m body
      STReduce _ _ _ body _ -> goE m body
      STContractUpdate _ _ sA sB sC _ ->
        foldl' goE m (concatMap (\s -> [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]) [sA, sB, sC])
    goIx :: forall k j. Map.Map Digest (STExtDep a) -> RawIx k j -> Map.Map Digest (STExtDep a)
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
    goE :: forall k b. Map.Map Digest (STExtDep a) -> RawExpr k b -> Map.Map Digest (STExtDep a)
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
      EIndex _ (n :: RawNode k j b) ix ->
        let m1 = goIx m ix
         in case (eqT @a @b, tryCloseNode n) of
              (Just Refl, Just nCl) -> Map.insert (rawNodeDigest nCl) (STExtDep (rawNodeShape nCl) nCl) m1
              _ -> m1
      EReduce _ _ _ _ body -> goE m body
      EScalarPrim _ _ args -> goH m args
      EAnnotate _ _ x -> goE m x
      EReadMTab _ _ _ ix -> goIx m ix
      ERunSTScalar _ (STProgram stms (RawExprS r)) -> goE (foldl' goStmt m stms) r
      EGuardedAffine _ _ ix _ body -> goE (goIx m ix) body
      _ -> m
    goH :: forall k ts. Map.Map Digest (STExtDep a) -> HExprArgs k ts -> Map.Map Digest (STExtDep a)
    goH m HANil = m
    goH m (HACons e rest) = goH (goE m e) rest

data TapeBuildState (lOut :: S) a = TapeBuildState
  { tbNextId :: !Int,
    tbInitStmts :: ![STStmt lOut], -- tape & adjoint MTab/TRef allocations before forward pass
    tbBarOffset :: !Int,
    tbExtBarIds :: !(Map.Map Digest (Name MTabR lOut)),
    tbMTabInitDeps :: !(IM.IntMap Digest), -- mtabId -> digest of initNode
    tbRefShapes :: !(IM.IntMap SomeSIx) -- mtabId -> shape
  }

type TapeM lOut a = State (TapeBuildState lOut a)

allocTBRef :: TapeM lOut a (Name RefR lOut)
allocTBRef = do
  i <- gets tbNextId
  modify' (\st -> st {tbNextId = i + 1})
  pure (unsafeNameInScope i)

allocTBMTab :: TapeM lOut a (Name MTabR lOut)
allocTBMTab = do
  i <- gets tbNextId
  modify' (\st -> st {tbNextId = i + 1})
  pure (unsafeNameInScope i)

barRefOf :: Int -> Name RefR m -> Name RefR m
barRefOf off r = unsafeNameInScope (nameId r + off)

barMTabOf :: Int -> Name MTabR m -> Name MTabR m
barMTabOf off t = unsafeNameInScope (nameId t + off)

emitTBInit :: STStmt lOut -> TapeM lOut a ()
emitTBInit s = modify' (\st -> st {tbInitStmts = tbInitStmts st <> [s]})

-- | Represent the active loop-history shape and current forward/reverse index
-- expression (in forward scope @mf@ and reverse scope @mr@) for saving
-- overwritten STRef/MTab/STWhen values inside loops.
data HistCtx (mf :: S) (mr :: S) where
  HistEmpty :: HistCtx mf mr
  HistLoop :: !(SIx h) -> !(RawIx mf h) -> !(RawIx mr h) -> HistCtx mf mr

sinkHist :: (DExt mf mf', DExt mr mr') => HistCtx mf mr -> HistCtx mf' mr'
sinkHist HistEmpty = HistEmpty
sinkHist (HistLoop hSh fIx rIx) = HistLoop hSh (sinkIx fIx) (sinkIx rIx)

sinkHistR :: (DExt mr mr') => HistCtx mf mr -> HistCtx mf mr'
sinkHistR HistEmpty = HistEmpty
sinkHistR (HistLoop hSh fIx rIx) = HistLoop hSh fIx (sinkIx rIx)

extendHist :: HistCtx mf mr -> SIx l -> RawIx mf l -> RawIx mr l -> HistCtx mf mr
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
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  SIx i ->
  STProgram VoidS (Name MTabR) ->
  RawNode VoidS i a ->
  ST s ()
backpropRunST cfg addAdj _outSh (STProgram stms resMTab) cot = do
  let extDeps = collectSTExtDeps @_ @a stms
  when (not (Map.null extDeps)) $ do
    let barOff = 1 + maxSTId stms
        initNextId = 2 * barOff + 10
        initNextVar = 2 + maximum (0 : maxVarInNode cot : [maxVarInNode n | STExtDep _ n <- Map.elems extDeps])
    extendScopeTo emptyScope (max initNextId initNextVar) $ \(scOut :: Scope lOut) -> do
      let stmsOut = substSTStmts scOut (unsafeCoerce (idSub @VoidS)) stms
          resIdOut = unsafeNameInScope (nameId resMTab) :: Name MTabR lOut
          (extPairs, st0) =
            runState
              ( mapM
                  ( \(dig, STExtDep sh _) -> do
                      eid <- allocTBMTab
                      emitTBInit (STNewMTab eid sh (zeroNodeA @a sh))
                      pure (dig, eid)
                  )
                  (Map.toList extDeps)
              )
              TapeBuildState
                { tbNextId = initNextId,
                  tbInitStmts = [],
                  tbBarOffset = barOff,
                  tbExtBarIds = Map.empty,
                  tbMTabInitDeps = IM.empty,
                  tbRefShapes = IM.empty
                }
          extBarMap = Map.fromList extPairs
          st1 = st0 {tbExtBarIds = extBarMap}
          ((fwdStms, revStms), stFinal) =
            case dExtRefl @lOut of
              Ext -> runState (compileSTPair @a cfg scOut scOut idSub HistEmpty stmsOut) st1
          -- Seed barMTab[resIdOut] with cot before reverse pass
          cotSh = rawNodeShape cot
          seedResStmts =
            [ withFresh scOut $ \bSeed _ ->
                let sIx = RIxVar (nameOf bSeed) cotSh
                 in STParFor
                      cotSh
                      bSeed
                      [ STWriteMTab (sinkName (barMTabOf barOff resIdOut)) cotSh sIx (mkIndex (sinkClosedNode cot) sIx)
                      ]
            ]
          -- After reverse pass, fold each STNewMTab's final barMTab into its initNode's extBarMTab!
          foldInitBarStmts =
            concat
              [ case (IM.lookup tid (tbRefShapes stFinal), Map.lookup initDig extBarMap) of
                  (Just (SomeSIx mSh), Just extBarId) ->
                    [ withFresh scOut $ \bV _ ->
                        let ix = RIxVar (nameOf bV) mSh
                            extBarV = sinkName extBarId
                            barTabV = sinkName (unsafeNameInScope (tid + barOff) :: Name MTabR lOut)
                            prevE = mkReadMTabA @a extBarV mSh ix
                            barE = mkReadMTabA @a barTabV mSh ix
                         in STParFor mSh bV [STWriteMTab extBarV mSh ix (addRawExpr prevE barE)]
                    ]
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
  forall n a s.
  (Distinct n, TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  Scope n ->
  [(SomeSIx, Name IxR n)] ->
  [RawExpr n Bool] ->
  STProgram n (RawExprS a) ->
  RawExpr n a ->
  ST s ()
backpropRunSTScalar cfg addAdj scN loops conds (STProgram (stms :: [STStmt lProg]) (RawExprS resE)) cotScalar0 = do
  -- Close any trivial SIxUnit enclosing loop variables to RIxConst 0 SIxUnit so
  -- the emitted reverse NRunST is completely closed even without beta-fusion.
  let (unitVars, nonUnitLoops) =
        foldr
          ( \lv@(SomeSIx lSh, v0) (us, ns) ->
              case lSh of
                SIxUnit -> (v0 : us, ns)
                _ -> (us, lv : ns)
          )
          ([] :: [Name IxR n], [] :: [(SomeSIx, Name IxR n)])
          loops
      subUnitN = foldl' (\s v0 -> addSubstIx v0 (RIxConst 0 SIxUnit) s) (idSub @n) unitVars
      closeUnitE :: forall b. (TensorScalar b) => RawExpr n b -> RawExpr n b
      closeUnitE e = if null unitVars then e else substExpr scN subUnitN e
      cotScalar = closeUnitE cotScalar0
      conds' = map closeUnitE conds
  let extDeps = collectSTExtDeps @_ @a (stms <> [STNewRef (unsafeNameInScope (-1)) resE])
  when (not (Map.null extDeps)) $ do
    let barOff = 1 + maxSTId stms
        initNextId = 2 * barOff + 10
        initNextVar = 2 + maximum (0 : map (nameId . snd) nonUnitLoops <> [maxVarInExpr resE, maxVarInExpr cotScalar])
    extendScopeTo scN (max initNextId initNextVar) $ \(scOut :: Scope lOut) -> do
      let subIn :: Sub lProg lOut
          subIn = foldl' (\s v0 -> addSubstIx (sinkName v0) (RIxConst 0 SIxUnit) s) (unsafeCoerce (idSub @VoidS)) unitVars
          stmsOut = substSTStmts scOut subIn stms
          resEOut = substExpr scOut subIn resE
          (extPairs, st0) =
            runState
              ( mapM
                  ( \(dig, STExtDep sh _) -> do
                      eid <- allocTBMTab
                      emitTBInit (STNewMTab eid sh (zeroNodeA @a sh))
                      pure (dig, eid)
                  )
                  (Map.toList extDeps)
              )
              TapeBuildState
                { tbNextId = initNextId,
                  tbInitStmts = [],
                  tbBarOffset = barOff,
                  tbExtBarIds = Map.empty,
                  tbMTabInitDeps = IM.empty,
                  tbRefShapes = IM.empty
                }
          extBarMap = Map.fromList extPairs
          st1 = st0 {tbExtBarIds = extBarMap}
          ((fwdStms, revStms, seedResStms), stFinal) =
            case dExtRefl @lOut of
              Ext ->
                runState
                  ( do
                      (fS, rS) <- compileSTPair @a cfg scOut scOut idSub HistEmpty stmsOut
                      sS <- backpropSTExprM scOut resEOut (sinkExpr cotScalar)
                      pure (fS, rS, sS)
                  )
                  st1
          foldInitBarStmts =
            concat
              [ case (IM.lookup tid (tbRefShapes stFinal), Map.lookup initDig extBarMap) of
                  (Just (SomeSIx mSh), Just extBarId) ->
                    [ withFresh scOut $ \bV _ ->
                        let ix = RIxVar (nameOf bV) mSh
                            extBarV = sinkName extBarId
                            barTabV = sinkName (unsafeNameInScope (tid + barOff) :: Name MTabR lOut)
                            prevE = mkReadMTabA @a extBarV mSh ix
                            barE = mkReadMTabA @a barTabV mSh ix
                         in STFor mSh bV [STWriteMTab extBarV mSh ix (addRawExpr prevE barE)]
                    ]
                  _ -> []
                | (tid, initDig) <- IM.toList (tbMTabInitDeps stFinal)
              ]
          fullStms = tbInitStmts stFinal <> fwdStms <> seedResStms <> revStms <> foldInitBarStmts
          -- P3.5: When nonUnitLoops or conds' is non-empty, bind nonUnitLoops INSIDE
          -- the NRunST via STFor (resetting local refs/adjoint MTabs each iteration)
          -- so the emitted NRunST is 100% closed with zero leaked outer loop vars or STRefs!
          extBarIdSet = IS.fromList (map nameId (Map.elems extBarMap))
          resetLocalInit = \case
            STNewRef rid initVal -> [STWriteRef rid initVal]
            STNewMTab tid mSh initNode
              | not (IS.member (nameId tid) extBarIdSet) ->
                  [ withFresh scOut $ \bR _ ->
                      let rIx = RIxVar (nameOf bR) mSh
                       in STFor mSh bR [STWriteMTab (sinkName tid) mSh rIx (mkIndex (sinkNode initNode) rIx)]
                  ]
            _ -> []
          perIterBody =
            let coreBody = concatMap resetLocalInit (tbInitStmts stFinal) <> fwdStms <> seedResStms <> revStms <> foldInitBarStmts
             in foldr (\c acc -> [STWhen (sinkExpr c) acc]) coreBody conds'
          loopWrappedStms =
            tbInitStmts stFinal
              <> foldr (\(SomeSIx lSh, lVar) acc -> [closeLoopSTFor scOut lSh (sinkName lVar) acc]) perIterBody nonUnitLoops
      -- For each external dep, emit a 100% closed mkRunST directly!
      forM_ (Map.toList extDeps) $ \(dig, STExtDep sh extNode) ->
        case Map.lookup dig extBarMap of
          Just extBarId ->
            let progStms = if null nonUnitLoops && null conds' then fullStms else loopWrappedStms
                innerNode = mkRunST sh (STProgram progStms extBarId :: STProgram n (Name MTabR))
             in case tryCloseNode innerNode of
                  Just closedN -> addAdj extNode closedN
                  Nothing -> error "backpropRunSTScalar: emitted non-closed adjoint node"
          Nothing -> pure ()

-- | Compile a list of 'STStmt's into @(tapedForwardStmts, adjointReverseStmts)@.
compileSTPair ::
  forall a lOut mf mr.
  (Distinct mf, Distinct mr, DExt lOut mf, DExt lOut mr, TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  Scope mf ->
  Scope mr ->
  Sub mf mr ->
  HistCtx mf mr ->
  [STStmt mf] ->
  TapeM lOut a ([STStmt mf], [STStmt mr])
compileSTPair cfg scF scR sub hist = go [] []
  where
    go fAcc rAcc [] = pure (fAcc, rAcc)
    go fAcc rAcc (s : ss) = do
      (f1, r1) <- compileOneST @a cfg scF scR sub hist s
      go (fAcc <> f1) (r1 <> rAcc) ss

compileOneST ::
  forall a lOut mf mr.
  (Distinct mf, Distinct mr, DExt lOut mf, DExt lOut mr, TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  Scope mf ->
  Scope mr ->
  Sub mf mr ->
  HistCtx mf mr ->
  STStmt mf ->
  TapeM lOut a ([STStmt mf], [STStmt mr])
compileOneST cfg scF scR sub hist stmt = do
  barOff <- gets tbBarOffset
  case stmt of
    STNewRef rid (e :: RawExpr mf b) ->
      case eqT @a @b of
        Just Refl -> do
          let ridOut = unsafeNameInScope (nameId rid) :: Name RefR lOut
              ridRev = unsafeNameInScope (nameId rid) :: Name RefR mr
              barRidRev = barRefOf barOff ridRev
              eRev = substExpr scR sub e
          -- Pre-allocate ref + adjoint ref outside loops so reverse pass can read/write them!
          emitTBInit (STNewRef ridOut (mkLit (0 :: a)))
          emitTBInit (STNewRef (barRefOf barOff ridOut) (mkLit (0 :: a)))
          (saveFwd, restoreRev) <- saveRefTape hist ridOut
          let fwd = saveFwd <> [STWriteRef rid e]
          cotSnapId <- allocTBRef
          let cotSnapRev = sinkName cotSnapId
          bpStmts <- backpropSTExprM scR eRev (mkReadSTRef @a cotSnapRev)
          let rev =
                [ STNewRef cotSnapRev (mkReadSTRef @a barRidRev),
                  STWriteRef barRidRev (mkLit (0 :: a))
                ]
                  <> restoreRev
                  <> bpStmts
          pure (fwd, rev)
        Nothing -> do
          -- Non-floating ref (e.g. Int64 counter or Bool): hoist zero-init outside loop
          let ridOut = unsafeNameInScope (nameId rid) :: Name RefR lOut
          emitTBInit (STNewRef ridOut (zeroExprA @b))
          pure ([STWriteRef rid e], [])
    STWriteRef rid (e :: RawExpr mf b) ->
      case eqT @a @b of
        Just Refl -> do
          let ridOut = unsafeNameInScope (nameId rid) :: Name RefR lOut
              ridRev = unsafeNameInScope (nameId rid) :: Name RefR mr
              barRidRev = barRefOf barOff ridRev
              eRev = substExpr scR sub e
          (saveFwd, restoreRev) <- saveRefTape hist ridOut
          let fwd = saveFwd <> [STWriteRef rid e]
          cotSnapId <- allocTBRef
          let cotSnapRev = sinkName cotSnapId
          bpStmts <- backpropSTExprM scR eRev (mkReadSTRef @a cotSnapRev)
          let rev =
                [ STNewRef cotSnapRev (mkReadSTRef @a barRidRev),
                  STWriteRef barRidRev (mkLit (0 :: a))
                ]
                  <> restoreRev
                  <> bpStmts
          pure (fwd, rev)
        Nothing -> pure ([STWriteRef rid e], [])
    STNewMTab tid sh (initNode :: RawNode mf j b) ->
      let tidOut = unsafeNameInScope (nameId tid) :: Name MTabR lOut
          initOut :: RawNode lOut j b
          initOut = case tryCloseNode initNode of
            Just cl -> sinkClosedNode cl
            Nothing -> unsafeCoerce initNode
       in case eqT @a @b of
            Just Refl -> do
              emitTBInit (STNewMTab tidOut sh initOut)
              emitTBInit (STNewMTab (barMTabOf barOff tidOut) sh (zeroNodeA @a sh))
              modify' $ \st ->
                st
                  { tbMTabInitDeps = IM.insert (nameId tid) (rawNodeDigest initNode) (tbMTabInitDeps st),
                    tbRefShapes = IM.insert (nameId tid) (SomeSIx sh) (tbRefShapes st)
                  }
              pure ([], [])
            Nothing -> do
              emitTBInit (STNewMTab tidOut sh initOut)
              pure ([], [])
    STWriteMTab tid sh ix (e :: RawExpr mf b) ->
      case eqT @a @b of
        Just Refl -> do
          let tidOut = unsafeNameInScope (nameId tid) :: Name MTabR lOut
              tidRev = unsafeNameInScope (nameId tid) :: Name MTabR mr
              barTidRev = barMTabOf barOff tidRev
              ixRev0 = substIx scR sub ix
              eRev = substExpr scR sub e
          (saveFwd, restoreRev, revIx) <- saveMTabElemTape hist tidOut sh ix ixRev0
          let fwd = saveFwd <> [STWriteMTab tid sh ix e]
          cotSnapId <- allocTBRef
          let cotSnapRev = sinkName cotSnapId
          bpStmts <- backpropSTExprM scR eRev (mkReadSTRef @a cotSnapRev)
          let rev =
                [ STNewRef cotSnapRev (mkReadMTabA @a barTidRev sh revIx),
                  STWriteMTab barTidRev sh revIx (mkLit (0 :: a))
                ]
                  <> restoreRev
                  <> bpStmts
          pure (fwd, rev)
        Nothing -> pure ([STWriteMTab tid sh ix e], [])
    STAtomicAddMTab tid sh ix (e :: RawExpr mf b) ->
      case eqT @a @b of
        Just Refl -> do
          let tidOut = unsafeNameInScope (nameId tid) :: Name MTabR lOut
              tidRev = unsafeNameInScope (nameId tid) :: Name MTabR mr
              barTidRev = barMTabOf barOff tidRev
              ixRev0 = substIx scR sub ix
              eRev = substExpr scR sub e
          (saveFwd, restoreRev, revIx) <- saveMTabElemTape hist tidOut sh ix ixRev0
          let fwd = saveFwd <> [STAtomicAddMTab tid sh ix e]
          cotSnapId <- allocTBRef
          let cotSnapRev = sinkName cotSnapId
          bpStmts <- backpropSTExprM scR eRev (mkReadSTRef @a cotSnapRev)
          let rev =
                [ STNewRef cotSnapRev (mkReadMTabA @a barTidRev sh revIx)
                ]
                  <> restoreRev
                  <> bpStmts
          pure (fwd, rev)
        Nothing -> pure ([STAtomicAddMTab tid sh ix e], [])
    STFor sh b@(Binder _) body ->
      withDistinctExt (binderExt b) $
        withFresh scR $ \bRev scR' ->
          case (dExtTrans (Ext :: ExtEvidence lOut mf) (binderExt b), dExtTrans (Ext :: ExtEvidence lOut mr) (binderExt bRev)) of
            (Ext, Ext) -> do
              let nExpr = mkShapeSize sh
                  revOrd = mkBinOp BSub (mkBinOp BSub nExpr (mkLit (1 :: Int64))) (mkOrd (RIxVar (nameOf bRev) sh))
                  revIx = RIxFromOrd sh revOrd
                  sub' = extendSubSubstIx b revIx (sinkSub sub)
                  hist' = extendHist (sinkHist hist) sh (RIxVar (nameOf b) sh) revIx
              (fBody, rBody) <- compileSTPair @a cfg (extendScope scF b) scR' sub' hist' body
              pure ([STFor sh b fBody], [STFor sh bRev rBody])
    STWhen cond body -> do
      (saveCondFwd, condRevExpr) <- saveBoolTape hist cond
      (fBody, rBody) <- compileSTPair @a cfg scF scR sub hist body
      pure
        ( saveCondFwd <> [STWhen cond fBody],
          [STWhen condRevExpr rBody]
        )
    STWhile cond body -> do
      let maxW = max 1 (adMaxWhileIters cfg)
      case someNatVal (fromIntegral maxW) of
        SomeNat pW -> do
          let wSh = SIxFin pW
          cntRefId <- allocTBRef
          emitTBInit (STNewRef cntRefId (mkLit (0 :: Int64)))
          (saveCntFwd, restoreCntRev) <- saveInt64Tape hist cntRefId
          withFresh scR $ \bRevK scR' ->
            case dExtTrans (Ext :: ExtEvidence lOut mr) (binderExt bRevK) of
              Ext -> do
                let cntF = sinkName cntRefId
                    cntR = sinkName cntRefId
                    curIter = mkReadSTRef @Int64 cntF
                    fwdIterIx = RIxFromOrd wSh curIter
                    revCnt = mkReadSTRef @Int64 cntR
                    revIterOrd = mkBinOp BSub (mkBinOp BSub revCnt (mkLit (1 :: Int64))) (mkOrd (RIxVar (nameOf bRevK) wSh))
                    inBoundsRev = mkCmp CLt (mkOrd (RIxVar (nameOf bRevK) wSh)) revCnt
                    revIterIx = RIxFromOrd wSh (mkSelect inBoundsRev revIterOrd (mkLit (0 :: Int64)))
                    hist' = extendHist (sinkHistR hist) wSh fwdIterIx revIterIx
                (fBody, rBody) <- compileSTPair @a cfg scF scR' (sinkSub sub) hist' body
                let guardCond = mkBinOp BAnd cond (mkCmp CLt curIter (mkLit (fromIntegral maxW :: Int64)))
                    fwd =
                      saveCntFwd
                        <> [ STWriteRef cntF (mkLit (0 :: Int64)),
                             STWhile
                               guardCond
                               ( fBody
                                   <> [STWriteRef cntF (mkBinOp BAdd curIter (mkLit (1 :: Int64)))]
                               )
                           ]
                    rev =
                      [ STFor wSh bRevK [STWhen inBoundsRev rBody]
                      ]
                        <> restoreCntRev
                pure (fwd, rev)
    STParFor sh b body ->
      case validateSTStmts True IS.empty body of
        Left _ -> compileSTPair @a cfg scF scR sub hist [STFor sh b body]
        Right () -> compileParForST @a cfg scF scR sub hist sh b body
    STReduce (mon :: MonoidSpec b) sh b@(Binder _) body rid ->
      if msFastKind mon == MonoidFastCustom
        then case mon of
          MonoidSpec {msEmpty = emptyE, msLhsBinder = bL, msRhsBinder = bR, msCombine = combE} ->
            withDistinctExt (binderExt b) $
              let scF' = extendScope scF b
                  subStep = extendSubSubstSc bR body (extendSubSubstSc bL (mkReadSTRef @b (sinkName rid)) emptyVoidSub)
                  stepE = substExpr scF' subStep combE
               in compileSTPair @a cfg scF scR sub hist [STWriteRef rid (sinkClosedExpr emptyE), STFor sh b [STWriteRef (sinkName rid) stepE]]
        else compileSTPair @a cfg scF scR sub hist [STWriteRef rid (mkReduce mon sh b body)]
    STContractUpdate {} ->
      error "Janus.Tensor.AD.Reverse: direct reverse-mode AD through STContractUpdate requires a custom AD boundary (callADPrim)"

saveRefTape ::
  forall lOut mf mr a.
  (DExt lOut mf, DExt lOut mr, TensorScalar a, Floating a, Show a) =>
  HistCtx mf mr ->
  Name RefR lOut ->
  TapeM lOut a ([STStmt mf], [STStmt mr])
saveRefTape HistEmpty rid = do
  snapId <- allocTBRef
  emitTBInit (STNewRef snapId (mkLit (0 :: a)))
  pure
    ( [STWriteRef (sinkName snapId) (mkReadSTRef @a (sinkName rid))],
      [STWriteRef (sinkName rid) (mkReadSTRef @a (sinkName snapId))]
    )
saveRefTape (HistLoop hSh fIx rIx) rid = do
  tapeId <- allocTBMTab
  emitTBInit (STNewMTab tapeId hSh (zeroNodeA @a hSh))
  pure
    ( [STWriteMTab (sinkName tapeId) hSh fIx (mkReadSTRef @a (sinkName rid))],
      [STWriteRef (sinkName rid) (mkReadMTabA @a (sinkName tapeId) hSh rIx)]
    )

saveInt64Tape ::
  forall lOut mf mr a.
  (DExt lOut mf, DExt lOut mr) =>
  HistCtx mf mr ->
  Name RefR lOut ->
  TapeM lOut a ([STStmt mf], [STStmt mr])
saveInt64Tape HistEmpty rid = do
  snapId <- allocTBRef
  emitTBInit (STNewRef snapId (mkLit (0 :: Int64)))
  pure
    ( [STWriteRef (sinkName snapId) (mkReadSTRef @Int64 (sinkName rid))],
      [STWriteRef (sinkName rid) (mkReadSTRef @Int64 (sinkName snapId))]
    )
saveInt64Tape (HistLoop hSh fIx rIx) rid = do
  tapeId <- allocTBMTab
  emitTBInit (STNewMTab tapeId hSh (sinkClosedNode (withFresh emptyScope $ \bZ _ -> mkFor hSh bZ (mkLit (0 :: Int64)))))
  pure
    ( [STWriteMTab (sinkName tapeId) hSh fIx (mkReadSTRef @Int64 (sinkName rid))],
      [STWriteRef (sinkName rid) (mkReadMTabA @Int64 (sinkName tapeId) hSh rIx)]
    )

saveBoolTape ::
  forall lOut mf mr a.
  (DExt lOut mf, DExt lOut mr) =>
  HistCtx mf mr ->
  RawExpr mf Bool ->
  TapeM lOut a ([STStmt mf], RawExpr mr Bool)
saveBoolTape HistEmpty cond = do
  snapId <- allocTBRef
  emitTBInit (STNewRef snapId (mkLit False))
  pure ([STWriteRef (sinkName snapId) cond], mkReadSTRef @Bool (sinkName snapId))
saveBoolTape (HistLoop hSh fIx rIx) cond = do
  tapeId <- allocTBMTab
  emitTBInit (STNewMTab tapeId hSh (sinkClosedNode (withFresh emptyScope $ \bZ _ -> mkFor hSh bZ (mkLit False))))
  pure
    ( [STWriteMTab (sinkName tapeId) hSh fIx cond],
      mkReadMTabA @Bool (sinkName tapeId) hSh rIx
    )

saveMTabElemTape ::
  forall lOut mf mr j a.
  (DExt lOut mf, DExt lOut mr, TensorScalar a, Floating a, Show a) =>
  HistCtx mf mr ->
  Name MTabR lOut ->
  SIx j ->
  RawIx mf j ->
  RawIx mr j ->
  TapeM lOut a ([STStmt mf], [STStmt mr], RawIx mr j)
saveMTabElemTape HistEmpty tid sh ix ixRev
  | ixHasNoSTReads ix = do
      snapValId <- allocTBRef
      emitTBInit (STNewRef snapValId (mkLit (0 :: a)))
      pure
        ( [STWriteRef (sinkName snapValId) (mkReadMTabA @a (sinkName tid) sh ix)],
          [STWriteMTab (sinkName tid) sh ixRev (mkReadSTRef @a (sinkName snapValId))],
          ixRev
        )
  | otherwise = do
      snapValId <- allocTBRef
      snapOrdId <- allocTBRef
      emitTBInit (STNewRef snapValId (mkLit (0 :: a)))
      emitTBInit (STNewRef snapOrdId (mkLit (0 :: Int64)))
      let revIx = RIxFromOrd sh (mkReadSTRef @Int64 (sinkName snapOrdId))
      pure
        ( [ STWriteRef (sinkName snapOrdId) (mkOrd ix),
            STWriteRef (sinkName snapValId) (mkReadMTabA @a (sinkName tid) sh ix)
          ],
          [ STWriteMTab (sinkName tid) sh revIx (mkReadSTRef @a (sinkName snapValId))
          ],
          revIx
        )
saveMTabElemTape (HistLoop hSh fIx rIx) tid sh ix ixRev
  | ixHasNoSTReads ix = do
      tapeValId <- allocTBMTab
      emitTBInit (STNewMTab tapeValId hSh (zeroNodeA @a hSh))
      let revVal = mkReadMTabA @a (sinkName tapeValId) hSh rIx
      pure
        ( [STWriteMTab (sinkName tapeValId) hSh fIx (mkReadMTabA @a (sinkName tid) sh ix)],
          [STWriteMTab (sinkName tid) sh ixRev revVal],
          ixRev
        )
  | otherwise = do
      tapeValId <- allocTBMTab
      tapeOrdId <- allocTBMTab
      emitTBInit (STNewMTab tapeValId hSh (zeroNodeA @a hSh))
      emitTBInit (STNewMTab tapeOrdId hSh (sinkClosedNode (withFresh emptyScope $ \bZ _ -> mkFor hSh bZ (mkLit (0 :: Int64)))))
      let revOrd = mkReadMTabA @Int64 (sinkName tapeOrdId) hSh rIx
          revIx = RIxFromOrd sh revOrd
          revVal = mkReadMTabA @a (sinkName tapeValId) hSh rIx
      pure
        ( [ STWriteMTab (sinkName tapeOrdId) hSh fIx (mkOrd ix),
            STWriteMTab (sinkName tapeValId) hSh fIx (mkReadMTabA @a (sinkName tid) sh ix)
          ],
          [ STWriteMTab (sinkName tid) sh revIx revVal
          ],
          revIx
        )

-- | True when an index expression reads no mutable 'TRef' or 'MTab' (and
-- contains no 'ERunSTScalar'), so its value in the reverse pass after loop-var
-- substitution is identical to the forward pass without taping its ordinal.
ixHasNoSTReads :: RawIx n k -> Bool
ixHasNoSTReads = goIx
  where
    goIx :: forall m j. RawIx m j -> Bool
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

    goE :: forall m b. RawExpr m b -> Bool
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

    goH :: forall m ts. HExprArgs m ts -> Bool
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

isEtaVar :: Name IxR m -> RawIx m k -> Bool
isEtaVar v = \case
  RIxVar v' _ -> nameId v' == nameId v
  RIxPair (RIxFst a) (RIxSnd b) -> isEtaVar v a && isEtaVar v b
  _ -> False

-- | Extract a fixed injective projection path locating loop variable @v@
-- inside @ix@. If every write to a given 'MTab' in an 'STParFor' shares the
-- exact same @Just path@, writes from distinct iterations @v1 /= v2@ are
-- guaranteed disjoint (zero atomics needed).
extractVarPos :: Name IxR m -> RawIx m k -> Maybe [VarPosStep]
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
  forall a lOut mf mf' mr i.
  (Distinct mf, Distinct mr, DExt lOut mf, DExt lOut mr, TensorScalar a, Floating a, Ord a, Show a) =>
  ADConfig ->
  Scope mf ->
  Scope mr ->
  Sub mf mr ->
  HistCtx mf mr ->
  SIx i ->
  NameBinder IxR mf mf' ->
  [STStmt mf'] ->
  TapeM lOut a ([STStmt mf], [STStmt mr])
compileParForST cfg scF scR sub hist sh b@(Binder _) body =
  withDistinctExt (binderExt b) $
    withFresh scR $ \(bRev :: NameBinder IxR mr mr') scR' ->
      case (dExtTrans (Ext :: ExtEvidence lOut mf) (binderExt b), dExtTrans (Ext :: ExtEvidence lOut mr) (binderExt bRev)) of
        (Ext, Ext) -> do
          barOff <- gets tbBarOffset
          let revVarIx = RIxVar (nameOf bRev) sh
              sub' = extendSubSubstIx b revVarIx (sinkSub sub)
              hist' = extendHist (sinkHist hist) sh (RIxVar (nameOf b) sh) revVarIx
          initsBefore <- gets tbInitStmts
          modify' (\st -> st {tbInitStmts = []})
          (fBody0, rBody1) <- compileSTPair @a cfg (extendScope scF b) scR' sub' hist' body
          newInits <- gets tbInitStmts
          modify' (\st -> st {tbInitStmts = initsBefore})
          -- Separate outer MTab tape allocations from local TRef inits created for `body`.
          let isRefInit = \case
                STNewRef {} -> True
                _ -> False
              (refInitsRaw, mtabInits) = partition isRefInit newInits
              dedupRefInits _ [] = []
              dedupRefInits seen (s@(STNewRef rid _) : rest)
                | IS.member (nameId rid) seen = dedupRefInits seen rest
                | otherwise = s : dedupRefInits (IS.insert (nameId rid) seen) rest
              dedupRefInits seen (s : rest) = s : dedupRefInits seen rest
              refInits = dedupRefInits IS.empty refInitsRaw
              refInitIds = IS.fromList [nameId rid | STNewRef rid _ <- refInits]
              -- A ref init `rid` is a local adjoint ref iff `rid >= barOff` and
              -- `rid - barOff` is also a local ref init created inside this parFor.
              isLocalBarRef rid = rid >= barOff && IS.member (rid - barOff) refInitIds
          mapM_ emitTBInit mtabInits
          let rBodyReadRefs = stStmtsReadRefs rBody1
          -- Privatize local TRef inits into fInit / fEnd / rInit.
          (fInit, fEnd, rInitLocal) <-
            case hist' of
              HistEmpty -> error "compileParForST: extendHist returned HistEmpty"
              HistLoop hSh fIx' rIx' -> do
                let goRef :: ([STStmt mf'], [STStmt mf'], [STStmt mr']) -> STStmt lOut -> TapeM lOut a ([STStmt mf'], [STStmt mf'], [STStmt mr'])
                    goRef (fiAcc, feAcc, riAcc) = \case
                      STNewRef rid (initE :: RawExpr lOut b)
                        | isLocalBarRef (nameId rid) ->
                            pure (fiAcc, feAcc, riAcc <> [STNewRef (sinkName rid) (sinkExpr initE)])
                        | otherwise -> do
                            let ridF = sinkName rid
                                ridR = sinkName rid
                                fInit1 = [STNewRef ridF (sinkExpr initE)]
                            if IS.member (nameId rid) rBodyReadRefs
                              then do
                                endTapeId <- allocTBMTab
                                emitTBInit (STNewMTab endTapeId hSh (sinkClosedNode (withFresh emptyScope $ \bZ _ -> mkFor hSh bZ (zeroExprA @b))))
                                let fEnd1 = [STWriteMTab (sinkName endTapeId) hSh fIx' (mkReadSTRef @b ridF)]
                                    rInit1 = [STNewRef ridR (mkReadMTab (sinkName endTapeId) hSh rIx' :: RawExpr mr' b)]
                                pure (fiAcc <> fInit1, feAcc <> fEnd1, riAcc <> rInit1)
                              else pure (fiAcc <> fInit1, feAcc, riAcc <> [STNewRef ridR (sinkExpr initE)])
                      _ -> pure (fiAcc, feAcc, riAcc)
                foldM goRef ([], [], []) refInits
          let fwdStmt = STParFor sh b (fInit <> fBody0 <> fEnd)
              -- Local refs in rBody1: those initialized in rInitLocal plus any STNewRef inside rBody1.
              rLocalRefs = IS.union (IS.fromList [nameId rid | STNewRef rid _ <- rInitLocal]) (stStmtsDeclRefs rBody1)
              (outerRefIds, allOuterRefsFloat) = collectOuterRefWritesA @a rLocalRefs rBody1
          -- Plan parallelization of outer MTab adjoints in rBody1.
          case (allOuterRefsFloat, planRevParForMTabs barOff (nameOf bRev) rBody1) of
            (True, Just atomicTids) -> do
              -- Privatize each outer TRef adjoint write via local accumulator + scratch MTab + STReduce.
              let goOuterRef ::
                    ([STStmt mr'], [STStmt mr'], [STStmt mr], [(Name RefR mr', Name RefR mr')]) ->
                    Int ->
                    TapeM lOut a ([STStmt mr'], [STStmt mr'], [STStmt mr], [(Name RefR mr', Name RefR mr')])
                  goOuterRef (rInitAcc, rEndAcc, postAcc, refSubPairs) outerBarRidInt = do
                    let outerBarRid :: Name RefR lOut
                        outerBarRid = unsafeNameInScope outerBarRidInt
                    locAccId <- allocTBRef
                    tmpTabId <- allocTBMTab
                    redResId <- allocTBRef
                    emitTBInit (STNewMTab tmpTabId sh (zeroNodeA @a sh))
                    emitTBInit (STNewRef redResId (mkLit (0 :: a)))
                    let rInit1 = [STNewRef (sinkName locAccId) (mkLit (0 :: a))]
                        rEnd1 = [STWriteMTab (sinkName tmpTabId) sh revVarIx (mkReadSTRef @a (sinkName locAccId))]
                        redStmt = withFresh scR $ \bRed _ ->
                          case dExtTrans (Ext :: ExtEvidence lOut mr) (binderExt bRed) of
                            Ext ->
                              STReduce (addMonoidSpec @a) sh bRed (mkReadMTabA @a (sinkName tmpTabId) sh (RIxVar (nameOf bRed) sh)) (sinkName redResId)
                        post1 =
                          [ redStmt,
                            STWriteRef (sinkName outerBarRid) (addRawExpr (mkReadSTRef @a (sinkName outerBarRid)) (mkReadSTRef @a (sinkName redResId)))
                          ]
                    pure (rInitAcc <> rInit1, rEndAcc <> rEnd1, postAcc <> post1, (sinkName outerBarRid, sinkName locAccId) : refSubPairs)
              (rInitOuter, rEndOuter, postRedStmts, refSubPairs) <-
                foldM goOuterRef ([], [], [], []) (IS.toList outerRefIds)
              let rBodySub =
                    if null refSubPairs
                      then rBody1
                      else
                        let refSub = foldl' (\s (o, nw) -> addRenameRef o nw s) idSub refSubPairs
                         in substSTStmts scR' refSub rBody1
                  rBodyAtom =
                    if IS.null atomicTids
                      then rBodySub
                      else rewriteAtomicMTabsInSTStmts atomicTids rBodySub
                  revStmts =
                    [STParFor sh bRev (rInitLocal <> rInitOuter <> rBodyAtom <> rEndOuter)]
                      <> postRedStmts
              pure ([fwdStmt], revStmts)
            _ ->
              -- Defensive fallback: keep forward STParFor parallel, serialize reverse STFor.
              pure ([fwdStmt], [STFor sh bRev (rInitLocal <> rBody1)])

stStmtsDeclRefs :: [STStmt m] -> IS.IntSet
stStmtsDeclRefs = foldl' go IS.empty
  where
    go :: IS.IntSet -> STStmt k -> IS.IntSet
    go acc = \case
      STNewRef rid _ -> IS.insert (nameId rid) acc
      STFor _ _ b -> IS.union acc (stStmtsDeclRefs b)
      STWhile _ b -> IS.union acc (stStmtsDeclRefs b)
      STWhen _ b -> IS.union acc (stStmtsDeclRefs b)
      STParFor _ _ b -> IS.union acc (stStmtsDeclRefs b)
      _ -> acc

stStmtsReadRefs :: [STStmt m] -> IS.IntSet
stStmtsReadRefs = foldl' goS IS.empty
  where
    goS :: IS.IntSet -> STStmt k -> IS.IntSet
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
    goSl :: forall k b. STMTabSlice k b -> IS.IntSet
    goSl s = IS.unions (map goE [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s])
    goIx :: forall k j. RawIx k j -> IS.IntSet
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
    goE :: forall k b. RawExpr k b -> IS.IntSet
    goE = \case
      EReadSTRef _ rid -> IS.singleton (nameId rid)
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
      ERunSTScalar _ (STProgram stms (RawExprS r)) -> IS.union (stStmtsReadRefs stms) (goE r)
      EGuardedAffine _ _ ix _ b -> IS.union (goIx ix) (goE b)
      _ -> IS.empty
    goH :: forall k ts. HExprArgs k ts -> IS.IntSet
    goH HANil = IS.empty
    goH (HACons e r) = IS.union (goE e) (goH r)

collectOuterRefWritesA ::
  forall a m.
  (TensorScalar a) =>
  IS.IntSet ->
  [STStmt m] ->
  (IS.IntSet, Bool)
collectOuterRefWritesA localRefs = foldl' go (IS.empty, True)
  where
    go :: (IS.IntSet, Bool) -> STStmt k -> (IS.IntSet, Bool)
    go (acc, ok) = \case
      STWriteRef rid (_ :: RawExpr k b)
        | IS.member (nameId rid) localRefs -> (acc, ok)
        | Just Refl <- eqT @a @b -> (IS.insert (nameId rid) acc, ok)
        | otherwise -> (IS.insert (nameId rid) acc, False)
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
        | IS.member (nameId rid) localRefs -> (acc, ok)
        | otherwise -> (IS.insert (nameId rid) acc, False)
      _ -> (acc, ok)

data MTabWriteKind
  = MWZero !(Maybe [VarPosStep])
  | MWAdd !(Maybe [VarPosStep])
  | MWOther !(Maybe [VarPosStep])

matchMTabAddUpdate :: Name MTabR m -> RawIx m i -> RawExpr m b -> Maybe (RawExpr m b)
matchMTabAddUpdate tid ix = \case
  EBinOp _ BAdd (EReadMTab _ t' _ ix') delta
    | nameId t' == nameId tid && rawIxDigest ix' == rawIxDigest ix -> Just delta
  EBinOp _ BAdd delta (EReadMTab _ t' _ ix')
    | nameId t' == nameId tid && rawIxDigest ix' == rawIxDigest ix -> Just delta
  _ -> Nothing

-- | Analyze all adjoint 'MTab' writes (@nameId tid >= barOff@) in a reverse 'STParFor'
-- body and determine which 'MTab's require 'STAtomicAddMTab' vs zero-atomic
-- direct 'STWriteMTab'. Returns 'Nothing' if any 'MTab' has an unsafe mix of
-- non-disjoint zeroing and accumulation.
planRevParForMTabs :: Int -> Name IxR m -> [STStmt m] -> Maybe IS.IntSet
planRevParForMTabs barOff revLoopVar stms =
  let wMap = collect (nameId revLoopVar) IM.empty stms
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
    collect :: forall k. Int -> IM.IntMap [MTabWriteKind] -> [STStmt k] -> IM.IntMap [MTabWriteKind]
    collect rvId = foldl' (goS rvId)
    addW tid k mp = IM.insertWith (<>) tid [k] mp
    goS :: forall k. Int -> IM.IntMap [MTabWriteKind] -> STStmt k -> IM.IntMap [MTabWriteKind]
    goS rvId mp = \case
      STWriteMTab tid _ ix rhs
        | nameId tid >= barOff ->
            let p = extractVarPos (unsafeNameInScope rvId) ix
                wk
                  | Just _ <- matchMTabAddUpdate tid ix rhs = MWAdd p
                  | isZeroRawExpr rhs = MWZero p
                  | otherwise = MWOther p
             in addW (nameId tid) wk mp
        | otherwise -> mp
      STAtomicAddMTab tid _ ix _
        | nameId tid >= barOff -> addW (nameId tid) (MWAdd (extractVarPos (unsafeNameInScope rvId) ix)) mp
        | otherwise -> mp
      STFor _ _ b -> collect rvId mp b
      STWhile _ b -> collect rvId mp b
      STWhen _ b -> collect rvId mp b
      STParFor _ _ b -> collect rvId mp b
      _ -> mp

rewriteAtomicMTabsInSTStmts :: IS.IntSet -> [STStmt m] -> [STStmt m]
rewriteAtomicMTabsInSTStmts atomicTids = map goST
  where
    goST :: forall k. STStmt k -> STStmt k
    goST = \case
      s@(STWriteMTab tid sh ix rhs)
        | IS.member (nameId tid) atomicTids,
          Just delta <- matchMTabAddUpdate tid ix rhs ->
            STAtomicAddMTab tid sh ix delta
        | otherwise -> s
      STFor s b body -> STFor s b (map goST body)
      STWhile c body -> STWhile c (map goST body)
      STWhen c body -> STWhen c (map goST body)
      STParFor s b body -> STParFor s b (map goST body)
      other -> other

-- | Emit linear-time DAG reverse-mode 'STStmt's backpropagating @cot0@ through
-- a scalar expression inside 'TensorST', preserving both Merkle-DAG sharing
-- (e.g. nested @logAddExp@ / @select@ / @ifT@ chains in CTC DP) and 'ELet'
-- bindings via local adjoint 'TRef's, updating @barTRef@, @barMTab@, and
-- @barExtMTab@ accumulators in place!
backpropSTExprM ::
  forall lOut m a.
  (Distinct m, DExt lOut m, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope m ->
  RawExpr m a ->
  RawExpr m a ->
  TapeM lOut a [STStmt m]
backpropSTExprM sc = backpropSTExprMDAG sc Map.empty [] IM.empty

data STLetVal (m :: S) where
  STLetVal :: (TensorScalar b) => !(Name ScR m) -> !(RawExpr m b) -> STLetVal m

sinkSTLetVal :: (DExt m m') => STLetVal m -> STLetVal m'
sinkSTLetVal (STLetVal v e) = STLetVal (sinkName v) (sinkExpr e)

letValsToSub :: [STLetVal m] -> Sub m m
letValsToSub = foldl' (\s (STLetVal v e) -> addSubstSc v e s) idSub

backpropSTExprMDAG ::
  forall lOut m a.
  (Distinct m, DExt lOut m, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope m ->
  Map.Map Digest (Name RefR lOut) -> -- enclosing scope shared node digest -> barRef
  [STLetVal m] -> -- ELet vid -> primal TRef read expr (any scalar type, for derivatives)
  IM.IntMap (Name RefR lOut) -> -- ELet nameId -> barRef
  RawExpr m a ->
  RawExpr m a ->
  TapeM lOut a [STStmt m]
backpropSTExprMDAG sc outerBars letVals letBars expr0 cot0
  | isZeroRawExpr cot0 = pure []
  | Just barId <- Map.lookup (rawExprDigest expr0) outerBars =
      let barM = sinkName barId
       in pure [STWriteRef barM (addRawExpr (mkReadSTRef @a barM) cot0)]
  | otherwise = do
      barOff <- gets tbBarOffset
      extMap <- gets tbExtBarIds
      let subPrimal :: forall c. (TensorScalar c) => RawExpr m c -> RawExpr m c
          subPrimal e
            | null letVals = e
            | otherwise = substExpr sc (letValsToSub letVals) e
          isAtomicLeaf :: RawExpr m a -> Bool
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
          collectOuter :: RawExpr m a -> Set.Set Digest -> Set.Set Digest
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
            forall k c.
            (TensorScalar c) =>
            RawExpr k c ->
            (Set.Set Digest, [RawExpr m a], Map.Map Digest Int, Set.Set Digest) ->
            (Set.Set Digest, [RawExpr m a], Map.Map Digest Int, Set.Set Digest)
          visitInnerRefs e st@(vis, po, cnts, innerVis) =
            let d = rawExprDigest e
             in if Set.member d innerVis || Map.member d outerBars
                  then st
                  else case eqT @c @a of
                    Just Refl
                      | Set.member d outerSet ->
                          let (vis', po', cnts') = visitOuter (unsafeCoerce e :: RawExpr m a) (vis, po, cnts)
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
            RawExpr m a ->
            (Set.Set Digest, [RawExpr m a], Map.Map Digest Int) ->
            (Set.Set Digest, [RawExpr m a], Map.Map Digest Int)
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
                          ELet _ _ r b ->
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
              bid <- allocTBRef
              pure (rawExprDigest e, bid, e)
          )
          sharedNodes
      let localBars = Map.fromList [(d, bid) | (d, bid, _) <- sharedPairs]
          allBars = Map.union localBars outerBars
          initStms = [STNewRef (sinkName bid) (zeroRawExpr :: RawExpr m a) | (_, bid, _) <- sharedPairs]
          -- Accumulate cotangent into a child expression: if it's in allBars,
          -- just add to its barRef; otherwise differentiate inline immediately!
          pushCot :: RawExpr m a -> RawExpr m a -> TapeM lOut a [STStmt m]
          pushCot e c
            | isZeroRawExpr c = pure []
            | Just bid <- Map.lookup (rawExprDigest e) allBars =
                let bidM = sinkName bid
                 in pure [STWriteRef bidM (addRawExpr (mkReadSTRef @a bidM) c)]
            | otherwise = diffNode e c
          diffNode :: RawExpr m a -> RawExpr m a -> TapeM lOut a [STStmt m]
          diffNode expr c
            | isZeroRawExpr c = pure []
            | otherwise = case expr of
                ELit {} -> pure []
                EScalarVar _ vid _ ->
                  case IM.lookup (nameId vid) letBars of
                    Just bid ->
                      let bidM = sinkName bid
                       in pure [STWriteRef bidM (addRawExpr (mkReadSTRef @a bidM) c)]
                    Nothing -> pure []
                EOrd {} -> pure []
                EShapeSize {} -> pure []
                EUnOp _ op x ->
                  let xP = subPrimal x
                      fp = unExpr (unOpDeriv1 op (openRawExpr xP)) sc
                   in pushCot x (mulRawExpr c fp)
                EBinOp _ op x y -> case op of
                  BAdd -> (<>) <$> pushCot x c <*> pushCot y c
                  BSub -> (<>) <$> pushCot x c <*> pushCot y (subRawExpr zeroRawExpr c)
                  BMul -> (<>) <$> pushCot x (mulRawExpr c (subPrimal y)) <*> pushCot y (mulRawExpr c (subPrimal x))
                  _ ->
                    let xP = subPrimal x
                        yP = subPrimal y
                        (fxE, fyE) = binOpDeriv1 op (openRawExpr xP) (openRawExpr yP)
                     in (<>) <$> pushCot x (mulRawExpr c (unExpr fxE sc)) <*> pushCot y (mulRawExpr c (unExpr fyE sc))
                ECmp {} -> pure []
                ESelect _ cond t f ->
                  let condP = subPrimal cond
                   in (<>) <$> pushCot t (mkSelect condP c zeroRawExpr) <*> pushCot f (mkSelect condP zeroRawExpr c)
                EIf _ cond t f -> do
                  let condP = subPrimal cond
                  tStms <- backpropSTExprMDAG sc allBars letVals letBars t c
                  fStms <- backpropSTExprMDAG sc allBars letVals letBars f c
                  pure $
                    [STWhen condP tStms | not (null tStms)]
                      <> [STWhen (mkUnOp UNot condP) fStms | not (null fStms)]
                ELet _ b@(Binder vid) (rhs :: RawExpr m b) body ->
                  withDistinctExt (binderExt b) $
                    case dExtTrans (Ext :: ExtEvidence lOut m) (binderExt b) of
                      Ext -> do
                        valId <- allocTBRef
                        let rhsP = subPrimal rhs
                            valIdM = sinkName valId
                            sc' = extendScope sc b
                            letVals' = map sinkSTLetVal letVals <> [STLetVal vid (mkReadSTRef @b (sinkName valIdM))]
                        case eqT @a @b of
                          Just Refl -> do
                            bid <- allocTBRef
                            let bidM = sinkName bid
                                letBars' = IM.insert (nameId vid) bid letBars
                            bodyStms <- backpropSTExprMDAG sc' allBars letVals' letBars' body (sinkExpr c)
                            -- Eliminate scalar binder `vid` from bodyStms (already replaced in derivatives via letVals')
                            let bodyStmsM = substSTStmts sc (extendSubSubstSc b (mkReadSTRef @a valIdM) (idSub @m)) bodyStms
                            rhsStms <- backpropSTExprMDAG sc allBars letVals letBars rhs (mkReadSTRef @a bidM)
                            pure ([STNewRef valIdM rhsP, STNewRef bidM (zeroRawExpr :: RawExpr m a)] <> bodyStmsM <> rhsStms)
                          Nothing -> do
                            bodyStms <- backpropSTExprMDAG sc' allBars letVals' letBars body (sinkExpr c)
                            let bodyStmsM = substSTStmts sc (extendSubSubstSc b (mkReadSTRef @b valIdM) (idSub @m)) bodyStms
                            pure (STNewRef valIdM rhsP : bodyStmsM)
                ECast {} -> pure []
                EReadSTRef _ rid ->
                  let barR = barRefOf barOff rid
                   in pure [STWriteRef barR (addRawExpr (mkReadSTRef @a barR) c)]
                EReadMTab _ tid sh ix ->
                  let barT = barMTabOf barOff tid
                      prev = mkReadMTabA @a barT sh ix
                   in pure [STWriteMTab barT sh ix (addRawExpr prev c)]
                EIndex _ extNode ix ->
                  case Map.lookup (rawNodeDigest extNode) extMap of
                    Just extBarId ->
                      let sh = rawNodeShape extNode
                          extBarM = sinkName extBarId
                          prev = mkReadMTabA @a extBarM sh ix
                       in pure [STWriteMTab extBarM sh ix (addRawExpr prev c)]
                    Nothing -> pure []
                EReduce _ mon rSh rB@(Binder rVar) rBody ->
                  withDistinctExt (binderExt rB) $
                    case dExtTrans (Ext :: ExtEvidence lOut m) (binderExt rB) of
                      Ext -> do
                        let exprP = subPrimal expr
                            scR' = extendScope sc rB
                            letValsR = map sinkSTLetVal letVals
                            rBodyP = if null letValsR then rBody else substExpr scR' (letValsToSub letValsR) rBody
                            fFn = openIxLambda rB rBodyP
                            w = unExpr (vjpReduceWeightIR mon rSh fFn (openRawExpr exprP) (ixExprFromVar rVar rSh)) scR'
                        inner <- backpropSTExprMDAG scR' allBars letValsR letBars rBody (mulRawExpr (sinkExpr c) w)
                        pure [STFor rSh rB inner | not (null inner)]
                EAnnotate _ _ x -> pushCot x c
                _ -> pure []
      -- Reverse sweep in topological order: root first, then each shared node
      -- in reverse post-order (consumers strictly before producers)!
      rootStms <- diffNode expr0 cot0
      sharedStms <-
        concat
          <$> mapM
            (\(_, bid, e) -> diffNode e (mkReadSTRef @a (sinkName bid)))
            sharedPairs
      pure (initStms <> rootStms <> sharedStms)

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
  let used0 = adCollectInputNames x <> adCollectInputNames dy
      (symX, namedX) = adMkSymbolicT "__ad_rev" used0 x
      inNms = map fst namedX
      (symDy, namedDy) = adMkSymbolicT "__ad_cot" (inNms <> used0) dy
      dyBoxes = adToNodes symDy
      replMap = Map.fromList (namedX <> namedDy)
      ySym = f symX
      yBoxes = adToNodes ySym
      rootCotPairs = zipWithChecked "vjp: output and cotangent structures differ" yBoxes dyBoxes
      (pOutBoxes0, grads0) = vjpMultiNodeHeteroWith cfg rootCotPairs
      pOutBoxes = map (\(SomeRawNodeAny sh pN) -> SomeTNodeAny sh (substInputTNodeHetero replMap pN)) pOutBoxes0
      pOut = adRebuildFromTNodes "vjp(primal)" pOutBoxes ySym
      barX0 = adExtractGrads grads0 inNms x
      barX = adSubstInputsT replMap barX0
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

-- | Scoped single-input replacement for substituting an open 'RawNode n' into a
-- 'RawNode n' (used by dynamic-axis 'jacobianRev' / 'jacobianRevF' without
-- leaking HOAS loop variables out of their Foil scope).
substOneInputScoped ::
  forall n j a k b.
  (TensorScalar a, TensorScalar b) =>
  Text.Text ->
  SIx j ->
  RawNode n j a ->
  RawNode n k b ->
  RawNode n k b
substOneInputScoped targetNm targetSh = goN
  where
    goN :: forall m k0 b0. (TensorScalar b0) => RawNode m j a -> RawNode m k0 b0 -> RawNode m k0 b0
    goN repl node = case node of
      NInput _ nm sh
        | nm == targetNm,
          Just Refl <- eqT @a @b0,
          Just Refl <- eqSIx targetSh sh ->
            repl
        | otherwise -> node
      NFor _ sh b@(Binder _) body -> mkFor sh b (goE (sinkNode repl) body)
      NReindex _ m inner -> mkReindex m (goN repl inner)
      NScatter _ mon si sj b@(Binder _) dstIx valE ->
        let repl' = sinkNode repl
         in mkScatter mon si sj b (goIx repl' dstIx) (goE repl' valE)
      NRunAccum _ mon sh (AccumProgram stms) ->
        mkRunAccum mon sh (AccumProgram (map (goAcc repl) stms))
      NRunST _ sh (STProgram stms res) ->
        mkRunST sh (STProgram (map (goST (sinkNode repl)) stms) res)
      NRunSTOut _ (STMultiCall _ stms outs) idx ->
        mkRunSTOut (mkSTMultiCall (map (goST (sinkNode repl)) stms) outs) idx
      NScan _ sh initE xs bC@(Binder _) bX@(Binder _) stepE ->
        withDExt2 bC bX $
          mkScan sh (goE repl initE) (goN repl xs) bC bX (goE (sinkNode repl) stepE)
      NAssocScan _ mon sh xs -> mkAssocScan mon sh (goN repl xs)
      NContract _ sr spec ->
        mkContract sr (spec {csOperands = [ContractOperand (goN repl opN) ls | ContractOperand opN ls <- csOperands spec]})
      NKernelPrim _ call idx ->
        mkKernelPrimOut (mkKernelCall (kcSpec call) (goHNodes repl (kcArgs call))) idx
      NIterate _ steps ctxs stSh diagSh initN stepBody ->
        mkIterate steps (goHNodes repl ctxs) stSh diagSh (goN repl initN) stepBody
      NAnnotate _ attrs inner -> mkAnnotateNode attrs (goN repl inner)

    goHNodes :: forall m specs. RawNode m j a -> HNodeArgs m specs -> HNodeArgs m specs
    goHNodes _ HNNil = HNNil
    goHNodes repl (HNCons n rest) = HNCons (goN repl n) (goHNodes repl rest)

    goHExprs :: forall m ts. RawNode m j a -> HExprArgs m ts -> HExprArgs m ts
    goHExprs _ HANil = HANil
    goHExprs repl (HACons e rest) = HACons (goE repl e) (goHExprs repl rest)

    goIx :: forall m k0. RawNode m j a -> RawIx m k0 -> RawIx m k0
    goIx repl = \case
      RIxPair x y -> RIxPair (goIx repl x) (goIx repl y)
      RIxFst p -> RIxFst (goIx repl p)
      RIxSnd p -> RIxSnd (goIx repl p)
      RIxInL s x -> RIxInL s (goIx repl x)
      RIxInR s x -> RIxInR s (goIx repl x)
      RIxTag p x -> RIxTag p (goIx repl x)
      RIxUntag x -> RIxUntag (goIx repl x)
      RIxApplyIso iso x -> RIxApplyIso iso (goIx repl x)
      RIxApplyPrism pr x -> RIxApplyPrism pr (goIx repl x)
      RIxFromOrd s e -> RIxFromOrd s (goE repl e)
      other -> other

    goE :: forall m c. (TensorScalar c) => RawNode m j a -> RawExpr m c -> RawExpr m c
    goE repl = \case
      EOrd _ ix -> mkOrd (goIx repl ix)
      EUnOp _ op x -> mkUnOp op (goE repl x)
      ERealPart _ x -> mkRealPart (goE repl x)
      EImagPart _ x -> mkImagPart (goE repl x)
      EMkComplex _ re im -> mkMkComplex (goE repl re) (goE repl im)
      EBinOp _ op x y -> mkBinOp op (goE repl x) (goE repl y)
      ECmp _ op x y -> mkCmp op (goE repl x) (goE repl y)
      ESelect _ c t f -> mkSelect (goE repl c) (goE repl t) (goE repl f)
      EIf _ c t f -> mkIf (goE repl c) (goE repl t) (goE repl f)
      ELet _ b@(Binder _) rhs body -> mkLet b (goE repl rhs) (goE (sinkNode repl) body)
      ECast _ x -> mkCast (goE repl x)
      EIndex _ n ix -> mkIndex (goN repl n) (goIx repl ix)
      EReduce _ mon s b@(Binder _) body -> mkReduce mon s b (goE (sinkNode repl) body)
      EScalarPrim _ sp args -> mkScalarPrim sp (goHExprs repl args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (goE repl x)
      EReadMTab _ t s ix -> mkReadMTab t s (goIx repl ix)
      ERunSTScalar _ (STProgram stms (RawExprS r)) ->
        let repl' = sinkNode repl
         in mkRunSTScalar (STProgram (map (goST repl') stms) (RawExprS (goE repl' r)))
      EGuardedAffine _ aff ix dv@(Binder _) body ->
        mkGuardedAffine aff (goIx repl ix) dv (goE (sinkNode repl) body)
      other -> other

    goAcc :: forall m k0 c. (TensorScalar c) => RawNode m j a -> AccumStmt m k0 c -> AccumStmt m k0 c
    goAcc repl = \case
      AccumWrite ix e -> AccumWrite (goIx repl ix) (goE repl e)
      AccumParFor s b@(Binder _) body -> AccumParFor s b (map (goAcc (sinkNode repl)) body)
      AccumWhen c body -> AccumWhen (goE repl c) (map (goAcc repl) body)

    goSlice :: forall m c. RawNode m j a -> STMTabSlice m c -> STMTabSlice m c
    goSlice repl s =
      STMTabSlice
        (smsTabId s)
        (goE repl (smsRowOff s))
        (goE repl (smsColOff s))
        (goE repl (smsRows s))
        (goE repl (smsCols s))
        (goE repl (smsRowStride s))
        (smsOp s)

    goST :: forall m. RawNode m j a -> STStmt m -> STStmt m
    goST repl = \case
      STNewRef r e -> STNewRef r (goE repl e)
      STWriteRef r e -> STWriteRef r (goE repl e)
      STNewMTab t s n -> STNewMTab t s (goN repl n)
      STWriteMTab t s ix e -> STWriteMTab t s (goIx repl ix) (goE repl e)
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s (goIx repl ix) (goE repl e)
      STFor s b@(Binder _) body -> STFor s b (map (goST (sinkNode repl)) body)
      STWhile c body -> STWhile (goE repl c) (map (goST repl) body)
      STWhen c body -> STWhen (goE repl c) (map (goST repl) body)
      STParFor s b@(Binder _) body -> STParFor s b (map (goST (sinkNode repl)) body)
      STReduce mon s b@(Binder _) body rid -> STReduce mon s b (goE (sinkNode repl) body) rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode (goSlice repl sA) (goSlice repl sB) (goSlice repl sC) tri

-- | Full reverse-mode Jacobian @J[j, i] = d(f(x)[j]) / d(x[i])@ computed by
-- sweeping unit cotangents over output index @j@.
jacobianRev ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  Tab (IxProd j i) (Expr a)
jacobianRev f x =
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
   in case sixStaticSize (six @j) of
        Just m ->
          let oneHot r =
                withFresh emptyScope $ \b _ ->
                  mkFor (six @j) b (mkSelect (mkCmp CEq (mkOrd (RIxVar (nameOf b) (six @j))) (mkLit (fromIntegral r :: Int64))) (mkLit 1) (mkLit 0))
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
            mkExprOpen $ \sc ->
              let jIxR = evalIxExpr sc jIx
                  iIxR = evalIxExpr sc iIx
                  cotBasis = withFresh sc $ \bk _ ->
                    mkFor (six @j) bk (mkSelect (mkCmp CEq (mkOrd (RIxVar (nameOf bk) (six @j))) (mkOrd (sinkIx jIxR))) (mkLit (1 :: a)) (mkLit (0 :: a)))
                  gAtJ = substOneInputScoped nmC (six @j) cotBasis (sinkClosedNode gSym)
               in mkIndex gAtJ iIxR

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
          nmC = freshADInputName "__ad_jrvf_c" used1
          cotSym = buildNode (materialize (inputTab @j @b nmC))
          (_, gradsSym) = vjpNodeHeteroWith defaultADConfig yNode cotSym
       in case sixStaticSize shJ of
            Just m ->
              let oneHot r =
                    withFresh emptyScope $ \b _ ->
                      mkFor shJ b (mkSelect (mkCmp CEq (mkOrd (RIxVar (nameOf b) shJ)) (mkLit (fromIntegral r :: Int64))) (mkLit 1) (mkLit 0)) :: RawNode VoidS j b
                  blocks = evalState (ftraverse (buildStaticBlock @j @b nmC m oneHot replMap gradsSym) x) inNms
               in JacRowTab blocks
            Nothing ->
              let blocks = evalState (ftraverse (buildDynBlock @j @b nmC replMap gradsSym) x) inNms
               in JacRowTab blocks
    buildRow _ inNms replMap (ADExpr (yExpr :: Expr b)) =
      let yNode = buildNode (materialize (forIx @IxUnit (const yExpr)))
          oneCot = withFresh emptyScope $ \b _ -> mkFor SIxUnit b (mkLit (1 :: b))
          (_, grads0) = vjpNodeHeteroWith defaultADConfig yNode oneCot
          gRaw = adExtractGrads grads0 inNms x
          gClosed = adSubstInputs replMap gRaw
       in JacRowExpr gClosed

    buildStaticBlock ::
      forall j b a.
      (IxSet j, TensorScalar b, Floating b, Show b) =>
      Text.Text ->
      Int ->
      (Int -> RawNode VoidS j b) ->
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
              Just (SomeRawNodeAny sh' (gN :: RawNode VoidS i' sb))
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
      Text.Text ->
      Map.Map Text.Text SomeRawNodeAny ->
      Map.Map Text.Text SomeRawNodeAny ->
      ADVal a ->
      State [Text.Text] (JacBlock j b a)
    buildDynBlock nmC replMap gradsSym leaf = do
      nms <- get
      let (nmI, rest) = case nms of
            (h : tl) -> (h, tl)
            [] -> error "jacobianRevF: internal input name underflow"
      put rest
      case leaf of
        ADTab (_ :: Tab i (Expr s)) ->
          let blk = case Map.lookup nmI gradsSym of
                Just (SomeRawNodeAny sh' (gN :: RawNode VoidS i' sb))
                  | Just Refl <- eqT @b @sb,
                    Just Refl <- eqSIx (six @i) sh' ->
                      let gClosed = substInputNodeHetero replMap gN
                       in forIx @(IxProd j i) $ \(IxPair jIx iIx) ->
                            mkExprOpen $ \sc ->
                              let jIxR = evalIxExpr sc jIx
                                  iIxR = evalIxExpr sc iIx
                                  cotBasis = withFresh sc $ \bk _ ->
                                    mkFor (six @j) bk (mkSelect (mkCmp CEq (mkOrd (RIxVar (nameOf bk) (six @j))) (mkOrd (sinkIx jIxR))) (mkLit (1 :: b)) (mkLit (0 :: b)))
                                  gAtJ = substOneInputScoped nmC (six @j) cotBasis (sinkClosedNode gClosed)
                               in mkIndex gAtJ iIxR
                _ -> forIx @(IxProd j i) (const 0)
           in pure (JacBlockTab blk)
        ADExpr (_ :: Expr s) ->
          let blk = case Map.lookup nmI gradsSym of
                Just (SomeRawNodeAny sh' (gN :: RawNode VoidS i' sb))
                  | Just Refl <- eqT @b @sb,
                    Just Refl <- eqSIx SIxUnit sh' ->
                      let gClosed = substInputNodeHetero replMap gN
                       in forIx @j $ \jIx ->
                            mkExprOpen $ \sc ->
                              let jIxR = evalIxExpr sc jIx
                                  cotBasis = withFresh sc $ \bk _ ->
                                    mkFor (six @j) bk (mkSelect (mkCmp CEq (mkOrd (RIxVar (nameOf bk) (six @j))) (mkOrd (sinkIx jIxR))) (mkLit (1 :: b)) (mkLit (0 :: b)))
                                  gAtJ = substOneInputScoped nmC (six @j) cotBasis (sinkClosedNode gClosed)
                               in mkIndex gAtJ (RIxConst 0 SIxUnit)
                _ -> forIx @j (const 0)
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
  forall n j a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  [(SomeSIx, Name IxR n)] ->
  [RawExpr n Bool] ->
  SIx j ->
  RawIx n j ->
  RawExpr n a ->
  RawNode n j a
emitIndexedCotComposite sc loops conds targetSh dstIx valE =
  let guardedVal = foldl' (\acc cond -> mkIf cond acc zeroRawExpr) valE conds
   in case (loops, dstIx) of
        ([(SomeSIx lSh, lVar)], RIxVar v' _)
          | nameId v' == nameId lVar,
            Just Refl <- eqSIx lSh targetSh ->
              closeLoopFor sc targetSh lVar guardedVal
        _ ->
          withOpenedScope sc $ \scST ->
            let (outId, scST1) = unsafeFreshBinderIn scST
                dstIx' = sinkIx dstIx
                guardedVal' = sinkExpr guardedVal
                updStmt =
                  STWriteMTab
                    outId
                    targetSh
                    dstIx'
                    (addCotRawExpr (mkReadMTab outId targetSh dstIx') guardedVal')
                loopStmts =
                  foldr (\(SomeSIx lSh, lVar) acc -> [closeLoopSTFor scST1 lSh (sinkName lVar) acc]) [updStmt] loops
             in mkRunST targetSh (STProgram (STNewMTab outId targetSh (zeroNodeA @a targetSh) : loopStmts) outId)

-- | Backpropagate a composite cotangent-additive node ('CStruct' or 'SIMDPair'),
-- supporting 'NFor', 'NReindex', 'NAnnotate', and custom-monoid 'NAssocScan'.
backpropCompositeNode ::
  forall i a s.
  (TensorScalar a) =>
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  ST s ()
backpropCompositeNode addAdj node cot = case node of
  NInput {} -> pure ()
  NFor _ sh b@(Binder v) body ->
    withDistinctExt (binderExt b) $
      let sc = unsafeAdvanceScope (extendScope emptyScope b) (1 + maxBinderIdExpr body)
       in backpropExpr addAdj sc [(SomeSIx sh, v)] [] body (mkIndex (sinkClosedNode cot) (RIxVar v sh))
  NReindex _ (MorphIso iso) inner ->
    let dstSh = morphDst (MorphIso iso)
     in addAdj inner $ withFresh emptyScope $ \b _ ->
          mkFor dstSh b (mkIndex (sinkClosedNode cot) (RIxApplyIso (invIso iso) (RIxVar (nameOf b) dstSh)))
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
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  MonoidSpec a ->
  SIx i ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  RawNode VoidS i a ->
  ST s ()
backpropCompositeScan addAdj (MonoidSpec _ emptyE bC bX combE _ _ _) sh xs primalYs cot =
  let resNode = withOpenedScope emptyScope $ \(scST :: Scope lST) ->
        let (barCId, scST1) = unsafeFreshBinderIn scST
            (barXId, scST2) = unsafeFreshBinderIn scST1
            loopStmt = withFresh scST2 $ \bK scK ->
              let nExpr = mkShapeSize sh
                  tOrd = mkBinOp BSub (mkBinOp BSub nExpr (mkLit (1 :: Int64))) (mkOrd (RIxVar (nameOf bK) sh))
                  tIx = RIxFromOrd sh tOrd
                  isZero = mkCmp CEq tOrd (mkLit (0 :: Int64))
                  prevIx = RIxFromOrd sh (mkSelect isZero (mkLit (0 :: Int64)) (mkBinOp BSub tOrd (mkLit (1 :: Int64))))
                  cPrev = mkSelect isZero (sinkClosedExpr emptyE) (mkIndex (sinkClosedNode primalYs) prevIx)
                  xCur = mkIndex (sinkClosedNode xs) tIx
                  barCK = sinkName barCId
                  barXK = sinkName barXId
                  totalCot = addCotRawExpr (mkIndex (sinkClosedNode cot) tIx) (mkReadSTRef barCK)
                  (nextBarC, barXAtT) = withFresh2 scK $ \bC' bX' scK2 ->
                    withDExt2 bC' bX' $
                      let sComb = extendSubBinderSc bX bX' (extendSubBinderSc bC bC' emptyVoidSub)
                          combE' = substExpr scK2 sComb combE
                          (dC0, dX0) = vjpLocalPair scK2 (sinkName (nameOf bC')) (nameOf bX') combE' (sinkExpr totalCot)
                       in (substDualSc scK bC' bX' cPrev xCur dC0, substDualSc scK bC' bX' cPrev xCur dX0)
               in STFor
                    sh
                    bK
                    [ STWriteMTab barXK sh tIx barXAtT,
                      STWriteRef barCK nextBarC
                    ]
            prog =
              STProgram
                [ STNewRef barCId (zeroRawExpr :: RawExpr lST a),
                  STNewMTab barXId sh (zeroNodeA @a sh),
                  loopStmt
                ]
                barXId
         in mkRunST sh prog
   in addAdj xs resNode

-- | Pure symbolic VJP of a scalar/struct binary combine expression w.r.t.
-- two 'EScalarVar' names @(v1, v2)@ given output cotangent @cotOut@, handling
-- @struct_field@, @struct_pack@, @ELet@, @ESelect@, @EIf@, and primitive ops.
vjpLocalPair ::
  forall n a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  Name ScR n ->
  Name ScR n ->
  RawExpr n a ->
  RawExpr n a ->
  (RawExpr n a, RawExpr n a)
vjpLocalPair sc0 v1 v2 expr0 cotOut = runST runLocal
  where
    runLocal :: forall s. ST s (RawExpr n a, RawExpr n a)
    runLocal = do
      r1 <- newSTRef (zeroRawExpr :: RawExpr n a)
      r2 <- newSTRef (zeroRawExpr :: RawExpr n a)
      let wrapLets :: (Distinct m, TensorScalar b) => Scope m -> [LetEntry m] -> RawExpr m b -> RawExpr m b
          wrapLets sc ls body = foldr (\(LetEntry vid rhs) acc -> closeLet sc vid rhs acc) body ls
          go ::
            forall m b.
            (Distinct m, TensorScalar b) =>
            Scope m ->
            [LetEntry m] ->
            IM.IntMap (SomeExprRef s) ->
            RawExpr m b ->
            RawExpr m b ->
            ST s ()
          go _ _ _ _ c | isZeroRawExpr c = pure ()
          go sc curLets letCots e c = case e of
            EScalarVar _ vid _
              | nameId vid == nameId v1, Just Refl <- eqT @a @b ->
                  modifySTRef' r1 (`addCotRawExpr` unsafeNarrowExpr (wrapLets sc curLets c))
              | nameId vid == nameId v2, Just Refl <- eqT @a @b ->
                  modifySTRef' r2 (`addCotRawExpr` unsafeNarrowExpr (wrapLets sc curLets c))
              | Just (SomeExprRef (cotRef :: STRef s (RawExpr l0 b'))) <- IM.lookup (nameId vid) letCots,
                Just Refl <- eqT @b @b' ->
                  let innerLets = case dropWhile (\(LetEntry lv _) -> nameId lv /= nameId vid) curLets of
                        (_ : rest) -> rest
                        [] -> []
                   in modifySTRef' cotRef (`addCotRawExpr` unsafeNarrowExpr (wrapLets sc innerLets c))
              | otherwise -> pure ()
            EUnOp _ op x ->
              withDiffScalar @b (pure ()) $
                let fp = unExpr (unOpDeriv1Diff op (openRawExpr x)) sc
                 in go sc curLets letCots x (mulRawExpr c (conjRawExpr fp))
            EBinOp _ op x y ->
              withDiffScalar @b (pure ()) $
                case op of
                  BAdd -> go sc curLets letCots x c >> go sc curLets letCots y c
                  BSub -> go sc curLets letCots x c >> go sc curLets letCots y (subRawExpr zeroRawExpr c)
                  BMul ->
                    go sc curLets letCots x (mulRawExpr c (conjRawExpr y))
                      >> go sc curLets letCots y (mulRawExpr c (conjRawExpr x))
                  _ ->
                    let (fxE, fyE) = binOpDeriv1Diff op (openRawExpr x) (openRawExpr y)
                     in go sc curLets letCots x (mulRawExpr c (conjRawExpr (unExpr fxE sc)))
                          >> go sc curLets letCots y (mulRawExpr c (conjRawExpr (unExpr fyE sc)))
            ESelect _ cond t f -> do
              go sc curLets letCots t (mkSelect cond c zeroRawExpr)
              go sc curLets letCots f (mkSelect cond zeroRawExpr c)
            EIf _ cond t f -> do
              go sc curLets letCots t (mkIf cond c zeroRawExpr)
              go sc curLets letCots f (mkIf cond zeroRawExpr c)
            ELet _ b@(Binder vid) (rhs :: RawExpr m c) (body :: RawExpr l b) ->
              withDistinctExt (binderExt b) $
                let sc' = extendScope sc b
                    curLets' = map sinkLetEntry curLets <> [LetEntry vid (sinkExpr rhs)]
                 in if isCotAdditiveScalar @c
                      then do
                        vCotRef <- newSTRef (zeroRawExpr :: RawExpr l c)
                        go sc' curLets' (IM.insert (nameId vid) (SomeExprRef vCotRef) letCots) body (sinkExpr c)
                        vCot <- readSTRef vCotRef
                        go sc curLets letCots rhs (mkLet b rhs vCot)
                      else go sc' curLets' letCots body (sinkExpr c)
            EScalarPrim _ spec args
              | Just fname <- lookupPrimAttr structFieldNameKey (spAttrs spec),
                HACons (sExpr :: RawExpr m st) HANil <- args ->
                  when (isCotAdditiveScalar @st) $
                    let injSpec =
                          Custom.mkScalarPrim
                            ("struct_inject:" <> scalarName (Proxy @st) <> "." <> Text.pack fname)
                            (\(HECons cVal HENil) -> scalarInjectFieldE (Proxy @st) fname cVal)
                     in go sc curLets letCots sExpr (mkScalarPrim injSpec (HACons c HANil))
              | Just fnames <- lookupPrimAttr structPackFieldsKey (spAttrs spec) ->
                  let goF :: forall ts. [String] -> HExprArgs m ts -> ST s ()
                      goF [] _ = pure ()
                      goF _ HANil = pure ()
                      goF (fn : fns) (HACons (argE :: RawExpr m ft) restArgs) = do
                        when (isCotAdditiveScalar @ft) $
                          let projSpec =
                                Custom.mkScalarPrim
                                  ("struct_proj:" <> scalarName (Proxy @b) <> "." <> Text.pack fn)
                                  (\(HECons sVal HENil) -> scalarProjectFieldE (Proxy @b) fn sVal)
                           in go sc curLets letCots argE (mkScalarPrim projSpec (HACons c HANil))
                        goF fns restArgs
                   in goF fnames args
              | otherwise -> pure ()
            EAnnotate _ _ x -> go sc curLets letCots x c
            _ -> pure ()
      go sc0 [] IM.empty expr0 cotOut
      (,) <$> readSTRef r1 <*> readSTRef r2

data SomeHNodeArgs where
  SomeHNodeArgs :: !(HNodeArgs VoidS specs) -> SomeHNodeArgs

appendHNodeArgs :: HNodeArgs VoidS xs -> HNodeArgs VoidS ys -> SomeHNodeArgs
appendHNodeArgs HNNil ys = SomeHNodeArgs ys
appendHNodeArgs (HNCons x rest) ys =
  case appendHNodeArgs rest ys of
    SomeHNodeArgs rest' -> SomeHNodeArgs (HNCons x rest')

data IterCotPack s st diag a where
  IterCotPack ::
    !(SIx revSt) ->
    !(RawNode VoidS revSt a) ->
    !(RawNode VoidS revSt a -> RawNode VoidS st a) ->
    !(RawNode VoidS revSt a -> RawNode VoidS st a -> RawNode VoidS (IxSum st diag) a -> RawNode VoidS IxUnit Int64 -> RawNode VoidS revSt a) ->
    !(RawNode VoidS revSt a -> ST s ()) ->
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
  (forall j b. (TensorScalar b) => RawNode VoidS j b -> RawNode VoidS j b -> ST s ()) ->
  SIx steps ->
  HNodeArgs VoidS ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode VoidS st a ->
  RawNode VoidS (IxSum st diag) a ->
  RawNode VoidS (IxSum st (IxProd steps diag)) a ->
  ST s ()
backpropIterate cfg addAdj steps ctxs stSh diagSh initN stepBody cot = do
  let concatNodes :: forall p q. SIx p -> SIx q -> RawNode VoidS p a -> RawNode VoidS q a -> RawNode VoidS (IxSum p q) a
      concatNodes sp sq nL nR =
        let sumSh = SIxSum sp sq
         in withFresh emptyScope $ \b _ ->
              let o = mkOrd (RIxVar (nameOf b) sumSh)
                  nLSize = mkShapeSize sp
                  inL = mkCmp CLt o nLSize
                  lIx = RIxFromOrd sp (mkSelect inL o (mkLit (0 :: Int64)))
                  rIx = RIxFromOrd sq (mkSelect inL (mkLit (0 :: Int64)) (mkBinOp BSub o nLSize))
               in mkFor sumSh b (mkIf inL (mkIndex (sinkClosedNode nL) lIx) (mkIndex (sinkClosedNode nR) rIx))
      leftHalf :: forall p q. SIx p -> SIx q -> RawNode VoidS (IxSum p q) a -> RawNode VoidS p a
      leftHalf sp sq n =
        withFresh emptyScope $ \b _ ->
          mkFor sp b (mkIndex (sinkClosedNode n) (RIxInL sq (RIxVar (nameOf b) sp)))
      rightHalf :: forall p q. SIx p -> SIx q -> RawNode VoidS (IxSum p q) a -> RawNode VoidS q a
      rightHalf sp sq n =
        withFresh emptyScope $ \b _ ->
          mkFor sq b (mkIndex (sinkClosedNode n) (RIxInR sp (RIxVar (nameOf b) sq)))

      -- 1. Forward state trajectory saving state_t at each step t in 0..steps-1
      curStIn = mkInput iterStateInputName stSh :: RawNode VoidS st a
      nextStFromStep = leftHalf stSh diagSh stepBody
      trajStepBody = concatNodes stSh stSh nextStFromStep curStIn
      trajNode = mkIterate steps ctxs stSh stSh initN trajStepBody

      -- 2. Symbolic 1-step VJP of stepBody
      stepCotName = "__ad_iter_step_cot"
      stepCotSym = mkInput stepCotName (SIxSum stSh diagSh) :: RawNode VoidS (IxSum st diag) a
      (_, stepGrads) =
        vjpMultiNodeHeteroWith
          cfg
          [(SomeRawNodeAny (SIxSum stSh diagSh) stepBody, SomeRawNodeAny (SIxSum stSh diagSh) stepCotSym)]
      barState0 :: RawNode VoidS st a
      barState0 = case Map.lookup iterStateInputName stepGrads of
        Just (SomeRawNodeAny sh' (g :: RawNode VoidS sh' b'))
          | Just Refl <- eqT @a @b', Just Refl <- eqSIx stSh sh' -> g
        _ -> zeroRawNode stSh

      substStep ::
        forall j b.
        (TensorScalar b) =>
        RawNode VoidS IxUnit Int64 ->
        RawNode VoidS st a ->
        RawNode VoidS (IxSum st diag) a ->
        RawNode VoidS j b ->
        RawNode VoidS j b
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

      extendPack :: Int -> HNodeArgs VoidS cs -> IterCotPack s st diag a -> IterCotPack s st diag a
      extendPack _ HNNil pack = pack
      extendPack k (HNCons (ctxN :: RawNode VoidS cSh cA) rest) pack =
        let cSh = rawNodeShape ctxN
            pack' = case (eqT @a @cA, Map.lookup (iterCtxInputName k) stepGrads) of
              (Just Refl, Just (SomeRawNodeAny gSh (barCtxK :: RawNode VoidS gSh gA)))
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
      extendPackFree ((nm, SomeRawNodeAny gSh (barIn :: RawNode VoidS gSh gA)) : rest) pack =
        let pack'
              | Text.isPrefixOf "__iter_" nm || nm == stepCotName = pack
              | Just Refl <- eqT @a @gA,
                not (isZeroRawNode barIn) =
                  let inN = mkInput nm gSh :: RawNode VoidS gSh a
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
              trajIn = mkInput (iterCtxInputName nCtx) (SIxSum stSh (SIxProd steps stSh)) :: RawNode VoidS (IxSum st (IxProd steps st)) a
              cotIn = mkInput (iterCtxInputName (nCtx + 1)) (SIxSum stSh (SIxProd steps diagSh)) :: RawNode VoidS (IxSum st (IxProd steps diag)) a
              revTIn = mkInput iterStepInputName SIxUnit :: RawNode VoidS IxUnit Int64
              tOrdExpr = mkBinOp BSub (mkBinOp BSub (mkShapeSize steps) (mkLit (1 :: Int64))) (mkIndex revTIn (RIxConst 0 SIxUnit))
              tNode = withFresh emptyScope $ \b _ -> mkFor SIxUnit b (sinkClosedExpr tOrdExpr)
              tIx = RIxFromOrd steps (mkIndex tNode (RIxConst 0 SIxUnit))
              stT = withFresh emptyScope $ \b _ -> mkFor stSh b (mkIndex (sinkClosedNode trajIn) (RIxInR stSh (RIxPair (sinkClosedIx tIx) (RIxVar (nameOf b) stSh))))
              diagCotT = withFresh emptyScope $ \b _ -> mkFor diagSh b (mkIndex (sinkClosedNode cotIn) (RIxInR stSh (RIxPair (sinkClosedIx tIx) (RIxVar (nameOf b) diagSh))))
              curRevSt = mkInput iterStateInputName revStSh
              curStCot = getStCot curRevSt
              stepCotT = concatNodes stSh diagSh curStCot diagCotT
              nextRevSt = updRev curRevSt stT stepCotT tNode
              revStepBody = concatNodes revStSh SIxUnit nextRevSt (zeroRawNode SIxUnit)
              revIter = mkIterate steps revCtxs revStSh SIxUnit revInit revStepBody
              finRevSt = leftHalf revStSh (SIxProd steps SIxUnit) revIter
          commitRev finRevSt
