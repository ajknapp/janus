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

    -- * Staged Whole-Tensor IR Reverse Mode (Pure `Tab` / `Expr` Functions)
    vjp,
    vjpWith,
    vjpScalar,
    vjpScalarWith,
    grad,
    gradWith,
    gradScalar,
    valueAndGrad,
    valueAndGradWith,
    vjp2,
    grad2,
    jacobianRev,

    -- * Joint Multi-Output Primal + Gradient Runners (Shared Forward Pass + Checkmate!)
    runValueAndGradIO,
    runValueAndGradC,
    runValueAndGradCUDAIO,
    runValueAndGradCUDADejaFu,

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
    topoNodeCount,
  )
where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Control.Monad.State.Strict (State, evalStateT, execState, get, gets, modify', put, runState)
import Control.Monad.Trans.Class (MonadTrans (..))
import Control.Monad.Trans.Cont (ContT (..), evalContT)
import Data.Complex (Complex)
import Data.Foldable (toList, traverse_)
import Data.Functor.Product (Product (..))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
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
  ( collectInputNamesNode,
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
    isZeroRawExpr,
    isZeroRawNode,
    kernelADRuleKey,
    maxVarInExpr,
    maxVarInIx,
    maxVarInNode,
    mkRematBarrierAttrs,
    mulRawExpr,
    normalizeCustomADNode,
    rawExprToExpr,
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
  ( TensorScalar,
  )
import Janus.Tensor.Compile.CSE (cseRawNode)
import Janus.Tensor.Compile.ILP (SomeRawNode (..))
import Janus.Tensor.Custom (HShapes (..), KernelPrimSpec (..), ScalarPrimSpec (..), outIdxInt)
import Janus.Tensor.DSL
  ( IxExpr (IxPair, IxUnit),
    forIx,
    inputTab,
    ixOrd,
    lit,
    select,
    (!),
    (.==),
    (.>),
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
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
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    Tab (..),
    buildNode,
    ixExprShape,
    kernelAllOutDigests,
    mapExpr2,
    materialize,
    mkAnnotateNode,
    mkBinOp,
    mkCmp,
    mkMkComplex,
    mkFor,
    mkIf,
    mkImagPart,
    mkIndex,
    mkInput,
    mkLet,
    mkLit,
    mkOrd,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTScalar,
    mkSelect,
    mkShapeSize,
    mkUnOp,
    rawNodeDigest,
    rawNodeShape,
    stOutSpecsIds,
    unExpr,
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxAffine (..),
    IxKind (..),
    IxMorph (..),
    IxSet (..),
    SIx (..),
    SomeSIx (..),
    eqSIx,
    invIso,
    morphDst,
    morphSrc,
    sixStaticSize,
  )
import Janus.Tensor.Lower.CPU
  ( CompileConfig,
    SomeHostOutput,
    bindHostInput,
    emptyHostInputs,
    evalMultiTensorC,
    evalMultiTensorIO,
    unwrapHostOutput,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig,
    evalMultiTensorCUDADejaFu,
    evalMultiTensorCUDAIO,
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
  SomeAdjRefAny :: (TensorScalar b) => !(SIx i) -> !(STRef s (Maybe (RawNode i b))) -> SomeAdjRefAny s

-- | Collect reachable 'RawNode's across all scalar types in topological order
-- (parents before children), stopping at 'CheckpointRegion' boundaries so
-- interior activations are not retained in the outer scope and are instead
-- rematerialized during backprop.
collectTopoNodes ::
  forall a i.
  (TensorScalar a) =>
  RawNode i a ->
  [SomeTopoNodeAny]
collectTopoNodes root =
  reverse (snd (execState (visitNode root) (Set.empty, [])))
  where
    visitNode :: forall j b. (TensorScalar b) => RawNode j b -> State (Set.Set Digest, [SomeTopoNodeAny]) ()
    visitNode n = do
      let d = rawNodeDigest n
      seen <- gets (Set.member d . fst)
      when (not seen) $ do
        modify' (\(s, acc) -> (Set.insert d s, acc))
        case n of
          NAnnotate _ attrs _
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
  length (collectTopoNodes (normalizeCustomADNode cseRawNode (cseRawNode root0)))

-- | Core pure-'ST' reverse-mode AD over a 'RawNode' DAG using Wang et al.'s
-- 'shiftRev' / 'resetRev' delimited continuation callbacks. Supports mixed
-- real\/complex subgraphs (Wirtinger convention) and multi-output 'NKernelPrim'
-- / 'CustomNodeADCall' calls (firing VJP once after all output cotangents accumulate).
-- Returns @(primalRoot, Map inputName cotangentNode)@ across ALL input scalar types.
vjpNodeHeteroWith ::
  forall i a.
  (TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  RawNode i a ->
  RawNode i a ->
  (RawNode i a, Map.Map Text.Text SomeRawNodeAny)
vjpNodeHeteroWith cfg root0 cotRoot =
  let topo = collectTopoNodes root
      grads = Map.map (\(SomeRawNodeAny sh g) -> SomeRawNodeAny sh (cseRawNode g)) (runST (runRevST topo))
   in (root, grads)
  where
    root = normalizeCustomADNode cseRawNode (cseRawNode root0)
    runRevST :: forall s. [SomeTopoNodeAny] -> ST s (Map.Map Text.Text SomeRawNodeAny)
    runRevST topo = do
      -- Allocate one STRef adjoint accumulator per node in topological order
      adjMap <-
        fmap Map.fromList $
          mapM
            ( \(SomeTopoNodeAny (sh :: SIx shK) (n :: RawNode shK b)) -> do
                r <- newSTRef (Nothing :: Maybe (RawNode shK b))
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
                withDiffScalar @b (pure ()) $
                  case Map.lookup (rawNodeDigest target) adjMap of
                    Just (SomeAdjRefAny sh' (r :: STRef s (Maybe (RawNode j' b'))))
                      | Just Refl <- eqT @b @b', Just Refl <- eqSIx (rawNodeShape target) sh' ->
                          modifySTRef' r $ \case
                            Nothing -> Just contrib
                            Just prev -> Just (addRawNode prev contrib)
                    _ -> pure ()

          readAdj :: forall j b. (TensorScalar b) => RawNode j b -> ST s (Maybe (RawNode j b))
          readAdj target =
            case Map.lookup (rawNodeDigest target) adjMap of
              Just (SomeAdjRefAny sh' (r :: STRef s (Maybe (RawNode j' b'))))
                | Just Refl <- eqT @b @b', Just Refl <- eqSIx (rawNodeShape target) sh' -> readSTRef r
              _ -> pure Nothing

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
            mFound <- case Map.lookup d adjMap of
              Just (SomeAdjRefAny sh' (r :: STRef s (Maybe (RawNode osh' ob'))))
                | Just Refl <- eqT @ob @ob', Just Refl <- eqSIx sh sh' -> do
                    mv <- readSTRef r
                    pure (fmap (SomeRawNodeAny sh') mv)
              _ -> pure Nothing
            case mFound of
              Just box -> pure (True, box : restCots)
              Nothing -> pure (anyRest, SomeRawNodeAny sh (zeroRawNode sh :: RawNode osh ob) : restCots)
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
            (foundList :: [RawNode osh ob]) <-
              fmap concat $
                mapM
                  ( \d -> case Map.lookup d adjMap of
                      Just (SomeAdjRefAny sh' (r :: STRef s (Maybe (RawNode osh' ob'))))
                        | Just Refl <- eqT @ob @ob', Just Refl <- eqSIx sh sh' -> do
                            mv <- readSTRef r
                            pure (maybe [] (: []) mv)
                      _ -> pure []
                  )
                  uniqDigs
            case foundList of
              [] -> pure (anyRest, SomeRawNodeAny sh (zeroRawNode sh :: RawNode osh ob) : restCots)
              [single] -> pure (True, SomeRawNodeAny sh single : restCots)
              (c0 : cs) ->
                let summed =
                      withDiffScalar @ob c0 $
                        foldl' addRawNode c0 cs
                 in pure (True, SomeRawNodeAny sh summed : restCots)

          -- Wang et al. (1803.10228) shift/reset walk over topological order:
          -- pushing each node's pullback as a delimited continuation callback!
          walk [] = liftSTRev (addAdj root cotRoot)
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
                  withDiffScalar @b (pure ()) $ do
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
                -- Scatter-add through injective prism (exact zero-collision writes)
                mkRunAccum
                  (addMonoidSpec @a)
                  dstSh
                  ( AccumProgram
                      [ AccumParFor
                          srcSh
                          lvl
                          [ AccumWrite (RIxApplyPrism pr (RIxVar lvl srcSh)) (mkIndex cot (RIxVar lvl srcSh))
                          ]
                      ]
                  )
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

-- | Backpropagate a scalar cotangent @cotE@ through a 'RawExpr' inside an
-- enclosing list of parallel loop binders @loops = [(sh, varId)]@ and guard
-- conditions @conds@, emitting cotangent updates into every indexed parent
-- 'RawNode' (supporting mixed real\/complex Wirtinger pullbacks).
backpropExpr ::
  forall a s.
  (TensorScalar a, Floating a, Show a) =>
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
      RIxFromOrd s e -> RIxFromOrd s (wrapLets lets e)
      other -> other

    go ::
      forall b.
      (TensorScalar b, Floating b, Show b) =>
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
                      withAddComm @b cCond $
                        foldr (\(SomeSIx rSh, rVar) acc -> mkReduce (addMonoidSpec @b) rSh rVar acc) cCond extraLoops
                 in modifySTRef' cotRef (`addRawExpr` cRed)
          _ -> pure ()
      EOrd {} -> pure ()
      EShapeSize {} -> pure ()
      EUnOp _ op x ->
        case op of
          UConj -> go curLoops curConds curLets letCots x (mkUnOp UConj c)
          _ ->
            let fp = unExpr (unOpDeriv1Diff op (rawExprToExpr x)) (1 + max lvlBase (maxVarInExpr x))
             in go curLoops curConds curLets letCots x (mulRawExpr c (conjRawExpr fp))
      ERealPart _ (z :: RawExpr (Complex b)) ->
        withDiffScalar @(Complex b) (pure ()) $
          go curLoops curConds curLets letCots z (mkMkComplex c zeroRawExpr)
      EImagPart _ (z :: RawExpr (Complex b)) ->
        withDiffScalar @(Complex b) (pure ()) $
          go curLoops curConds curLets letCots z (mkMkComplex zeroRawExpr c)
      EMkComplex _ (re :: RawExpr r) im ->
        withDiffScalar @r (pure ()) $ do
          go curLoops curConds curLets letCots re (mkRealPart c)
          go curLoops curConds curLets letCots im (mkImagPart c)
      EBinOp _ op x y -> case op of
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
         in withDiffScalar @c
              (go curLoops curConds curLets' letCots body c)
              ( do
                  vCotRef <- newSTRef (zeroRawExpr :: RawExpr c)
                  let letCots' = IM.insert vid (length curLoops, length curConds, SomeExprRef vCotRef) letCots
                  go curLoops curConds curLets' letCots' body c
                  vCot <- readSTRef vCotRef
                  go curLoops curConds curLets letCots rhs (mkLet vid rhs vCot)
              )
      ECast {} -> pure ()
      EIndex _ parentNode ix ->
        addAdj
          parentNode
          (emitIndexedCot curLoops (map (wrapLets curLets) curConds) (rawNodeShape parentNode) (wrapLetsIx curLets ix) (wrapLets curLets c))
      EReduce _ mon rSh rVar rBody
        | msFastKind mon == MonoidFastCustom ->
            go curLoops curConds curLets letCots (desugarCustomReduceExpr mon rSh rVar rBody) c
        | otherwise ->
            let lvl = 1 + maximum [lvlBase, rVar, maxVarInExpr rBody]
                fFn ix = rawExprToExpr (substIxVarExpr rVar ix rBody)
                w = unExpr (vjpReduceWeightIR mon rSh fFn (rawExprToExpr expr) (RIxVar rVar rSh)) lvl
             in go (curLoops <> [(SomeSIx rSh, rVar)]) curConds curLets letCots rBody (mulRawExpr c (conjRawExpr w))
      EScalarPrim _ spec args ->
        case lookupPrimAttr scalarADRuleKey (spAttrs spec) of
          Just rule ->
            withFloatScalar @b
              (error ("vjpExpr: ScalarPrimSpec " <> Text.unpack (spName spec) <> " not supported on complex scalar"))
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

-- | Materialize a scalar cotangent contribution @c@ at target index @dstIx@
-- inside enclosing parallel loops @loops@ and conditions @conds@ as a
-- 'RawNode' of shape @targetSh@.
-- Uses zero-atomic direct 'NFor' / 'invIso' when bijective, and Dex-style
-- parallel 'NRunAccum' ('AccumM') in the general case!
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
  let guardedVal =
        foldl' (\acc cond -> mkIf cond acc zeroRawExpr) valE conds
   in case (loops, dstIx) of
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
        -- Fast path 1B: 2-nested loops match IxProd target index directly (zero atomics!)
        ([(SomeSIx sh2, v2), (SomeSIx sh1, v1)], RIxPair (RIxVar v1' _) (RIxVar v2' _))
          | v1 == v1',
            v2 == v2',
            Just Refl <- eqSIx (SIxProd sh1 sh2) targetSh ->
              let pVar = 1 + maximum [maxVarInExpr guardedVal, v1, v2]
                  pIx = RIxVar pVar targetSh
                  body' = substIxVarExpr v2 (RIxSnd pIx) (substIxVarExpr v1 (RIxFst pIx) guardedVal)
               in mkFor targetSh pVar body'
        ([(SomeSIx sh2, v2), (SomeSIx sh1, v1)], RIxPair (RIxVar v2' _) (RIxVar v1' _))
          | v1 == v1',
            v2 == v2',
            Just Refl <- eqSIx (SIxProd sh2 sh1) targetSh ->
              let pVar = 1 + maximum [maxVarInExpr guardedVal, v1, v2]
                  pIx = RIxVar pVar targetSh
                  body' = substIxVarExpr v1 (RIxSnd pIx) (substIxVarExpr v2 (RIxFst pIx) guardedVal)
               in mkFor targetSh pVar body'
        -- Fast path 2: single loop variable mapped through an IxIso (zero atomics!)
        ([(SomeSIx sh, v)], RIxApplyIso iso (RIxVar v' _))
          | v == v', Just Refl <- eqSIx sh (morphSrc (MorphIso iso)) ->
              mkReindex (MorphIso (invIso iso)) (mkFor sh v guardedVal)
        -- General case: Dex-style parallel commutative-monoid AccumM!
        _ ->
          withAddComm @a (zeroRawNode targetSh) $
            let baseStmt =
                  foldr
                    (\cond inner -> [AccumWhen cond inner])
                    [AccumWrite dstIx valE]
                    conds
                wrapped =
                  foldr
                    (\(SomeSIx lSh, lVar) inner -> [AccumParFor lSh lVar inner])
                    baseStmt
                    loops
             in mkRunAccum (addMonoidSpec @a) targetSh (AccumProgram wrapped)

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
-- 'RawExpr' with respect to two 'EScalarVar' IDs (pure reverse-mode over AST).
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
    let go e c
          | isZeroRawExpr c = pure ()
          | otherwise = case e of
              EScalarVar _ vid _
                | vid == v1 -> modifySTRef' r1 (`addRawExpr` c)
                | vid == v2 -> modifySTRef' r2 (`addRawExpr` c)
                | otherwise -> pure ()
              EUnOp _ op x ->
                let fp = unExpr (unOpDeriv1 op (rawExprToExpr x)) (1 + maxVarInExpr x)
                 in go x (mulRawExpr c fp)
              EBinOp _ op x y -> case op of
                BAdd -> go x c >> go y c
                BSub -> go x c >> go y (subRawExpr zeroRawExpr c)
                BMul -> go x (mulRawExpr c y) >> go y (mulRawExpr c x)
                _ ->
                  let l = 1 + max (maxVarInExpr x) (maxVarInExpr y)
                      (fxE, fyE) = binOpDeriv1 op (rawExprToExpr x) (rawExprToExpr y)
                   in go x (mulRawExpr c (unExpr fxE l)) >> go y (mulRawExpr c (unExpr fyE l))
              ESelect _ cond t f -> do
                go t (mkSelect cond c zeroRawExpr)
                go f (mkSelect cond zeroRawExpr c)
              EIf _ cond t f -> do
                go t (mkIf cond c zeroRawExpr)
                go f (mkIf cond zeroRawExpr c)
              ELet _ vid (rhs :: RawExpr b) body ->
                case eqT @a @b of
                  Just Refl ->
                    let bodySubst = substScalarVarsInExpr (IM.singleton vid rhs) body
                     in go bodySubst c
                  Nothing -> go body c
              EAnnotate _ _ x -> go x c
              _ -> pure ()
    go expr (mkLit 1)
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
buildCheckpointedScanRev stride sh initE xs _primalYs cot cVar xVar stepE dStepDc dStepDx nExpr lvl =
  case sixStaticSize sh of
    Nothing ->
      -- Dynamic shapes: fall back to direct scan
      buildDirectScanRev sh initE xs _primalYs cot cVar xVar dStepDc dStepDx nExpr lvl
    Just n ->
      let b = max 1 (min stride n)
          nBlocks = (n + b - 1) `div` b
       in case (someNatVal (fromIntegral nBlocks), someNatVal (fromIntegral b)) of
            (SomeNat pNB, SomeNat pB) ->
              let nbSh = SIxFin pNB
                  bSh = SIxFin pB
                  barCId = 0
                  barXId = 1
                  ckptId = 2 -- stores boundary carry at start of each block (size nBlocks!)
                  segId = 3  -- tiny local segment carries (size b!)
                  curCId = 4
                  bVar = lvl
                  jVar = lvl + 1
                  -- Forward pass saving ONLY every b-th carry into ckptId!
                  fwdBlockOrd = mkOrd (RIxVar bVar nbSh)
                  fwdStepOrd = mkBinOp BAdd (mkBinOp BMul fwdBlockOrd (mkLit (fromIntegral b :: Int64))) (mkOrd (RIxVar jVar bSh))
                  inRangeFwd = mkCmp CLt fwdStepOrd nExpr
                  fwdIx = RIxFromOrd sh (mkSelect inRangeFwd fwdStepOrd (mkLit (0 :: Int64)))
                  fwdStepSub = substScalarVarsInExpr (IM.fromList [(cVar, mkReadRef @a curCId), (xVar, mkIndex xs fwdIx)]) stepE
                  fwdStms =
                    [ STNewRef curCId initE,
                      STNewMTab ckptId nbSh (zeroNodeA @a nbSh),
                      STFor
                        nbSh
                        bVar
                        [ STWriteMTab ckptId nbSh (RIxVar bVar nbSh) (mkReadRef @a curCId),
                          STFor
                            bSh
                            jVar
                            [ STWhen
                                inRangeFwd
                                [ STNewRef 5 fwdStepSub,
                                  STWriteRef curCId (mkReadRef @a 5)
                                ]
                            ]
                        ]
                    ]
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
                    [ STNewRef barCId (mkLit (0 :: a)),
                      STNewMTab barXId sh (zeroNodeA @a sh),
                      STNewMTab segId bSh (zeroNodeA @a bSh),
                      STFor
                        nbSh
                        bVar
                        [ STWriteRef curCId (mkReadMTabA @a ckptId nbSh revBIx),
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
               in mkRunST sh (STProgram (fwdStms <> revStms) barXId)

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
          [ STFor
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
                   in [ STFor mSh v [STWriteMTab extBarId mSh ix (addRawExpr prevE barE)] ]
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
    -- For each external dep, if loops are empty emit mkRunST directly, else wrap in AccumM!
    forM_ (Map.toList extDeps) $ \(dig, STExtDep sh extNode) ->
      case Map.lookup dig extBarMap of
        Just extBarId ->
          let innerNode = mkRunST sh (STProgram fullStms extBarId)
           in if null nonUnitLoops && null conds'
                then addAdj extNode innerNode
                else
                  withAddComm @a (pure ()) $ do
                    let v = 1 + maximum (0 : map snd nonUnitLoops)
                        val = mkIndex innerNode (RIxVar v sh)
                        base = foldr (\c acc -> [AccumWhen c acc]) [AccumWrite (RIxVar v sh) val] conds'
                        wrapped =
                          foldr
                            (\(SomeSIx lSh, lVar) acc -> [AccumParFor lSh lVar acc])
                            [AccumParFor sh v base]
                            nonUnitLoops
                    addAdj extNode (mkRunAccum (addMonoidSpec @a) sh (AccumProgram wrapped))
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
      compileSTPair cfg hist [STFor sh v body]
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
saveMTabElemTape HistEmpty tid sh ix = do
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
saveMTabElemTape (HistLoop hSh fIx rIx) tid sh ix = do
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

-- | Emit reverse-mode 'STStmt's backpropagating @cotE@ through a scalar
-- expression inside 'TensorST', updating adjoint @barTRef@, @barMTab@, and
-- @barExtMTab@ accumulators in place!
backpropSTExprM ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  RawExpr a ->
  RawExpr a ->
  TapeM a [STStmt]
backpropSTExprM expr0 cot0 = do
  barOff <- gets tbBarOffset
  extMap <- gets tbExtBarIds
  let go _ c | isZeroRawExpr c = pure []
      go expr c = case expr of
        ELit {} -> pure []
        EScalarVar {} -> pure []
        EOrd {} -> pure []
        EShapeSize {} -> pure []
        EUnOp _ op x ->
          let fp = unExpr (unOpDeriv1 op (rawExprToExpr x)) (1 + maxVarInExpr x)
           in go x (mulRawExpr c fp)
        EBinOp _ op x y -> case op of
          BAdd -> (<>) <$> go x c <*> go y c
          BSub -> (<>) <$> go x c <*> go y (subRawExpr zeroRawExpr c)
          BMul -> (<>) <$> go x (mulRawExpr c y) <*> go y (mulRawExpr c x)
          _ ->
            let l = 1 + max (maxVarInExpr x) (maxVarInExpr y)
                (fxE, fyE) = binOpDeriv1 op (rawExprToExpr x) (rawExprToExpr y)
             in (<>) <$> go x (mulRawExpr c (unExpr fxE l)) <*> go y (mulRawExpr c (unExpr fyE l))
        ECmp {} -> pure []
        ESelect _ cond t f ->
          (<>) <$> go t (mkSelect cond c zeroRawExpr) <*> go f (mkSelect cond zeroRawExpr c)
        EIf _ cond t f -> do
          tStms <- go t c
          fStms <- go f c
          pure [STWhen cond tStms, STWhen (mkUnOp UNot cond) fStms]
        ELet _ vid (rhs :: RawExpr b) body ->
          case eqT @a @b of
            Just Refl -> go (substScalarVarsInExpr (IM.singleton vid rhs) body) c
            Nothing -> go body c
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
          let l = 1 + max rVar (maxVarInExpr rBody)
              fFn ix = rawExprToExpr (substIxVarExpr rVar ix rBody)
              w = unExpr (vjpReduceWeightIR mon rSh fFn (rawExprToExpr expr) (RIxVar rVar rSh)) l
          inner <- go rBody (mulRawExpr c w)
          pure [STFor rSh rVar inner]
        EAnnotate _ _ x -> go x c
        _ -> pure []
  go expr0 cot0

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

-- | Vector-Jacobian product @(f(x), J_f(x)^T * dy)@ with custom 'ADConfig'.
vjpWith ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  Tab j (Expr a) ->
  (Tab j (Expr a), Tab i (Expr a))
vjpWith cfg f x dy =
  let xNode = buildNode (materialize x)
      dyNode = buildNode (materialize dy)
      used = collectInputNamesNode xNode <> collectInputNamesNode dyNode
      nm = freshADInputName "__ad_rev" used
      rawOut = buildNode (materialize (f (inputTab @i @a nm)))
      (pOut0, grads0) = vjpNodeWith cfg rawOut dyNode
      barX0 = case Map.lookup nm grads0 of
        Just (RawNodeDyn sh' gN)
          | Just Refl <- eqSIx (six @i) sh' -> gN
        _ -> zeroRawNode (six @i)
      repl = Map.singleton nm (RawNodeDyn (six @i) xNode)
      pOut = substInputNode repl pOut0
      barX = substInputNode repl barX0
   in (rawNodeToTab pOut, rawNodeToTab barX)

-- | Vector-Jacobian product @(f(x), J_f(x)^T * dy)@ for any pure Tensor DSL
-- function @f :: Tab i (Expr a) -> Tab j (Expr a)@.
vjp ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  Tab j (Expr a) ->
  (Tab j (Expr a), Tab i (Expr a))
vjp = vjpWith defaultADConfig

vjpScalarWith ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Expr a ->
  (Expr a, Tab i (Expr a))
vjpScalarWith cfg f x dy =
  let (pTab, gTab) = vjpWith cfg (\t -> forIx @IxUnit (\_ -> f t)) x (forIx @IxUnit (\_ -> dy))
   in (pTab ! IxUnit, gTab)

vjpScalar ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Expr a ->
  (Expr a, Tab i (Expr a))
vjpScalar = vjpScalarWith defaultADConfig

-- | Value and gradient @(f(x), nabla f(x))@ with custom 'ADConfig'.
valueAndGradWith ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  (Expr a, Tab i (Expr a))
valueAndGradWith cfg f x = vjpScalarWith cfg f x 1

-- | Value and gradient @(f(x), nabla f(x))@ of a pure scalar-valued tensor function.
valueAndGrad ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  (Expr a, Tab i (Expr a))
valueAndGrad = valueAndGradWith defaultADConfig

-- | Gradient @nabla f(x)@ with custom 'ADConfig'.
gradWith ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  ADConfig ->
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
gradWith cfg f x = snd (valueAndGradWith cfg f x)

-- | Gradient @nabla f(x)@ of a pure scalar-valued tensor function.
-- Output is an ordinary @Tab i (Expr a)@, composing freely with 'jvp', 'grad',
-- 'forwardLaplacian', and 'ihvp'!
grad ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a)
grad = gradWith defaultADConfig

-- | Scalar-to-scalar reverse-mode derivative @f'(x)@.
gradScalar ::
  forall a.
  (TensorScalar a, Floating a, Show a) =>
  (Expr a -> Expr a) ->
  Expr a ->
  Expr a
gradScalar f x =
  grad (\t -> f (t ! IxUnit)) (forIx @IxUnit (\_ -> x)) ! IxUnit

-- | Two-argument reverse-mode VJP @(f(x, y), (bar_x, bar_y))@.
vjp2 ::
  forall i j k a.
  (IxSet i, IxSet j, IxSet k, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a) -> Tab k (Expr a)) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  Tab k (Expr a) ->
  (Tab k (Expr a), (Tab i (Expr a), Tab j (Expr a)))
vjp2 f (x, y) dy =
  let xNode = buildNode (materialize x)
      yNode = buildNode (materialize y)
      dyNode = buildNode (materialize dy)
      used = concatMap collectInputNamesNode [xNode] <> concatMap collectInputNamesNode [yNode] <> collectInputNamesNode dyNode
      nmX = freshADInputName "__ad_rev0" used
      nmY = freshADInputName "__ad_rev1" (nmX : used)
      rawOut = buildNode (materialize (f (inputTab @i @a nmX) (inputTab @j @a nmY)))
      (pOut0, grads0) = vjpNodeWith defaultADConfig rawOut dyNode
      getG :: forall sh. Text.Text -> SIx sh -> RawNode sh a
      getG nm sh = case Map.lookup nm grads0 of
        Just (RawNodeDyn sh' gN) | Just Refl <- eqSIx sh sh' -> gN
        _ -> zeroRawNode sh
      repl = Map.fromList [(nmX, RawNodeDyn (six @i) xNode), (nmY, RawNodeDyn (six @j) yNode)]
   in ( rawNodeToTab (substInputNode repl pOut0),
        ( rawNodeToTab (substInputNode repl (getG nmX (six @i))),
          rawNodeToTab (substInputNode repl (getG nmY (six @j)))
        )
      )

-- | Two-argument scalar-output gradient @(dL/dx, dL/dy)@.
grad2 ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab j (Expr a) ->
  (Tab i (Expr a), Tab j (Expr a))
grad2 f x y =
  snd (vjp2 (\a b -> forIx @IxUnit (\_ -> f a b)) (x, y) (forIx @IxUnit (\_ -> 1)))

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
