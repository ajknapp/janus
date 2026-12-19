{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Scoped-node lifting and local-@STRef@/@MTab@ β-inlining for @Janus.Tensor@.
--
-- Lifts any non-closed nested 'RawNode's (e.g., 'NAssocScan', 'NScan',
-- 'NFor', 'NReindex', 'NAnnotate' capturing an enclosing index variable) into
-- closed batched nodes, and β-inlines any 'NFor' inside 'ERunSTScalar'/'NRunST'
-- that captures local 'EReadSTRef'/'EReadMTab'.
--
-- All passes share closed-node, 'STMultiCall', and per-scope 'RawExpr' memo
-- tables so deep expression/node diamonds stay strictly @O(|DAG|)@.
module Janus.Tensor.Compile.Lift
  ( Lifted (..),
    liftScopedNodes,
    liftScopedNodesW,
    liftScopedNodesMulti,
  )
where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import Data.Functor.Identity (Identity (..))
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.DagWalk
  ( DagFoldAlg (..),
    DagRec,
    ExprSummary (..),
    ExprSummaryCache,
    ScopeOps (..),
    analyzeExprSummaryCached,
    analyzeNodeSummaryCached,
    emptyExprSummaryCache,
    recExpr,
    recIx,
    recNode,
    runMemoDagNode,
    traverseAccStmtChildrenOps,
    traverseExprChildrenOps,
    traverseHNodeArgs,
    traverseIxExprs,
    traverseNodeChildrenOps,
    traverseSTStmtChildrenOps,
    withExtendedScope,
    withSTBlockScope,
  )
import Janus.Tensor.Compile.Optic (preserveRematAttr, simplifyApplyIso)
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    S (..),
    Scope,
    VarRole (..),
    binderExt,
    dExtTrans,
    emptyScope,
    nameId,
    nameOf,
    sinkName,
    withDistinctExt,
    withFresh,
    pattern Binder,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    HExprArgs (..),
    HNodeArgs (..),
    KernelCall (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    SomeRawNode (..),
    mkAnnotateNode,
    mkFor,
    mkGuardedAffine,
    mkIndex,
    mkIterate,
    mkLet,
    mkReadSTRef,
    mkReduce,
    mkReindex,
    mkRunST,
    mkRunSTOut,
    mkRunSTScalar,
    mkSTMultiCall,
    mkScan,
    mkScatter,
    nodeIsClosed,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
    sinkClosedExpr,
    sinkClosedNode,
    sinkNode,
    tryCloseNode,
  )
import Janus.Tensor.Index (IxIso (..), IxKind (IxProd), IxMorph (..), SIx (..), eqSIx, morphDst)
import Janus.Tensor.Subst
  ( Sub,
    addSubstIx,
    emptyVoidSub,
    extendSubSubstIx,
    extendSubSubstSc,
    idSub,
    sinkSub,
    substExpr,
    substSingleIx,
  )
import Unsafe.Coerce (unsafeCoerce)

-- | Kiselyov-style typed witness attesting that a closed 'RawNode' has passed
-- through 'liftScopedNodes' (no unlifted local-ST or open-index nodes remain).
newtype Lifted i a = Lifted {unLifted :: RawNode VoidS i a}

data LiftedNodeBox (n :: S) where
  LiftedNodeBox :: (TensorScalar b) => !(SIx j) -> !(RawNode n j b) -> LiftedNodeBox n

data AnyExprBox where
  AnyExprBox :: (TensorScalar b) => !(RawExpr m b) -> AnyExprBox

data CachedSTStmts where
  CachedSTStmts :: ![STStmt l] -> CachedSTStmts

data LiftState = LiftState
  { lsNodes :: !(Map.Map Digest (LiftedNodeBox VoidS)),
    lsMultiCalls :: !(Map.Map Digest CachedSTStmts),
    lsScopeExprs :: !(Map.Map Digest AnyExprBox),
    lsSummary :: !ExprSummaryCache
  }

emptyLiftState :: LiftState
emptyLiftState = LiftState Map.empty Map.empty Map.empty emptyExprSummaryCache

withFreshExprCache :: State LiftState a -> State LiftState a
withFreshExprCache act = do
  saved <- gets lsScopeExprs
  modify' (\st -> st {lsScopeExprs = Map.empty})
  res <- act
  modify' (\st -> st {lsScopeExprs = saved})
  pure res

memoExprInScope ::
  forall n c.
  (TensorScalar c) =>
  RawExpr n c ->
  State LiftState (RawExpr n c) ->
  State LiftState (RawExpr n c)
memoExprInScope expr compute = do
  let dig = rawExprDigest expr
  mHit <- gets (Map.lookup dig . lsScopeExprs)
  case mHit of
    Just (AnyExprBox (e' :: RawExpr m b))
      | Just Refl <- eqT @c @b -> pure (unsafeCoerce e')
    _ -> do
      res <- compute
      modify' (\st -> st {lsScopeExprs = Map.insert dig (AnyExprBox res) (lsScopeExprs st)})
      pure res

data SomeSIxName (n :: S) where
  SomeSIxName :: !(SIx i) -> !(Name IxR n) -> SomeSIxName n

sinkScopeList :: (DExt n l) => [SomeSIxName n] -> [SomeSIxName l]
sinkScopeList = map (\(SomeSIxName sh nm) -> SomeSIxName sh (sinkName nm))

-- | Lift a single closed node and return a 'Lifted' witness.
liftScopedNodesW :: (TensorScalar a) => RawNode VoidS i a -> Lifted i a
liftScopedNodesW = Lifted . liftScopedNodes
{-# INLINE liftScopedNodesW #-}

-- | Lift scoped nodes across multiple output roots while sharing a single
-- memoization state for both the local-ST inlining and lifting phases.
liftScopedNodesMulti :: [SomeRawNode] -> [SomeRawNode]
liftScopedNodesMulti roots0
  | not (any (\(SomeRawNode n) -> needsLiftOrInline n) roots0) = roots0
  | otherwise =
      let roots1 =
            evalState
              (mapM (\(SomeRawNode n) -> SomeRawNode <$> inlineSTRefNodesClosedM n) roots0)
              emptyLiftState
       in evalState
            (mapM (\(SomeRawNode n) -> SomeRawNode <$> liftClosedM n) roots1)
            emptyLiftState

-- | Lift any non-closed nested 'RawNode's into closed batched nodes and
-- β-inline any 'NFor' inside 'ERunSTScalar'/'NRunST' that captures local
-- 'EReadSTRef'/'EReadMTab'.
liftScopedNodes :: forall i a. (TensorScalar a) => RawNode VoidS i a -> RawNode VoidS i a
liftScopedNodes root0 =
  case liftScopedNodesMulti [SomeRawNode root0] of
    [SomeRawNode (n' :: RawNode VoidS i' a')]
      | Just Refl <- eqT @a @a',
        Just Refl <- eqSIx (rawNodeShape root0) (rawNodeShape n') ->
          n'
    _ -> root0

--------------------------------------------------------------------------------
-- Fast O(|V|+|E|) Pre-Check & Summary Helpers
--------------------------------------------------------------------------------

queryExprSummary :: RawExpr n b -> State LiftState ExprSummary
queryExprSummary e = do
  cache <- gets lsSummary
  let (s, cache') = analyzeExprSummaryCached Map.empty cache e
  modify' (\st -> st {lsSummary = cache'})
  pure s

queryNodeSummary :: RawNode n j b -> State LiftState ExprSummary
queryNodeSummary n = do
  cache <- gets lsSummary
  let (s, cache') = analyzeNodeSummaryCached Map.empty cache n
  modify' (\st -> st {lsSummary = cache'})
  pure s

nodeUsesLocalSTCached :: RawNode n j b -> State LiftState Bool
nodeUsesLocalSTCached node
  | nodeIsClosed node = pure False
  | otherwise = case node of
      NFor _ _ _ body -> do
        s <- queryExprSummary body
        pure (not (IS.null (esReadRefs s)) || not (IS.null (esReadMTabs s)))
      NReindex _ _ inner -> nodeUsesLocalSTCached inner
      NAnnotate _ _ inner -> nodeUsesLocalSTCached inner
      _ -> pure False

-- Guaranteed O(|V|+|E|) memoized pre-check via DagWalk.runMemoDagNode.
needsLiftOrInline :: RawNode VoidS j b -> Bool
needsLiftOrInline = runIdentity . runMemoDagNode id alg ()
  where
    alg :: forall s m. (Monad m) => DagFoldAlg s () Bool m
    alg =
      DagFoldAlg
        { dfNode = \rec () n -> case n of
            NInput {} -> pure False
            NFor _ _ _ body -> recExpr rec () body
            NReindex _ _ inner -> recNode rec () inner
            NScatter _ _ _ _ _ ix val -> (||) <$> recIx rec () ix <*> recExpr rec () val
            NRunAccum _ _ _ (AccumProgram stms) -> or <$> mapM (goAcc rec) stms
            NRunST _ _ (STProgram stms _) -> or <$> mapM (goST rec) stms
            NRunSTOut _ (STMultiCall _ stms _) _ -> or <$> mapM (goST rec) stms
            NScan _ _ initE xs _ _ stepE -> do
              a <- recExpr rec () initE
              b <- recNode rec () xs
              c <- recExpr rec () stepE
              pure (a || b || c)
            NAssocScan _ _ _ xs -> recNode rec () xs
            NContract _ _ spec -> or <$> mapM (\(ContractOperand op _) -> recNode rec () op) (csOperands spec)
            NKernelPrim _ call _ -> goHN rec (kcArgs call)
            NIterate _ _ ctxs _ _ initN stepBody -> do
              a <- goHN rec ctxs
              b <- recNode rec () initN
              c <- recNode rec () stepBody
              pure (a || b || c)
            NAnnotate _ _ inner -> recNode rec () inner,
          dfIx = \rec () ix -> case ix of
            RIxPair a b -> (||) <$> recIx rec () a <*> recIx rec () b
            RIxFst p -> recIx rec () p
            RIxSnd p -> recIx rec () p
            RIxInL _ a -> recIx rec () a
            RIxInR _ b -> recIx rec () b
            RIxTag _ a -> recIx rec () a
            RIxUntag a -> recIx rec () a
            RIxApplyIso _ a -> recIx rec () a
            RIxApplyPrism _ a -> recIx rec () a
            RIxFromOrd _ e -> recExpr rec () e
            _ -> pure False,
          dfExpr = \rec () e -> case e of
            EIndex _ target ix ->
              if not (nodeIsClosed target)
                then pure True
                else (||) <$> recIx rec () ix <*> recNode rec () target
            EOrd _ ix -> recIx rec () ix
            EUnOp _ _ x -> recExpr rec () x
            EBinOp _ _ x y -> (||) <$> recExpr rec () x <*> recExpr rec () y
            ECmp _ _ x y -> (||) <$> recExpr rec () x <*> recExpr rec () y
            ESelect _ c t f -> or <$> sequence [recExpr rec () c, recExpr rec () t, recExpr rec () f]
            EIf _ c t f -> or <$> sequence [recExpr rec () c, recExpr rec () t, recExpr rec () f]
            ELet _ _ r b -> (||) <$> recExpr rec () r <*> recExpr rec () b
            ECast _ x -> recExpr rec () x
            ERealPart _ x -> recExpr rec () x
            EImagPart _ x -> recExpr rec () x
            EMkComplex _ r im -> (||) <$> recExpr rec () r <*> recExpr rec () im
            EReduce _ _ _ _ b -> recExpr rec () b
            EScalarPrim _ _ args -> goHE rec args
            EAnnotate _ _ x -> recExpr rec () x
            EReadMTab _ _ _ ix -> recIx rec () ix
            ERunSTScalar _ (STProgram stms (RawExprS res)) -> do
              b1 <- or <$> mapM (goST rec) stms
              b2 <- recExpr rec () res
              pure (b1 || b2)
            EGuardedAffine _ _ ix _ b -> (||) <$> recIx rec () ix <*> recExpr rec () b
            _ -> pure False
        }
    goHN :: forall s m n specs. (Monad m) => DagRec s () Bool m -> HNodeArgs n specs -> m Bool
    goHN _ HNNil = pure False
    goHN rec (HNCons x rs) = (||) <$> recNode rec () x <*> goHN rec rs
    goHE :: forall s m n ts. (Monad m) => DagRec s () Bool m -> HExprArgs n ts -> m Bool
    goHE _ HANil = pure False
    goHE rec (HACons e rs) = (||) <$> recExpr rec () e <*> goHE rec rs
    goAcc :: forall s m n k c. (Monad m) => DagRec s () Bool m -> AccumStmt n k c -> m Bool
    goAcc rec = \case
      AccumWrite ix v -> (||) <$> recIx rec () ix <*> recExpr rec () v
      AccumParFor _ _ bd -> or <$> mapM (goAcc rec) bd
      AccumWhen c bd -> (||) <$> recExpr rec () c <*> (or <$> mapM (goAcc rec) bd)
    goST :: forall s m n. (Monad m) => DagRec s () Bool m -> STStmt n -> m Bool
    goST rec = \case
      STNewRef _ e -> recExpr rec () e
      STWriteRef _ e -> recExpr rec () e
      STNewMTab _ _ initN -> recNode rec () initN
      STWriteMTab _ _ ix e -> (||) <$> recIx rec () ix <*> recExpr rec () e
      STAtomicAddMTab _ _ ix e -> (||) <$> recIx rec () ix <*> recExpr rec () e
      STFor _ _ bd -> or <$> mapM (goST rec) bd
      STParFor _ _ bd -> or <$> mapM (goST rec) bd
      STWhile c bd -> (||) <$> recExpr rec () c <*> (or <$> mapM (goST rec) bd)
      STWhen c bd -> (||) <$> recExpr rec () c <*> (or <$> mapM (goST rec) bd)
      STReduce _ _ _ bd _ -> recExpr rec () bd
      STContractUpdate _ _ sA sB sC _ ->
        or <$> mapM (recExpr rec ()) (concatMap (\sl -> [smsRowOff sl, smsColOff sl, smsRows sl, smsCols sl, smsRowStride sl]) [sA, sB, sC])

--------------------------------------------------------------------------------
-- Shared STMultiCall Caching Helper
--------------------------------------------------------------------------------

rewriteClosedSTMultiCall ::
  forall outs.
  (forall l. (Distinct l) => Scope l -> [STStmt l] -> State LiftState [STStmt l]) ->
  STMultiCall VoidS outs ->
  State LiftState (STMultiCall VoidS outs)
rewriteClosedSTMultiCall goStms (STMultiCall callDig stms outs) = do
  mHit <- gets (Map.lookup callDig . lsMultiCalls)
  case mHit of
    Just (CachedSTStmts cachedStms) ->
      pure (mkSTMultiCall (unsafeCoerce cachedStms) outs)
    Nothing ->
      withSTBlockScope emptyScope stms $ \scL -> do
        stms' <- withFreshExprCache (goStms scL stms)
        modify' (\st -> st {lsMultiCalls = Map.insert callDig (CachedSTStmts stms') (lsMultiCalls st)})
        pure (mkSTMultiCall stms' outs)

--------------------------------------------------------------------------------
-- Step 1: β-inline EIndex whose target captures local STRef/MTab
--------------------------------------------------------------------------------

inlineSTRefNodesClosedM ::
  forall j b.
  (TensorScalar b) =>
  RawNode VoidS j b ->
  State LiftState (RawNode VoidS j b)
inlineSTRefNodesClosedM node = do
  let dig = rawNodeDigest node
      sh0 = rawNodeShape node
  mHit <- gets (Map.lookup dig . lsNodes)
  case mHit of
    Just (LiftedNodeBox sh' (n' :: RawNode VoidS j' b'))
      | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
    _ -> do
      res <- withFreshExprCache $ case node of
        NRunSTOut _ call outIdx ->
          mkRunSTOut <$> rewriteClosedSTMultiCall (\scL -> mapM (inlineSTM scL)) call <*> pure outIdx
        _ -> inlineNodeWork emptyScope node
      modify' (\st -> st {lsNodes = Map.insert dig (LiftedNodeBox sh0 res) (lsNodes st)})
      pure res

inlineNodeM ::
  forall n j b.
  (Distinct n, TensorScalar b) =>
  Scope n ->
  RawNode n j b ->
  State LiftState (RawNode n j b)
inlineNodeM sc node = case tryCloseNode node of
  Just closed -> sinkClosedNode <$> inlineSTRefNodesClosedM closed
  Nothing -> withFreshExprCache (inlineNodeWork sc node)

inlineOps :: ScopeOps (State LiftState)
inlineOps =
  ScopeOps
    { soExpr = inlineExprM,
      soNode = inlineNodeM,
      soIx = \sc -> traverseIxExprs (inlineExprM sc),
      soSTStmts = \sc -> mapM (inlineSTM sc),
      soAccStmts = \sc -> mapM (inlineAccM sc)
    }

inlineSTM :: (Distinct n) => Scope n -> STStmt n -> State LiftState (STStmt n)
inlineSTM sc = \case
  STFor sh b bd ->
    STFor sh b <$> withExtendedScope sc b (\sc' -> withFreshExprCache (mapM (inlineSTM sc') bd))
  STParFor sh b bd ->
    STParFor sh b <$> withExtendedScope sc b (\sc' -> withFreshExprCache (mapM (inlineSTM sc') bd))
  STReduce m sh b bd r ->
    (\bd' -> STReduce m sh b bd' r) <$> withExtendedScope sc b (\sc' -> withFreshExprCache (inlineExprM sc' bd))
  other -> traverseSTStmtChildrenOps inlineOps sc other

inlineAccM :: (Distinct n, TensorScalar c) => Scope n -> AccumStmt n k c -> State LiftState (AccumStmt n k c)
inlineAccM sc = \case
  AccumParFor sh b bd ->
    AccumParFor sh b <$> withExtendedScope sc b (\sc' -> withFreshExprCache (mapM (inlineAccM sc') bd))
  other -> traverseAccStmtChildrenOps inlineOps sc other

inlineNodeWork ::
  forall n j b.
  (Distinct n, TensorScalar b) =>
  Scope n ->
  RawNode n j b ->
  State LiftState (RawNode n j b)
inlineNodeWork sc = \case
  NIterate _ steps ctxs st diag initN stepBody ->
    mkIterate steps
      <$> traverseHNodeArgs (inlineNodeM sc) ctxs
      <*> pure st
      <*> pure diag
      <*> inlineNodeM sc initN
      <*> inlineSTRefNodesClosedM stepBody
  other -> traverseNodeChildrenOps inlineOps sc other

inlineExprM ::
  forall n c.
  (Distinct n, TensorScalar c) =>
  Scope n ->
  RawExpr n c ->
  State LiftState (RawExpr n c)
inlineExprM sc expr = memoExprInScope expr $ case expr of
  EIndex _ target ix -> do
    ix' <- traverseIxExprs (inlineExprM sc) ix
    usesST <- nodeUsesLocalSTCached target
    if usesST
      then inlineTargetST sc target ix'
      else mkIndex <$> inlineNodeM sc target <*> pure ix'
  ELet _ b r bd ->
    mkLet b <$> inlineExprM sc r <*> withExtendedScope sc b (\sc' -> withFreshExprCache (inlineExprM sc' bd))
  EReduce _ m s b bd ->
    mkReduce m s b <$> withExtendedScope sc b (\sc' -> withFreshExprCache (inlineExprM sc' bd))
  EGuardedAffine _ aff ix b bd ->
    mkGuardedAffine aff
      <$> traverseIxExprs (inlineExprM sc) ix
      <*> pure b
      <*> withExtendedScope sc b (\sc' -> withFreshExprCache (inlineExprM sc' bd))
  ERunSTScalar _ (STProgram stms (RawExprS res)) ->
    withSTBlockScope sc stms $ \scL ->
      withFreshExprCache $
        (\s' r' -> mkRunSTScalar (STProgram s' (RawExprS r')))
          <$> mapM (inlineSTM scL) stms
          <*> inlineExprM scL res
  other -> traverseExprChildrenOps inlineOps sc other
  where
    inlineTargetST :: forall m k. (Distinct m) => Scope m -> RawNode m k c -> RawIx m k -> State LiftState (RawExpr m c)
    inlineTargetST scM tgt ix = case tgt of
      NFor _ _ b body ->
        withFreshExprCache (inlineExprM scM (substSingleIx scM b ix body))
      NAnnotate _ _ inner -> inlineTargetST scM inner ix
      NReindex _ (MorphIso iso) inner -> inlineTargetST scM inner (simplifyApplyIso iso ix)
      NReindex _ (MorphPrism pr) inner -> inlineTargetST scM inner (RIxApplyPrism pr ix)
      NReindex _ (MorphAffine aff) inner ->
        withFresh scM $ \bDv scDv ->
          withDistinctExt (binderExt bDv) $
            mkGuardedAffine aff ix bDv <$> inlineTargetST scDv (sinkNode inner) (RIxVar (nameOf bDv) (rawNodeShape inner))
      _ -> mkIndex <$> inlineNodeM scM tgt <*> pure ix

--------------------------------------------------------------------------------
-- Step 2: Lift nested nodes capturing outer index variables into batched nodes
--------------------------------------------------------------------------------

liftClosedM ::
  forall j b.
  (TensorScalar b) =>
  RawNode VoidS j b ->
  State LiftState (RawNode VoidS j b)
liftClosedM node = do
  let dig = rawNodeDigest node
      sh0 = rawNodeShape node
  mHit <- gets (Map.lookup dig . lsNodes)
  case mHit of
    Just (LiftedNodeBox sh' (n' :: RawNode VoidS j' b'))
      | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
    _ -> do
      res <- withFreshExprCache $ case node of
        NRunSTOut _ call outIdx ->
          mkRunSTOut <$> rewriteClosedSTMultiCall (\scL -> mapM (liftSTM scL [])) call <*> pure outIdx
        _ -> liftNodeWork emptyScope [] node
      modify' (\st -> st {lsNodes = Map.insert dig (LiftedNodeBox sh0 res) (lsNodes st)})
      pure res

liftNodeM ::
  forall n j b.
  (Distinct n, TensorScalar b) =>
  Scope n ->
  [SomeSIxName n] ->
  RawNode n j b ->
  State LiftState (RawNode n j b)
liftNodeM sc env node = case tryCloseNode node of
  Just closed -> sinkClosedNode <$> liftClosedM closed
  Nothing -> withFreshExprCache (liftNodeWork sc env node)

liftOpsFor :: forall m. [SomeSIxName m] -> ScopeOps (State LiftState)
liftOpsFor env0 =
  -- NOTE: ScopeOps is used ONLY on binder-free constructors (same scope m as env0),
  -- so unsafeCoerce env0 is statically guaranteed to be identity!
  ScopeOps
    { soExpr = \sc e -> liftExprM sc (unsafeCoerce env0) e,
      soNode = \sc nd -> liftNodeM sc (unsafeCoerce env0) nd,
      soIx = \sc -> traverseIxExprs (\e -> liftExprM sc (unsafeCoerce env0) e),
      soSTStmts = \sc -> mapM (liftSTM sc (unsafeCoerce env0)),
      soAccStmts = \sc -> mapM (liftAccM sc (unsafeCoerce env0))
    }

liftNodeWork ::
  forall n j b.
  (Distinct n, TensorScalar b) =>
  Scope n ->
  [SomeSIxName n] ->
  RawNode n j b ->
  State LiftState (RawNode n j b)
liftNodeWork sc env = \case
  NFor _ sh b@(Binder _) body ->
    withExtendedScope sc b $ \sc' ->
      withFreshExprCache $
        mkFor sh b <$> liftExprM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env) body
  NScatter _ cm si sj b@(Binder _) ix val ->
    withExtendedScope sc b $ \sc' ->
      withFreshExprCache $ do
        let env' = SomeSIxName sj (nameOf b) : sinkScopeList env
        mkScatter cm si sj b <$> traverseIxExprs (liftExprM sc' env') ix <*> liftExprM sc' env' val
  NRunST _ sh (STProgram stms outId) ->
    withSTBlockScope sc stms $ \scL ->
      withFreshExprCache $
        mkRunST sh . (`STProgram` outId) <$> mapM (liftSTM scL (sinkScopeList env)) stms
  NRunSTOut _ (STMultiCall _ stms outs) outIdx ->
    withSTBlockScope sc stms $ \scL ->
      withFreshExprCache $ do
        stms' <- mapM (liftSTM scL (sinkScopeList env)) stms
        pure (mkRunSTOut (mkSTMultiCall stms' outs) outIdx)
  NScan _ sh initE xs bC@(Binder _) bX@(Binder _) stepE -> do
    initE' <- liftExprM sc env initE
    xs' <- liftNodeM sc env xs
    stepE' <-
      withExtendedScope sc bC $ \sc1 ->
        withExtendedScope sc1 bX $ \sc2 ->
          withFreshExprCache $
            case dExtTrans (binderExt bC) (binderExt bX) of
              Ext -> liftExprM sc2 (sinkScopeList env) stepE
    pure (mkScan sh initE' xs' bC bX stepE')
  NIterate _ steps ctxs st diag initN stepBody ->
    mkIterate steps
      <$> traverseHNodeArgs (liftNodeM sc env) ctxs
      <*> pure st
      <*> pure diag
      <*> liftNodeM sc env initN
      <*> liftClosedM stepBody
  other -> traverseNodeChildrenOps (liftOpsFor env) sc other

liftAccM ::
  (Distinct n, TensorScalar c) =>
  Scope n ->
  [SomeSIxName n] ->
  AccumStmt n k c ->
  State LiftState (AccumStmt n k c)
liftAccM sc env = \case
  AccumParFor sh b@(Binder _) bd ->
    withExtendedScope sc b $ \sc' ->
      withFreshExprCache $
        AccumParFor sh b <$> mapM (liftAccM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env)) bd
  other -> traverseAccStmtChildrenOps (liftOpsFor env) sc other

liftSTM ::
  forall n.
  (Distinct n) =>
  Scope n ->
  [SomeSIxName n] ->
  STStmt n ->
  State LiftState (STStmt n)
liftSTM sc env = \case
  STFor sh b@(Binder _) bd ->
    withExtendedScope sc b $ \sc' ->
      withFreshExprCache $
        STFor sh b <$> mapM (liftSTM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env)) bd
  STParFor sh b@(Binder _) bd ->
    withExtendedScope sc b $ \sc' ->
      withFreshExprCache $
        STParFor sh b <$> mapM (liftSTM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env)) bd
  STReduce m sh b@(Binder _) bd r ->
    withExtendedScope sc b $ \sc' ->
      withFreshExprCache $
        STReduce m sh b <$> liftExprM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env) bd <*> pure r
  other -> traverseSTStmtChildrenOps (liftOpsFor env) sc other

liftExprM ::
  forall n c.
  (Distinct n, TensorScalar c) =>
  Scope n ->
  [SomeSIxName n] ->
  RawExpr n c ->
  State LiftState (RawExpr n c)
liftExprM sc env expr = memoExprInScope expr $ case expr of
  EIndex _ target ix -> do
    ix' <- traverseIxExprs (liftExprM sc env) ix
    targetSum <- queryNodeSummary target
    let freeVs = esFreeIx targetSum
        capturing = [b | b@(SomeSIxName _ nm) <- env, IS.member (nameId nm) freeVs]
    case capturing of
      [] -> mkIndex <$> liftNodeM sc [] target <*> pure ix'
      _ -> liftIndexedTargetM sc env capturing target ix'
  ELet _ b@(Binder _) r bd ->
    mkLet b
      <$> liftExprM sc env r
      <*> withExtendedScope sc b (\sc' -> withFreshExprCache (liftExprM sc' (sinkScopeList env) bd))
  EReduce _ m s b@(Binder _) bd ->
    withExtendedScope sc b $ \sc' ->
      withFreshExprCache $
        mkReduce m s b <$> liftExprM sc' (SomeSIxName s (nameOf b) : sinkScopeList env) bd
  ERunSTScalar _ (STProgram stms (RawExprS res)) ->
    withSTBlockScope sc stms $ \scL ->
      withFreshExprCache $ do
        let envL = sinkScopeList env
        mkRunSTScalar <$> (STProgram <$> mapM (liftSTM scL envL) stms <*> (RawExprS <$> liftExprM scL envL res))
  EGuardedAffine _ aff ix b@(Binder _) bd -> do
    ix' <- traverseIxExprs (liftExprM sc env) ix
    bd' <-
      withExtendedScope sc b $ \sc' ->
        withFreshExprCache $
          liftExprM sc' (SomeSIxName (morphDst (MorphAffine aff)) (nameOf b) : sinkScopeList env) bd
    pure (mkGuardedAffine aff ix' b bd')
  other -> traverseExprChildrenOps (liftOpsFor env) sc other

liftIndexedTargetM ::
  forall n k c.
  (Distinct n, TensorScalar c) =>
  Scope n ->
  [SomeSIxName n] ->
  [SomeSIxName n] ->
  RawNode n k c ->
  RawIx n k ->
  State LiftState (RawExpr n c)
liftIndexedTargetM sc _ [] target ix = mkIndex <$> liftNodeM sc [] target <*> pure ix
liftIndexedTargetM sc fullEnv (SomeSIxName shB nmB : restCap) target ix = do
  mLifted <- liftNodeOverOneM sc shB nmB target
  case mLifted of
    Just lifted2D ->
      let restEnv = filter (\(SomeSIxName _ nm) -> nameId nm /= nameId nmB) fullEnv
       in liftIndexedTargetM sc restEnv restCap lifted2D (RIxPair (RIxVar nmB shB) ix)
    Nothing ->
      mkIndex <$> liftNodeM sc fullEnv target <*> pure ix

-- | Lift a single node over one enclosing index variable @nmB@ of shape @shB@.
-- Returns 'Nothing' when an operand captures @nmB@ and cannot be lifted, so we
-- never emit a broken 'NRunST' with a free @nmB@.
liftNodeOverOneM ::
  forall n bIx k c.
  (Distinct n, TensorScalar c) =>
  Scope n ->
  SIx bIx ->
  Name IxR n ->
  RawNode n k c ->
  State LiftState (Maybe (RawNode n (IxProd bIx k) c))
liftNodeOverOneM sc shB nmB target = case target of
  NFor _ shC bC@(Binder _) body ->
    let pSh = SIxProd shB shC
     in pure $ Just $ withFresh sc $ \bP scP ->
          let bIxE = RIxFst (RIxVar (nameOf bP) pSh)
              cIxE = RIxSnd (RIxVar (nameOf bP) pSh)
              sub0 = addSubstIx nmB bIxE (sinkSub (idSub :: Sub n n))
              sub1 = extendSubSubstIx bC cIxE sub0
              body' = substExpr scP sub1 body
           in mkFor pSh bP body'
  NAnnotate _ attrs inner -> do
    mLifted <- liftNodeOverOneM sc shB nmB inner
    pure $ fmap (\lifted -> maybe lifted (`mkAnnotateNode` lifted) (preserveRematAttr attrs)) mLifted
  NReindex _ (MorphIso iso) inner -> do
    mInnerL <- liftNodeOverOneM sc shB nmB inner
    pure (mkReindex (MorphIso (IsoProd (IsoRefl shB) iso)) <$> mInnerL)
  NAssocScan _ mon shC xs -> do
    mXsL <- liftScanOperandM sc shB nmB xs
    pure $ case mXsL of
      Nothing -> Nothing
      Just xsL ->
        Just $
          buildLiftedScanST
            sc
            shB
            shC
            xsL
            (\_ _ -> sinkClosedExpr (msEmpty mon))
            (\scT _ accRefT elemExpr ->
              case mon of
                MonoidSpec {msLhsBinder = bL, msRhsBinder = bR, msCombine = combE} ->
                  let s1 = extendSubSubstSc bL (mkReadSTRef @c accRefT) emptyVoidSub
                      s2 = extendSubSubstSc bR elemExpr s1
                   in substExpr scT s2 combE
            )
  NScan _ shC initE xs bC@(Binder _) bX@(Binder _) stepE -> do
    mXsL <- liftScanOperandM sc shB nmB xs
    pure $ case mXsL of
      Nothing -> Nothing
      Just xsL ->
        Just $
          buildLiftedScanST
            sc
            shB
            shC
            xsL
            (\scB bIxE ->
              substExpr scB (addSubstIx nmB bIxE (sinkSub (idSub :: Sub n n))) initE
            )
            (\scT bIxT accRefT elemExpr ->
              let subT = addSubstIx nmB bIxT (sinkSub (idSub :: Sub n n))
                  s1 = extendSubSubstSc bC (mkReadSTRef @c accRefT) subT
                  s2 = extendSubSubstSc bX elemExpr s1
               in substExpr scT s2 stepE
            )
  _ -> pure Nothing

-- | Lift the sequence operand of 'NAssocScan'/'NScan' over @nmB@. If @xs@ does
-- not mention @nmB@, broadcast it over @shB@; if @xs@ mentions @nmB@ and
-- cannot itself be lifted, fail cleanly with 'Nothing'.
liftScanOperandM ::
  forall n bIx k c.
  (Distinct n, TensorScalar c) =>
  Scope n ->
  SIx bIx ->
  Name IxR n ->
  RawNode n k c ->
  State LiftState (Maybe (RawNode n (IxProd bIx k) c))
liftScanOperandM sc shB nmB xs = do
  mLifted <- liftNodeOverOneM sc shB nmB xs
  case mLifted of
    Just l -> pure (Just l)
    Nothing -> do
      xsSum <- queryNodeSummary xs
      if IS.member (nameId nmB) (esFreeIx xsSum)
        then pure Nothing
        else
          let pSh = SIxProd shB (rawNodeShape xs)
           in pure $ Just $ withFresh sc $ \bP _ ->
                mkFor pSh bP (mkIndex (sinkNode xs) (RIxSnd (RIxVar (nameOf bP) pSh)))

-- | Shared batched-'NRunST' builder for both 'NAssocScan' and 'NScan' lifting.
buildLiftedScanST ::
  forall n bIx k c.
  (Distinct n, TensorScalar c) =>
  Scope n ->
  SIx bIx ->
  SIx k ->
  RawNode n (IxProd bIx k) c ->
  (forall l. (Distinct l, DExt n l) => Scope l -> RawIx l bIx -> RawExpr l c) ->
  (forall l. (Distinct l, DExt n l) => Scope l -> RawIx l bIx -> Name RefR l -> RawExpr l c -> RawExpr l c) ->
  RawNode n (IxProd bIx k) c
buildLiftedScanST sc shB shC xsL mkInitAt mkStepAt =
  let pSh = SIxProd shB shC
   in withFresh sc $ \bOut sc1 ->
        withFresh sc1 $ \bAcc sc2 ->
          let ext02 = dExtTrans (binderExt bOut) (binderExt bAcc)
           in case ext02 of
                Ext ->
                  let outTabNm = sinkName (nameOf bOut)
                      accRefNm = nameOf bAcc
                      initNode = withFresh sc2 $ \bInit scInit ->
                        case dExtTrans ext02 (binderExt bInit) of
                          Ext ->
                            let bIxI = RIxFst (RIxVar (nameOf bInit) pSh)
                             in mkFor pSh bInit (mkInitAt scInit bIxI)
                      stms =
                        [ STNewMTab outTabNm pSh initNode,
                          withFresh sc2 $ \bB (scB :: Scope lB) ->
                            let ext0B = dExtTrans ext02 (binderExt bB)
                             in case ext0B of
                                  Ext ->
                                    let bIxE = RIxVar (nameOf bB) shB
                                        accRefB = sinkName accRefNm
                                        outTabB = sinkName outTabNm :: Name MTabR lB
                                        xsLB = sinkNode xsL :: RawNode lB (IxProd bIx k) c
                                     in STParFor
                                          shB
                                          bB
                                          [ STNewRef accRefB (mkInitAt scB bIxE),
                                            withFresh scB $ \bT scT ->
                                              case dExtTrans ext0B (binderExt bT) of
                                                Ext ->
                                                  let bIxT = RIxVar (sinkName (nameOf bB)) shB
                                                      tIxT = RIxVar (nameOf bT) shC
                                                      accRefT = sinkName accRefB
                                                      outTabT = sinkName outTabB
                                                      xsLT = sinkNode xsLB
                                                      stepSub = mkStepAt scT bIxT accRefT (mkIndex xsLT (RIxPair bIxT tIxT))
                                                   in STFor
                                                        shC
                                                        bT
                                                        [ STWriteRef accRefT stepSub,
                                                          STWriteMTab outTabT pSh (RIxPair bIxT tIxT) (mkReadSTRef @c accRefT)
                                                        ]
                                          ]
                        ]
                   in mkRunST pSh (STProgram stms outTabNm)
