{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Pre-ILP IR canonicalization, algebraic sparse-contract lowering, and
-- symbolic-kernel contraction lowering for @Janus.Tensor@.
module Janus.Tensor.Compile.Canonicalize
  ( canonicalizeForILP,
    canonicalizeMultiForILP,
    lowerSymbolicKernelContracts,
    trySimplifySparseContract,
    isSymbolicKernelForNode,
  )
where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Monoid (Sum (..))
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Data.Word (Word32, Word64)
import GHC.TypeLits (SomeSymbol (..), someSymbolVal)
import GHC.TypeNats (SomeNat (..), someNatVal)
import Janus.Tensor.Algebra (SomeSemiring (..), StandardSR, TensorScalar (..))
import Janus.Tensor.Compile.DagWalk
  ( ExprSummary (..),
    ExprSummaryCache,
    ScopeOps (..),
    analyzeExprSummaryCached,
    emptyExprSummaryCache,
    traverseAccStmtChildrenOps,
    traverseExprChildrenOps,
    traverseHNodeArgs,
    traverseIxExprs,
    traverseNodeChildrenOps,
    traverseSTSliceExprs,
    traverseSTStmtChildrenOps,
    withExtendedScope,
    withSTBlockScope,
  )
import Janus.Tensor.Compile.Lift (liftScopedNodesMulti)
import Janus.Tensor.Compile.Optic
  ( absorbIsoOperand,
    inlineOpenIndex,
    preserveSemanticNodeAttrs,
    simplifyApplyIso,
    simplifyReindex,
  )
import Janus.Tensor.Compile.SparseIndex
  ( PureSparseKind (..),
    SomeRawIx (..),
    SymContractTerm (..),
    classifyPureSparseFor,
    distributeSparseAddInReduce,
    exprHasDimReducingConstraint,
    exprIsSpecSafe,
    flattenSIx,
    isPureSparseForNode,
    isSymbolicKernelFor,
    mkZeroExpr,
    rebuildProdSIx,
    rebuildShapeIx,
    simplifyReduceSparse,
    simplifySymbolicContractTerms,
    splitDensePlusDiagFor,
    splitFlatIx,
  )
import Janus.Tensor.Custom (ScalarPrimSpec (..))
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    S (..),
    Scope,
    binderExt,
    binderId,
    dExtTrans,
    emptyScope,
    nameOf,
    withFresh,
    pattern Binder,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest (..),
    Expr,
    HExprArgs (..),
    KernelCall (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    SomeRawNode (..),
    leviCivitaDimAttrKey,
    matchLeviCivitaPrim,
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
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
    mkLeviCivitaPrim,
    mkLit,
    mkMkComplex,
    mkOrd,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkRunAccum,
    mkRunST,
    mkRunSTOut,
    mkRunSTScalar,
    mkSTMultiCall,
    mkScalarPrim,
    mkScan,
    mkScatter,
    mkSelect,
    mkUnOp,
    nodeIsClosed,
    rawExprDigest,
    rawIxDigest,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    reifyMonoid,
    sinkClosedNode,
    sinkExpr,
    sinkIx,
    sinkNode,
    tryCloseNode,
  )
import Janus.Tensor.Index (DimSpec (..), IxIso (..), IxMorph (..), SIx (..), SomeSIx (..), eqSIx)
import Janus.Tensor.Subst
  ( alphaCanonMulti,
    emptyVoidSub,
    extendSubSubstIx,
    idSub,
    sinkSub,
    substExpr,
    substSingleIx,
  )
import Janus.Tensor.Types (lookupPrimAttr)
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- 1. Pre-ILP IR Canonicalization (`canonicalizeForILP`, `canonicalizeMultiForILP`)
--------------------------------------------------------------------------------

data FusedNodeBox (n :: S) where
  FusedNodeBox :: (TensorScalar b) => !(SIx j) -> !(RawNode n j b) -> FusedNodeBox n

data CanonExprBox (n :: S) where
  CanonExprBox :: (TensorScalar b) => !(RawExpr n b) -> CanonExprBox n

data AnyExprBox where
  AnyExprBox :: (TensorScalar b) => !(RawExpr m b) -> AnyExprBox

data CachedSTStmts where
  CachedSTStmts :: ![STStmt l] -> CachedSTStmts

data CanonState = CanonState
  { csNodes :: !(Map.Map Digest (FusedNodeBox VoidS)),
    csMultiCalls :: !(Map.Map Digest CachedSTStmts),
    csClosed :: !(Map.Map Digest Bool),
    csSummary :: !ExprSummaryCache
  }

canonicalizeForILP :: forall i a. (TensorScalar a) => RawNode VoidS i a -> RawNode VoidS i a
canonicalizeForILP root =
  case canonicalizeMultiForILP [SomeRawNode root] of
    [SomeRawNode (n' :: RawNode VoidS i' a')]
      | Just Refl <- eqT @a @a', Just Refl <- eqSIx (rawNodeShape root) (rawNodeShape n') -> n'
    _ -> root

canonicalizeMultiForILP :: [SomeRawNode] -> [SomeRawNode]
canonicalizeMultiForILP roots0 =
  let rootsLifted = liftScopedNodesMulti roots0
   in alphaCanonMulti $
        evalState
          (mapM (\(SomeRawNode n) -> SomeRawNode <$> goClosedNode n) rootsLifted)
          (CanonState Map.empty Map.empty Map.empty emptyExprSummaryCache)
  where
    queryExprSummary :: RawExpr n b -> State CanonState ExprSummary
    queryExprSummary expr = do
      cache <- gets csSummary
      let (s, cache') = analyzeExprSummaryCached Map.empty cache expr
      modify' (\st -> st {csSummary = cache'})
      pure s

    isSpecSafeNoMem :: ExprSummary -> Bool
    isSpecSafeNoMem s = not (esUnsafeSpec s) && not (esHasMemOrCtrl s)

    isClosedCached :: RawNode n j b -> State CanonState Bool
    isClosedCached n = do
      let dig = rawNodeDigest n
      mHit <- gets (Map.lookup dig . csClosed)
      case mHit of
        Just c -> pure c
        Nothing -> do
          let c = nodeIsClosed n
          modify' (\st -> st {csClosed = Map.insert dig c (csClosed st)})
          pure c

    goClosedSTMultiCall ::
      forall outs.
      STMultiCall VoidS outs ->
      State CanonState (STMultiCall VoidS outs)
    goClosedSTMultiCall (STMultiCall callDig stms outs) = do
      mHit <- gets (Map.lookup callDig . csMultiCalls)
      case mHit of
        Just (CachedSTStmts cachedStms) ->
          pure (mkSTMultiCall (unsafeCoerce cachedStms) outs)
        Nothing ->
          withSTBlockScope emptyScope stms $ \scL -> do
            stms' <- goSTList scL stms
            modify' (\st -> st {csMultiCalls = Map.insert callDig (CachedSTStmts stms') (csMultiCalls st)})
            pure (mkSTMultiCall stms' outs)

    goClosedNode :: forall j b. (TensorScalar b) => RawNode VoidS j b -> State CanonState (RawNode VoidS j b)
    goClosedNode node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig . csNodes)
      case mHit of
        Just (FusedNodeBox sh' (n' :: RawNode VoidS j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- case node of
            NRunSTOut _ call idx ->
              mkRunSTOut <$> goClosedSTMultiCall call <*> pure idx
            _ -> canonNode emptyScope node
          modify' (\st -> st {csNodes = Map.insert dig (FusedNodeBox sh0 res) (csNodes st)})
          pure res

    goNode :: forall n j b. (Distinct n, TensorScalar b) => Scope n -> RawNode n j b -> State CanonState (RawNode n j b)
    goNode sc node = case tryCloseNode node of
      Just closed -> sinkClosedNode <$> goClosedNode closed
      Nothing -> canonNode sc node

    canonNode :: forall n j b. (Distinct n, TensorScalar b) => Scope n -> RawNode n j b -> State CanonState (RawNode n j b)
    canonNode sc = \case
      n@(NInput {}) -> pure n
      NFor _ s b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          mkFor s b <$> goExprScoped sc' body
      NReindex _ m inner -> simplifyReindex m <$> goNode sc inner
      NScatter _ cm si sj b@(Binder _) dstIx valE ->
        withExtendedScope sc b $ \sc' ->
          mkScatter cm si sj b <$> goIx sc' dstIx <*> goExprScoped sc' valE
      NRunAccum _ cm s (AccumProgram stms) -> mkRunAccum cm s . AccumProgram <$> mapM (goAcc sc) stms
      NRunST _ s (STProgram stms res) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunST s . (`STProgram` res) <$> goSTList scL stms
      NRunSTOut _ (STMultiCall _ stms outs) idx ->
        withSTBlockScope sc stms $ \scL -> do
          stms' <- goSTList scL stms
          pure (mkRunSTOut (mkSTMultiCall stms' outs) idx)
      NScan _ s initE xs bC@(Binder _) bX@(Binder _) stepE -> do
        initE' <- goExprScoped sc initE
        xs' <- goNode sc xs
        stepE' <-
          withExtendedScope sc bC $ \sc1 ->
            withExtendedScope sc1 bX $ \sc2 ->
              goExprScoped sc2 stepE
        pure (mkScan s initE' xs' bC bX stepE')
      NAssocScan _ m s xs -> mkAssocScan m s <$> goNode sc xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> absorbIsoOperand . (`ContractOperand` ls) <$> goNode sc opN) (csOperands spec)
        let spec' = spec {csOperands = ops'}
        case trySimplifySparseContract sc sr spec' of
          Just simplified -> goNode sc simplified
          Nothing -> pure (mkContract sr spec')
      NKernelPrim _ call idx ->
        (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> traverseHNodeArgs (goNode sc) (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> traverseHNodeArgs (goNode sc) ctxs
          <*> pure st
          <*> pure diag
          <*> goNode sc initN
          <*> goClosedNode stepBody
      NAnnotate _ attrs inner -> do
        inner' <- goNode sc inner
        pure $ case preserveSemanticNodeAttrs attrs of
          Nothing -> inner'
          Just kept -> mkAnnotateNode kept inner'

    -- Per-scope memoized expression canonicalization
    goExprScoped :: forall n b. (Distinct n, TensorScalar b) => Scope n -> RawExpr n b -> State CanonState (RawExpr n b)
    goExprScoped sc expr = fst <$> goExprM sc Map.empty expr

    goIx :: forall n k. (Distinct n) => Scope n -> RawIx n k -> State CanonState (RawIx n k)
    goIx sc ix = fst <$> goIxM sc Map.empty ix

    goIxM ::
      forall n k.
      (Distinct n) =>
      Scope n ->
      Map.Map Digest (CanonExprBox n) ->
      RawIx n k ->
      State CanonState (RawIx n k, Map.Map Digest (CanonExprBox n))
    goIxM sc em = \case
      RIxPair a b -> do
        (a', em1) <- goIxM sc em a
        (b', em2) <- goIxM sc em1 b
        pure
          ( case (a', b') of
              (RIxFst p1, RIxSnd p2)
                | rawIxDigest p1 == rawIxDigest p2,
                  Just Refl <- eqSIx (rawIxShape p1) (SIxProd (rawIxShape a') (rawIxShape b')) ->
                    p1
              _ -> RIxPair a' b',
            em2
          )
      RIxFst p -> do
        (p', em1) <- goIxM sc em p
        pure (case p' of RIxPair a _ -> a; _ -> RIxFst p', em1)
      RIxSnd p -> do
        (p', em1) <- goIxM sc em p
        pure (case p' of RIxPair _ b -> b; _ -> RIxSnd p', em1)
      RIxInL sb a -> do (a', em1) <- goIxM sc em a; pure (RIxInL sb a', em1)
      RIxInR sa b -> do (b', em1) <- goIxM sc em b; pure (RIxInR sa b', em1)
      RIxTag p a -> do (a', em1) <- goIxM sc em a; pure (RIxTag p a', em1)
      RIxUntag a -> do
        (a', em1) <- goIxM sc em a
        pure (case a' of RIxTag _ inner -> inner; _ -> RIxUntag a', em1)
      RIxApplyIso iso a -> do
        (a', em1) <- goIxM sc em a
        pure (simplifyApplyIso iso a', em1)
      RIxApplyPrism pr a -> do (a', em1) <- goIxM sc em a; pure (RIxApplyPrism pr a', em1)
      RIxFromOrd s e -> do
        (e', em1) <- goExprM sc em e
        pure
          ( case e' of
              EOrd _ ix
                | Just Refl <- eqSIx s (rawIxShape ix) -> ix
              _ -> RIxFromOrd s e',
            em1
          )
      other -> pure (other, em)

    goHExprsM ::
      forall n ts.
      (Distinct n) =>
      Scope n ->
      Map.Map Digest (CanonExprBox n) ->
      HExprArgs n ts ->
      State CanonState (HExprArgs n ts, Map.Map Digest (CanonExprBox n))
    goHExprsM _ em HANil = pure (HANil, em)
    goHExprsM sc em (HACons e rest) = do
      (e', em1) <- goExprM sc em e
      (rest', em2) <- goHExprsM sc em1 rest
      pure (HACons e' rest', em2)

    goExprM ::
      forall n b.
      (Distinct n, TensorScalar b) =>
      Scope n ->
      Map.Map Digest (CanonExprBox n) ->
      RawExpr n b ->
      State CanonState (RawExpr n b, Map.Map Digest (CanonExprBox n))
    goExprM sc em expr = do
      let dig = rawExprDigest expr
      case Map.lookup dig em of
        Just (CanonExprBox (e' :: RawExpr n b'))
          | Just Refl <- eqT @b @b' -> pure (e', em)
        _ -> do
          (res, em1) <- goExprWork sc em expr
          pure (res, Map.insert dig (CanonExprBox res) em1)

    isZeroVal :: forall b. (TensorScalar b) => b -> Bool
    isZeroVal v = v == runIdentity (scalarZeroE (Proxy @b))

    isOneVal :: forall b. (TensorScalar b) => b -> Bool
    isOneVal v = v == runIdentity (scalarOneE (Proxy @b))

    isOneExpr :: forall m b. (TensorScalar b) => RawExpr m b -> Bool
    isOneExpr (ELit _ v) = isOneVal v
    isOneExpr _ = False

    exprKnownFinite :: RawExpr n c -> Bool
    exprKnownFinite = goFin (8 :: Int)
      where
        goFin :: Int -> RawExpr m c0 -> Bool
        goFin !d _ | d <= 0 = False
        goFin !d ex = case ex of
          ELit {} -> True
          EOrd {} -> True
          EShapeSize {} -> True
          EUnOp _ UNeg x -> goFin (d - 1) x
          EUnOp _ UAbs x -> goFin (d - 1) x
          EBinOp _ BAdd x y -> goFin (d - 1) x && goFin (d - 1) y
          EBinOp _ BSub x y -> goFin (d - 1) x && goFin (d - 1) y
          EBinOp _ BMul x y -> goFin (d - 1) x && goFin (d - 1) y
          ESelect _ _ t f -> goFin (d - 1) t && goFin (d - 1) f
          EIf _ _ t f -> goFin (d - 1) t && goFin (d - 1) f
          ELet _ _ rhs body -> goFin (d - 1) rhs && goFin (d - 1) body
          EAnnotate _ _ x -> goFin (d - 1) x
          EScalarPrim _ sp _ ->
            case lookupPrimAttr leviCivitaDimAttrKey (spAttrs sp) of
              Just _ -> True
              Nothing -> False
          EIndex _ (NFor _ _ _ body) _ -> goFin (d - 1) body
          _ -> False

    goExprWork ::
      forall n b.
      (Distinct n, TensorScalar b) =>
      Scope n ->
      Map.Map Digest (CanonExprBox n) ->
      RawExpr n b ->
      State CanonState (RawExpr n b, Map.Map Digest (CanonExprBox n))
    goExprWork sc em = \case
      e@(ELit {}) -> pure (e, em)
      e@(EScalarVar {}) -> pure (e, em)
      EOrd _ ix -> do (ix', em1) <- goIxM sc em ix; pure (mkOrd ix', em1)
      e@(EShapeSize {}) -> pure (e, em)
      EUnOp _ op x -> do
        (x', em1) <- goExprM sc em x
        pure
          ( case (op, x') of
              (UNeg, EUnOp _ UNeg inner) -> inner
              (UNot, EUnOp _ UNot inner) -> inner
              (UConj, EUnOp _ UConj inner) -> inner
              (UNeg, ELit _ c) -> mkLit (negate c)
              (UNot, ELit _ c) -> mkLit (not c)
              _ -> mkUnOp op x',
            em1
          )
      EBinOp _ op x y -> do
        (x', em1) <- goExprM sc em x
        (y', em2) <- goExprM sc em1 y
        let combineScaled :: forall c. (Num c, TensorScalar c) => RawExpr n c -> RawExpr n c -> Maybe (RawExpr n c)
            combineScaled l r = case (l, r) of
              (EBinOp _ BMul (ELit _ c1) e1, EBinOp _ BMul (ELit _ c2) e2) -> finishScale c1 e1 c2 e2
              (EBinOp _ BMul (ELit _ c1) e1, EBinOp _ BMul e2 (ELit _ c2)) -> finishScale c1 e1 c2 e2
              (EBinOp _ BMul e1 (ELit _ c1), EBinOp _ BMul (ELit _ c2) e2) -> finishScale c1 e1 c2 e2
              (EBinOp _ BMul e1 (ELit _ c1), EBinOp _ BMul e2 (ELit _ c2)) -> finishScale c1 e1 c2 e2
              _ -> Nothing
            finishScale :: forall c. (Num c, Show c, TensorScalar c) => c -> RawExpr n c -> c -> RawExpr n c -> Maybe (RawExpr n c)
            finishScale c1 e1 c2 e2
              | rawExprDigest e1 == rawExprDigest e2 =
                  let cs = c1 + c2
                   in Just $
                        if isOneVal cs
                          then e1
                          else
                            if isZeroVal cs && exprKnownFinite e1
                              then mkLit cs
                              else mkBinOp BMul (mkLit cs) e1
              | otherwise = Nothing
        pure
          ( case (op, x', y') of
              (BAdd, ELit _ a, ELit _ b) -> mkLit (a + b)
              (BSub, ELit _ a, ELit _ b) -> mkLit (a - b)
              (BMul, ELit _ a, ELit _ b) -> mkLit (a * b)
              (BAnd, ELit _ a, ELit _ b) -> mkLit (a && b)
              (BOr, ELit _ a, ELit _ b) -> mkLit (a || b)
              (BAdd, ELit _ a, r) | isZeroVal a -> r
              (BAdd, l, ELit _ b) | isZeroVal b -> l
              (BAdd, l, r)
                | Just combined <- combineScaled l r -> combined
                | EUnOp _ UNeg l0 <- l, rawExprDigest l0 == rawExprDigest r, exprKnownFinite r, Just z <- mkZeroExpr @n @b -> z
                | EUnOp _ UNeg r0 <- r, rawExprDigest l == rawExprDigest r0, exprKnownFinite l, Just z <- mkZeroExpr @n @b -> z
              (BSub, l, ELit _ b) | isZeroVal b -> l
              (BSub, ELit _ a, r) | isZeroVal a -> mkUnOp UNeg r
              (BSub, EBinOp _ BSub a b, c)
                | rawExprDigest a == rawExprDigest c && exprKnownFinite a -> mkUnOp UNeg b
              (BSub, EBinOp _ BAdd a b, c)
                | rawExprDigest a == rawExprDigest c && exprKnownFinite a -> b
                | rawExprDigest b == rawExprDigest c && exprKnownFinite b -> a
              (BSub, l, r)
                | rawExprDigest l == rawExprDigest r && exprKnownFinite l, Just z <- mkZeroExpr @n @b -> z
              (BMul, ELit _ a, r) | isOneVal a -> r
              (BMul, l, ELit _ b) | isOneVal b -> l
              (BMul, ELit _ a, r) | isZeroVal a && exprKnownFinite r -> mkLit a
              (BMul, l, ELit _ b) | isZeroVal b && exprKnownFinite l -> mkLit b
              -- Spec-safe absorption into zero-guarded ESelect / EIf (e.g. sn2 * kronecker i j -> select (i == j) sn2 0)
              (BMul, l, ESelect _ c t f)
                | ELit _ fz <- f, isZeroVal fz, exprIsSpecSafe l ->
                    mkSelect c (if isOneExpr t then l else mkBinOp BMul l t) f
                | ELit _ tz <- t, isZeroVal tz, exprIsSpecSafe l ->
                    mkSelect c t (if isOneExpr f then l else mkBinOp BMul l f)
              (BMul, ESelect _ c t f, r)
                | ELit _ fz <- f, isZeroVal fz, exprIsSpecSafe r ->
                    mkSelect c (if isOneExpr t then r else mkBinOp BMul t r) f
                | ELit _ tz <- t, isZeroVal tz, exprIsSpecSafe r ->
                    mkSelect c t (if isOneExpr f then r else mkBinOp BMul f r)
              (BMul, l, EIf _ c t f)
                | ELit _ fz <- f, isZeroVal fz, exprIsSpecSafe l ->
                    mkIf c (if isOneExpr t then l else mkBinOp BMul l t) f
                | ELit _ tz <- t, isZeroVal tz, exprIsSpecSafe l ->
                    mkIf c t (if isOneExpr f then l else mkBinOp BMul l f)
              (BMul, EIf _ c t f, r)
                | ELit _ fz <- f, isZeroVal fz, exprIsSpecSafe r ->
                    mkIf c (if isOneExpr t then r else mkBinOp BMul t r) f
                | ELit _ tz <- t, isZeroVal tz, exprIsSpecSafe r ->
                    mkIf c t (if isOneExpr f then r else mkBinOp BMul f r)
              (BDiv, l, ELit _ b) | isOneVal b -> l
              (BAnd, ELit _ True, r) -> r
              (BAnd, l, ELit _ True) -> l
              (BAnd, ELit _ False, _) -> mkLit False
              (BAnd, _, ELit _ False) -> mkLit False
              (BOr, ELit _ False, r) -> r
              (BOr, l, ELit _ False) -> l
              (BOr, ELit _ True, _) -> mkLit True
              (BOr, _, ELit _ True) -> mkLit True
              _ -> mkBinOp op x' y',
            em2
          )
      ECmp _ op x y -> do
        (x', em1) <- goExprM sc em x
        (y', em2) <- goExprM sc em1 y
        let evalOrdCmp :: forall c. (Ord c) => c -> c -> Bool
            evalOrdCmp a b = case op of
              CEq -> a == b
              CNe -> a /= b
              CLt -> a < b
              CLe -> a <= b
              CGt -> a > b
              CGe -> a >= b
            folded = case (x', y') of
              (ELit _ a, ELit _ b) -> mkLit (evalOrdCmp a b)
              (EOrd _ (RIxConst a _), EOrd _ (RIxConst b _)) -> mkLit (evalOrdCmp a b)
              _ | rawExprDigest x' == rawExprDigest y' ->
                    case op of
                      CEq -> mkLit True
                      CNe -> mkLit False
                      CLe -> mkLit True
                      CGe -> mkLit True
                      CLt -> mkLit False
                      CGt -> mkLit False
              _ -> mkCmp op x' y'
        pure (folded, em2)
      ESelect _ c t f -> do
        (c', em1) <- goExprM sc em c
        (t', em2) <- goExprM sc em1 t
        (f', em3) <- goExprM sc em2 f
        let (tS, fS) =
              case c' of
                ELit {} -> (t', f')
                _ ->
                  let (kt, kf) = assumeCond True c' (Set.empty, Set.empty)
                      (ktF, kfF) = assumeCond False c' (Set.empty, Set.empty)
                   in (simplifyWithKnownCond kt kf t', simplifyWithKnownCond ktF kfF f')
        res <- case c' of
          ELit _ bv -> pure (if bv then tS else fS)
          _ -> case (eqT @b @Bool, tS, fS) of
            (Just Refl, ELit _ True, ELit _ False) -> pure c'
            (Just Refl, ELit _ False, ELit _ True) -> pure (mkUnOp UNot c')
            _ -> case (tS, fS) of
              (ESelect _ c2 t2 (ELit _ z2), ELit _ z1)
                | isZeroVal z1 && isZeroVal z2 -> do
                    s2 <- queryExprSummary c2
                    pure $
                      if isSpecSafeNoMem s2
                        then mkSelect (mkBinOp BAnd c' c2) t2 fS
                        else mkSelect c' tS fS
              _ -> pure (if rawExprDigest tS == rawExprDigest fS then tS else mkSelect c' tS fS)
        pure (res, em3)
      EIf _ c t f -> do
        (c', em1) <- goExprM sc em c
        (t', em2) <- goExprM sc em1 t
        (f', em3) <- goExprM sc em2 f
        let (tS, fS) =
              case c' of
                ELit {} -> (t', f')
                _ ->
                  let (kt, kf) = assumeCond True c' (Set.empty, Set.empty)
                      (ktF, kfF) = assumeCond False c' (Set.empty, Set.empty)
                   in (simplifyWithKnownCond kt kf t', simplifyWithKnownCond ktF kfF f')
        res <- case c' of
          ELit _ bv -> pure (if bv then tS else fS)
          _ -> case (tS, fS) of
            (EIf _ c2 t2 (ELit _ z2), ELit _ z1)
              | isZeroVal z1 && isZeroVal z2 -> do
                  -- BAnd evaluates both operands eagerly; only collapse nested
                  -- EIf into BAnd when c2 cannot trap or access memory/control.
                  s2 <- queryExprSummary c2
                  pure $
                    if isSpecSafeNoMem s2
                      then mkIf (mkBinOp BAnd c' c2) t2 fS
                      else mkIf c' tS fS
            _ -> pure (if rawExprDigest tS == rawExprDigest fS then tS else mkIf c' tS fS)
        pure (res, em3)
      ELet _ b@(Binder _) rhs body -> do
        (rhs', em1) <- goExprM sc em rhs
        (body', _) <- withExtendedScope sc b (\sc' -> goExprM sc' (unsafeCoerce em1) body)
        bodySum <- queryExprSummary body'
        if not (IS.member (binderId b) (esFreeSc bodySum))
          then do
            rhsSum <- queryExprSummary rhs'
            -- b is provably absent from body' (including inside open EIndex
            -- nodes, tracked by DagWalk.exprSummaryAlg), so strengthening
            -- body' to outer scope n is O(1). Dropping a dead binding only
            -- requires effect-freeness and termination (pure EIndex reads
            -- have no side effects).
            let pureDead = not (esHasRunST rhsSum) && not (esHasWhile rhsSum)
            pure (if pureDead then unsafeCoerce body' else mkLet b rhs' body', em1)
          else pure (mkLet b rhs' body', em1)
      ECast _ x -> do (x', em1) <- goExprM sc em x; pure (mkCast x', em1)
      ERealPart _ x -> do
        (x', em1) <- goExprM sc em x
        pure (case x' of EMkComplex _ r _ -> r; _ -> mkRealPart x', em1)
      EImagPart _ x -> do
        (x', em1) <- goExprM sc em x
        pure (case x' of EMkComplex _ _ im -> im; _ -> mkImagPart x', em1)
      EMkComplex _ r im -> do
        (r', em1) <- goExprM sc em r
        (im', em2) <- goExprM sc em1 im
        pure
          ( case (r', im') of
              (ERealPart _ z1, EImagPart _ z2) | rawExprDigest z1 == rawExprDigest z2 -> z1
              _ -> mkMkComplex r' im',
            em2
          )
      EIndex _ node ix -> do
        node' <- goNode sc node
        (ix', em1) <- goIxM sc em ix
        res <- case node' of
          NFor _ _ _ (ELit _ c) -> pure (mkLit c)
          NFor _ _ b body -> do
            closed <- isClosedCached node'
            if not closed
              then pure (substSingleIx sc b ix' body)
              else case tryCloseNode node' of
                Just closedN | isPureSparseForNode closedN || isSymbolicKernelForNode closedN ->
                  fst <$> goExprM sc em1 (substSingleIx sc b ix' body)
                _ -> pure (mkIndex node' ix')
          NReindex _ (MorphIso iso) inner -> do
            closed <- isClosedCached node'
            if not closed
              then pure (inlineOpenIndex sc inner (simplifyApplyIso iso ix'))
              else pure $ case iso of
                IsoRefl _ -> mkIndex inner ix'
                _ -> mkIndex node' ix'
          NAnnotate _ _ inner -> do
            closed <- isClosedCached node'
            pure (if closed then mkIndex node' ix' else inlineOpenIndex sc inner ix')
          _ -> pure (mkIndex node' ix')
        pure (res, em1)
      EReduce _ m s b@(Binder _) body -> do
        (body', _) <- withExtendedScope sc b (\sc' -> goExprM sc' (unsafeCoerce em) body)
        case body' of
          ELit _ c
            | msFastKind m == MonoidFastAdd, isZeroVal c -> pure (mkLit c, em)
            | msFastKind m == MonoidFastMul, isOneVal c -> pure (mkLit c, em)
          -- Flatten adjacent nested additive reductions when either binder has a
          -- Kronecker or Levi-Civita constraint, so multi-axis unification and
          -- Levi-Civita elimination see all summed axes simultaneously!
          EReduce _ m2 s2 b2@(Binder _) body2
            | msFastKind m == MonoidFastAdd,
              msFastKind m2 == MonoidFastAdd,
              exprHasDimReducingConstraint (binderId b) s body2
                || exprHasDimReducingConstraint (binderId b2) s2 body2 ->
                let flatProd = SIxProd s s2
                    fused =
                      withFresh sc $ \b12 sc12 ->
                        let ix12 = RIxVar (nameOf b12) flatProd
                            sub1 = extendSubSubstIx b (RIxFst ix12) (sinkSub (idSub @n))
                            sub2 = extendSubSubstIx b2 (RIxSnd ix12) sub1
                            body12 = substExpr sc12 sub2 body2
                         in mkReduce m flatProd b12 body12
                 in goExprM sc em fused
          -- Distribute additive reduction over BAdd / BSub when a summand has a
          -- dimension-reducing Kronecker/Levi-Civita constraint!
          EBinOp _ BAdd a1 a2
            | msFastKind m == MonoidFastAdd,
              exprHasDimReducingConstraint (binderId b) s a1
                || exprHasDimReducingConstraint (binderId b) s a2 ->
                goExprM sc em (mkBinOp BAdd (mkReduce m s b a1) (mkReduce m s b a2))
          EBinOp _ BSub a1 a2
            | msFastKind m == MonoidFastAdd,
              exprHasDimReducingConstraint (binderId b) s a1
                || exprHasDimReducingConstraint (binderId b) s a2 ->
                goExprM sc em (mkBinOp BSub (mkReduce m s b a1) (mkReduce m s b a2))
          _
            | msFastKind m == MonoidFastAdd,
              Just distributed <- distributeSparseAddInReduce (binderId b) s body' ->
                goExprM sc em (mkReduce m s b distributed)
            | Just simp <- simplifyReduceSparse sc m s b body' ->
                goExprM sc em simp
            | otherwise -> pure (mkReduce m s b body', em)
      EScalarPrim _ spec args -> do
        (args', em1) <- goHExprsM sc em args
        let rebuilt = mkScalarPrim spec args'
        pure
          ( case matchLeviCivitaPrim rebuilt of
              Just (d, ords) ->
                case (eqT @b @Double, eqT @b @Float, eqT @b @Int64, eqT @b @Int32, eqT @b @Word64, eqT @b @Word32) of
                  (Just Refl, _, _, _, _, _) -> mkLeviCivitaPrim d ords
                  (_, Just Refl, _, _, _, _) -> mkLeviCivitaPrim d ords
                  (_, _, Just Refl, _, _, _) -> mkLeviCivitaPrim d ords
                  (_, _, _, Just Refl, _, _) -> mkLeviCivitaPrim d ords
                  (_, _, _, _, Just Refl, _) -> mkLeviCivitaPrim d ords
                  (_, _, _, _, _, Just Refl) -> mkLeviCivitaPrim d ords
                  _ -> rebuilt
              Nothing -> rebuilt,
            em1
          )
      EAnnotate _ attrs e -> do
        (e', em1) <- goExprM sc em e
        pure (mkAnnotateExpr attrs e', em1)
      e@(EReadSTRef {}) -> pure (e, em)
      EReadMTab _ tid s ix -> do
        (ix', em1) <- goIxM sc em ix
        pure (mkReadMTab tid s ix', em1)
      ERunSTScalar _ (STProgram stms (RawExprS r)) ->
        withSTBlockScope sc stms $ \scL -> do
          stms' <- goSTList scL stms
          r' <- goExprScoped scL r
          pure (mkRunSTScalar (STProgram stms' (RawExprS r')), em)
      EGuardedAffine _ aff ix b@(Binder _) body -> do
        (ix', em1) <- goIxM sc em ix
        (body', _) <- withExtendedScope sc b (\sc' -> goExprM sc' (unsafeCoerce em1) body)
        pure (mkGuardedAffine aff ix' b body', em1)

    goAcc :: (Distinct n, TensorScalar b) => Scope n -> AccumStmt n k b -> State CanonState (AccumStmt n k b)
    goAcc sc = \case
      AccumWrite ix e -> AccumWrite <$> goIx sc ix <*> goExprScoped sc e
      AccumParFor s b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          AccumParFor s b <$> mapM (goAcc sc') body
      AccumWhen c body -> AccumWhen <$> goExprScoped sc c <*> mapM (goAcc sc) body

    assumeCond :: Bool -> RawExpr n Bool -> (Set.Set Digest, Set.Set Digest) -> (Set.Set Digest, Set.Set Digest)
    assumeCond isT c (kt, kf) =
      let d = rawExprDigest c
          (kt1, kf1) = if isT then (Set.insert d kt, kf) else (kt, Set.insert d kf)
       in case c of
            EUnOp _ UNot inner -> assumeCond (not isT) inner (kt1, kf1)
            EBinOp _ BAnd a b | isT -> assumeCond True b (assumeCond True a (kt1, kf1))
            EBinOp _ BOr a b | not isT -> assumeCond False b (assumeCond False a (kt1, kf1))
            _ -> (kt1, kf1)

    simplifyWithKnownCond :: forall n c. (TensorScalar c) => Set.Set Digest -> Set.Set Digest -> RawExpr n c -> RawExpr n c
    simplifyWithKnownCond kt kf expr =
      case eqT @c @Bool of
        Just Refl
          | Set.member (rawExprDigest expr) kt -> mkLit True
          | Set.member (rawExprDigest expr) kf -> mkLit False
        _ -> case expr of
          EIf _ c t f ->
            let c1 = simplifyWithKnownCond kt kf c
             in case c1 of
                  ELit _ True -> simplifyWithKnownCond kt kf t
                  ELit _ False -> simplifyWithKnownCond kt kf f
                  _ ->
                    let (ktT, kfT) = assumeCond True c1 (kt, kf)
                        (ktF, kfF) = assumeCond False c1 (kt, kf)
                     in mkIf c1 (simplifyWithKnownCond ktT kfT t) (simplifyWithKnownCond ktF kfF f)
          ESelect _ c t f ->
            let c1 = simplifyWithKnownCond kt kf c
             in case c1 of
                  ELit _ True -> simplifyWithKnownCond kt kf t
                  ELit _ False -> simplifyWithKnownCond kt kf f
                  _ ->
                    let (ktT, kfT) = assumeCond True c1 (kt, kf)
                        (ktF, kfF) = assumeCond False c1 (kt, kf)
                     in mkSelect c1 (simplifyWithKnownCond ktT kfT t) (simplifyWithKnownCond ktF kfF f)
          EUnOp _ UNot x -> case simplifyWithKnownCond kt kf x of
            ELit _ bv -> mkLit (not bv)
            x' -> mkUnOp UNot x'
          EBinOp _ BAnd x y -> case (simplifyWithKnownCond kt kf x, simplifyWithKnownCond kt kf y) of
            (ELit _ False, _) -> mkLit False
            (_, ELit _ False) -> mkLit False
            (ELit _ True, y') -> y'
            (x', ELit _ True) -> x'
            (x', y') -> mkBinOp BAnd x' y'
          EBinOp _ BOr x y -> case (simplifyWithKnownCond kt kf x, simplifyWithKnownCond kt kf y) of
            (ELit _ True, _) -> mkLit True
            (_, ELit _ True) -> mkLit True
            (ELit _ False, y') -> y'
            (x', ELit _ False) -> x'
            (x', y') -> mkBinOp BOr x' y'
          _ -> expr

    goSTList :: (Distinct n) => Scope n -> [STStmt n] -> State CanonState [STStmt n]
    goSTList sc ss = concat <$> mapM (goST sc) ss

    goST :: (Distinct n) => Scope n -> STStmt n -> State CanonState [STStmt n]
    goST sc = \case
      STNewRef r e -> (: []) . STNewRef r <$> goExprScoped sc e
      STWriteRef r e -> (: []) . STWriteRef r <$> goExprScoped sc e
      STNewMTab t s n -> (: []) . STNewMTab t s <$> goNode sc n
      STWriteMTab t s ix e -> (\ix' e' -> [STWriteMTab t s ix' e']) <$> goIx sc ix <*> goExprScoped sc e
      STAtomicAddMTab t s ix e -> (\ix' e' -> [STAtomicAddMTab t s ix' e']) <$> goIx sc ix <*> goExprScoped sc e
      STFor s b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          (: []) . STFor s b <$> goSTList sc' body
      STWhile c body -> (\c' b' -> [STWhile c' b']) <$> goExprScoped sc c <*> goSTList sc body
      STWhen c body -> do
        c' <- goExprScoped sc c
        b' <- goSTList sc body
        pure $ case c' of
          ELit _ False -> []
          ELit _ True -> b'
          _ -> if null b' then [] else [STWhen c' b']
      STParFor s b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          (: []) . STParFor s b <$> goSTList sc' body
      STReduce m s b@(Binder _) body rid ->
        withExtendedScope sc b $ \sc' ->
          (\b' -> [STReduce m s b b' rid]) <$> goExprScoped sc' body
      STContractUpdate sr mode sA sB sC tri ->
        (\a' b' c' -> [STContractUpdate sr mode a' b' c' tri])
          <$> traverseSTSliceExprs (goExprScoped sc) sA
          <*> traverseSTSliceExprs (goExprScoped sc) sB
          <*> traverseSTSliceExprs (goExprScoped sc) sC

--------------------------------------------------------------------------------
-- 2. Pure-Sparse Operand Elimination in `NContract` (StandardSR only)
--------------------------------------------------------------------------------

-- | Eliminate pure-sparse Kronecker ('eyeTab', 'diagMatTab') and Levi-Civita
-- ('leviCivitaTab') operands from a 'StandardSR' 'NContract' hypergraph using
-- exact algebraic delta unification and epsilon-delta / permutation lowering.
--
-- Returns 'Nothing' immediately for non-'StandardSR' semirings (e.g. Tropical,
-- Log, Bool) where @1@/@0@ Kronecker deltas and @BMul@/@Sum@ lowering are
-- algebraically invalid.
trySimplifySparseContract ::
  forall n i a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  SomeSemiring a ->
  ContractSpec n i a ->
  Maybe (RawNode n i a)
trySimplifySparseContract sc sr spec =
  case sr of
    SomeSemiring (_ :: Proxy srT)
      | Just Refl <- eqT @srT @StandardSR ->
          case trySplitDensePlusDiagOperand of
            Just splitNode -> Just splitNode
            Nothing ->
              let (keptRev, deltasRev, epsRev, found) = foldl' classifyOp ([], [], [], False) (csOperands spec)
               in if found
                    then
                      let ops' = reverse keptRev
                          deltas = reverse deltasRev
                          epsList = reverse epsRev
                          outSh = csOutShape spec
                          terms = simplifySymbolicContractTerms (csOutLabels spec) (csVertices spec) ops' deltas [] epsList
                       in lowerTerms outSh terms
                    else tryLowerSymbolicKernelContract
    _ -> Nothing
  where
    -- 1. If any operand is a closed 2D @dense(i,j) + diag(i)*delta_{i,j}@ NFor
    -- (like @rbfKernelMatrix@), split the NContract into
    -- @NContract(dense) + NContract(diag)@ so the diagonal term collapses to O(N)
    -- and the dense kernel stays branch-free!
    trySplitDensePlusDiagOperand :: Maybe (RawNode n i a)
    trySplitDensePlusDiagOperand =
      case (eqT @a @Double, eqT @a @Float) of
        (Just Refl, _) -> splitFirst [] (csOperands spec)
        (_, Just Refl) -> splitFirst [] (csOperands spec)
        _ -> Nothing
      where
        splitFirst :: (Num a, Show a) => [ContractOperand n a] -> [ContractOperand n a] -> Maybe (RawNode n i a)
        splitFirst _ [] = Nothing
        splitFirst prev (op@(ContractOperand opN ls) : rest) =
          case tryCloseNode opN >>= splitDensePlusDiagFor of
            Just (denseN, diagN) ->
              let denseOps = reverse prev <> (ContractOperand (sinkClosedNode denseN) ls : rest)
                  diagOps = reverse prev <> (ContractOperand (sinkClosedNode diagN) ls : rest)
                  denseC = mkContract sr (spec {csOperands = denseOps})
                  diagC = mkContract sr (spec {csOperands = diagOps})
                  outSh = csOutShape spec
               in Just $ withFresh sc $ \b _ ->
                    let ix = RIxVar (nameOf b) outSh
                     in mkFor outSh b (mkBinOp BAdd (mkIndex (sinkNode denseC) ix) (mkIndex (sinkNode diagC) ix))
            Nothing -> splitFirst (op : prev) rest

    -- 2. If this StandardSR binary NContract multiplies a KeOps-style symbolic
    -- kernel @K(i, j)@ (no materialized I x J reads) against a 1D vector @v(j)@
    -- or thin multi-RHS matrix @V(j, p)@ (with static @P <= 32@, e.g. Block-CG /
    -- Hutchinson probes), lower directly to @NFor outSh (EReduce Sum J (K * V))@
    -- so it hits AVX2/SLEEF SIMD + KeOps 2D shared-memory/L1 tiling!
    tryLowerSymbolicKernelContract :: Maybe (RawNode n i a)
    tryLowerSymbolicKernelContract =
      case (eqT @a @Double, eqT @a @Float) of
        (Just Refl, _) -> matchSymBin (csOperands spec)
        (_, Just Refl) -> matchSymBin (csOperands spec)
        _ -> Nothing
      where
        matchSymBin :: (Num a, Show a) => [ContractOperand n a] -> Maybe (RawNode n i a)
        matchSymBin [op1, op2] =
          case tryPair op1 op2 of
            Just nd -> Just nd
            Nothing -> tryPair op2 op1
        matchSymBin _ = Nothing

        tryPair :: (Num a, Show a) => ContractOperand n a -> ContractOperand n a -> Maybe (RawNode n i a)
        tryPair (ContractOperand kOp [lI, lJ]) (ContractOperand vOp vLs)
          | lI /= lJ,
            Just closedK@(NFor _ (SIxProd sIK sJK) bK kBody) <- tryCloseNode kOp,
            isSymbolicKernelFor closedK,
            not (lJ `elem` csOutLabels spec),
            lI `elem` csOutLabels spec =
              let coerceIx :: forall m k1 k2. SIx k2 -> RawIx m k1 -> RawIx m k2
                  coerceIx tgt ix = case eqSIx (rawIxShape ix) tgt of
                    Just Refl -> ix
                    Nothing -> RIxFromOrd tgt (mkOrd ix)
                  mon = reifyMonoid @(Sum (Expr a))
               in case (vLs, csOutLabels spec, csOutShape spec) of
                    -- Single-RHS matvec: K[i, j] * v[j] -> out[i]
                    ([lJv], [lIo], outSh)
                      | lJv == lJ && lIo == lI ->
                          Just $ withFresh sc $ \bOut scOut ->
                            let iIx = RIxVar (nameOf bOut) outSh
                             in mkFor outSh bOut $
                                  withFresh scOut $ \bJ scJ ->
                                    let jIx = RIxVar (nameOf bJ) sJK
                                        iSunk = coerceIx sIK (sinkIx iIx)
                                        kExpr = case binderExt bK of
                                          Ext -> substExpr scJ (extendSubSubstIx bK (RIxPair iSunk jIx) emptyVoidSub) kBody
                                        vIx = coerceIx (rawNodeShape vOp) jIx
                                        vExpr = case dExtTrans (binderExt bOut) (binderExt bJ) of
                                          Ext -> mkIndex (sinkNode vOp) vIx
                                     in mkReduce mon sJK bJ (mkBinOp BMul kExpr vExpr)
                    -- Multi-RHS Block-CG matmul: K[i, j] * V[j, p] -> out[i, p] (P <= 32)
                    ([lJv, lPv], [lIo, lPo], outSh@(SIxProd _ _))
                      | lJv == lJ && lIo == lI && lPv == lPo && lPv /= lI && lPv /= lJ,
                        Just (DimStatic pDim) <- Map.lookup lPv (csVertices spec),
                        pDim >= 1 && pDim <= 32,
                        SIxProd sJV sPV <- rawNodeShape vOp ->
                          Just $ withFresh sc $ \bOut scOut ->
                            let outIx = RIxVar (nameOf bOut) outSh
                                iIx = RIxFst outIx
                                pIx = RIxSnd outIx
                             in mkFor outSh bOut $
                                  withFresh scOut $ \bJ scJ ->
                                    let jIx = RIxVar (nameOf bJ) sJK
                                        iSunk = coerceIx sIK (sinkIx iIx)
                                        pSunk = coerceIx sPV (sinkIx pIx)
                                        kExpr = case binderExt bK of
                                          Ext -> substExpr scJ (extendSubSubstIx bK (RIxPair iSunk jIx) emptyVoidSub) kBody
                                        vIx = RIxPair (coerceIx sJV jIx) pSunk
                                        vExpr = case dExtTrans (binderExt bOut) (binderExt bJ) of
                                          Ext -> mkIndex (sinkNode vOp) vIx
                                     in mkReduce mon sJK bJ (mkBinOp BMul kExpr vExpr)
                    _ -> Nothing
        tryPair _ _ = Nothing

    classifyOp (ks, ds, es, fnd) op@(ContractOperand opN ls) =
      case tryCloseNode opN of
        Just closedOp ->
          case classifyPureSparseFor closedOp of
            Just PSKroneckerId
              | [l1, l2] <- ls -> (ks, (l1, l2) : ds, es, True)
            Just (PSKroneckerDiag vecNode)
              | [l1, l2] <- ls ->
                  (ContractOperand (sinkClosedNode vecNode) [l1] : ks, (l1, l2) : ds, es, True)
            Just (PSLeviCivita d)
              | length ls == d -> (ks, ds, (d, ls) : es, True)
            _ -> (op : ks, ds, es, fnd)
        Nothing -> (op : ks, ds, es, fnd)

    isNInput :: RawNode m k b -> Bool
    isNInput (NInput {}) = True
    isNInput _ = False

    dimSpecToSIx :: DimSpec -> SomeSIx
    dimSpecToSIx (DimStatic k) =
      case someNatVal (fromIntegral (max 0 k)) of
        SomeNat p -> SomeSIx (SIxFin p)
    dimSpecToSIx (DimDyn nm) =
      case someSymbolVal (Text.unpack nm) of
        SomeSymbol p -> SomeSIx (SIxDyn p)

    lowerTerms :: SIx i -> [SymContractTerm n a] -> Maybe (RawNode n i a)
    lowerTerms outSh = \case
      [] -> do
        z <- mkZeroExpr @n @a
        Just (withFresh sc $ \b _ -> mkFor outSh b (sinkExpr z))
      [t] -> lowerOne outSh t
      ts ->
        case (eqT @a @Double, eqT @a @Float, eqT @a @Int64) of
          (Just Refl, _, _) -> sumMany outSh ts
          (_, Just Refl, _) -> sumMany outSh ts
          (_, _, Just Refl) -> sumMany outSh ts
          _ -> Nothing

    sumMany :: (Num a, Show a) => SIx i -> [SymContractTerm n a] -> Maybe (RawNode n i a)
    sumMany outSh ts = do
      nodes <- traverse (lowerOne outSh) ts
      Just $ withFresh sc $ \b _ ->
        let ix = RIxVar (nameOf b) outSh
            vals = [mkIndex (sinkNode nd) ix | nd <- nodes]
         in mkFor outSh b (foldl1 (mkBinOp BAdd) vals)

    lowerOne :: SIx i -> SymContractTerm n a -> Maybe (RawNode n i a)
    lowerOne outSh (SymContractTerm scale outLs verts ops epsList) =
      let hasDupOut = length (nub outLs) /= length outLs
          outSet = IS.fromList outLs
          opVerts = IS.unions [IS.fromList ls | ContractOperand _ ls <- ops]
          epsVerts = IS.unions [IS.fromList ls | (_, ls) <- epsList]
          dummyIds = [v | (v, _) <- Map.toAscList verts, not (IS.member v outSet), IS.member v opVerts || IS.member v epsVerts]
          discPairs = [(v, ds) | (v, ds) <- Map.toList verts, not (IS.member v outSet), not (IS.member v opVerts), not (IS.member v epsVerts)]
          discSet = IS.fromList (map fst discPairs)
          disconnected = map snd discPairs
          hasDynDisc = any (\case DimDyn _ -> True; _ -> False) disconnected
          discFactor = foldl' (\acc ds -> case ds of DimStatic k -> acc * k; DimDyn _ -> acc) 1 disconnected
          totalScale = scale * discFactor
          -- Strip disconnected vertices before re-emitting NContract because
          -- totalScale already accounts for discFactor.
          vertsActive = Map.filterWithKey (\k _ -> not (IS.member k discSet)) verts
       in case (ops, epsList, hasDupOut, hasDynDisc, dummyIds, totalScale) of
            ([ContractOperand opN ls], [], False, False, [], 1)
              | ls == outLs,
                not (isNInput opN),
                Just Refl <- eqSIx (rawNodeShape opN) outSh ->
                  Just opN
            _
              | null epsList && not hasDupOut && not (null ops) && not hasDynDisc && not (null dummyIds) ->
                  let baseNode = mkContract sr (ContractSpec outSh outLs vertsActive ops)
                   in if totalScale == 1
                        then Just baseNode
                        else case (eqT @a @Double, eqT @a @Float, eqT @a @Int64) of
                          (Just Refl, _, _) -> Just (scaleNumNode outSh totalScale baseNode)
                          (_, Just Refl, _) -> Just (scaleNumNode outSh totalScale baseNode)
                          (_, _, Just Refl) -> Just (scaleNumNode outSh totalScale baseNode)
                          _ -> Nothing
              | otherwise ->
                  case (eqT @a @Double, eqT @a @Float, eqT @a @Int64) of
                    (Just Refl, _, _) -> lowerViaFor outSh scale outLs verts ops epsList
                    (_, Just Refl, _) -> lowerViaFor outSh scale outLs verts ops epsList
                    (_, _, Just Refl) -> lowerViaFor outSh scale outLs verts ops epsList
                    _ -> Nothing

    scaleNumNode :: (Num a, Show a) => SIx i -> Int -> RawNode n i a -> RawNode n i a
    scaleNumNode outSh scInt nd =
      withFresh sc $ \b _ ->
        let v = mkIndex (sinkNode nd) (RIxVar (nameOf b) outSh)
         in mkFor outSh b $
              if scInt == -1
                then mkUnOp UNeg v
                else mkBinOp BMul (mkLit (fromIntegral scInt)) v

    lowerViaFor ::
      (Num a, Show a) =>
      SIx i ->
      Int ->
      [Int] ->
      Map.Map Int DimSpec ->
      [ContractOperand n a] ->
      [(Int, [Int])] ->
      Maybe (RawNode n i a)
    lowerViaFor outSh scale outLs verts ops epsList = do
      let outSet = IS.fromList outLs
          dummyIds = [v | (v, _) <- Map.toAscList verts, not (IS.member v outSet)]
      dummyShapes <- traverse (\v -> dimSpecToSIx <$> Map.lookup v verts) dummyIds
      withFresh sc $ \bOut scOut -> do
        let outLeaves = splitFlatIx outSh (RIxVar (nameOf bOut) outSh)
        if length outLeaves /= length outLs
          then Nothing
          else do
            let (outMap, dupEqs) =
                  foldl'
                    ( \(mp, eqs) (lbl, leaf) ->
                        case IM.lookup lbl mp of
                          Nothing -> (IM.insert lbl leaf mp, eqs)
                          Just prevLeaf ->
                            let c = case (prevLeaf, leaf) of
                                  (SomeRawIx p1, SomeRawIx p2) -> mkCmp CEq (mkOrd p1) (mkOrd p2)
                             in (mp, c : eqs)
                    )
                    (IM.empty, [])
                    (zip outLs outLeaves)
                coerceLeaf :: forall m. SomeSIx -> SomeRawIx m -> SomeRawIx m
                coerceLeaf (SomeSIx targetS) (SomeRawIx r) = SomeRawIx (RIxFromOrd targetS (mkOrd r))
                buildBody ::
                  forall m.
                  (Distinct m, DExt n m) =>
                  IM.IntMap (SomeRawIx m) ->
                  Maybe (RawExpr m a)
                buildBody lblMap = do
                  opExprs <-
                    traverse
                      ( \(ContractOperand opN ls) -> do
                          let opSh = rawNodeShape opN
                          opLeaves <- traverse (`IM.lookup` lblMap) ls
                          opIx <- case rebuildShapeIx opSh opLeaves of
                            Just r -> Just r
                            Nothing -> rebuildShapeIx opSh (zipWith coerceLeaf (flattenSIx opSh) opLeaves)
                          pure (mkIndex (sinkNode opN) opIx)
                      )
                      ops
                  epsExprs <-
                    traverse
                      ( \(d, ls) -> do
                          argOrds <- traverse (\l -> (\(SomeRawIx r) -> mkOrd r) <$> IM.lookup l lblMap) ls
                          pure (mkLeviCivitaPrim d argOrds)
                      )
                      epsList
                  let scaleExpr = [mkLit (fromIntegral scale) | scale /= 1]
                      allFactors = scaleExpr <> epsExprs <> opExprs
                  pure $ case allFactors of
                    [] -> mkLit 1
                    [x] -> x
                    (x : xs) -> foldl' (mkBinOp BMul) x xs
            rawVal <- case dummyIds of
              [] -> buildBody outMap
              _ ->
                case rebuildProdSIx dummyShapes of
                  SomeSIx dSh ->
                    withFresh scOut $ \bD _ -> do
                      let dLeaves = splitFlatIx dSh (RIxVar (nameOf bD) dSh)
                          dMap = IM.fromList (zip dummyIds dLeaves)
                          outMapSunk = IM.map (\(SomeRawIx r) -> SomeRawIx (sinkIx r)) outMap
                          fullMap = IM.union outMapSunk dMap
                          mon = reifyMonoid @(Sum (Expr a))
                      bodyD <- case dExtTrans (binderExt bOut) (binderExt bD) of Ext -> buildBody fullMap
                      pure $ case simplifyReduceSparse scOut mon dSh bD bodyD of
                        Just simp -> simp
                        Nothing -> mkReduce mon dSh bD bodyD
            let finalBody =
                  if null dupEqs
                    then rawVal
                    else mkIf (foldr1 (mkBinOp BAnd) (reverse dupEqs)) rawVal (mkLit 0)
            pure (mkFor outSh bOut finalBody)

--------------------------------------------------------------------------------
-- 3. Pre-AD Symbolic-Kernel Contraction Lowering (`lowerSymbolicKernelContracts`)
--------------------------------------------------------------------------------

-- | True when a closed node is a KeOps-style symbolic 2D kernel @NFor@
-- (either pure dense or @dense + diag * kronecker@).
isSymbolicKernelForNode :: (TensorScalar c) => RawNode VoidS k c -> Bool
isSymbolicKernelForNode closedN =
  isSymbolicKernelFor closedN
    || case splitDensePlusDiagFor closedN of
      Just (denseN, _) -> isSymbolicKernelFor denseN
      Nothing -> False

data LowerSymState = LowerSymState
  { lssNodes :: !(Map.Map Digest (FusedNodeBox VoidS)),
    lssMultiCalls :: !(Map.Map Digest CachedSTStmts),
    lssScopeExprs :: !(Map.Map Digest AnyExprBox)
  }

-- | Pre-AD algebraic lowering of symbolic-kernel 'NContract' nodes (@K v@ and
-- thin multi-RHS @K V@ with @P <= 32@) into matrix-free 'NFor' \/ 'EReduce'
-- form. Guarantees that reverse-mode AD never materializes @O(N^2)@ primal or
-- adjoint kernel matrices when differentiating matrix-free operators like
-- @matvec (rbfMat x theta) alpha@ or @matmul (rbfMat x theta) Z@.
--
-- Memoizes closed nodes, 'STMultiCall' blocks, and per-scope 'RawExpr's so deep
-- expression/node diamonds stay strictly @O(|DAG|)@.
lowerSymbolicKernelContracts ::
  forall i a.
  (TensorScalar a) =>
  RawNode VoidS i a ->
  RawNode VoidS i a
lowerSymbolicKernelContracts root =
  evalState (goClosedNode root) (LowerSymState Map.empty Map.empty Map.empty)
  where
    withFreshExprCache :: State LowerSymState r -> State LowerSymState r
    withFreshExprCache act = do
      saved <- gets lssScopeExprs
      modify' (\st -> st {lssScopeExprs = Map.empty})
      res <- act
      modify' (\st -> st {lssScopeExprs = saved})
      pure res

    goClosedSTMultiCall ::
      forall outs.
      STMultiCall VoidS outs ->
      State LowerSymState (STMultiCall VoidS outs)
    goClosedSTMultiCall (STMultiCall callDig stms outs) = do
      mHit <- gets (Map.lookup callDig . lssMultiCalls)
      case mHit of
        Just (CachedSTStmts cachedStms) ->
          pure (mkSTMultiCall (unsafeCoerce cachedStms) outs)
        Nothing ->
          withSTBlockScope emptyScope stms $ \scL -> do
            stms' <- withFreshExprCache (mapM (goST scL) stms)
            modify' (\st -> st {lssMultiCalls = Map.insert callDig (CachedSTStmts stms') (lssMultiCalls st)})
            pure (mkSTMultiCall stms' outs)

    goClosedNode :: forall j b. (TensorScalar b) => RawNode VoidS j b -> State LowerSymState (RawNode VoidS j b)
    goClosedNode nd = do
      let dig = rawNodeDigest nd
      mHit <- gets (Map.lookup dig . lssNodes)
      case mHit of
        Just (FusedNodeBox sh' (cached :: RawNode VoidS j' b'))
          | Just Refl <- eqT @b @b',
            Just Refl <- eqSIx (rawNodeShape nd) sh' ->
              pure cached
        _ -> do
          res <- withFreshExprCache $ case nd of
            NRunSTOut _ call outIdx ->
              mkRunSTOut <$> goClosedSTMultiCall call <*> pure outIdx
            _ -> goNodeOpen emptyScope nd
          modify' (\st -> st {lssNodes = Map.insert dig (FusedNodeBox (rawNodeShape res) res) (lssNodes st)})
          pure res

    goNode :: forall n j b. (Distinct n, TensorScalar b) => Scope n -> RawNode n j b -> State LowerSymState (RawNode n j b)
    goNode sc nd = case tryCloseNode nd of
      Just closedN -> sinkClosedNode <$> goClosedNode closedN
      Nothing -> withFreshExprCache (goNodeOpen sc nd)

    ops :: ScopeOps (State LowerSymState)
    ops =
      ScopeOps
        { soExpr = goExpr,
          soNode = goNode,
          soIx = \sc -> traverseIxExprs (goExpr sc),
          soSTStmts = \sc -> mapM (goST sc),
          soAccStmts = \sc -> mapM (goAccum sc)
        }

    goNodeOpen :: forall n j b. (Distinct n, TensorScalar b) => Scope n -> RawNode n j b -> State LowerSymState (RawNode n j b)
    goNodeOpen sc = \case
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand op ls) -> ContractOperand <$> goNode sc op <*> pure ls) (csOperands spec)
        let spec' = spec {csOperands = ops'}
            hasSym = any (\(ContractOperand op _) -> maybe False isSymbolicKernelForNode (tryCloseNode op)) ops'
            hasPureSparse = any (\(ContractOperand op _) -> maybe False isPureSparseForNode (tryCloseNode op)) ops'
        if hasSym || hasPureSparse
          then case trySimplifySparseContract sc sr spec' of
            Just simplified -> goNode sc simplified
            Nothing -> pure (mkContract sr spec')
          else pure (mkContract sr spec')
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> traverseHNodeArgs (goNode sc) ctxs
          <*> pure st
          <*> pure diag
          <*> goNode sc initN
          <*> goClosedNode stepBody
      other -> traverseNodeChildrenOps ops sc other

    goExpr :: forall n c. (Distinct n, TensorScalar c) => Scope n -> RawExpr n c -> State LowerSymState (RawExpr n c)
    goExpr sc expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . lssScopeExprs)
      case mHit of
        Just (AnyExprBox (e' :: RawExpr m b))
          | Just Refl <- eqT @c @b -> pure (unsafeCoerce e')
        _ -> do
          res <- case expr of
            ELet _ b r bd ->
              mkLet b <$> goExpr sc r <*> withExtendedScope sc b (\sc' -> withFreshExprCache (goExpr sc' bd))
            EReduce _ m s b bd ->
              mkReduce m s b <$> withExtendedScope sc b (\sc' -> withFreshExprCache (goExpr sc' bd))
            EGuardedAffine _ aff ix b bd ->
              mkGuardedAffine aff
                <$> traverseIxExprs (goExpr sc) ix
                <*> pure b
                <*> withExtendedScope sc b (\sc' -> withFreshExprCache (goExpr sc' bd))
            ERunSTScalar _ (STProgram stms (RawExprS r)) ->
              withSTBlockScope sc stms $ \scL ->
                withFreshExprCache $
                  (\s' r' -> mkRunSTScalar (STProgram s' (RawExprS r')))
                    <$> mapM (goST scL) stms
                    <*> goExpr scL r
            other -> traverseExprChildrenOps ops sc other
          modify' (\st -> st {lssScopeExprs = Map.insert dig (AnyExprBox res) (lssScopeExprs st)})
          pure res

    goST :: forall n. (Distinct n) => Scope n -> STStmt n -> State LowerSymState (STStmt n)
    goST sc = \case
      STFor sh b bd ->
        STFor sh b <$> withExtendedScope sc b (\sc' -> withFreshExprCache (mapM (goST sc') bd))
      STParFor sh b bd ->
        STParFor sh b <$> withExtendedScope sc b (\sc' -> withFreshExprCache (mapM (goST sc') bd))
      STReduce m sh b bd r ->
        (\bd' -> STReduce m sh b bd' r) <$> withExtendedScope sc b (\sc' -> withFreshExprCache (goExpr sc' bd))
      other -> traverseSTStmtChildrenOps ops sc other

    goAccum :: forall n k c. (Distinct n, TensorScalar c) => Scope n -> AccumStmt n k c -> State LowerSymState (AccumStmt n k c)
    goAccum sc = \case
      AccumParFor sh b bd ->
        AccumParFor sh b <$> withExtendedScope sc b (\sc' -> withFreshExprCache (mapM (goAccum sc') bd))
      other -> traverseAccStmtChildrenOps ops sc other
