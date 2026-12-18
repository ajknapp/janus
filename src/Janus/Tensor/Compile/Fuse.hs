{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Pre-ILP IR canonicalization, scoped-node lifting, and optic absorption for
-- @Janus.Tensor@, built on Foil-scoped IR ("Janus.Tensor.Foil"),
-- capture-avoiding substitution ("Janus.Tensor.Subst"), and memoized Galois
-- analysis ("Janus.Tensor.Compile.DagWalk").
module Janus.Tensor.Compile.Fuse
  ( liftScopedNodes,
    liftScopedNodesMulti,
    lowerSymbolicKernelContracts,
    canonicalizeForILP,
    canonicalizeMultiForILP,
    alphaCanonicalizeMulti,
    absorbIsoOperand,
    simplifyReindex,
    simplifyApplyIso,
  )
where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (isPrefixOf, nub)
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
  ( DagFoldAlg (..),
    DagRec,
    ExprSummary (..),
    analyzeExprSummary,
    analyzeNodeSummary,
    binOpSpecSafe,
    recExpr,
    recIx,
    recNode,
    runMemoDagNode,
    unOpSpecSafe,
  )
import Janus.Tensor.Compile.Layout (layoutHintAttrKey)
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
    Name,
    NameBinder,
    S (..),
    Scope,
    VarRole (..),
    binderExt,
    binderId,
    dExtTrans,
    emptyScope,
    extendScope,
    nameId,
    nameOf,
    sinkName,
    sinkScope,
    unsafeAdvanceScope,
    withDistinctExt,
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
    mkUnOp,
    nodeIsClosed,
    rawExprDigest,
    rawIxDigest,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    reifyMonoid,
    sinkClosedExpr,
    sinkClosedNode,
    sinkExpr,
    sinkIx,
    sinkNode,
    tryCloseNode,
  )
import Janus.Tensor.Index
  ( DimSpec (..),
    IxIso (..),
    IxKind (IxProd),
    IxMorph (..),
    IxPrism (..),
    SIx (..),
    SomeSIx (..),
    eqSIx,
    isoSrc,
    ixCompIso,
    ixCompPrism,
    morphDst,
    sixFlatDims,
  )
import Janus.Tensor.Subst
  ( Sub,
    addSubstIx,
    alphaCanonMulti,
    emptyVoidSub,
    extendSubSubstIx,
    extendSubSubstSc,
    idSub,
    sinkSub,
    substExpr,
    substSingleIx,
  )
import Janus.Tensor.Types (emptyPrimAttrs, insertPrimAttr, lookupPrimAttr, primTagAttrKey)
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- 1. Optic & Index Algebraic Simplification
--------------------------------------------------------------------------------

simplifyReindex :: (TensorScalar a) => IxMorph i j -> RawNode n j a -> RawNode n i a
simplifyReindex (MorphIso (IsoRefl _)) inner = inner
simplifyReindex (MorphPrism (PrismIso (IsoRefl _))) inner = inner
simplifyReindex (MorphIso iso1) (NReindex _ (MorphIso iso2) inner) =
  case ixCompIso iso2 iso1 of
    IsoRefl _ -> inner
    comp -> mkReindex (MorphIso comp) inner
simplifyReindex (MorphPrism p1) (NReindex _ (MorphPrism p2) inner) =
  mkReindex (MorphPrism (ixCompPrism p2 p1)) inner
simplifyReindex m inner = mkReindex m inner

simplifyApplyIso :: IxIso p q -> RawIx n p -> RawIx n q
simplifyApplyIso iso arg = case (iso, arg) of
  (IsoRefl _, _) -> arg
  (IsoSwap _ _, RIxPair x y) -> RIxPair y x
  (IsoAssocL _ _ _, RIxPair x (RIxPair y z)) -> RIxPair (RIxPair x y) z
  (IsoAssocR _ _ _, RIxPair (RIxPair x y) z) -> RIxPair x (RIxPair y z)
  (IsoUnitL _, RIxPair _ x) -> x
  (IsoUnitLInv _, x) -> RIxPair (RIxConst 0 SIxUnit) x
  (IsoUnitR _, RIxPair x _) -> x
  (IsoUnitRInv _, x) -> RIxPair x (RIxConst 0 SIxUnit)
  (IsoTag p _, x) -> RIxTag p x
  (IsoUntag _ _, RIxTag _ x) -> x
  (IsoUntag _ _, x) -> RIxUntag x
  (IsoProd f g, RIxPair x y) -> RIxPair (simplifyApplyIso f x) (simplifyApplyIso g y)
  (IsoComp g f, x) -> simplifyApplyIso g (simplifyApplyIso f x)
  _ -> RIxApplyIso iso arg

inlineOpenIndex ::
  (Distinct n, TensorScalar b) =>
  Scope n ->
  RawNode n j b ->
  RawIx n j ->
  RawExpr n b
inlineOpenIndex sc node ix = case node of
  NFor _ _ b body -> substSingleIx sc b ix body
  NReindex _ (MorphIso iso) inner -> inlineOpenIndex sc inner (simplifyApplyIso iso ix)
  NReindex _ (MorphPrism pr) inner -> inlineOpenIndex sc inner (RIxApplyPrism pr ix)
  NAnnotate _ _ inner -> inlineOpenIndex sc inner ix
  _ -> mkIndex node ix

-- | Alias for Foil α-canonicalization ('alphaCanonMulti').
alphaCanonicalizeMulti :: [SomeRawNode] -> [SomeRawNode]
alphaCanonicalizeMulti = alphaCanonMulti
{-# INLINE alphaCanonicalizeMulti #-}

--------------------------------------------------------------------------------
-- 2. Scope Helper for STProgram / STMultiCall Blocks
--------------------------------------------------------------------------------

maxLocalSTId :: [STStmt m] -> Int
maxLocalSTId = foldl' go (-1)
  where
    go !acc = \case
      STNewRef r _ -> max acc (nameId r)
      STNewMTab t _ _ -> max acc (nameId t)
      STFor _ _ bd -> max acc (maxLocalSTId bd)
      STParFor _ _ bd -> max acc (maxLocalSTId bd)
      STWhile _ bd -> max acc (maxLocalSTId bd)
      STWhen _ bd -> max acc (maxLocalSTId bd)
      _ -> acc

-- | Obtain @(Distinct l, Scope l)@ from @(Distinct n, DExt n l)@ by advancing
-- the fresh counter past any local 'STNewRef'/'STNewMTab' IDs in @stms@.
withSTBlockScope ::
  forall n l r.
  (Distinct n, DExt n l) =>
  Scope n ->
  [STStmt l] ->
  ((Distinct l) => Scope l -> r) ->
  r
withSTBlockScope sc stms k =
  withDistinctExt (Ext @n @l)
    ( let maxId = maxLocalSTId stms
          scL = unsafeAdvanceScope (sinkScope sc :: Scope l) (maxId + 1)
       in k scL
    )
{-# INLINE withSTBlockScope #-}

withExtendedScope ::
  forall r n l a.
  (Distinct n) =>
  Scope n ->
  NameBinder r n l ->
  ((Distinct l, DExt n l) => Scope l -> a) ->
  a
withExtendedScope sc b@(Binder _) k =
  withDistinctExt (binderExt b) (k (extendScope sc b))
{-# INLINE withExtendedScope #-}

--------------------------------------------------------------------------------
-- 3. Pre-ILP IR Canonicalization (`canonicalizeForILP`, `canonicalizeMultiForILP`)
--------------------------------------------------------------------------------

data FusedNodeBox (n :: S) where
  FusedNodeBox :: (TensorScalar b) => !(SIx j) -> !(RawNode n j b) -> FusedNodeBox n

data CanonExprBox (n :: S) where
  CanonExprBox :: (TensorScalar b) => !(RawExpr n b) -> CanonExprBox n

data CanonState = CanonState
  { csNodes :: !(Map.Map Digest (FusedNodeBox VoidS)),
    csClosed :: !(Map.Map Digest Bool),
    csExprMeta :: !(Map.Map Digest (IS.IntSet, Bool))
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
          (CanonState Map.empty Map.empty Map.empty)
  where
    -- Bottom-up memoized @(freeSc, isSpecSafeAndNoST)@ query cached across all
    -- nested ELet nodes in CanonState so O(N) nested ELet chains stay O(|DAG|).
    exprMetaCached :: forall n b. RawExpr n b -> State CanonState (IS.IntSet, Bool)
    exprMetaCached expr = case expr of
      ELit {} -> pure (IS.empty, True)
      EShapeSize {} -> pure (IS.empty, True)
      EScalarVar _ v _ -> pure (IS.singleton (nameId v), True)
      EReadSTRef {} -> pure (IS.empty, True)
      _ -> do
        let !dig = rawExprDigest expr
        mHit <- gets (Map.lookup dig . csExprMeta)
        case mHit of
          Just r -> pure r
          Nothing -> do
            res <- case expr of
              EOrd _ ix -> exprMetaIx ix
              EUnOp _ op x -> do
                (fs, p) <- exprMetaCached x
                pure (fs, p && unOpSpecSafe op)
              EBinOp _ op x y -> do
                (fs1, p1) <- exprMetaCached x
                (fs2, p2) <- exprMetaCached y
                pure (IS.union fs1 fs2, p1 && p2 && binOpSpecSafe op)
              ECmp _ _ x y -> comb2 (exprMetaCached x) (exprMetaCached y)
              ESelect _ c t f -> comb3 (exprMetaCached c) (exprMetaCached t) (exprMetaCached f)
              EIf _ c t f -> comb3 (exprMetaCached c) (exprMetaCached t) (exprMetaCached f)
              ELet _ b rhs body -> do
                (fsR, pR) <- exprMetaCached rhs
                (fsB, pB) <- exprMetaCached body
                pure (IS.union fsR (IS.delete (binderId b) fsB), pR && pB)
              ECast _ x -> exprMetaCached x
              ERealPart _ x -> exprMetaCached x
              EImagPart _ x -> exprMetaCached x
              EMkComplex _ r im -> comb2 (exprMetaCached r) (exprMetaCached im)
              EIndex _ _ ix -> exprMetaIx ix
              EReduce _ _ _ _ body -> exprMetaCached body
              EScalarPrim _ sp args -> do
                (fs, pArgs) <- exprMetaHExprs args
                let isLC = case lookupPrimAttr leviCivitaDimAttrKey (spAttrs sp) of Just _ -> True; Nothing -> False
                pure (fs, isLC && pArgs)
              EAnnotate _ _ x -> exprMetaCached x
              EReadMTab _ _ _ ix -> exprMetaIx ix
              ERunSTScalar _ _ -> do
                let s = analyzeExprSummary Map.empty expr
                pure (esFreeSc s, False)
              EGuardedAffine _ _ ix _ body -> comb2 (exprMetaIx ix) (exprMetaCached body)
            modify' (\st -> st {csExprMeta = Map.insert dig res (csExprMeta st)})
            pure res
      where
        comb2 m1 m2 = do
          (a1, p1) <- m1
          (a2, p2) <- m2
          pure (IS.union a1 a2, p1 && p2)
        comb3 m1 m2 m3 = do
          (a1, p1) <- m1
          (a2, p2) <- m2
          (a3, p3) <- m3
          pure (IS.union a1 (IS.union a2 a3), p1 && p2 && p3)
        exprMetaHExprs :: forall m0 ts. HExprArgs m0 ts -> State CanonState (IS.IntSet, Bool)
        exprMetaHExprs HANil = pure (IS.empty, True)
        exprMetaHExprs (HACons e rest) = comb2 (exprMetaCached e) (exprMetaHExprs rest)
        exprMetaIx :: forall m0 k. RawIx m0 k -> State CanonState (IS.IntSet, Bool)
        exprMetaIx = \case
          RIxPair a b -> comb2 (exprMetaIx a) (exprMetaIx b)
          RIxFst p -> exprMetaIx p
          RIxSnd p -> exprMetaIx p
          RIxInL _ a -> exprMetaIx a
          RIxInR _ b -> exprMetaIx b
          RIxTag _ a -> exprMetaIx a
          RIxUntag a -> exprMetaIx a
          RIxApplyIso _ a -> exprMetaIx a
          RIxApplyPrism _ a -> exprMetaIx a
          RIxFromOrd _ e -> exprMetaCached e
          _ -> pure (IS.empty, True)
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

    goClosedNode :: forall j b. (TensorScalar b) => RawNode VoidS j b -> State CanonState (RawNode VoidS j b)
    goClosedNode node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig . csNodes)
      case mHit of
        Just (FusedNodeBox sh' (n' :: RawNode VoidS j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- canonNode emptyScope node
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
        (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> goHNodes sc (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps <$> goHNodes sc ctxs <*> pure st <*> pure diag <*> goNode sc initN <*> pure (canonicalizeForILP stepBody)
      NAnnotate _ attrs inner -> do
        inner' <- goNode sc inner
        let mLay = lookupPrimAttr layoutHintAttrKey attrs
            mRemat = case lookupPrimAttr primTagAttrKey attrs of
              Just tag | Text.isPrefixOf (Text.pack "remat_bwd:") tag -> Just tag
              _ -> Nothing
            attrs1 = maybe emptyPrimAttrs (\lay -> insertPrimAttr layoutHintAttrKey lay emptyPrimAttrs) mLay
            attrs2 = maybe attrs1 (\tag -> insertPrimAttr primTagAttrKey tag attrs1) mRemat
        pure $ case (mLay, mRemat) of
          (Nothing, Nothing) -> inner'
          _ -> mkAnnotateNode attrs2 inner'

    goHNodes :: (Distinct n) => Scope n -> HNodeArgs n specs -> State CanonState (HNodeArgs n specs)
    goHNodes _ HNNil = pure HNNil
    goHNodes sc (HNCons n rest) = HNCons <$> goNode sc n <*> goHNodes sc rest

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
        pure $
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
        let mkZeroFor :: forall c. (TensorScalar c) => Maybe (RawExpr n c)
            mkZeroFor = case eqT @c @Double of
              Just Refl -> Just (mkLit (0.0 :: Double))
              Nothing -> case eqT @c @Float of
                Just Refl -> Just (mkLit (0.0 :: Float))
                Nothing -> case eqT @c @Int64 of
                  Just Refl -> Just (mkLit (0 :: Int64))
                  Nothing -> case eqT @c @Int32 of
                    Just Refl -> Just (mkLit (0 :: Int32))
                    Nothing -> Nothing
            combineScaled :: forall c. (Num c, TensorScalar c) => RawExpr n c -> RawExpr n c -> Maybe (RawExpr n c)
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
                | EUnOp _ UNeg l0 <- l, rawExprDigest l0 == rawExprDigest r, exprKnownFinite r, Just z <- mkZeroFor @b -> z
                | EUnOp _ UNeg r0 <- r, rawExprDigest l == rawExprDigest r0, exprKnownFinite l, Just z <- mkZeroFor @b -> z
              (BSub, l, ELit _ b) | isZeroVal b -> l
              (BSub, ELit _ a, r) | isZeroVal a -> mkUnOp UNeg r
              (BSub, EBinOp _ BSub a b, c)
                | rawExprDigest a == rawExprDigest c && exprKnownFinite a -> mkUnOp UNeg b
              (BSub, EBinOp _ BAdd a b, c)
                | rawExprDigest a == rawExprDigest c && exprKnownFinite a -> b
                | rawExprDigest b == rawExprDigest c && exprKnownFinite b -> a
              (BSub, l, r)
                | rawExprDigest l == rawExprDigest r && exprKnownFinite l, Just z <- mkZeroFor @b -> z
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
        pure
          ( case c' of
              ELit _ bv -> if bv then tS else fS
              _ -> case (eqT @b @Bool, tS, fS) of
                (Just Refl, ELit _ True, ELit _ False) -> c'
                (Just Refl, ELit _ False, ELit _ True) -> mkUnOp UNot c'
                _ -> case (tS, fS) of
                  (ESelect _ c2 t2 (ELit _ z2), ELit _ z1)
                    | isZeroVal z1 && isZeroVal z2 ->
                        mkSelect (mkBinOp BAnd c' c2) t2 fS
                  _ -> if rawExprDigest tS == rawExprDigest fS then tS else mkSelect c' tS fS,
            em3
          )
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
        pure
          ( case c' of
              ELit _ bv -> if bv then tS else fS
              _ -> case (tS, fS) of
                (EIf _ c2 t2 (ELit _ z2), ELit _ z1)
                  | isZeroVal z1 && isZeroVal z2 ->
                      mkIf (mkBinOp BAnd c' c2) t2 fS
                _ -> if rawExprDigest tS == rawExprDigest fS then tS else mkIf c' tS fS,
            em3
          )
      ELet _ b@(Binder _) rhs body -> do
        (rhs', em1) <- goExprM sc em rhs
        (body', _) <- withExtendedScope sc b (\sc' -> goExprM sc' (unsafeCoerce em1) body)
        (bodyFreeSc, _) <- exprMetaCached body'
        if not (IS.member (binderId b) bodyFreeSc)
          then do
            (_, rhsPure) <- exprMetaCached rhs'
            -- b is provably absent from body', so strengthening body' to outer scope n is O(1).
            pure (if rhsPure then unsafeCoerce body' else mkLet b rhs' body', em1)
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

    goSlice :: (Distinct n) => Scope n -> STMTabSlice n b -> State CanonState (STMTabSlice n b)
    goSlice sc s =
      STMTabSlice (smsTabId s)
        <$> goExprScoped sc (smsRowOff s)
        <*> goExprScoped sc (smsColOff s)
        <*> goExprScoped sc (smsRows s)
        <*> goExprScoped sc (smsCols s)
        <*> goExprScoped sc (smsRowStride s)
        <*> pure (smsOp s)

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
          EUnOp _ UNot x -> mkUnOp UNot (simplifyWithKnownCond kt kf x)
          EBinOp _ BAnd x y -> mkBinOp BAnd (simplifyWithKnownCond kt kf x) (simplifyWithKnownCond kt kf y)
          EBinOp _ BOr x y -> mkBinOp BOr (simplifyWithKnownCond kt kf x) (simplifyWithKnownCond kt kf y)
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
          <$> goSlice sc sA
          <*> goSlice sc sB
          <*> goSlice sc sC

--------------------------------------------------------------------------------
-- 4. Contraction Operand Isomorphism Absorption (`absorbIsoOperand`)
--------------------------------------------------------------------------------

absorbIsoOperand ::
  forall n a.
  (TensorScalar a) =>
  ContractOperand n a ->
  ContractOperand n a
absorbIsoOperand op@(ContractOperand rawN labels) =
  case stripAnn rawN of
    NReindex _ (MorphIso iso) inner ->
      case transformLabels iso labels of
        Just labels' -> absorbIsoOperand (ContractOperand inner labels')
        Nothing -> op
    NFor _ sh b body ->
      case stripAnnE body of
        EIndex _ inner ix ->
          case transformForPerm sh (binderId b) labels ix of
            Just labels' ->
              case tryCloseNode inner of
                Just closedInner -> absorbIsoOperand (ContractOperand (sinkClosedNode closedInner) labels')
                Nothing -> op
            Nothing -> op
        _ -> op
    _ -> op
  where
    stripAnn :: RawNode m j b -> RawNode m j b
    stripAnn (NAnnotate _ _ inner) = stripAnn inner
    stripAnn n = n

    stripAnnE :: RawExpr m b -> RawExpr m b
    stripAnnE (EAnnotate _ _ inner) = stripAnnE inner
    stripAnnE e = e

    leafPaths :: SIx p -> [([Bool], DimSpec)]
    leafPaths = go []
      where
        go :: [Bool] -> SIx p -> [([Bool], DimSpec)]
        go _ SIxUnit = []
        go p (SIxTagged _ a) = go p a
        go p (SIxProd a b) = go (p <> [False]) a <> go (p <> [True]) b
        go p s = case sixFlatDims s of
          [d] -> [(p, d)]
          _ -> []

    extractVarProj :: forall m q. Int -> RawIx m q -> Maybe [Bool]
    extractVarProj v0 = go []
      where
        go :: forall r. [Bool] -> RawIx m r -> Maybe [Bool]
        go acc (RIxVar v' _) = if nameId v' == v0 then Just acc else Nothing
        go acc (RIxFst e) = go (False : acc) e
        go acc (RIxSnd e) = go (True : acc) e
        go acc (RIxTag _ e) = go acc e
        go acc (RIxUntag e) = go acc e
        go _ _ = Nothing

    transformForPerm :: forall m p q. SIx p -> Int -> [Int] -> RawIx m q -> Maybe [Int]
    transformForPerm sh v ls ix =
      let srcLeaves = leafPaths sh
       in if length srcLeaves /= length ls
            then Nothing
            else
              let indexedSrc = zip3 [0 :: Int ..] srcLeaves ls
                  matchIx :: forall r. RawIx m r -> Maybe [(Int, Int)]
                  matchIx e = case e of
                    RIxPair a b -> (<>) <$> matchIx a <*> matchIx b
                    RIxTag _ a -> matchIx a
                    RIxUntag a -> matchIx a
                    _
                      | null (sixFlatDims (rawIxShape e)) -> Just []
                      | otherwise -> do
                          path <- extractVarProj v e
                          let subDims = sixFlatDims (rawIxShape e)
                              matched =
                                [ (pos, lbl, d)
                                | (pos, (p, d), lbl) <- indexedSrc,
                                  path `isPrefixOf` p
                                ]
                          if map (\(_, _, d) -> d) matched == subDims
                            then Just [(pos, lbl) | (pos, lbl, _) <- matched]
                            else Nothing
               in do
                    pairs <- matchIx ix
                    let posSet = IS.fromList (map fst pairs)
                    if length pairs == length ls && IS.size posSet == length ls
                      then Just (map snd pairs)
                      else Nothing

    transformLabels :: IxIso p q -> [Int] -> Maybe [Int]
    transformLabels iso ls = case iso of
      IsoRefl _ -> Just ls
      IsoAssocL {} -> Just ls
      IsoAssocR {} -> Just ls
      IsoUnitL {} -> Just ls
      IsoUnitLInv {} -> Just ls
      IsoUnitR {} -> Just ls
      IsoUnitRInv {} -> Just ls
      IsoTag {} -> Just ls
      IsoUntag {} -> Just ls
      IsoReshape sSrc sDst ->
        if sixFlatDims sSrc == sixFlatDims sDst then Just ls else Nothing
      IsoSwap sA _ ->
        let k = length (sixFlatDims sA)
         in if k <= length ls
              then let (aLs, bLs) = splitAt k ls in Just (bLs <> aLs)
              else Nothing
      IsoProd f g ->
        let k = length (sixFlatDims (isoSrc f))
         in if k <= length ls
              then do
                let (ls1, ls2) = splitAt k ls
                ls1' <- transformLabels f ls1
                ls2' <- transformLabels g ls2
                Just (ls1' <> ls2')
              else Nothing
      IsoComp g f -> do
        ls1 <- transformLabels f ls
        transformLabels g ls1
      _ -> Nothing

--------------------------------------------------------------------------------
-- 5. Scoped-Node Lifting & Local-STRef Inlining (Foil-Scoped, Capture-Avoiding)
--------------------------------------------------------------------------------

data SomeSIxName (n :: S) where
  SomeSIxName :: !(SIx i) -> !(Name IxR n) -> SomeSIxName n

sinkScopeList :: (DExt n l) => [SomeSIxName n] -> [SomeSIxName l]
sinkScopeList = map (\(SomeSIxName sh nm) -> SomeSIxName sh (sinkName nm))

-- | Lift any non-closed nested 'RawNode's (e.g., 'NAssocScan', 'NScan',
-- 'NFor', 'NReindex', 'NAnnotate' capturing an enclosing index variable) into
-- closed batched nodes, and β-inline any 'NFor' inside 'ERunSTScalar'/'NRunST'
-- that captures local 'EReadSTRef'/'EReadMTab'.
liftScopedNodesMulti :: [SomeRawNode] -> [SomeRawNode]
liftScopedNodesMulti = map (\(SomeRawNode n) -> SomeRawNode (liftScopedNodes n))

liftScopedNodes :: forall i a. (TensorScalar a) => RawNode VoidS i a -> RawNode VoidS i a
liftScopedNodes root0
  | not (needsLiftOrInline root0) = root0
  | otherwise =
      let root1 = evalState (inlineSTRefNodesClosedM root0) Map.empty
       in evalState (liftClosedM root1) Map.empty
  where
    nodeUsesLocalST :: RawNode n j b -> Bool
    nodeUsesLocalST node
      | nodeIsClosed node = False
      | otherwise = case node of
          NFor _ _ _ body ->
            let s = analyzeExprSummary Map.empty body
             in not (IS.null (esReadRefs s)) || not (IS.null (esReadMTabs s))
          NReindex _ _ inner -> nodeUsesLocalST inner
          NAnnotate _ _ inner -> nodeUsesLocalST inner
          _ -> False

    -- Guaranteed O(|V|+|E|) memoized check via DagWalk.runMemoDagNode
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
                  if not (nodeIsClosed target) || nodeUsesLocalST target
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

    -- Step 1: β-inline EIndex whose target captures local STRef/MTab
    inlineSTRefNodesClosedM :: forall j b. (TensorScalar b) => RawNode VoidS j b -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode VoidS j b)
    inlineSTRefNodesClosedM node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just (FusedNodeBox sh' (n' :: RawNode VoidS j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- inlineSTRefNodesNodeWork emptyScope node
          modify' (Map.insert dig (FusedNodeBox sh0 res))
          pure res

    inlineSTRefNodesNodeM :: forall n j b. (Distinct n, TensorScalar b) => Scope n -> RawNode n j b -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode n j b)
    inlineSTRefNodesNodeM sc node = case tryCloseNode node of
      Just closed -> sinkClosedNode <$> inlineSTRefNodesClosedM closed
      Nothing -> inlineSTRefNodesNodeWork sc node

    inlineSTRefNodesNodeWork :: forall n j b. (Distinct n, TensorScalar b) => Scope n -> RawNode n j b -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode n j b)
    inlineSTRefNodesNodeWork sc = \case
      n@(NInput {}) -> pure n
      NFor _ sh b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          mkFor sh b <$> inlineSTRefNodesExprM sc' body
      NReindex _ morph inner -> mkReindex morph <$> inlineSTRefNodesNodeM sc inner
      NScatter _ cm si sj b@(Binder _) ix val ->
        withExtendedScope sc b $ \sc' ->
          mkScatter cm si sj b <$> inlineSTRefNodesIxM sc' ix <*> inlineSTRefNodesExprM sc' val
      NRunAccum _ cm sh (AccumProgram stms) ->
        mkRunAccum cm sh . AccumProgram <$> mapM (inlineSTRefNodesAccM sc) stms
      NRunST _ sh (STProgram stms outId) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunST sh . (`STProgram` outId) <$> mapM (inlineSTRefNodesSTM scL) stms
      NRunSTOut _ (STMultiCall _ stms outs) outIdx ->
        withSTBlockScope sc stms $ \scL -> do
          stms' <- mapM (inlineSTRefNodesSTM scL) stms
          pure (mkRunSTOut (mkSTMultiCall stms' outs) outIdx)
      NScan _ sh initE xs bC@(Binder _) bX@(Binder _) stepE -> do
        initE' <- inlineSTRefNodesExprM sc initE
        xs' <- inlineSTRefNodesNodeM sc xs
        stepE' <-
          withExtendedScope sc bC $ \sc1 ->
            withExtendedScope sc1 bX $ \sc2 ->
              inlineSTRefNodesExprM sc2 stepE
        pure (mkScan sh initE' xs' bC bX stepE')
      NAssocScan _ mon sh xs -> mkAssocScan mon sh <$> inlineSTRefNodesNodeM sc xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand op ls) -> (`ContractOperand` ls) <$> inlineSTRefNodesNodeM sc op) (csOperands spec)
        pure (mkContract sr spec {csOperands = ops'})
      NKernelPrim _ call outIdx -> do
        args' <- inlineSTRefNodesHNM sc (kcArgs call)
        pure (mkKernelPrimOut (mkKernelCall (kcSpec call) args') outIdx)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> inlineSTRefNodesHNM sc ctxs
          <*> pure st
          <*> pure diag
          <*> inlineSTRefNodesNodeM sc initN
          <*> inlineSTRefNodesClosedM stepBody
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> inlineSTRefNodesNodeM sc inner

    inlineSTRefNodesHNM :: (Distinct n) => Scope n -> HNodeArgs n ts -> State (Map.Map Digest (FusedNodeBox VoidS)) (HNodeArgs n ts)
    inlineSTRefNodesHNM _ HNNil = pure HNNil
    inlineSTRefNodesHNM sc (HNCons n r) = HNCons <$> inlineSTRefNodesNodeM sc n <*> inlineSTRefNodesHNM sc r

    inlineSTRefNodesAccM :: forall n k c. (Distinct n, TensorScalar c) => Scope n -> AccumStmt n k c -> State (Map.Map Digest (FusedNodeBox VoidS)) (AccumStmt n k c)
    inlineSTRefNodesAccM sc = \case
      AccumWrite ix v -> AccumWrite <$> inlineSTRefNodesIxM sc ix <*> inlineSTRefNodesExprM sc v
      AccumParFor sh b@(Binder _) bd ->
        withExtendedScope sc b $ \sc' ->
          AccumParFor sh b <$> mapM (inlineSTRefNodesAccM sc') bd
      AccumWhen c bd -> AccumWhen <$> inlineSTRefNodesExprM sc c <*> mapM (inlineSTRefNodesAccM sc) bd

    inlineSTRefNodesSTM :: forall n. (Distinct n) => Scope n -> STStmt n -> State (Map.Map Digest (FusedNodeBox VoidS)) (STStmt n)
    inlineSTRefNodesSTM sc = \case
      STNewRef r e -> STNewRef r <$> inlineSTRefNodesExprM sc e
      STWriteRef r e -> STWriteRef r <$> inlineSTRefNodesExprM sc e
      STNewMTab t sh n -> STNewMTab t sh <$> inlineSTRefNodesNodeM sc n
      STWriteMTab t sh ix e -> STWriteMTab t sh <$> inlineSTRefNodesIxM sc ix <*> inlineSTRefNodesExprM sc e
      STAtomicAddMTab t sh ix e -> STAtomicAddMTab t sh <$> inlineSTRefNodesIxM sc ix <*> inlineSTRefNodesExprM sc e
      STFor sh b@(Binder _) bd ->
        withExtendedScope sc b $ \sc' ->
          STFor sh b <$> mapM (inlineSTRefNodesSTM sc') bd
      STParFor sh b@(Binder _) bd ->
        withExtendedScope sc b $ \sc' ->
          STParFor sh b <$> mapM (inlineSTRefNodesSTM sc') bd
      STWhile c bd -> STWhile <$> inlineSTRefNodesExprM sc c <*> mapM (inlineSTRefNodesSTM sc) bd
      STWhen c bd -> STWhen <$> inlineSTRefNodesExprM sc c <*> mapM (inlineSTRefNodesSTM sc) bd
      STReduce m sh b@(Binder _) bd r ->
        withExtendedScope sc b $ \sc' ->
          STReduce m sh b <$> inlineSTRefNodesExprM sc' bd <*> pure r
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> inlineSlice sA <*> inlineSlice sB <*> inlineSlice sC <*> pure tri
      where
        inlineSlice :: forall a0. STMTabSlice n a0 -> State (Map.Map Digest (FusedNodeBox VoidS)) (STMTabSlice n a0)
        inlineSlice s =
          STMTabSlice (smsTabId s)
            <$> inlineSTRefNodesExprM sc (smsRowOff s)
            <*> inlineSTRefNodesExprM sc (smsColOff s)
            <*> inlineSTRefNodesExprM sc (smsRows s)
            <*> inlineSTRefNodesExprM sc (smsCols s)
            <*> inlineSTRefNodesExprM sc (smsRowStride s)
            <*> pure (smsOp s)

    inlineSTRefNodesIxM :: (Distinct n) => Scope n -> RawIx n k -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawIx n k)
    inlineSTRefNodesIxM sc = \case
      RIxPair a b -> RIxPair <$> inlineSTRefNodesIxM sc a <*> inlineSTRefNodesIxM sc b
      RIxFst p -> RIxFst <$> inlineSTRefNodesIxM sc p
      RIxSnd p -> RIxSnd <$> inlineSTRefNodesIxM sc p
      RIxInL s a -> RIxInL s <$> inlineSTRefNodesIxM sc a
      RIxInR s b -> RIxInR s <$> inlineSTRefNodesIxM sc b
      RIxTag p a -> RIxTag p <$> inlineSTRefNodesIxM sc a
      RIxUntag a -> RIxUntag <$> inlineSTRefNodesIxM sc a
      RIxApplyIso iso a -> RIxApplyIso iso <$> inlineSTRefNodesIxM sc a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> inlineSTRefNodesIxM sc a
      RIxFromOrd s e -> RIxFromOrd s <$> inlineSTRefNodesExprM sc e
      other -> pure other

    inlineSTRefNodesHM :: (Distinct n) => Scope n -> HExprArgs n ts -> State (Map.Map Digest (FusedNodeBox VoidS)) (HExprArgs n ts)
    inlineSTRefNodesHM _ HANil = pure HANil
    inlineSTRefNodesHM sc (HACons e r) = HACons <$> inlineSTRefNodesExprM sc e <*> inlineSTRefNodesHM sc r

    inlineSTRefNodesExprM :: forall n c. (Distinct n, TensorScalar c) => Scope n -> RawExpr n c -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawExpr n c)
    inlineSTRefNodesExprM sc = \case
      EIndex _ target ix -> do
        ix' <- inlineSTRefNodesIxM sc ix
        if nodeUsesLocalST target
          then inlineTargetST sc target ix'
          else mkIndex <$> inlineSTRefNodesNodeM sc target <*> pure ix'
      EOrd _ ix -> mkOrd <$> inlineSTRefNodesIxM sc ix
      EUnOp _ op x -> mkUnOp op <$> inlineSTRefNodesExprM sc x
      EBinOp _ op x y -> mkBinOp op <$> inlineSTRefNodesExprM sc x <*> inlineSTRefNodesExprM sc y
      ECmp _ op x y -> mkCmp op <$> inlineSTRefNodesExprM sc x <*> inlineSTRefNodesExprM sc y
      ESelect _ c t f -> mkSelect <$> inlineSTRefNodesExprM sc c <*> inlineSTRefNodesExprM sc t <*> inlineSTRefNodesExprM sc f
      EIf _ c t f -> mkIf <$> inlineSTRefNodesExprM sc c <*> inlineSTRefNodesExprM sc t <*> inlineSTRefNodesExprM sc f
      ELet _ b@(Binder _) r bd ->
        mkLet b <$> inlineSTRefNodesExprM sc r <*> withExtendedScope sc b (`inlineSTRefNodesExprM` bd)
      ECast _ x -> mkCast <$> inlineSTRefNodesExprM sc x
      ERealPart _ x -> mkRealPart <$> inlineSTRefNodesExprM sc x
      EImagPart _ x -> mkImagPart <$> inlineSTRefNodesExprM sc x
      EMkComplex _ r im -> mkMkComplex <$> inlineSTRefNodesExprM sc r <*> inlineSTRefNodesExprM sc im
      EReduce _ m s b@(Binder _) bd ->
        withExtendedScope sc b $ \sc' ->
          mkReduce m s b <$> inlineSTRefNodesExprM sc' bd
      EScalarPrim _ sp args -> mkScalarPrim sp <$> inlineSTRefNodesHM sc args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> inlineSTRefNodesExprM sc x
      EReadMTab _ t sh ix -> mkReadMTab t sh <$> inlineSTRefNodesIxM sc ix
      ERunSTScalar _ (STProgram stms (RawExprS res)) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunSTScalar <$> (STProgram <$> mapM (inlineSTRefNodesSTM scL) stms <*> (RawExprS <$> inlineSTRefNodesExprM scL res))
      EGuardedAffine _ aff ix b@(Binder _) bd -> do
        ix' <- inlineSTRefNodesIxM sc ix
        bd' <- withExtendedScope sc b (`inlineSTRefNodesExprM` bd)
        pure (mkGuardedAffine aff ix' b bd')
      other -> pure other
      where
        inlineTargetST :: forall m k. (Distinct m) => Scope m -> RawNode m k c -> RawIx m k -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawExpr m c)
        inlineTargetST scM tgt ix = case tgt of
          NFor _ _ b body ->
            inlineSTRefNodesExprM scM (substSingleIx scM b ix body)
          NAnnotate _ _ inner -> inlineTargetST scM inner ix
          NReindex _ (MorphIso iso) inner -> inlineTargetST scM inner (simplifyApplyIso iso ix)
          NReindex _ (MorphPrism pr) inner -> inlineTargetST scM inner (RIxApplyPrism pr ix)
          NReindex _ (MorphAffine aff) inner ->
            withFresh scM $ \bDv scDv ->
              withDistinctExt (binderExt bDv) $
                mkGuardedAffine aff ix bDv <$> inlineTargetST scDv (sinkNode inner) (RIxVar (nameOf bDv) (rawNodeShape inner))
          _ -> mkIndex <$> inlineSTRefNodesNodeM scM tgt <*> pure ix

    -- Step 2: Lift nested nodes capturing outer index variables into batched nodes
    liftClosedM :: forall j b. (TensorScalar b) => RawNode VoidS j b -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode VoidS j b)
    liftClosedM node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just (FusedNodeBox sh' (n' :: RawNode VoidS j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- liftNodeWork emptyScope [] node
          modify' (Map.insert dig (FusedNodeBox sh0 res))
          pure res

    liftNodeM ::
      forall n j b.
      (Distinct n, TensorScalar b) =>
      Scope n ->
      [SomeSIxName n] ->
      RawNode n j b ->
      State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode n j b)
    liftNodeM sc env node = case tryCloseNode node of
      Just closed -> sinkClosedNode <$> liftClosedM closed
      Nothing -> liftNodeWork sc env node

    liftNodeWork ::
      forall n j b.
      (Distinct n, TensorScalar b) =>
      Scope n ->
      [SomeSIxName n] ->
      RawNode n j b ->
      State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode n j b)
    liftNodeWork sc env = \case
      n@(NInput {}) -> pure n
      NFor _ sh b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          mkFor sh b <$> liftExprM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env) body
      NReindex _ morph inner -> mkReindex morph <$> liftNodeM sc env inner
      NScatter _ cm si sj b@(Binder _) ix val ->
        withExtendedScope sc b $ \sc' -> do
          let env' = SomeSIxName sj (nameOf b) : sinkScopeList env
          mkScatter cm si sj b <$> liftIxM sc' env' ix <*> liftExprM sc' env' val
      NRunAccum _ cm sh (AccumProgram stms) ->
        mkRunAccum cm sh . AccumProgram <$> mapM (liftAccM sc env) stms
      NRunST _ sh (STProgram stms outId) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunST sh . (`STProgram` outId) <$> mapM (liftSTM scL (sinkScopeList env)) stms
      NRunSTOut _ (STMultiCall _ stms outs) outIdx ->
        withSTBlockScope sc stms $ \scL -> do
          stms' <- mapM (liftSTM scL (sinkScopeList env)) stms
          pure (mkRunSTOut (mkSTMultiCall stms' outs) outIdx)
      NScan _ sh initE xs bC@(Binder _) bX@(Binder _) stepE -> do
        initE' <- liftExprM sc env initE
        xs' <- liftNodeM sc env xs
        stepE' <-
          withExtendedScope sc bC $ \sc1 ->
            withExtendedScope sc1 bX $ \sc2 ->
              case dExtTrans (binderExt bC) (binderExt bX) of
                Ext -> liftExprM sc2 (sinkScopeList env) stepE
        pure (mkScan sh initE' xs' bC bX stepE')
      NAssocScan _ mon sh xs -> mkAssocScan mon sh <$> liftNodeM sc env xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand op ls) -> (`ContractOperand` ls) <$> liftNodeM sc env op) (csOperands spec)
        pure (mkContract sr spec {csOperands = ops'})
      NKernelPrim _ call outIdx -> do
        args' <- liftHNM sc env (kcArgs call)
        pure (mkKernelPrimOut (mkKernelCall (kcSpec call) args') outIdx)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> liftHNM sc env ctxs
          <*> pure st
          <*> pure diag
          <*> liftNodeM sc env initN
          <*> liftClosedM stepBody
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> liftNodeM sc env inner

    liftHNM :: (Distinct n) => Scope n -> [SomeSIxName n] -> HNodeArgs n ts -> State (Map.Map Digest (FusedNodeBox VoidS)) (HNodeArgs n ts)
    liftHNM _ _ HNNil = pure HNNil
    liftHNM sc env (HNCons n r) = HNCons <$> liftNodeM sc env n <*> liftHNM sc env r

    liftAccM :: (Distinct n, TensorScalar c) => Scope n -> [SomeSIxName n] -> AccumStmt n k c -> State (Map.Map Digest (FusedNodeBox VoidS)) (AccumStmt n k c)
    liftAccM sc env = \case
      AccumWrite ix v -> AccumWrite <$> liftIxM sc env ix <*> liftExprM sc env v
      AccumParFor sh b@(Binder _) bd ->
        withExtendedScope sc b $ \sc' ->
          AccumParFor sh b <$> mapM (liftAccM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env)) bd
      AccumWhen c bd -> AccumWhen <$> liftExprM sc env c <*> mapM (liftAccM sc env) bd

    liftSTM :: forall n. (Distinct n) => Scope n -> [SomeSIxName n] -> STStmt n -> State (Map.Map Digest (FusedNodeBox VoidS)) (STStmt n)
    liftSTM sc env = \case
      STNewRef r e -> STNewRef r <$> liftExprM sc env e
      STWriteRef r e -> STWriteRef r <$> liftExprM sc env e
      STNewMTab t sh n -> STNewMTab t sh <$> liftNodeM sc env n
      STWriteMTab t sh ix e -> STWriteMTab t sh <$> liftIxM sc env ix <*> liftExprM sc env e
      STAtomicAddMTab t sh ix e -> STAtomicAddMTab t sh <$> liftIxM sc env ix <*> liftExprM sc env e
      STFor sh b@(Binder _) bd ->
        withExtendedScope sc b $ \sc' ->
          STFor sh b <$> mapM (liftSTM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env)) bd
      STParFor sh b@(Binder _) bd ->
        withExtendedScope sc b $ \sc' ->
          STParFor sh b <$> mapM (liftSTM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env)) bd
      STWhile c bd -> STWhile <$> liftExprM sc env c <*> mapM (liftSTM sc env) bd
      STWhen c bd -> STWhen <$> liftExprM sc env c <*> mapM (liftSTM sc env) bd
      STReduce m sh b@(Binder _) bd r ->
        withExtendedScope sc b $ \sc' ->
          STReduce m sh b <$> liftExprM sc' (SomeSIxName sh (nameOf b) : sinkScopeList env) bd <*> pure r
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> liftSlice sA <*> liftSlice sB <*> liftSlice sC <*> pure tri
      where
        liftSlice :: forall a0. STMTabSlice n a0 -> State (Map.Map Digest (FusedNodeBox VoidS)) (STMTabSlice n a0)
        liftSlice s =
          STMTabSlice (smsTabId s)
            <$> liftExprM sc env (smsRowOff s)
            <*> liftExprM sc env (smsColOff s)
            <*> liftExprM sc env (smsRows s)
            <*> liftExprM sc env (smsCols s)
            <*> liftExprM sc env (smsRowStride s)
            <*> pure (smsOp s)

    liftIxM :: (Distinct n) => Scope n -> [SomeSIxName n] -> RawIx n k -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawIx n k)
    liftIxM sc env = \case
      RIxPair a b -> RIxPair <$> liftIxM sc env a <*> liftIxM sc env b
      RIxFst p -> RIxFst <$> liftIxM sc env p
      RIxSnd p -> RIxSnd <$> liftIxM sc env p
      RIxInL s a -> RIxInL s <$> liftIxM sc env a
      RIxInR s b -> RIxInR s <$> liftIxM sc env b
      RIxTag p a -> RIxTag p <$> liftIxM sc env a
      RIxUntag a -> RIxUntag <$> liftIxM sc env a
      RIxApplyIso iso a -> RIxApplyIso iso <$> liftIxM sc env a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> liftIxM sc env a
      RIxFromOrd s e -> RIxFromOrd s <$> liftExprM sc env e
      other -> pure other

    liftHM :: (Distinct n) => Scope n -> [SomeSIxName n] -> HExprArgs n ts -> State (Map.Map Digest (FusedNodeBox VoidS)) (HExprArgs n ts)
    liftHM _ _ HANil = pure HANil
    liftHM sc env (HACons e r) = HACons <$> liftExprM sc env e <*> liftHM sc env r

    liftExprM :: forall n c. (Distinct n, TensorScalar c) => Scope n -> [SomeSIxName n] -> RawExpr n c -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawExpr n c)
    liftExprM sc env = \case
      EIndex _ target ix -> do
        ix' <- liftIxM sc env ix
        let freeVs = esFreeIx (analyzeNodeSummary Map.empty target)
            capturing = [b | b@(SomeSIxName _ nm) <- env, IS.member (nameId nm) freeVs]
        case capturing of
          [] -> mkIndex <$> liftNodeM sc [] target <*> pure ix'
          _ -> liftIndexedTargetM sc env capturing target ix'
      EOrd _ ix -> mkOrd <$> liftIxM sc env ix
      EUnOp _ op x -> mkUnOp op <$> liftExprM sc env x
      EBinOp _ op x y -> mkBinOp op <$> liftExprM sc env x <*> liftExprM sc env y
      ECmp _ op x y -> mkCmp op <$> liftExprM sc env x <*> liftExprM sc env y
      ESelect _ c t f -> mkSelect <$> liftExprM sc env c <*> liftExprM sc env t <*> liftExprM sc env f
      EIf _ c t f -> mkIf <$> liftExprM sc env c <*> liftExprM sc env t <*> liftExprM sc env f
      ELet _ b@(Binder _) r bd ->
        mkLet b <$> liftExprM sc env r <*> withExtendedScope sc b (\sc' -> liftExprM sc' (sinkScopeList env) bd)
      ECast _ x -> mkCast <$> liftExprM sc env x
      ERealPart _ x -> mkRealPart <$> liftExprM sc env x
      EImagPart _ x -> mkImagPart <$> liftExprM sc env x
      EMkComplex _ r im -> mkMkComplex <$> liftExprM sc env r <*> liftExprM sc env im
      EReduce _ m s b@(Binder _) bd ->
        withExtendedScope sc b $ \sc' ->
          mkReduce m s b <$> liftExprM sc' (SomeSIxName s (nameOf b) : sinkScopeList env) bd
      EScalarPrim _ sp args -> mkScalarPrim sp <$> liftHM sc env args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> liftExprM sc env x
      EReadMTab _ t sh ix -> mkReadMTab t sh <$> liftIxM sc env ix
      ERunSTScalar _ (STProgram stms (RawExprS res)) ->
        withSTBlockScope sc stms $ \scL -> do
          let envL = sinkScopeList env
          mkRunSTScalar <$> (STProgram <$> mapM (liftSTM scL envL) stms <*> (RawExprS <$> liftExprM scL envL res))
      EGuardedAffine _ aff ix b@(Binder _) bd -> do
        ix' <- liftIxM sc env ix
        bd' <-
          withExtendedScope sc b $ \sc' ->
            liftExprM sc' (SomeSIxName (morphDst (MorphAffine aff)) (nameOf b) : sinkScopeList env) bd
        pure (mkGuardedAffine aff ix' b bd')
      other -> pure other

    liftIndexedTargetM ::
      forall n k c.
      (Distinct n, TensorScalar c) =>
      Scope n ->
      [SomeSIxName n] ->
      [SomeSIxName n] ->
      RawNode n k c ->
      RawIx n k ->
      State (Map.Map Digest (FusedNodeBox VoidS)) (RawExpr n c)
    liftIndexedTargetM sc _ [] target ix = mkIndex <$> liftNodeM sc [] target <*> pure ix
    liftIndexedTargetM sc fullEnv (SomeSIxName shB nmB : restCap) target ix =
      case liftNodeOverOne sc shB nmB target of
        Just lifted2D ->
          let restEnv = filter (\(SomeSIxName _ nm) -> nameId nm /= nameId nmB) fullEnv
           in liftIndexedTargetM sc restEnv restCap lifted2D (RIxPair (RIxVar nmB shB) ix)
        Nothing ->
          mkIndex <$> liftNodeM sc fullEnv target <*> pure ix

    liftNodeOverOne ::
      forall n bIx k c.
      (Distinct n, TensorScalar c) =>
      Scope n ->
      SIx bIx ->
      Name IxR n ->
      RawNode n k c ->
      Maybe (RawNode n (IxProd bIx k) c)
    liftNodeOverOne sc shB nmB target = case target of
      NFor _ shC bC@(Binder _) body ->
        let pSh = SIxProd shB shC
         in withFresh sc $ \bP scP ->
              let bIxE = RIxFst (RIxVar (nameOf bP) pSh)
                  cIxE = RIxSnd (RIxVar (nameOf bP) pSh)
                  sub0 = addSubstIx nmB bIxE (sinkSub (idSub :: Sub n n))
                  sub1 = extendSubSubstIx bC cIxE sub0
                  body' = substExpr scP sub1 body
               in Just (mkFor pSh bP body')
      NAnnotate _ _ inner ->
        liftNodeOverOne sc shB nmB inner
      NReindex _ (MorphIso iso) inner ->
        case liftNodeOverOne sc shB nmB inner of
          Just innerL -> Just (mkReindex (MorphIso (IsoProd (IsoRefl shB) iso)) innerL)
          Nothing -> Nothing
      NAssocScan _ mon shC xs ->
        let pSh = SIxProd shB shC
            xsL = case liftNodeOverOne sc shB nmB xs of
              Just l -> l
              Nothing ->
                withFresh sc $ \bP _ ->
                  mkFor pSh bP (mkIndex (sinkNode xs) (RIxSnd (RIxVar (nameOf bP) pSh)))
         in withFresh sc $ \bOut sc1 ->
              withFresh sc1 $ \bAcc sc2 ->
                let ext02 = dExtTrans (binderExt bOut) (binderExt bAcc)
                 in case ext02 of
                      Ext ->
                        let outTabNm = sinkName (nameOf bOut)
                            accRefNm = nameOf bAcc
                            initNode = withFresh sc2 $ \bInit _ -> mkFor pSh bInit (sinkClosedExpr (msEmpty mon))
                            stms =
                              [ STNewMTab outTabNm pSh initNode,
                                withFresh sc2 $ \bB (scB :: Scope lB) ->
                                  let ext0B = dExtTrans ext02 (binderExt bB)
                                   in case ext0B of
                                        Ext ->
                                          let accRefB = sinkName accRefNm
                                              outTabB = sinkName outTabNm :: Name MTabR lB
                                              xsLB = sinkNode xsL :: RawNode lB (IxProd bIx k) c
                                           in STParFor
                                                shB
                                                bB
                                                [ STNewRef accRefB (sinkClosedExpr (msEmpty mon)),
                                                  withFresh scB $ \bT scT ->
                                                    let bIxT = RIxVar (sinkName (nameOf bB)) shB
                                                        tIxT = RIxVar (nameOf bT) shC
                                                        accRefT = sinkName accRefB
                                                        outTabT = sinkName outTabB
                                                        xsLT = sinkNode xsLB
                                                        stepSub =
                                                          case mon of
                                                            MonoidSpec {msLhsBinder = bL, msRhsBinder = bR, msCombine = combE} ->
                                                              let s1 = extendSubSubstSc bL (mkReadSTRef @c accRefT) emptyVoidSub
                                                                  s2 = extendSubSubstSc bR (mkIndex xsLT (RIxPair bIxT tIxT)) s1
                                                               in substExpr scT s2 combE
                                                     in STFor
                                                          shC
                                                          bT
                                                          [ STWriteRef accRefT stepSub,
                                                            STWriteMTab outTabT pSh (RIxPair bIxT tIxT) (mkReadSTRef @c accRefT)
                                                          ]
                                                ]
                              ]
                         in Just (mkRunST pSh (STProgram stms outTabNm))
      NScan _ shC initE xs bC@(Binder _) bX@(Binder _) stepE ->
        let pSh = SIxProd shB shC
            xsL = case liftNodeOverOne sc shB nmB xs of
              Just l -> l
              Nothing ->
                withFresh sc $ \bP _ ->
                  mkFor pSh bP (mkIndex (sinkNode xs) (RIxSnd (RIxVar (nameOf bP) pSh)))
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
                                      subI = addSubstIx nmB bIxI (sinkSub (idSub :: Sub n n))
                                   in mkFor pSh bInit (substExpr scInit subI initE)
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
                                              subB = addSubstIx nmB bIxE (sinkSub (idSub :: Sub n n))
                                              initE_b = substExpr scB subB initE
                                           in STParFor
                                                shB
                                                bB
                                                [ STNewRef accRefB initE_b,
                                                  withFresh scB $ \bT scT ->
                                                    case dExtTrans ext0B (binderExt bT) of
                                                      Ext ->
                                                        let bIxT = RIxVar (sinkName (nameOf bB)) shB
                                                            tIxT = RIxVar (nameOf bT) shC
                                                            accRefT = sinkName accRefB
                                                            outTabT = sinkName outTabB
                                                            xsLT = sinkNode xsLB
                                                            subT = addSubstIx nmB bIxT (sinkSub (idSub :: Sub n n))
                                                            subStep =
                                                              let s1 = extendSubSubstSc bC (mkReadSTRef @c accRefT) subT
                                                               in extendSubSubstSc bX (mkIndex xsLT (RIxPair bIxT tIxT)) s1
                                                            stepSub = substExpr scT subStep stepE
                                                         in STFor
                                                              shC
                                                              bT
                                                              [ STWriteRef accRefT stepSub,
                                                                STWriteMTab outTabT pSh (RIxPair bIxT tIxT) (mkReadSTRef @c accRefT)
                                                              ]
                                                ]
                              ]
                         in Just (mkRunST pSh (STProgram stms outTabNm))
      _ -> Nothing

--------------------------------------------------------------------------------
-- 6. Pure-Sparse Operand Elimination in `NContract` (eyeTab, diagMatTab, leviCivitaTab)
--------------------------------------------------------------------------------

-- | Eliminate pure-sparse Kronecker ('eyeTab', 'diagMatTab') and Levi-Civita
-- ('leviCivitaTab') operands from an 'NContract' hypergraph using exact
-- algebraic delta unification and epsilon-delta / permutation lowering.
trySimplifySparseContract ::
  forall n i a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  SomeSemiring a ->
  ContractSpec n i a ->
  Maybe (RawNode n i a)
trySimplifySparseContract sc sr spec =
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
  where
    -- 1. If any operand is a closed 2D @dense(i,j) + diag(i)*delta_{i,j}@ NFor
    -- (like @rbfKernelMatrix@), split the NContract into
    -- @NContract(dense) + NContract(diag)@ so the diagonal term collapses to O(N)
    -- and the dense kernel stays branch-free!
    trySplitDensePlusDiagOperand :: Maybe (RawNode n i a)
    trySplitDensePlusDiagOperand =
      case sr of
        SomeSemiring (_ :: Proxy srT)
          | Just Refl <- eqT @srT @StandardSR ->
              case (eqT @a @Double, eqT @a @Float) of
                (Just Refl, _) -> splitFirst [] (csOperands spec)
                (_, Just Refl) -> splitFirst [] (csOperands spec)
                _ -> Nothing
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
      case sr of
        SomeSemiring (_ :: Proxy srT)
          | Just Refl <- eqT @srT @StandardSR ->
              case (eqT @a @Double, eqT @a @Float) of
                (Just Refl, _) -> matchSymBin (csOperands spec)
                (_, Just Refl) -> matchSymBin (csOperands spec)
                _ -> Nothing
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
          disconnected = [ds | (v, ds) <- Map.toList verts, not (IS.member v outSet), not (IS.member v opVerts), not (IS.member v epsVerts)]
          hasDynDisc = any (\case DimDyn _ -> True; _ -> False) disconnected
          discFactor = foldl' (\acc ds -> case ds of DimStatic k -> acc * k; DimDyn _ -> acc) 1 disconnected
          totalScale = scale * discFactor
       in case (ops, epsList, hasDupOut, hasDynDisc, dummyIds, totalScale) of
            ([ContractOperand opN ls], [], False, False, [], 1)
              | ls == outLs,
                not (isNInput opN),
                Just Refl <- eqSIx (rawNodeShape opN) outSh ->
                  Just opN
            _
              | null epsList && not hasDupOut && not (null ops) && not hasDynDisc && not (null dummyIds) ->
                  let baseNode = mkContract sr (ContractSpec outSh outLs verts ops)
                   in if totalScale == 1
                        then Just baseNode
                        else case (eqT @a @Double, eqT @a @Float, eqT @a @Int64) of
                          (Just Refl, _, _) -> Just (scaleNumNode outSh totalScale baseNode)
                          (_, Just Refl, _) -> Just (scaleNumNode outSh totalScale baseNode)
                          (_, _, Just Refl) -> Just (scaleNumNode outSh totalScale baseNode)
                          _ -> Nothing
              | otherwise ->
                  case (eqT @a @Double, eqT @a @Float, eqT @a @Int64) of
                    (Just Refl, _, _) -> Just (lowerViaFor outSh scale outLs verts ops epsList)
                    (_, Just Refl, _) -> Just (lowerViaFor outSh scale outLs verts ops epsList)
                    (_, _, Just Refl) -> Just (lowerViaFor outSh scale outLs verts ops epsList)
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
      RawNode n i a
    lowerViaFor outSh scale outLs verts ops epsList =
      let outSet = IS.fromList outLs
          dummyIds = [v | (v, _) <- Map.toAscList verts, not (IS.member v outSet)]
          dummyShapes = [dimSpecToSIx (verts Map.! v) | v <- dummyIds]
       in withFresh sc $ \bOut scOut ->
            let outLeaves = splitFlatIx outSh (RIxVar (nameOf bOut) outSh)
                (outMap, dupEqs) =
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
                  RawExpr m a
                buildBody lblMap =
                  let opExprs =
                        [ let opSh = rawNodeShape opN
                              opLeaves = [lblMap IM.! l | l <- ls]
                              opIx = case rebuildShapeIx opSh opLeaves of
                                Just r -> r
                                Nothing ->
                                  case rebuildShapeIx opSh (zipWith coerceLeaf (flattenSIx opSh) opLeaves) of
                                    Just r -> r
                                    Nothing -> error "Fuse.trySimplifySparseContract: operand shape mismatch"
                           in mkIndex (sinkNode opN) opIx
                          | ContractOperand opN ls <- ops
                        ]
                      epsExprs =
                        [ let argOrds = [case lblMap IM.! l of SomeRawIx r -> mkOrd r | l <- ls]
                           in mkLeviCivitaPrim d argOrds
                          | (d, ls) <- epsList
                        ]
                      scaleExpr = [mkLit (fromIntegral scale) | scale /= 1]
                      allFactors = scaleExpr <> epsExprs <> opExprs
                   in case allFactors of
                        [] -> mkLit 1
                        [x] -> x
                        (x : xs) -> foldl' (mkBinOp BMul) x xs
                rawVal =
                  case dummyIds of
                    [] -> buildBody outMap
                    _ ->
                      case rebuildProdSIx dummyShapes of
                        SomeSIx dSh ->
                          withFresh scOut $ \bD _ ->
                            let dLeaves = splitFlatIx dSh (RIxVar (nameOf bD) dSh)
                                dMap = IM.fromList (zip dummyIds dLeaves)
                                outMapSunk = IM.map (\(SomeRawIx r) -> SomeRawIx (sinkIx r)) outMap
                                fullMap = IM.union outMapSunk dMap
                                mon = reifyMonoid @(Sum (Expr a))
                                bodyD = case dExtTrans (binderExt bOut) (binderExt bD) of Ext -> buildBody fullMap
                             in case simplifyReduceSparse scOut mon dSh bD bodyD of
                                  Just simp -> simp
                                  Nothing -> mkReduce mon dSh bD bodyD
                finalBody =
                  if null dupEqs
                    then rawVal
                    else mkIf (foldr1 (mkBinOp BAnd) (reverse dupEqs)) rawVal (mkLit 0)
             in mkFor outSh bOut finalBody

-- | True when a closed node is a KeOps-style symbolic 2D kernel @NFor@
-- (either pure dense or @dense + diag * kronecker@).
isSymbolicKernelForNode :: (TensorScalar c) => RawNode VoidS k c -> Bool
isSymbolicKernelForNode closedN =
  isSymbolicKernelFor closedN
    || case splitDensePlusDiagFor closedN of
      Just (denseN, _) -> isSymbolicKernelFor denseN
      Nothing -> False

-- | Pre-AD algebraic lowering of symbolic-kernel 'NContract' nodes (@K v@ and
-- thin multi-RHS @K V@ with @P <= 32@) into matrix-free 'NFor' \/ 'EReduce'
-- form. Guarantees that reverse-mode AD never materializes @O(N^2)@ primal or
-- adjoint kernel matrices when differentiating matrix-free operators like
-- @matvec (rbfMat x theta) alpha@ or @matmul (rbfMat x theta) Z@.
lowerSymbolicKernelContracts ::
  forall i a.
  (TensorScalar a) =>
  RawNode VoidS i a ->
  RawNode VoidS i a
lowerSymbolicKernelContracts root = evalState (goClosed root) Map.empty
  where
    goClosed :: forall j b. (TensorScalar b) => RawNode VoidS j b -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode VoidS j b)
    goClosed nd = do
      let dig = rawNodeDigest nd
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just (FusedNodeBox sh' (cached :: RawNode VoidS j' b'))
          | Just Refl <- eqT @b @b',
            Just Refl <- eqSIx (rawNodeShape nd) sh' ->
              pure cached
        _ -> do
          res <- goNode emptyScope nd
          modify' (Map.insert dig (FusedNodeBox (rawNodeShape res) res))
          pure res

    goNode :: forall n j b. (Distinct n, TensorScalar b) => Scope n -> RawNode n j b -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode n j b)
    goNode sc nd = case tryCloseNode nd of
      Just closedN -> sinkClosedNode <$> goClosedNode closedN
      Nothing -> goNodeOpen sc nd

    goClosedNode :: forall j b. (TensorScalar b) => RawNode VoidS j b -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode VoidS j b)
    goClosedNode nd = do
      let dig = rawNodeDigest nd
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just (FusedNodeBox sh' (cached :: RawNode VoidS j' b'))
          | Just Refl <- eqT @b @b',
            Just Refl <- eqSIx (rawNodeShape nd) sh' ->
              pure cached
        _ -> do
          res <- goNodeOpen emptyScope nd
          modify' (Map.insert dig (FusedNodeBox (rawNodeShape res) res))
          pure res

    goNodeOpen :: forall n j b. (Distinct n, TensorScalar b) => Scope n -> RawNode n j b -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawNode n j b)
    goNodeOpen sc = \case
      n@(NInput {}) -> pure n
      NFor _ sh b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          mkFor sh b <$> goExpr sc' body
      NReindex _ m inner -> mkReindex m <$> goNode sc inner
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
      NAssocScan _ mon sh inner -> mkAssocScan mon sh <$> goNode sc inner
      NScan _ sh initE xs bC@(Binder _) bX@(Binder _) stepE -> do
        initE' <- goExpr sc initE
        xs' <- goNode sc xs
        stepE' <-
          withExtendedScope sc bC $ \sc1 ->
            withExtendedScope sc1 bX $ \sc2 ->
              case dExtTrans (binderExt bC) (binderExt bX) of
                Ext -> goExpr sc2 stepE
        pure (mkScan sh initE' xs' bC bX stepE')
      NScatter _ cm si sj b@(Binder _) ix val ->
        withExtendedScope sc b $ \sc' ->
          mkScatter cm si sj b <$> goIx sc' ix <*> goExpr sc' val
      NRunST _ sh (STProgram stms resNm) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunST sh <$> (STProgram <$> mapM (goST scL) stms <*> pure resNm)
      NRunSTOut _ (STMultiCall _ stms outs) outIdx ->
        withSTBlockScope sc stms $ \scL -> do
          stms' <- mapM (goST scL) stms
          pure (mkRunSTOut (mkSTMultiCall stms' outs) outIdx)
      NRunAccum _ mon sh (AccumProgram stms) ->
        mkRunAccum mon sh . AccumProgram <$> mapM (goAccum sc) stms
      NKernelPrim _ call outIdx -> do
        args' <- goHNodes sc (kcArgs call)
        pure (mkKernelPrimOut (mkKernelCall (kcSpec call) args') outIdx)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> goHNodes sc ctxs
          <*> pure st
          <*> pure diag
          <*> goNode sc initN
          <*> goClosed stepBody
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> goNode sc inner

    goHNodes :: forall n ts. (Distinct n) => Scope n -> HNodeArgs n ts -> State (Map.Map Digest (FusedNodeBox VoidS)) (HNodeArgs n ts)
    goHNodes _ HNNil = pure HNNil
    goHNodes sc (HNCons n r) = HNCons <$> goNode sc n <*> goHNodes sc r

    goHExprs :: forall n ts. (Distinct n) => Scope n -> HExprArgs n ts -> State (Map.Map Digest (FusedNodeBox VoidS)) (HExprArgs n ts)
    goHExprs _ HANil = pure HANil
    goHExprs sc (HACons e r) = HACons <$> goExpr sc e <*> goHExprs sc r

    goIx :: forall n k. (Distinct n) => Scope n -> RawIx n k -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawIx n k)
    goIx sc = \case
      RIxPair a b -> RIxPair <$> goIx sc a <*> goIx sc b
      RIxFst a -> RIxFst <$> goIx sc a
      RIxSnd a -> RIxSnd <$> goIx sc a
      RIxInL s a -> RIxInL s <$> goIx sc a
      RIxInR s a -> RIxInR s <$> goIx sc a
      RIxApplyIso iso a -> RIxApplyIso iso <$> goIx sc a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx sc a
      RIxFromOrd s e -> RIxFromOrd s <$> goExpr sc e
      other -> pure other

    goExpr :: forall n c. (Distinct n, TensorScalar c) => Scope n -> RawExpr n c -> State (Map.Map Digest (FusedNodeBox VoidS)) (RawExpr n c)
    goExpr sc = \case
      EIndex _ nd ix -> mkIndex <$> goNode sc nd <*> goIx sc ix
      EOrd _ ix -> mkOrd <$> goIx sc ix
      EUnOp _ op x -> mkUnOp op <$> goExpr sc x
      EBinOp _ op x y -> mkBinOp op <$> goExpr sc x <*> goExpr sc y
      ECmp _ op x y -> mkCmp op <$> goExpr sc x <*> goExpr sc y
      ESelect _ c t f -> mkSelect <$> goExpr sc c <*> goExpr sc t <*> goExpr sc f
      EIf _ c t f -> mkIf <$> goExpr sc c <*> goExpr sc t <*> goExpr sc f
      ELet _ b@(Binder _) r bd ->
        mkLet b <$> goExpr sc r <*> withExtendedScope sc b (`goExpr` bd)
      ECast _ x -> mkCast <$> goExpr sc x
      ERealPart _ x -> mkRealPart <$> goExpr sc x
      EImagPart _ x -> mkImagPart <$> goExpr sc x
      EMkComplex _ r im -> mkMkComplex <$> goExpr sc r <*> goExpr sc im
      EReduce _ m s b@(Binder _) bd ->
        withExtendedScope sc b $ \sc' ->
          mkReduce m s b <$> goExpr sc' bd
      EScalarPrim _ sp args -> mkScalarPrim sp <$> goHExprs sc args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> goExpr sc x
      EReadMTab _ t sh ix -> mkReadMTab t sh <$> goIx sc ix
      ERunSTScalar _ (STProgram stms (RawExprS res)) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunSTScalar <$> (STProgram <$> mapM (goST scL) stms <*> (RawExprS <$> goExpr scL res))
      EGuardedAffine _ aff ix b@(Binder _) bd -> do
        ix' <- goIx sc ix
        bd' <- withExtendedScope sc b (`goExpr` bd)
        pure (mkGuardedAffine aff ix' b bd')
      other -> pure other

    goST :: forall n. (Distinct n) => Scope n -> STStmt n -> State (Map.Map Digest (FusedNodeBox VoidS)) (STStmt n)
    goST sc = \case
      STNewRef r e -> STNewRef r <$> goExpr sc e
      STWriteRef r e -> STWriteRef r <$> goExpr sc e
      STNewMTab t sh initN -> STNewMTab t sh <$> goNode sc initN
      STWriteMTab t sh ix e -> STWriteMTab t sh <$> goIx sc ix <*> goExpr sc e
      STAtomicAddMTab t sh ix e -> STAtomicAddMTab t sh <$> goIx sc ix <*> goExpr sc e
      STFor sh b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          STFor sh b <$> mapM (goST sc') body
      STParFor sh b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          STParFor sh b <$> mapM (goST sc') body
      STReduce m sh b@(Binder _) e r ->
        withExtendedScope sc b $ \sc' ->
          STReduce m sh b <$> goExpr sc' e <*> pure r
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> goSlice sc sA <*> goSlice sc sB <*> goSlice sc sC <*> pure tri
      STWhile c body -> STWhile <$> goExpr sc c <*> mapM (goST sc) body
      STWhen c body -> STWhen <$> goExpr sc c <*> mapM (goST sc) body

    goSlice :: forall n c. (Distinct n) => Scope n -> STMTabSlice n c -> State (Map.Map Digest (FusedNodeBox VoidS)) (STMTabSlice n c)
    goSlice sc s =
      STMTabSlice (smsTabId s)
        <$> goExpr sc (smsRowOff s)
        <*> goExpr sc (smsColOff s)
        <*> goExpr sc (smsRows s)
        <*> goExpr sc (smsCols s)
        <*> goExpr sc (smsRowStride s)
        <*> pure (smsOp s)

    goAccum :: forall n k c. (Distinct n, TensorScalar c) => Scope n -> AccumStmt n k c -> State (Map.Map Digest (FusedNodeBox VoidS)) (AccumStmt n k c)
    goAccum sc = \case
      AccumWrite ix e -> AccumWrite <$> goIx sc ix <*> goExpr sc e
      AccumParFor sh b@(Binder _) body ->
        withExtendedScope sc b $ \sc' ->
          AccumParFor sh b <$> mapM (goAccum sc') body
      AccumWhen c body -> AccumWhen <$> goExpr sc c <*> mapM (goAccum sc) body
