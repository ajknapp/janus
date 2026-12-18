{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Automatic IR pass ('recognizeContractions') that lifts nested @For@ +
-- @Reduce@ + semiring product expressions into multi-tensor 'NContract'
-- hypergraphs, and 'lowerUnaryContracts' which unifies surviving single-operand
-- 'NContract' nodes with the 'NFor' \/ 'EReduce' pipeline (enabling horizontal
-- fusion, CPU SIMD reductions, CUDA warp-shuffle \/ cooperative grid reductions,
-- and zero-copy transpose\/diagonal inlining).
module Janus.Tensor.Contract.Recognize
  ( -- * Automatic IR Contraction Recognition
    recognizeContractions,

    -- * Single-Operand & Open Contraction Unification
    lowerUnaryContracts,
    tryLowerContractToFor,
  )
where

import Control.Monad.State.Strict (State, evalState, execState, gets, modify', runState)
import Data.Complex (Complex)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Monoid (Sum (..))
import Data.Proxy (Proxy (..))
import Data.Typeable (Typeable, eqT, (:~:) (..))
import Data.Word (Word32, Word64)
import Janus.Tensor.Algebra
  ( AnyT (..),
    BooleanSR,
    LogSR,
    LogSumExp (..),
    MaxT (..),
    MinT (..),
    SomeSemiring (..),
    StandardSR,
    TensorScalar,
    TropicalMaxSR,
    TropicalMinSR,
    someSemiring,
  )
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder (..),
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
    unsafeBinderAtId,
    unsafeCoerceBinderScope,
    withDistinctExt,
    withFresh,
    withFresh2,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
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
    ScalarUnOp (..),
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
    mkMkComplex,
    mkOrd,
    mkRawIxPair,
    mkRawIxTag,
    mkReadMTab,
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
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    reifyMonoid,
    sinkClosedNode,
    sinkNode,
    tryCloseNode,
  )
import Janus.Tensor.Index
  ( DimSpec,
    IxIso (..),
    SIx (..),
    SomeSIx (..),
    eqSIx,
    isoSrc,
    sixFlatDims,
    sixStaticSize,
  )
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- Foil Scope Traversal Helpers
--------------------------------------------------------------------------------

withExtendedScope ::
  (Distinct n) =>
  Scope n ->
  NameBinder r n l ->
  ((Distinct l, DExt n l) => Scope l -> a) ->
  a
withExtendedScope sc b k =
  case binderExt b of
    Ext -> withDistinctExt (binderExt b) (k (extendScope sc b))
{-# INLINE withExtendedScope #-}

maxLocalSTId :: [STStmt l] -> Int
maxLocalSTId = foldl' go (-1)
  where
    go :: Int -> STStmt m -> Int
    go !acc = \case
      STNewRef r _ -> max acc (nameId r)
      STNewMTab t _ _ -> max acc (nameId t)
      STFor _ _ body -> max acc (maxLocalSTId body)
      STParFor _ _ body -> max acc (maxLocalSTId body)
      STWhile _ body -> max acc (maxLocalSTId body)
      STWhen _ body -> max acc (maxLocalSTId body)
      _ -> acc

withSTBlockScope ::
  forall n l a.
  (Distinct n, DExt n l) =>
  Scope n ->
  [STStmt l] ->
  ((Distinct l) => Scope l -> a) ->
  a
withSTBlockScope sc stms k =
  let hi = maxLocalSTId stms
   in unsafeBinderAtId @RefR @n hi $ \b ->
        let b' = unsafeCoerceBinderScope @RefR @_ @_ @n @l b
            scL = extendScope sc b'
         in withDistinctExt (Ext :: ExtEvidence n l) (k scL)
{-# INLINE withSTBlockScope #-}

--------------------------------------------------------------------------------
-- Automatic IR Contraction Recognition Pass
--------------------------------------------------------------------------------

data RecNodeBox where
  RecNodeBox :: (TensorScalar b) => !(SIx j) -> !(RawNode m j b) -> RecNodeBox

data RecExprBox where
  RecExprBox :: (Typeable b) => !(RawExpr m b) -> RecExprBox

-- | A peeled @ELet@ binding captured while descending into a reduction body:
-- position, enclosing env ID, Foil binder, enclosing environment, and RHS.
data PeeledLet where
  PeeledLet ::
    (TensorScalar c) =>
    !Int ->
    !Int ->
    !(NameBinder ScR l1 l2) ->
    !(IM.IntMap PeeledLet) ->
    !(RawExpr l1 c) ->
    PeeledLet

type RecState = (Map.Map Digest RecNodeBox, Map.Map Digest RecExprBox)

-- | Count incoming DAG edges to every 'RawNode' digest in @O(|V| + |E|)@ time
-- so single-use 'NContract' intermediates can be safely spliced into outer
-- 'NContract' hypergraphs without duplicating work.
countNodeRefEdges :: RawNode n i a -> Map.Map Digest Int
countNodeRefEdges root = fst $ execState (visitNode root) (Map.empty, Map.empty)
  where
    visitNode :: RawNode m j b -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitNode n = do
      let d = rawNodeDigest n
      modify' (\(cnt, vis) -> (Map.insertWith (+) d 1 cnt, vis))
      seen <- gets (Map.member d . snd)
      if seen
        then pure ()
        else do
          modify' (\(cnt, vis) -> (cnt, Map.insert d () vis))
          case n of
            NInput {} -> pure ()
            NFor _ _ _ body -> visitExpr body
            NReindex _ _ inner -> visitNode inner
            NScatter _ _ _ _ _ dstIx valE -> visitIx dstIx >> visitExpr valE
            NRunAccum _ _ _ (AccumProgram stms) -> mapM_ visitAcc stms
            NRunST _ _ (STProgram stms _) -> mapM_ visitST stms
            NRunSTOut _ (STMultiCall _ stms _) _ -> mapM_ visitST stms
            NScan _ _ initE xs _ _ stepE -> visitExpr initE >> visitNode xs >> visitExpr stepE
            NAssocScan _ _ _ xs -> visitNode xs
            NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> visitNode opN) (csOperands spec)
            NKernelPrim _ call _ -> visitHNodes (kcArgs call)
            NIterate _ _ ctxs _ _ initN _ -> visitHNodes ctxs >> visitNode initN
            NAnnotate _ _ inner -> visitNode inner

    visitHNodes :: HNodeArgs m specs -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitHNodes HNNil = pure ()
    visitHNodes (HNCons n rest) = visitNode n >> visitHNodes rest

    visitHExprs :: HExprArgs m ts -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitHExprs HANil = pure ()
    visitHExprs (HACons e rest) = visitExpr e >> visitHExprs rest

    visitIx :: RawIx m k -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitIx = \case
      RIxPair a b -> visitIx a >> visitIx b
      RIxFst p -> visitIx p
      RIxSnd p -> visitIx p
      RIxInL _ a -> visitIx a
      RIxInR _ b -> visitIx b
      RIxTag _ a -> visitIx a
      RIxUntag a -> visitIx a
      RIxApplyIso _ a -> visitIx a
      RIxApplyPrism _ a -> visitIx a
      RIxFromOrd _ e -> visitExpr e
      _ -> pure ()

    visitExpr :: RawExpr m b -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitExpr e = do
      let d = rawExprDigest e
      seen <- gets (Map.member d . snd)
      if seen
        then pure ()
        else do
          modify' (\(cnt, vis) -> (cnt, Map.insert d () vis))
          case e of
            EOrd _ ix -> visitIx ix
            EUnOp _ _ x -> visitExpr x
            EBinOp _ _ x y -> visitExpr x >> visitExpr y
            ECmp _ _ x y -> visitExpr x >> visitExpr y
            ESelect _ c t f -> visitExpr c >> visitExpr t >> visitExpr f
            EIf _ c t f -> visitExpr c >> visitExpr t >> visitExpr f
            ELet _ _ r b -> visitExpr r >> visitExpr b
            ECast _ x -> visitExpr x
            ERealPart _ x -> visitExpr x
            EImagPart _ x -> visitExpr x
            EMkComplex _ r im -> visitExpr r >> visitExpr im
            EIndex _ node ix -> visitNode node >> visitIx ix
            EReduce _ _ _ _ b -> visitExpr b
            EScalarPrim _ _ args -> visitHExprs args
            EAnnotate _ _ x -> visitExpr x
            EReadMTab _ _ _ ix -> visitIx ix
            ERunSTScalar _ (STProgram stms (RawExprS r)) -> mapM_ visitST stms >> visitExpr r
            EGuardedAffine _ _ ix _ b -> visitIx ix >> visitExpr b
            _ -> pure ()

    visitAcc :: AccumStmt m k b -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitAcc = \case
      AccumWrite ix e -> visitIx ix >> visitExpr e
      AccumParFor _ _ body -> mapM_ visitAcc body
      AccumWhen c body -> visitExpr c >> mapM_ visitAcc body

    visitSlice :: STMTabSlice m b -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitSlice s =
      visitExpr (smsRowOff s)
        >> visitExpr (smsColOff s)
        >> visitExpr (smsRows s)
        >> visitExpr (smsCols s)
        >> visitExpr (smsRowStride s)

    visitST :: STStmt m -> State (Map.Map Digest Int, Map.Map Digest ()) ()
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

-- | Walk a 'RawNode' DAG (memoized by 'Digest' for both nodes and expressions,
-- strictly @O(|V| + |E|)@) and automatically lift nested @NFor@ + @EReduce@ +
-- semiring product trees (including contractions nested inside pointwise
-- epilogues, scatters, accumulators, ST blocks, and chained single-use
-- 'NContract' trees!) into multi-tensor 'NContract' hypergraph nodes.
recognizeContractions :: forall i a. (TensorScalar a) => RawNode VoidS i a -> RawNode VoidS i a
recognizeContractions root =
  let lifted = evalState (recNode Map.empty emptyScope root) (Map.empty, Map.empty)
      refCounts = countNodeRefEdges lifted
   in evalState (recNode refCounts emptyScope lifted) (Map.empty, Map.empty)
  where
    recNode ::
      forall n j b.
      (Distinct n, TensorScalar b) =>
      Map.Map Digest Int ->
      Scope n ->
      RawNode n j b ->
      State RecState (RawNode n j b)
    recNode refCounts sc node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig . fst)
      case mHit of
        Just (RecNodeBox sh' (n' :: RawNode m j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure (unsafeCoerce n')
        _ -> do
          res <- recNodeWork refCounts sc node
          modify' (\(nm, em) -> (Map.insert dig (RecNodeBox sh0 res) nm, em))
          pure res

    recNodeWork ::
      forall n j b.
      (Distinct n, TensorScalar b) =>
      Map.Map Digest Int ->
      Scope n ->
      RawNode n j b ->
      State RecState (RawNode n j b)
    recNodeWork refCounts sc = \case
      n@(NInput {}) -> pure n
      NFor _ outSh outB body ->
        withExtendedScope sc outB $ \sc' -> do
          body1 <- recExpr refCounts sc' body
          case tryRecognizeForExpr outSh (nameOf outB) body1 of
            Just (cNode, []) -> pure (sinkClosedNode (mergeChainedContract refCounts cNode))
            Just (cNode, scaledPost) ->
              let cMerged = mergeChainedContract refCounts cNode
               in pure
                    ( mkFor
                        outSh
                        outB
                        (applyPostFactors (mkIndex (sinkClosedNode cMerged) (RIxVar (nameOf outB) outSh)) scaledPost)
                    )
            Nothing -> do
              let body2 = liftInnerContractions refCounts sc' outSh (nameOf outB) body1
              pure (mkFor outSh outB body2)
      NReindex _ m inner -> mkReindex m <$> recNode refCounts sc inner
      NScatter _ cm si sj b dstIx valE ->
        withExtendedScope sc b $ \sc' ->
          mkScatter cm si sj b <$> recIx refCounts sc' dstIx <*> recExpr refCounts sc' valE
      NRunAccum _ cm sh (AccumProgram stms) ->
        mkRunAccum cm sh . AccumProgram <$> mapM (recAcc refCounts sc) stms
      NRunST _ sh (STProgram stms res) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunST sh . (`STProgram` res) <$> mapM (recST refCounts scL) stms
      NRunSTOut _ (STMultiCall _ stms outs) idx ->
        withSTBlockScope sc stms $ \scL ->
          (\stms' -> mkRunSTOut (mkSTMultiCall stms' outs) idx) <$> mapM (recST refCounts scL) stms
      NScan _ s initE xs bC bX step -> do
        ie <- recExpr refCounts sc initE
        xn <- recNode refCounts sc xs
        withExtendedScope sc bC $ \sc1 ->
          withExtendedScope sc1 bX $ \sc2 ->
            mkScan s ie xn bC bX <$> recExpr refCounts sc2 step
      NAssocScan _ m s xs -> mkAssocScan m s <$> recNode refCounts sc xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> recNode refCounts sc opN) (csOperands spec)
        pure (mergeChainedContract refCounts (mkContract sr (spec {csOperands = ops'})))
      NKernelPrim _ call idx ->
        (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> recHNodes refCounts sc (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> recHNodes refCounts sc ctxs
          <*> pure st
          <*> pure diag
          <*> recNode refCounts sc initN
          <*> pure (if Map.null refCounts then recognizeContractions stepBody else stepBody)
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> recNode refCounts sc inner

    recHNodes :: (Distinct n) => Map.Map Digest Int -> Scope n -> HNodeArgs n specs -> State RecState (HNodeArgs n specs)
    recHNodes _ _ HNNil = pure HNNil
    recHNodes rc sc (HNCons n rest) = HNCons <$> recNode rc sc n <*> recHNodes rc sc rest

    recHExprs :: (Distinct n) => Map.Map Digest Int -> Scope n -> HExprArgs n ts -> State RecState (HExprArgs n ts)
    recHExprs _ _ HANil = pure HANil
    recHExprs rc sc (HACons e rest) = HACons <$> recExpr rc sc e <*> recHExprs rc sc rest

    recIx :: (Distinct n) => Map.Map Digest Int -> Scope n -> RawIx n k -> State RecState (RawIx n k)
    recIx rc sc = \case
      RIxPair a b -> mkRawIxPair <$> recIx rc sc a <*> recIx rc sc b
      RIxFst p -> RIxFst <$> recIx rc sc p
      RIxSnd p -> RIxSnd <$> recIx rc sc p
      RIxInL sb a -> RIxInL sb <$> recIx rc sc a
      RIxInR sa b -> RIxInR sa <$> recIx rc sc b
      RIxTag p a -> mkRawIxTag p <$> recIx rc sc a
      RIxUntag a -> RIxUntag <$> recIx rc sc a
      RIxApplyIso iso a -> RIxApplyIso iso <$> recIx rc sc a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> recIx rc sc a
      RIxFromOrd s e -> RIxFromOrd s <$> recExpr rc sc e
      other -> pure other

    recExpr ::
      forall n b.
      (Distinct n, Typeable b) =>
      Map.Map Digest Int ->
      Scope n ->
      RawExpr n b ->
      State RecState (RawExpr n b)
    recExpr rc sc expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . snd)
      case mHit of
        Just (RecExprBox (e' :: RawExpr m b'))
          | Just Refl <- eqT @b @b' -> pure (unsafeCoerce e')
        _ -> do
          res <- recExprWork rc sc expr
          modify' (\(nm, em) -> (nm, Map.insert dig (RecExprBox res) em))
          pure res

    recExprWork ::
      forall n b.
      (Distinct n) =>
      Map.Map Digest Int ->
      Scope n ->
      RawExpr n b ->
      State RecState (RawExpr n b)
    recExprWork rc sc = \case
      e@(ELit {}) -> pure e
      e@(EScalarVar {}) -> pure e
      EOrd _ ix -> mkOrd <$> recIx rc sc ix
      e@(EShapeSize {}) -> pure e
      EUnOp _ op x -> mkUnOp op <$> recExpr rc sc x
      EBinOp _ op x y -> mkBinOp op <$> recExpr rc sc x <*> recExpr rc sc y
      ECmp _ op x y -> mkCmp op <$> recExpr rc sc x <*> recExpr rc sc y
      ESelect _ c t f -> mkSelect <$> recExpr rc sc c <*> recExpr rc sc t <*> recExpr rc sc f
      EIf _ c t f -> mkIf <$> recExpr rc sc c <*> recExpr rc sc t <*> recExpr rc sc f
      ELet _ b rhs body -> do
        rhs' <- recExpr rc sc rhs
        withExtendedScope sc b $ \sc' ->
          mkLet b rhs' <$> recExpr rc sc' body
      ECast _ x -> mkCast <$> recExpr rc sc x
      ERealPart _ x -> mkRealPart <$> recExpr rc sc x
      EImagPart _ x -> mkImagPart <$> recExpr rc sc x
      EMkComplex _ r im -> mkMkComplex <$> recExpr rc sc r <*> recExpr rc sc im
      EIndex _ node ix -> mkIndex <$> recNode rc sc node <*> recIx rc sc ix
      EReduce _ m s b body ->
        withExtendedScope sc b $ \sc' ->
          mkReduce m s b <$> recExpr rc sc' body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> recHExprs rc sc args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> recExpr rc sc x
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> recIx rc sc ix
      ERunSTScalar _ (STProgram stms (RawExprS r)) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunSTScalar <$> (STProgram <$> mapM (recST rc scL) stms <*> (RawExprS <$> recExpr rc scL r))
      EGuardedAffine _ aff ix db body -> do
        ix' <- recIx rc sc ix
        withExtendedScope sc db $ \sc' ->
          mkGuardedAffine aff ix' db <$> recExpr rc sc' body

    recAcc :: (Distinct n, Typeable b) => Map.Map Digest Int -> Scope n -> AccumStmt n k b -> State RecState (AccumStmt n k b)
    recAcc rc sc = \case
      AccumWrite ix e -> AccumWrite <$> recIx rc sc ix <*> recExpr rc sc e
      AccumParFor s b body ->
        withExtendedScope sc b $ \sc' ->
          AccumParFor s b <$> mapM (recAcc rc sc') body
      AccumWhen c body -> AccumWhen <$> recExpr rc sc c <*> mapM (recAcc rc sc) body

    recSlice :: (Distinct n) => Map.Map Digest Int -> Scope n -> STMTabSlice n b -> State RecState (STMTabSlice n b)
    recSlice rc sc s =
      STMTabSlice (smsTabId s)
        <$> recExpr rc sc (smsRowOff s)
        <*> recExpr rc sc (smsColOff s)
        <*> recExpr rc sc (smsRows s)
        <*> recExpr rc sc (smsCols s)
        <*> recExpr rc sc (smsRowStride s)
        <*> pure (smsOp s)

    recST :: (Distinct n) => Map.Map Digest Int -> Scope n -> STStmt n -> State RecState (STStmt n)
    recST rc sc = \case
      STNewRef r e -> STNewRef r <$> recExpr rc sc e
      STWriteRef r e -> STWriteRef r <$> recExpr rc sc e
      STNewMTab t s n -> STNewMTab t s <$> recNode rc sc n
      STWriteMTab t s ix e -> STWriteMTab t s <$> recIx rc sc ix <*> recExpr rc sc e
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> recIx rc sc ix <*> recExpr rc sc e
      STFor s b body ->
        withExtendedScope sc b $ \sc' ->
          STFor s b <$> mapM (recST rc sc') body
      STWhile c body -> STWhile <$> recExpr rc sc c <*> mapM (recST rc sc) body
      STWhen c body -> STWhen <$> recExpr rc sc c <*> mapM (recST rc sc) body
      STParFor s b body ->
        withExtendedScope sc b $ \sc' ->
          STParFor s b <$> mapM (recST rc sc') body
      STReduce m s b body rid ->
        withExtendedScope sc b $ \sc' ->
          STReduce m s b <$> recExpr rc sc' body <*> pure rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> recSlice rc sc sA <*> recSlice rc sc sB <*> recSlice rc sc sC <*> pure tri

-- | Splice single-use inner 'NContract' operands (same semiring, distinct
-- output labels, bounded hypergraph size) into an outer 'NContract' so
-- chained contractions like @(A \@ B) \@ C@ are globally parenthesized.
mergeChainedContract :: forall n i a. (TensorScalar a) => Map.Map Digest Int -> RawNode n i a -> RawNode n i a
mergeChainedContract refCounts node@(NContract _ sr spec) =
  let maxMergedOps = 10
      nextVert0 = maybe 0 ((+ 1) . fst) (Map.lookupMax (csVertices spec))
      step (opsAcc, vMap, nextV, changed) op@(ContractOperand opN opLs) =
        case opN of
          NContract innerD innerSr innerSpec
            | Map.findWithDefault 2 innerD refCounts <= 1,
              sameSemiringTag sr innerSr,
              length opLs == length (csOutLabels innerSpec),
              length (nub (csOutLabels innerSpec)) == length (csOutLabels innerSpec),
              length opsAcc + length (csOperands innerSpec) <= maxMergedOps ->
                let outRename = Map.fromList (zip (csOutLabels innerSpec) opLs)
                    innerVerts = Map.toAscList (csVertices innerSpec)
                    (renameMap, vMap', nextV') =
                      foldl'
                        ( \(rm, vm, nv) (iv, dSpec) ->
                            case Map.lookup iv outRename of
                              Just outerV -> (Map.insert iv outerV rm, vm, nv)
                              Nothing -> (Map.insert iv nv rm, Map.insert nv dSpec vm, nv + 1)
                        )
                        (Map.empty, vMap, nextV)
                        innerVerts
                    splicedOps =
                      [ ContractOperand subN (map (\l -> Map.findWithDefault l l renameMap) subLs)
                        | ContractOperand subN subLs <- csOperands innerSpec
                      ]
                 in (opsAcc <> splicedOps, vMap', nextV', True)
          _ -> (opsAcc <> [op], vMap, nextV, changed)
      (newOps, newVerts, _, didChange) =
        foldl' step ([], csVertices spec, nextVert0, False) (csOperands spec)
   in if didChange
        then mkContract sr (spec {csVertices = newVerts, csOperands = newOps})
        else node
mergeChainedContract _ node = node

sameSemiringTag :: SomeSemiring a -> SomeSemiring a -> Bool
sameSemiringTag (SomeSemiring (_ :: Proxy sr1)) (SomeSemiring (_ :: Proxy sr2)) =
  case eqT @sr1 @sr2 of
    Just Refl -> True
    Nothing -> False

applyPostFactors :: (TensorScalar a) => RawExpr n a -> [(ScalarBinOp a, RawExpr n a)] -> RawExpr n a
applyPostFactors = foldl' (\acc (op, f) -> mkBinOp op acc f)

-- | Lift pure contraction 'EReduce' subexpressions embedded inside a pointwise
-- 'NFor' epilogue (memoized by 'rawExprDigest' for strictly @O(|V| + |E|)@ time).
liftInnerContractions ::
  forall n i a.
  (Distinct n, Typeable a) =>
  Map.Map Digest Int ->
  Scope n ->
  SIx i ->
  Name IxR n ->
  RawExpr n a ->
  RawExpr n a
liftInnerContractions refCounts sc0 outSh outVar0 expr0 = evalState (go sc0 outVar0 expr0) Map.empty
  where
    go ::
      forall m b.
      (Distinct m, Typeable b) =>
      Scope m ->
      Name IxR m ->
      RawExpr m b ->
      State (Map.Map Digest RecExprBox) (RawExpr m b)
    go sc outV expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just (RecExprBox (e' :: RawExpr m0 b'))
          | Just Refl <- eqT @b @b' -> pure (unsafeCoerce e')
        _ -> do
          res <- goWork sc outV expr
          modify' (Map.insert dig (RecExprBox res))
          pure res

    goWork ::
      forall m b.
      (Distinct m) =>
      Scope m ->
      Name IxR m ->
      RawExpr m b ->
      State (Map.Map Digest RecExprBox) (RawExpr m b)
    goWork sc outV = \case
      r@(EReduce {}) ->
        pure $ case tryRecognizeForExpr outSh outV r of
          Just (cNode, postFs) ->
            let cMerged = mergeChainedContract refCounts cNode
             in applyPostFactors (mkIndex (sinkClosedNode cMerged) (RIxVar outV outSh)) postFs
          Nothing -> r
      EUnOp _ op x -> mkUnOp op <$> go sc outV x
      EBinOp _ op x y -> mkBinOp op <$> go sc outV x <*> go sc outV y
      ECmp _ op x y -> mkCmp op <$> go sc outV x <*> go sc outV y
      ESelect _ c t f -> mkSelect <$> go sc outV c <*> go sc outV t <*> go sc outV f
      EIf _ c t f -> (\c' -> mkIf c' t f) <$> go sc outV c
      ELet _ b rhs body -> do
        rhs' <- go sc outV rhs
        withExtendedScope sc b $ \sc' ->
          mkLet b rhs' <$> go sc' (sinkName outV) body
      ECast _ x -> mkCast <$> go sc outV x
      ERealPart _ x -> mkRealPart <$> go sc outV x
      EImagPart _ x -> mkImagPart <$> go sc outV x
      EMkComplex _ r im -> mkMkComplex <$> go sc outV r <*> go sc outV im
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go sc outV x
      other -> pure other

-- | Existentially wrapped result of peeling nested 'EReduce' binders from a
-- scoped expression.
data PeeledReduces (a :: K.Type) where
  PeeledReduces ::
    ![(MonoidSpec a, SomeSIxBox, Int)] ->
    !(RawExpr l a) ->
    PeeledReduces a

peelReduces :: RawExpr n a -> PeeledReduces a
peelReduces (EReduce _ m s b inner) =
  case peelReduces inner of
    PeeledReduces rest core -> PeeledReduces ((m, SomeSIxBox s, binderId b) : rest) core
peelReduces e = PeeledReduces [] e

-- | Peel nested 'EReduce' binders over the same monoid and check if the inner
-- scalar expression is a semiring product of at least 2 indexed tensors
-- (optionally with reduction-invariant scalar multipliers peeled into post-ops
-- and unary wrappers lifted into virtual 'NFor' operands).
tryRecognizeForExpr ::
  forall m i a.
  (TensorScalar a) =>
  SIx i ->
  Name IxR m ->
  RawExpr m a ->
  Maybe (RawNode VoidS i a, [(ScalarBinOp a, RawExpr m a)])
tryRecognizeForExpr outSh outVar body =
  case peelReduces body of
    PeeledReduces [] _ -> Nothing
    PeeledReduces redBinders@((firstMonoid, _, _) : _) innerExpr -> do
      -- Ensure all nested reductions use the exact same monoid
      sr <- monoidToSemiring firstMonoid innerExpr
      -- Ensure every binder in redBinders matches the first monoid, and skip
      -- trivial K=1 outer products so they remain vertically fusible NFor loops!
      let isTrivialK1 = all (\(_, SomeSIxBox rSh, _) -> sixStaticSize rSh == Just 1) redBinders
      if not isTrivialK1 && all (\(mSpec, _, _) -> sameMonoidTag mSpec firstMonoid) redBinders
        then do
          -- Assign flat vertex IDs to outer variable and each reduction variable
          let redVarSet = IS.fromList [rv | (_, _, rv) <- redBinders]
              ((outLabels, redLabels, varLabelMap), vertMap) =
                runState
                  ( do
                      oLs <- allocVarAxes outSh
                      let m0 = IM.singleton (nameId outVar) (SomeSIxBox outSh, oLs)
                      (rAll, mFinal) <-
                        foldr
                          ( \(_, rSh, rVar) accM -> do
                              (rsAcc, acc) <- accM
                              rLs <- allocVarAxesBox rSh
                              pure (rLs <> rsAcc, IM.insert rVar (rSh, rLs) acc)
                          )
                          (pure ([], m0))
                          redBinders
                      pure (oLs, rAll, mFinal)
                  )
                  (0 :: Int, Map.empty :: Map.Map Int DimSpec)
          (operands, postFactors) <- extractSemiringFactors @m sr redVarSet varLabelMap innerExpr
          let opVertSet = IS.fromList (concatMap coLabels operands)
              allOutBound = all (`IS.member` opVertSet) outLabels
              allRedBound = all (`IS.member` opVertSet) redLabels
          if length operands >= 2 && allOutBound && allRedBound
            then
              let spec =
                    ContractSpec
                      { csOutShape = outSh,
                        csOutLabels = outLabels,
                        csVertices = snd vertMap,
                        csOperands = operands
                      }
               in Just (mkContract sr spec, postFactors)
            else Nothing
        else Nothing

data SomeSIxBox where
  SomeSIxBox :: !(SIx j) -> SomeSIxBox

allocVarAxes :: SIx j -> State (Int, Map.Map Int DimSpec) [Int]
allocVarAxes sh = do
  let dims = sixFlatDims sh
  (nextId, vMap) <- gets id
  let ids = [nextId .. nextId + length dims - 1]
      vMap' = Map.union (Map.fromList (zip ids dims)) vMap
  modify' (const (nextId + length dims, vMap'))
  pure ids

allocVarAxesBox :: SomeSIxBox -> State (Int, Map.Map Int DimSpec) [Int]
allocVarAxesBox (SomeSIxBox s) = allocVarAxes s

sameMonoidTag :: MonoidSpec a -> MonoidSpec a -> Bool
sameMonoidTag m1 m2 = msDigest m1 == msDigest m2

-- | Infer the semiring from the reduction monoid and the top-level product op.
monoidToSemiring :: forall n a. (TensorScalar a) => MonoidSpec a -> RawExpr n a -> Maybe (SomeSemiring a)
monoidToSemiring ms expr =
  case unwrapLets expr of
    SomeUnwrapped (EBinOp _ BMul _ _) ->
      case msFastKind ms of
        MonoidFastAdd -> tryStandardSR @a
        _ -> Nothing
    SomeUnwrapped (EBinOp _ BDiv _ _) ->
      case msFastKind ms of
        MonoidFastAdd -> tryStandardSR @a
        _ -> Nothing
    SomeUnwrapped (EBinOp _ BAdd _ _) ->
      case msFastKind ms of
        MonoidFastLogAddExp -> tryLogSR @a
        MonoidFastMax -> tryTropMaxSR @a
        MonoidFastMin -> tryTropMinSR @a
        _ -> Nothing
    SomeUnwrapped (EBinOp _ BSub _ _) ->
      case msFastKind ms of
        MonoidFastLogAddExp -> tryLogSR @a
        MonoidFastMax -> tryTropMaxSR @a
        MonoidFastMin -> tryTropMinSR @a
        _ -> Nothing
    SomeUnwrapped (EBinOp _ BAnd _ _) ->
      case msFastKind ms of
        MonoidFastOr -> do
          Refl <- eqT @a @Bool
          Just (someSemiring @BooleanSR @Bool)
        _ -> Nothing
    _ -> Nothing
  where
    unwrapLets :: forall s. RawExpr s a -> SomeUnwrapped a
    unwrapLets (ELet _ _ _ b) = unwrapLets b
    unwrapLets e = SomeUnwrapped e

data SomeUnwrapped a where
  SomeUnwrapped :: !(RawExpr s a) -> SomeUnwrapped a

tryStandardSR :: forall a. (TensorScalar a) => Maybe (SomeSemiring a)
tryStandardSR =
  case eqT @a @Float of
    Just Refl -> Just (someSemiring @StandardSR @Float)
    Nothing -> case eqT @a @Double of
      Just Refl -> Just (someSemiring @StandardSR @Double)
      Nothing -> case eqT @a @(Complex Float) of
        Just Refl -> Just (someSemiring @StandardSR @(Complex Float))
        Nothing -> case eqT @a @(Complex Double) of
          Just Refl -> Just (someSemiring @StandardSR @(Complex Double))
          Nothing -> case eqT @a @Int32 of
            Just Refl -> Just (someSemiring @StandardSR @Int32)
            Nothing -> case eqT @a @Int64 of
              Just Refl -> Just (someSemiring @StandardSR @Int64)
              Nothing -> case eqT @a @Word32 of
                Just Refl -> Just (someSemiring @StandardSR @Word32)
                Nothing -> case eqT @a @Word64 of
                  Just Refl -> Just (someSemiring @StandardSR @Word64)
                  Nothing -> Nothing

tryLogSR :: forall a. (TensorScalar a) => Maybe (SomeSemiring a)
tryLogSR =
  case eqT @a @Float of
    Just Refl -> Just (someSemiring @LogSR @Float)
    Nothing -> case eqT @a @Double of
      Just Refl -> Just (someSemiring @LogSR @Double)
      Nothing -> Nothing

tryTropMaxSR :: forall a. (TensorScalar a) => Maybe (SomeSemiring a)
tryTropMaxSR =
  case eqT @a @Float of
    Just Refl -> Just (someSemiring @TropicalMaxSR @Float)
    Nothing -> case eqT @a @Double of
      Just Refl -> Just (someSemiring @TropicalMaxSR @Double)
      Nothing -> Nothing

tryTropMinSR :: forall a. (TensorScalar a) => Maybe (SomeSemiring a)
tryTropMinSR =
  case eqT @a @Float of
    Just Refl -> Just (someSemiring @TropicalMinSR @Float)
    Nothing -> case eqT @a @Double of
      Just Refl -> Just (someSemiring @TropicalMinSR @Double)
      Nothing -> Nothing

-- | Check in strictly @O(|V| + |E|)@ memoized DAG time whether a candidate
-- scalar expression is reduction-invariant (references no index variable in
-- @redVars@ and performs no impure ST reads), preserving @ELet@ sharing by
-- re-wrapping only the transitively referenced peeled @ELet@ bindings rather
-- than inlining them, and safely strengthening the verified-invariant result
-- back to the outer scope @m@.
resolveInvariantExpr ::
  forall m l b.
  (TensorScalar b) =>
  IS.IntSet ->
  Int ->
  IM.IntMap PeeledLet ->
  [PeeledLet] ->
  RawExpr l b ->
  Maybe (RawExpr m b)
resolveInvariantExpr redVars rootEnvId rootScEnv letsRev rootExpr =
  let (ok, (_, _, needed)) =
        runState
          (checkE redVars IS.empty rootEnvId rootScEnv rootExpr)
          (Map.empty, IM.empty, IS.empty)
   in if ok
        then Just (wrapNeeded (reverse letsRev) needed (unsafeCoerce rootExpr :: RawExpr m b))
        else Nothing
  where
    wrapNeeded :: [PeeledLet] -> IS.IntSet -> RawExpr m b -> RawExpr m b
    wrapNeeded [] _ e = e
    wrapNeeded (PeeledLet pos _ b _ (rhs :: RawExpr l1 c) : rest) needed e
      | IS.member pos needed =
          let b' :: NameBinder ScR m m
              b' = unsafeCoerceBinderScope b
              rhs' :: RawExpr m c
              rhs' = unsafeCoerce rhs
           in mkLet b' rhs' (wrapNeeded rest needed e)
      | otherwise = wrapNeeded rest needed e

    andM :: State s Bool -> State s Bool -> State s Bool
    andM ma mb = do
      a <- ma
      if a then mb else pure False

    checkE ::
      forall s c.
      IS.IntSet ->
      IS.IntSet ->
      Int ->
      IM.IntMap PeeledLet ->
      RawExpr s c ->
      State (Map.Map (IS.IntSet, IS.IntSet, Int, Digest) Bool, IM.IntMap Bool, IS.IntSet) Bool
    checkE rvs shadow envId scEnv expr = do
      let key = (rvs, shadow, envId, rawExprDigest expr)
      mHit <- gets (\(em, _, _) -> Map.lookup key em)
      case mHit of
        Just cached -> pure cached
        Nothing -> do
          ok <- case expr of
            ELit {} -> pure True
            EShapeSize {} -> pure True
            EScalarVar _ v _
              | IS.member (nameId v) shadow -> pure True
              | otherwise ->
                  case IM.lookup (nameId v) scEnv of
                    Nothing -> pure True
                    Just (PeeledLet pos defEnvId _ defEnv rhs) -> do
                      modify' (\(em, lm, nd) -> (em, lm, IS.insert pos nd))
                      mLet <- gets (\(_, lm, _) -> IM.lookup pos lm)
                      case mLet of
                        Just cached -> pure cached
                        Nothing -> do
                          rhsOk <- checkE redVars IS.empty defEnvId defEnv rhs
                          modify' (\(em, lm, nd) -> (em, IM.insert pos rhsOk lm, nd))
                          pure rhsOk
            EOrd _ ix -> checkIx rvs shadow envId scEnv ix
            EUnOp _ _ x -> checkE rvs shadow envId scEnv x
            EBinOp _ _ x y -> checkE rvs shadow envId scEnv x `andM` checkE rvs shadow envId scEnv y
            ECmp _ _ x y -> checkE rvs shadow envId scEnv x `andM` checkE rvs shadow envId scEnv y
            ESelect _ c t f ->
              checkE rvs shadow envId scEnv c
                `andM` checkE rvs shadow envId scEnv t
                `andM` checkE rvs shadow envId scEnv f
            EIf _ c t f ->
              checkE rvs shadow envId scEnv c
                `andM` checkE rvs shadow envId scEnv t
                `andM` checkE rvs shadow envId scEnv f
            ELet _ b r bBody ->
              checkE rvs shadow envId scEnv r
                `andM` checkE rvs (IS.insert (binderId b) shadow) envId scEnv bBody
            ECast _ x -> checkE rvs shadow envId scEnv x
            ERealPart _ x -> checkE rvs shadow envId scEnv x
            EImagPart _ x -> checkE rvs shadow envId scEnv x
            EMkComplex _ r im -> checkE rvs shadow envId scEnv r `andM` checkE rvs shadow envId scEnv im
            EIndex _ n ix
              | nodeIsClosed n -> checkIx rvs shadow envId scEnv ix
              | otherwise -> pure False
            EReduce _ _ _ b bBody -> checkE (IS.delete (binderId b) rvs) shadow envId scEnv bBody
            EScalarPrim _ _ args -> checkH rvs shadow envId scEnv args
            EAnnotate _ _ x -> checkE rvs shadow envId scEnv x
            EReadSTRef {} -> pure False
            EReadMTab {} -> pure False
            ERunSTScalar {} -> pure False
            EGuardedAffine _ _ ix db bBody ->
              checkIx rvs shadow envId scEnv ix
                `andM` checkE (IS.delete (binderId db) rvs) shadow envId scEnv bBody
          modify' (\(em, lm, nd) -> (Map.insert key ok em, lm, nd))
          pure ok

    checkH ::
      forall s ts.
      IS.IntSet ->
      IS.IntSet ->
      Int ->
      IM.IntMap PeeledLet ->
      HExprArgs s ts ->
      State (Map.Map (IS.IntSet, IS.IntSet, Int, Digest) Bool, IM.IntMap Bool, IS.IntSet) Bool
    checkH _ _ _ _ HANil = pure True
    checkH rvs shadow envId scEnv (HACons e rest) =
      checkE rvs shadow envId scEnv e `andM` checkH rvs shadow envId scEnv rest

    checkIx ::
      forall s k.
      IS.IntSet ->
      IS.IntSet ->
      Int ->
      IM.IntMap PeeledLet ->
      RawIx s k ->
      State (Map.Map (IS.IntSet, IS.IntSet, Int, Digest) Bool, IM.IntMap Bool, IS.IntSet) Bool
    checkIx rvs shadow envId scEnv = \case
      RIxVar v _ -> pure (not (IS.member (nameId v) rvs))
      RIxConst {} -> pure True
      RIxPair a b -> checkIx rvs shadow envId scEnv a `andM` checkIx rvs shadow envId scEnv b
      RIxFst p -> checkIx rvs shadow envId scEnv p
      RIxSnd p -> checkIx rvs shadow envId scEnv p
      RIxInL _ a -> checkIx rvs shadow envId scEnv a
      RIxInR _ b -> checkIx rvs shadow envId scEnv b
      RIxTag _ a -> checkIx rvs shadow envId scEnv a
      RIxUntag a -> checkIx rvs shadow envId scEnv a
      RIxApplyIso _ a -> checkIx rvs shadow envId scEnv a
      RIxApplyPrism _ a -> checkIx rvs shadow envId scEnv a
      RIxFromOrd _ e -> checkE rvs shadow envId scEnv e

data SomeClosedIndex a where
  SomeClosedIndex :: !(RawNode VoidS j a) -> !(RawIx s j) -> SomeClosedIndex a

-- | Extract a flat list of indexed tensor operands (plus any peeled
-- reduction-invariant scalar multipliers/divisors/shifts) from a semiring
-- product tree in memoized @O(|V| + |E|)@ time with bounded operand count.
extractSemiringFactors ::
  forall m l a.
  (TensorScalar a) =>
  SomeSemiring a ->
  IS.IntSet ->
  IM.IntMap (SomeSIxBox, [Int]) ->
  RawExpr l a ->
  Maybe ([ContractOperand VoidS a], [(ScalarBinOp a, RawExpr m a)])
extractSemiringFactors (SomeSemiring (_ :: Proxy srTy)) redVars varMap rootExpr =
  evalState (go Nothing 0 IM.empty [] rootExpr) (0, Map.empty)
  where
    maxExtractedOperands :: Int
    maxExtractedOperands = 16

    isStdSR :: Bool
    isStdSR = maybe False (const True) (eqT @srTy @StandardSR)

    isAddMulSR :: Bool
    isAddMulSR =
      maybe False (const True) (eqT @srTy @LogSR)
        || maybe False (const True) (eqT @srTy @TropicalMaxSR)
        || maybe False (const True) (eqT @srTy @TropicalMinSR)

    isMulOp :: ScalarBinOp a -> Bool
    isMulOp op = case op of
      BMul -> isStdSR
      BAdd -> isAddMulSR
      BAnd -> maybe False (const True) (eqT @srTy @BooleanSR)
      _ -> False

    sameInvUnOp :: ScalarUnOp a -> ScalarUnOp a -> Bool
    sameInvUnOp UNeg UNeg = True
    sameInvUnOp URecip URecip = True
    sameInvUnOp _ _ = False

    invFlag :: Maybe (ScalarUnOp a) -> Bool
    invFlag Nothing = False
    invFlag (Just _) = True

    unwrapIndexThroughLets ::
      forall s.
      IM.IntMap PeeledLet ->
      RawExpr s a ->
      Maybe (SomeClosedIndex a)
    unwrapIndexThroughLets = loop (0 :: Int)
      where
        loop :: forall s0. Int -> IM.IntMap PeeledLet -> RawExpr s0 a -> Maybe (SomeClosedIndex a)
        loop depth env e
          | depth > 16 = Nothing
          | otherwise = case e of
              EScalarVar _ v _ ->
                case IM.lookup (nameId v) env of
                  Just (PeeledLet _ _ _ defEnv (rhs :: RawExpr l1 c))
                    | Just Refl <- eqT @a @c -> loop (depth + 1) defEnv rhs
                  _ -> Nothing
              EIndex _ node ix -> do
                closedNode <- tryCloseNode node
                Just (SomeClosedIndex closedNode ix)
              _ -> Nothing

    combineOps ::
      ([ContractOperand VoidS a], [(ScalarBinOp a, RawExpr m a)]) ->
      ([ContractOperand VoidS a], [(ScalarBinOp a, RawExpr m a)]) ->
      Maybe ([ContractOperand VoidS a], [(ScalarBinOp a, RawExpr m a)])
    combineOps (ls, lPost) (rs, rPost)
      | length ls + length rs <= maxExtractedOperands = Just (ls <> rs, lPost <> rPost)
      | otherwise = Nothing

    go ::
      forall s.
      Maybe (ScalarUnOp a) ->
      Int ->
      IM.IntMap PeeledLet ->
      [PeeledLet] ->
      RawExpr s a ->
      State (Int, Map.Map (Bool, Int, Digest) (Maybe ([ContractOperand VoidS a], [(ScalarBinOp a, RawExpr m a)]))) (Maybe ([ContractOperand VoidS a], [(ScalarBinOp a, RawExpr m a)]))
    go mInv envId scEnv letsRev expr = do
      let key = (invFlag mInv, envId, rawExprDigest expr)
      mHit <- gets (Map.lookup key . snd)
      case mHit of
        Just cached -> pure cached
        Nothing -> do
          res <- goWork mInv envId scEnv letsRev expr
          modify' (\(np, mm) -> (np, Map.insert key res mm))
          pure res

    goWork ::
      forall s.
      Maybe (ScalarUnOp a) ->
      Int ->
      IM.IntMap PeeledLet ->
      [PeeledLet] ->
      RawExpr s a ->
      State (Int, Map.Map (Bool, Int, Digest) (Maybe ([ContractOperand VoidS a], [(ScalarBinOp a, RawExpr m a)]))) (Maybe ([ContractOperand VoidS a], [(ScalarBinOp a, RawExpr m a)]))
    goWork mInv envId scEnv letsRev (ELet _ b rhs body) = do
      pos <- gets fst
      let pLet = PeeledLet pos envId b scEnv rhs
          scEnv' = IM.insert (binderId b) pLet scEnv
          letsRev' = pLet : letsRev
      modify' (\(_, mm) -> (pos + 1, mm))
      go mInv (pos + 1) scEnv' letsRev' body
    goWork mInv _ scEnv letsRev (EScalarVar _ v _) =
      case IM.lookup (nameId v) scEnv of
        Just (PeeledLet pos defEnvId _ defEnv (rhs :: RawExpr l1 c))
          | Just Refl <- eqT @a @c ->
              let defLetsRev = dropWhile (\(PeeledLet p _ _ _ _) -> p >= pos) letsRev
               in go mInv defEnvId defEnv defLetsRev rhs
        _ -> pure Nothing
    goWork mInv envId scEnv letsRev (EBinOp _ op lExpr rExpr)
      | isMulOp op = do
          mL <- go mInv envId scEnv letsRev lExpr
          mR <- go mInv envId scEnv letsRev rExpr
          let invPostOp = case (mInv, op) of
                (Nothing, _) -> Just op
                (Just UNeg, BAdd) -> Just BSub
                (Just URecip, BMul) -> Just BDiv
                _ -> Nothing
          pure $ case (mL, mR) of
            (Just lRes, Just rRes) -> combineOps lRes rRes
            (Just (ls, lPost), Nothing)
              | Just postOp <- invPostOp,
                Just r' <- resolveInvariantExpr @m redVars envId scEnv letsRev rExpr ->
                  Just (ls, lPost <> [(postOp, r')])
            (Nothing, Just (rs, rPost))
              | Just postOp <- invPostOp,
                Just l' <- resolveInvariantExpr @m redVars envId scEnv letsRev lExpr ->
                  Just (rs, (postOp, l') : rPost)
            _ -> Nothing
    -- Additive-product semirings (LogSR / TropicalMaxSR / TropicalMinSR):
    -- l - r  ===  l + (-r) (and -(l - r) === r - l).
    goWork mInv envId scEnv letsRev (EBinOp _ BSub lExpr rExpr)
      | isAddMulSR = do
          mL <- go mInv envId scEnv letsRev lExpr
          let rInv = case mInv of
                Nothing -> Just UNeg
                Just _ -> Nothing
              rPostOp = case mInv of
                Nothing -> BSub
                Just _ -> BAdd
              lPostOp = case mInv of
                Nothing -> BAdd
                Just _ -> BSub
          case mL of
            Just (ls, lPost)
              | Just r' <- resolveInvariantExpr @m redVars envId scEnv letsRev rExpr ->
                  pure (Just (ls, lPost <> [(rPostOp, r')]))
            _ -> do
              mR <- go rInv envId scEnv letsRev rExpr
              pure $ case (mL, mR) of
                (Just lRes, Just rRes) -> combineOps lRes rRes
                (Nothing, Just (rs, rPost))
                  | Just l' <- resolveInvariantExpr @m redVars envId scEnv letsRev lExpr ->
                      Just (rs, (lPostOp, l') : rPost)
                _ -> Nothing
    -- StandardSR: l / r  ===  l * recip(r) (and 1/(l / r) === r / l).
    goWork mInv envId scEnv letsRev (EBinOp _ BDiv lExpr rExpr)
      | isStdSR = do
          mL <- go mInv envId scEnv letsRev lExpr
          let rInv = case mInv of
                Nothing -> Just URecip
                Just _ -> Nothing
              rPostOp = case mInv of
                Nothing -> BDiv
                Just _ -> BMul
              lPostOp = case mInv of
                Nothing -> BMul
                Just _ -> BDiv
          case mL of
            Just (ls, lPost)
              | Just r' <- resolveInvariantExpr @m redVars envId scEnv letsRev rExpr ->
                  pure (Just (ls, lPost <> [(rPostOp, r')]))
            _ -> do
              mR <- go rInv envId scEnv letsRev rExpr
              pure $ case (mL, mR) of
                (Just lRes, Just rRes) -> combineOps lRes rRes
                (Nothing, Just (rs, rPost))
                  | Just l' <- resolveInvariantExpr @m redVars envId scEnv letsRev lExpr ->
                      Just (rs, (lPostOp, l') : rPost)
                _ -> Nothing
    goWork mInv _ _ _ (EIndex _ node ix)
      | Just closedNode <- tryCloseNode node =
          pure $ do
            labels <- resolveIxLabels varMap ix
            let opNode = case mInv of
                  Nothing -> closedNode
                  Just invOp ->
                    let sh = rawNodeShape closedNode
                     in withFresh emptyScope $ \b _ ->
                          mkFor sh b (mkUnOp invOp (mkIndex (sinkClosedNode closedNode) (RIxVar (nameOf b) sh)))
            pure ([ContractOperand opNode labels], [])
    goWork mInv envId scEnv letsRev (EUnOp _ uOp inner) =
      case mInv of
        Just invOp | sameInvUnOp uOp invOp -> go Nothing envId scEnv letsRev inner
        _ ->
          pure $ case unwrapIndexThroughLets scEnv inner of
            Just (SomeClosedIndex closedNode ix) -> do
              labels <- resolveIxLabels varMap ix
              let sh = rawNodeShape closedNode
                  vNode = withFresh emptyScope $ \b _ ->
                    let baseE = mkUnOp uOp (mkIndex (sinkClosedNode closedNode) (RIxVar (nameOf b) sh))
                        wrappedE = case mInv of
                          Nothing -> baseE
                          Just invOp -> mkUnOp invOp baseE
                     in mkFor sh b wrappedE
              pure ([ContractOperand vNode labels], [])
            Nothing -> Nothing
    goWork _ _ _ _ _ = pure Nothing

-- | Map a 'RawIx' composed of bound variables, projections ('RIxFst'/'RIxSnd'),
-- pairs ('RIxPair'), tags, and general axis-permuting 'IxIso's to its flat list
-- of hypergraph vertex IDs.
resolveIxLabels :: IM.IntMap (SomeSIxBox, [Int]) -> RawIx s j -> Maybe [Int]
resolveIxLabels varMap = go
  where
    go :: RawIx s k -> Maybe [Int]
    go (RIxVar v _) = snd <$> IM.lookup (nameId v) varMap
    go (RIxPair a b) = (<>) <$> go a <*> go b
    go (RIxFst p) = do
      ls <- go p
      case rawIxShape p of
        SIxProd shL _ -> pure (take (length (sixFlatDims shL)) ls)
    go (RIxSnd p) = do
      ls <- go p
      case rawIxShape p of
        SIxProd shL _ -> pure (drop (length (sixFlatDims shL)) ls)
    go (RIxTag _ a) = go a
    go (RIxUntag a) = go a
    go (RIxApplyIso iso p) = go p >>= applyIsoLabels iso
    go _ = Nothing

    applyIsoLabels :: IxIso p q -> [Int] -> Maybe [Int]
    applyIsoLabels iso ls = case iso of
      IsoRefl _ -> Just ls
      IsoAssocL {} -> Just ls
      IsoAssocR {} -> Just ls
      IsoUnitL {} -> Just ls
      IsoUnitLInv {} -> Just ls
      IsoUnitR {} -> Just ls
      IsoUnitRInv {} -> Just ls
      IsoTag {} -> Just ls
      IsoUntag {} -> Just ls
      IsoSwap shL _ ->
        let nL = length (sixFlatDims shL)
         in Just (drop nL ls <> take nL ls)
      IsoProd f g -> do
        let nL = length (sixFlatDims (isoSrc f))
        lA <- applyIsoLabels f (take nL ls)
        lB <- applyIsoLabels g (drop nL ls)
        pure (lA <> lB)
      IsoComp g f -> applyIsoLabels f ls >>= applyIsoLabels g
      _ -> Nothing

--------------------------------------------------------------------------------
-- Single-Operand Contraction Unification (`lowerUnaryContracts`)
--------------------------------------------------------------------------------

data SomeRawIxBox (n :: S) where
  SomeRawIxBox :: !(SIx k) -> !(RawIx n k) -> SomeRawIxBox n

-- | Convert a built-in 'TensorSemiring'\'s additive monoid @(⊕, 0)@ into a
-- fast 'MonoidSpec' for unified 'NFor' + 'EReduce' lowering. Custom open-world
-- semirings return 'Nothing' and fall back cleanly to 'NContract' ('CLeaf').
semiringToAddMonoid :: forall a. (TensorScalar a) => SomeSemiring a -> Maybe (MonoidSpec a)
semiringToAddMonoid (SomeSemiring (_ :: Proxy sr))
  | Just Refl <- eqT @sr @StandardSR = trySumMonoid @a
  | Just Refl <- eqT @sr @LogSR = tryLogMonoid @a
  | Just Refl <- eqT @sr @TropicalMaxSR = tryMaxMonoid @a
  | Just Refl <- eqT @sr @TropicalMinSR = tryMinMonoid @a
  | Just Refl <- eqT @sr @BooleanSR =
      case eqT @a @Bool of
        Just Refl -> Just (reifyMonoid @(AnyT (Expr Bool)))
        Nothing -> Nothing
  | otherwise = Nothing
  where
    trySumMonoid :: forall b. (TensorScalar b) => Maybe (MonoidSpec b)
    trySumMonoid =
      case eqT @b @Float of
        Just Refl -> Just (reifyMonoid @(Sum (Expr Float)))
        Nothing -> case eqT @b @Double of
          Just Refl -> Just (reifyMonoid @(Sum (Expr Double)))
          Nothing -> case eqT @b @(Complex Float) of
            Just Refl -> Just (reifyMonoid @(Sum (Expr (Complex Float))))
            Nothing -> case eqT @b @(Complex Double) of
              Just Refl -> Just (reifyMonoid @(Sum (Expr (Complex Double))))
              Nothing -> case eqT @b @Int32 of
                Just Refl -> Just (reifyMonoid @(Sum (Expr Int32)))
                Nothing -> case eqT @b @Int64 of
                  Just Refl -> Just (reifyMonoid @(Sum (Expr Int64)))
                  Nothing -> case eqT @b @Word32 of
                    Just Refl -> Just (reifyMonoid @(Sum (Expr Word32)))
                    Nothing -> case eqT @b @Word64 of
                      Just Refl -> Just (reifyMonoid @(Sum (Expr Word64)))
                      Nothing -> Nothing

    tryLogMonoid :: forall b. (TensorScalar b) => Maybe (MonoidSpec b)
    tryLogMonoid =
      case eqT @b @Float of
        Just Refl -> Just (reifyMonoid @(LogSumExp (Expr Float)))
        Nothing -> case eqT @b @Double of
          Just Refl -> Just (reifyMonoid @(LogSumExp (Expr Double)))
          Nothing -> Nothing

    tryMaxMonoid :: forall b. (TensorScalar b) => Maybe (MonoidSpec b)
    tryMaxMonoid =
      case eqT @b @Float of
        Just Refl -> Just (reifyMonoid @(MaxT (Expr Float)))
        Nothing -> case eqT @b @Double of
          Just Refl -> Just (reifyMonoid @(MaxT (Expr Double)))
          Nothing -> Nothing

    tryMinMonoid :: forall b. (TensorScalar b) => Maybe (MonoidSpec b)
    tryMinMonoid =
      case eqT @b @Float of
        Just Refl -> Just (reifyMonoid @(MinT (Expr Float)))
        Nothing -> case eqT @b @Double of
          Just Refl -> Just (reifyMonoid @(MinT (Expr Double)))
          Nothing -> Nothing

-- | Collect the exact 'SomeSIx' shape for each flat label in an operand shape.
collectLabelShapes :: SIx j -> [Int] -> IM.IntMap SomeSIx
collectLabelShapes sh0 ls0 = case (sh0, ls0) of
  (SIxUnit, []) -> IM.empty
  (s@(SIxFin _), [l]) -> IM.singleton l (SomeSIx s)
  (s@(SIxDyn _), [l]) -> IM.singleton l (SomeSIx s)
  (s@(SIxSum _ _), [l]) -> IM.singleton l (SomeSIx s)
  (SIxTagged _ inner, ls) -> collectLabelShapes inner ls
  (SIxProd sL sR, ls) ->
    let nL = length (sixFlatDims sL)
     in IM.union (collectLabelShapes sL (take nL ls)) (collectLabelShapes sR (drop nL ls))
  _ -> IM.empty

-- | Map every flat label in @sh0@ to its direct structural 'RawIx' projection
-- from @ix0@ (using 'RIxFst'/'RIxSnd'/'RIxUntag' with zero ordinal arithmetic).
extractAxisIxMap :: SIx k -> RawIx n k -> [Int] -> IM.IntMap (SomeRawIxBox n)
extractAxisIxMap sh0 ix0 ls0 = case (sh0, ls0) of
  (SIxUnit, []) -> IM.empty
  (s@(SIxFin _), [l]) -> IM.singleton l (SomeRawIxBox s ix0)
  (s@(SIxDyn _), [l]) -> IM.singleton l (SomeRawIxBox s ix0)
  (s@(SIxSum _ _), [l]) -> IM.singleton l (SomeRawIxBox s ix0)
  (SIxTagged _ inner, ls) -> extractAxisIxMap inner (RIxUntag ix0) ls
  (SIxProd sL sR, ls) ->
    let nL = length (sixFlatDims sL)
     in IM.union
          (extractAxisIxMap sL (RIxFst ix0) (take nL ls))
          (extractAxisIxMap sR (RIxSnd ix0) (drop nL ls))
  _ -> IM.empty

-- | Reconstruct an operand's 'RawIx' structurally from per-label 'RawIx's.
buildAxisIxExpr :: forall n j. IM.IntMap (SomeRawIxBox n) -> SIx j -> [Int] -> Maybe (RawIx n j)
buildAxisIxExpr ixMap sh0 ls0 = case (sh0, ls0) of
  (SIxUnit, []) -> Just (RIxConst 0 SIxUnit)
  (s@(SIxFin _), [l]) -> lookupAs s l
  (s@(SIxDyn _), [l]) -> lookupAs s l
  (s@(SIxSum _ _), [l]) -> lookupAs s l
  (SIxTagged p inner, ls) -> mkRawIxTag p <$> buildAxisIxExpr ixMap inner ls
  (SIxProd sL sR, ls) ->
    let nL = length (sixFlatDims sL)
     in mkRawIxPair <$> buildAxisIxExpr ixMap sL (take nL ls) <*> buildAxisIxExpr ixMap sR (drop nL ls)
  _ -> Nothing
  where
    lookupAs :: SIx k -> Int -> Maybe (RawIx n k)
    lookupAs tgtSh l = case IM.lookup l ixMap of
      Just (SomeRawIxBox srcSh e) ->
        case eqSIx srcSh tgtSh of
          Just Refl -> Just e
          Nothing -> Just (RIxFromOrd tgtSh (mkOrd e))
      Nothing -> Nothing

-- | Build a right-nested 'SIxProd' carrying the exact shapes of contracted axes.
combineContractedSIx :: [SomeSIx] -> Maybe SomeSIx
combineContractedSIx [] = Nothing
combineContractedSIx [s] = Just s
combineContractedSIx (SomeSIx s : rest) = do
  SomeSIx r <- combineContractedSIx rest
  Just (SomeSIx (SIxProd s r))

-- | Convert a built-in 'TensorSemiring'\'s multiplicative operator @⊗@ into a
-- 'RawExpr' binary op for lowering open multi-operand 'NContract's inside
-- enclosing 'NFor' lambdas.
semiringToMulOp ::
  forall n a.
  (TensorScalar a) =>
  SomeSemiring a ->
  Maybe (RawExpr n a -> RawExpr n a -> RawExpr n a)
semiringToMulOp (SomeSemiring (_ :: Proxy sr))
  | Just Refl <- eqT @sr @StandardSR = tryMul @a
  | Just Refl <- eqT @sr @LogSR = tryAdd @a
  | Just Refl <- eqT @sr @TropicalMaxSR = tryAdd @a
  | Just Refl <- eqT @sr @TropicalMinSR = tryAdd @a
  | Just Refl <- eqT @sr @BooleanSR =
      case eqT @a @Bool of
        Just Refl -> Just (mkBinOp BAnd)
        Nothing -> Nothing
  | otherwise = Nothing
  where
    tryMul :: forall b. (TensorScalar b) => Maybe (RawExpr n b -> RawExpr n b -> RawExpr n b)
    tryMul =
      case eqT @b @Float of
        Just Refl -> Just (mkBinOp BMul)
        Nothing -> case eqT @b @Double of
          Just Refl -> Just (mkBinOp BMul)
          Nothing -> case eqT @b @(Complex Float) of
            Just Refl -> Just (mkBinOp BMul)
            Nothing -> case eqT @b @(Complex Double) of
              Just Refl -> Just (mkBinOp BMul)
              Nothing -> case eqT @b @Int32 of
                Just Refl -> Just (mkBinOp BMul)
                Nothing -> case eqT @b @Int64 of
                  Just Refl -> Just (mkBinOp BMul)
                  Nothing -> case eqT @b @Word32 of
                    Just Refl -> Just (mkBinOp BMul)
                    Nothing -> case eqT @b @Word64 of
                      Just Refl -> Just (mkBinOp BMul)
                      Nothing -> Nothing

    tryAdd :: forall b. (TensorScalar b) => Maybe (RawExpr n b -> RawExpr n b -> RawExpr n b)
    tryAdd =
      case eqT @b @Float of
        Just Refl -> Just (mkBinOp BAdd)
        Nothing -> case eqT @b @Double of
          Just Refl -> Just (mkBinOp BAdd)
          Nothing -> Nothing

-- | Lower a single-operand or open 'NContract' into a unified 'NFor' (when 0
-- contracted axes: transpose\/diagonal\/broadcast\/outer product) or
-- 'NFor' + 'EReduce' (when >= 1 contracted axes over a built-in semiring).
tryLowerContractToFor ::
  forall n i a.
  (Distinct n, TensorScalar a) =>
  Scope n ->
  SomeSemiring a ->
  ContractSpec n i a ->
  Maybe (RawNode n i a)
tryLowerContractToFor sc sr spec =
  case csOperands spec of
    [] -> Nothing
    ops
      | let outSh = csOutShape spec
            outLs = csOutLabels spec,
        length outLs == length (sixFlatDims outSh),
        length (nub outLs) == length outLs,
        all (\(ContractOperand opN rawLs) -> length rawLs == length (sixFlatDims (rawNodeShape opN))) ops ->
          let contracted = nub [v | ContractOperand _ rawLs <- ops, v <- rawLs, v `notElem` outLs]
              buildProd :: forall m. (DExt n m) => IM.IntMap (SomeRawIxBox m) -> Maybe (RawExpr m a)
              buildProd fullMap = do
                terms <-
                  mapM
                    ( \(ContractOperand opN rawLs) -> do
                        srcIx <- buildAxisIxExpr fullMap (rawNodeShape opN) rawLs
                        pure (mkIndex (sinkNode opN) srcIx)
                    )
                    ops
                case terms of
                  [t] -> Just t
                  (t : ts) -> do
                    mulOp <- semiringToMulOp sr
                    Just (foldl' mulOp t ts)
                  [] -> Nothing
           in if null contracted
                then withFresh sc $ \outB _ -> do
                  let outMap = extractAxisIxMap outSh (RIxVar (nameOf outB) outSh) outLs
                  bodyE <- buildProd outMap
                  Just (mkFor outSh outB bodyE)
                else do
                  mon <- semiringToAddMonoid sr
                  let labelShapes =
                        IM.unions
                          [ collectLabelShapes (rawNodeShape opN) rawLs
                            | ContractOperand opN rawLs <- ops
                          ]
                  cShapes <- mapM (`IM.lookup` labelShapes) contracted
                  SomeSIx cSh <- combineContractedSIx cShapes
                  withFresh2 sc $ \outB redB _ ->
                    case dExtTrans (binderExt outB) (binderExt redB) of
                      Ext -> do
                        let outMap = extractAxisIxMap outSh (RIxVar (sinkName (nameOf outB)) outSh) outLs
                            redMap = extractAxisIxMap cSh (RIxVar (nameOf redB) cSh) contracted
                            fullMap = IM.union outMap redMap
                        bodyE <- buildProd fullMap
                        Just (mkFor outSh outB (mkReduce mon cSh redB bodyE))
    _ -> Nothing

-- | Unify surviving single-operand 'NContract' nodes with the 'NFor' \/
-- 'EReduce' pipeline (memoized by 'Digest' in @O(|V| + |E|)@).
--
-- Runs right after 'recognizeContractions' (so AD and chained-contraction
-- splicing still operate on 'NContract'), giving 1-operand contractions
-- ('contract', 'contractWith', 'contractScalar', 'trace') full horizontal
-- fusion, CPU SIMD reductions, CUDA @__shfl_down_sync@ warp-shuffle and
-- cooperative grid reductions, and zero-copy inlining for transposes\/diagonals.
lowerUnaryContracts :: forall i a. (TensorScalar a) => RawNode VoidS i a -> RawNode VoidS i a
lowerUnaryContracts root = evalState (goNode emptyScope root) (Map.empty, Map.empty)
  where
    goNode ::
      forall n j b.
      (Distinct n, TensorScalar b) =>
      Scope n ->
      RawNode n j b ->
      State RecState (RawNode n j b)
    goNode sc node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig . fst)
      case mHit of
        Just (RecNodeBox sh' (n' :: RawNode m j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure (unsafeCoerce n')
        _ -> do
          res <- goNodeWork sc node
          modify' (\(nm, em) -> (Map.insert dig (RecNodeBox sh0 res) nm, em))
          pure res

    goNodeWork ::
      forall n j b.
      (Distinct n, TensorScalar b) =>
      Scope n ->
      RawNode n j b ->
      State RecState (RawNode n j b)
    goNodeWork sc = \case
      n@(NInput {}) -> pure n
      NFor _ sh b body ->
        withExtendedScope sc b $ \sc' ->
          mkFor sh b <$> goExpr sc' body
      NReindex _ m inner -> mkReindex m <$> goNode sc inner
      NScatter _ cm si sj b dstIx valE ->
        withExtendedScope sc b $ \sc' ->
          mkScatter cm si sj b <$> goIx sc' dstIx <*> goExpr sc' valE
      NRunAccum _ cm sh (AccumProgram stms) ->
        mkRunAccum cm sh . AccumProgram <$> mapM (goAcc sc) stms
      NRunST _ sh (STProgram stms res) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunST sh . (`STProgram` res) <$> mapM (goST scL) stms
      NRunSTOut _ (STMultiCall _ stms outs) idx ->
        withSTBlockScope sc stms $ \scL ->
          (\stms' -> mkRunSTOut (mkSTMultiCall stms' outs) idx) <$> mapM (goST scL) stms
      NScan _ s initE xs bC bX step -> do
        ie <- goExpr sc initE
        xn <- goNode sc xs
        withExtendedScope sc bC $ \sc1 ->
          withExtendedScope sc1 bX $ \sc2 ->
            mkScan s ie xn bC bX <$> goExpr sc2 step
      NAssocScan _ m s xs -> mkAssocScan m s <$> goNode sc xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> goNode sc opN) (csOperands spec)
        let spec' = spec {csOperands = ops'}
            mClosedOps = mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> tryCloseNode opN) ops'
        pure $ case mClosedOps of
          Just closedOps
            | length closedOps == 1 ->
                case tryLowerContractToFor emptyScope sr (spec' {csOperands = closedOps}) of
                  Just unified -> sinkClosedNode unified
                  Nothing -> mkContract sr spec'
            | otherwise -> mkContract sr spec'
          Nothing ->
            case tryLowerContractToFor sc sr spec' of
              Just unified -> unified
              Nothing -> mkContract sr spec'
      NKernelPrim _ call idx ->
        (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> goHNodes sc (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> goHNodes sc ctxs
          <*> pure st
          <*> pure diag
          <*> goNode sc initN
          <*> pure (lowerUnaryContracts stepBody)
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> goNode sc inner

    goHNodes :: (Distinct n) => Scope n -> HNodeArgs n specs -> State RecState (HNodeArgs n specs)
    goHNodes _ HNNil = pure HNNil
    goHNodes sc (HNCons n rest) = HNCons <$> goNode sc n <*> goHNodes sc rest

    goHExprs :: (Distinct n) => Scope n -> HExprArgs n ts -> State RecState (HExprArgs n ts)
    goHExprs _ HANil = pure HANil
    goHExprs sc (HACons e rest) = HACons <$> goExpr sc e <*> goHExprs sc rest

    goIx :: (Distinct n) => Scope n -> RawIx n k -> State RecState (RawIx n k)
    goIx sc = \case
      RIxPair a b -> mkRawIxPair <$> goIx sc a <*> goIx sc b
      RIxFst p -> RIxFst <$> goIx sc p
      RIxSnd p -> RIxSnd <$> goIx sc p
      RIxInL sb a -> RIxInL sb <$> goIx sc a
      RIxInR sa b -> RIxInR sa <$> goIx sc b
      RIxTag p a -> mkRawIxTag p <$> goIx sc a
      RIxUntag a -> RIxUntag <$> goIx sc a
      RIxApplyIso iso a -> RIxApplyIso iso <$> goIx sc a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx sc a
      RIxFromOrd s e -> RIxFromOrd s <$> goExpr sc e
      other -> pure other

    goExpr :: forall n b. (Distinct n, Typeable b) => Scope n -> RawExpr n b -> State RecState (RawExpr n b)
    goExpr sc expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . snd)
      case mHit of
        Just (RecExprBox (e' :: RawExpr m b'))
          | Just Refl <- eqT @b @b' -> pure (unsafeCoerce e')
        _ -> do
          res <- goExprWork sc expr
          modify' (\(nm, em) -> (nm, Map.insert dig (RecExprBox res) em))
          pure res

    goExprWork :: (Distinct n) => Scope n -> RawExpr n b -> State RecState (RawExpr n b)
    goExprWork sc = \case
      e@(ELit {}) -> pure e
      e@(EScalarVar {}) -> pure e
      EOrd _ ix -> mkOrd <$> goIx sc ix
      e@(EShapeSize {}) -> pure e
      EUnOp _ op x -> mkUnOp op <$> goExpr sc x
      EBinOp _ op x y -> mkBinOp op <$> goExpr sc x <*> goExpr sc y
      ECmp _ op x y -> mkCmp op <$> goExpr sc x <*> goExpr sc y
      ESelect _ c t f -> mkSelect <$> goExpr sc c <*> goExpr sc t <*> goExpr sc f
      EIf _ c t f -> mkIf <$> goExpr sc c <*> goExpr sc t <*> goExpr sc f
      ELet _ b rhs body -> do
        rhs' <- goExpr sc rhs
        withExtendedScope sc b $ \sc' ->
          mkLet b rhs' <$> goExpr sc' body
      ECast _ x -> mkCast <$> goExpr sc x
      ERealPart _ x -> mkRealPart <$> goExpr sc x
      EImagPart _ x -> mkImagPart <$> goExpr sc x
      EMkComplex _ r im -> mkMkComplex <$> goExpr sc r <*> goExpr sc im
      EIndex _ node ix -> mkIndex <$> goNode sc node <*> goIx sc ix
      EReduce _ m s b body ->
        withExtendedScope sc b $ \sc' ->
          mkReduce m s b <$> goExpr sc' body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs sc args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> goExpr sc x
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIx sc ix
      ERunSTScalar _ (STProgram stms (RawExprS r)) ->
        withSTBlockScope sc stms $ \scL ->
          mkRunSTScalar <$> (STProgram <$> mapM (goST scL) stms <*> (RawExprS <$> goExpr scL r))
      EGuardedAffine _ aff ix db body -> do
        ix' <- goIx sc ix
        withExtendedScope sc db $ \sc' ->
          mkGuardedAffine aff ix' db <$> goExpr sc' body

    goAcc :: (Distinct n, Typeable b) => Scope n -> AccumStmt n k b -> State RecState (AccumStmt n k b)
    goAcc sc = \case
      AccumWrite ix e -> AccumWrite <$> goIx sc ix <*> goExpr sc e
      AccumParFor s b body ->
        withExtendedScope sc b $ \sc' ->
          AccumParFor s b <$> mapM (goAcc sc') body
      AccumWhen c body -> AccumWhen <$> goExpr sc c <*> mapM (goAcc sc) body

    goSlice :: (Distinct n) => Scope n -> STMTabSlice n b -> State RecState (STMTabSlice n b)
    goSlice sc s =
      STMTabSlice (smsTabId s)
        <$> goExpr sc (smsRowOff s)
        <*> goExpr sc (smsColOff s)
        <*> goExpr sc (smsRows s)
        <*> goExpr sc (smsCols s)
        <*> goExpr sc (smsRowStride s)
        <*> pure (smsOp s)

    goST :: (Distinct n) => Scope n -> STStmt n -> State RecState (STStmt n)
    goST sc = \case
      STNewRef r e -> STNewRef r <$> goExpr sc e
      STWriteRef r e -> STWriteRef r <$> goExpr sc e
      STNewMTab t s n -> STNewMTab t s <$> goNode sc n
      STWriteMTab t s ix e -> STWriteMTab t s <$> goIx sc ix <*> goExpr sc e
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> goIx sc ix <*> goExpr sc e
      STFor s b body ->
        withExtendedScope sc b $ \sc' ->
          STFor s b <$> mapM (goST sc') body
      STWhile c body -> STWhile <$> goExpr sc c <*> mapM (goST sc) body
      STWhen c body -> STWhen <$> goExpr sc c <*> mapM (goST sc) body
      STParFor s b body ->
        withExtendedScope sc b $ \sc' ->
          STParFor s b <$> mapM (goST sc') body
      STReduce m s b body rid ->
        withExtendedScope sc b $ \sc' ->
          STReduce m s b <$> goExpr sc' body <*> pure rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> goSlice sc sA <*> goSlice sc sB <*> goSlice sc sC <*> pure tri
