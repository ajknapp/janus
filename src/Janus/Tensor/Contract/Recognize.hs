{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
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
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Monoid (Sum (..))
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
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
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    Expr,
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
    ScalarUnOp (..),
    ixExprShape,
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
    rawNodeDigest,
    rawNodeShape,
    reifyMonoid,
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

--------------------------------------------------------------------------------
-- Automatic IR Contraction Recognition Pass
--------------------------------------------------------------------------------

data RecNodeBox where
  RecNodeBox :: (TensorScalar b) => !(SIx j) -> !(RawNode j b) -> RecNodeBox

data RecExprBox where
  RecExprBox :: (Typeable b) => !(RawExpr b) -> RecExprBox

data ScalarExprBox where
  ScalarExprBox :: (TensorScalar b) => !(RawExpr b) -> ScalarExprBox

-- | A peeled @ELet@ binding captured while descending into a reduction body:
-- position, scalar variable ID, enclosing environment, and RHS expression.
data PeeledLet = PeeledLet !Int !Int !(IM.IntMap PeeledLet) !ScalarExprBox

type RecState = (Map.Map Digest RecNodeBox, Map.Map Digest RecExprBox)

-- | Count incoming DAG edges to every 'RawNode' digest in @O(|V| + |E|)@ time
-- so single-use 'NContract' intermediates can be safely spliced into outer
-- 'NContract' hypergraphs without duplicating work.
countNodeRefEdges :: RawNode i a -> Map.Map Digest Int
countNodeRefEdges root = fst $ execState (visitNode root) (Map.empty, Map.empty)
  where
    visitNode :: RawNode j b -> State (Map.Map Digest Int, Map.Map Digest ()) ()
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
            NRunSTOut _ call _ -> mapM_ visitST (smcStmts call)
            NScan _ _ initE xs _ _ stepE -> visitExpr initE >> visitNode xs >> visitExpr stepE
            NAssocScan _ _ _ xs -> visitNode xs
            NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> visitNode opN) (csOperands spec)
            NKernelPrim _ call _ -> visitHNodes (kcArgs call)
            NIterate _ _ ctxs _ _ initN _ -> visitHNodes ctxs >> visitNode initN
            NAnnotate _ _ inner -> visitNode inner

    visitHNodes :: HNodeArgs specs -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitHNodes HNNil = pure ()
    visitHNodes (HNCons n rest) = visitNode n >> visitHNodes rest

    visitHExprs :: HExprArgs ts -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitHExprs HANil = pure ()
    visitHExprs (HACons e rest) = visitExpr e >> visitHExprs rest

    visitIx :: IxExpr k -> State (Map.Map Digest Int, Map.Map Digest ()) ()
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

    visitExpr :: RawExpr b -> State (Map.Map Digest Int, Map.Map Digest ()) ()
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
            EMkComplex _ r i -> visitExpr r >> visitExpr i
            EIndex _ node ix -> visitNode node >> visitIx ix
            EReduce _ _ _ _ b -> visitExpr b
            EScalarPrim _ _ args -> visitHExprs args
            EAnnotate _ _ x -> visitExpr x
            EReadMTab _ _ _ ix -> visitIx ix
            ERunSTScalar _ (STProgram stms r) -> mapM_ visitST stms >> visitExpr r
            EGuardedAffine _ _ ix _ b -> visitIx ix >> visitExpr b
            _ -> pure ()

    visitAcc :: AccumStmt k b -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitAcc = \case
      AccumWrite ix e -> visitIx ix >> visitExpr e
      AccumParFor _ _ body -> mapM_ visitAcc body
      AccumWhen c body -> visitExpr c >> mapM_ visitAcc body

    visitSlice :: STMTabSlice b -> State (Map.Map Digest Int, Map.Map Digest ()) ()
    visitSlice s =
      visitExpr (smsRowOff s)
        >> visitExpr (smsColOff s)
        >> visitExpr (smsRows s)
        >> visitExpr (smsCols s)
        >> visitExpr (smsRowStride s)

    visitST :: STStmt -> State (Map.Map Digest Int, Map.Map Digest ()) ()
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
recognizeContractions :: forall i a. (TensorScalar a) => RawNode i a -> RawNode i a
recognizeContractions root =
  let lifted = evalState (recNode Map.empty root) (Map.empty, Map.empty)
      refCounts = countNodeRefEdges lifted
   in evalState (recNode refCounts lifted) (Map.empty, Map.empty)
  where
    recNode :: forall j b. (TensorScalar b) => Map.Map Digest Int -> RawNode j b -> State RecState (RawNode j b)
    recNode refCounts node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig . fst)
      case mHit of
        Just (RecNodeBox sh' (n' :: RawNode j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- recNodeWork refCounts node
          modify' (\(nm, em) -> (Map.insert dig (RecNodeBox sh0 res) nm, em))
          pure res

    recNodeWork :: forall j b. (TensorScalar b) => Map.Map Digest Int -> RawNode j b -> State RecState (RawNode j b)
    recNodeWork refCounts = \case
      n@(NInput {}) -> pure n
      NFor _ outSh outVar body -> do
        body1 <- recExpr refCounts body
        case tryRecognizeForExpr outSh outVar body1 of
          Just (cNode, []) -> pure (mergeChainedContract refCounts cNode)
          Just (cNode, scaledPost) ->
            let cMerged = mergeChainedContract refCounts cNode
             in pure (mkFor outSh outVar (applyPostFactors (mkIndex cMerged (RIxVar outVar outSh)) scaledPost))
          Nothing -> do
            let body2 = liftInnerContractions refCounts outSh outVar body1
            pure (mkFor outSh outVar body2)
      NReindex _ m inner -> mkReindex m <$> recNode refCounts inner
      NScatter _ cm si sj v dstIx valE -> mkScatter cm si sj v <$> recIx refCounts dstIx <*> recExpr refCounts valE
      NRunAccum _ cm sh (AccumProgram stms) -> mkRunAccum cm sh . AccumProgram <$> mapM (recAcc refCounts) stms
      NRunST _ sh (STProgram stms res) -> mkRunST sh . (`STProgram` res) <$> mapM (recST refCounts) stms
      NRunSTOut _ call idx -> (\stms' -> mkRunSTOut (mkSTMultiCall stms' (smcOuts call)) idx) <$> mapM (recST refCounts) (smcStmts call)
      NScan _ s initE xs cv xv step -> (\ie xn se -> mkScan s ie xn cv xv se) <$> recExpr refCounts initE <*> recNode refCounts xs <*> recExpr refCounts step
      NAssocScan _ m s xs -> mkAssocScan m s <$> recNode refCounts xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> recNode refCounts opN) (csOperands spec)
        pure (mergeChainedContract refCounts (mkContract sr (spec {csOperands = ops'})))
      NKernelPrim _ call idx -> (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> recHNodes refCounts (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> recHNodes refCounts ctxs
          <*> pure st
          <*> pure diag
          <*> recNode refCounts initN
          <*> pure (if Map.null refCounts then recognizeContractions stepBody else stepBody)
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> recNode refCounts inner

    recHNodes :: Map.Map Digest Int -> HNodeArgs specs -> State RecState (HNodeArgs specs)
    recHNodes _ HNNil = pure HNNil
    recHNodes rc (HNCons n rest) = HNCons <$> recNode rc n <*> recHNodes rc rest

    recHExprs :: Map.Map Digest Int -> HExprArgs ts -> State RecState (HExprArgs ts)
    recHExprs _ HANil = pure HANil
    recHExprs rc (HACons e rest) = HACons <$> recExpr rc e <*> recHExprs rc rest

    recIx :: Map.Map Digest Int -> IxExpr k -> State RecState (IxExpr k)
    recIx rc = \case
      RIxPair a b -> RIxPair <$> recIx rc a <*> recIx rc b
      RIxFst p -> RIxFst <$> recIx rc p
      RIxSnd p -> RIxSnd <$> recIx rc p
      RIxInL sb a -> RIxInL sb <$> recIx rc a
      RIxInR sa b -> RIxInR sa <$> recIx rc b
      RIxTag p a -> RIxTag p <$> recIx rc a
      RIxUntag a -> RIxUntag <$> recIx rc a
      RIxApplyIso iso a -> RIxApplyIso iso <$> recIx rc a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> recIx rc a
      RIxFromOrd s e -> RIxFromOrd s <$> recExpr rc e
      other -> pure other

    recExpr :: forall b. (Typeable b) => Map.Map Digest Int -> RawExpr b -> State RecState (RawExpr b)
    recExpr rc expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . snd)
      case mHit of
        Just (RecExprBox (e' :: RawExpr b'))
          | Just Refl <- eqT @b @b' -> pure e'
        _ -> do
          res <- recExprWork rc expr
          modify' (\(nm, em) -> (nm, Map.insert dig (RecExprBox res) em))
          pure res

    recExprWork :: forall b. Map.Map Digest Int -> RawExpr b -> State RecState (RawExpr b)
    recExprWork rc = \case
      e@(ELit {}) -> pure e
      e@(EScalarVar {}) -> pure e
      EOrd _ ix -> mkOrd <$> recIx rc ix
      e@(EShapeSize {}) -> pure e
      EUnOp _ op x -> mkUnOp op <$> recExpr rc x
      EBinOp _ op x y -> mkBinOp op <$> recExpr rc x <*> recExpr rc y
      ECmp _ op x y -> mkCmp op <$> recExpr rc x <*> recExpr rc y
      ESelect _ c t f -> mkSelect <$> recExpr rc c <*> recExpr rc t <*> recExpr rc f
      EIf _ c t f -> mkIf <$> recExpr rc c <*> recExpr rc t <*> recExpr rc f
      ELet _ v rhs body -> mkLet v <$> recExpr rc rhs <*> recExpr rc body
      ECast _ x -> mkCast <$> recExpr rc x
      ERealPart _ x -> mkRealPart <$> recExpr rc x
      EImagPart _ x -> mkImagPart <$> recExpr rc x
      EMkComplex _ r i -> mkMkComplex <$> recExpr rc r <*> recExpr rc i
      EIndex _ node ix -> mkIndex <$> recNode rc node <*> recIx rc ix
      EReduce _ m s v body -> mkReduce m s v <$> recExpr rc body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> recHExprs rc args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> recExpr rc x
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> recIx rc ix
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar <$> (STProgram <$> mapM (recST rc) stms <*> recExpr rc r)
      EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> recIx rc ix <*> recExpr rc body

    recAcc :: (Typeable b) => Map.Map Digest Int -> AccumStmt k b -> State RecState (AccumStmt k b)
    recAcc rc = \case
      AccumWrite ix e -> AccumWrite <$> recIx rc ix <*> recExpr rc e
      AccumParFor s v body -> AccumParFor s v <$> mapM (recAcc rc) body
      AccumWhen c body -> AccumWhen <$> recExpr rc c <*> mapM (recAcc rc) body

    recSlice :: Map.Map Digest Int -> STMTabSlice b -> State RecState (STMTabSlice b)
    recSlice rc s =
      STMTabSlice (smsTabId s)
        <$> recExpr rc (smsRowOff s)
        <*> recExpr rc (smsColOff s)
        <*> recExpr rc (smsRows s)
        <*> recExpr rc (smsCols s)
        <*> recExpr rc (smsRowStride s)
        <*> pure (smsOp s)

    recST :: Map.Map Digest Int -> STStmt -> State RecState STStmt
    recST rc = \case
      STNewRef r e -> STNewRef r <$> recExpr rc e
      STWriteRef r e -> STWriteRef r <$> recExpr rc e
      STNewMTab t s n -> STNewMTab t s <$> recNode rc n
      STWriteMTab t s ix e -> STWriteMTab t s <$> recIx rc ix <*> recExpr rc e
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> recIx rc ix <*> recExpr rc e
      STFor s v body -> STFor s v <$> mapM (recST rc) body
      STWhile c body -> STWhile <$> recExpr rc c <*> mapM (recST rc) body
      STWhen c body -> STWhen <$> recExpr rc c <*> mapM (recST rc) body
      STParFor s v body -> STParFor s v <$> mapM (recST rc) body
      STReduce m s v body rid -> STReduce m s v <$> recExpr rc body <*> pure rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> recSlice rc sA <*> recSlice rc sB <*> recSlice rc sC <*> pure tri

-- | Splice single-use inner 'NContract' operands (same semiring, distinct
-- output labels, bounded hypergraph size) into an outer 'NContract' so
-- chained contractions like @(A \@ B) \@ C@ are globally parenthesized.
mergeChainedContract :: forall i a. (TensorScalar a) => Map.Map Digest Int -> RawNode i a -> RawNode i a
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

applyPostFactors :: (TensorScalar a) => RawExpr a -> [(ScalarBinOp a, RawExpr a)] -> RawExpr a
applyPostFactors = foldl' (\acc (op, f) -> mkBinOp op acc f)

-- | Lift pure contraction 'EReduce' subexpressions embedded inside a pointwise
-- 'NFor' epilogue (memoized by 'rawExprDigest' for strictly @O(|V| + |E|)@ time).
liftInnerContractions ::
  forall i a.
  (Typeable a) =>
  Map.Map Digest Int ->
  SIx i ->
  Int ->
  RawExpr a ->
  RawExpr a
liftInnerContractions refCounts outSh outVar expr0 = evalState (go expr0) Map.empty
  where
    go :: forall b. (Typeable b) => RawExpr b -> State (Map.Map Digest RecExprBox) (RawExpr b)
    go expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just (RecExprBox (e' :: RawExpr b'))
          | Just Refl <- eqT @b @b' -> pure e'
        _ -> do
          res <- goWork expr
          modify' (Map.insert dig (RecExprBox res))
          pure res

    goWork :: forall b. RawExpr b -> State (Map.Map Digest RecExprBox) (RawExpr b)
    goWork = \case
      r@(EReduce {}) ->
        pure $ case tryRecognizeForExpr outSh outVar r of
          Just (cNode, postFs) ->
            let cMerged = mergeChainedContract refCounts cNode
             in applyPostFactors (mkIndex cMerged (RIxVar outVar outSh)) postFs
          Nothing -> r
      EUnOp _ op x -> mkUnOp op <$> go x
      EBinOp _ op x y -> mkBinOp op <$> go x <*> go y
      ECmp _ op x y -> mkCmp op <$> go x <*> go y
      ESelect _ c t f -> mkSelect <$> go c <*> go t <*> go f
      EIf _ c t f -> (\c' -> mkIf c' t f) <$> go c
      ELet _ v rhs body -> mkLet v <$> go rhs <*> go body
      ECast _ x -> mkCast <$> go x
      ERealPart _ x -> mkRealPart <$> go x
      EImagPart _ x -> mkImagPart <$> go x
      EMkComplex _ r im -> mkMkComplex <$> go r <*> go im
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> go x
      other -> pure other

-- | Peel nested 'EReduce' binders over the same monoid and check if the inner
-- scalar expression is a semiring product of at least 2 indexed tensors
-- (optionally with reduction-invariant scalar multipliers peeled into post-ops
-- and unary wrappers lifted into virtual 'NFor' operands).
tryRecognizeForExpr ::
  forall i a.
  (TensorScalar a) =>
  SIx i ->
  Int ->
  RawExpr a ->
  Maybe (RawNode i a, [(ScalarBinOp a, RawExpr a)])
tryRecognizeForExpr outSh outVar body =
  let (redBinders, innerExpr) = peelReduces body
   in case redBinders of
        [] -> Nothing
        ((firstMonoid, _, _) : _) -> do
          -- Ensure all nested reductions use the exact same monoid
          sr <- monoidToSemiring firstMonoid innerExpr
          -- Ensure every binder in redBinders matches the first monoid, and skip
          -- trivial K=1 outer products so they remain vertically fusible NFor loops!
          let isTrivialK1 = all (\(_, SomeSIxBox rSh, _) -> sixStaticSize rSh == Just 1) redBinders
          if not isTrivialK1 && all (\(m, _, _) -> sameMonoidTag m firstMonoid) redBinders
            then do
              -- Assign flat vertex IDs to outer variable and each reduction variable
              let redVarSet = IS.fromList [rv | (_, _, rv) <- redBinders]
                  ((outLabels, redLabels, varLabelMap), vertMap) =
                    runState
                      ( do
                          oLs <- allocVarAxes outSh
                          let m0 = IM.singleton outVar (SomeSIxBox outSh, oLs)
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
              (operands, postFactors) <- extractSemiringFactors sr redVarSet varLabelMap innerExpr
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

peelReduces :: RawExpr a -> ([(MonoidSpec a, SomeSIxBox, Int)], RawExpr a)
peelReduces (EReduce _ m s v inner) =
  let (rest, core) = peelReduces inner
   in ((m, SomeSIxBox s, v) : rest, core)
peelReduces e = ([], e)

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
monoidToSemiring :: forall a. (TensorScalar a) => MonoidSpec a -> RawExpr a -> Maybe (SomeSemiring a)
monoidToSemiring ms expr =
  case unwrapLets expr of
    EBinOp _ BMul _ _ ->
      case msFastKind ms of
        MonoidFastAdd -> tryStandardSR @a
        _ -> Nothing
    EBinOp _ BDiv _ _ ->
      case msFastKind ms of
        MonoidFastAdd -> tryStandardSR @a
        _ -> Nothing
    EBinOp _ BAdd _ _ ->
      case msFastKind ms of
        MonoidFastLogAddExp -> tryLogSR @a
        MonoidFastMax -> tryTropMaxSR @a
        MonoidFastMin -> tryTropMinSR @a
        _ -> Nothing
    EBinOp _ BSub _ _ ->
      case msFastKind ms of
        MonoidFastLogAddExp -> tryLogSR @a
        MonoidFastMax -> tryTropMaxSR @a
        MonoidFastMin -> tryTropMinSR @a
        _ -> Nothing
    EBinOp _ BAnd _ _ ->
      case msFastKind ms of
        MonoidFastOr -> do
          Refl <- eqT @a @Bool
          Just (someSemiring @BooleanSR @Bool)
        _ -> Nothing
    _ -> Nothing
  where
    unwrapLets (ELet _ _ _ b) = unwrapLets b
    unwrapLets e = e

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
-- than inlining them.
resolveInvariantExpr ::
  forall b.
  (TensorScalar b) =>
  IS.IntSet ->
  Int ->
  IM.IntMap PeeledLet ->
  [PeeledLet] ->
  RawExpr b ->
  Maybe (RawExpr b)
resolveInvariantExpr redVars rootEnvId rootScEnv letsRev rootExpr =
  let (ok, (_, _, needed)) =
        runState
          (checkE redVars IS.empty rootEnvId rootScEnv rootExpr)
          (Map.empty, IM.empty, IS.empty)
   in if ok
        then Just (wrapNeeded (reverse letsRev) needed rootExpr)
        else Nothing
  where
    wrapNeeded :: [PeeledLet] -> IS.IntSet -> RawExpr b -> RawExpr b
    wrapNeeded [] _ e = e
    wrapNeeded (PeeledLet pos v _ (ScalarExprBox rhs) : rest) needed e
      | IS.member pos needed = mkLet v rhs (wrapNeeded rest needed e)
      | otherwise = wrapNeeded rest needed e

    andM :: State s Bool -> State s Bool -> State s Bool
    andM ma mb = do
      a <- ma
      if a then mb else pure False

    checkE ::
      forall c.
      IS.IntSet ->
      IS.IntSet ->
      Int ->
      IM.IntMap PeeledLet ->
      RawExpr c ->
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
              | IS.member v shadow -> pure True
              | otherwise ->
                  case IM.lookup v scEnv of
                    Nothing -> pure True
                    Just (PeeledLet pos _ defEnv (ScalarExprBox rhs)) -> do
                      modify' (\(em, lm, nd) -> (em, lm, IS.insert pos nd))
                      mLet <- gets (\(_, lm, _) -> IM.lookup pos lm)
                      case mLet of
                        Just cached -> pure cached
                        Nothing -> do
                          rhsOk <- checkE redVars IS.empty (pos + 1) defEnv rhs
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
            ELet _ v r b ->
              checkE rvs shadow envId scEnv r
                `andM` checkE rvs (IS.insert v shadow) envId scEnv b
            ECast _ x -> checkE rvs shadow envId scEnv x
            ERealPart _ x -> checkE rvs shadow envId scEnv x
            EImagPart _ x -> checkE rvs shadow envId scEnv x
            EMkComplex _ r i -> checkE rvs shadow envId scEnv r `andM` checkE rvs shadow envId scEnv i
            EIndex _ n ix
              | nodeIsClosed n -> checkIx rvs shadow envId scEnv ix
              | otherwise -> pure False
            EReduce _ _ _ v b -> checkE (IS.delete v rvs) shadow envId scEnv b
            EScalarPrim _ _ args -> checkH rvs shadow envId scEnv args
            EAnnotate _ _ x -> checkE rvs shadow envId scEnv x
            EReadSTRef {} -> pure False
            EReadMTab {} -> pure False
            ERunSTScalar {} -> pure False
            EGuardedAffine _ _ ix dv b ->
              checkIx rvs shadow envId scEnv ix
                `andM` checkE (IS.delete dv rvs) shadow envId scEnv b
          modify' (\(em, lm, nd) -> (Map.insert key ok em, lm, nd))
          pure ok

    checkH ::
      IS.IntSet ->
      IS.IntSet ->
      Int ->
      IM.IntMap PeeledLet ->
      HExprArgs ts ->
      State (Map.Map (IS.IntSet, IS.IntSet, Int, Digest) Bool, IM.IntMap Bool, IS.IntSet) Bool
    checkH _ _ _ _ HANil = pure True
    checkH rvs shadow envId scEnv (HACons e rest) =
      checkE rvs shadow envId scEnv e `andM` checkH rvs shadow envId scEnv rest

    checkIx ::
      IS.IntSet ->
      IS.IntSet ->
      Int ->
      IM.IntMap PeeledLet ->
      IxExpr k ->
      State (Map.Map (IS.IntSet, IS.IntSet, Int, Digest) Bool, IM.IntMap Bool, IS.IntSet) Bool
    checkIx rvs shadow envId scEnv = \case
      RIxVar v _ -> pure (not (IS.member v rvs))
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

-- | Extract a flat list of indexed tensor operands (plus any peeled
-- reduction-invariant scalar multipliers/divisors/shifts) from a semiring
-- product tree in memoized @O(|V| + |E|)@ time with bounded operand count.
extractSemiringFactors ::
  forall a.
  (TensorScalar a) =>
  SomeSemiring a ->
  IS.IntSet ->
  IM.IntMap (SomeSIxBox, [Int]) ->
  RawExpr a ->
  Maybe ([ContractOperand a], [(ScalarBinOp a, RawExpr a)])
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
      IM.IntMap PeeledLet ->
      RawExpr a ->
      Maybe (RawExpr a)
    unwrapIndexThroughLets scEnv = loop (0 :: Int) scEnv
      where
        loop depth env e
          | depth > 16 = Nothing
          | otherwise = case e of
              EScalarVar _ v _ ->
                case IM.lookup v env of
                  Just (PeeledLet _ _ defEnv (ScalarExprBox (rhs :: RawExpr c)))
                    | Just Refl <- eqT @a @c -> loop (depth + 1) defEnv rhs
                  _ -> Nothing
              EIndex {} -> Just e
              _ -> Nothing

    combineOps ::
      ([ContractOperand a], [(ScalarBinOp a, RawExpr a)]) ->
      ([ContractOperand a], [(ScalarBinOp a, RawExpr a)]) ->
      Maybe ([ContractOperand a], [(ScalarBinOp a, RawExpr a)])
    combineOps (ls, lPost) (rs, rPost)
      | length ls + length rs <= maxExtractedOperands = Just (ls <> rs, lPost <> rPost)
      | otherwise = Nothing

    go ::
      Maybe (ScalarUnOp a) ->
      Int ->
      IM.IntMap PeeledLet ->
      [PeeledLet] ->
      RawExpr a ->
      State (Int, Map.Map (Bool, Int, Digest) (Maybe ([ContractOperand a], [(ScalarBinOp a, RawExpr a)]))) (Maybe ([ContractOperand a], [(ScalarBinOp a, RawExpr a)]))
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
      Maybe (ScalarUnOp a) ->
      Int ->
      IM.IntMap PeeledLet ->
      [PeeledLet] ->
      RawExpr a ->
      State (Int, Map.Map (Bool, Int, Digest) (Maybe ([ContractOperand a], [(ScalarBinOp a, RawExpr a)]))) (Maybe ([ContractOperand a], [(ScalarBinOp a, RawExpr a)]))
    goWork mInv _ scEnv letsRev (ELet _ v rhs body) = do
      pos <- gets fst
      let pLet = PeeledLet pos v scEnv (ScalarExprBox rhs)
          scEnv' = IM.insert v pLet scEnv
          letsRev' = pLet : letsRev
      modify' (\(_, mm) -> (pos + 1, mm))
      go mInv (pos + 1) scEnv' letsRev' body
    goWork mInv _ scEnv letsRev (EScalarVar _ v _) =
      case IM.lookup v scEnv of
        Just (PeeledLet pos _ defEnv (ScalarExprBox (rhs :: RawExpr c)))
          | Just Refl <- eqT @a @c ->
              let defLetsRev = dropWhile (\(PeeledLet p _ _ _) -> p >= pos) letsRev
               in go mInv pos defEnv defLetsRev rhs
        _ -> pure Nothing
    goWork mInv envId scEnv letsRev (EBinOp _ op l r)
      | isMulOp op = do
          mL <- go mInv envId scEnv letsRev l
          mR <- go mInv envId scEnv letsRev r
          let invPostOp = case (mInv, op) of
                (Nothing, _) -> Just op
                (Just UNeg, BAdd) -> Just BSub
                (Just URecip, BMul) -> Just BDiv
                _ -> Nothing
          pure $ case (mL, mR) of
            (Just lRes, Just rRes) -> combineOps lRes rRes
            (Just (ls, lPost), Nothing)
              | Just postOp <- invPostOp,
                Just r' <- resolveInvariantExpr redVars envId scEnv letsRev r ->
                  Just (ls, lPost <> [(postOp, r')])
            (Nothing, Just (rs, rPost))
              | Just postOp <- invPostOp,
                Just l' <- resolveInvariantExpr redVars envId scEnv letsRev l ->
                  Just (rs, (postOp, l') : rPost)
            _ -> Nothing
    -- Additive-product semirings (LogSR / TropicalMaxSR / TropicalMinSR):
    -- l - r  ===  l + (-r) (and -(l - r) === r - l).
    goWork mInv envId scEnv letsRev (EBinOp _ BSub l r)
      | isAddMulSR = do
          mL <- go mInv envId scEnv letsRev l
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
              | Just r' <- resolveInvariantExpr redVars envId scEnv letsRev r ->
                  pure (Just (ls, lPost <> [(rPostOp, r')]))
            _ -> do
              mR <- go rInv envId scEnv letsRev r
              pure $ case (mL, mR) of
                (Just lRes, Just rRes) -> combineOps lRes rRes
                (Nothing, Just (rs, rPost))
                  | Just l' <- resolveInvariantExpr redVars envId scEnv letsRev l ->
                      Just (rs, (lPostOp, l') : rPost)
                _ -> Nothing
    -- StandardSR: l / r  ===  l * recip(r) (and 1/(l / r) === r / l).
    goWork mInv envId scEnv letsRev (EBinOp _ BDiv l r)
      | isStdSR = do
          mL <- go mInv envId scEnv letsRev l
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
              | Just r' <- resolveInvariantExpr redVars envId scEnv letsRev r ->
                  pure (Just (ls, lPost <> [(rPostOp, r')]))
            _ -> do
              mR <- go rInv envId scEnv letsRev r
              pure $ case (mL, mR) of
                (Just lRes, Just rRes) -> combineOps lRes rRes
                (Nothing, Just (rs, rPost))
                  | Just l' <- resolveInvariantExpr redVars envId scEnv letsRev l ->
                      Just (rs, (lPostOp, l') : rPost)
                _ -> Nothing
    goWork mInv _ _ _ (EIndex _ node ix)
      | nodeIsClosed node =
          pure $ do
            labels <- resolveIxLabels varMap ix
            let opNode = case mInv of
                  Nothing -> node
                  Just invOp ->
                    let sh = rawNodeShape node
                     in mkFor sh 0 (mkUnOp invOp (mkIndex node (RIxVar 0 sh)))
            pure ([ContractOperand opNode labels], [])
    goWork mInv envId scEnv letsRev (EUnOp _ uOp inner) =
      case mInv of
        Just invOp | sameInvUnOp uOp invOp -> go Nothing envId scEnv letsRev inner
        _ ->
          pure $ case unwrapIndexThroughLets scEnv inner of
            Just (EIndex _ node ix)
              | nodeIsClosed node -> do
                  labels <- resolveIxLabels varMap ix
                  let sh = rawNodeShape node
                      baseE = mkUnOp uOp (mkIndex node (RIxVar 0 sh))
                      wrappedE = case mInv of
                        Nothing -> baseE
                        Just invOp -> mkUnOp invOp baseE
                      vNode = mkFor sh 0 wrappedE
                  pure ([ContractOperand vNode labels], [])
            _ -> Nothing
    goWork _ _ _ _ _ = pure Nothing

-- | Map an 'IxExpr' composed of bound variables, projections ('IxFst'/'IxSnd'),
-- pairs ('IxPair'), tags, and general axis-permuting 'IxIso's to its flat list
-- of hypergraph vertex IDs.
resolveIxLabels :: IM.IntMap (SomeSIxBox, [Int]) -> IxExpr j -> Maybe [Int]
resolveIxLabels varMap = go
  where
    go :: IxExpr k -> Maybe [Int]
    go (RIxVar v _) = snd <$> IM.lookup v varMap
    go (RIxPair a b) = (<>) <$> go a <*> go b
    go (RIxFst p) = do
      ls <- go p
      case ixExprShape p of
        SIxProd shL _ -> pure (take (length (sixFlatDims shL)) ls)
    go (RIxSnd p) = do
      ls <- go p
      case ixExprShape p of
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

data SomeIxExprBox where
  SomeIxExprBox :: !(SIx k) -> !(IxExpr k) -> SomeIxExprBox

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

-- | Maximum index variable ID appearing anywhere inside a 'RawNode' DAG
-- (memoized by 'Digest' for both nodes and expressions in @O(|V| + |E|)@).
maxIxVarInNode :: RawNode i a -> Int
maxIxVarInNode root =
  let (_, _, m) = execState (goN root) (Set.empty, Set.empty, -1)
   in m
  where
    bump :: Int -> State (Set.Set Digest, Set.Set Digest, Int) ()
    bump v = modify' (\(visN, visE, m) -> (visN, visE, max m v))

    goN :: RawNode j b -> State (Set.Set Digest, Set.Set Digest, Int) ()
    goN n = do
      let d = rawNodeDigest n
      seen <- gets (\(visN, _, _) -> Set.member d visN)
      if seen
        then pure ()
        else do
          modify' (\(visN, visE, m) -> (Set.insert d visN, visE, m))
          case n of
            NInput {} -> pure ()
            NFor _ _ v body -> bump v >> goE body
            NReindex _ _ inner -> goN inner
            NScatter _ _ _ _ v dstIx valE -> bump v >> goIx dstIx >> goE valE
            NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
            NRunST _ _ (STProgram stms _) -> mapM_ goST stms
            NRunSTOut _ call _ -> mapM_ goST (smcStmts call)
            NScan _ _ initE xs _ _ stepE -> goE initE >> goN xs >> goE stepE
            NAssocScan _ _ _ xs -> goN xs
            NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> goN opN) (csOperands spec)
            NKernelPrim _ call _ -> goHN (kcArgs call)
            NIterate _ _ ctxs _ _ initN stepB -> goHN ctxs >> goN initN >> goN stepB
            NAnnotate _ _ inner -> goN inner

    goHN :: HNodeArgs specs -> State (Set.Set Digest, Set.Set Digest, Int) ()
    goHN HNNil = pure ()
    goHN (HNCons n rest) = goN n >> goHN rest

    goHE :: HExprArgs ts -> State (Set.Set Digest, Set.Set Digest, Int) ()
    goHE HANil = pure ()
    goHE (HACons e rest) = goE e >> goHE rest

    goIx :: IxExpr k -> State (Set.Set Digest, Set.Set Digest, Int) ()
    goIx = \case
      RIxVar v _ -> bump v
      RIxConst {} -> pure ()
      RIxPair a b -> goIx a >> goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e

    goE :: RawExpr b -> State (Set.Set Digest, Set.Set Digest, Int) ()
    goE e = do
      let d = rawExprDigest e
      seen <- gets (\(_, visE, _) -> Set.member d visE)
      if seen
        then pure ()
        else do
          modify' (\(visN, visE, m) -> (visN, Set.insert d visE, m))
          case e of
            EOrd _ ix -> goIx ix
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> goE x >> goE y
            ECmp _ _ x y -> goE x >> goE y
            ESelect _ c t f -> goE c >> goE t >> goE f
            EIf _ c t f -> goE c >> goE t >> goE f
            ELet _ _ r b -> goE r >> goE b
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r i -> goE r >> goE i
            EIndex _ n ix -> goN n >> goIx ix
            EReduce _ _ _ v b -> bump v >> goE b
            EScalarPrim _ _ args -> goHE args
            EAnnotate _ _ x -> goE x
            EReadMTab _ _ _ ix -> goIx ix
            ERunSTScalar _ (STProgram stms r) -> mapM_ goST stms >> goE r
            EGuardedAffine _ _ ix dv b -> goIx ix >> bump dv >> goE b
            _ -> pure ()

    goAcc :: AccumStmt k b -> State (Set.Set Digest, Set.Set Digest, Int) ()
    goAcc = \case
      AccumWrite ix e -> goIx ix >> goE e
      AccumParFor _ v b -> bump v >> mapM_ goAcc b
      AccumWhen c b -> goE c >> mapM_ goAcc b

    goSlice :: STMTabSlice b -> State (Set.Set Digest, Set.Set Digest, Int) ()
    goSlice s =
      goE (smsRowOff s)
        >> goE (smsColOff s)
        >> goE (smsRows s)
        >> goE (smsCols s)
        >> goE (smsRowStride s)

    goST :: STStmt -> State (Set.Set Digest, Set.Set Digest, Int) ()
    goST = \case
      STNewRef _ e -> goE e
      STWriteRef _ e -> goE e
      STNewMTab _ _ n -> goN n
      STWriteMTab _ _ ix e -> goIx ix >> goE e
      STAtomicAddMTab _ _ ix e -> goIx ix >> goE e
      STFor _ v b -> bump v >> mapM_ goST b
      STWhile c b -> goE c >> mapM_ goST b
      STWhen c b -> goE c >> mapM_ goST b
      STParFor _ v b -> bump v >> mapM_ goST b
      STReduce _ _ v b _ -> bump v >> goE b
      STContractUpdate _ _ sA sB sC _ -> goSlice sA >> goSlice sB >> goSlice sC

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

-- | Map every flat label in @sh0@ to its direct structural 'IxExpr' projection
-- from @ix0@ (using 'RIxFst'/'RIxSnd'/'RIxUntag' with zero ordinal arithmetic).
extractAxisIxMap :: SIx k -> IxExpr k -> [Int] -> IM.IntMap SomeIxExprBox
extractAxisIxMap sh0 ix0 ls0 = case (sh0, ls0) of
  (SIxUnit, []) -> IM.empty
  (s@(SIxFin _), [l]) -> IM.singleton l (SomeIxExprBox s ix0)
  (s@(SIxDyn _), [l]) -> IM.singleton l (SomeIxExprBox s ix0)
  (s@(SIxSum _ _), [l]) -> IM.singleton l (SomeIxExprBox s ix0)
  (SIxTagged _ inner, ls) -> extractAxisIxMap inner (RIxUntag ix0) ls
  (SIxProd sL sR, ls) ->
    let nL = length (sixFlatDims sL)
     in IM.union
          (extractAxisIxMap sL (RIxFst ix0) (take nL ls))
          (extractAxisIxMap sR (RIxSnd ix0) (drop nL ls))
  _ -> IM.empty

-- | Reconstruct an operand's 'IxExpr' structurally from per-label 'IxExpr's.
buildAxisIxExpr :: IM.IntMap SomeIxExprBox -> SIx j -> [Int] -> Maybe (IxExpr j)
buildAxisIxExpr ixMap sh0 ls0 = case (sh0, ls0) of
  (SIxUnit, []) -> Just (RIxConst 0 SIxUnit)
  (s@(SIxFin _), [l]) -> lookupAs s l
  (s@(SIxDyn _), [l]) -> lookupAs s l
  (s@(SIxSum _ _), [l]) -> lookupAs s l
  (SIxTagged p inner, ls) -> RIxTag p <$> buildAxisIxExpr ixMap inner ls
  (SIxProd sL sR, ls) ->
    let nL = length (sixFlatDims sL)
     in RIxPair <$> buildAxisIxExpr ixMap sL (take nL ls) <*> buildAxisIxExpr ixMap sR (drop nL ls)
  _ -> Nothing
  where
    lookupAs :: SIx k -> Int -> Maybe (IxExpr k)
    lookupAs tgtSh l = case IM.lookup l ixMap of
      Just (SomeIxExprBox srcSh e) ->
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
  forall a.
  (TensorScalar a) =>
  SomeSemiring a ->
  Maybe (RawExpr a -> RawExpr a -> RawExpr a)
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
    tryMul :: forall b. (TensorScalar b) => Maybe (RawExpr b -> RawExpr b -> RawExpr b)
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

    tryAdd :: forall b. (TensorScalar b) => Maybe (RawExpr b -> RawExpr b -> RawExpr b)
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
  forall i a.
  (TensorScalar a) =>
  Int ->
  SomeSemiring a ->
  ContractSpec i a ->
  Maybe (RawNode i a)
tryLowerContractToFor minVar sr spec =
  case csOperands spec of
    [] -> Nothing
    ops
      | let outSh = csOutShape spec
            outLs = csOutLabels spec,
        length outLs == length (sixFlatDims outSh),
        length (nub outLs) == length outLs,
        all (\(ContractOperand opN rawLs) -> length rawLs == length (sixFlatDims (rawNodeShape opN))) ops ->
          let allClosed = all (\(ContractOperand opN _) -> nodeIsClosed opN) ops
              maxOpVar =
                if allClosed
                  then -1
                  else maximum (map (\(ContractOperand opN _) -> maxIxVarInNode opN) ops)
              outVar = max minVar (maxOpVar + 1)
              redVar = outVar + 1
              outMap = extractAxisIxMap outSh (RIxVar outVar outSh) outLs
              contracted = nub [v | ContractOperand _ rawLs <- ops, v <- rawLs, v `notElem` outLs]
              buildProd fullMap = do
                terms <-
                  mapM
                    ( \(ContractOperand opN rawLs) -> do
                        srcIx <- buildAxisIxExpr fullMap (rawNodeShape opN) rawLs
                        pure (mkIndex opN srcIx)
                    )
                    ops
                case terms of
                  [t] -> Just t
                  (t : ts) -> do
                    mulOp <- semiringToMulOp sr
                    Just (foldl' mulOp t ts)
                  [] -> Nothing
           in if null contracted
                then do
                  bodyE <- buildProd outMap
                  Just (mkFor outSh outVar bodyE)
                else do
                  mon <- semiringToAddMonoid sr
                  let labelShapes =
                        IM.unions
                          [ collectLabelShapes (rawNodeShape opN) rawLs
                            | ContractOperand opN rawLs <- ops
                          ]
                  cShapes <- mapM (`IM.lookup` labelShapes) contracted
                  SomeSIx cSh <- combineContractedSIx cShapes
                  let redMap = extractAxisIxMap cSh (RIxVar redVar cSh) contracted
                      fullMap = IM.union outMap redMap
                  bodyE <- buildProd fullMap
                  Just (mkFor outSh outVar (mkReduce mon cSh redVar bodyE))
    _ -> Nothing

-- | Unify surviving single-operand 'NContract' nodes with the 'NFor' \/
-- 'EReduce' pipeline (memoized by 'Digest' in @O(|V| + |E|)@).
--
-- Runs right after 'recognizeContractions' (so AD and chained-contraction
-- splicing still operate on 'NContract'), giving 1-operand contractions
-- ('contract', 'contractWith', 'contractScalar', 'trace') full horizontal
-- fusion, CPU SIMD reductions, CUDA @__shfl_down_sync@ warp-shuffle and
-- cooperative grid reductions, and zero-copy inlining for transposes\/diagonals.
lowerUnaryContracts :: forall i a. (TensorScalar a) => RawNode i a -> RawNode i a
lowerUnaryContracts root = evalState (goNode root) (Map.empty, Map.empty)
  where
    goNode :: forall j b. (TensorScalar b) => RawNode j b -> State RecState (RawNode j b)
    goNode node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig . fst)
      case mHit of
        Just (RecNodeBox sh' (n' :: RawNode j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- goNodeWork node
          modify' (\(nm, em) -> (Map.insert dig (RecNodeBox sh0 res) nm, em))
          pure res

    goNodeWork :: forall j b. (TensorScalar b) => RawNode j b -> State RecState (RawNode j b)
    goNodeWork = \case
      n@(NInput {}) -> pure n
      NFor _ sh v body -> mkFor sh v <$> goExpr body
      NReindex _ m inner -> mkReindex m <$> goNode inner
      NScatter _ cm si sj v dstIx valE -> mkScatter cm si sj v <$> goIx dstIx <*> goExpr valE
      NRunAccum _ cm sh (AccumProgram stms) -> mkRunAccum cm sh . AccumProgram <$> mapM goAcc stms
      NRunST _ sh (STProgram stms res) -> mkRunST sh . (`STProgram` res) <$> mapM goST stms
      NRunSTOut _ call idx -> (\stms' -> mkRunSTOut (mkSTMultiCall stms' (smcOuts call)) idx) <$> mapM goST (smcStmts call)
      NScan _ s initE xs cv xv step -> (\ie xn se -> mkScan s ie xn cv xv se) <$> goExpr initE <*> goNode xs <*> goExpr step
      NAssocScan _ m s xs -> mkAssocScan m s <$> goNode xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> goNode opN) (csOperands spec)
        let spec' = spec {csOperands = ops'}
            shouldLower =
              length ops' == 1
                || any (\(ContractOperand opN _) -> not (nodeIsClosed opN)) ops'
        pure $
          if shouldLower
            then case tryLowerContractToFor 0 sr spec' of
              Just unified -> unified
              Nothing -> mkContract sr spec'
            else mkContract sr spec'
      NKernelPrim _ call idx -> (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> goHNodes (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> goHNodes ctxs
          <*> pure st
          <*> pure diag
          <*> goNode initN
          <*> pure (lowerUnaryContracts stepBody)
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> goNode inner

    goHNodes :: HNodeArgs specs -> State RecState (HNodeArgs specs)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goNode n <*> goHNodes rest

    goHExprs :: HExprArgs ts -> State RecState (HExprArgs ts)
    goHExprs HANil = pure HANil
    goHExprs (HACons e rest) = HACons <$> goExpr e <*> goHExprs rest

    goIx :: IxExpr k -> State RecState (IxExpr k)
    goIx = \case
      RIxPair a b -> RIxPair <$> goIx a <*> goIx b
      RIxFst p -> RIxFst <$> goIx p
      RIxSnd p -> RIxSnd <$> goIx p
      RIxInL sb a -> RIxInL sb <$> goIx a
      RIxInR sa b -> RIxInR sa <$> goIx b
      RIxTag p a -> RIxTag p <$> goIx a
      RIxUntag a -> RIxUntag <$> goIx a
      RIxApplyIso iso a -> RIxApplyIso iso <$> goIx a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx a
      RIxFromOrd s e -> RIxFromOrd s <$> goExpr e
      other -> pure other

    goExpr :: forall b. (Typeable b) => RawExpr b -> State RecState (RawExpr b)
    goExpr expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . snd)
      case mHit of
        Just (RecExprBox (e' :: RawExpr b'))
          | Just Refl <- eqT @b @b' -> pure e'
        _ -> do
          res <- goExprWork expr
          modify' (\(nm, em) -> (nm, Map.insert dig (RecExprBox res) em))
          pure res

    goExprWork :: forall b. RawExpr b -> State RecState (RawExpr b)
    goExprWork = \case
      e@(ELit {}) -> pure e
      e@(EScalarVar {}) -> pure e
      EOrd _ ix -> mkOrd <$> goIx ix
      e@(EShapeSize {}) -> pure e
      EUnOp _ op x -> mkUnOp op <$> goExpr x
      EBinOp _ op x y -> mkBinOp op <$> goExpr x <*> goExpr y
      ECmp _ op x y -> mkCmp op <$> goExpr x <*> goExpr y
      ESelect _ c t f -> mkSelect <$> goExpr c <*> goExpr t <*> goExpr f
      EIf _ c t f -> mkIf <$> goExpr c <*> goExpr t <*> goExpr f
      ELet _ v rhs body -> mkLet v <$> goExpr rhs <*> goExpr body
      ECast _ x -> mkCast <$> goExpr x
      ERealPart _ x -> mkRealPart <$> goExpr x
      EImagPart _ x -> mkImagPart <$> goExpr x
      EMkComplex _ r i -> mkMkComplex <$> goExpr r <*> goExpr i
      EIndex _ node ix -> mkIndex <$> goNode node <*> goIx ix
      EReduce _ m s v body -> mkReduce m s v <$> goExpr body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> goExpr x
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIx ix
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar <$> (STProgram <$> mapM goST stms <*> goExpr r)
      EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> goIx ix <*> goExpr body

    goAcc :: (Typeable b) => AccumStmt k b -> State RecState (AccumStmt k b)
    goAcc = \case
      AccumWrite ix e -> AccumWrite <$> goIx ix <*> goExpr e
      AccumParFor s v body -> AccumParFor s v <$> mapM goAcc body
      AccumWhen c body -> AccumWhen <$> goExpr c <*> mapM goAcc body

    goSlice :: STMTabSlice b -> State RecState (STMTabSlice b)
    goSlice s =
      STMTabSlice (smsTabId s)
        <$> goExpr (smsRowOff s)
        <*> goExpr (smsColOff s)
        <*> goExpr (smsRows s)
        <*> goExpr (smsCols s)
        <*> goExpr (smsRowStride s)
        <*> pure (smsOp s)

    goST :: STStmt -> State RecState STStmt
    goST = \case
      STNewRef r e -> STNewRef r <$> goExpr e
      STWriteRef r e -> STWriteRef r <$> goExpr e
      STNewMTab t s n -> STNewMTab t s <$> goNode n
      STWriteMTab t s ix e -> STWriteMTab t s <$> goIx ix <*> goExpr e
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> goIx ix <*> goExpr e
      STFor s v body -> STFor s v <$> mapM goST body
      STWhile c body -> STWhile <$> goExpr c <*> mapM goST body
      STWhen c body -> STWhen <$> goExpr c <*> mapM goST body
      STParFor s v body -> STParFor s v <$> mapM goST body
      STReduce m s v body rid -> STReduce m s v <$> goExpr body <*> pure rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> goSlice sA <*> goSlice sB <*> goSlice sC <*> pure tri
