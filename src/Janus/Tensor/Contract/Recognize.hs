{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Automatic IR pass ('recognizeContractions') that lifts nested @For@ +
-- @Reduce@ + semiring product expressions into multi-tensor 'NContract'
-- hypergraphs.
module Janus.Tensor.Contract.Recognize
  ( -- * Automatic IR Contraction Recognition
    recognizeContractions,
  )
where

import Control.Monad.State.Strict (State, evalState, execState, gets, modify', runState)
import Data.Complex (Complex)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Typeable (Typeable, eqT, (:~:) (..))
import Data.Word (Word32, Word64)
import Janus.Tensor.Algebra
  ( BooleanSR,
    LogSR,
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
  )
import Janus.Tensor.Index
  ( DimSpec,
    IxIso (..),
    SIx (..),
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
                  ((outLabels, varLabelMap), vertMap) =
                    runState
                      ( do
                          oLs <- allocVarAxes outSh
                          let m0 = IM.singleton outVar (SomeSIxBox outSh, oLs)
                          mFinal <-
                            foldr
                              ( \(_, rSh, rVar) accM -> do
                                  acc <- accM
                                  rLs <- allocVarAxesBox rSh
                                  pure (IM.insert rVar (rSh, rLs) acc)
                              )
                              (pure m0)
                              redBinders
                          pure (oLs, mFinal)
                      )
                      (0 :: Int, Map.empty :: Map.Map Int DimSpec)
              (operands, postFactors) <- extractSemiringFactors sr redVarSet varLabelMap IM.empty innerExpr
              let opVertSet = IS.fromList (concatMap coLabels operands)
                  allOutBound = all (`IS.member` opVertSet) outLabels
              if length operands >= 2 && allOutBound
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
    EBinOp _ BAdd _ _ ->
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

-- | Check whether an expression references any index variable in @vars@ or
-- performs stateful/impure ST reads.
exprMentionsVarsOrST :: IS.IntSet -> RawExpr b -> Bool
exprMentionsVarsOrST vars = goE
  where
    goE :: RawExpr c -> Bool
    goE = \case
      ELit {} -> False
      EScalarVar {} -> False
      EOrd _ ix -> goIx ix
      EShapeSize {} -> False
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x || goE y
      ECmp _ _ x y -> goE x || goE y
      ESelect _ c t f -> goE c || goE t || goE f
      EIf _ c t f -> goE c || goE t || goE f
      ELet _ _ r b -> goE r || goE b
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r || goE i
      EIndex _ n ix -> not (nodeIsClosed n) || goIx ix
      EReduce _ _ _ v b -> exprMentionsVarsOrST (IS.delete v vars) b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadSTRef {} -> True
      EReadMTab {} -> True
      ERunSTScalar {} -> True
      EGuardedAffine _ _ ix dv b -> goIx ix || exprMentionsVarsOrST (IS.delete dv vars) b

    goH :: HExprArgs ts -> Bool
    goH HANil = False
    goH (HACons e rest) = goE e || goH rest

    goIx :: IxExpr k -> Bool
    goIx = \case
      RIxVar v _ -> IS.member v vars
      RIxConst {} -> False
      RIxPair a b -> goIx a || goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e

-- | Extract a flat list of indexed tensor operands (plus any peeled
-- reduction-invariant scalar multipliers) from a semiring product tree.
extractSemiringFactors ::
  forall a.
  (TensorScalar a) =>
  SomeSemiring a ->
  IS.IntSet ->
  IM.IntMap (SomeSIxBox, [Int]) ->
  IM.IntMap RecExprBox ->
  RawExpr a ->
  Maybe ([ContractOperand a], [(ScalarBinOp a, RawExpr a)])
extractSemiringFactors (SomeSemiring (_ :: Proxy srTy)) redVars varMap = go
  where
    isMulOp :: ScalarBinOp a -> Bool
    isMulOp op = case op of
      BMul -> maybe False (const True) (eqT @srTy @StandardSR)
      BAdd ->
        maybe False (const True) (eqT @srTy @LogSR)
          || maybe False (const True) (eqT @srTy @TropicalMaxSR)
          || maybe False (const True) (eqT @srTy @TropicalMinSR)
      BAnd -> maybe False (const True) (eqT @srTy @BooleanSR)
      _ -> False

    go :: IM.IntMap RecExprBox -> RawExpr a -> Maybe ([ContractOperand a], [(ScalarBinOp a, RawExpr a)])
    go scEnv (ELet _ v rhs body) =
      go (IM.insert v (RecExprBox rhs) scEnv) body
    go scEnv (EScalarVar _ v _) =
      case IM.lookup v scEnv of
        Just (RecExprBox (e :: RawExpr c))
          | Just Refl <- eqT @a @c -> go scEnv e
        _ -> Nothing
    go scEnv (EBinOp _ op l r)
      | isMulOp op =
          case (go scEnv l, go scEnv r) of
            (Just (ls, lPost), Just (rs, rPost)) -> Just (ls <> rs, lPost <> rPost)
            (Just (ls, lPost), Nothing)
              | not (exprMentionsVarsOrST redVars r) && IM.null scEnv ->
                  Just (ls, lPost <> [(op, r)])
            (Nothing, Just (rs, rPost))
              | not (exprMentionsVarsOrST redVars l) && IM.null scEnv ->
                  Just (rs, (op, l) : rPost)
            _ -> Nothing
    go _ (EIndex _ node ix)
      | nodeIsClosed node = do
          labels <- resolveIxLabels varMap ix
          pure ([ContractOperand node labels], [])
    go _ (EUnOp _ uOp (EIndex _ node ix))
      | nodeIsClosed node = do
          labels <- resolveIxLabels varMap ix
          let sh = rawNodeShape node
              vNode = mkFor sh 0 (mkUnOp uOp (mkIndex node (RIxVar 0 sh)))
          pure ([ContractOperand vNode labels], [])
    go _ _ = Nothing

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
