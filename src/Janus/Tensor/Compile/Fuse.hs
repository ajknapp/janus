{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Fusion and algebraic simplification pass for @Janus.Tensor@ IR graphs:
--
-- * Representable β-fusion: inlines single-use/cheap 'NFor' producers indexed
--   by 'EIndex' (@Index (For s v body) ix ~> substIxVar v ix body@).
-- * Structured optic fusion: collapses chained 'NReindex' nodes and eliminates
--   identity isomorphisms ('ixId') at zero runtime cost.
-- * Automatic contraction lifting (delegating to 'recognizeContractions').
module Janus.Tensor.Compile.Fuse
  ( FuseConfig (..),
    defaultFuseConfig,
    fuseNode,
    fuseMultiNodes,
    canonicalizeForILP,
    absorbIsoOperand,
    substIxVar,
    substIxVarInIx,
    substIxVarWithFresh,
    substIxVarInIxWithFresh,
  )
where

import Control.Monad.State.Strict (State, evalState, execState, gets, modify', runState, state)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.CSE (CSEAnyNode (..), cseMultiRawNodes, cseRawNode, maxVarInIx, maxVarInRawExpr)
import Janus.Tensor.Contract.Recognize (lowerUnaryContracts, recognizeContractions)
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
    ScalarUnOp (..),
    SomeRawNode (..),
    ixExprDigest,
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
    mkImagPart,
    mkIndex,
    mkIterate,
    mkKernelCall,
    mkKernelPrimOut,
    mkIf,
    mkLet,
    mkLit,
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
    mkScalarVar,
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
    IxMorph (..),
    IxPrism (..),
    SIx (..),
    eqSIx,
    isoSrc,
    ixCompIso,
    ixCompPrism,
    sixFlatDims,
  )

data FuseConfig = FuseConfig
  { fcRecognizeContractions :: !Bool,
    fcFuseForIndex :: !Bool,
    fcFuseReindex :: !Bool
  }
  deriving (Eq, Show)

defaultFuseConfig :: FuseConfig
defaultFuseConfig =
  FuseConfig
    { fcRecognizeContractions = True,
      fcFuseForIndex = True,
      fcFuseReindex = True
    }

data FusedNodeBox where
  FusedNodeBox :: (TensorScalar b) => !(SIx j) -> !(RawNode j b) -> FusedNodeBox

-- | Count how many times each 'RawNode' (by Merkle 'Digest') is referenced as
-- a child across the DAG (visiting each unique node's children exactly once,
-- so total work is strictly @O(|V| + |E|)@). Used to prevent exponential
-- duplication when β-inlining multi-use producers (e.g. CG iterations,
-- Kogge-Stone stages, and shared reverse-mode AD activations).
countNodeUses :: (TensorScalar a) => RawNode i a -> Map.Map Digest Int
countNodeUses root = countMultiNodeUses [SomeRawNode root]

countMultiNodeUses :: [SomeRawNode] -> Map.Map Digest Int
countMultiNodeUses roots =
  snd (execState (mapM_ (\(SomeRawNode r) -> visitChild r) roots) (Set.empty, Map.empty))
  where
    visitChild :: forall j b. RawNode j b -> State (Set.Set Digest, Map.Map Digest Int) ()
    visitChild node = do
      let dig = rawNodeDigest node
      modify' (\(seen, cnts) -> (seen, Map.insertWith (+) dig 1 cnts))
      already <- gets (Set.member dig . fst)
      if already
        then pure ()
        else do
          modify' (\(seen, cnts) -> (Set.insert dig seen, cnts))
          case node of
            NInput {} -> pure ()
            NFor _ _ _ body -> goE body
            NReindex _ _ inner -> visitChild inner
            NScatter _ _ _ _ _ ix e -> goIx ix >> goE e
            NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
            NRunST _ _ (STProgram stms _) -> mapM_ goST stms
            NRunSTOut _ call _ -> mapM_ goST (smcStmts call)
            NScan _ _ initE xs _ _ stepE -> goE initE >> visitChild xs >> goE stepE
            NAssocScan _ _ _ xs -> visitChild xs
            NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> visitChild opN) (csOperands spec)
            NKernelPrim _ call _ -> goHNodes (kcArgs call)
            NIterate _ _ ctxs _ _ initN _ -> goHNodes ctxs >> visitChild initN
            NAnnotate _ _ inner -> visitChild inner

    goHNodes :: HNodeArgs specs -> State (Set.Set Digest, Map.Map Digest Int) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = visitChild n >> goHNodes rest

    goHExprs :: HExprArgs ts -> State (Set.Set Digest, Map.Map Digest Int) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goE e >> goHExprs rest

    goIx :: IxExpr k -> State (Set.Set Digest, Map.Map Digest Int) ()
    goIx = \case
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
      _ -> pure ()

    goE :: RawExpr b -> State (Set.Set Digest, Map.Map Digest Int) ()
    goE = \case
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x >> goE y
      ECmp _ _ x y -> goE x >> goE y
      ESelect _ c t f -> goE c >> goE t >> goE f
      EIf _ c t f -> goE c >> goE t >> goE f
      ELet _ _ rhs body -> goE rhs >> goE body
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r >> goE i
      EIndex _ n ix -> visitChild n >> goIx ix
      EReduce _ _ _ _ body -> goE body
      EScalarPrim _ _ args -> goHExprs args
      EAnnotate _ _ x -> goE x
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram stms r) -> mapM_ goST stms >> goE r
      EGuardedAffine _ _ ix _ body -> goIx ix >> goE body
      _ -> pure ()

    goAcc :: AccumStmt k b -> State (Set.Set Digest, Map.Map Digest Int) ()
    goAcc (AccumWrite ix e) = goIx ix >> goE e
    goAcc (AccumParFor _ _ b) = mapM_ goAcc b
    goAcc (AccumWhen c b) = goE c >> mapM_ goAcc b

    goSlice :: STMTabSlice b -> State (Set.Set Digest, Map.Map Digest Int) ()
    goSlice s =
      goE (smsRowOff s) >> goE (smsColOff s) >> goE (smsRows s) >> goE (smsCols s) >> goE (smsRowStride s)

    goST :: STStmt -> State (Set.Set Digest, Map.Map Digest Int) ()
    goST (STNewRef _ e) = goE e
    goST (STWriteRef _ e) = goE e
    goST (STNewMTab _ _ n) = visitChild n
    goST (STWriteMTab _ _ ix e) = goIx ix >> goE e
    goST (STFor _ _ b) = mapM_ goST b
    goST (STWhile c b) = goE c >> mapM_ goST b
    goST (STWhen c b) = goE c >> mapM_ goST b
    goST (STParFor _ _ b) = mapM_ goST b
    goST (STReduce _ _ _ b _) = goE b
    goST (STContractUpdate _ _ sA sB sC _) = goSlice sA >> goSlice sB >> goSlice sC

type FuseState = (Map.Map Digest FusedNodeBox, Map.Map Digest [STStmt], Map.Map Digest Bool)

-- | Recursively β-inline an open (non-closed) 'NFor' / 'NReindex' / 'NAnnotate'
-- node when indexed, so no node referencing an outer enclosing loop variable
-- can ever escape as a top-level scheduled stage.
inlineOpenIndex :: (TensorScalar b) => RawNode j b -> IxExpr j -> RawExpr b
inlineOpenIndex node ix = case node of
  NFor _ _ v body -> substIxVar v ix body
  NReindex _ (MorphIso iso) inner -> inlineOpenIndex inner (RIxApplyIso iso ix)
  NReindex _ (MorphPrism pr) inner -> inlineOpenIndex inner (RIxApplyPrism pr ix)
  NAnnotate _ _ inner -> inlineOpenIndex inner ix
  _ -> mkIndex node ix

-- | Jointly fuse a multi-output 'RawNode' DAG sharing CSE, contraction
-- recognition, use-counts, and β-fusion across all output roots.
fuseMultiNodes :: FuseConfig -> [SomeRawNode] -> [SomeRawNode]
fuseMultiNodes _ [] = []
fuseMultiNodes cfg roots0 =
  let rootsCSE = [SomeRawNode n | CSEAnyNode n <- cseMultiRawNodes [CSEAnyNode n | SomeRawNode n <- roots0]]
      roots1 =
        [ SomeRawNode (lowerUnaryContracts (if fcRecognizeContractions cfg then recognizeContractions n else n))
          | SomeRawNode n <- rootsCSE
        ]
      useCounts = countMultiNodeUses roots1
      fused = evalState (mapM (\(SomeRawNode n) -> SomeRawNode <$> fuseWithCounts cfg useCounts n) roots1) (Map.empty, Map.empty, Map.empty)
   in [SomeRawNode n | CSEAnyNode n <- cseMultiRawNodes [CSEAnyNode n | SomeRawNode n <- fused]]

-- | Run contraction recognition, optic composition fusion, and β-reduction
-- producer-consumer fusion on a 'RawNode' DAG (memoized by Merkle 'Digest' so
-- shared DAGs such as Kogge-Stone networks and AD graphs fuse in linear time).
fuseNode :: (TensorScalar a) => FuseConfig -> RawNode i a -> RawNode i a
fuseNode cfg n0 =
  let n0CSE = cseRawNode n0
      n1 = lowerUnaryContracts (if fcRecognizeContractions cfg then recognizeContractions n0CSE else n0CSE)
      useCounts = countNodeUses n1
   in cseRawNode (evalState (fuseWithCounts cfg useCounts n1) (Map.empty, Map.empty, Map.empty))

fuseWithCounts ::
  forall i a.
  (TensorScalar a) =>
  FuseConfig ->
  Map.Map Digest Int ->
  RawNode i a ->
  State FuseState (RawNode i a)
fuseWithCounts cfg useCounts = goNode
  where
    isSingleUse :: RawNode j b -> Bool
    isSingleUse n = Map.findWithDefault 2 (rawNodeDigest n) useCounts <= 1

    isLiteralBody :: RawExpr b -> Bool
    isLiteralBody (ELit {}) = True
    isLiteralBody _ = False

    -- | True iff @expr@ is a pure zero-compute index view (@EIndex base ixB@
    -- over a closed base node using only small pure index arithmetic), so
    -- inlining it at every consumer eliminates materialized slice/view copy
    -- stages and their synchronization barriers without duplicating work.
    isPureIndexViewM :: RawExpr b -> State FuseState Bool
    isPureIndexViewM = \case
      EAnnotate _ _ inner -> isPureIndexViewM inner
      EIndex _ base ixB -> do
        closedBase <- isClosedCached base
        pure $ case pureIxCost 16 ixB of
          Just _ -> closedBase
          Nothing -> False
      _ -> pure False

    pureIxCost :: Int -> IxExpr k -> Maybe Int
    pureIxCost budget _ | budget < 0 = Nothing
    pureIxCost budget ix0 = case ix0 of
      RIxVar {} -> Just 1
      RIxConst {} -> Just 1
      RIxPair a b -> do
        ca <- pureIxCost (budget - 1) a
        cb <- pureIxCost (budget - 1 - ca) b
        pure (1 + ca + cb)
      RIxFst p -> (+ 1) <$> pureIxCost (budget - 1) p
      RIxSnd p -> (+ 1) <$> pureIxCost (budget - 1) p
      RIxInL _ a -> (+ 1) <$> pureIxCost (budget - 1) a
      RIxInR _ b -> (+ 1) <$> pureIxCost (budget - 1) b
      RIxTag _ a -> (+ 1) <$> pureIxCost (budget - 1) a
      RIxUntag a -> (+ 1) <$> pureIxCost (budget - 1) a
      RIxApplyIso _ a -> (+ 1) <$> pureIxCost (budget - 1) a
      RIxApplyPrism _ a -> (+ 1) <$> pureIxCost (budget - 1) a
      RIxFromOrd _ e -> (+ 1) <$> pureScalarIxCost (budget - 1) e

    pureScalarIxCost :: Int -> RawExpr b -> Maybe Int
    pureScalarIxCost budget _ | budget < 0 = Nothing
    pureScalarIxCost budget e0 = case e0 of
      ELit {} -> Just 1
      EScalarVar {} -> Just 1
      EShapeSize {} -> Just 1
      EOrd _ ix -> (+ 1) <$> pureIxCost (budget - 1) ix
      EUnOp _ _ x -> (+ 1) <$> pureScalarIxCost (budget - 1) x
      EBinOp _ _ x y -> do
        cx <- pureScalarIxCost (budget - 1) x
        cy <- pureScalarIxCost (budget - 1 - cx) y
        pure (1 + cx + cy)
      ECmp _ _ x y -> do
        cx <- pureScalarIxCost (budget - 1) x
        cy <- pureScalarIxCost (budget - 1 - cx) y
        pure (1 + cx + cy)
      ESelect _ c t f -> do
        cc <- pureScalarIxCost (budget - 1) c
        ct <- pureScalarIxCost (budget - 1 - cc) t
        cf <- pureScalarIxCost (budget - 1 - cc - ct) f
        pure (1 + cc + ct + cf)
      ECast _ x -> (+ 1) <$> pureScalarIxCost (budget - 1) x
      EAnnotate _ _ x -> pureScalarIxCost budget x
      _ -> Nothing

    isClosedCached :: RawNode j b -> State FuseState Bool
    isClosedCached n = do
      let dig = rawNodeDigest n
      mHit <- gets (\(_, _, cm) -> Map.lookup dig cm)
      case mHit of
        Just c -> pure c
        Nothing -> do
          let c = nodeIsClosed n
          modify' (\(nm, sm, cm) -> (nm, sm, Map.insert dig c cm))
          pure c

    goNode :: forall j b. (TensorScalar b) => RawNode j b -> State FuseState (RawNode j b)
    goNode node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mCached <- gets (\(nm, _, _) -> Map.lookup dig nm)
      case mCached of
        Just (FusedNodeBox sh' (n' :: RawNode j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- computeNode node
          modify' (\(nm, sm, cm) -> (Map.insert dig (FusedNodeBox sh0 res) nm, sm, cm))
          pure res

    computeNode :: forall j b. (TensorScalar b) => RawNode j b -> State FuseState (RawNode j b)
    computeNode = \case
      n@(NInput {}) -> pure n
      NFor _ s v body ->
        mkFor s v <$> goExpr body
      NReindex _ m inner -> do
        inner' <- goNode inner
        pure $
          if fcFuseReindex cfg
            then simplifyReindex m inner'
            else mkReindex m inner'
      NScatter _ cm si sj v dstIx valE ->
        mkScatter cm si sj v <$> goIx dstIx <*> goExpr valE
      NRunAccum _ cm s (AccumProgram stms) ->
        mkRunAccum cm s . AccumProgram <$> mapM goAccumStmt stms
      NRunST _ s (STProgram stms res) ->
        mkRunST s . (`STProgram` res) <$> mapM goSTStmt stms
      NRunSTOut _ call idx -> do
        let callDig = smcDigest call
        mStms <- gets (\(_, sm, _) -> Map.lookup callDig sm)
        stms' <- case mStms of
          Just cached -> pure cached
          Nothing -> do
            res <- mapM goSTStmt (smcStmts call)
            modify' (\(nm, sm, cm) -> (nm, Map.insert callDig res sm, cm))
            pure res
        pure (mkRunSTOut (mkSTMultiCall stms' (smcOuts call)) idx)
      NScan _ s initE xs cv xv stepE ->
        (\ie xn se -> mkScan s ie xn cv xv se) <$> goExpr initE <*> goNode xs <*> goExpr stepE
      NAssocScan _ m s xs ->
        mkAssocScan m s <$> goNode xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (\n' -> let op = ContractOperand n' ls in if fcFuseReindex cfg then absorbIsoOperand op else op) <$> goNode opN) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ call idx ->
        (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> goHNodes (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps <$> goHNodes ctxs <*> pure st <*> pure diag <*> goNode initN <*> pure (fuseNode cfg stepBody)
      NAnnotate _ attrs inner ->
        mkAnnotateNode attrs <$> goNode inner

    goHNodes :: HNodeArgs specs -> State FuseState (HNodeArgs specs)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goNode n <*> goHNodes rest

    goHExprs :: HExprArgs ts -> State FuseState (HExprArgs ts)
    goHExprs HANil = pure HANil
    goHExprs (HACons e rest) = HACons <$> goExpr e <*> goHExprs rest

    goIx :: IxExpr k -> State FuseState (IxExpr k)
    goIx = \case
      RIxPair a b -> do
        a' <- goIx a
        b' <- goIx b
        pure $ case (a', b') of
          (RIxFst p1, RIxSnd p2)
            | ixExprDigest p1 == ixExprDigest p2,
              Just Refl <- eqSIx (ixExprShape p1) (SIxProd (ixExprShape a') (ixExprShape b')) ->
                p1
          _ -> RIxPair a' b'
      RIxFst (RIxPair a _) -> goIx a
      RIxFst p -> do
        p' <- goIx p
        pure $ case p' of
          RIxPair a _ -> a
          _ -> RIxFst p'
      RIxSnd (RIxPair _ b) -> goIx b
      RIxSnd p -> do
        p' <- goIx p
        pure $ case p' of
          RIxPair _ b -> b
          _ -> RIxSnd p'
      RIxInL sb a -> RIxInL sb <$> goIx a
      RIxInR sa b -> RIxInR sa <$> goIx b
      RIxTag p a -> RIxTag p <$> goIx a
      RIxUntag (RIxTag _ a) -> goIx a
      RIxUntag a -> do
        a' <- goIx a
        pure $ case a' of
          RIxTag _ inner -> inner
          _ -> RIxUntag a'
      RIxApplyIso (IsoRefl _) a -> goIx a
      RIxApplyIso iso a -> RIxApplyIso iso <$> goIx a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx a
      RIxFromOrd s e -> do
        e' <- goExpr e
        pure $ case e' of
          EOrd _ ix
            | Just Refl <- eqSIx s (ixExprShape ix) -> ix
          _ -> RIxFromOrd s e'
      other -> pure other

    goExpr :: forall b. RawExpr b -> State FuseState (RawExpr b)
    goExpr = \case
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
      EIndex _ node ix -> do
        node' <- goNode node
        ix' <- goIx ix
        case node' of
          -- β-fusion: inline single-use small cheap pointwise NFor, literal
          -- constant NFor, or pure zero-compute index views (even multi-use)
          -- directly into consumer, AND always β-inline open (non-closed) NFor
          -- nodes referencing an enclosing loop variable!
          NFor _ _ v body -> do
            pureView <- isPureIndexViewM body
            if fcFuseForIndex cfg && ((isSingleUse node && isCheapPointwise body) || isLiteralBody body || pureView)
              then pure (substIxVar v ix' body)
              else do
                closed <- isClosedCached node'
                pure (if closed then mkIndex node' ix' else substIxVar v ix' body)
          -- Iso / Prism reindex fusion: indexing a reindex-by-iso or prism
          -- directly applies the optic to ix!
          NReindex _ (MorphIso iso) inner -> do
            closed <- isClosedCached node'
            if not closed
              then pure (inlineOpenIndex inner (RIxApplyIso iso ix'))
              else
                pure $
                  if fcFuseReindex cfg
                    then mkIndex inner (RIxApplyIso iso ix')
                    else mkIndex node' ix'
          NReindex _ (MorphPrism pr) inner -> do
            closed <- isClosedCached node'
            if not closed
              then pure (inlineOpenIndex inner (RIxApplyPrism pr ix'))
              else
                pure $
                  if fcFuseReindex cfg
                    then mkIndex inner (RIxApplyPrism pr ix')
                    else mkIndex node' ix'
          NAnnotate _ _ inner -> do
            closed <- isClosedCached node'
            pure (if closed then mkIndex node' ix' else inlineOpenIndex inner ix')
          _ -> pure (mkIndex node' ix')
      EReduce _ m s v body -> mkReduce m s v <$> goExpr body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs args
      EAnnotate _ attrs e -> mkAnnotateExpr attrs <$> goExpr e
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIx ix
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar <$> (STProgram <$> mapM goSTStmt stms <*> goExpr r)
      EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> goIx ix <*> goExpr body

    goAccumStmt :: AccumStmt k b -> State FuseState (AccumStmt k b)
    goAccumStmt = \case
      AccumWrite ix e -> AccumWrite <$> goIx ix <*> goExpr e
      AccumParFor s v body -> AccumParFor s v <$> mapM goAccumStmt body
      AccumWhen c body -> AccumWhen <$> goExpr c <*> mapM goAccumStmt body

    goSlice :: STMTabSlice b -> State FuseState (STMTabSlice b)
    goSlice s =
      STMTabSlice (smsTabId s)
        <$> goExpr (smsRowOff s)
        <*> goExpr (smsColOff s)
        <*> goExpr (smsRows s)
        <*> goExpr (smsCols s)
        <*> goExpr (smsRowStride s)
        <*> pure (smsOp s)

    goSTStmt :: STStmt -> State FuseState STStmt
    goSTStmt = \case
      STNewRef r e -> STNewRef r <$> goExpr e
      STWriteRef r e -> STWriteRef r <$> goExpr e
      STNewMTab t s n -> STNewMTab t s <$> goNode n
      STWriteMTab t s ix e -> STWriteMTab t s <$> goIx ix <*> goExpr e
      STFor s v body -> STFor s v <$> mapM goSTStmt body
      STWhile c body -> STWhile <$> goExpr c <*> mapM goSTStmt body
      STWhen c body -> STWhen <$> goExpr c <*> mapM goSTStmt body
      STParFor s v body -> STParFor s v <$> mapM goSTStmt body
      STReduce m s v body rid -> STReduce m s v <$> goExpr body <*> pure rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> goSlice sA <*> goSlice sB <*> goSlice sC <*> pure tri

-- | Collapse chained 'NReindex' morphisms and drop identity isomorphisms.
simplifyReindex :: (TensorScalar a) => IxMorph i j -> RawNode j a -> RawNode i a
simplifyReindex (MorphIso (IsoRefl _)) inner = inner
simplifyReindex (MorphPrism (PrismIso (IsoRefl _))) inner = inner
simplifyReindex (MorphIso iso1) (NReindex _ (MorphIso iso2) inner) =
  case ixCompIso iso2 iso1 of
    IsoRefl _ -> inner
    comp -> mkReindex (MorphIso comp) inner
simplifyReindex (MorphPrism p1) (NReindex _ (MorphPrism p2) inner) =
  mkReindex (MorphPrism (ixCompPrism p2 p1)) inner
simplifyReindex m inner = mkReindex m inner

-- | Pure, non-inlining pre-ILP IR canonicalization pass (memoized in @O(|V|+|E|)@):
-- collapses chained 'NReindex' optics (e.g., @IsoSwap . IsoSwap = id@),
-- simplifies index projections ('RIxFst'/'RIxSnd'/'RIxUntag'/'IsoSwap' on pairs),
-- folds pure constant-literal tables, and applies exact algebraic/boolean
-- identities without preempting Phase-1 HiGHS fusion decisions.
data CanonExprBox where
  CanonExprBox :: (Typeable b) => !(RawExpr b) -> CanonExprBox

type CanonState = (Map.Map Digest FusedNodeBox, Map.Map Digest CanonExprBox, Map.Map Digest [STStmt], Map.Map Digest Bool)

canonicalizeForILP :: (TensorScalar a) => RawNode i a -> RawNode i a
canonicalizeForILP root = evalState (goNode root) (Map.empty, Map.empty, Map.empty, Map.empty)
  where
    isClosedCached :: RawNode j b -> State CanonState Bool
    isClosedCached n = do
      let dig = rawNodeDigest n
      mHit <- gets (\(_, _, _, cm) -> Map.lookup dig cm)
      case mHit of
        Just c -> pure c
        Nothing -> do
          let c = nodeIsClosed n
          modify' (\(nm, em, sm, cm) -> (nm, em, sm, Map.insert dig c cm))
          pure c

    goNode :: forall j b. (TensorScalar b) => RawNode j b -> State CanonState (RawNode j b)
    goNode node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (\(nm, _, _, _) -> Map.lookup dig nm)
      case mHit of
        Just (FusedNodeBox sh' (n' :: RawNode j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- canonNode node
          modify' (\(nm, em, sm, cm) -> (Map.insert dig (FusedNodeBox sh0 res) nm, em, sm, cm))
          pure res

    canonNode :: forall j b. (TensorScalar b) => RawNode j b -> State CanonState (RawNode j b)
    canonNode = \case
      n@(NInput {}) -> pure n
      NFor _ s v body -> mkFor s v <$> goExpr body
      NReindex _ m inner -> simplifyReindex m <$> goNode inner
      NScatter _ cm si sj v dstIx valE -> mkScatter cm si sj v <$> goIx dstIx <*> goExpr valE
      NRunAccum _ cm s (AccumProgram stms) -> mkRunAccum cm s . AccumProgram <$> mapM goAcc stms
      NRunST _ s (STProgram stms res) -> mkRunST s . (`STProgram` res) <$> goSTList stms
      NRunSTOut _ call idx -> do
        let callDig = smcDigest call
        mStms <- gets (\(_, _, sm, _) -> Map.lookup callDig sm)
        stms' <- case mStms of
          Just cached -> pure cached
          Nothing -> do
            res <- goSTList (smcStmts call)
            modify' (\(nm, em, sm, cm) -> (nm, em, Map.insert callDig res sm, cm))
            pure res
        pure (mkRunSTOut (mkSTMultiCall stms' (smcOuts call)) idx)
      NScan _ s initE xs cv xv stepE -> (\ie xn se -> mkScan s ie xn cv xv se) <$> goExpr initE <*> goNode xs <*> goExpr stepE
      NAssocScan _ m s xs -> mkAssocScan m s <$> goNode xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> absorbIsoOperand . (`ContractOperand` ls) <$> goNode opN) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ call idx -> (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> goHNodes (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps <$> goHNodes ctxs <*> pure st <*> pure diag <*> goNode initN <*> pure (canonicalizeForILP stepBody)
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> goNode inner

    goHNodes :: HNodeArgs specs -> State CanonState (HNodeArgs specs)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goNode n <*> goHNodes rest

    goHExprs :: HExprArgs ts -> State CanonState (HExprArgs ts)
    goHExprs HANil = pure HANil
    goHExprs (HACons e rest) = HACons <$> goExpr e <*> goHExprs rest

    goIx :: IxExpr k -> State CanonState (IxExpr k)
    goIx = \case
      RIxPair a b -> do
        a' <- goIx a
        b' <- goIx b
        pure $ case (a', b') of
          (RIxFst p1, RIxSnd p2)
            | ixExprDigest p1 == ixExprDigest p2,
              Just Refl <- eqSIx (ixExprShape p1) (SIxProd (ixExprShape a') (ixExprShape b')) ->
                p1
          _ -> RIxPair a' b'
      RIxFst p -> do
        p' <- goIx p
        pure $ case p' of
          RIxPair a _ -> a
          _ -> RIxFst p'
      RIxSnd p -> do
        p' <- goIx p
        pure $ case p' of
          RIxPair _ b -> b
          _ -> RIxSnd p'
      RIxInL sb a -> RIxInL sb <$> goIx a
      RIxInR sa b -> RIxInR sa <$> goIx b
      RIxTag p a -> RIxTag p <$> goIx a
      RIxUntag a -> do
        a' <- goIx a
        pure $ case a' of
          RIxTag _ inner -> inner
          _ -> RIxUntag a'
      RIxApplyIso iso a -> do
        a' <- goIx a
        pure (simplifyApplyIso iso a')
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx a
      RIxFromOrd s e -> do
        e' <- goExpr e
        pure $ case e' of
          EOrd _ ix
            | Just Refl <- eqSIx s (ixExprShape ix) -> ix
          _ -> RIxFromOrd s e'
      other -> pure other

    simplifyApplyIso :: IxIso p q -> IxExpr p -> IxExpr q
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

    goExpr :: forall b. (Typeable b) => RawExpr b -> State CanonState (RawExpr b)
    goExpr expr = do
      let dig = rawExprDigest expr
      mHit <- gets (\(_, em, _, _) -> Map.lookup dig em)
      case mHit of
        Just (CanonExprBox (e' :: RawExpr b'))
          | Just Refl <- eqT @b @b' -> pure e'
        _ -> do
          res <- goExprWork expr
          modify' (\(nm, em, sm, cm) -> (nm, Map.insert dig (CanonExprBox res) em, sm, cm))
          pure res

    isZeroVal :: forall b. (TensorScalar b) => b -> Bool
    isZeroVal v = v == runIdentity (scalarZeroE (Proxy @b))

    isOneVal :: forall b. (TensorScalar b) => b -> Bool
    isOneVal v = v == runIdentity (scalarOneE (Proxy @b))

    exprKnownFinite :: RawExpr c -> Bool
    exprKnownFinite = \case
      ELit {} -> True
      EOrd {} -> True
      EShapeSize {} -> True
      EUnOp _ UNeg x -> exprKnownFinite x
      EUnOp _ UAbs x -> exprKnownFinite x
      EBinOp _ BAdd x y -> exprKnownFinite x && exprKnownFinite y
      EBinOp _ BSub x y -> exprKnownFinite x && exprKnownFinite y
      EBinOp _ BMul x y -> exprKnownFinite x && exprKnownFinite y
      ESelect _ _ t f -> exprKnownFinite t && exprKnownFinite f
      EIf _ _ t f -> exprKnownFinite t && exprKnownFinite f
      ELet _ _ rhs body -> exprKnownFinite rhs && exprKnownFinite body
      EAnnotate _ _ x -> exprKnownFinite x
      EIndex _ (NFor _ _ _ body) _ -> exprKnownFinite body
      _ -> False

    goExprWork :: forall b. RawExpr b -> State CanonState (RawExpr b)
    goExprWork = \case
      e@(ELit {}) -> pure e
      e@(EScalarVar {}) -> pure e
      EOrd _ ix -> mkOrd <$> goIx ix
      e@(EShapeSize {}) -> pure e
      EUnOp _ op x -> do
        x' <- goExpr x
        pure $ case (op, x') of
          (UNeg, EUnOp _ UNeg inner) -> inner
          (UNot, EUnOp _ UNot inner) -> inner
          (UConj, EUnOp _ UConj inner) -> inner
          (UNeg, ELit _ c) -> mkLit (negate c)
          (UNot, ELit _ c) -> mkLit (not c)
          _ -> mkUnOp op x'
      EBinOp _ op x y -> do
        x' <- goExpr x
        y' <- goExpr y
        let mkZeroFor :: forall c. (TensorScalar c) => Maybe (RawExpr c)
            mkZeroFor = case eqT @c @Double of
              Just Refl -> Just (mkLit (0.0 :: Double))
              Nothing -> case eqT @c @Float of
                Just Refl -> Just (mkLit (0.0 :: Float))
                Nothing -> case eqT @c @Int64 of
                  Just Refl -> Just (mkLit (0 :: Int64))
                  Nothing -> case eqT @c @Int32 of
                    Just Refl -> Just (mkLit (0 :: Int32))
                    Nothing -> Nothing
            combineScaled :: forall c. (Num c, TensorScalar c) => RawExpr c -> RawExpr c -> Maybe (RawExpr c)
            combineScaled l r = case (l, r) of
              (EBinOp _ BMul (ELit _ c1) e1, EBinOp _ BMul (ELit _ c2) e2) -> finishScale c1 e1 c2 e2
              (EBinOp _ BMul (ELit _ c1) e1, EBinOp _ BMul e2 (ELit _ c2)) -> finishScale c1 e1 c2 e2
              (EBinOp _ BMul e1 (ELit _ c1), EBinOp _ BMul (ELit _ c2) e2) -> finishScale c1 e1 c2 e2
              (EBinOp _ BMul e1 (ELit _ c1), EBinOp _ BMul e2 (ELit _ c2)) -> finishScale c1 e1 c2 e2
              _ -> Nothing
            finishScale :: forall c. (Num c, Show c, TensorScalar c) => c -> RawExpr c -> c -> RawExpr c -> Maybe (RawExpr c)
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
        pure $ case (op, x', y') of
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
          (BDiv, l, ELit _ b) | isOneVal b -> l
          (BAnd, ELit _ True, r) -> r
          (BAnd, l, ELit _ True) -> l
          (BAnd, ELit _ False, _) -> mkLit False
          (BAnd, _, ELit _ False) -> mkLit False
          (BOr, ELit _ False, r) -> r
          (BOr, l, ELit _ False) -> l
          (BOr, ELit _ True, _) -> mkLit True
          (BOr, _, ELit _ True) -> mkLit True
          _ -> mkBinOp op x' y'
      ECmp _ op x y -> mkCmp op <$> goExpr x <*> goExpr y
      ESelect _ c t f -> do
        c' <- goExpr c
        t' <- goExpr t
        f' <- goExpr f
        let (tS, fS) =
              case c' of
                ELit {} -> (t', f')
                _ ->
                  let (kt, kf) = assumeCond True c' (Set.empty, Set.empty)
                      (ktF, kfF) = assumeCond False c' (Set.empty, Set.empty)
                   in (simplifyWithKnownCond kt kf t', simplifyWithKnownCond ktF kfF f')
        pure $ case c' of
          ELit _ b -> if b then tS else fS
          _ -> case (eqT @b @Bool, tS, fS) of
            (Just Refl, ELit _ True, ELit _ False) -> c'
            (Just Refl, ELit _ False, ELit _ True) -> mkUnOp UNot c'
            _ -> if rawExprDigest tS == rawExprDigest fS then tS else mkSelect c' tS fS
      EIf _ c t f -> do
        c' <- goExpr c
        t' <- goExpr t
        f' <- goExpr f
        let (tS, fS) =
              case c' of
                ELit {} -> (t', f')
                _ ->
                  let (kt, kf) = assumeCond True c' (Set.empty, Set.empty)
                      (ktF, kfF) = assumeCond False c' (Set.empty, Set.empty)
                   in (simplifyWithKnownCond kt kf t', simplifyWithKnownCond ktF kfF f')
        pure $ case c' of
          ELit _ b -> if b then tS else fS
          _ -> if rawExprDigest tS == rawExprDigest fS then tS else mkIf c' tS fS
      ELet _ v rhs body -> do
        rhs' <- goExpr rhs
        body' <- goExpr body
        pure $
          if not (exprUsesScalarVar v body') && exprIsPureForDCE rhs'
            then body'
            else mkLet v rhs' body'
      ECast _ x -> mkCast <$> goExpr x
      ERealPart _ x -> do
        x' <- goExpr x
        pure $ case x' of
          EMkComplex _ r _ -> r
          _ -> mkRealPart x'
      EImagPart _ x -> do
        x' <- goExpr x
        pure $ case x' of
          EMkComplex _ _ i -> i
          _ -> mkImagPart x'
      EMkComplex _ r i -> do
        r' <- goExpr r
        i' <- goExpr i
        pure $ case (r', i') of
          (ERealPart _ z1, EImagPart _ z2) | rawExprDigest z1 == rawExprDigest z2 -> z1
          _ -> mkMkComplex r' i'
      EIndex _ node ix -> do
        node' <- goNode node
        ix' <- goIx ix
        case node' of
          -- Zero-cost folding of pure literal constant tables (no work duplication)
          NFor _ _ _ e@(ELit {}) -> pure e
          -- Always β-inline open (non-closed) NFor / NReindex / NAnnotate nodes
          -- referencing an enclosing loop variable so they never escape to top-level staging.
          NFor _ _ v body -> do
            closed <- isClosedCached node'
            pure (if closed then mkIndex node' ix' else substIxVar v ix' body)
          NReindex _ (MorphIso iso) inner -> do
            closed <- isClosedCached node'
            if not closed
              then pure (inlineOpenIndex inner (simplifyApplyIso iso ix'))
              else pure $ case iso of
                IsoRefl _ -> mkIndex inner ix'
                _ -> mkIndex node' ix'
          NAnnotate _ _ inner -> do
            closed <- isClosedCached node'
            pure (if closed then mkIndex node' ix' else inlineOpenIndex inner ix')
          _ -> pure (mkIndex node' ix')
      EReduce _ m s v body -> do
        body' <- goExpr body
        pure $ case body' of
          ELit _ c
            | msFastKind m == MonoidFastAdd, isZeroVal c -> mkLit c
            | msFastKind m == MonoidFastMul, isOneVal c -> mkLit c
          _ -> mkReduce m s v body'
      EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs args
      EAnnotate _ attrs e -> mkAnnotateExpr attrs <$> goExpr e
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIx ix
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar <$> (STProgram <$> goSTList stms <*> goExpr r)
      EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> goIx ix <*> goExpr body

    goAcc :: (Typeable b) => AccumStmt k b -> State CanonState (AccumStmt k b)
    goAcc = \case
      AccumWrite ix e -> AccumWrite <$> goIx ix <*> goExpr e
      AccumParFor s v body -> AccumParFor s v <$> mapM goAcc body
      AccumWhen c body -> AccumWhen <$> goExpr c <*> mapM goAcc body

    goSlice :: STMTabSlice b -> State CanonState (STMTabSlice b)
    goSlice s =
      STMTabSlice (smsTabId s)
        <$> goExpr (smsRowOff s)
        <*> goExpr (smsColOff s)
        <*> goExpr (smsRows s)
        <*> goExpr (smsCols s)
        <*> goExpr (smsRowStride s)
        <*> pure (smsOp s)

    assumeCond :: Bool -> RawExpr Bool -> (Set.Set Digest, Set.Set Digest) -> (Set.Set Digest, Set.Set Digest)
    assumeCond isT c (kt, kf) =
      let d = rawExprDigest c
          (kt1, kf1) = if isT then (Set.insert d kt, kf) else (kt, Set.insert d kf)
       in case c of
            EUnOp _ UNot inner -> assumeCond (not isT) inner (kt1, kf1)
            EBinOp _ BAnd a b | isT -> assumeCond True b (assumeCond True a (kt1, kf1))
            EBinOp _ BOr a b | not isT -> assumeCond False b (assumeCond False a (kt1, kf1))
            _ -> (kt1, kf1)

    simplifyWithKnownCond :: forall c. (Typeable c) => Set.Set Digest -> Set.Set Digest -> RawExpr c -> RawExpr c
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

    goSTList :: [STStmt] -> State CanonState [STStmt]
    goSTList ss = concat <$> mapM goST ss

    goST :: STStmt -> State CanonState [STStmt]
    goST = \case
      STNewRef r e -> (: []) . STNewRef r <$> goExpr e
      STWriteRef r e -> (: []) . STWriteRef r <$> goExpr e
      STNewMTab t s n -> (: []) . STNewMTab t s <$> goNode n
      STWriteMTab t s ix e -> (\ix' e' -> [STWriteMTab t s ix' e']) <$> goIx ix <*> goExpr e
      STFor s v body -> (: []) . STFor s v <$> goSTList body
      STWhile c body -> (\c' b' -> [STWhile c' b']) <$> goExpr c <*> goSTList body
      STWhen c body -> do
        c' <- goExpr c
        b' <- goSTList body
        pure $ case c' of
          ELit _ False -> []
          ELit _ True -> b'
          _ -> if null b' then [] else [STWhen c' b']
      STParFor s v body -> (: []) . STParFor s v <$> goSTList body
      STReduce m s v body rid -> (\b' -> [STReduce m s v b' rid]) <$> goExpr body
      STContractUpdate sr mode sA sB sC tri ->
        (\a' b' c' -> [STContractUpdate sr mode a' b' c' tri]) <$> goSlice sA <*> goSlice sB <*> goSlice sC

-- | Memoized check whether scalar variable @targetV@ occurs free inside a 'RawExpr'
-- (including inside any open 'RawNode' referenced via 'EIndex').
exprUsesScalarVar :: Int -> RawExpr a -> Bool
exprUsesScalarVar targetV root = fst (runState (goE root) Set.empty)
  where
    goE :: RawExpr b -> State (Set.Set Digest) Bool
    goE e = do
      let d = rawExprDigest e
      seen <- gets (Set.member d)
      if seen
        then pure False
        else do
          modify' (Set.insert d)
          case e of
            ELit {} -> pure False
            EScalarVar _ v _ -> pure (v == targetV)
            EOrd _ ix -> goIx ix
            EShapeSize {} -> pure False
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> orM (goE x) (goE y)
            ECmp _ _ x y -> orM (goE x) (goE y)
            ESelect _ c t f -> orM (goE c) (orM (goE t) (goE f))
            EIf _ c t f -> orM (goE c) (orM (goE t) (goE f))
            ELet _ v r b ->
              if v == targetV
                then goE r
                else orM (goE r) (goE b)
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r i -> orM (goE r) (goE i)
            EIndex _ n ix -> orM (goIx ix) (goNode n)
            EReduce _ _ _ _ b -> goE b
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> goE x
            EReadSTRef {} -> pure False
            EReadMTab _ _ _ ix -> goIx ix
            ERunSTScalar _ (STProgram stms res) -> orM (anyM goST stms) (goE res)
            EGuardedAffine _ _ ix _ b -> orM (goIx ix) (goE b)

    goNode :: RawNode k b -> State (Set.Set Digest) Bool
    goNode n = do
      let d = rawNodeDigest n
      seen <- gets (Set.member d)
      if seen
        then pure False
        else do
          modify' (Set.insert d)
          case n of
            NInput {} -> pure False
            NFor _ _ _ b -> goE b
            NReindex _ _ inner -> goNode inner
            NScatter _ _ _ _ _ dstIx valE -> orM (goIx dstIx) (goE valE)
            NRunAccum _ _ _ (AccumProgram stms) -> anyM goAcc stms
            NRunST _ _ (STProgram stms _) -> anyM goST stms
            NRunSTOut _ call _ -> anyM goST (smcStmts call)
            NScan _ _ initE xs cv xv stepE ->
              let stepHas = if cv == targetV || xv == targetV then pure False else goE stepE
               in orM (goE initE) (orM (goNode xs) stepHas)
            NAssocScan _ _ _ xs -> goNode xs
            NContract _ _ spec -> anyM (\(ContractOperand opN _) -> goNode opN) (csOperands spec)
            NKernelPrim _ call _ -> goHN (kcArgs call)
            NIterate _ _ ctxs _ _ initN stepBody -> orM (goHN ctxs) (orM (goNode initN) (goNode stepBody))
            NAnnotate _ _ inner -> goNode inner

    goHN :: HNodeArgs specs -> State (Set.Set Digest) Bool
    goHN HNNil = pure False
    goHN (HNCons n rest) = orM (goNode n) (goHN rest)

    goIx :: IxExpr k -> State (Set.Set Digest) Bool
    goIx = \case
      RIxPair a b -> orM (goIx a) (goIx b)
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e
      _ -> pure False

    goH :: HExprArgs ts -> State (Set.Set Digest) Bool
    goH HANil = pure False
    goH (HACons e rest) = orM (goE e) (goH rest)

    goAcc :: AccumStmt k b -> State (Set.Set Digest) Bool
    goAcc = \case
      AccumWrite ix e -> orM (goIx ix) (goE e)
      AccumParFor _ _ body -> anyM goAcc body
      AccumWhen c body -> orM (goE c) (anyM goAcc body)

    goSlice :: STMTabSlice b -> State (Set.Set Digest) Bool
    goSlice s =
      anyM goE [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    goST :: STStmt -> State (Set.Set Digest) Bool
    goST = \case
      STNewRef _ e -> goE e
      STWriteRef _ e -> goE e
      STNewMTab _ _ initN -> goNode initN
      STWriteMTab _ _ ix e -> orM (goIx ix) (goE e)
      STFor _ _ body -> anyM goST body
      STWhile c body -> orM (goE c) (anyM goST body)
      STWhen c body -> orM (goE c) (anyM goST body)
      STParFor _ _ body -> anyM goST body
      STReduce _ _ _ body _ -> goE body
      STContractUpdate _ _ sA sB sC _ -> orM (goSlice sA) (orM (goSlice sB) (goSlice sC))

    orM :: State s Bool -> State s Bool -> State s Bool
    orM ma mb = do
      a <- ma
      if a then pure True else mb

    anyM :: (x -> State s Bool) -> [x] -> State s Bool
    anyM _ [] = pure False
    anyM f (x : xs) = orM (f x) (anyM f xs)

-- | Memoized check that a 'RawExpr' is free of mutable ST/prim side effects
-- so dead 'ELet' bindings of it can be eliminated safely.
exprIsPureForDCE :: RawExpr a -> Bool
exprIsPureForDCE root = fst (runState (goE root) Set.empty)
  where
    goE :: RawExpr b -> State (Set.Set Digest) Bool
    goE e = do
      let d = rawExprDigest e
      seen <- gets (Set.member d)
      if seen
        then pure True
        else do
          modify' (Set.insert d)
          case e of
            ELit {} -> pure True
            EScalarVar {} -> pure True
            EOrd _ ix -> goIx ix
            EShapeSize {} -> pure True
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> andM (goE x) (goE y)
            ECmp _ _ x y -> andM (goE x) (goE y)
            ESelect _ c t f -> andM (goE c) (andM (goE t) (goE f))
            EIf _ c t f -> andM (goE c) (andM (goE t) (goE f))
            ELet _ _ r b -> andM (goE r) (goE b)
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r i -> andM (goE r) (goE i)
            EIndex _ _ ix -> goIx ix
            EReduce _ _ _ _ b -> goE b
            EScalarPrim {} -> pure False
            EAnnotate _ _ x -> goE x
            EReadSTRef {} -> pure False
            EReadMTab {} -> pure False
            ERunSTScalar {} -> pure False
            EGuardedAffine _ _ ix _ b -> andM (goIx ix) (goE b)

    goIx :: IxExpr k -> State (Set.Set Digest) Bool
    goIx = \case
      RIxPair a b -> andM (goIx a) (goIx b)
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e
      _ -> pure True

    andM :: State s Bool -> State s Bool -> State s Bool
    andM ma mb = do
      a <- ma
      if a then mb else pure False

-- | Heuristic: an 'NFor' body is safe and profitable to β-inline into a
-- consumer when it contains no inner reductions or local-ST loops AND its AST
-- size stays small (preventing exponential unrolling across multi-stage
-- Kogge-Stone networks and higher-order AD DAGs).
isCheapPointwise :: RawExpr a -> Bool
isCheapPointwise e0 = maybe False (<= 24) (cheapCost 24 e0)
  where
    cheapCost :: Int -> RawExpr b -> Maybe Int
    cheapCost budget _ | budget < 0 = Nothing
    cheapCost budget expr = case expr of
      ELit {} -> Just 1
      EScalarVar {} -> Just 1
      EOrd {} -> Just 1
      EShapeSize {} -> Just 1
      EUnOp _ _ x -> (+ 1) <$> cheapCost (budget - 1) x
      EBinOp _ _ x y -> do
        cx <- cheapCost (budget - 1) x
        cy <- cheapCost (budget - 1 - cx) y
        pure (1 + cx + cy)
      ECmp _ _ x y -> do
        cx <- cheapCost (budget - 1) x
        cy <- cheapCost (budget - 1 - cx) y
        pure (1 + cx + cy)
      ESelect _ c t f -> do
        cc <- cheapCost (budget - 1) c
        ct <- cheapCost (budget - 1 - cc) t
        cf <- cheapCost (budget - 1 - cc - ct) f
        pure (1 + cc + ct + cf)
      EIf _ c t f -> do
        cc <- cheapCost (budget - 1) c
        ct <- cheapCost (budget - 1 - cc) t
        cf <- cheapCost (budget - 1 - cc - ct) f
        pure (2 + cc + ct + cf)
      ELet _ _ rhs body -> do
        cr <- cheapCost (budget - 1) rhs
        cb <- cheapCost (budget - 1 - cr) body
        pure (1 + cr + cb)
      ECast _ x -> (+ 1) <$> cheapCost (budget - 1) x
      ERealPart _ x -> (+ 1) <$> cheapCost (budget - 1) x
      EImagPart _ x -> (+ 1) <$> cheapCost (budget - 1) x
      EMkComplex _ r i -> do
        cr <- cheapCost (budget - 1) r
        ci <- cheapCost (budget - 1 - cr) i
        pure (1 + cr + ci)
      EIndex {} -> Just 2
      EReduce {} -> Nothing
      EScalarPrim _ _ args -> cheapArgs (budget - 1) args
      EAnnotate _ _ x -> cheapCost budget x
      EReadSTRef {} -> Just 1
      EReadMTab {} -> Just 1
      ERunSTScalar {} -> Nothing
      EGuardedAffine _ _ _ _ body -> (+ 2) <$> cheapCost (budget - 2) body

    cheapArgs :: Int -> HExprArgs ts -> Maybe Int
    cheapArgs b _ | b < 0 = Nothing
    cheapArgs _ HANil = Just 1
    cheapArgs b (HACons e rest) = do
      ce <- cheapCost b e
      cr <- cheapArgs (b - ce) rest
      pure (ce + cr)

--------------------------------------------------------------------------------
-- Capture-Avoiding Index Variable Substitution
--------------------------------------------------------------------------------

data SubstSt = SubstSt
  { ssNextVar :: !Int,
    ssNodeCache :: !(Map.Map Digest FusedNodeBox),
    ssNodeFVCache :: !(Map.Map Digest (IS.IntSet, IS.IntSet)),
    ssExprFVCache :: !(Map.Map Digest (IS.IntSet, IS.IntSet))
  }

allocSubstVar :: State SubstSt Int
allocSubstVar = do
  v <- gets ssNextVar
  modify' (\st -> st {ssNextVar = v + 1})
  pure v

-- | Compute free @(indexVars, scalarVars)@ occurring in an 'IxExpr', memoized
-- by Merkle 'Digest' in @O(|V| + |E|)@.
freeVarsInIx :: IxExpr k -> (IS.IntSet, IS.IntSet)
freeVarsInIx rootIx =
  evalState (freeVarsIxM rootIx) (SubstSt 0 Map.empty Map.empty Map.empty)

freeVarsIxM :: IxExpr m -> State SubstSt (IS.IntSet, IS.IntSet)
freeVarsIxM = \case
  RIxVar v _ -> pure (IS.singleton v, IS.empty)
  RIxConst {} -> pure (IS.empty, IS.empty)
  RIxPair a b -> mergeFV <$> freeVarsIxM a <*> freeVarsIxM b
  RIxFst p -> freeVarsIxM p
  RIxSnd p -> freeVarsIxM p
  RIxInL _ a -> freeVarsIxM a
  RIxInR _ b -> freeVarsIxM b
  RIxTag _ a -> freeVarsIxM a
  RIxUntag a -> freeVarsIxM a
  RIxApplyIso _ a -> freeVarsIxM a
  RIxApplyPrism _ a -> freeVarsIxM a
  RIxFromOrd _ e -> freeVarsExprM e
  where
    mergeFV (i1, s1) (i2, s2) = (IS.union i1 i2, IS.union s1 s2)

freeVarsExprM :: RawExpr b -> State SubstSt (IS.IntSet, IS.IntSet)
freeVarsExprM expr = do
  let dig = rawExprDigest expr
  mHit <- gets (Map.lookup dig . ssExprFVCache)
  case mHit of
    Just r -> pure r
    Nothing -> do
      res <- case expr of
        ELit {} -> pure emptyFV
        EScalarVar _ v _ -> pure (IS.empty, IS.singleton v)
        EOrd _ ix -> freeVarsIxM ix
        EShapeSize {} -> pure emptyFV
        EUnOp _ _ x -> freeVarsExprM x
        EBinOp _ _ x y -> mergeFV <$> freeVarsExprM x <*> freeVarsExprM y
        ECmp _ _ x y -> mergeFV <$> freeVarsExprM x <*> freeVarsExprM y
        ESelect _ c t f -> mergeFV <$> freeVarsExprM c <*> (mergeFV <$> freeVarsExprM t <*> freeVarsExprM f)
        EIf _ c t f -> mergeFV <$> freeVarsExprM c <*> (mergeFV <$> freeVarsExprM t <*> freeVarsExprM f)
        ELet _ v rhs body -> mergeFV <$> freeVarsExprM rhs <*> (delSc v <$> freeVarsExprM body)
        ECast _ x -> freeVarsExprM x
        ERealPart _ x -> freeVarsExprM x
        EImagPart _ x -> freeVarsExprM x
        EMkComplex _ r i -> mergeFV <$> freeVarsExprM r <*> freeVarsExprM i
        EIndex _ n ix -> mergeFV <$> freeVarsNodeM n <*> freeVarsIxM ix
        EReduce _ _ _ v body -> delIx v <$> freeVarsExprM body
        EScalarPrim _ _ args -> freeVarsHExprsM args
        EAnnotate _ _ x -> freeVarsExprM x
        EReadSTRef {} -> pure emptyFV
        EReadMTab _ _ _ ix -> freeVarsIxM ix
        ERunSTScalar _ (STProgram stms r) -> mergeFV <$> (foldl mergeFV emptyFV <$> mapM freeVarsSTM stms) <*> freeVarsExprM r
        EGuardedAffine _ _ ix dv body -> mergeFV <$> freeVarsIxM ix <*> (delIx dv <$> freeVarsExprM body)
      modify' (\st -> st {ssExprFVCache = Map.insert dig res (ssExprFVCache st)})
      pure res
  where
    mergeFV (i1, s1) (i2, s2) = (IS.union i1 i2, IS.union s1 s2)
    emptyFV = (IS.empty, IS.empty)
    delIx v (fi, fs) = (IS.delete v fi, fs)
    delSc v (fi, fs) = (fi, IS.delete v fs)

freeVarsHExprsM :: HExprArgs ts -> State SubstSt (IS.IntSet, IS.IntSet)
freeVarsHExprsM HANil = pure (IS.empty, IS.empty)
freeVarsHExprsM (HACons e rest) = do
  (i1, s1) <- freeVarsExprM e
  (i2, s2) <- freeVarsHExprsM rest
  pure (IS.union i1 i2, IS.union s1 s2)

freeVarsNodeM :: RawNode m b -> State SubstSt (IS.IntSet, IS.IntSet)
freeVarsNodeM node = do
  let dig = rawNodeDigest node
  mHit <- gets (Map.lookup dig . ssNodeFVCache)
  case mHit of
    Just r -> pure r
    Nothing -> do
      res <- case node of
        NInput {} -> pure emptyFV
        NFor _ _ v body -> delIx v <$> freeVarsExprM body
        NReindex _ _ inner -> freeVarsNodeM inner
        NScatter _ _ _ _ v dstIx valE -> delIx v <$> (mergeFV <$> freeVarsIxM dstIx <*> freeVarsExprM valE)
        NRunAccum _ _ _ (AccumProgram stms) -> foldl mergeFV emptyFV <$> mapM freeVarsAccM stms
        NRunST _ _ (STProgram stms _) -> foldl mergeFV emptyFV <$> mapM freeVarsSTM stms
        NRunSTOut _ call _ -> foldl mergeFV emptyFV <$> mapM freeVarsSTM (smcStmts call)
        NScan _ _ initE xs cv xv stepE ->
          mergeFV <$> freeVarsExprM initE <*> (mergeFV <$> freeVarsNodeM xs <*> (delSc cv . delSc xv <$> freeVarsExprM stepE))
        NAssocScan _ _ _ xs -> freeVarsNodeM xs
        NContract _ _ spec -> foldl mergeFV emptyFV <$> mapM (\(ContractOperand opN _) -> freeVarsNodeM opN) (csOperands spec)
        NKernelPrim _ call _ -> freeVarsHNodesM (kcArgs call)
        NIterate _ _ ctxs _ _ initN stepBody ->
          mergeFV <$> freeVarsHNodesM ctxs <*> (mergeFV <$> freeVarsNodeM initN <*> freeVarsNodeM stepBody)
        NAnnotate _ _ inner -> freeVarsNodeM inner
      modify' (\st -> st {ssNodeFVCache = Map.insert dig res (ssNodeFVCache st)})
      pure res
  where
    mergeFV (i1, s1) (i2, s2) = (IS.union i1 i2, IS.union s1 s2)
    emptyFV = (IS.empty, IS.empty)
    delIx v (fi, fs) = (IS.delete v fi, fs)
    delSc v (fi, fs) = (fi, IS.delete v fs)

freeVarsHNodesM :: HNodeArgs specs -> State SubstSt (IS.IntSet, IS.IntSet)
freeVarsHNodesM HNNil = pure (IS.empty, IS.empty)
freeVarsHNodesM (HNCons n rest) = do
  (i1, s1) <- freeVarsNodeM n
  (i2, s2) <- freeVarsHNodesM rest
  pure (IS.union i1 i2, IS.union s1 s2)

freeVarsAccM :: AccumStmt m b -> State SubstSt (IS.IntSet, IS.IntSet)
freeVarsAccM = \case
  AccumWrite ix e -> mergeFV <$> freeVarsIxM ix <*> freeVarsExprM e
  AccumParFor _ v body -> delIx v . foldl mergeFV emptyFV <$> mapM freeVarsAccM body
  AccumWhen c body -> mergeFV <$> freeVarsExprM c <*> (foldl mergeFV emptyFV <$> mapM freeVarsAccM body)
  where
    mergeFV (i1, s1) (i2, s2) = (IS.union i1 i2, IS.union s1 s2)
    emptyFV = (IS.empty, IS.empty)
    delIx v (fi, fs) = (IS.delete v fi, fs)

freeVarsSTM :: STStmt -> State SubstSt (IS.IntSet, IS.IntSet)
freeVarsSTM = \case
  STNewRef _ e -> freeVarsExprM e
  STWriteRef _ e -> freeVarsExprM e
  STNewMTab _ _ n -> freeVarsNodeM n
  STWriteMTab _ _ ix e -> mergeFV <$> freeVarsIxM ix <*> freeVarsExprM e
  STFor _ v body -> delIx v . foldl mergeFV emptyFV <$> mapM freeVarsSTM body
  STWhile c body -> mergeFV <$> freeVarsExprM c <*> (foldl mergeFV emptyFV <$> mapM freeVarsSTM body)
  STWhen c body -> mergeFV <$> freeVarsExprM c <*> (foldl mergeFV emptyFV <$> mapM freeVarsSTM body)
  STParFor _ v body -> delIx v . foldl mergeFV emptyFV <$> mapM freeVarsSTM body
  STReduce _ _ v body _ -> delIx v <$> freeVarsExprM body
  STContractUpdate _ _ sA sB sC _ -> foldl mergeFV emptyFV <$> mapM freeVarsSlice [sA, sB, sC]
  where
    freeVarsSlice s =
      foldl mergeFV emptyFV
        <$> mapM freeVarsExprM [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]
    mergeFV (i1, s1) (i2, s2) = (IS.union i1 i2, IS.union s1 s2)
    emptyFV = (IS.empty, IS.empty)
    delIx v (fi, fs) = (IS.delete v fi, fs)

substIxVarInIx :: forall k j. Int -> IxExpr k -> IxExpr j -> IxExpr j
substIxVarInIx targetVar repl ix0 =
  let initVar = 1 + max targetVar (max (maxVarInIx repl) (maxVarInIx ix0))
      (freeIx, freeSc) = freeVarsInIx repl
   in evalState (substIxVarInIxM freeIx freeSc (Just targetVar) repl IM.empty IM.empty ix0) (SubstSt initVar Map.empty Map.empty Map.empty)

substIxVarInIxWithFresh :: forall k j. Int -> IxExpr k -> IxExpr j -> State Int (IxExpr j)
substIxVarInIxWithFresh targetVar repl ix0 = state $ \nextVar ->
  let startVar = max nextVar (1 + max targetVar (max (maxVarInIx repl) (maxVarInIx ix0)))
      (freeIx, freeSc) = freeVarsInIx repl
      (res, st') = runState (substIxVarInIxM freeIx freeSc (Just targetVar) repl IM.empty IM.empty ix0) (SubstSt startVar Map.empty Map.empty Map.empty)
   in (res, ssNextVar st')

substIxVarInIxM ::
  forall k j.
  IS.IntSet ->
  IS.IntSet ->
  Maybe Int ->
  IxExpr k ->
  IM.IntMap Int ->
  IM.IntMap Int ->
  IxExpr j ->
  State SubstSt (IxExpr j)
substIxVarInIxM freeIx freeSc mTarget repl ixRen scRen = go
  where
    go :: forall m. IxExpr m -> State SubstSt (IxExpr m)
    go = \case
      v@(RIxVar vid s)
        | mTarget == Just vid,
          Just Refl <- eqSIx (ixExprShape repl) s ->
            pure repl
        | Just vid' <- IM.lookup vid ixRen ->
            pure (RIxVar vid' s)
        | otherwise -> pure v
      c@(RIxConst {}) -> pure c
      RIxPair a b -> RIxPair <$> go a <*> go b
      RIxFst p -> do
        p' <- go p
        pure $ case p' of
          RIxPair a _ -> a
          _ -> RIxFst p'
      RIxSnd p -> do
        p' <- go p
        pure $ case p' of
          RIxPair _ b -> b
          _ -> RIxSnd p'
      RIxInL sb a -> RIxInL sb <$> go a
      RIxInR sa b -> RIxInR sa <$> go b
      RIxTag p a -> RIxTag p <$> go a
      RIxUntag a -> do
        a' <- go a
        pure $ case a' of
          RIxTag _ inner -> inner
          _ -> RIxUntag a'
      RIxApplyIso iso a -> RIxApplyIso iso <$> go a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> go a
      RIxFromOrd s e -> RIxFromOrd s <$> substIxVarM freeIx freeSc mTarget repl ixRen scRen e

substIxVar :: forall k a. Int -> IxExpr k -> RawExpr a -> RawExpr a
substIxVar targetVar repl expr0 =
  let initVar = 1 + max targetVar (max (maxVarInIx repl) (maxVarInRawExpr expr0))
      (freeIx, freeSc) = freeVarsInIx repl
   in evalState (substIxVarM freeIx freeSc (Just targetVar) repl IM.empty IM.empty expr0) (SubstSt initVar Map.empty Map.empty Map.empty)

-- | Capture-avoiding index variable substitution threading a caller-supplied
-- fresh variable counter (used by 'OptILP' cluster reconstruction so
-- alpha-renamed binders never collide with register-fused or loop variables).
substIxVarWithFresh :: forall k a. Int -> IxExpr k -> RawExpr a -> State Int (RawExpr a)
substIxVarWithFresh targetVar repl expr0 = state $ \nextVar ->
  let startVar = max nextVar (1 + max targetVar (max (maxVarInIx repl) (maxVarInRawExpr expr0)))
      (freeIx, freeSc) = freeVarsInIx repl
      (res, st') = runState (substIxVarM freeIx freeSc (Just targetVar) repl IM.empty IM.empty expr0) (SubstSt startVar Map.empty Map.empty Map.empty)
   in (res, ssNextVar st')

-- | Capture-avoiding index variable substitution, alpha-renaming any shadowed
-- scalar ('ELet', 'NScan') or index ('EReduce', 'EGuardedAffine', 'NFor',
-- 'NScatter', 'AccumParFor', 'STFor') binder whose ID occurs free in @repl@,
-- and memoized by Merkle 'Digest' across 'RawNode's so shared DAGs stay
-- @O(|V| + |E|)@.
substIxVarM ::
  forall k a.
  IS.IntSet ->
  IS.IntSet ->
  Maybe Int ->
  IxExpr k ->
  IM.IntMap Int ->
  IM.IntMap Int ->
  RawExpr a ->
  State SubstSt (RawExpr a)
substIxVarM freeIx freeSc mTarget0 repl ixRen0 scRen0 = go mTarget0 ixRen0 scRen0
  where
    substActive :: Maybe Int -> Bool
    substActive (Just _) = True
    substActive Nothing = False

    bindIx :: Maybe Int -> IM.IntMap Int -> Int -> State SubstSt (Int, Maybe Int, IM.IntMap Int)
    bindIx mTarget ixRen v
      | mTarget == Just v = pure (v, Nothing, IM.delete v ixRen)
      | substActive mTarget && IS.member v freeIx = do
          v' <- allocSubstVar
          pure (v', mTarget, IM.insert v v' ixRen)
      | otherwise = pure (v, mTarget, IM.delete v ixRen)

    bindSc :: Maybe Int -> IM.IntMap Int -> Int -> State SubstSt (Int, IM.IntMap Int)
    bindSc mTarget scRen v
      | substActive mTarget && IS.member v freeSc = do
          v' <- allocSubstVar
          pure (v', IM.insert v v' scRen)
      | otherwise = pure (v, IM.delete v scRen)

    goIx :: forall m. Maybe Int -> IM.IntMap Int -> IM.IntMap Int -> IxExpr m -> State SubstSt (IxExpr m)
    goIx mTarget ixRen scRen = substIxVarInIxM freeIx freeSc mTarget repl ixRen scRen

    go :: forall b. Maybe Int -> IM.IntMap Int -> IM.IntMap Int -> RawExpr b -> State SubstSt (RawExpr b)
    go mTarget ixRen scRen = \case
      e@(ELit {}) -> pure e
      e@(EScalarVar _ v nm) ->
        case IM.lookup v scRen of
          Just v' -> pure (mkScalarVar v' nm)
          Nothing -> pure e
      EOrd _ ix -> mkOrd <$> goIx mTarget ixRen scRen ix
      e@(EShapeSize {}) -> pure e
      EUnOp _ op x -> mkUnOp op <$> go mTarget ixRen scRen x
      EBinOp _ op x y -> mkBinOp op <$> go mTarget ixRen scRen x <*> go mTarget ixRen scRen y
      ECmp _ op x y -> mkCmp op <$> go mTarget ixRen scRen x <*> go mTarget ixRen scRen y
      ESelect _ c t f -> mkSelect <$> go mTarget ixRen scRen c <*> go mTarget ixRen scRen t <*> go mTarget ixRen scRen f
      EIf _ c t f -> mkIf <$> go mTarget ixRen scRen c <*> go mTarget ixRen scRen t <*> go mTarget ixRen scRen f
      ELet _ v rhs body -> do
        rhs' <- go mTarget ixRen scRen rhs
        (v', scRen') <- bindSc mTarget scRen v
        body' <- go mTarget ixRen scRen' body
        pure (mkLet v' rhs' body')
      ECast _ x -> mkCast <$> go mTarget ixRen scRen x
      ERealPart _ x -> mkRealPart <$> go mTarget ixRen scRen x
      EImagPart _ x -> mkImagPart <$> go mTarget ixRen scRen x
      EMkComplex _ r i -> mkMkComplex <$> go mTarget ixRen scRen r <*> go mTarget ixRen scRen i
      EIndex _ node ix -> mkIndex <$> goNode mTarget ixRen scRen node <*> goIx mTarget ixRen scRen ix
      EReduce _ m s v body ->
        if mTarget == Just v && IM.null ixRen && IM.null scRen
          then pure (mkReduce m s v body)
          else do
            (v', mTarget', ixRen') <- bindIx mTarget ixRen v
            mkReduce m s v' <$> go mTarget' ixRen' scRen body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs mTarget ixRen scRen args
      EAnnotate _ attrs e -> mkAnnotateExpr attrs <$> go mTarget ixRen scRen e
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIx mTarget ixRen scRen ix
      ERunSTScalar _ (STProgram stms r) ->
        mkRunSTScalar <$> (STProgram <$> mapM (goSTStmt mTarget ixRen scRen) stms <*> go mTarget ixRen scRen r)
      EGuardedAffine _ aff ix dv body -> do
        ix' <- goIx mTarget ixRen scRen ix
        if mTarget == Just dv && IM.null ixRen && IM.null scRen
          then pure (mkGuardedAffine aff ix' dv body)
          else do
            (dv', mTarget', ixRen') <- bindIx mTarget ixRen dv
            body' <- go mTarget' ixRen' scRen body
            pure (mkGuardedAffine aff ix' dv' body')

    goHExprs :: Maybe Int -> IM.IntMap Int -> IM.IntMap Int -> HExprArgs ts -> State SubstSt (HExprArgs ts)
    goHExprs _ _ _ HANil = pure HANil
    goHExprs mTarget ixRen scRen (HACons e rest) =
      HACons <$> go mTarget ixRen scRen e <*> goHExprs mTarget ixRen scRen rest

    goNode :: forall m b. (TensorScalar b) => Maybe Int -> IM.IntMap Int -> IM.IntMap Int -> RawNode m b -> State SubstSt (RawNode m b)
    goNode mTarget ixRen scRen node = do
      -- Never gratuitously traverse or alpha-rename a RawNode (such as a closed
      -- upstream table) that does not mention targetVar or any active renamed
      -- variable free: preserving its exact Merkle Digest is critical for
      -- downstream OptILP cluster dependency matching!
      (nFIx, nFSc) <- freeVarsNodeM node
      let needsIx =
            (maybe False (`IS.member` nFIx) mTarget)
              || any (`IS.member` nFIx) (IM.keys ixRen)
          needsSc = any (`IS.member` nFSc) (IM.keys scRen)
      if not needsIx && not needsSc
        then pure node
        else
          if substActive mTarget && IM.null ixRen && IM.null scRen
            then do
              let dig = rawNodeDigest node
                  sh0 = rawNodeShape node
              mCached <- gets (Map.lookup dig . ssNodeCache)
              case mCached of
                Just (FusedNodeBox sh' (n' :: RawNode m' b'))
                  | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
                _ -> do
                  res <- computeNode mTarget ixRen scRen node
                  modify' (\st -> st {ssNodeCache = Map.insert dig (FusedNodeBox sh0 res) (ssNodeCache st)})
                  pure res
            else computeNode mTarget ixRen scRen node

    computeNode :: forall m b. (TensorScalar b) => Maybe Int -> IM.IntMap Int -> IM.IntMap Int -> RawNode m b -> State SubstSt (RawNode m b)
    computeNode mTarget ixRen scRen = \case
      n@(NInput {}) -> pure n
      NFor _ s v body ->
        if mTarget == Just v && IM.null ixRen && IM.null scRen
          then pure (mkFor s v body)
          else do
            (v', mTarget', ixRen') <- bindIx mTarget ixRen v
            mkFor s v' <$> go mTarget' ixRen' scRen body
      NReindex _ m inner -> mkReindex m <$> goNode mTarget ixRen scRen inner
      NScatter _ cm si sj v dstIx valE ->
        if mTarget == Just v && IM.null ixRen && IM.null scRen
          then pure (mkScatter cm si sj v dstIx valE)
          else do
            (v', mTarget', ixRen') <- bindIx mTarget ixRen v
            mkScatter cm si sj v' <$> goIx mTarget' ixRen' scRen dstIx <*> go mTarget' ixRen' scRen valE
      NRunAccum _ cm s (AccumProgram stms) ->
        mkRunAccum cm s . AccumProgram <$> mapM (goAccStmt mTarget ixRen scRen) stms
      NRunST _ s (STProgram stms res) ->
        mkRunST s . (`STProgram` res) <$> mapM (goSTStmt mTarget ixRen scRen) stms
      NRunSTOut _ call idx ->
        (\stms' -> mkRunSTOut (mkSTMultiCall stms' (smcOuts call)) idx)
          <$> mapM (goSTStmt mTarget ixRen scRen) (smcStmts call)
      NScan _ s initE xs cv xv stepE -> do
        ie <- go mTarget ixRen scRen initE
        xn <- goNode mTarget ixRen scRen xs
        (cv', scRen1) <- bindSc mTarget scRen cv
        (xv', scRen2) <- bindSc mTarget scRen1 xv
        se <- go mTarget ixRen scRen2 stepE
        pure (mkScan s ie xn cv' xv' se)
      NAssocScan _ m s xs -> mkAssocScan m s <$> goNode mTarget ixRen scRen xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> goNode mTarget ixRen scRen opN) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ call idx -> (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> goHNodes mTarget ixRen scRen (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps
          <$> goHNodes mTarget ixRen scRen ctxs
          <*> pure st
          <*> pure diag
          <*> goNode mTarget ixRen scRen initN
          <*> goNode mTarget ixRen scRen stepBody
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> goNode mTarget ixRen scRen inner

    goHNodes :: Maybe Int -> IM.IntMap Int -> IM.IntMap Int -> HNodeArgs specs -> State SubstSt (HNodeArgs specs)
    goHNodes _ _ _ HNNil = pure HNNil
    goHNodes mTarget ixRen scRen (HNCons n rest) =
      HNCons <$> goNode mTarget ixRen scRen n <*> goHNodes mTarget ixRen scRen rest

    goAccStmt :: Maybe Int -> IM.IntMap Int -> IM.IntMap Int -> AccumStmt m b -> State SubstSt (AccumStmt m b)
    goAccStmt mTarget ixRen scRen = \case
      AccumWrite ix e -> AccumWrite <$> goIx mTarget ixRen scRen ix <*> go mTarget ixRen scRen e
      AccumParFor s v body ->
        if mTarget == Just v && IM.null ixRen && IM.null scRen
          then pure (AccumParFor s v body)
          else do
            (v', mTarget', ixRen') <- bindIx mTarget ixRen v
            AccumParFor s v' <$> mapM (goAccStmt mTarget' ixRen' scRen) body
      AccumWhen c body -> AccumWhen <$> go mTarget ixRen scRen c <*> mapM (goAccStmt mTarget ixRen scRen) body

    goSlice :: Maybe Int -> IM.IntMap Int -> IM.IntMap Int -> STMTabSlice b -> State SubstSt (STMTabSlice b)
    goSlice mTarget ixRen scRen s =
      STMTabSlice (smsTabId s)
        <$> go mTarget ixRen scRen (smsRowOff s)
        <*> go mTarget ixRen scRen (smsColOff s)
        <*> go mTarget ixRen scRen (smsRows s)
        <*> go mTarget ixRen scRen (smsCols s)
        <*> go mTarget ixRen scRen (smsRowStride s)
        <*> pure (smsOp s)

    goSTStmt :: Maybe Int -> IM.IntMap Int -> IM.IntMap Int -> STStmt -> State SubstSt STStmt
    goSTStmt mTarget ixRen scRen = \case
      STNewRef r e -> STNewRef r <$> go mTarget ixRen scRen e
      STWriteRef r e -> STWriteRef r <$> go mTarget ixRen scRen e
      STNewMTab t s n -> STNewMTab t s <$> goNode mTarget ixRen scRen n
      STWriteMTab t s ix e -> STWriteMTab t s <$> goIx mTarget ixRen scRen ix <*> go mTarget ixRen scRen e
      STFor s v body ->
        if mTarget == Just v && IM.null ixRen && IM.null scRen
          then pure (STFor s v body)
          else do
            (v', mTarget', ixRen') <- bindIx mTarget ixRen v
            STFor s v' <$> mapM (goSTStmt mTarget' ixRen' scRen) body
      STWhile c body -> STWhile <$> go mTarget ixRen scRen c <*> mapM (goSTStmt mTarget ixRen scRen) body
      STWhen c body -> STWhen <$> go mTarget ixRen scRen c <*> mapM (goSTStmt mTarget ixRen scRen) body
      STParFor s v body ->
        if mTarget == Just v && IM.null ixRen && IM.null scRen
          then pure (STParFor s v body)
          else do
            (v', mTarget', ixRen') <- bindIx mTarget ixRen v
            STParFor s v' <$> mapM (goSTStmt mTarget' ixRen' scRen) body
      STReduce m s v body rid ->
        if mTarget == Just v && IM.null ixRen && IM.null scRen
          then pure (STReduce m s v body rid)
          else do
            (v', mTarget', ixRen') <- bindIx mTarget ixRen v
            STReduce m s v' <$> go mTarget' ixRen' scRen body <*> pure rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode
          <$> goSlice mTarget ixRen scRen sA
          <*> goSlice mTarget ixRen scRen sB
          <*> goSlice mTarget ixRen scRen sC
          <*> pure tri

-- | Attempt to absorb a bijective 'IxIso' reindex (including 'IsoSwap',
-- nested 'IsoProd' batched transposes, 'IsoAssocL'/'IsoAssocR', 'IsoUnit*',
-- 'IsoTag'/'IsoUntag', and same-rank 'IsoReshape') or an explicit bijective
-- axis-permutation 'NFor' (e.g. @forIx (\\(i, j) -> a ! (j, i))@) directly
-- into a 'ContractOperand''s axis label list at zero runtime copy cost!
absorbIsoOperand ::
  forall a.
  (TensorScalar a) =>
  ContractOperand a ->
  ContractOperand a
absorbIsoOperand op@(ContractOperand rawN labels) =
  case stripAnn rawN of
    NReindex _ (MorphIso iso) inner ->
      case transformLabels iso labels of
        Just labels' -> absorbIsoOperand (ContractOperand inner labels')
        Nothing -> op
    NFor _ sh v body ->
      case stripAnnE body of
        EIndex _ inner ix ->
          case transformForPerm sh v labels ix of
            Just labels' -> absorbIsoOperand (ContractOperand inner labels')
            Nothing -> op
        _ -> op
    _ -> op
  where
    stripAnn :: RawNode j b -> RawNode j b
    stripAnn (NAnnotate _ _ inner) = stripAnn inner
    stripAnn n = n

    stripAnnE :: RawExpr b -> RawExpr b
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

    extractVarProj :: forall q. Int -> IxExpr q -> Maybe [Bool]
    extractVarProj v0 = go []
      where
        go :: forall r. [Bool] -> IxExpr r -> Maybe [Bool]
        go acc (RIxVar v' _) = if v' == v0 then Just acc else Nothing
        go acc (RIxFst e) = go (False : acc) e
        go acc (RIxSnd e) = go (True : acc) e
        go acc (RIxTag _ e) = go acc e
        go acc (RIxUntag e) = go acc e
        go _ _ = Nothing

    transformForPerm :: SIx p -> Int -> [Int] -> IxExpr q -> Maybe [Int]
    transformForPerm sh v ls ix =
      let srcLeaves = leafPaths sh
       in if length srcLeaves /= length ls
            then Nothing
            else
              let indexedSrc = zip3 [0 :: Int ..] srcLeaves ls
                  matchIx :: IxExpr r -> Maybe [(Int, Int)]
                  matchIx e = case e of
                    RIxPair a b -> (<>) <$> matchIx a <*> matchIx b
                    RIxTag _ a -> matchIx a
                    RIxUntag a -> matchIx a
                    _
                      | null (sixFlatDims (ixExprShape e)) -> Just []
                      | otherwise -> do
                          path <- extractVarProj v e
                          let subDims = sixFlatDims (ixExprShape e)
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
