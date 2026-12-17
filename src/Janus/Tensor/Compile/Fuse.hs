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
    liftScopedNodes,
    liftScopedNodesMulti,
    canonicalizeForILP,
    canonicalizeMultiForILP,
    alphaCanonicalizeMulti,
    absorbIsoOperand,
    substIxVar,
    substIxVarInIx,
    substIxVarWithFresh,
    substIxVarInIxWithFresh,
  )
where

import Control.Monad.State.Strict (State, evalState, execState, gets, modify', runState, state)
import qualified Data.ByteString as BS
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.CSE (CSEAnyNode (..), cseMultiRawNodes, cseRawNode, maxVarInIx, maxVarInRawExpr)
import Janus.Tensor.Compile.Layout (layoutHintAttrKey)
import Janus.Tensor.Contract.Recognize (lowerUnaryContracts, recognizeContractions)
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest (..),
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
    STOutSpecs (..),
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
    mkMonoidSpecWithKind,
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
import Janus.Tensor.Types (emptyPrimAttrs, insertPrimAttr, lookupPrimAttr, primTagAttrKey)
import Janus.Tensor.Index
  ( DimSpec,
    IxIso (..),
    IxKind (IxProd),
    IxMorph (..),
    IxPrism (..),
    SIx (..),
    eqSIx,
    isoSrc,
    ixCompIso,
    ixCompPrism,
    morphDst,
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
    goST (STAtomicAddMTab _ _ ix e) = goIx ix >> goE e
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
  let rootsLifted = liftScopedNodesMulti roots0
      rootsCSE = [SomeRawNode n | CSEAnyNode n <- cseMultiRawNodes [CSEAnyNode n | SomeRawNode n <- rootsLifted]]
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
  let n0Lifted = liftScopedNodes n0
      n0CSE = cseRawNode n0Lifted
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
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> goIx ix <*> goExpr e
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

canonicalizeForILP :: forall i a. (TensorScalar a) => RawNode i a -> RawNode i a
canonicalizeForILP root =
  case canonicalizeMultiForILP [SomeRawNode root] of
    [SomeRawNode (n' :: RawNode i' a')]
      | Just Refl <- eqT @a @a', Just Refl <- eqSIx (rawNodeShape root) (rawNodeShape n') -> n'
    _ -> root

canonicalizeMultiForILP :: [SomeRawNode] -> [SomeRawNode]
canonicalizeMultiForILP roots0 =
  let rootsLifted = liftScopedNodesMulti roots0
   in alphaCanonicalizeMulti $
        evalState
          (mapM (\(SomeRawNode n) -> SomeRawNode <$> goNode n) rootsLifted)
          (Map.empty, Map.empty, Map.empty, Map.empty)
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
      NAnnotate _ attrs inner -> do
        inner' <- goNode inner
        let mLay = lookupPrimAttr layoutHintAttrKey attrs
            mRemat = case lookupPrimAttr primTagAttrKey attrs of
              Just tag | Text.isPrefixOf (Text.pack "remat_bwd:") tag -> Just tag
              _ -> Nothing
            attrs1 = maybe emptyPrimAttrs (\lay -> insertPrimAttr layoutHintAttrKey lay emptyPrimAttrs) mLay
            attrs2 = maybe attrs1 (\tag -> insertPrimAttr primTagAttrKey tag attrs1) mRemat
        pure $ case (mLay, mRemat) of
          (Nothing, Nothing) -> inner'
          _ -> mkAnnotateNode attrs2 inner'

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
      STAtomicAddMTab t s ix e -> (\ix' e' -> [STAtomicAddMTab t s ix' e']) <$> goIx ix <*> goExpr e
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

alphaProbeLevel :: Int
alphaProbeLevel = 100000

alphaDigestBaseLevel :: Digest -> Int
alphaDigestBaseLevel dig =
  let bs = getDigest dig
      b i = fromIntegral (BS.index bs i) :: Int
      h32 =
        if BS.length bs >= 4
          then b 0 + b 1 * 256 + b 2 * 65536 + b 3 * 16777216
          else 0
   in 1000000 + h32 * 1024

data AlphaGlobal = AlphaGlobal
  { agNodes :: !(Map.Map Digest FusedNodeBox),
    agExprs :: !(Map.Map Digest CanonExprBox),
    agClosed :: !(Map.Map Digest Bool),
    agMultiST :: !(Map.Map Digest ([STStmt], IM.IntMap Int))
  }

data LocalRenState = LocalRenState
  { lrNextVar :: !Int,
    lrNextRef :: !Int,
    lrNextMTab :: !Int,
    lrExprMemo :: !(Map.Map Digest CanonExprBox)
  }

-- | Bottom-up alpha-canonicalization of all closed 'RawNode's across a
-- multi-output DAG: every closed binder-bearing node ('NFor', 'NScatter',
-- 'NRunAccum', 'NRunST', 'NRunSTOut', 'NScan') has its locally-bound index,
-- scalar ('ELet'/'NScan'), and 'TensorST' ref\/mtab IDs renumbered
-- deterministically to its canonical 'digestBaseLevel'.
--
-- This recovers 100% Merkle DAG sharing between semantically identical
-- computations constructed under different symbolic AD input names (e.g.
-- primal vs 'grad' vs 'hvp' vs 'laplacian' vs 'hessian' after
-- 'substInputNodeHetero').
alphaCanonicalizeMulti :: [SomeRawNode] -> [SomeRawNode]
alphaCanonicalizeMulti [] = []
alphaCanonicalizeMulti roots0 =
  evalState
    (mapM (\(SomeRawNode n) -> SomeRawNode <$> goNode n) roots0)
    (AlphaGlobal Map.empty Map.empty Map.empty Map.empty)
  where
    isClosedM :: RawNode j b -> State AlphaGlobal Bool
    isClosedM n = do
      let d = rawNodeDigest n
      mHit <- gets (Map.lookup d . agClosed)
      case mHit of
        Just c -> pure c
        Nothing -> do
          let c = nodeIsClosed n
          modify' (\st -> st {agClosed = Map.insert d c (agClosed st)})
          pure c

    goNode :: forall j b. (TensorScalar b) => RawNode j b -> State AlphaGlobal (RawNode j b)
    goNode node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig . agNodes)
      case mHit of
        Just (FusedNodeBox sh' (n' :: RawNode j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- canonNodeChildren node
          modify' (\st -> st {agNodes = Map.insert dig (FusedNodeBox sh0 res) (agNodes st)})
          pure res

    -- Phase 1: recursively canonicalize all child RawNodes bottom-up,
    -- then if this node is closed and introduces local binders, renumber
    -- its local binders to its canonical digestBaseLevel.
    canonNodeChildren :: forall j b. (TensorScalar b) => RawNode j b -> State AlphaGlobal (RawNode j b)
    canonNodeChildren = \case
      n@(NInput {}) -> pure n
      NReindex _ m inner -> mkReindex m <$> goNode inner
      NAssocScan _ m s xs -> do
        xs' <- goNode xs
        closedMap <- gets agClosed
        pure (mkAssocScan (renMonoid closedMap m) s xs')
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> goNode opN) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ call idx -> (\args' -> mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx) <$> goHNodes (kcArgs call)
      NIterate _ steps ctxs st diag initN stepBody -> do
        ctxs' <- goHNodes ctxs
        initN' <- goNode initN
        stepBody' <- goNode stepBody
        pure (mkIterate steps ctxs' st diag initN' stepBody')
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> goNode inner
      NFor _ s v body -> do
        body' <- goExprChildren body
        let n1 = mkFor s v body'
        rebaseIfClosed n1
      NScatter _ cm si sj v dstIx valE -> do
        dstIx' <- goIxChildren dstIx
        valE' <- goExprChildren valE
        let n1 = mkScatter cm si sj v dstIx' valE'
        rebaseIfClosed n1
      NRunAccum _ cm s (AccumProgram stms) -> do
        stms' <- mapM goAccChildren stms
        let n1 = mkRunAccum cm s (AccumProgram stms')
        rebaseIfClosed n1
      NRunST _ s (STProgram stms res) -> do
        stms' <- mapM goSTChildren stms
        let n1 = mkRunST s (STProgram stms' res)
        rebaseIfClosed n1
      NRunSTOut _ call idx -> do
        let callDig = smcDigest call
        mHit <- gets (Map.lookup callDig . agMultiST)
        (stmsFin, mtabMap) <- case mHit of
          Just cached -> pure cached
          Nothing -> do
            stms1 <- mapM goSTChildren (smcStmts call)
            let call1 = mkSTMultiCall stms1 (smcOuts call)
                probeN = mkRunSTOut call1 idx
            cl <- isClosedM probeN
            resPair <-
              if cl
                then do
                  closedMap <- gets agClosed
                  let (stmsProbed, mMap0) = renameLocalSTMulti closedMap alphaProbeLevel stms1
                      outsProbed = remapSTOutSpecs mMap0 (smcOuts call)
                      callProbed = mkSTMultiCall stmsProbed outsProbed
                      base = alphaDigestBaseLevel (smcDigest callProbed)
                      (stmsFinal, mMapFinal) = renameLocalSTMulti closedMap base stms1
                  pure (stmsFinal, mMapFinal)
                else pure (stms1, IM.empty)
            modify' (\st -> st {agMultiST = Map.insert callDig resPair (agMultiST st)})
            pure resPair
        let outsFin = if IM.null mtabMap then smcOuts call else remapSTOutSpecs mtabMap (smcOuts call)
        pure (mkRunSTOut (mkSTMultiCall stmsFin outsFin) idx)
      NScan _ s initE xs cv xv stepE -> do
        initE' <- goExprChildren initE
        xs' <- goNode xs
        stepE' <- goExprChildren stepE
        let n1 = mkScan s initE' xs' cv xv stepE'
        rebaseIfClosed n1

    rebaseIfClosed :: forall j b. (TensorScalar b) => RawNode j b -> State AlphaGlobal (RawNode j b)
    rebaseIfClosed n1 = do
      cl <- isClosedM n1
      if not cl
        then pure n1
        else do
          closedMap <- gets agClosed
          let nProbed = renameLocalNode closedMap alphaProbeLevel n1
              base = alphaDigestBaseLevel (rawNodeDigest nProbed)
              nFinal = renameLocalNode closedMap base n1
          pure nFinal

    goHNodes :: HNodeArgs specs -> State AlphaGlobal (HNodeArgs specs)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goNode n <*> goHNodes rest

    goHExprsChildren :: HExprArgs ts -> State AlphaGlobal (HExprArgs ts)
    goHExprsChildren HANil = pure HANil
    goHExprsChildren (HACons e rest) = HACons <$> goExprChildren e <*> goHExprsChildren rest

    goIxChildren :: IxExpr k -> State AlphaGlobal (IxExpr k)
    goIxChildren = \case
      RIxPair a b -> RIxPair <$> goIxChildren a <*> goIxChildren b
      RIxFst p -> RIxFst <$> goIxChildren p
      RIxSnd p -> RIxSnd <$> goIxChildren p
      RIxInL sb a -> RIxInL sb <$> goIxChildren a
      RIxInR sa b -> RIxInR sa <$> goIxChildren b
      RIxTag p a -> RIxTag p <$> goIxChildren a
      RIxUntag a -> RIxUntag <$> goIxChildren a
      RIxApplyIso iso a -> RIxApplyIso iso <$> goIxChildren a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIxChildren a
      RIxFromOrd s e -> RIxFromOrd s <$> goExprChildren e
      other -> pure other

    goExprChildren :: forall b. (Typeable b) => RawExpr b -> State AlphaGlobal (RawExpr b)
    goExprChildren expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . agExprs)
      case mHit of
        Just (CanonExprBox (e' :: RawExpr b'))
          | Just Refl <- eqT @b @b' -> pure e'
        _ -> do
          res <- case expr of
            EOrd _ ix -> mkOrd <$> goIxChildren ix
            EUnOp _ op x -> mkUnOp op <$> goExprChildren x
            ERealPart _ x -> mkRealPart <$> goExprChildren x
            EImagPart _ x -> mkImagPart <$> goExprChildren x
            EMkComplex _ r i -> mkMkComplex <$> goExprChildren r <*> goExprChildren i
            EBinOp _ op x y -> mkBinOp op <$> goExprChildren x <*> goExprChildren y
            ECmp _ op x y -> mkCmp op <$> goExprChildren x <*> goExprChildren y
            ESelect _ c t f -> mkSelect <$> goExprChildren c <*> goExprChildren t <*> goExprChildren f
            EIf _ c t f -> mkIf <$> goExprChildren c <*> goExprChildren t <*> goExprChildren f
            ELet _ v r b -> mkLet v <$> goExprChildren r <*> goExprChildren b
            ECast _ x -> mkCast <$> goExprChildren x
            EIndex _ n ix -> mkIndex <$> goNode n <*> goIxChildren ix
            EReduce _ mon s v body -> mkReduce mon s v <$> goExprChildren body
            EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprsChildren args
            EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> goExprChildren x
            EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIxChildren ix
            ERunSTScalar _ (STProgram stms res) -> mkRunSTScalar <$> (STProgram <$> mapM goSTChildren stms <*> goExprChildren res)
            EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> goIxChildren ix <*> goExprChildren body
            other -> pure other
          modify' (\st -> st {agExprs = Map.insert dig (CanonExprBox res) (agExprs st)})
          pure res

    goAccChildren :: (Typeable b) => AccumStmt k b -> State AlphaGlobal (AccumStmt k b)
    goAccChildren = \case
      AccumWrite ix e -> AccumWrite <$> goIxChildren ix <*> goExprChildren e
      AccumParFor s v body -> AccumParFor s v <$> mapM goAccChildren body
      AccumWhen c body -> AccumWhen <$> goExprChildren c <*> mapM goAccChildren body

    goSliceChildren :: STMTabSlice b -> State AlphaGlobal (STMTabSlice b)
    goSliceChildren s =
      STMTabSlice (smsTabId s)
        <$> goExprChildren (smsRowOff s)
        <*> goExprChildren (smsColOff s)
        <*> goExprChildren (smsRows s)
        <*> goExprChildren (smsCols s)
        <*> goExprChildren (smsRowStride s)
        <*> pure (smsOp s)

    goSTChildren :: STStmt -> State AlphaGlobal STStmt
    goSTChildren = \case
      STNewRef r e -> STNewRef r <$> goExprChildren e
      STWriteRef r e -> STWriteRef r <$> goExprChildren e
      STNewMTab t s n -> STNewMTab t s <$> goNode n
      STWriteMTab t s ix e -> STWriteMTab t s <$> goIxChildren ix <*> goExprChildren e
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> goIxChildren ix <*> goExprChildren e
      STFor s v body -> STFor s v <$> mapM goSTChildren body
      STWhile c body -> STWhile <$> goExprChildren c <*> mapM goSTChildren body
      STWhen c body -> STWhen <$> goExprChildren c <*> mapM goSTChildren body
      STParFor s v body -> STParFor s v <$> mapM goSTChildren body
      STReduce m s v body rid -> STReduce m s v <$> goExprChildren body <*> pure rid
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> goSliceChildren sA <*> goSliceChildren sB <*> goSliceChildren sC <*> pure tri

    remapSTOutSpecs :: IM.IntMap Int -> STOutSpecs os -> STOutSpecs os
    remapSTOutSpecs _ STONil = STONil
    remapSTOutSpecs mm (STOCons sh tid rest) =
      STOCons sh (IM.findWithDefault tid tid mm) (remapSTOutSpecs mm rest)

    isClosedPure :: Map.Map Digest Bool -> RawNode j b -> Bool
    isClosedPure cm n = Map.findWithDefault (nodeIsClosed n) (rawNodeDigest n) cm

    allocVar :: State LocalRenState Int
    allocVar = state (\st -> let v = lrNextVar st in (v, st {lrNextVar = v + 1}))

    allocRef :: State LocalRenState Int
    allocRef = state (\st -> let r = lrNextRef st in (r, st {lrNextRef = r + 1}))

    allocMTab :: State LocalRenState Int
    allocMTab = state (\st -> let t = lrNextMTab st in (t, st {lrNextMTab = t + 1}))

    withFreshExprMemo :: State LocalRenState r -> State LocalRenState r
    withFreshExprMemo act = do
      saved <- gets lrExprMemo
      modify' (\st -> st {lrExprMemo = Map.empty})
      res <- act
      modify' (\st -> st {lrExprMemo = saved})
      pure res

    renameLocalSTMulti :: Map.Map Digest Bool -> Int -> [STStmt] -> ([STStmt], IM.IntMap Int)
    renameLocalSTMulti cm base stms =
      evalState
        ( do
            (stms', _, mEnv) <- renSTBlock cm IM.empty IM.empty IM.empty IM.empty stms
            pure (stms', mEnv)
        )
        (LocalRenState base 0 0 Map.empty)

    renameLocalNode :: forall j b. (TensorScalar b) => Map.Map Digest Bool -> Int -> RawNode j b -> RawNode j b
    renameLocalNode cm base node0 =
      evalState (renNode cm IM.empty IM.empty IM.empty IM.empty node0) (LocalRenState base 0 0 Map.empty)

    renMonoid ::
      forall b.
      (TensorScalar b) =>
      Map.Map Digest Bool ->
      MonoidSpec b ->
      MonoidSpec b
    renMonoid cm mon =
      let empty' = evalState (renExpr cm IM.empty IM.empty IM.empty IM.empty (msEmpty mon)) (LocalRenState 0 0 0 Map.empty)
          scInit = IM.fromList [(msLhsVar mon, 0), (msRhsVar mon, 1)]
          comb' = evalState (renExpr cm IM.empty scInit IM.empty IM.empty (msCombine mon)) (LocalRenState 2 0 0 Map.empty)
       in mkMonoidSpecWithKind (msFastKind mon) empty' 0 1 comb'

    renNode ::
      forall j b.
      (TensorScalar b) =>
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      RawNode j b ->
      State LocalRenState (RawNode j b)
    renNode cm ixEnv scEnv rEnv mEnv = \case
      n@(NInput {}) -> pure n
      NFor _ s v body -> do
        v' <- allocVar
        body' <- withFreshExprMemo (renExpr cm (IM.insert v v' ixEnv) scEnv rEnv mEnv body)
        pure (mkFor s v' body')
      NReindex _ m inner ->
        if isClosedPure cm inner
          then pure (mkReindex m inner)
          else mkReindex m <$> renNode cm ixEnv scEnv rEnv mEnv inner
      NScatter _ cmMon si sj v dstIx valE -> do
        v' <- allocVar
        let ixEnv' = IM.insert v v' ixEnv
        (dstIx', valE') <- withFreshExprMemo $ do
          d' <- renIx cm ixEnv' scEnv rEnv mEnv dstIx
          e' <- renExpr cm ixEnv' scEnv rEnv mEnv valE
          pure (d', e')
        pure (mkScatter (renMonoid cm cmMon) si sj v' dstIx' valE')
      NRunAccum _ cmMon s (AccumProgram stms) ->
        mkRunAccum (renMonoid cm cmMon) s . AccumProgram <$> mapM (renAcc cm ixEnv scEnv rEnv mEnv) stms
      NRunST _ s (STProgram stms resId) -> do
        savedR <- gets lrNextRef
        savedM <- gets lrNextMTab
        modify' (\st -> st {lrNextRef = if IM.null rEnv then 0 else savedR, lrNextMTab = if IM.null mEnv then 0 else savedM})
        (stms', _, mEnv') <- withFreshExprMemo (renSTBlock cm ixEnv scEnv rEnv mEnv stms)
        let resId' = IM.findWithDefault resId resId mEnv'
        modify' (\st -> st {lrNextRef = savedR, lrNextMTab = savedM})
        pure (mkRunST s (STProgram stms' resId'))
      n@(NRunSTOut {}) -> pure n
      NScan _ s initE xs cv xv stepE -> do
        initE' <- renExpr cm ixEnv scEnv rEnv mEnv initE
        xs' <- if isClosedPure cm xs then pure xs else renNode cm ixEnv scEnv rEnv mEnv xs
        cv' <- allocVar
        xv' <- allocVar
        let scEnv' = IM.insert xv xv' (IM.insert cv cv' scEnv)
        stepE' <- withFreshExprMemo (renExpr cm ixEnv scEnv' rEnv mEnv stepE)
        pure (mkScan s initE' xs' cv' xv' stepE')
      NAssocScan _ m s xs ->
        let m' = renMonoid cm m
         in if isClosedPure cm xs
              then pure (mkAssocScan m' s xs)
              else mkAssocScan m' s <$> renNode cm ixEnv scEnv rEnv mEnv xs
      NContract _ sr spec -> do
        ops' <-
          mapM
            ( \(ContractOperand opN ls) ->
                if isClosedPure cm opN
                  then pure (ContractOperand opN ls)
                  else (`ContractOperand` ls) <$> renNode cm ixEnv scEnv rEnv mEnv opN
            )
            (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ call idx -> do
        args' <- renHNodes cm ixEnv scEnv rEnv mEnv (kcArgs call)
        pure (mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx)
      n@(NIterate {}) -> pure n
      NAnnotate _ attrs inner ->
        if isClosedPure cm inner
          then pure (mkAnnotateNode attrs inner)
          else mkAnnotateNode attrs <$> renNode cm ixEnv scEnv rEnv mEnv inner

    renHNodes ::
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      HNodeArgs specs ->
      State LocalRenState (HNodeArgs specs)
    renHNodes _ _ _ _ _ HNNil = pure HNNil
    renHNodes cm ixEnv scEnv rEnv mEnv (HNCons n rest) = do
      n' <- if isClosedPure cm n then pure n else renNode cm ixEnv scEnv rEnv mEnv n
      HNCons n' <$> renHNodes cm ixEnv scEnv rEnv mEnv rest

    renIx ::
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IxExpr k ->
      State LocalRenState (IxExpr k)
    renIx cm ixEnv scEnv rEnv mEnv = \case
      RIxVar v s -> pure (RIxVar (IM.findWithDefault v v ixEnv) s)
      c@(RIxConst {}) -> pure c
      RIxPair a b -> RIxPair <$> renIx cm ixEnv scEnv rEnv mEnv a <*> renIx cm ixEnv scEnv rEnv mEnv b
      RIxFst p -> RIxFst <$> renIx cm ixEnv scEnv rEnv mEnv p
      RIxSnd p -> RIxSnd <$> renIx cm ixEnv scEnv rEnv mEnv p
      RIxInL sb a -> RIxInL sb <$> renIx cm ixEnv scEnv rEnv mEnv a
      RIxInR sa b -> RIxInR sa <$> renIx cm ixEnv scEnv rEnv mEnv b
      RIxTag p a -> RIxTag p <$> renIx cm ixEnv scEnv rEnv mEnv a
      RIxUntag a -> RIxUntag <$> renIx cm ixEnv scEnv rEnv mEnv a
      RIxApplyIso iso a -> RIxApplyIso iso <$> renIx cm ixEnv scEnv rEnv mEnv a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> renIx cm ixEnv scEnv rEnv mEnv a
      RIxFromOrd s e -> RIxFromOrd s <$> renExpr cm ixEnv scEnv rEnv mEnv e

    renExpr ::
      forall b.
      (Typeable b) =>
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      RawExpr b ->
      State LocalRenState (RawExpr b)
    renExpr cm ixEnv scEnv rEnv mEnv expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . lrExprMemo)
      case mHit of
        Just (CanonExprBox (e' :: RawExpr b'))
          | Just Refl <- eqT @b @b' -> pure e'
        _ -> do
          res <- renExprWork cm ixEnv scEnv rEnv mEnv expr
          modify' (\st -> st {lrExprMemo = Map.insert dig (CanonExprBox res) (lrExprMemo st)})
          pure res

    renExprWork ::
      forall b.
      (Typeable b) =>
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      RawExpr b ->
      State LocalRenState (RawExpr b)
    renExprWork cm ixEnv scEnv rEnv mEnv = \case
      e@(ELit {}) -> pure e
      e@(EScalarVar _ v _) ->
        case IM.lookup v scEnv of
          Just v' -> pure (mkScalarVar v' (Text.pack ("v_" <> show v')))
          Nothing -> pure e
      EOrd _ ix -> mkOrd <$> renIx cm ixEnv scEnv rEnv mEnv ix
      e@(EShapeSize {}) -> pure e
      EUnOp _ op x -> mkUnOp op <$> renExpr cm ixEnv scEnv rEnv mEnv x
      ERealPart _ x -> mkRealPart <$> renExpr cm ixEnv scEnv rEnv mEnv x
      EImagPart _ x -> mkImagPart <$> renExpr cm ixEnv scEnv rEnv mEnv x
      EMkComplex _ r i -> mkMkComplex <$> renExpr cm ixEnv scEnv rEnv mEnv r <*> renExpr cm ixEnv scEnv rEnv mEnv i
      EBinOp _ op x y -> mkBinOp op <$> renExpr cm ixEnv scEnv rEnv mEnv x <*> renExpr cm ixEnv scEnv rEnv mEnv y
      ECmp _ op x y -> mkCmp op <$> renExpr cm ixEnv scEnv rEnv mEnv x <*> renExpr cm ixEnv scEnv rEnv mEnv y
      ESelect _ c t f ->
        mkSelect
          <$> renExpr cm ixEnv scEnv rEnv mEnv c
          <*> renExpr cm ixEnv scEnv rEnv mEnv t
          <*> renExpr cm ixEnv scEnv rEnv mEnv f
      EIf _ c t f ->
        mkIf
          <$> renExpr cm ixEnv scEnv rEnv mEnv c
          <*> renExpr cm ixEnv scEnv rEnv mEnv t
          <*> renExpr cm ixEnv scEnv rEnv mEnv f
      ELet _ v rhs body -> do
        rhs' <- renExpr cm ixEnv scEnv rEnv mEnv rhs
        v' <- allocVar
        body' <- withFreshExprMemo (renExpr cm ixEnv (IM.insert v v' scEnv) rEnv mEnv body)
        pure (mkLet v' rhs' body')
      ECast _ x -> mkCast <$> renExpr cm ixEnv scEnv rEnv mEnv x
      EIndex _ n ix -> do
        n' <- if isClosedPure cm n then pure n else renNode cm ixEnv scEnv rEnv mEnv n
        ix' <- renIx cm ixEnv scEnv rEnv mEnv ix
        pure (mkIndex n' ix')
      EReduce _ mon s v body -> do
        v' <- allocVar
        body' <- withFreshExprMemo (renExpr cm (IM.insert v v' ixEnv) scEnv rEnv mEnv body)
        pure (mkReduce (renMonoid cm mon) s v' body')
      EScalarPrim _ spec args -> mkScalarPrim spec <$> renHExprs cm ixEnv scEnv rEnv mEnv args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> renExpr cm ixEnv scEnv rEnv mEnv x
      EReadSTRef _ rid -> pure (mkReadSTRef (IM.findWithDefault rid rid rEnv))
      EReadMTab _ tid s ix -> mkReadMTab (IM.findWithDefault tid tid mEnv) s <$> renIx cm ixEnv scEnv rEnv mEnv ix
      ERunSTScalar _ (STProgram stms resE) -> do
        savedR <- gets lrNextRef
        savedM <- gets lrNextMTab
        modify' (\st -> st {lrNextRef = if IM.null rEnv then 0 else savedR, lrNextMTab = if IM.null mEnv then 0 else savedM})
        (stms', resE') <- withFreshExprMemo $ do
          (stms1, rEnv', mEnv') <- renSTBlock cm ixEnv scEnv rEnv mEnv stms
          resE1 <- renExpr cm ixEnv scEnv rEnv' mEnv' resE
          pure (stms1, resE1)
        modify' (\st -> st {lrNextRef = savedR, lrNextMTab = savedM})
        pure (mkRunSTScalar (STProgram stms' resE'))
      EGuardedAffine _ aff ix dv body -> do
        ix' <- renIx cm ixEnv scEnv rEnv mEnv ix
        dv' <- allocVar
        body' <- withFreshExprMemo (renExpr cm (IM.insert dv dv' ixEnv) scEnv rEnv mEnv body)
        pure (mkGuardedAffine aff ix' dv' body')

    renHExprs ::
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      HExprArgs ts ->
      State LocalRenState (HExprArgs ts)
    renHExprs _ _ _ _ _ HANil = pure HANil
    renHExprs cm ixEnv scEnv rEnv mEnv (HACons e rest) =
      HACons <$> renExpr cm ixEnv scEnv rEnv mEnv e <*> renHExprs cm ixEnv scEnv rEnv mEnv rest

    renAcc ::
      (Typeable b) =>
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      AccumStmt k b ->
      State LocalRenState (AccumStmt k b)
    renAcc cm ixEnv scEnv rEnv mEnv = \case
      AccumWrite ix e -> AccumWrite <$> renIx cm ixEnv scEnv rEnv mEnv ix <*> renExpr cm ixEnv scEnv rEnv mEnv e
      AccumParFor s v body -> do
        v' <- allocVar
        AccumParFor s v' <$> withFreshExprMemo (mapM (renAcc cm (IM.insert v v' ixEnv) scEnv rEnv mEnv) body)
      AccumWhen c body ->
        AccumWhen <$> renExpr cm ixEnv scEnv rEnv mEnv c <*> mapM (renAcc cm ixEnv scEnv rEnv mEnv) body

    renSlice ::
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      STMTabSlice b ->
      State LocalRenState (STMTabSlice b)
    renSlice cm ixEnv scEnv rEnv mEnv s =
      STMTabSlice (IM.findWithDefault (smsTabId s) (smsTabId s) mEnv)
        <$> renExpr cm ixEnv scEnv rEnv mEnv (smsRowOff s)
        <*> renExpr cm ixEnv scEnv rEnv mEnv (smsColOff s)
        <*> renExpr cm ixEnv scEnv rEnv mEnv (smsRows s)
        <*> renExpr cm ixEnv scEnv rEnv mEnv (smsCols s)
        <*> renExpr cm ixEnv scEnv rEnv mEnv (smsRowStride s)
        <*> pure (smsOp s)

    renSTBlock ::
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      [STStmt] ->
      State LocalRenState ([STStmt], IM.IntMap Int, IM.IntMap Int)
    renSTBlock _ _ _ rEnv mEnv [] = pure ([], rEnv, mEnv)
    renSTBlock cm ixEnv scEnv rEnv mEnv (stm : rest) = do
      (stm', rEnv1, mEnv1) <- renSTStmt cm ixEnv scEnv rEnv mEnv stm
      (rest', rEnv2, mEnv2) <- renSTBlock cm ixEnv scEnv rEnv1 mEnv1 rest
      pure (stm' : rest', rEnv2, mEnv2)

    renSTStmt ::
      Map.Map Digest Bool ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      IM.IntMap Int ->
      STStmt ->
      State LocalRenState (STStmt, IM.IntMap Int, IM.IntMap Int)
    renSTStmt cm ixEnv scEnv rEnv mEnv = \case
      STNewRef r e -> do
        e' <- renExpr cm ixEnv scEnv rEnv mEnv e
        r' <- allocRef
        modify' (\st -> st {lrExprMemo = Map.empty})
        pure (STNewRef r' e', IM.insert r r' rEnv, mEnv)
      STWriteRef r e -> do
        e' <- renExpr cm ixEnv scEnv rEnv mEnv e
        pure (STWriteRef (IM.findWithDefault r r rEnv) e', rEnv, mEnv)
      STNewMTab t s n -> do
        n' <- if isClosedPure cm n then pure n else renNode cm ixEnv scEnv rEnv mEnv n
        t' <- allocMTab
        modify' (\st -> st {lrExprMemo = Map.empty})
        pure (STNewMTab t' s n', rEnv, IM.insert t t' mEnv)
      STWriteMTab t s ix e -> do
        ix' <- renIx cm ixEnv scEnv rEnv mEnv ix
        e' <- renExpr cm ixEnv scEnv rEnv mEnv e
        pure (STWriteMTab (IM.findWithDefault t t mEnv) s ix' e', rEnv, mEnv)
      STAtomicAddMTab t s ix e -> do
        ix' <- renIx cm ixEnv scEnv rEnv mEnv ix
        e' <- renExpr cm ixEnv scEnv rEnv mEnv e
        pure (STAtomicAddMTab (IM.findWithDefault t t mEnv) s ix' e', rEnv, mEnv)
      STFor s v body -> do
        v' <- allocVar
        (body', _, _) <- withFreshExprMemo (renSTBlock cm (IM.insert v v' ixEnv) scEnv rEnv mEnv body)
        pure (STFor s v' body', rEnv, mEnv)
      STWhile c body -> do
        c' <- renExpr cm ixEnv scEnv rEnv mEnv c
        (body', _, _) <- withFreshExprMemo (renSTBlock cm ixEnv scEnv rEnv mEnv body)
        pure (STWhile c' body', rEnv, mEnv)
      STWhen c body -> do
        c' <- renExpr cm ixEnv scEnv rEnv mEnv c
        (body', _, _) <- withFreshExprMemo (renSTBlock cm ixEnv scEnv rEnv mEnv body)
        pure (STWhen c' body', rEnv, mEnv)
      STParFor s v body -> do
        v' <- allocVar
        (body', _, _) <- withFreshExprMemo (renSTBlock cm (IM.insert v v' ixEnv) scEnv rEnv mEnv body)
        pure (STParFor s v' body', rEnv, mEnv)
      STReduce m s v body rid -> do
        v' <- allocVar
        body' <- withFreshExprMemo (renExpr cm (IM.insert v v' ixEnv) scEnv rEnv mEnv body)
        pure (STReduce (renMonoid cm m) s v' body' (IM.findWithDefault rid rid rEnv), rEnv, mEnv)
      STContractUpdate sr mode sA sB sC tri -> do
        sA' <- renSlice cm ixEnv scEnv rEnv mEnv sA
        sB' <- renSlice cm ixEnv scEnv rEnv mEnv sB
        sC' <- renSlice cm ixEnv scEnv rEnv mEnv sC
        pure (STContractUpdate sr mode sA' sB' sC' tri, rEnv, mEnv)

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
      STAtomicAddMTab _ _ ix e -> orM (goIx ix) (goE e)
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
  STAtomicAddMTab _ _ ix e -> mergeFV <$> freeVarsIxM ix <*> freeVarsExprM e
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
      STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> goIx mTarget ixRen scRen ix <*> go mTarget ixRen scRen e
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

--------------------------------------------------------------------------------
-- 5. Scoped-Node Lifting & Local-STRef Inlining (P3.3, P3.4, P3.5)
--------------------------------------------------------------------------------

data SomeSIxLift where
  SomeSIxLift :: !(SIx i) -> SomeSIxLift

-- | Lift any non-closed nested 'RawNode's (e.g., 'NAssocScan', 'NScan',
-- 'checkpointScanIx', 'NFor', 'NReindex', 'NAnnotate' capturing an enclosing
-- 'NFor' index variable) into closed batched nodes, and β-inline any 'NFor'
-- inside 'ERunSTScalar'/'NRunST' that captures local 'EReadSTRef'/'EReadMTab'.
liftScopedNodesMulti :: [SomeRawNode] -> [SomeRawNode]
liftScopedNodesMulti = map (\(SomeRawNode n) -> SomeRawNode (liftScopedNodes n))

liftScopedNodes :: forall i a. (TensorScalar a) => RawNode i a -> RawNode i a
liftScopedNodes root0
  | not (needsLiftOrInline root0) = root0
  | otherwise =
      let root1 = evalState (inlineSTRefNodesNodeM root0) Map.empty
       in if nodeIsClosed root1 && not (nodeHasScopedChild root1)
            then root1
            else evalState (liftNodeM [] root1) Map.empty
  where
    -- Strictly O(|V|+|E|) memoized check: True iff any EIndex in the DAG targets
    -- a non-closed node (P3.3/P3.4) or a node capturing local STRef/MTab (P3.5).
    needsLiftOrInline :: forall j b. RawNode j b -> Bool
    needsLiftOrInline rootN = evalState (chkN rootN) (Set.empty, Set.empty)
      where
        chkN :: forall k c. RawNode k c -> State (Set.Set Digest, Set.Set Digest) Bool
        chkN n = do
          let d = rawNodeDigest n
          seen <- gets (Set.member d . fst)
          if seen
            then pure False
            else do
              modify' (\(ns, es) -> (Set.insert d ns, es))
              case n of
                NInput {} -> pure False
                NFor _ _ _ body -> chkE body
                NReindex _ _ inner -> chkN inner
                NScatter _ _ _ _ _ ix val -> (||) <$> chkIx ix <*> chkE val
                NRunAccum _ _ _ (AccumProgram stms) -> chkAcc stms
                NRunST _ _ (STProgram stms _) -> chkST stms
                NRunSTOut _ call _ -> chkST (smcStmts call)
                NScan _ _ initE xs _ _ stepE -> do
                  a <- chkE initE
                  if a then pure True else do b <- chkN xs; if b then pure True else chkE stepE
                NAssocScan _ _ _ xs -> chkN xs
                NContract _ _ spec -> chkOps (csOperands spec)
                NKernelPrim _ call _ -> chkHN (kcArgs call)
                NIterate _ _ ctxs _ _ initN stepBody -> do
                  a <- chkHN ctxs
                  if a then pure True else do b <- chkN initN; if b then pure True else chkN stepBody
                NAnnotate _ _ inner -> chkN inner
        chkOps [] = pure False
        chkOps (ContractOperand op _ : rs) = do b <- chkN op; if b then pure True else chkOps rs
        chkHN :: HNodeArgs ts -> State (Set.Set Digest, Set.Set Digest) Bool
        chkHN HNNil = pure False
        chkHN (HNCons x rs) = do b <- chkN x; if b then pure True else chkHN rs
        chkAcc :: forall k c. [AccumStmt k c] -> State (Set.Set Digest, Set.Set Digest) Bool
        chkAcc [] = pure False
        chkAcc (s : ss) = do
          b <- case s of
            AccumWrite ix v -> (||) <$> chkIx ix <*> chkE v
            AccumParFor _ _ bd -> chkAcc bd
            AccumWhen c bd -> (||) <$> chkE c <*> chkAcc bd
          if b then pure True else chkAcc ss
        chkST :: [STStmt] -> State (Set.Set Digest, Set.Set Digest) Bool
        chkST [] = pure False
        chkST (s : ss) = do
          b <- case s of
            STNewRef _ e -> chkE e
            STWriteRef _ e -> chkE e
            STNewMTab _ _ initN -> chkN initN
            STWriteMTab _ _ ix e -> (||) <$> chkIx ix <*> chkE e
            STAtomicAddMTab _ _ ix e -> (||) <$> chkIx ix <*> chkE e
            STFor _ _ bd -> chkST bd
            STParFor _ _ bd -> chkST bd
            STWhile c bd -> (||) <$> chkE c <*> chkST bd
            STWhen c bd -> (||) <$> chkE c <*> chkST bd
            STReduce _ _ _ bd _ -> chkE bd
            STContractUpdate _ _ sA sB sC _ ->
              chkEs (concatMap (\sl -> [smsRowOff sl, smsColOff sl, smsRows sl, smsCols sl, smsRowStride sl]) [sA, sB, sC])
          if b then pure True else chkST ss
        chkEs [] = pure False
        chkEs (e : rs) = do b <- chkE e; if b then pure True else chkEs rs
        chkIx :: IxExpr k -> State (Set.Set Digest, Set.Set Digest) Bool
        chkIx = \case
          RIxPair a b -> (||) <$> chkIx a <*> chkIx b
          RIxFst p -> chkIx p
          RIxSnd p -> chkIx p
          RIxInL _ a -> chkIx a
          RIxInR _ b -> chkIx b
          RIxTag _ a -> chkIx a
          RIxUntag a -> chkIx a
          RIxApplyIso _ a -> chkIx a
          RIxApplyPrism _ a -> chkIx a
          RIxFromOrd _ e -> chkE e
          _ -> pure False
        chkH :: HExprArgs ts -> State (Set.Set Digest, Set.Set Digest) Bool
        chkH HANil = pure False
        chkH (HACons e rs) = do b <- chkE e; if b then pure True else chkH rs
        chkE :: forall c. RawExpr c -> State (Set.Set Digest, Set.Set Digest) Bool
        chkE e = do
          let d = rawExprDigest e
          seen <- gets (Set.member d . snd)
          if seen
            then pure False
            else do
              modify' (\(ns, es) -> (ns, Set.insert d es))
              case e of
                EIndex _ target ix ->
                  if not (nodeIsClosed target) || nodeUsesLocalST target
                    then pure True
                    else do b <- chkIx ix; if b then pure True else chkN target
                EOrd _ ix -> chkIx ix
                EUnOp _ _ x -> chkE x
                EBinOp _ _ x y -> do b <- chkE x; if b then pure True else chkE y
                ECmp _ _ x y -> do b <- chkE x; if b then pure True else chkE y
                ESelect _ c t f -> do b1 <- chkE c; if b1 then pure True else do b2 <- chkE t; if b2 then pure True else chkE f
                EIf _ c t f -> do b1 <- chkE c; if b1 then pure True else do b2 <- chkE t; if b2 then pure True else chkE f
                ELet _ _ r b -> do b1 <- chkE r; if b1 then pure True else chkE b
                ECast _ x -> chkE x
                ERealPart _ x -> chkE x
                EImagPart _ x -> chkE x
                EMkComplex _ r i -> do b <- chkE r; if b then pure True else chkE i
                EReduce _ _ _ _ b -> chkE b
                EScalarPrim _ _ args -> chkH args
                EAnnotate _ _ x -> chkE x
                EReadMTab _ _ _ ix -> chkIx ix
                ERunSTScalar _ (STProgram stms res) -> do b <- chkST stms; if b then pure True else chkE res
                EGuardedAffine _ _ ix _ b -> do b1 <- chkIx ix; if b1 then pure True else chkE b
                _ -> pure False

    -- Fast check: does any NFor body contain an EIndex of a non-closed node
    -- (or any ERunSTScalar/NRunST containing an EIndex of an STRef-using node)?
    nodeHasScopedChild :: forall j b. RawNode j b -> Bool
    nodeHasScopedChild rootN = evalState (goN IS.empty rootN) Set.empty
      where
        goN :: forall k c. IS.IntSet -> RawNode k c -> State (Set.Set Digest) Bool
        goN scope n = do
          let d = rawNodeDigest n
          seen <- gets (Set.member d)
          if seen
            then pure False
            else do
              modify' (Set.insert d)
              case n of
                NInput {} -> pure False
                NFor _ _ v body -> goE (IS.insert v scope) body
                NReindex _ _ inner -> goN scope inner
                NScatter _ _ _ _ v ix val -> (||) <$> goIx (IS.insert v scope) ix <*> goE (IS.insert v scope) val
                NRunAccum _ _ _ (AccumProgram stms) -> goAcc scope stms
                NRunST _ _ (STProgram stms _) -> goST scope stms
                NRunSTOut _ call _ -> goST scope (smcStmts call)
                NScan _ _ initE xs _ _ stepE -> do
                  a <- goE scope initE
                  b <- goN scope xs
                  c <- goE scope stepE
                  pure (a || b || c)
                NAssocScan _ _ _ xs -> goN scope xs
                NContract _ _ spec -> or <$> mapM (\(ContractOperand op _) -> goN scope op) (csOperands spec)
                NKernelPrim _ call _ -> goHN scope (kcArgs call)
                NIterate _ _ ctxs _ _ initN stepBody -> do
                  a <- goHN scope ctxs
                  b <- goN scope initN
                  c <- goN IS.empty stepBody
                  pure (a || b || c)
                NAnnotate _ _ inner -> goN scope inner
        goHN :: IS.IntSet -> HNodeArgs ts -> State (Set.Set Digest) Bool
        goHN _ HNNil = pure False
        goHN scope (HNCons x rest) = (||) <$> goN scope x <*> goHN scope rest
        goAcc :: forall k c. IS.IntSet -> [AccumStmt k c] -> State (Set.Set Digest) Bool
        goAcc _ [] = pure False
        goAcc scope (s : ss) = do
          b1 <- case s of
            AccumWrite ix v -> (||) <$> goIx scope ix <*> goE scope v
            AccumParFor _ v b -> goAcc (IS.insert v scope) b
            AccumWhen c b -> (||) <$> goE scope c <*> goAcc scope b
          if b1 then pure True else goAcc scope ss
        goST :: IS.IntSet -> [STStmt] -> State (Set.Set Digest) Bool
        goST _ [] = pure False
        goST scope (s : ss) = do
          b1 <- case s of
            STNewRef _ e -> goE scope e
            STWriteRef _ e -> goE scope e
            STNewMTab _ _ initN -> goN scope initN
            STWriteMTab _ _ ix e -> (||) <$> goIx scope ix <*> goE scope e
            STAtomicAddMTab _ _ ix e -> (||) <$> goIx scope ix <*> goE scope e
            STFor _ v b -> goST (IS.insert v scope) b
            STParFor _ v b -> goST (IS.insert v scope) b
            STWhile c b -> (||) <$> goE scope c <*> goST scope b
            STWhen c b -> (||) <$> goE scope c <*> goST scope b
            STReduce _ _ v b _ -> goE (IS.insert v scope) b
            STContractUpdate _ _ sA sB sC _ ->
              or <$> mapM (goE scope) (concatMap sliceEs [sA, sB, sC])
          if b1 then pure True else goST scope ss
        sliceEs :: STMTabSlice c -> [RawExpr Int64]
        sliceEs s = [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]
        goIx :: IS.IntSet -> IxExpr k -> State (Set.Set Digest) Bool
        goIx scope = \case
          RIxPair a b -> (||) <$> goIx scope a <*> goIx scope b
          RIxFst p -> goIx scope p
          RIxSnd p -> goIx scope p
          RIxInL _ a -> goIx scope a
          RIxInR _ b -> goIx scope b
          RIxTag _ a -> goIx scope a
          RIxUntag a -> goIx scope a
          RIxApplyIso _ a -> goIx scope a
          RIxApplyPrism _ a -> goIx scope a
          RIxFromOrd _ e -> goE scope e
          _ -> pure False
        goH :: IS.IntSet -> HExprArgs ts -> State (Set.Set Digest) Bool
        goH _ HANil = pure False
        goH scope (HACons e r) = (||) <$> goE scope e <*> goH scope r
        goE :: forall c. IS.IntSet -> RawExpr c -> State (Set.Set Digest) Bool
        goE scope = \case
          EIndex _ target ix ->
            if not (IS.null scope) && not (IS.disjoint scope (freeIxVarsNode target))
              then pure True
              else (||) <$> goIx scope ix <*> goN scope target
          EOrd _ ix -> goIx scope ix
          EUnOp _ _ x -> goE scope x
          EBinOp _ _ x y -> (||) <$> goE scope x <*> goE scope y
          ECmp _ _ x y -> (||) <$> goE scope x <*> goE scope y
          ESelect _ c t f -> do a <- goE scope c; b <- goE scope t; d <- goE scope f; pure (a || b || d)
          EIf _ c t f -> do a <- goE scope c; b <- goE scope t; d <- goE scope f; pure (a || b || d)
          ELet _ _ r b -> (||) <$> goE scope r <*> goE scope b
          ECast _ x -> goE scope x
          ERealPart _ x -> goE scope x
          EImagPart _ x -> goE scope x
          EMkComplex _ r i -> (||) <$> goE scope r <*> goE scope i
          EReduce _ _ _ rv b -> goE (IS.insert rv scope) b
          EScalarPrim _ _ args -> goH scope args
          EAnnotate _ _ x -> goE scope x
          ERunSTScalar _ (STProgram stms res) -> (||) <$> goST scope stms <*> goE scope res
          EGuardedAffine _ _ ix dv b -> (||) <$> goIx scope ix <*> goE (IS.insert dv scope) b
          _ -> pure False

    -- Free index variables in an expression / node
    freeIxVarsIx :: IxExpr k -> IS.IntSet
    freeIxVarsIx = \case
      RIxVar v _ -> IS.singleton v
      RIxConst {} -> IS.empty
      RIxPair a b -> freeIxVarsIx a <> freeIxVarsIx b
      RIxFst p -> freeIxVarsIx p
      RIxSnd p -> freeIxVarsIx p
      RIxInL _ a -> freeIxVarsIx a
      RIxInR _ b -> freeIxVarsIx b
      RIxTag _ a -> freeIxVarsIx a
      RIxUntag a -> freeIxVarsIx a
      RIxApplyIso _ a -> freeIxVarsIx a
      RIxApplyPrism _ a -> freeIxVarsIx a
      RIxFromOrd _ e -> freeIxVarsExpr e

    freeIxVarsH :: HExprArgs ts -> IS.IntSet
    freeIxVarsH HANil = IS.empty
    freeIxVarsH (HACons e r) = freeIxVarsExpr e <> freeIxVarsH r

    freeIxVarsExpr :: forall c. RawExpr c -> IS.IntSet
    freeIxVarsExpr = \case
      EOrd _ ix -> freeIxVarsIx ix
      EUnOp _ _ x -> freeIxVarsExpr x
      EBinOp _ _ x y -> freeIxVarsExpr x <> freeIxVarsExpr y
      ECmp _ _ x y -> freeIxVarsExpr x <> freeIxVarsExpr y
      ESelect _ c t f -> freeIxVarsExpr c <> freeIxVarsExpr t <> freeIxVarsExpr f
      EIf _ c t f -> freeIxVarsExpr c <> freeIxVarsExpr t <> freeIxVarsExpr f
      ELet _ _ r b -> freeIxVarsExpr r <> freeIxVarsExpr b
      ECast _ x -> freeIxVarsExpr x
      ERealPart _ x -> freeIxVarsExpr x
      EImagPart _ x -> freeIxVarsExpr x
      EMkComplex _ r i -> freeIxVarsExpr r <> freeIxVarsExpr i
      EIndex _ target ix -> freeIxVarsNode target <> freeIxVarsIx ix
      EReduce _ _ _ rv b -> IS.delete rv (freeIxVarsExpr b)
      EScalarPrim _ _ args -> freeIxVarsH args
      EAnnotate _ _ x -> freeIxVarsExpr x
      EReadMTab _ _ _ ix -> freeIxVarsIx ix
      ERunSTScalar _ (STProgram stms res) -> freeIxVarsST stms <> freeIxVarsExpr res
      EGuardedAffine _ _ ix dv b -> freeIxVarsIx ix <> IS.delete dv (freeIxVarsExpr b)
      _ -> IS.empty

    freeIxVarsST :: [STStmt] -> IS.IntSet
    freeIxVarsST = foldMap $ \case
      STNewRef _ e -> freeIxVarsExpr e
      STWriteRef _ e -> freeIxVarsExpr e
      STNewMTab _ _ n -> freeIxVarsNode n
      STWriteMTab _ _ ix e -> freeIxVarsIx ix <> freeIxVarsExpr e
      STAtomicAddMTab _ _ ix e -> freeIxVarsIx ix <> freeIxVarsExpr e
      STFor _ v b -> IS.delete v (freeIxVarsST b)
      STParFor _ v b -> IS.delete v (freeIxVarsST b)
      STWhile c b -> freeIxVarsExpr c <> freeIxVarsST b
      STWhen c b -> freeIxVarsExpr c <> freeIxVarsST b
      STReduce _ _ v b _ -> IS.delete v (freeIxVarsExpr b)
      STContractUpdate _ _ sA sB sC _ ->
        foldMap (\s -> freeIxVarsExpr (smsRowOff s) <> freeIxVarsExpr (smsColOff s) <> freeIxVarsExpr (smsRows s) <> freeIxVarsExpr (smsCols s) <> freeIxVarsExpr (smsRowStride s)) [sA, sB, sC]

    freeIxVarsAcc :: forall k c. [AccumStmt k c] -> IS.IntSet
    freeIxVarsAcc = foldMap $ \case
      AccumWrite ix e -> freeIxVarsIx ix <> freeIxVarsExpr e
      AccumParFor _ v b -> IS.delete v (freeIxVarsAcc b)
      AccumWhen c b -> freeIxVarsExpr c <> freeIxVarsAcc b

    freeIxVarsHN :: HNodeArgs ts -> IS.IntSet
    freeIxVarsHN HNNil = IS.empty
    freeIxVarsHN (HNCons n r) = freeIxVarsNode n <> freeIxVarsHN r

    freeIxVarsNode :: forall j b. RawNode j b -> IS.IntSet
    freeIxVarsNode = \case
      NInput {} -> IS.empty
      NFor _ _ v body -> IS.delete v (freeIxVarsExpr body)
      NReindex _ _ inner -> freeIxVarsNode inner
      NScatter _ _ _ _ v ix val -> IS.delete v (freeIxVarsIx ix <> freeIxVarsExpr val)
      NRunAccum _ _ _ (AccumProgram stms) -> freeIxVarsAcc stms
      NRunST _ _ (STProgram stms _) -> freeIxVarsST stms
      NRunSTOut _ call _ -> freeIxVarsST (smcStmts call)
      NScan _ _ initE xs _ _ stepE -> freeIxVarsExpr initE <> freeIxVarsNode xs <> freeIxVarsExpr stepE
      NAssocScan _ _ _ xs -> freeIxVarsNode xs
      NContract _ _ spec -> foldMap (\(ContractOperand op _) -> freeIxVarsNode op) (csOperands spec)
      NKernelPrim _ call _ -> freeIxVarsHN (kcArgs call)
      NIterate _ _ ctxs _ _ initN _ -> freeIxVarsHN ctxs <> freeIxVarsNode initN
      NAnnotate _ _ inner -> freeIxVarsNode inner

    -- Check whether a node / expr references local STRef or MTab reads (P3.5), memoized O(|V|)
    exprUsesLocalST :: forall c. RawExpr c -> Bool
    exprUsesLocalST rootE = evalState (goE rootE) (Set.empty, Set.empty)
      where
        goE :: forall d. RawExpr d -> State (Set.Set Digest, Set.Set Digest) Bool
        goE e = do
          let d = rawExprDigest e
          seen <- gets (Set.member d . snd)
          if seen
            then pure False
            else do
              modify' (\(ns, es) -> (ns, Set.insert d es))
              case e of
                EReadSTRef {} -> pure True
                EReadMTab {} -> pure True
                EOrd _ ix -> goIx ix
                EUnOp _ _ x -> goE x
                EBinOp _ _ x y -> do b <- goE x; if b then pure True else goE y
                ECmp _ _ x y -> do b <- goE x; if b then pure True else goE y
                ESelect _ c t f -> do b1 <- goE c; if b1 then pure True else do b2 <- goE t; if b2 then pure True else goE f
                EIf _ c t f -> do b1 <- goE c; if b1 then pure True else do b2 <- goE t; if b2 then pure True else goE f
                ELet _ _ r b -> do b1 <- goE r; if b1 then pure True else goE b
                ECast _ x -> goE x
                ERealPart _ x -> goE x
                EImagPart _ x -> goE x
                EMkComplex _ r i -> do b <- goE r; if b then pure True else goE i
                EIndex _ target ix -> do b <- goIx ix; if b then pure True else goN target
                EReduce _ _ _ _ b -> goE b
                EScalarPrim _ _ args -> goH args
                EAnnotate _ _ x -> goE x
                ERunSTScalar {} -> pure False
                EGuardedAffine _ _ ix _ b -> do b1 <- goIx ix; if b1 then pure True else goE b
                _ -> pure False
        goH :: HExprArgs ts -> State (Set.Set Digest, Set.Set Digest) Bool
        goH HANil = pure False
        goH (HACons e r) = do b <- goE e; if b then pure True else goH r
        goIx :: IxExpr k -> State (Set.Set Digest, Set.Set Digest) Bool
        goIx = \case
          RIxPair a b -> do b1 <- goIx a; if b1 then pure True else goIx b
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
        goN :: forall k c'. RawNode k c' -> State (Set.Set Digest, Set.Set Digest) Bool
        goN n = do
          let d = rawNodeDigest n
          seen <- gets (Set.member d . fst)
          if seen
            then pure False
            else do
              modify' (\(ns, es) -> (Set.insert d ns, es))
              case n of
                NFor _ _ _ body -> goE body
                NReindex _ _ inner -> goN inner
                NAnnotate _ _ inner -> goN inner
                _ -> pure False
    nodeUsesLocalST :: forall j b. RawNode j b -> Bool
    nodeUsesLocalST = \case
      NFor _ _ _ body -> exprUsesLocalST body
      NReindex _ _ inner -> nodeUsesLocalST inner
      NAnnotate _ _ inner -> nodeUsesLocalST inner
      _ -> False

    -- P3.5: Memoized O(|V|+|E|) pass forcing β-inlining of any EIndex whose target
    -- NFor/NReindex/NAnnotate captures EReadSTRef or EReadMTab.
    inlineSTRefNodesNodeM :: forall j b. (TensorScalar b) => RawNode j b -> State (Map.Map Digest FusedNodeBox) (RawNode j b)
    inlineSTRefNodesNodeM node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just (FusedNodeBox sh' (n' :: RawNode j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- case node of
            n@(NInput {}) -> pure n
            NFor _ sh v body -> mkFor sh v <$> inlineSTRefNodesExprM body
            NReindex _ morph inner -> mkReindex morph <$> inlineSTRefNodesNodeM inner
            NScatter _ cm si sj v ix val -> mkScatter cm si sj v <$> inlineSTRefNodesIxM ix <*> inlineSTRefNodesExprM val
            NRunAccum _ cm sh (AccumProgram stms) -> mkRunAccum cm sh . AccumProgram <$> mapM inlineSTRefNodesAccM stms
            NRunST _ sh (STProgram stms outId) -> mkRunST sh . (`STProgram` outId) <$> mapM inlineSTRefNodesSTM stms
            NRunSTOut _ call outIdx -> do
              stms' <- mapM inlineSTRefNodesSTM (smcStmts call)
              pure (mkRunSTOut (mkSTMultiCall stms' (smcOuts call)) outIdx)
            NScan _ sh initE xs cVar xVar stepE ->
              mkScan sh <$> inlineSTRefNodesExprM initE <*> inlineSTRefNodesNodeM xs <*> pure cVar <*> pure xVar <*> inlineSTRefNodesExprM stepE
            NAssocScan _ mon sh xs -> mkAssocScan mon sh <$> inlineSTRefNodesNodeM xs
            NContract _ sr spec -> do
              ops' <- mapM (\(ContractOperand op ls) -> (\op' -> ContractOperand op' ls) <$> inlineSTRefNodesNodeM op) (csOperands spec)
              pure (mkContract sr spec {csOperands = ops'})
            NKernelPrim _ call outIdx -> do
              args' <- inlineSTRefNodesHNM (kcArgs call)
              pure (mkKernelPrimOut (mkKernelCall (kcSpec call) args') outIdx)
            NIterate _ steps ctxs st diag initN stepBody ->
              mkIterate steps <$> inlineSTRefNodesHNM ctxs <*> pure st <*> pure diag <*> inlineSTRefNodesNodeM initN <*> inlineSTRefNodesNodeM stepBody
            NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> inlineSTRefNodesNodeM inner
          modify' (Map.insert dig (FusedNodeBox sh0 res))
          pure res

    inlineSTRefNodesHNM :: HNodeArgs ts -> State (Map.Map Digest FusedNodeBox) (HNodeArgs ts)
    inlineSTRefNodesHNM HNNil = pure HNNil
    inlineSTRefNodesHNM (HNCons n r) = HNCons <$> inlineSTRefNodesNodeM n <*> inlineSTRefNodesHNM r

    inlineSTRefNodesAccM :: forall k c. (TensorScalar c) => AccumStmt k c -> State (Map.Map Digest FusedNodeBox) (AccumStmt k c)
    inlineSTRefNodesAccM = \case
      AccumWrite ix v -> AccumWrite <$> inlineSTRefNodesIxM ix <*> inlineSTRefNodesExprM v
      AccumParFor sh v b -> AccumParFor sh v <$> mapM inlineSTRefNodesAccM b
      AccumWhen c b -> AccumWhen <$> inlineSTRefNodesExprM c <*> mapM inlineSTRefNodesAccM b

    inlineSTRefNodesSTM :: STStmt -> State (Map.Map Digest FusedNodeBox) STStmt
    inlineSTRefNodesSTM = \case
      STNewRef r e -> STNewRef r <$> inlineSTRefNodesExprM e
      STWriteRef r e -> STWriteRef r <$> inlineSTRefNodesExprM e
      STNewMTab t sh n -> STNewMTab t sh <$> inlineSTRefNodesNodeM n
      STWriteMTab t sh ix e -> STWriteMTab t sh <$> inlineSTRefNodesIxM ix <*> inlineSTRefNodesExprM e
      STAtomicAddMTab t sh ix e -> STAtomicAddMTab t sh <$> inlineSTRefNodesIxM ix <*> inlineSTRefNodesExprM e
      STFor sh v b -> STFor sh v <$> mapM inlineSTRefNodesSTM b
      STParFor sh v b -> STParFor sh v <$> mapM inlineSTRefNodesSTM b
      STWhile c b -> STWhile <$> inlineSTRefNodesExprM c <*> mapM inlineSTRefNodesSTM b
      STWhen c b -> STWhen <$> inlineSTRefNodesExprM c <*> mapM inlineSTRefNodesSTM b
      STReduce m sh v b r -> STReduce m sh v <$> inlineSTRefNodesExprM b <*> pure r
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> inlineSlice sA <*> inlineSlice sB <*> inlineSlice sC <*> pure tri
      where
        inlineSlice :: forall x. STMTabSlice x -> State (Map.Map Digest FusedNodeBox) (STMTabSlice x)
        inlineSlice s = do
          rOff <- inlineSTRefNodesExprM (smsRowOff s)
          cOff <- inlineSTRefNodesExprM (smsColOff s)
          rs <- inlineSTRefNodesExprM (smsRows s)
          cs <- inlineSTRefNodesExprM (smsCols s)
          str <- inlineSTRefNodesExprM (smsRowStride s)
          pure s {smsRowOff = rOff, smsColOff = cOff, smsRows = rs, smsCols = cs, smsRowStride = str}

    inlineSTRefNodesIxM :: IxExpr k -> State (Map.Map Digest FusedNodeBox) (IxExpr k)
    inlineSTRefNodesIxM = \case
      RIxPair a b -> RIxPair <$> inlineSTRefNodesIxM a <*> inlineSTRefNodesIxM b
      RIxFst p -> RIxFst <$> inlineSTRefNodesIxM p
      RIxSnd p -> RIxSnd <$> inlineSTRefNodesIxM p
      RIxInL s a -> RIxInL s <$> inlineSTRefNodesIxM a
      RIxInR s b -> RIxInR s <$> inlineSTRefNodesIxM b
      RIxTag p a -> RIxTag p <$> inlineSTRefNodesIxM a
      RIxUntag a -> RIxUntag <$> inlineSTRefNodesIxM a
      RIxApplyIso iso a -> RIxApplyIso iso <$> inlineSTRefNodesIxM a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> inlineSTRefNodesIxM a
      RIxFromOrd s e -> RIxFromOrd s <$> inlineSTRefNodesExprM e
      other -> pure other

    inlineSTRefNodesHM :: HExprArgs ts -> State (Map.Map Digest FusedNodeBox) (HExprArgs ts)
    inlineSTRefNodesHM HANil = pure HANil
    inlineSTRefNodesHM (HACons e r) = HACons <$> inlineSTRefNodesExprM e <*> inlineSTRefNodesHM r

    inlineSTRefNodesExprM :: forall c. (TensorScalar c) => RawExpr c -> State (Map.Map Digest FusedNodeBox) (RawExpr c)
    inlineSTRefNodesExprM expr = case expr of
      EIndex _ target ix -> do
        ix' <- inlineSTRefNodesIxM ix
        if nodeUsesLocalST target
          then inlineTargetST target ix'
          else mkIndex <$> inlineSTRefNodesNodeM target <*> pure ix'
      EOrd _ ix -> mkOrd <$> inlineSTRefNodesIxM ix
      EUnOp _ op x -> mkUnOp op <$> inlineSTRefNodesExprM x
      EBinOp _ op x y -> mkBinOp op <$> inlineSTRefNodesExprM x <*> inlineSTRefNodesExprM y
      ECmp _ op x y -> mkCmp op <$> inlineSTRefNodesExprM x <*> inlineSTRefNodesExprM y
      ESelect _ c t f -> mkSelect <$> inlineSTRefNodesExprM c <*> inlineSTRefNodesExprM t <*> inlineSTRefNodesExprM f
      EIf _ c t f -> mkIf <$> inlineSTRefNodesExprM c <*> inlineSTRefNodesExprM t <*> inlineSTRefNodesExprM f
      ELet _ v r b -> mkLet v <$> inlineSTRefNodesExprM r <*> inlineSTRefNodesExprM b
      ECast _ x -> mkCast <$> inlineSTRefNodesExprM x
      ERealPart _ x -> mkRealPart <$> inlineSTRefNodesExprM x
      EImagPart _ x -> mkImagPart <$> inlineSTRefNodesExprM x
      EMkComplex _ r i -> mkMkComplex <$> inlineSTRefNodesExprM r <*> inlineSTRefNodesExprM i
      EReduce _ m s rv b -> mkReduce m s rv <$> inlineSTRefNodesExprM b
      EScalarPrim _ sp args -> mkScalarPrim sp <$> inlineSTRefNodesHM args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> inlineSTRefNodesExprM x
      EReadMTab _ t sh ix -> mkReadMTab t sh <$> inlineSTRefNodesIxM ix
      ERunSTScalar _ (STProgram stms res) ->
        mkRunSTScalar <$> (STProgram <$> mapM inlineSTRefNodesSTM stms <*> inlineSTRefNodesExprM res)
      EGuardedAffine _ aff ix dv b -> mkGuardedAffine aff <$> inlineSTRefNodesIxM ix <*> pure dv <*> inlineSTRefNodesExprM b
      other -> pure other
      where
        inlineTargetST :: forall k. RawNode k c -> IxExpr k -> State (Map.Map Digest FusedNodeBox) (RawExpr c)
        inlineTargetST tgt ix = case tgt of
          NFor _ _ v body ->
            let fresh = 1 + max v (max (maxVarInRawExpr body) (maxVarInIx ix))
             in inlineSTRefNodesExprM (evalState (substIxVarWithFresh v ix body) fresh)
          NAnnotate _ _ inner -> inlineTargetST inner ix
          NReindex _ (MorphIso iso) inner -> inlineTargetST inner (RIxApplyIso iso ix)
          NReindex _ (MorphPrism pr) inner -> inlineTargetST inner (RIxApplyPrism pr ix)
          NReindex _ (MorphAffine aff) inner ->
            let dv = 1 + maxVarInIx ix
             in mkGuardedAffine aff ix dv <$> inlineTargetST inner (RIxVar dv (rawNodeShape inner))
          _ -> mkIndex <$> inlineSTRefNodesNodeM tgt <*> pure ix

    -- P3.3 & P3.4: Memoized O(|V|+|E|) lift of any node capturing enclosing NFor index variables
    liftNodeM :: forall j b. (TensorScalar b) => [(SomeSIxLift, Int)] -> RawNode j b -> State (Map.Map Digest FusedNodeBox) (RawNode j b)
    liftNodeM scope node
      | null scope = do
          let dig = rawNodeDigest node
              sh0 = rawNodeShape node
          mHit <- gets (Map.lookup dig)
          case mHit of
            Just (FusedNodeBox sh' (n' :: RawNode j' b'))
              | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
            _ -> do
              res <- liftNodeWork [] node
              modify' (Map.insert dig (FusedNodeBox sh0 res))
              pure res
      | otherwise = liftNodeWork scope node

    liftNodeWork :: forall j b. (TensorScalar b) => [(SomeSIxLift, Int)] -> RawNode j b -> State (Map.Map Digest FusedNodeBox) (RawNode j b)
    liftNodeWork scope = \case
      n@(NInput {}) -> pure n
      NFor _ sh v body -> mkFor sh v <$> liftExprM ((SomeSIxLift sh, v) : scope) body
      NReindex _ morph inner -> mkReindex morph <$> liftNodeM scope inner
      NScatter _ cm si sj v ix val ->
        let scope' = (SomeSIxLift si, v) : scope
         in mkScatter cm si sj v <$> liftIxM scope' ix <*> liftExprM scope' val
      NRunAccum _ cm sh (AccumProgram stms) -> mkRunAccum cm sh . AccumProgram <$> mapM (liftAccM scope) stms
      NRunST _ sh (STProgram stms outId) -> mkRunST sh . (`STProgram` outId) <$> mapM (liftSTM scope) stms
      NRunSTOut _ call outIdx -> do
        stms' <- mapM (liftSTM scope) (smcStmts call)
        pure (mkRunSTOut (mkSTMultiCall stms' (smcOuts call)) outIdx)
      NScan _ sh initE xs cVar xVar stepE ->
        mkScan sh <$> liftExprM scope initE <*> liftNodeM scope xs <*> pure cVar <*> pure xVar <*> liftExprM scope stepE
      NAssocScan _ mon sh xs -> mkAssocScan mon sh <$> liftNodeM scope xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand op ls) -> (\op' -> ContractOperand op' ls) <$> liftNodeM scope op) (csOperands spec)
        pure (mkContract sr spec {csOperands = ops'})
      NKernelPrim _ call outIdx -> do
        args' <- liftHNM scope (kcArgs call)
        pure (mkKernelPrimOut (mkKernelCall (kcSpec call) args') outIdx)
      NIterate _ steps ctxs st diag initN stepBody ->
        mkIterate steps <$> liftHNM scope ctxs <*> pure st <*> pure diag <*> liftNodeM scope initN <*> liftNodeM [] stepBody
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> liftNodeM scope inner

    liftHNM :: [(SomeSIxLift, Int)] -> HNodeArgs ts -> State (Map.Map Digest FusedNodeBox) (HNodeArgs ts)
    liftHNM _ HNNil = pure HNNil
    liftHNM scope (HNCons n r) = HNCons <$> liftNodeM scope n <*> liftHNM scope r

    liftAccM :: forall k c. (TensorScalar c) => [(SomeSIxLift, Int)] -> AccumStmt k c -> State (Map.Map Digest FusedNodeBox) (AccumStmt k c)
    liftAccM scope = \case
      AccumWrite ix v -> AccumWrite <$> liftIxM scope ix <*> liftExprM scope v
      AccumParFor sh v b -> AccumParFor sh v <$> mapM (liftAccM ((SomeSIxLift sh, v) : scope)) b
      AccumWhen c b -> AccumWhen <$> liftExprM scope c <*> mapM (liftAccM scope) b

    liftSTM :: [(SomeSIxLift, Int)] -> STStmt -> State (Map.Map Digest FusedNodeBox) STStmt
    liftSTM scope = \case
      STNewRef r e -> STNewRef r <$> liftExprM scope e
      STWriteRef r e -> STWriteRef r <$> liftExprM scope e
      STNewMTab t sh n -> STNewMTab t sh <$> liftNodeM scope n
      STWriteMTab t sh ix e -> STWriteMTab t sh <$> liftIxM scope ix <*> liftExprM scope e
      STAtomicAddMTab t sh ix e -> STAtomicAddMTab t sh <$> liftIxM scope ix <*> liftExprM scope e
      STFor sh v b -> STFor sh v <$> mapM (liftSTM ((SomeSIxLift sh, v) : scope)) b
      STParFor sh v b -> STParFor sh v <$> mapM (liftSTM ((SomeSIxLift sh, v) : scope)) b
      STWhile c b -> STWhile <$> liftExprM scope c <*> mapM (liftSTM scope) b
      STWhen c b -> STWhen <$> liftExprM scope c <*> mapM (liftSTM scope) b
      STReduce m sh v b r -> STReduce m sh v <$> liftExprM ((SomeSIxLift sh, v) : scope) b <*> pure r
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode <$> liftSlice sA <*> liftSlice sB <*> liftSlice sC <*> pure tri
      where
        liftSlice :: forall x. STMTabSlice x -> State (Map.Map Digest FusedNodeBox) (STMTabSlice x)
        liftSlice s = do
          rOff <- liftExprM scope (smsRowOff s)
          cOff <- liftExprM scope (smsColOff s)
          rs <- liftExprM scope (smsRows s)
          cs <- liftExprM scope (smsCols s)
          str <- liftExprM scope (smsRowStride s)
          pure s {smsRowOff = rOff, smsColOff = cOff, smsRows = rs, smsCols = cs, smsRowStride = str}

    liftIxM :: [(SomeSIxLift, Int)] -> IxExpr k -> State (Map.Map Digest FusedNodeBox) (IxExpr k)
    liftIxM scope = \case
      RIxPair a b -> RIxPair <$> liftIxM scope a <*> liftIxM scope b
      RIxFst p -> RIxFst <$> liftIxM scope p
      RIxSnd p -> RIxSnd <$> liftIxM scope p
      RIxInL s a -> RIxInL s <$> liftIxM scope a
      RIxInR s b -> RIxInR s <$> liftIxM scope b
      RIxTag p a -> RIxTag p <$> liftIxM scope a
      RIxUntag a -> RIxUntag <$> liftIxM scope a
      RIxApplyIso iso a -> RIxApplyIso iso <$> liftIxM scope a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> liftIxM scope a
      RIxFromOrd s e -> RIxFromOrd s <$> liftExprM scope e
      other -> pure other

    liftHM :: [(SomeSIxLift, Int)] -> HExprArgs ts -> State (Map.Map Digest FusedNodeBox) (HExprArgs ts)
    liftHM _ HANil = pure HANil
    liftHM scope (HACons e r) = HACons <$> liftExprM scope e <*> liftHM scope r

    liftExprM :: forall c. (TensorScalar c) => [(SomeSIxLift, Int)] -> RawExpr c -> State (Map.Map Digest FusedNodeBox) (RawExpr c)
    liftExprM scope = \case
      EIndex _ target ix -> do
        ix' <- liftIxM scope ix
        let freeVs = freeIxVarsNode target
            capturing = [b | b@(_, vB) <- scope, IS.member vB freeVs]
        case capturing of
          [] -> mkIndex <$> liftNodeM [] target <*> pure ix'
          _ -> liftIndexedTargetM scope capturing target ix'
      EOrd _ ix -> mkOrd <$> liftIxM scope ix
      EUnOp _ op x -> mkUnOp op <$> liftExprM scope x
      EBinOp _ op x y -> mkBinOp op <$> liftExprM scope x <*> liftExprM scope y
      ECmp _ op x y -> mkCmp op <$> liftExprM scope x <*> liftExprM scope y
      ESelect _ c t f -> mkSelect <$> liftExprM scope c <*> liftExprM scope t <*> liftExprM scope f
      EIf _ c t f -> mkIf <$> liftExprM scope c <*> liftExprM scope t <*> liftExprM scope f
      ELet _ v r b -> mkLet v <$> liftExprM scope r <*> liftExprM scope b
      ECast _ x -> mkCast <$> liftExprM scope x
      ERealPart _ x -> mkRealPart <$> liftExprM scope x
      EImagPart _ x -> mkImagPart <$> liftExprM scope x
      EMkComplex _ r i -> mkMkComplex <$> liftExprM scope r <*> liftExprM scope i
      EReduce _ m s rv b -> mkReduce m s rv <$> liftExprM ((SomeSIxLift s, rv) : scope) b
      EScalarPrim _ sp args -> mkScalarPrim sp <$> liftHM scope args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> liftExprM scope x
      EReadMTab _ t sh ix -> mkReadMTab t sh <$> liftIxM scope ix
      ERunSTScalar _ (STProgram stms res) ->
        mkRunSTScalar <$> (STProgram <$> mapM (liftSTM scope) stms <*> liftExprM scope res)
      EGuardedAffine _ aff ix dv b -> mkGuardedAffine aff <$> liftIxM scope ix <*> pure dv <*> liftExprM ((SomeSIxLift (morphDst (MorphAffine aff)), dv) : scope) b
      other -> pure other

    liftIndexedTargetM ::
      forall k c.
      (TensorScalar c) =>
      [(SomeSIxLift, Int)] ->
      [(SomeSIxLift, Int)] ->
      RawNode k c ->
      IxExpr k ->
      State (Map.Map Digest FusedNodeBox) (RawExpr c)
    liftIndexedTargetM _ [] target ix = mkIndex <$> liftNodeM [] target <*> pure ix
    liftIndexedTargetM fullScope ((SomeSIxLift shB, vB) : restCap) target ix =
      case liftNodeOverOne shB vB target of
        Just lifted2D ->
          let restScope = filter ((/= vB) . snd) fullScope
           in liftIndexedTargetM restScope restCap lifted2D (RIxPair (RIxVar vB shB) ix)
        Nothing ->
          mkIndex <$> liftNodeM fullScope target <*> pure ix

    -- Lift a node @target :: RawNode k c@ over a single free outer binder @(shB, vB)@
    -- into a batched node @RawNode (IxProd shB k) c@ where @vB@ is NO LONGER FREE!
    liftNodeOverOne ::
      forall bIx k c.
      (TensorScalar c) =>
      SIx bIx ->
      Int ->
      RawNode k c ->
      Maybe (RawNode (IxProd bIx k) c)
    liftNodeOverOne shB vB target = case target of
      NFor _ shC vC body ->
        let pSh = SIxProd shB shC
            vP = 1 + maximum [vB, vC, maxVarInRawExpr body]
            bIxE = RIxFst (RIxVar vP pSh)
            cIxE = RIxSnd (RIxVar vP pSh)
            body1 = evalState (substIxVarWithFresh vC cIxE body) (vP + 1)
            body2 = evalState (substIxVarWithFresh vB bIxE body1) (vP + 2)
         in Just (mkFor pSh vP body2)
      NAnnotate _ _ inner ->
        liftNodeOverOne shB vB inner
      NReindex _ (MorphIso iso) inner ->
        case liftNodeOverOne shB vB inner of
          Just innerL -> Just (mkReindex (MorphIso (IsoProd (IsoRefl shB) iso)) innerL)
          Nothing -> Nothing
      NAssocScan _ mon shC xs ->
        let pSh = SIxProd shB shC
            xsL =
              case liftNodeOverOne shB vB xs of
                Just l -> l
                Nothing ->
                  let vP = 1 + max vB (maxVarInNodeLift xs)
                   in mkFor pSh vP (mkIndex xs (RIxSnd (RIxVar vP pSh)))
            vBase = 1 + maximum [vB, msLhsVar mon, msRhsVar mon, maxVarInRawExpr (msEmpty mon), maxVarInRawExpr (msCombine mon), maxVarInNodeLift xsL]
            bVar = vBase
            tVar = vBase + 1
            outTabId = 0
            accRefId = 1
            bIxE = RIxVar bVar shB
            tIxE = RIxVar tVar shC
            initNode = mkFor pSh (vBase + 2) (msEmpty mon)
            stepSub =
              substScalarVarsLift
                (IM.fromList [(msLhsVar mon, mkReadSTRef accRefId), (msRhsVar mon, mkIndex xsL (RIxPair bIxE tIxE))])
                (msCombine mon)
            prog =
              STProgram
                { stStmts =
                    [ STNewMTab outTabId pSh initNode,
                      STParFor
                        shB
                        bVar
                        [ STNewRef accRefId (msEmpty mon),
                          STFor
                            shC
                            tVar
                            [ STWriteRef accRefId stepSub,
                              STWriteMTab outTabId pSh (RIxPair bIxE tIxE) (mkReadSTRef accRefId :: RawExpr c)
                            ]
                        ]
                    ],
                  stResult = outTabId
                }
         in Just (mkRunST pSh prog)
      NScan _ shC initE xs cVar xVar stepE ->
        let pSh = SIxProd shB shC
            xsL =
              case liftNodeOverOne shB vB xs of
                Just l -> l
                Nothing ->
                  let vP = 1 + max vB (maxVarInNodeLift xs)
                   in mkFor pSh vP (mkIndex xs (RIxSnd (RIxVar vP pSh)))
            vBase = 1 + maximum [vB, cVar, xVar, maxVarInRawExpr initE, maxVarInRawExpr stepE, maxVarInNodeLift xsL]
            bVar = vBase
            tVar = vBase + 1
            vInit = vBase + 2
            outTabId = 0
            accRefId = 1
            bIxE = RIxVar bVar shB
            tIxE = RIxVar tVar shC
            initE_b = evalState (substIxVarWithFresh vB bIxE initE) (vBase + 3)
            initNode = mkFor pSh vInit (evalState (substIxVarWithFresh vB (RIxFst (RIxVar vInit pSh)) initE) (vBase + 4))
            stepE_b = evalState (substIxVarWithFresh vB bIxE stepE) (vBase + 5)
            stepSub =
              substScalarVarsLift
                (IM.fromList [(cVar, mkReadSTRef accRefId), (xVar, mkIndex xsL (RIxPair bIxE tIxE))])
                stepE_b
            prog =
              STProgram
                { stStmts =
                    [ STNewMTab outTabId pSh initNode,
                      STParFor
                        shB
                        bVar
                        [ STNewRef accRefId initE_b,
                          STFor
                            shC
                            tVar
                            [ STWriteRef accRefId stepSub,
                              STWriteMTab outTabId pSh (RIxPair bIxE tIxE) (mkReadSTRef accRefId :: RawExpr c)
                            ]
                        ]
                    ],
                  stResult = outTabId
                }
         in Just (mkRunST pSh prog)
      _ -> Nothing

    maxVarInNodeLift :: forall j b. RawNode j b -> Int
    maxVarInNodeLift = \case
      NFor _ _ v b -> max v (maxVarInRawExpr b)
      NReindex _ _ inner -> maxVarInNodeLift inner
      NAnnotate _ _ inner -> maxVarInNodeLift inner
      NAssocScan _ _ _ xs -> maxVarInNodeLift xs
      NScan _ _ initE xs cV xV stE -> maximum [cV, xV, maxVarInRawExpr initE, maxVarInRawExpr stE, maxVarInNodeLift xs]
      _ -> 0

    substScalarVarsLift :: forall c. (TensorScalar c) => IM.IntMap (RawExpr c) -> RawExpr c -> RawExpr c
    substScalarVarsLift mp = goS
      where
        goSIx :: IxExpr k -> IxExpr k
        goSIx = \case
          RIxPair a b -> RIxPair (goSIx a) (goSIx b)
          RIxFst p -> RIxFst (goSIx p)
          RIxSnd p -> RIxSnd (goSIx p)
          RIxInL s a -> RIxInL s (goSIx a)
          RIxInR s b -> RIxInR s (goSIx b)
          RIxTag p a -> RIxTag p (goSIx a)
          RIxUntag a -> RIxUntag (goSIx a)
          RIxApplyIso iso a -> RIxApplyIso iso (goSIx a)
          RIxApplyPrism pr a -> RIxApplyPrism pr (goSIx a)
          RIxFromOrd s e -> RIxFromOrd s (goS e)
          other -> other
        goSH :: HExprArgs ts -> HExprArgs ts
        goSH HANil = HANil
        goSH (HACons e r) = HACons (goS e) (goSH r)
        goS :: forall d. (TensorScalar d) => RawExpr d -> RawExpr d
        goS = \case
          e@(EScalarVar _ vid _) ->
            case IM.lookup vid mp of
              Just repl ->
                case eqT @c @d of
                  Just Refl -> repl
                  Nothing -> e
              Nothing -> e
          EOrd _ ix -> mkOrd (goSIx ix)
          EUnOp _ op x -> mkUnOp op (goS x)
          EBinOp _ op x y -> mkBinOp op (goS x) (goS y)
          ECmp _ op x y -> mkCmp op (goS x) (goS y)
          ESelect _ c t f -> mkSelect (goS c) (goS t) (goS f)
          EIf _ c t f -> mkIf (goS c) (goS t) (goS f)
          ELet _ vid r b ->
            if IM.member vid mp
              then mkLet vid (goS r) b
              else mkLet vid (goS r) (goS b)
          ECast _ x -> mkCast (goS x)
          ERealPart _ x -> mkRealPart (goS x)
          EImagPart _ x -> mkImagPart (goS x)
          EMkComplex _ r i -> mkMkComplex (goS r) (goS i)
          EIndex _ n ix -> mkIndex n (goSIx ix)
          EReduce _ m s rv b -> mkReduce m s rv (goS b)
          EScalarPrim _ sp args -> mkScalarPrim sp (goSH args)
          EAnnotate _ attrs x -> mkAnnotateExpr attrs (goS x)
          EGuardedAffine _ aff ix dv b -> mkGuardedAffine aff (goSIx ix) dv (goS b)
          other -> other
