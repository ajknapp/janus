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
    substIxVar,
    substIxVarInIx,
  )
where

import Control.Monad.State.Strict (State, evalState, execState, gets, modify')
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.CSE (cseRawNode)
import Janus.Tensor.Contract.Recognize (recognizeContractions)
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    RawExpr (..),
    RawNode (..),
    STProgram (..),
    STStmt (..),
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
    mkIndex,
    mkKernelPrimNode,
    mkIf,
    mkLet,
    mkOrd,
    mkReadMTab,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTScalar,
    mkScalarPrim,
    mkScan,
    mkScatter,
    mkSelect,
    mkUnOp,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index
  ( IxIso (..),
    IxMorph (..),
    SIx,
    eqSIx,
    ixCompIso,
    ixCompPrism,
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
countNodeUses :: RawNode i a -> Map.Map Digest Int
countNodeUses root =
  snd (execState (visitChild root) (Set.empty, Map.empty))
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
            NScan _ _ initE xs _ _ stepE -> goE initE >> visitChild xs >> goE stepE
            NAssocScan _ _ _ xs -> visitChild xs
            NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> visitChild opN) (csOperands spec)
            NKernelPrim _ _ args -> goHNodes args
            NAnnotate _ _ inner -> visitChild inner

    goHNodes :: HNodeArgs shs b -> State (Set.Set Digest, Map.Map Digest Int) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = visitChild n >> goHNodes rest

    goHExprs :: HExprArgs ts -> State (Set.Set Digest, Map.Map Digest Int) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goE e >> goHExprs rest

    goIx :: IxExpr k -> State (Set.Set Digest, Map.Map Digest Int) ()
    goIx = \case
      IxPair a b -> goIx a >> goIx b
      IxFst p -> goIx p
      IxSnd p -> goIx p
      IxInL _ a -> goIx a
      IxInR _ b -> goIx b
      IxTagE _ a -> goIx a
      IxUntagE a -> goIx a
      IxApplyIso _ a -> goIx a
      IxApplyPrism _ a -> goIx a
      IxFromOrd _ e -> goE e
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

    goST :: STStmt -> State (Set.Set Digest, Map.Map Digest Int) ()
    goST (STNewRef _ e) = goE e
    goST (STWriteRef _ e) = goE e
    goST (STNewMTab _ _ n) = visitChild n
    goST (STWriteMTab _ _ ix e) = goIx ix >> goE e
    goST (STFor _ _ b) = mapM_ goST b
    goST (STWhile c b) = goE c >> mapM_ goST b
    goST (STWhen c b) = goE c >> mapM_ goST b

-- | Run contraction recognition, optic composition fusion, and β-reduction
-- producer-consumer fusion on a 'RawNode' DAG (memoized by Merkle 'Digest' so
-- shared DAGs such as Kogge-Stone networks and AD graphs fuse in linear time).
fuseNode :: (TensorScalar a) => FuseConfig -> RawNode i a -> RawNode i a
fuseNode cfg n0 =
  cseRawNode (evalState (goNode n1) Map.empty)
  where
    n0CSE = cseRawNode n0
    n1 = if fcRecognizeContractions cfg then recognizeContractions n0CSE else n0CSE
    useCounts = countNodeUses n1

    isSingleUse :: RawNode j b -> Bool
    isSingleUse n = Map.findWithDefault 2 (rawNodeDigest n) useCounts <= 1

    isLiteralBody :: RawExpr b -> Bool
    isLiteralBody (ELit {}) = True
    isLiteralBody _ = False
    goNode :: forall j b. (TensorScalar b) => RawNode j b -> State (Map.Map Digest FusedNodeBox) (RawNode j b)
    goNode node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mCached <- gets (Map.lookup dig)
      case mCached of
        Just (FusedNodeBox sh' (n' :: RawNode j' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- computeNode node
          modify' (Map.insert dig (FusedNodeBox sh0 res))
          pure res

    computeNode :: forall j b. (TensorScalar b) => RawNode j b -> State (Map.Map Digest FusedNodeBox) (RawNode j b)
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
      NScan _ s initE xs cv xv stepE ->
        (\ie xn se -> mkScan s ie xn cv xv se) <$> goExpr initE <*> goNode xs <*> goExpr stepE
      NAssocScan _ m s xs ->
        mkAssocScan m s <$> goNode xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> goNode opN) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ spec args ->
        mkKernelPrimNode spec <$> goHNodes args
      NAnnotate _ attrs inner ->
        mkAnnotateNode attrs <$> goNode inner

    goHNodes :: (TensorScalar b) => HNodeArgs shs b -> State (Map.Map Digest FusedNodeBox) (HNodeArgs shs b)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goNode n <*> goHNodes rest

    goHExprs :: HExprArgs ts -> State (Map.Map Digest FusedNodeBox) (HExprArgs ts)
    goHExprs HANil = pure HANil
    goHExprs (HACons e rest) = HACons <$> goExpr e <*> goHExprs rest

    goIx :: IxExpr k -> State (Map.Map Digest FusedNodeBox) (IxExpr k)
    goIx = \case
      IxPair a b -> IxPair <$> goIx a <*> goIx b
      IxFst (IxPair a _) -> goIx a
      IxFst p -> IxFst <$> goIx p
      IxSnd (IxPair _ b) -> goIx b
      IxSnd p -> IxSnd <$> goIx p
      IxInL sb a -> IxInL sb <$> goIx a
      IxInR sa b -> IxInR sa <$> goIx b
      IxTagE p a -> IxTagE p <$> goIx a
      IxUntagE (IxTagE _ a) -> goIx a
      IxUntagE a -> IxUntagE <$> goIx a
      IxApplyIso (IsoRefl _) a -> goIx a
      IxApplyIso iso a -> IxApplyIso iso <$> goIx a
      IxApplyPrism pr a -> IxApplyPrism pr <$> goIx a
      IxFromOrd s e -> IxFromOrd s <$> goExpr e
      other -> pure other

    goExpr :: forall b. RawExpr b -> State (Map.Map Digest FusedNodeBox) (RawExpr b)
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
      EIndex _ node ix -> do
        node' <- goNode node
        ix' <- goIx ix
        case node' of
          -- β-fusion: inline single-use small cheap pointwise NFor (or literal
          -- constant NFor) directly into consumer! Because both `body` (from
          -- `goNode node`) and `ix'` (from `goIx ix`) are ALREADY fused, we
          -- return `substIxVar v ix' body` directly without re-running `goExpr`,
          -- guaranteeing strict linear-time fusion with zero exponential blowup!
          NFor _ _ v body
            | fcFuseForIndex cfg && ((isSingleUse node && isCheapPointwise body) || isLiteralBody body) ->
                pure (substIxVar v ix' body)
          -- Iso reindex fusion: indexing a reindex-by-iso directly applies the iso to ix!
          NReindex _ (MorphIso iso) inner
            | fcFuseReindex cfg ->
                pure (mkIndex inner (IxApplyIso iso ix'))
          _ -> pure (mkIndex node' ix')
      EReduce _ m s v body -> mkReduce m s v <$> goExpr body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs args
      EAnnotate _ attrs e -> mkAnnotateExpr attrs <$> goExpr e
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIx ix
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar <$> (STProgram <$> mapM goSTStmt stms <*> goExpr r)
      EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> goIx ix <*> goExpr body

    goAccumStmt :: AccumStmt k b -> State (Map.Map Digest FusedNodeBox) (AccumStmt k b)
    goAccumStmt = \case
      AccumWrite ix e -> AccumWrite <$> goIx ix <*> goExpr e
      AccumParFor s v body -> AccumParFor s v <$> mapM goAccumStmt body
      AccumWhen c body -> AccumWhen <$> goExpr c <*> mapM goAccumStmt body

    goSTStmt :: STStmt -> State (Map.Map Digest FusedNodeBox) STStmt
    goSTStmt = \case
      STNewRef r e -> STNewRef r <$> goExpr e
      STWriteRef r e -> STWriteRef r <$> goExpr e
      STNewMTab t s n -> STNewMTab t s <$> goNode n
      STWriteMTab t s ix e -> STWriteMTab t s <$> goIx ix <*> goExpr e
      STFor s v body -> STFor s v <$> mapM goSTStmt body
      STWhile c body -> STWhile <$> goExpr c <*> mapM goSTStmt body
      STWhen c body -> STWhen <$> goExpr c <*> mapM goSTStmt body

-- | Collapse chained 'NReindex' morphisms and drop identity isomorphisms.
simplifyReindex :: (TensorScalar a) => IxMorph i j -> RawNode j a -> RawNode i a
simplifyReindex (MorphIso (IsoRefl _)) inner = inner
simplifyReindex (MorphIso iso1) (NReindex _ (MorphIso iso2) inner) =
  mkReindex (MorphIso (ixCompIso iso2 iso1)) inner
simplifyReindex (MorphPrism p1) (NReindex _ (MorphPrism p2) inner) =
  mkReindex (MorphPrism (ixCompPrism p2 p1)) inner
simplifyReindex m inner = mkReindex m inner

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

substIxVarInIx :: forall k j. Int -> IxExpr k -> IxExpr j -> IxExpr j
substIxVarInIx targetVar repl ix0 = evalState (substIxVarInIxM targetVar repl ix0) Map.empty

substIxVarInIxM ::
  forall k j.
  Int ->
  IxExpr k ->
  IxExpr j ->
  State (Map.Map Digest FusedNodeBox) (IxExpr j)
substIxVarInIxM targetVar repl = go
  where
    go :: forall m. IxExpr m -> State (Map.Map Digest FusedNodeBox) (IxExpr m)
    go = \case
      v@(IxVar vid s)
        | vid == targetVar,
          Just Refl <- eqSIx (ixExprShape repl) s ->
            pure repl
        | otherwise -> pure v
      c@(IxConst {}) -> pure c
      IxPair a b -> IxPair <$> go a <*> go b
      IxFst p -> do
        p' <- go p
        pure $ case p' of
          IxPair a _ -> a
          _ -> IxFst p'
      IxSnd p -> do
        p' <- go p
        pure $ case p' of
          IxPair _ b -> b
          _ -> IxSnd p'
      IxInL sb a -> IxInL sb <$> go a
      IxInR sa b -> IxInR sa <$> go b
      IxTagE p a -> IxTagE p <$> go a
      IxUntagE a -> do
        a' <- go a
        pure $ case a' of
          IxTagE _ inner -> inner
          _ -> IxUntagE a'
      IxApplyIso iso a -> IxApplyIso iso <$> go a
      IxApplyPrism pr a -> IxApplyPrism pr <$> go a
      IxFromOrd s e -> IxFromOrd s <$> substIxVarM targetVar repl e

substIxVar :: forall k a. Int -> IxExpr k -> RawExpr a -> RawExpr a
substIxVar targetVar repl expr0 = evalState (substIxVarM targetVar repl expr0) Map.empty

-- | Capture-avoiding index variable substitution, memoized by Merkle 'Digest'
-- across 'RawNode's so substituting into a shared DAG (e.g. CG loops,
-- Kogge-Stone scans, AD graphs) stays strictly @O(|V| + |E|)@.
substIxVarM ::
  forall k a.
  Int ->
  IxExpr k ->
  RawExpr a ->
  State (Map.Map Digest FusedNodeBox) (RawExpr a)
substIxVarM targetVar repl = go
  where
    go :: forall b. RawExpr b -> State (Map.Map Digest FusedNodeBox) (RawExpr b)
    go = \case
      e@(ELit {}) -> pure e
      e@(EScalarVar {}) -> pure e
      EOrd _ ix -> mkOrd <$> substIxVarInIxM targetVar repl ix
      e@(EShapeSize {}) -> pure e
      EUnOp _ op x -> mkUnOp op <$> go x
      EBinOp _ op x y -> mkBinOp op <$> go x <*> go y
      ECmp _ op x y -> mkCmp op <$> go x <*> go y
      ESelect _ c t f -> mkSelect <$> go c <*> go t <*> go f
      EIf _ c t f -> mkIf <$> go c <*> go t <*> go f
      ELet _ v rhs body -> mkLet v <$> go rhs <*> go body
      ECast _ x -> mkCast <$> go x
      EIndex _ node ix -> mkIndex <$> goNode node <*> substIxVarInIxM targetVar repl ix
      EReduce _ m s v body
        | v == targetVar -> pure (mkReduce m s v body)
        | otherwise -> mkReduce m s v <$> go body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs args
      EAnnotate _ attrs e -> mkAnnotateExpr attrs <$> go e
      e@(EReadSTRef {}) -> pure e
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> substIxVarInIxM targetVar repl ix
      ERunSTScalar _ (STProgram stms r) ->
        mkRunSTScalar <$> (STProgram <$> mapM goSTStmt stms <*> go r)
      EGuardedAffine _ aff ix dv body
        | dv == targetVar -> (\ix' -> mkGuardedAffine aff ix' dv body) <$> substIxVarInIxM targetVar repl ix
        | otherwise -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> substIxVarInIxM targetVar repl ix <*> go body

    goHExprs :: HExprArgs ts -> State (Map.Map Digest FusedNodeBox) (HExprArgs ts)
    goHExprs HANil = pure HANil
    goHExprs (HACons e rest) = HACons <$> go e <*> goHExprs rest

    goNode :: forall m b. (TensorScalar b) => RawNode m b -> State (Map.Map Digest FusedNodeBox) (RawNode m b)
    goNode node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mCached <- gets (Map.lookup dig)
      case mCached of
        Just (FusedNodeBox sh' (n' :: RawNode m' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- computeNode node
          modify' (Map.insert dig (FusedNodeBox sh0 res))
          pure res

    computeNode :: forall m b. (TensorScalar b) => RawNode m b -> State (Map.Map Digest FusedNodeBox) (RawNode m b)
    computeNode = \case
      n@(NInput {}) -> pure n
      NFor _ s v body
        | v == targetVar -> pure (mkFor s v body)
        | otherwise -> mkFor s v <$> go body
      NReindex _ m inner -> mkReindex m <$> goNode inner
      NScatter _ cm si sj v dstIx valE
        | v == targetVar -> pure (mkScatter cm si sj v dstIx valE)
        | otherwise -> mkScatter cm si sj v <$> substIxVarInIxM targetVar repl dstIx <*> go valE
      NRunAccum _ cm s (AccumProgram stms) ->
        mkRunAccum cm s . AccumProgram <$> mapM goAccStmt stms
      NRunST _ s (STProgram stms res) ->
        mkRunST s . (`STProgram` res) <$> mapM goSTStmt stms
      NScan _ s initE xs cv xv stepE ->
        (\ie xn se -> mkScan s ie xn cv xv se) <$> go initE <*> goNode xs <*> go stepE
      NAssocScan _ m s xs -> mkAssocScan m s <$> goNode xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand opN ls) -> (`ContractOperand` ls) <$> goNode opN) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ spec args -> mkKernelPrimNode spec <$> goHNodes args
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> goNode inner

    goHNodes :: (TensorScalar b) => HNodeArgs shs b -> State (Map.Map Digest FusedNodeBox) (HNodeArgs shs b)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goNode n <*> goHNodes rest

    goAccStmt :: AccumStmt m b -> State (Map.Map Digest FusedNodeBox) (AccumStmt m b)
    goAccStmt = \case
      AccumWrite ix e -> AccumWrite <$> substIxVarInIxM targetVar repl ix <*> go e
      AccumParFor s v body
        | v == targetVar -> pure (AccumParFor s v body)
        | otherwise -> AccumParFor s v <$> mapM goAccStmt body
      AccumWhen c body -> AccumWhen <$> go c <*> mapM goAccStmt body

    goSTStmt :: STStmt -> State (Map.Map Digest FusedNodeBox) STStmt
    goSTStmt = \case
      STNewRef r e -> STNewRef r <$> go e
      STWriteRef r e -> STWriteRef r <$> go e
      STNewMTab t s n -> STNewMTab t s <$> goNode n
      STWriteMTab t s ix e -> STWriteMTab t s <$> substIxVarInIxM targetVar repl ix <*> go e
      STFor s v body
        | v == targetVar -> pure (STFor s v body)
        | otherwise -> STFor s v <$> mapM goSTStmt body
      STWhile c body -> STWhile <$> go c <*> mapM goSTStmt body
      STWhen c body -> STWhen <$> go c <*> mapM goSTStmt body
