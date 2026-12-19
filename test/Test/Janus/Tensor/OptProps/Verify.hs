{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Pure structural and algebraic invariant verifiers for @Janus.Tensor@ IR,
-- code hoisting passes, interval/contraction/ST memory packers, and
-- 'ClusterPlan's.
module Test.Janus.Tensor.OptProps.Verify
  ( verifyRawNode,
    verifyRawExpr,
    verifyHoistedReduces,
    verifyHoistedScalars,
    verifyClusterPlan,
    verifyClusterPlanWithPre,
    verifyIterateSplit,
    verifyPackedIntervals,
    verifyContractScratch,
    verifyContractScratchWavefront,
    verifySTMTabPlan,
  )
where

import Control.Monad (forM_, unless, when)
import Control.Monad.State.Strict (StateT, evalStateT, gets, lift, modify')
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    SomeClusterBinding (..),
    assignClusterWaves,
    clusterDeps,
    clusterExtraScratchBytes,
    clusterId,
    clusterInputNames,
    clusterManifestOutputs,
    clusterRawDeps,
    verifyClusterPlanTopo,
  )
import Janus.Tensor.Compile.Layout (TensorLayout, layoutPhysicalSize)
import Janus.Tensor.Compile.Schedule
  ( BufferSlot (..),
    ContractScratchPlan (..),
    ContractStepSrc (..),
    ContractWaveStep (..),
    STMTabPlan (..),
    align64,
  )
import Janus.Tensor.Compile.Verified
  ( DigestAliases,
    digestAliasesToMap,
    resolveDigestKey,
    unTopoClusters,
  )
import Janus.Tensor.Contract.Hypergraph (BinaryStepMeta (..), ContractionTree (..), HyperEdge (..), Hypergraph (..))
import Janus.Tensor.Custom (KernelPrimSpec (..), PrimPurity (..))
import Janus.Tensor.Foil (binderId, nameId)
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
    STOutSpecs (..),
    STProgram (..),
    STStmt (..),
    nodeIsClosed,
    rawExprDigest,
    rawNodeDigest,
    validateSTProgram,
    validateSTScalarProgram,
    validateSTStmts,
  )
import Janus.Tensor.Lower.CPU (HoistedLet (..), HoistedReduce (..))

--------------------------------------------------------------------------------
-- 1. IR Well-Formedness & Scope Verifier
--------------------------------------------------------------------------------

data ScopeEnv = ScopeEnv
  { seIxVars :: !IS.IntSet,
    seScVars :: !IS.IntSet,
    seSTRefs :: !IS.IntSet,
    seSTMTabs :: !IS.IntSet
  }

emptyScopeEnv :: ScopeEnv
emptyScopeEnv = ScopeEnv IS.empty IS.empty IS.empty IS.empty

type VerifyM = StateT (Set.Set Digest, Set.Set Digest) (Either String)

liftV :: Either String a -> VerifyM a
liftV = lift

withFreshExprMemo :: VerifyM a -> VerifyM a
withFreshExprMemo act = do
  savedE <- gets snd
  modify' (\(ns, _) -> (ns, Set.empty))
  r <- act
  modify' (\(ns, _) -> (ns, savedE))
  pure r

bindFreshIx :: Int -> ScopeEnv -> VerifyM ScopeEnv
bindFreshIx vid sc = do
  when (IS.member vid (seIxVars sc)) $
    liftV (Left ("duplicate index binder ID in scope: " <> show vid))
  pure (sc {seIxVars = IS.insert vid (seIxVars sc)})

bindFreshSc :: Int -> ScopeEnv -> VerifyM ScopeEnv
bindFreshSc vid sc = do
  when (IS.member vid (seScVars sc)) $
    liftV (Left ("duplicate scalar binder ID in scope: " <> show vid))
  pure (sc {seScVars = IS.insert vid (seScVars sc)})

runVerifyM :: VerifyM a -> Either String a
runVerifyM act = evalStateT act (Set.empty, Set.empty)

verifyRawNode :: RawNode n i a -> Either String ()
verifyRawNode root = do
  unless (nodeIsClosed root) $
    Left "verifyRawNode: top-level RawNode is not closed (nodeIsClosed == False)"
  runVerifyM (checkNode emptyScopeEnv root)

verifyRawExpr :: IS.IntSet -> IS.IntSet -> RawExpr n a -> Either String ()
verifyRawExpr ixVs scVs expr =
  runVerifyM (checkExpr (ScopeEnv ixVs scVs IS.empty IS.empty) expr)

checkNode :: ScopeEnv -> RawNode n i a -> VerifyM ()
checkNode sc nd = do
  let closed = nodeIsClosed nd
      dig = rawNodeDigest nd
  seen <- if closed then gets (Set.member dig . fst) else pure False
  unless seen $ do
    -- Closed sub-nodes (constructed in emptyScope and sunk via sinkClosedNode)
    -- have independent local binders starting from 0 and zero free outer vars.
    let scNode = if closed then emptyScopeEnv else sc
    checkNodeBody scNode nd
    when closed $
      modify' (\(ns, es) -> (Set.insert dig ns, es))

checkNodeBody :: ScopeEnv -> RawNode n i a -> VerifyM ()
checkNodeBody sc = \case
  NInput {} -> pure ()
  NFor _ _ b body -> do
    sc' <- bindFreshIx (binderId b) sc
    withFreshExprMemo (checkExpr sc' body)
  NReindex _ _ inner -> checkNode sc inner
  NScatter _ cm _ _ b dstIx valE -> do
    checkMonoid sc cm
    sc' <- bindFreshIx (binderId b) sc
    withFreshExprMemo (checkIx sc' dstIx >> checkExpr sc' valE)
  NRunAccum _ cm _ (AccumProgram stms) -> do
    checkMonoid sc cm
    mapM_ (checkAccum sc) stms
  NRunST _ _ prog@(STProgram stms resNm) -> do
    case validateSTProgram prog of
      Left err -> liftV (Left ("NRunST validateSTProgram failed: " <> show err))
      Right () -> pure ()
    scEnd <- withFreshExprMemo (checkSTBlock (sc {seSTRefs = IS.empty, seSTMTabs = IS.empty}) stms)
    unless (IS.member (nameId resNm) (seSTMTabs scEnd)) $
      liftV (Left ("NRunST result MTab " <> show (nameId resNm) <> " not allocated"))
  NRunSTOut _ (STMultiCall _ stms outs) _ -> do
    case validateSTStmts False IS.empty stms of
      Left err -> liftV (Left ("NRunSTOut validateSTStmts failed: " <> show err))
      Right () -> pure ()
    scEnd <- withFreshExprMemo (checkSTBlock (sc {seSTRefs = IS.empty, seSTMTabs = IS.empty}) stms)
    checkSTOuts scEnd outs
  NScan _ _ initE xs bC bX stepE -> do
    checkExpr sc initE
    checkNode sc xs
    sc1 <- bindFreshSc (binderId bC) sc
    sc2 <- bindFreshSc (binderId bX) sc1
    withFreshExprMemo (checkExpr sc2 stepE)
  NAssocScan _ mon _ xs -> do
    checkMonoid sc mon
    checkNode sc xs
  NContract _ _ spec ->
    mapM_ (\(ContractOperand n _) -> checkNode sc n) (csOperands spec)
  NKernelPrim _ call _ -> checkHNodes sc (kcArgs call)
  NIterate _ _ ctxs _ _ initN stepBody -> do
    checkHNodes sc ctxs
    checkNode sc initN
    liftV (verifyRawNode stepBody)
  NAnnotate _ _ inner -> checkNode sc inner

checkSTOuts :: ScopeEnv -> STOutSpecs n outs -> VerifyM ()
checkSTOuts _ STONil = pure ()
checkSTOuts scEnd (STOCons _ tid rest) = do
  unless (IS.member (nameId tid) (seSTMTabs scEnd)) $
    liftV (Left ("NRunSTOut output MTab " <> show (nameId tid) <> " not allocated"))
  checkSTOuts scEnd rest

checkHNodes :: ScopeEnv -> HNodeArgs n specs -> VerifyM ()
checkHNodes _ HNNil = pure ()
checkHNodes sc (HNCons n rest) = checkNode sc n >> checkHNodes sc rest

checkHExprs :: ScopeEnv -> HExprArgs n ts -> VerifyM ()
checkHExprs _ HANil = pure ()
checkHExprs sc (HACons e rest) = checkExpr sc e >> checkHExprs sc rest

checkMonoid :: ScopeEnv -> MonoidSpec a -> VerifyM ()
checkMonoid sc (MonoidSpec {msEmpty = e0, msLhsBinder = bL, msRhsBinder = bR, msCombine = combE}) = do
  checkExpr sc e0
  when (binderId bL == binderId bR) $
    liftV (Left ("MonoidSpec duplicate combine binder ID " <> show (binderId bL)))
  let scC = ScopeEnv IS.empty (IS.fromList [binderId bL, binderId bR]) IS.empty IS.empty
  withFreshExprMemo (checkExpr scC combE)

checkIx :: ScopeEnv -> RawIx n k -> VerifyM ()
checkIx sc = \case
  RIxVar v _ ->
    unless (IS.member (nameId v) (seIxVars sc)) $
      liftV (Left ("unbound RIxVar " <> show (nameId v)))
  RIxConst {} -> pure ()
  RIxPair a b -> checkIx sc a >> checkIx sc b
  RIxFst p -> checkIx sc p
  RIxSnd p -> checkIx sc p
  RIxInL _ a -> checkIx sc a
  RIxInR _ b -> checkIx sc b
  RIxTag _ a -> checkIx sc a
  RIxUntag a -> checkIx sc a
  RIxApplyIso _ a -> checkIx sc a
  RIxApplyPrism _ a -> checkIx sc a
  RIxFromOrd _ e -> checkExpr sc e

checkExpr :: ScopeEnv -> RawExpr n a -> VerifyM ()
checkExpr sc expr = do
  let dig = rawExprDigest expr
  seen <- gets (Set.member dig . snd)
  unless seen $ do
    checkExprBody sc expr
    modify' (\(ns, es) -> (ns, Set.insert dig es))

checkExprBody :: ScopeEnv -> RawExpr n a -> VerifyM ()
checkExprBody sc = \case
  ELit {} -> pure ()
  EScalarVar _ v _ ->
    unless (IS.member (nameId v) (seScVars sc)) $
      liftV (Left ("unbound EScalarVar " <> show (nameId v)))
  EOrd _ ix -> checkIx sc ix
  EShapeSize {} -> pure ()
  EUnOp _ _ x -> checkExpr sc x
  EBinOp _ _ x y -> checkExpr sc x >> checkExpr sc y
  ECmp _ _ x y -> checkExpr sc x >> checkExpr sc y
  ESelect _ c t f -> checkExpr sc c >> checkExpr sc t >> checkExpr sc f
  EIf _ c t f -> checkExpr sc c >> checkExpr sc t >> checkExpr sc f
  ELet _ b rhs body -> do
    checkExpr sc rhs
    sc' <- bindFreshSc (binderId b) sc
    withFreshExprMemo (checkExpr sc' body)
  ECast _ x -> checkExpr sc x
  ERealPart _ x -> checkExpr sc x
  EImagPart _ x -> checkExpr sc x
  EMkComplex _ r im -> checkExpr sc r >> checkExpr sc im
  EIndex _ n ix -> checkNode sc n >> checkIx sc ix
  EReduce _ mon _ b body -> do
    checkMonoid sc mon
    sc' <- bindFreshIx (binderId b) sc
    withFreshExprMemo (checkExpr sc' body)
  EScalarPrim _ _ args -> checkHExprs sc args
  EAnnotate _ _ x -> checkExpr sc x
  EReadSTRef _ r ->
    unless (IS.member (nameId r) (seSTRefs sc)) $
      liftV (Left ("unbound EReadSTRef " <> show (nameId r)))
  EReadMTab _ t _ ix -> do
    unless (IS.member (nameId t) (seSTMTabs sc)) $
      liftV (Left ("unbound EReadMTab " <> show (nameId t)))
    checkIx sc ix
  ERunSTScalar _ prog@(STProgram stms (RawExprS resE)) -> do
    case validateSTScalarProgram prog of
      Left err -> liftV (Left ("ERunSTScalar validateSTScalarProgram failed: " <> show err))
      Right () -> pure ()
    scEnd <- withFreshExprMemo (checkSTBlock (sc {seSTRefs = IS.empty, seSTMTabs = IS.empty}) stms)
    withFreshExprMemo (checkExpr scEnd resE)
  EGuardedAffine _ _ ix dv body -> do
    checkIx sc ix
    sc' <- bindFreshIx (binderId dv) sc
    withFreshExprMemo (checkExpr sc' body)

checkAccum :: ScopeEnv -> AccumStmt n i a -> VerifyM ()
checkAccum sc = \case
  AccumWrite ix e -> checkIx sc ix >> checkExpr sc e
  AccumParFor _ b body -> do
    sc' <- bindFreshIx (binderId b) sc
    withFreshExprMemo (mapM_ (checkAccum sc') body)
  AccumWhen c body -> checkExpr sc c >> mapM_ (checkAccum sc) body

checkSlice :: ScopeEnv -> STMTabSlice n a -> VerifyM ()
checkSlice sc s = do
  unless (IS.member (nameId (smsTabId s)) (seSTMTabs sc)) $
    liftV (Left ("unbound STContractUpdate MTab " <> show (nameId (smsTabId s))))
  checkExpr sc (smsRowOff s)
  checkExpr sc (smsColOff s)
  checkExpr sc (smsRows s)
  checkExpr sc (smsCols s)
  checkExpr sc (smsRowStride s)

checkSTBlock :: ScopeEnv -> [STStmt n] -> VerifyM ScopeEnv
checkSTBlock sc [] = pure sc
checkSTBlock sc (s : rest) = do
  sc' <- checkSTStmt sc s
  checkSTBlock sc' rest

checkSTStmt :: ScopeEnv -> STStmt n -> VerifyM ScopeEnv
checkSTStmt sc = \case
  STNewRef r e -> do
    checkExpr sc e
    pure (sc {seSTRefs = IS.insert (nameId r) (seSTRefs sc)})
  STWriteRef r e -> do
    unless (IS.member (nameId r) (seSTRefs sc)) $
      liftV (Left ("unbound STWriteRef " <> show (nameId r)))
    checkExpr sc e
    pure sc
  STNewMTab t _ n -> do
    checkNode sc n
    pure (sc {seSTMTabs = IS.insert (nameId t) (seSTMTabs sc)})
  STWriteMTab t _ ix e -> do
    unless (IS.member (nameId t) (seSTMTabs sc)) $
      liftV (Left ("unbound STWriteMTab " <> show (nameId t)))
    checkIx sc ix
    checkExpr sc e
    pure sc
  STAtomicAddMTab t _ ix e -> do
    unless (IS.member (nameId t) (seSTMTabs sc)) $
      liftV (Left ("unbound STAtomicAddMTab " <> show (nameId t)))
    checkIx sc ix
    checkExpr sc e
    pure sc
  STFor _ b body -> do
    sc' <- bindFreshIx (binderId b) sc
    _ <- withFreshExprMemo (checkSTBlock sc' body)
    pure sc
  STParFor _ b body -> do
    sc' <- bindFreshIx (binderId b) sc
    _ <- withFreshExprMemo (checkSTBlock sc' body)
    pure sc
  STWhile c body -> do
    checkExpr sc c
    _ <- checkSTBlock sc body
    pure sc
  STWhen c body -> do
    checkExpr sc c
    _ <- checkSTBlock sc body
    pure sc
  STReduce mon _ b body r -> do
    unless (IS.member (nameId r) (seSTRefs sc)) $
      liftV (Left ("unbound STReduce target ref " <> show (nameId r)))
    checkMonoid sc mon
    sc' <- bindFreshIx (binderId b) sc
    withFreshExprMemo (checkExpr sc' body)
    pure sc
  STContractUpdate _ _ sA sB sC _ -> do
    checkSlice sc sA
    checkSlice sc sB
    checkSlice sc sC
    pure sc

--------------------------------------------------------------------------------
-- 2. Hoisted-Code Well-Formedness Verifiers
--------------------------------------------------------------------------------

exprMentionsIxVar :: Int -> RawExpr n a -> Bool
exprMentionsIxVar target = goE
  where
    goIx :: RawIx m k -> Bool
    goIx = \case
      RIxVar v _ -> nameId v == target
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

    goH :: HExprArgs m ts -> Bool
    goH HANil = False
    goH (HACons e r) = goE e || goH r

    goE :: RawExpr m c -> Bool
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
      EMkComplex _ r im -> goE r || goE im
      EIndex _ nd ix -> goIx ix || (not (nodeIsClosed nd) && goNode nd)
      EReduce _ _ _ rv b -> binderId rv /= target && goE b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadSTRef {} -> False
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram stms (RawExprS r)) -> any goST stms || goE r
      EGuardedAffine _ _ ix dv b -> goIx ix || (binderId dv /= target && goE b)

    goNode :: RawNode m j c -> Bool
    goNode = \case
      NInput {} -> False
      NFor _ _ b body -> binderId b /= target && goE body
      NReindex _ _ inner -> not (nodeIsClosed inner) && goNode inner
      NScatter _ _ _ _ b dstIx valE -> binderId b /= target && (goIx dstIx || goE valE)
      NRunAccum _ _ _ (AccumProgram stms) -> any goAcc stms
      NRunST _ _ (STProgram stms _) -> any goST stms
      NRunSTOut _ (STMultiCall _ stms _) _ -> any goST stms
      NScan _ _ initE xs _ _ stepE -> goE initE || (not (nodeIsClosed xs) && goNode xs) || goE stepE
      NAssocScan _ _ _ xs -> not (nodeIsClosed xs) && goNode xs
      NContract _ _ spec -> any (\(ContractOperand opN _) -> not (nodeIsClosed opN) && goNode opN) (csOperands spec)
      NKernelPrim _ call _ -> goHNodes (kcArgs call)
      NIterate _ _ ctxs _ _ initN _ -> goHNodes ctxs || (not (nodeIsClosed initN) && goNode initN)
      NAnnotate _ _ inner -> not (nodeIsClosed inner) && goNode inner

    goHNodes :: HNodeArgs m specs -> Bool
    goHNodes HNNil = False
    goHNodes (HNCons n r) = (not (nodeIsClosed n) && goNode n) || goHNodes r

    goAcc :: AccumStmt m j c -> Bool
    goAcc = \case
      AccumWrite ix e -> goIx ix || goE e
      AccumParFor _ b body -> binderId b /= target && any goAcc body
      AccumWhen c body -> goE c || any goAcc body

    goSlice :: STMTabSlice m c -> Bool
    goSlice s =
      goE (smsRowOff s)
        || goE (smsColOff s)
        || goE (smsRows s)
        || goE (smsCols s)
        || goE (smsRowStride s)

    goST :: STStmt m -> Bool
    goST = \case
      STNewRef _ e -> goE e
      STWriteRef _ e -> goE e
      STNewMTab _ _ nd -> not (nodeIsClosed nd) && goNode nd
      STWriteMTab _ _ ix e -> goIx ix || goE e
      STAtomicAddMTab _ _ ix e -> goIx ix || goE e
      STFor _ b body -> binderId b /= target && any goST body
      STParFor _ b body -> binderId b /= target && any goST body
      STWhile c b -> goE c || any goST b
      STWhen c b -> goE c || any goST b
      STReduce _ _ b body _ -> binderId b /= target && goE body
      STContractUpdate _ _ sA sB sC _ -> goSlice sA || goSlice sB || goSlice sC

exprReadsAnyDigest :: Set.Set Digest -> RawExpr n a -> Bool
exprReadsAnyDigest digs = goE
  where
    goIx :: RawIx m k -> Bool
    goIx = \case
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
      _ -> False
    goH :: HExprArgs m ts -> Bool
    goH HANil = False
    goH (HACons e r) = goE e || goH r
    goE :: RawExpr m c -> Bool
    goE = \case
      EIndex _ n ix -> Set.member (rawNodeDigest n) digs || goIx ix
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x || goE y
      ECmp _ _ x y -> goE x || goE y
      ESelect _ c t f -> goE c || goE t || goE f
      EIf _ c t f -> goE c || goE t || goE f
      ELet _ _ r b -> goE r || goE b
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r im -> goE r || goE im
      EReduce _ _ _ _ b -> goE b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram stms (RawExprS r)) -> any goST stms || goE r
      EGuardedAffine _ _ ix _ b -> goIx ix || goE b
      _ -> False
    goSlice :: STMTabSlice m c -> Bool
    goSlice s =
      goE (smsRowOff s)
        || goE (smsColOff s)
        || goE (smsRows s)
        || goE (smsCols s)
        || goE (smsRowStride s)
    goST :: STStmt m -> Bool
    goST = \case
      STNewRef _ e -> goE e
      STWriteRef _ e -> goE e
      STNewMTab _ _ nd -> Set.member (rawNodeDigest nd) digs
      STWriteMTab _ _ ix e -> goIx ix || goE e
      STAtomicAddMTab _ _ ix e -> goIx ix || goE e
      STFor _ _ body -> any goST body
      STParFor _ _ body -> any goST body
      STWhile c b -> goE c || any goST b
      STWhen c b -> goE c || any goST b
      STReduce _ _ _ body _ -> goE body
      STContractUpdate _ _ sA sB sC _ -> goSlice sA || goSlice sB || goSlice sC

verifyHoistedReduces :: Int -> [HoistedReduce] -> [SomeClusterBinding l] -> Either String ()
verifyHoistedReduces outerIxVar hReds bs = do
  scAfter <- goReds IS.empty hReds
  let ixSet = if outerIxVar >= 0 then IS.singleton outerIxVar else IS.empty
  _ <-
    foldMSc
      ( \sc (SomeClusterBinding _ sv _ _ _ e) -> do
          runVerifyM (checkExpr (ScopeEnv ixSet sc IS.empty IS.empty) e)
          Right (IS.insert (nameId sv) sc)
      )
      scAfter
      bs
  Right ()
  where
    foldMSc _ s [] = Right s
    foldMSc f s (x : xs) = f s x >>= \s' -> foldMSc f s' xs

    goReds sc [] = Right sc
    goReds sc (HoistedReduce vid mon _ rVar body hLets guards : rest) = do
      when (vid > -100001) $
        Left ("HoistedReduce ID out of range: " <> show vid)
      when (IS.member vid sc) $
        Left ("Duplicate HoistedReduce ID: " <> show vid)
      scInner <-
        foldMSc
          ( \s (HoistedLet lid rhs) -> do
              when (outerIxVar >= 0 && exprMentionsIxVar outerIxVar rhs) $
                Left ("HoistedReduce inner let " <> show lid <> " mentions outerIxVar " <> show outerIxVar)
              runVerifyM (checkExpr (ScopeEnv IS.empty s IS.empty IS.empty) rhs)
              Right (IS.insert lid s)
          )
          sc
          hLets
      forM_ guards $ \g -> do
        when (outerIxVar >= 0 && exprMentionsIxVar outerIxVar g) $
          Left ("HoistedReduce guard mentions outerIxVar " <> show outerIxVar)
        runVerifyM (checkExpr (ScopeEnv IS.empty scInner IS.empty IS.empty) g)
      runVerifyM (checkMonoid (ScopeEnv IS.empty scInner IS.empty IS.empty) mon)
      when (outerIxVar >= 0 && outerIxVar /= rVar && exprMentionsIxVar outerIxVar body) $
        Left ("HoistedReduce " <> show vid <> " body mentions outerIxVar " <> show outerIxVar)
      runVerifyM (checkExpr (ScopeEnv (IS.singleton rVar) scInner IS.empty IS.empty) body)
      goReds (IS.insert vid sc) rest

verifyHoistedScalars :: Set.Set Digest -> Int -> [HoistedLet] -> [SomeClusterBinding l] -> Either String ()
verifyHoistedScalars writtenDigs outerIxVar hLets bs = do
  scAfter <- goLets IS.empty hLets
  let ixSet = if outerIxVar >= 0 then IS.singleton outerIxVar else IS.empty
  _ <-
    foldMSc
      ( \sc (SomeClusterBinding _ sv _ _ _ e) -> do
          runVerifyM (checkExpr (ScopeEnv ixSet sc IS.empty IS.empty) e)
          Right (IS.insert (nameId sv) sc)
      )
      scAfter
      bs
  Right ()
  where
    foldMSc _ s [] = Right s
    foldMSc f s (x : xs) = f s x >>= \s' -> foldMSc f s' xs

    goLets sc [] = Right sc
    goLets sc (HoistedLet vid rhs : rest) = do
      when (vid > -200001) $
        Left ("HoistedLet ID out of range: " <> show vid)
      when (IS.member vid sc) $
        Left ("Duplicate HoistedLet ID: " <> show vid)
      when (outerIxVar >= 0 && exprMentionsIxVar outerIxVar rhs) $
        Left ("HoistedLet " <> show vid <> " mentions outerIxVar " <> show outerIxVar)
      when (exprReadsAnyDigest writtenDigs rhs) $
        Left ("HoistedLet " <> show vid <> " reads a written digest!")
      runVerifyM (checkExpr (ScopeEnv IS.empty sc IS.empty IS.empty) rhs)
      goLets (IS.insert vid sc) rest

--------------------------------------------------------------------------------
-- 3. ClusterPlan Soundness Verifier
--------------------------------------------------------------------------------

resolveA :: Map.Map Digest Digest -> Digest -> Either String Digest
resolveA aliases = go (Map.size aliases + 1)
  where
    go 0 d = Left ("alias cycle detected at " <> show d)
    go n d = case Map.lookup d aliases of
      Just d' | d' /= d -> go (n - 1) d'
      _ -> Right d

resolveA' :: DigestAliases -> Digest -> Digest
resolveA' = resolveDigestKey

rangesOverlap :: (Int, Int) -> (Int, Int) -> Bool
rangesOverlap (a1, b1) (a2, b2) = a1 < b2 && a2 < b1 && a1 < b1 && a2 < b2

checkPairwiseDisjoint :: String -> [(String, Int, Int)] -> Either String ()
checkPairwiseDisjoint ctx segs =
  forM_ (zip [0 :: Int ..] segs) $ \(i, (l1, a1, b1)) ->
    forM_ (drop (i + 1) segs) $ \(l2, a2, b2) ->
      when (rangesOverlap (a1, b1) (a2, b2)) $
        Left (ctx <> ": overlapping byte ranges " <> l1 <> "=[" <> show a1 <> "," <> show b1 <> ") and " <> l2 <> "=[" <> show a2 <> "," <> show b2 <> ")")

physBufBytes ::
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Digest ->
  Int ->
  Int ->
  Int
physBufBytes lays lDims d nEl eB =
  let physEl = case (Map.lookup d lays, Map.lookup d lDims) of
        (Just lay, Just ds) -> layoutPhysicalSize ds lay
        _ -> nEl
   in align64 (physEl * eB)

verifyClusterPlan :: ClusterPlan -> Either String ()
verifyClusterPlan = verifyClusterPlanWithPre Set.empty

verifyClusterPlanWithPre :: Set.Set Digest -> ClusterPlan -> Either String ()
verifyClusterPlanWithPre preProduced cp = do
  let aliases = cpAliases cp
      cls = cpClusters cp
      scratch = cpScratchBytes cp
      lays = cpLayouts cp
      lDims = cpLayoutDims cp
  -- 1. Alias acyclicity
  let aliasMap = digestAliasesToMap aliases
  forM_ (Map.keys aliasMap) $ \k -> do
    _ <- resolveA aliasMap k
    pure ()

  when (scratch < 0) $
    Left ("negative cpScratchBytes: " <> show scratch)

  -- 2. Disjoint cpOutputSlices per output index (with true slice byte sizes!)
  let manifestSizeMap =
        Map.fromList
          [ (resolveA' aliases d, max 1 (nEl * max 1 eB))
            | cl <- cls,
              (d, nEl, eB) <- clusterManifestOutputs cl
          ]
      slicesByOut =
        IM.fromListWith
          (++)
          [ (outIdx, [(show d, byteOff, byteOff + Map.findWithDefault 1 (resolveA' aliases d) manifestSizeMap)])
            | (d, (outIdx, byteOff)) <- Map.toList (cpOutputSlices cp)
          ]
  forM_ (IM.toList slicesByOut) $ \(outIdx, entries) -> do
    forM_ entries $ \(lbl, off, _) ->
      when (off < 0) $
        Left ("negative cpOutputSlices offset for out " <> show outIdx <> " " <> lbl)
    checkPairwiseDisjoint ("cpOutputSlices[" <> show outIdx <> "]") entries

  -- 2b. Verify Kiselyov TopoClusters witness when present (and verifyClusterPlanTopo when no preProduced)
  when (Set.null preProduced) $ do
    case verifyClusterPlanTopo cp of
      Left topoErr -> Left ("verifyClusterPlanTopo failed: " <> show topoErr)
      Right _ -> pure ()
  case cpTopoWitness cp of
    Just wit
      | length (unTopoClusters wit) /= length cls ->
          Left ("cpTopoWitness length mismatch: witness=" <> show (length (unTopoClusters wit)) <> " vs clusters=" <> show (length cls))
    _ -> pure ()

  -- 3. Topological ordering & intermediate dependency coverage
  let allProduced =
        Set.union preProduced $
          Set.fromList
            [ resolveA' aliases d
              | cl <- cls,
                (d, _, _) <- clusterManifestOutputs cl
            ]
      directOuts =
        Set.fromList $
          map (resolveA' aliases) $
            Set.toList (cpOutputDigests cp) <> Map.keys (cpOutputSlices cp)

  let checkTopo _ [] = Right ()
      checkTopo avail (cl : rest) = do
        let deps = Set.map (resolveA' aliases) (clusterDeps aliases cl)
            outs = Set.fromList [resolveA' aliases d | (d, _, _) <- clusterManifestOutputs cl]
        forM_ (Set.toList deps) $ \dep ->
          when (Set.member dep allProduced && not (Set.member dep avail)) $
            Left ("topological violation: cluster " <> show (clusterId cl) <> " reads " <> show dep <> " before it is produced")
        checkTopo (Set.union avail outs) rest
  checkTopo preProduced cls

  -- 4. Slot alignment, bounds, and layout-aware physical sizing
  let checkSlot lbl d sl = do
        when (bsOffsetBytes sl < 0) $
          Left (lbl <> ": negative slot offset for " <> show d)
        when (bsOffsetBytes sl `mod` 64 /= 0) $
          Left (lbl <> ": unaligned slot offset " <> show (bsOffsetBytes sl) <> " for " <> show d)
        when (bsSizeBytes sl `mod` 64 /= 0) $
          Left (lbl <> ": unaligned slot size " <> show (bsSizeBytes sl) <> " for " <> show d)
        when (bsOffsetBytes sl + bsSizeBytes sl > scratch) $
          Left (lbl <> ": slot [" <> show (bsOffsetBytes sl) <> "," <> show (bsOffsetBytes sl + bsSizeBytes sl) <> ") exceeds cpScratchBytes=" <> show scratch <> " for " <> show d)

  forM_ (Map.toList (cpSlots cp)) $ \(d, sl) -> checkSlot "cpSlots" d sl
  forM_ (IM.toList (cpStepSlots cp)) $ \(t, sm) ->
    forM_ (Map.toList sm) $ \(d, sl) -> checkSlot ("cpStepSlots[" <> show t <> "]") d sl

  -- Check every non-output manifest output has a slot sized >= physical layout size
  forM_ (zip [0 :: Int ..] cls) $ \(t, cl) ->
    forM_ (clusterManifestOutputs cl) $ \(dRaw, nEl, eB) -> do
      let d = resolveA' aliases dRaw
          reqBytes = physBufBytes lays lDims d nEl eB
      unless (Set.member d directOuts) $ do
        let mSlot =
              if IM.null (cpStepSlots cp)
                then Map.lookup d (cpSlots cp)
                else IM.lookup t (cpStepSlots cp) >>= Map.lookup d
        case mSlot of
          Nothing ->
            Left ("missing BufferSlot for manifest intermediate " <> show d <> " at step " <> show t)
          Just sl ->
            when (bsSizeBytes sl < reqBytes) $
              Left ("undersized BufferSlot for " <> show d <> ": slot=" <> show (bsSizeBytes sl) <> " < phys=" <> show reqBytes)

  -- Check extra-scratch bounds
  forM_ (zip [0 :: Int ..] cls) $ \(t, cl) -> do
    let exB = clusterExtraScratchBytes cl
    when (exB > 0) $
      case IM.lookup t (cpExtraOffsets cp) of
        Just off -> do
          when (off < 0 || off `mod` 64 /= 0) $
            Left ("invalid cpExtraOffsets[" <> show t <> "]=" <> show off)
          when (off + align64 exB > scratch) $
            Left ("cpExtraOffsets[" <> show t <> "] range [" <> show off <> "," <> show (off + align64 exB) <> ") exceeds cpScratchBytes=" <> show scratch)
        Nothing -> pure ()

  -- 5. Mode-specific non-overlap liveness verification
  if not (IM.null (cpStepSlots cp))
    then verifyRematStepSlots aliases directOuts cp
    else
      if cpIsWavePacked cp
        then verifyWavefrontLiveness preProduced aliases directOuts cp
        else verifySerialLiveness preProduced aliases directOuts cp

  -- 6. Recursive verification of ClusterIterate sub-plans
  forM_ cls $ \case
    ClusterIterate {citStepPrePlan = mPre, citStepLoopPlan = mLoop} ->
      case (mPre, mLoop) of
        (Just preP, Just loopP) ->
          verifyIterateSplit Set.empty preP loopP
        (Nothing, Just loopP) ->
          verifyClusterPlan loopP
        _ -> pure ()
    _ -> pure ()

verifySerialLiveness ::
  Set.Set Digest ->
  DigestAliases ->
  Set.Set Digest ->
  ClusterPlan ->
  Either String ()
verifySerialLiveness preProduced aliases directOuts cp = do
  let cls = zip [0 :: Int ..] (cpClusters cp)
      slots = cpSlots cp
      -- Compute [firstDef, lastUse] for every digest in slots
      firstDef0 = Map.fromList [(d, -1 :: Int) | d <- Set.toList preProduced, Map.member d slots]
      firstDef =
        foldl
          ( \m (t, cl) ->
              foldl
                (\m2 (dRaw, _, _) -> Map.insertWith min (resolveA' aliases dRaw) t m2)
                m
                (clusterManifestOutputs cl)
          )
          firstDef0
          cls
      lastUse =
        foldl
          ( \m (t, cl) ->
              let rds = Set.map (resolveA' aliases) (clusterRawDeps aliases cl)
                  wrs = Set.fromList [resolveA' aliases d | (d, _, _) <- clusterManifestOutputs cl]
               in foldl (\m2 d -> Map.insertWith max d t m2) m (Set.toList (Set.union rds wrs))
          )
          firstDef
          cls
  forM_ cls $ \(t, cl) -> do
    let liveSlots =
          [ (show d, bsOffsetBytes sl, bsOffsetBytes sl + bsSizeBytes sl)
            | (d, sl) <- Map.toList slots,
              not (Set.member d directOuts),
              Just dT <- [Map.lookup d firstDef],
              Just uT <- [Map.lookup d lastUse],
              dT <= t && t <= uT
          ]
        exB = clusterExtraScratchBytes cl
        exSeg =
          if exB > 0
            then case IM.lookup t (cpExtraOffsets cp) of
              Just off -> [("extra@" <> show t, off, off + align64 exB)]
              Nothing -> []
            else []
    checkPairwiseDisjoint ("serial step " <> show t) (liveSlots <> exSeg)

verifyWavefrontLiveness ::
  Set.Set Digest ->
  DigestAliases ->
  Set.Set Digest ->
  ClusterPlan ->
  Either String ()
verifyWavefrontLiveness preProduced aliases directOuts cp = do
  let cls = cpClusters cp
      waved =
        if IM.size (cpClusterWaves cp) == length cls
          then [(IM.findWithDefault 0 t (cpClusterWaves cp), cl) | (t, cl) <- zip [0 :: Int ..] cls]
          else assignClusterWaves aliases cls
      slots = cpSlots cp
      firstDef0 = Map.fromList [(d, -1 :: Int) | d <- Set.toList preProduced, Map.member d slots]
      firstDefW =
        foldl
          ( \m (w, cl) ->
              foldl
                (\m2 (dRaw, _, _) -> Map.insertWith min (resolveA' aliases dRaw) w m2)
                m
                (clusterManifestOutputs cl)
          )
          firstDef0
          waved
      lastUseW =
        foldl
          ( \m (w, cl) ->
              let rds = Set.map (resolveA' aliases) (clusterRawDeps aliases cl)
                  wrs = Set.fromList [resolveA' aliases d | (d, _, _) <- clusterManifestOutputs cl]
               in foldl (\m2 d -> Map.insertWith max d w m2) m (Set.toList (Set.union rds wrs))
          )
          firstDefW
          waved
      maxW = foldl (\acc (w, _) -> max acc w) 0 waved
      byWave =
        IM.fromListWith
          (++)
          [(w, [(t, cl)]) | (t, (w, cl)) <- zip [0 :: Int ..] waved]
  forM_ [0 .. maxW] $ \w -> do
    let liveSlots =
          [ (show d, bsOffsetBytes sl, bsOffsetBytes sl + bsSizeBytes sl)
            | (d, sl) <- Map.toList slots,
              not (Set.member d directOuts),
              Just dW <- [Map.lookup d firstDefW],
              Just uW <- [Map.lookup d lastUseW],
              dW <= w && w <= uW
          ]
        exSegs =
          [ ("extra@" <> show t, off, off + align64 exB)
            | (t, cl) <- IM.findWithDefault [] w byWave,
              let exB = clusterExtraScratchBytes cl,
              exB > 0,
              Just off <- [IM.lookup t (cpExtraOffsets cp)]
          ]
    checkPairwiseDisjoint ("wave " <> show w) (liveSlots <> exSegs)

verifyRematStepSlots ::
  DigestAliases ->
  Set.Set Digest ->
  ClusterPlan ->
  Either String ()
verifyRematStepSlots aliases directOuts cp = do
  let cls = zip [0 :: Int ..] (cpClusters cp)
      allProduced =
        Set.fromList
          [ resolveA' aliases d
            | (_, cl) <- cls,
              (d, _, _) <- clusterManifestOutputs cl
          ]
  -- Track currently valid (not overwritten!) buffer slots: Map Digest (Int, Int)
  let simStep _ [] = Right ()
      simStep validMap ((t, cl) : rest) = do
        let stepMap = IM.findWithDefault Map.empty t (cpStepSlots cp)
            rds = Set.map (resolveA' aliases) (clusterDeps aliases cl)
            outs =
              [ resolveA' aliases d
                | (d, _, _) <- clusterManifestOutputs cl,
                  not (Set.member (resolveA' aliases d) directOuts)
              ]
        -- 1. Every intermediate dependency read at step t must be currently valid
        --    at the EXACT slot present in stepMap!
        readSegs <-
          mapM
            ( \d ->
                if Set.member d allProduced && not (Set.member d directOuts)
                  then case (Map.lookup d validMap, Map.lookup d stepMap) of
                    (Just (vLo, vHi), Just sl)
                      | bsOffsetBytes sl == vLo && bsOffsetBytes sl + bsSizeBytes sl == vHi ->
                          Right (show d, vLo, vHi)
                      | otherwise ->
                          Left ("remat step " <> show t <> ": read slot mismatch for " <> show d <> " valid=" <> show (vLo, vHi) <> " stepSlot=" <> show sl)
                    (Nothing, _) ->
                      Left ("remat step " <> show t <> ": dependency " <> show d <> " was clobbered or never produced before read")
                    (_, Nothing) ->
                      Left ("remat step " <> show t <> ": missing read slot in cpStepSlots for " <> show d)
                  else Right ("", 0, 0)
            )
            (Set.toList rds)
        -- 2. Every non-output written at step t has a slot in stepMap
        writeSegs <-
          mapM
            ( \d -> case Map.lookup d stepMap of
                Just sl -> Right (d, bsOffsetBytes sl, bsOffsetBytes sl + bsSizeBytes sl)
                Nothing -> Left ("remat step " <> show t <> ": missing write slot in cpStepSlots for " <> show d)
            )
            outs
        let exB = clusterExtraScratchBytes cl
            exSeg =
              if exB > 0
                then case IM.lookup t (cpExtraOffsets cp) of
                  Just off -> [("extra@" <> show t, off, off + align64 exB)]
                  Nothing -> []
                else []
        -- All active reads + writes + extra scratch at step t must be disjoint
        checkPairwiseDisjoint
          ("remat step " <> show t)
          ( filter (\(_, a, b) -> a < b) readSegs
              <> [(show d, a, b) | (d, a, b) <- writeSegs]
              <> exSeg
          )
        -- 3. Update validMap: any previously valid buffer whose range overlaps
        --    any write or extra-scratch at step t is clobbered (invalidated)!
        let clobberRanges = [(a, b) | (_, a, b) <- writeSegs] <> [(a, b) | (_, a, b) <- exSeg]
            surviving =
              Map.filter
                (\rng -> not (any (rangesOverlap rng) clobberRanges))
                validMap
            validNext =
              foldl (\m (d, a, b) -> Map.insert d (a, b) m) surviving writeSegs
        simStep validNext rest
  simStep Map.empty cls

-- | Verify the 'splitClusterPlanInvariant' contract for @(prePlan, loopPlan)@.
verifyIterateSplit ::
  Set.Set Text.Text ->
  ClusterPlan ->
  ClusterPlan ->
  Either String ()
verifyIterateSplit variantInputs preP loopP = do
  let aliases = cpAliases preP
      preOuts =
        Set.fromList
          [ resolveA' aliases d
            | cl <- cpClusters preP,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      loopOuts =
        Set.fromList
          [ resolveA' aliases d
            | cl <- cpClusters loopP,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      loopReads =
        Set.unions [Set.map (resolveA' aliases) (clusterRawDeps aliases cl) | cl <- cpClusters loopP]
      pinned = Set.intersection preOuts loopReads

  -- 1. prePlan clusters must be pure, invariant, and not overwritten by loopPlan
  forM_ (cpClusters preP) $ \cl -> do
    let ins = clusterInputNames aliases cl
    unless (Set.disjoint ins variantInputs) $
      Left ("prePlan cluster " <> show (clusterId cl) <> " depends on variant inputs: " <> show (Set.intersection ins variantInputs))
    case cl of
      ClusterKernelPrim {ckpCall = call}
        | kpPurity (kcSpec call) == PrimEffectful ->
            Left ("effectful ClusterKernelPrim hoisted into prePlan: " <> show (clusterId cl))
      _ -> pure ()
  unless (Set.disjoint preOuts loopOuts) $
    Left ("prePlan output overwritten in-place by loopPlan: " <> show (Set.intersection preOuts loopOuts))

  -- 2. Pinned buffers must have identical slots in prePlan and loopPlan
  let pinnedPeak =
        foldl
          ( \acc d -> case Map.lookup d (cpSlots preP) of
              Just sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)
              Nothing -> acc
          )
          0
          (Set.toList pinned)
  forM_ (Set.toList pinned) $ \d ->
    case (Map.lookup d (cpSlots preP), Map.lookup d (cpSlots loopP)) of
      (Just slPre, Just slLoop)
        | slPre == slLoop -> pure ()
        | otherwise ->
            Left ("pinned digest " <> show d <> " slot mismatch: pre=" <> show slPre <> " loop=" <> show slLoop)
      (a, b) ->
        Left ("pinned digest " <> show d <> " missing slot: pre=" <> show a <> " loop=" <> show b)

  -- 3. No non-pinned slot or extra-scratch in loopPlan may overlap [0, pinnedPeak)
  forM_ (Map.toList (cpSlots loopP)) $ \(d, sl) ->
    unless (Set.member d pinned) $
      when (bsOffsetBytes sl < pinnedPeak) $
        Left ("loopPlan own slot " <> show d <> " at " <> show (bsOffsetBytes sl) <> " overlaps pinned region [0," <> show pinnedPeak <> ")")
  forM_ (IM.toList (cpExtraOffsets loopP)) $ \(t, off) ->
    when (off < pinnedPeak) $
      Left ("loopPlan extra offset at step " <> show t <> " (" <> show off <> ") overlaps pinned region [0," <> show pinnedPeak <> ")")

  -- 4. Independently verify both prePlan and loopPlan (with preOuts pre-produced)
  verifyClusterPlan preP
  verifyClusterPlanWithPre preOuts loopP

--------------------------------------------------------------------------------
-- 4. Low-Level Packing & Scheduling Verifiers
--------------------------------------------------------------------------------

verifyPackedIntervals ::
  [(Int, Int, Digest, Int, Int, Int)] ->
  Map.Map Digest BufferSlot ->
  Int ->
  Either String ()
verifyPackedIntervals reqs slotMap peak = do
  when (peak < 0 || peak `mod` 64 /= 0) $
    Left ("verifyPackedIntervals: invalid peak=" <> show peak)
  forM_ reqs $ \(defT, endT, d, sz, _, _) -> do
    let szA = align64 sz
    case Map.lookup d slotMap of
      Nothing -> Left ("verifyPackedIntervals: missing digest " <> show d)
      Just sl -> do
        when (bsOffsetBytes sl < 0 || bsOffsetBytes sl `mod` 64 /= 0) $
          Left ("verifyPackedIntervals: unaligned offset for " <> show d)
        when (bsSizeBytes sl < szA) $
          Left ("verifyPackedIntervals: slot too small for " <> show d)
        when (bsOffsetBytes sl + bsSizeBytes sl > peak) $
          Left ("verifyPackedIntervals: slot exceeds peak " <> show peak)
        when (defT > endT) $
          Left ("verifyPackedIntervals: inverted interval for " <> show d)
  -- Check pairwise non-overlap for any two overlapping time intervals
  let items = zip [0 :: Int ..] reqs
  forM_ items $ \(i, (d1, e1, dig1, _, _, _)) ->
    forM_ (drop (i + 1) items) $ \(_, (d2, e2, dig2, _, _, _)) ->
      when (d1 <= e2 && d2 <= e1 && dig1 /= dig2) $ do
        let sl1 = slotMap Map.! dig1
            sl2 = slotMap Map.! dig2
            r1 = (bsOffsetBytes sl1, bsOffsetBytes sl1 + bsSizeBytes sl1)
            r2 = (bsOffsetBytes sl2, bsOffsetBytes sl2 + bsSizeBytes sl2)
        when (rangesOverlap r1 r2) $
          Left ("verifyPackedIntervals: live intervals " <> show (d1, e1) <> " and " <> show (d2, e2) <> " overlap at " <> show r1 <> " vs " <> show r2)

verifyContractScratch ::
  Hypergraph ->
  ContractionTree ->
  ContractScratchPlan ->
  [ContractWaveStep] ->
  Either String ()
verifyContractScratch = verifyContractScratchWith False

verifyContractScratchWavefront ::
  Hypergraph ->
  ContractionTree ->
  ContractScratchPlan ->
  [ContractWaveStep] ->
  Either String ()
verifyContractScratchWavefront = verifyContractScratchWith True

verifyContractScratchWith ::
  Bool ->
  Hypergraph ->
  ContractionTree ->
  ContractScratchPlan ->
  [ContractWaveStep] ->
  Either String ()
verifyContractScratchWith checkWaveOverlap hg tree csp waveSteps = do
  let verts = hgVerts hg
      elemB = hgElemBytes hg
      spanBytes ls =
        let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 ls
         in align64 (nOut * elemB)
      go :: Bool -> Int -> ContractionTree -> (Int, Maybe (Int, Int), [(Int, Int, Int, Int)])
      go isRoot st0 (CLeaf eid survLs) =
        let rawLs = maybe [] heLabels (IM.lookup eid (hgEdges hg))
            needsBuf = not isRoot && rawLs /= survLs
            sz = spanBytes survLs
         in if needsBuf then (st0 + 1, Just (st0, sz), []) else (st0 + 1, Nothing, [])
      go isRoot st0 (CBinary m l r) =
        let (st1, mL, ivsL) = go False st0 l
            (st2, mR, ivsR) = go False st1 r
            parentStep = st2
            childIvs = [(defS, parentStep, defS, sz) | Just (defS, sz) <- [mL, mR]]
            outSz = spanBytes (bsOutLabels m)
         in if isRoot
              then (parentStep + 1, Nothing, ivsL <> ivsR <> childIvs)
              else (parentStep + 1, Just (parentStep, outSz), ivsL <> ivsR <> childIvs)
      (_, _, ivs) = go True 0 tree
      offs = cspOffsets csp
      peak = cspPeakBytes csp
  forM_ ivs $ \(_, _, nid, sz) ->
    case IM.lookup nid offs of
      Nothing -> Left ("verifyContractScratch: missing offset for step " <> show nid)
      Just off -> do
        when (off < 0 || off `mod` 64 /= 0) $
          Left ("verifyContractScratch: unaligned offset " <> show off)
        when (off + sz > peak) $
          Left ("verifyContractScratch: step " <> show nid <> " exceeds peak " <> show peak)
  unless checkWaveOverlap $
    forM_ (zip [0 :: Int ..] ivs) $ \(i, (d1, e1, n1, s1)) ->
      forM_ (drop (i + 1) ivs) $ \(d2, e2, n2, s2) ->
        when (d1 <= e2 && d2 <= e1) $ do
          let o1 = offs IM.! n1
              o2 = offs IM.! n2
          when (rangesOverlap (o1, o1 + s1) (o2, o2 + s2)) $
            Left ("verifyContractScratch: overlapping live subtrees " <> show n1 <> " and " <> show n2)
  -- Verify wavefront causality: every CStepBuf child has strictly smaller wave
  -- than its consumer, OR shares the exact same wave on a valid pointwise
  -- elementwise chain (null bsK, identical output labels, and cid < sid).
  let waveOf = IM.fromList [(cwsStepId s, cwsWave s) | s <- waveSteps]
  forM_ waveSteps $ \case
    CWaveBinary {cwsStepId = sid, cwsWave = w, cwsMeta = meta, cwsLhs = lhs, cwsRhs = rhs} -> do
      let checkSrc = \case
            CStepOperand _ -> Right ()
            CStepBuf cid cLs ->
              case IM.lookup cid waveOf of
                Nothing -> Left ("verifyContractScratch: missing wave for child " <> show cid)
                Just cw ->
                  let validSameWaveChain =
                        cw == w && null (bsK meta) && bsOutLabels meta == cLs && cid < sid
                   in when (cw > w || (cw == w && not validSameWaveChain)) $
                        Left ("verifyContractScratch: wave violation child " <> show cid <> " (w=" <> show cw <> ") vs parent " <> show sid <> " (w=" <> show w <> ")")
      checkSrc lhs
      checkSrc rhs
    CWaveLeaf {} -> Right ()
  -- Also verify wave-level buffer non-overlap across all concurrent wave lifetimes
  when checkWaveOverlap $ do
    let bufSizeByStep = IM.fromList [(nid, sz) | (_, _, nid, sz) <- ivs]
        lastWaveUse0 =
          IM.fromList [(cwsStepId s, cwsWave s) | s <- waveSteps, IM.member (cwsStepId s) bufSizeByStep]
        lastWaveUse =
          foldl
            ( \m s -> case s of
                CWaveBinary {cwsWave = w, cwsLhs = lhs, cwsRhs = rhs} ->
                  let bump m' = \case
                        CStepBuf cid _ -> IM.insertWith max cid w m'
                        CStepOperand _ -> m'
                   in bump (bump m lhs) rhs
                CWaveLeaf {} -> m
            )
            lastWaveUse0
            waveSteps
        waveBufIvs =
          [ (wDef, IM.findWithDefault wDef sid lastWaveUse, sid, sz)
            | s <- waveSteps,
              let sid = cwsStepId s,
              let wDef = cwsWave s,
              Just sz <- [IM.lookup sid bufSizeByStep]
          ]
    forM_ (zip [0 :: Int ..] waveBufIvs) $ \(i, (dw1, uw1, n1, s1)) ->
      forM_ (drop (i + 1) waveBufIvs) $ \(dw2, uw2, n2, s2) ->
        when (dw1 <= uw2 && dw2 <= uw1) $ do
          let o1 = offs IM.! n1
              o2 = offs IM.! n2
          when (rangesOverlap (o1, o1 + s1) (o2, o2 + s2)) $
            Left ("verifyContractScratch: wave-level overlapping live buffers step " <> show n1 <> " (waves " <> show (dw1, uw1) <> ") and step " <> show n2 <> " (waves " <> show (dw2, uw2) <> ")")

verifySTMTabPlan ::
  [STStmt n] ->
  STMTabPlan ->
  Either String ()
verifySTMTabPlan stms plan = do
  let written = collectWrittenMTabs stms
      ro = stmpReadOnlyIds plan
      skipInit = stmpSkipInitIds plan
      dirOut = stmpDirectOutIds plan
      topAllocCounts =
        foldl
          (\m s -> case s of STNewMTab tid _ _ -> IM.insertWith (+) (nameId tid) (1 :: Int) m; _ -> m)
          IM.empty
          stms
  -- 1. No MTab marked read-only may ever be written
  forM_ (IS.toList ro) $ \tid -> do
    when (IS.member tid written) $
      Left ("verifySTMTabPlan: read-only MTab " <> show tid <> " is written in STStmts!")
    when (IM.member tid dirOut) $
      Left ("verifySTMTabPlan: MTab " <> show tid <> " is both read-only and direct-out!")
  -- 2. Direct-out map must not map two different MTabs to the same output digest
  let dirDigs = IM.elems dirOut
  when (length dirDigs /= Set.size (Set.fromList dirDigs)) $
    Left ("verifySTMTabPlan: duplicate output digests in stmpDirectOutIds: " <> show dirDigs)
  -- 3. Every MTab in stmpSkipInitIds must be uniquely top-allocated, written, and not read-only
  forM_ (IS.toList skipInit) $ \tid -> do
    when (IM.findWithDefault 0 tid topAllocCounts /= 1) $
      Left ("verifySTMTabPlan: skipInit MTab " <> show tid <> " is not uniquely top-level allocated")
    when (IS.member tid ro) $
      Left ("verifySTMTabPlan: MTab " <> show tid <> " is both skipInit and read-only!")
    unless (IS.member tid written) $
      Left ("verifySTMTabPlan: skipInit MTab " <> show tid <> " is never written!")
  where
    collectWrittenMTabs :: [STStmt m] -> IS.IntSet
    collectWrittenMTabs = foldMap go
      where
        go :: STStmt m -> IS.IntSet
        go = \case
          STWriteMTab tid _ _ _ -> IS.singleton (nameId tid)
          STAtomicAddMTab tid _ _ _ -> IS.singleton (nameId tid)
          STContractUpdate _ _ _ _ sC _ -> IS.singleton (nameId (smsTabId sC))
          STFor _ _ b -> collectWrittenMTabs b
          STParFor _ _ b -> collectWrittenMTabs b
          STWhile _ b -> collectWrittenMTabs b
          STWhen _ b -> collectWrittenMTabs b
          _ -> IS.empty
