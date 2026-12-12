{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Backend-neutral grid synchronization, memory-region hazard analysis,
-- minimum-barrier wavefront scheduling, and lazy per-'MTab' 'TensorST'
-- synchronization tracking ('STSyncState'), shared by both
-- "Janus.Tensor.Lower.CUDA" and "Janus.Tensor.Lower.CPU.Grid".
module Janus.Tensor.Lower.GridSync
  ( -- * Memory Region Hazard Analysis & Wavefront Scheduling
    GridMemRegion (..),
    gridRegionsOverlap,
    gridRegionSameLayout,
    anyRegionOverlap,
    GridStageAccess (..),
    resolveDigestAlias,
    exprReadsDigestOnlyAtVar,
    gridHazardKind,
    scheduleGridWaves,

    -- * Lazy Per-MTab TensorST Barrier State
    STSyncState (..),
    stSyncEmpty,
    stSyncJoin,
    stHasHazard,
    stSyncMark,
    stSyncAfter,
    ixReadMTabs,
    exprReadMTabs,
    stContractSliceMTabs,
    stmtsReadWriteMTabs,
    stStmtsExitState,
    isCoalesceableSerialST,
    stMultiOutsNeedCopy,
    stMultiOutsDirty,
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Janus.Tensor.Compile.Cluster (SomeSTInit (..))
import Janus.Tensor.IR
  ( Digest,
    HExprArgs (..),
    IxExpr (..),
    RawExpr (..),
    STMTabSlice (..),
    STOutSpecs (..),
    STProgram (..),
    STStmt (..),
    rawExprDigest,
    rawNodeDigest,
  )
import Janus.Tensor.Index (DimEnv, sixEvalSize)

--------------------------------------------------------------------------------
-- 1. Physical Memory Region Hazard Analysis & Wavefront Scheduling
--------------------------------------------------------------------------------

-- | Physical memory region touched by a cooperative grid stage or cluster,
-- used for exact RAW / WAR / WAW hazard detection and minimum-barrier
-- wavefront scheduling. The trailing @Int@ on buffer regions records element
-- byte size (or @0@ when unknown) so same-index pointwise WAR / WAW reuse can
-- be proven thread-local.
data GridMemRegion
  = GMRScratch !Int !Int !Int
  | GMROutWhole !Digest !Int
  | GMROutSlice !Int !Int !Int !Int
  | GMROutAll !Int
  | GMRCoopRed
  deriving (Eq, Ord, Show)

gridRegionsOverlap :: GridMemRegion -> GridMemRegion -> Bool
gridRegionsOverlap (GMRScratch a1 a2 _) (GMRScratch b1 b2 _) = a1 < b2 && b1 < a2
gridRegionsOverlap (GMROutWhole d1 _) (GMROutWhole d2 _) = d1 == d2
gridRegionsOverlap (GMROutAll i1) (GMROutAll i2) = i1 == i2
gridRegionsOverlap (GMROutAll i1) (GMROutSlice i2 _ _ _) = i1 == i2
gridRegionsOverlap (GMROutSlice i1 _ _ _) (GMROutAll i2) = i1 == i2
gridRegionsOverlap (GMROutSlice i1 a1 a2 _) (GMROutSlice i2 b1 b2 _) = i1 == i2 && a1 < b2 && b1 < a2
gridRegionsOverlap GMRCoopRed GMRCoopRed = True
gridRegionsOverlap _ _ = False

gridRegionSameLayout :: GridMemRegion -> GridMemRegion -> Bool
gridRegionSameLayout (GMRScratch a1 a2 eb1) (GMRScratch b1 b2 eb2) =
  a1 == b1 && a2 == b2 && eb1 == eb2 && eb1 > 0
gridRegionSameLayout (GMROutWhole d1 eb1) (GMROutWhole d2 eb2) =
  d1 == d2 && eb1 == eb2 && eb1 > 0
gridRegionSameLayout (GMROutSlice i1 a1 a2 eb1) (GMROutSlice i2 b1 b2 eb2) =
  i1 == i2 && a1 == b1 && a2 == b2 && eb1 == eb2 && eb1 > 0
gridRegionSameLayout _ _ = False

anyRegionOverlap :: [GridMemRegion] -> [GridMemRegion] -> Bool
anyRegionOverlap rs1 rs2 = any (\r1 -> any (gridRegionsOverlap r1) rs2) rs1

data GridStageAccess = GridStageAccess
  { gsaReadDigs :: !(Map.Map Digest GridMemRegion),
    gsaWriteDigs :: !(Map.Map Digest GridMemRegion),
    gsaExtraReads :: ![GridMemRegion],
    gsaExtraWrites :: ![GridMemRegion],
    gsaPointwiseN :: !(Maybe Int),
    gsaLocalReadDigs :: !(Set.Set Digest),
    gsaThread0Only :: !Bool,
    gsaBlock0Only :: !Bool
  }

resolveDigestAlias :: Map.Map Digest Digest -> Digest -> Digest
resolveDigestAlias aliases d =
  case Map.lookup d aliases of
    Just d' | d' /= d -> resolveDigestAlias aliases d'
    _ -> d

-- | True iff EVERY reference to canonical digest @targetDig@ inside @expr@ is
-- a direct same-index read @EIndex _ srcNode (RIxVar ixVar _)@ outside any
-- 'EReduce' / 'ERunSTScalar'.
exprReadsDigestOnlyAtVar :: Map.Map Digest Digest -> Digest -> Int -> RawExpr a -> Bool
exprReadsDigestOnlyAtVar aliases targetDig ixVar = goE
  where
    resolveA = resolveDigestAlias aliases
    goH :: HExprArgs ts -> Bool
    goH HANil = True
    goH (HACons e rest) = goE e && goH rest
    ixHasNoTarget :: IxExpr k -> Bool
    ixHasNoTarget = \case
      RIxPair a b -> ixHasNoTarget a && ixHasNoTarget b
      RIxFst p -> ixHasNoTarget p
      RIxSnd p -> ixHasNoTarget p
      RIxInL _ a -> ixHasNoTarget a
      RIxInR _ b -> ixHasNoTarget b
      RIxTag _ a -> ixHasNoTarget a
      RIxUntag a -> ixHasNoTarget a
      RIxApplyIso _ a -> ixHasNoTarget a
      RIxApplyPrism _ a -> ixHasNoTarget a
      RIxFromOrd _ e -> exprHasNoTarget e
      _ -> True
    exprHasNoTarget :: RawExpr b -> Bool
    exprHasNoTarget = \case
      EIndex _ n ix -> resolveA (rawNodeDigest n) /= targetDig && ixHasNoTarget ix
      EOrd _ ix -> ixHasNoTarget ix
      EUnOp _ _ x -> exprHasNoTarget x
      EBinOp _ _ x y -> exprHasNoTarget x && exprHasNoTarget y
      ECmp _ _ x y -> exprHasNoTarget x && exprHasNoTarget y
      ESelect _ c t f -> exprHasNoTarget c && exprHasNoTarget t && exprHasNoTarget f
      EIf _ c t f -> exprHasNoTarget c && exprHasNoTarget t && exprHasNoTarget f
      ELet _ _ r b -> exprHasNoTarget r && exprHasNoTarget b
      ECast _ x -> exprHasNoTarget x
      ERealPart _ x -> exprHasNoTarget x
      EImagPart _ x -> exprHasNoTarget x
      EMkComplex _ r i -> exprHasNoTarget r && exprHasNoTarget i
      EReduce _ _ _ _ b -> exprHasNoTarget b
      EScalarPrim _ _ args -> hNoTarget args
      EAnnotate _ _ x -> exprHasNoTarget x
      EReadMTab _ _ _ ix -> ixHasNoTarget ix
      ERunSTScalar {} -> False
      EGuardedAffine _ _ ix _ b -> ixHasNoTarget ix && exprHasNoTarget b
      _ -> True
    hNoTarget :: HExprArgs ts -> Bool
    hNoTarget HANil = True
    hNoTarget (HACons e rest) = exprHasNoTarget e && hNoTarget rest
    goE :: RawExpr b -> Bool
    goE = \case
      EIndex _ n ix
        | resolveA (rawNodeDigest n) == targetDig ->
            case ix of
              RIxVar v _ -> v == ixVar
              _ -> False
        | otherwise -> ixHasNoTarget ix
      EOrd _ ix -> ixHasNoTarget ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x && goE y
      ECmp _ _ x y -> goE x && goE y
      ESelect _ c t f -> goE c && goE t && goE f
      EIf _ c t f -> goE c && goE t && goE f
      ELet _ _ r b -> goE r && goE b
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r && goE i
      EReduce _ _ _ _ b -> exprHasNoTarget b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadMTab _ _ _ ix -> ixHasNoTarget ix
      ERunSTScalar {} -> False
      EGuardedAffine _ _ ix _ b -> ixHasNoTarget ix && goE b
      _ -> True

-- | Classify the hazard edge from earlier item @a@ to later item @b@:
-- @2@ = hard edge (requires 'syncGrid' between @a@ and @b@),
-- @1@ = soft thread-local edge (same wave allowed, must keep @a@ before @b@),
-- @0@ = completely independent.
gridHazardKind :: GridStageAccess -> GridStageAccess -> Int
gridHazardKind a b =
  let allW_a = Map.elems (gsaWriteDigs a) <> gsaExtraWrites a
      allR_a = Map.elems (gsaReadDigs a) <> gsaExtraReads a
      allW_b = Map.elems (gsaWriteDigs b) <> gsaExtraWrites b
      allR_b = Map.elems (gsaReadDigs b) <> gsaExtraReads b
      anyHazard =
        anyRegionOverlap allW_a allR_b
          || anyRegionOverlap allR_a allW_b
          || anyRegionOverlap allW_a allW_b
   in if not anyHazard
        then 0
        else
          if gsaThread0Only a && gsaThread0Only b
            then 1
            else
              let extraHazard =
                    anyRegionOverlap (gsaExtraWrites a) allR_b
                      || anyRegionOverlap allW_a (gsaExtraReads b)
                      || anyRegionOverlap (gsaExtraReads a) allW_b
                      || anyRegionOverlap allR_a (gsaExtraWrites b)
                      || anyRegionOverlap (gsaExtraWrites a) allW_b
                      || anyRegionOverlap allW_a (gsaExtraWrites b)
               in if extraHazard
                    then 2
                    else
                      let samePt = case (gsaPointwiseN a, gsaPointwiseN b) of
                            (Just na, Just nb) -> na == nb && na > 1
                            _ -> False
                          checkPairs f ps1 ps2 =
                            foldl
                              ( \acc p1 ->
                                  if acc == 2
                                    then 2
                                    else foldl (\acc2 p2 -> max acc2 (f p1 p2)) acc ps2
                              )
                              0
                              ps1
                          wA = Map.toList (gsaWriteDigs a)
                          rA = Map.toList (gsaReadDigs a)
                          wB = Map.toList (gsaWriteDigs b)
                          rB = Map.toList (gsaReadDigs b)
                          rawH =
                            checkPairs
                              ( \(dA, r1) (dB, r2) ->
                                  if not (gridRegionsOverlap r1 r2)
                                    then 0
                                    else
                                      if samePt && dA == dB && Set.member dB (gsaLocalReadDigs b) && gridRegionSameLayout r1 r2
                                        then 1
                                        else 2
                              )
                              wA
                              rB
                          warH =
                            if rawH == 2
                              then 2
                              else
                                checkPairs
                                  ( \(dA, r1) (_, r2) ->
                                      if not (gridRegionsOverlap r1 r2)
                                        then 0
                                        else
                                          if samePt && Set.member dA (gsaLocalReadDigs a) && gridRegionSameLayout r1 r2
                                            then 1
                                            else 2
                                  )
                                  rA
                                  wB
                          wawH =
                            if max rawH warH == 2
                              then 2
                              else
                                checkPairs
                                  ( \(_, r1) (_, r2) ->
                                      if not (gridRegionsOverlap r1 r2)
                                        then 0
                                        else
                                          if samePt && gridRegionSameLayout r1 r2
                                            then 1
                                            else 2
                                  )
                                  wA
                                  wB
                       in max rawH (max warH wawH)

-- | Partition an ordered list of @(item, GridStageAccess)@ into minimum-barrier
-- wavefronts preserving every RAW / WAR / WAW dependency and keeping
-- same-index thread-local pointwise and @tid0 == 0@ producer->consumer pairs
-- in the same wave.
scheduleGridWaves :: [(a, GridStageAccess)] -> [[(a, GridStageAccess)]]
scheduleGridWaves [] = []
scheduleGridWaves items =
  let indexed = zip [0 :: Int ..] items
      go [] accWaves = accWaves
      go ((j, (_, accJ)) : rest) accWaves =
        let wj =
              foldl
                ( \best (i, (_, accI)) ->
                    let wi = IM.findWithDefault 0 i accWaves
                     in case gridHazardKind accI accJ of
                          2 -> max best (wi + 1)
                          1 -> max best wi
                          _ -> best
                )
                0
                (take j indexed)
         in go rest (IM.insert j wj accWaves)
      waveMap = go indexed IM.empty
      grouped =
        foldl
          (\mp (idx, pair) -> IM.insertWith (\new old -> old <> new) (IM.findWithDefault 0 idx waveMap) [pair] mp)
          IM.empty
          indexed
   in map snd (IM.toAscList grouped)

--------------------------------------------------------------------------------
-- 2. Lazy Per-MTab TensorST Barrier State
--------------------------------------------------------------------------------

-- | Per-'MTab' lazy synchronization hazard state inside a cooperative
-- 'TensorST' block: @stDirtyW@ tracks 'MTab' IDs written since the last
-- collective barrier and @stDirtyR@ tracks 'MTab' IDs read since the last
-- collective barrier. A barrier is emitted ONLY on demand when a RAW, WAR,
-- or WAW hazard actually occurs on a shared 'MTab' ID.
data STSyncState = STSyncState
  { stDirtyW :: !IS.IntSet,
    stDirtyR :: !IS.IntSet
  }
  deriving (Eq, Show)

stSyncEmpty :: STSyncState
stSyncEmpty = STSyncState IS.empty IS.empty

stSyncJoin :: STSyncState -> STSyncState -> STSyncState
stSyncJoin (STSyncState w1 r1) (STSyncState w2 r2) =
  STSyncState (IS.union w1 w2) (IS.union r1 r2)

stHasHazard :: STSyncState -> IS.IntSet -> IS.IntSet -> Bool
stHasHazard (STSyncState dW dR) rSet wSet =
  not (IS.disjoint dW rSet)
    || not (IS.disjoint dR wSet)
    || not (IS.disjoint dW wSet)

stSyncMark :: STSyncState -> IS.IntSet -> IS.IntSet -> STSyncState
stSyncMark (STSyncState dW dR) rSet wSet =
  STSyncState (IS.union dW wSet) (IS.union dR rSet)

stSyncAfter :: STSyncState -> IS.IntSet -> IS.IntSet -> STSyncState
stSyncAfter st rSet wSet
  | stHasHazard st rSet wSet = STSyncState wSet rSet
  | otherwise = stSyncMark st rSet wSet

ixReadMTabs :: IxExpr k -> IS.IntSet
ixReadMTabs = \case
  RIxPair a b -> IS.union (ixReadMTabs a) (ixReadMTabs b)
  RIxFst p -> ixReadMTabs p
  RIxSnd p -> ixReadMTabs p
  RIxInL _ a -> ixReadMTabs a
  RIxInR _ b -> ixReadMTabs b
  RIxTag _ a -> ixReadMTabs a
  RIxUntag a -> ixReadMTabs a
  RIxApplyIso _ a -> ixReadMTabs a
  RIxApplyPrism _ a -> ixReadMTabs a
  RIxFromOrd _ e -> exprReadMTabs e
  _ -> IS.empty

exprReadMTabs :: RawExpr a -> IS.IntSet
exprReadMTabs root = fst (go Set.empty root)
  where
    goH :: Set.Set Digest -> HExprArgs ts -> (IS.IntSet, Set.Set Digest)
    goH s HANil = (IS.empty, s)
    goH s (HACons e rest) =
      let (r1, s1) = go s e
          (r2, s2) = goH s1 rest
       in (IS.union r1 r2, s2)
    go2 :: forall c d. Set.Set Digest -> RawExpr c -> RawExpr d -> (IS.IntSet, Set.Set Digest)
    go2 s x y =
      let (r1, s1) = go s x
          (r2, s2) = go s1 y
       in (IS.union r1 r2, s2)
    go3 :: forall c d. Set.Set Digest -> RawExpr Bool -> RawExpr c -> RawExpr d -> (IS.IntSet, Set.Set Digest)
    go3 s c t f =
      let (r1, s1) = go s c
          (r2, s2) = go2 s1 t f
       in (IS.union r1 r2, s2)
    go :: Set.Set Digest -> RawExpr b -> (IS.IntSet, Set.Set Digest)
    go s expr
      | Set.member ed s = (IS.empty, s)
      | otherwise =
          let s0 = Set.insert ed s
           in case expr of
                EReadMTab _ tid _ ix -> (IS.insert tid (ixReadMTabs ix), s0)
                EOrd _ ix -> (ixReadMTabs ix, s0)
                EIndex _ _ ix -> (ixReadMTabs ix, s0)
                EUnOp _ _ x -> go s0 x
                EBinOp _ _ x y -> go2 s0 x y
                ECmp _ _ x y -> go2 s0 x y
                ESelect _ c t f -> go3 s0 c t f
                EIf _ c t f -> go3 s0 c t f
                ELet _ _ r b -> go2 s0 r b
                ECast _ x -> go s0 x
                ERealPart _ x -> go s0 x
                EImagPart _ x -> go s0 x
                EMkComplex _ r i -> go2 s0 r i
                EReduce _ _ _ _ b -> go s0 b
                EScalarPrim _ _ args -> goH s0 args
                EAnnotate _ _ x -> go s0 x
                ERunSTScalar _ (STProgram stms res) ->
                  let (rS, _) = stmtsReadWriteMTabs IM.empty stms
                      (rE, s1) = go s0 res
                   in (IS.union rS rE, s1)
                EGuardedAffine _ _ ix _ b ->
                  let (rB, s1) = go s0 b
                   in (IS.union (ixReadMTabs ix) rB, s1)
                _ -> (IS.empty, s0)
      where
        ed = rawExprDigest expr

stContractSliceMTabs :: STMTabSlice a -> STMTabSlice a -> STMTabSlice a -> (IS.IntSet, IS.IntSet)
stContractSliceMTabs sA sB sC =
  let sliceExprs s = IS.unions (map exprReadMTabs [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s])
      rSet = IS.unions [IS.fromList [smsTabId sA, smsTabId sB, smsTabId sC], sliceExprs sA, sliceExprs sB, sliceExprs sC]
      wSet = IS.singleton (smsTabId sC)
   in (rSet, wSet)

stmtsReadWriteMTabs :: IM.IntMap SomeSTInit -> [STStmt] -> (IS.IntSet, IS.IntSet)
stmtsReadWriteMTabs inits = foldl' step (IS.empty, IS.empty)
  where
    step (!rAcc, !wAcc) = \case
      STNewRef _ e -> (IS.union rAcc (exprReadMTabs e), wAcc)
      STWriteRef _ e -> (IS.union rAcc (exprReadMTabs e), wAcc)
      STNewMTab tid _ _ ->
        let rInit = case IM.lookup tid inits of
              Just (SomeSTInit _ _ e) -> exprReadMTabs e
              Nothing -> IS.empty
         in (IS.union rAcc rInit, IS.insert tid wAcc)
      STWriteMTab tid _ ix e ->
        (IS.union rAcc (IS.union (ixReadMTabs ix) (exprReadMTabs e)), IS.insert tid wAcc)
      STFor _ _ b ->
        let (rB, wB) = stmtsReadWriteMTabs inits b
         in (IS.union rAcc rB, IS.union wAcc wB)
      STWhile c b ->
        let (rB, wB) = stmtsReadWriteMTabs inits b
         in (IS.union rAcc (IS.union (exprReadMTabs c) rB), IS.union wAcc wB)
      STWhen c b ->
        let (rB, wB) = stmtsReadWriteMTabs inits b
         in (IS.union rAcc (IS.union (exprReadMTabs c) rB), IS.union wAcc wB)
      STParFor _ _ b ->
        let (rB, wB) = stmtsReadWriteMTabs inits b
         in (IS.union rAcc rB, IS.union wAcc wB)
      STReduce _ _ _ e _ -> (IS.union rAcc (exprReadMTabs e), wAcc)
      STContractUpdate _ _ sA sB sC _ ->
        let (rC, wC) = stContractSliceMTabs sA sB sC
         in (IS.union rAcc rC, IS.union wAcc wC)

-- | Exact static simulator of 'STSyncState' transitions across 'STStmt' lists,
-- used to compute sound post-fixpoint entry/exit states for 'STFor', 'STWhile',
-- and 'STWhen'.
stStmtsExitState :: DimEnv -> IM.IntMap SomeSTInit -> STSyncState -> [STStmt] -> STSyncState
stStmtsExitState _ _ cur [] = cur
stStmtsExitState dEnv inits cur stms@(s : rest) =
  let (serialRun, restAfterSerial) = span isCoalesceableSerialST stms
   in if not (null serialRun)
        then
          let (rSet, wSet) = stmtsReadWriteMTabs inits serialRun
           in stStmtsExitState dEnv inits (stSyncAfter cur rSet wSet) restAfterSerial
        else
          let nextSt = case s of
                STNewRef _ (EReduce {}) -> stSyncEmpty
                STNewRef _ e -> stSyncAfter cur (exprReadMTabs e) IS.empty
                STWriteRef _ (EReduce {}) -> stSyncEmpty
                STWriteRef _ e -> stSyncAfter cur (exprReadMTabs e) IS.empty
                STNewMTab tid _ _ ->
                  let rInit = case IM.lookup tid inits of
                        Just (SomeSTInit _ _ e) -> exprReadMTabs e
                        Nothing -> IS.empty
                   in stSyncJoin cur (stSyncAfter cur rInit (IS.singleton tid))
                STWriteMTab tid _ ix e ->
                  stSyncAfter cur (IS.union (ixReadMTabs ix) (exprReadMTabs e)) (IS.singleton tid)
                STParFor _ _ b ->
                  let (rSet, wSet) = stmtsReadWriteMTabs inits b
                   in stSyncAfter cur rSet wSet
                STReduce {} -> stSyncEmpty
                STContractUpdate {} -> stSyncEmpty
                STWhen cond body ->
                  let stAfterC = stSyncAfter cur (exprReadMTabs cond) IS.empty
                      stBody = stStmtsExitState dEnv inits stAfterC body
                   in stSyncJoin stAfterC stBody
                STFor sh _ body ->
                  let n = sixEvalSize dEnv sh
                   in if n <= 0
                        then cur
                        else
                          let fixF stIn =
                                let nxt = stSyncJoin stIn (stStmtsExitState dEnv inits stIn body)
                                 in if nxt == stIn then stIn else fixF nxt
                              stLoop = fixF cur
                           in stStmtsExitState dEnv inits stLoop body
                STWhile cond body ->
                  let cR = exprReadMTabs cond
                      st1 = if stHasHazard cur cR IS.empty then stSyncEmpty else cur
                      stepBody stIn =
                        let stBodyIn = stSyncMark stIn cR IS.empty
                            stBodyEnd = stStmtsExitState dEnv inits stBodyIn body
                         in if not (IS.disjoint (stDirtyW stBodyEnd) cR)
                              then stSyncEmpty
                              else stBodyEnd
                      fixW stIn =
                        let nxt = stSyncJoin stIn (stepBody stIn)
                         in if nxt == stIn then stIn else fixW nxt
                      stLoop = fixW st1
                   in stSyncMark stLoop cR IS.empty
           in stStmtsExitState dEnv inits nextSt rest

-- | True when an 'STStmt' contains NO collective ops ('STNewMTab', 'STParFor',
-- 'STReduce', 'STContractUpdate'), does NOT introduce an outer 'STNewRef',
-- mutates ONLY locally-created 'TRef's, and performs at least one 'STWriteMTab'.
-- Contiguous runs of such statements coalesce safely into a single lead-thread
-- block.
isCoalesceableSerialST :: STStmt -> Bool
isCoalesceableSerialST stmt =
  case stmt of
    STNewRef {} -> False
    _ ->
      let (ok, hasW) = checkStmt IS.empty stmt
       in ok && hasW
  where
    checkList :: IS.IntSet -> [STStmt] -> (Bool, Bool)
    checkList _ [] = (True, False)
    checkList loc (s : rest) = case s of
      STNewRef rid _ -> checkList (IS.insert rid loc) rest
      _ ->
        let (ok1, w1) = checkStmt loc s
            (ok2, w2) = checkList loc rest
         in (ok1 && ok2, w1 || w2)

    checkStmt :: IS.IntSet -> STStmt -> (Bool, Bool)
    checkStmt loc = \case
      STNewRef {} -> (False, False)
      STWriteRef _ (EReduce {}) -> (False, False)
      STWriteRef rid _ -> (IS.member rid loc, False)
      STNewMTab {} -> (False, False)
      STWriteMTab {} -> (True, True)
      STFor _ _ b -> checkList loc b
      STWhile _ b -> checkList loc b
      STWhen _ b -> checkList loc b
      STParFor {} -> (False, False)
      STReduce {} -> (False, False)
      STContractUpdate {} -> (False, False)

stMultiOutsNeedCopy :: IS.IntSet -> STOutSpecs outs -> Bool
stMultiOutsNeedCopy _ STONil = False
stMultiOutsNeedCopy aliasedOuts (STOCons _ resId rest) =
  not (IS.member resId aliasedOuts) || stMultiOutsNeedCopy aliasedOuts rest

stMultiOutsDirty :: IS.IntSet -> IS.IntSet -> STOutSpecs outs -> Bool
stMultiOutsDirty _ _ STONil = False
stMultiOutsDirty aliasedOuts dirtyW (STOCons _ resId rest) =
  (not (IS.member resId aliasedOuts) && IS.member resId dirtyW)
    || stMultiOutsDirty aliasedOuts dirtyW rest
