{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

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
    scheduleGridWavesWithMinWaves,

    -- * Lazy Per-MTab TensorST Barrier State
    STAccessLoc (..),
    STSyncTarget (..),
    STSyncState (..),
    stSyncEmpty,
    stSyncJoin,
    stDowngradeSlices,
    stLocMapFromSet,
    stDirtyWSet,
    stHasDirtyW,
    stHasHazardLoc,
    stSyncMarkLoc,
    stSyncAfterLoc,
    stHasHazard,
    stSyncMark,
    stSyncAfter,
    ixReadMTabs,
    exprReadMTabs,
    stContractSliceMTabs,
    stContractAccessLocs,
    stNewMTabAccessLocs,
    stParForAccessLocs,
    stmtsReadWriteMTabs,
    stmtsAccessLocs,
    stWhilePreSyncNeeded,
    stForPreSyncNeeded,
    stStmtsExitState,
    isCoalesceableSerialST,
    spanCoalesceableSerialST,
    stMultiOutsNeedCopy,
    stMultiOutsDirty,
    iterStepScalarDigestsByName,
  )
where

import Control.Monad (unless, when)
import Control.Monad.State.Strict (State, execState, gets, modify')
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.Compile.Cluster (SomeSTInit (..))
import Janus.Tensor.Compile.Schedule (exprReadsDigestOnlyAtVar, resolvePlanAlias)
import Janus.Tensor.Compile.Verified (DigestAliases)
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
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STOutSpecs (..),
    STProgram (..),
    STStmt (..),
    STUpdateMode (..),
    rawExprDigest,
    rawNodeDigest,
  )
import Janus.Tensor.Index (DimEnv, SIx (SIxUnit), isOrdinalIdentityIso, sixEvalSize)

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
  | GMROutAll !Int !Int
  | GMRCoopRed
  | GMRCoopSlot !Int
  deriving (Eq, Ord, Show)

gridRegionsOverlap :: GridMemRegion -> GridMemRegion -> Bool
gridRegionsOverlap (GMRScratch a1 a2 _) (GMRScratch b1 b2 _) = a1 < b2 && b1 < a2
gridRegionsOverlap (GMROutWhole d1 _) (GMROutWhole d2 _) = d1 == d2
gridRegionsOverlap (GMROutAll i1 _) (GMROutAll i2 _) = i1 == i2
gridRegionsOverlap (GMROutAll i1 _) (GMROutSlice i2 _ _ _) = i1 == i2
gridRegionsOverlap (GMROutSlice i1 _ _ _) (GMROutAll i2 _) = i1 == i2
gridRegionsOverlap (GMROutSlice i1 a1 a2 _) (GMROutSlice i2 b1 b2 _) = i1 == i2 && a1 < b2 && b1 < a2
gridRegionsOverlap GMRCoopRed GMRCoopRed = True
gridRegionsOverlap GMRCoopRed (GMRCoopSlot _) = True
gridRegionsOverlap (GMRCoopSlot _) GMRCoopRed = True
gridRegionsOverlap (GMRCoopSlot a) (GMRCoopSlot b) = a == b
gridRegionsOverlap _ _ = False

gridRegionSameLayout :: GridMemRegion -> GridMemRegion -> Bool
gridRegionSameLayout (GMRScratch a1 a2 eb1) (GMRScratch b1 b2 eb2) =
  a1 == b1 && a2 == b2 && eb1 == eb2 && eb1 > 0
gridRegionSameLayout (GMROutWhole d1 eb1) (GMROutWhole d2 eb2) =
  d1 == d2 && eb1 == eb2 && eb1 > 0
gridRegionSameLayout (GMROutSlice i1 a1 a2 eb1) (GMROutSlice i2 b1 b2 eb2) =
  i1 == i2 && a1 == b1 && a2 == b2 && eb1 == eb2 && eb1 > 0
gridRegionSameLayout (GMROutAll i1 eb1) (GMROutAll i2 eb2) =
  i1 == i2 && eb1 == eb2 && eb1 > 0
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

resolveDigestAlias :: DigestAliases -> Digest -> Digest
resolveDigestAlias = resolvePlanAlias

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
scheduleGridWaves = scheduleGridWavesWithMinWaves IM.empty

-- | Variant of 'scheduleGridWaves' that additionally respects a per-position
-- minimum wave floor (e.g. 'cpClusterWaves' packed by Phase-2 wavefront
-- scheduling), ensuring backend wave grouping never collapses distinct packed
-- waves while still inserting barriers for backend-specific hazards (such as
-- cooperative reduction slots).
scheduleGridWavesWithMinWaves :: IM.IntMap Int -> [(a, GridStageAccess)] -> [[(a, GridStageAccess)]]
scheduleGridWavesWithMinWaves _ [] = []
scheduleGridWavesWithMinWaves minWaves items =
  let indexed = zip [0 :: Int ..] items
      go [] accWaves = accWaves
      go ((j, (_, accJ)) : rest) accWaves =
        let baseW = IM.findWithDefault 0 j minWaves
            wj =
              foldl'
                ( \best (i, (_, accI)) ->
                    let wi = IM.findWithDefault 0 i accWaves
                     in case gridHazardKind accI accJ of
                          2 -> max best (wi + 1)
                          1 -> max best wi
                          _ -> best
                )
                baseW
                (take j indexed)
         in go rest (IM.insert j wj accWaves)
      waveMap = go indexed IM.empty
      grouped =
        foldl'
          (\mp (idx, pair) -> IM.insertWith (\new old -> old <> new) (IM.findWithDefault 0 idx waveMap) [pair] mp)
          IM.empty
          indexed
   in map snd (IM.toAscList grouped)

--------------------------------------------------------------------------------
-- 2. Lazy Per-MTab TensorST Barrier State
--------------------------------------------------------------------------------

-- | Thread-ownership locality class for an 'MTab' read or write inside a
-- cooperative 'TensorST' block.
data STAccessLoc
  = -- | Accessed exclusively by thread 0 (e.g. 'STWriteMTab', coalesced serial runs,
    -- or size-1 'STParFor'/'STNewMTab').
    STLocThread0
  | -- | Accessed strictly at index @== tid@ under the deterministic partition of
    -- domain size @N@ (e.g. same-index 'STParFor' or 'STNewMTab' init).
    STLocPointwise !Int
  | -- | Accessed strictly at @(i, j)@ of a CUDA flat-strided 'STContractUpdate'
    -- output slice @(rowOff, colOff, rows, cols, rowStride)@ (valid while no
    -- intervening ref or loop index changes).
    STLocCUDASlice !Digest !Digest !Digest !Digest !Digest
  | -- | Cross-thread or arbitrary-index access.
    STLocArbitrary
  deriving (Eq, Show)

-- | Backend target for 'STSyncState' simulation (controls 'STContractUpdate'
-- locality and trailing-barrier behavior).
data STSyncTarget
  = STSyncCPU
  | STSyncCUDA
  deriving (Eq, Show)

joinSTLoc :: STAccessLoc -> STAccessLoc -> STAccessLoc
joinSTLoc a b
  | a == b = a
  | otherwise = STLocArbitrary

stLocsConflict :: STAccessLoc -> STAccessLoc -> Bool
stLocsConflict STLocThread0 STLocThread0 = False
stLocsConflict (STLocPointwise n1) (STLocPointwise n2) = n1 /= n2
stLocsConflict (STLocCUDASlice r1 c1 m1 n1 s1) (STLocCUDASlice r2 c2 m2 n2 s2) =
  not (r1 == r2 && c1 == c2 && m1 == m2 && n1 == n2 && s1 == s2)
stLocsConflict _ _ = True

-- | Per-'MTab' lazy synchronization hazard state inside a cooperative
-- 'TensorST' block: @stDirtyW@ tracks 'MTab' IDs written since the last
-- collective barrier (with their access locality) and @stDirtyR@ tracks
-- 'MTab' IDs read since the last collective barrier. A barrier is emitted ONLY
-- on demand when a RAW, WAR, or WAW hazard actually occurs across distinct
-- thread ownerships on a shared 'MTab' ID.
data STSyncState = STSyncState
  { stDirtyW :: !(IM.IntMap STAccessLoc),
    stDirtyR :: !(IM.IntMap STAccessLoc)
  }
  deriving (Eq, Show)

stSyncEmpty :: STSyncState
stSyncEmpty = STSyncState IM.empty IM.empty

stDirtyWSet :: STSyncState -> IS.IntSet
stDirtyWSet = IM.keysSet . stDirtyW

stHasDirtyW :: Int -> STSyncState -> Bool
stHasDirtyW tid = IM.member tid . stDirtyW

stSyncJoin :: STSyncState -> STSyncState -> STSyncState
stSyncJoin (STSyncState w1 r1) (STSyncState w2 r2) =
  STSyncState (IM.unionWith joinSTLoc w1 w2) (IM.unionWith joinSTLoc r1 r2)

stDowngradeSlices :: STSyncState -> STSyncState
stDowngradeSlices (STSyncState dW dR) =
  let dg = \case
        STLocCUDASlice {} -> STLocArbitrary
        other -> other
   in STSyncState (IM.map dg dW) (IM.map dg dR)

stLocMapFromSet :: STAccessLoc -> IS.IntSet -> IM.IntMap STAccessLoc
stLocMapFromSet loc = IM.fromSet (const loc)

mapsConflict :: IM.IntMap STAccessLoc -> IM.IntMap STAccessLoc -> Bool
mapsConflict m1 m2 =
  not (IM.null (IM.filter id (IM.intersectionWith stLocsConflict m1 m2)))

stHasHazardLoc :: STSyncState -> IM.IntMap STAccessLoc -> IM.IntMap STAccessLoc -> Bool
stHasHazardLoc (STSyncState dW dR) rMap wMap =
  mapsConflict dW rMap
    || mapsConflict dR wMap
    || mapsConflict dW wMap

stSyncMarkLoc :: STSyncState -> IM.IntMap STAccessLoc -> IM.IntMap STAccessLoc -> STSyncState
stSyncMarkLoc (STSyncState dW dR) rMap wMap =
  STSyncState (IM.unionWith joinSTLoc dW wMap) (IM.unionWith joinSTLoc dR rMap)

stSyncAfterLoc :: STSyncState -> IM.IntMap STAccessLoc -> IM.IntMap STAccessLoc -> STSyncState
stSyncAfterLoc st rMap wMap
  | stHasHazardLoc st rMap wMap = STSyncState wMap rMap
  | otherwise = stSyncMarkLoc st rMap wMap

stHasHazard :: STSyncState -> IS.IntSet -> IS.IntSet -> Bool
stHasHazard st rSet wSet =
  stHasHazardLoc st (stLocMapFromSet STLocArbitrary rSet) (stLocMapFromSet STLocArbitrary wSet)

stSyncMark :: STSyncState -> IS.IntSet -> IS.IntSet -> STSyncState
stSyncMark st rSet wSet =
  stSyncMarkLoc st (stLocMapFromSet STLocArbitrary rSet) (stLocMapFromSet STLocArbitrary wSet)

stSyncAfter :: STSyncState -> IS.IntSet -> IS.IntSet -> STSyncState
stSyncAfter st rSet wSet =
  stSyncAfterLoc st (stLocMapFromSet STLocArbitrary rSet) (stLocMapFromSet STLocArbitrary wSet)

ixReadMTabs :: RawIx n k -> IS.IntSet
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

exprReadMTabs :: forall n a. RawExpr n a -> IS.IntSet
exprReadMTabs root = fst (go Set.empty root)
  where
    goH :: forall m ts. Set.Set Digest -> HExprArgs m ts -> (IS.IntSet, Set.Set Digest)
    goH s HANil = (IS.empty, s)
    goH s (HACons e rest) =
      let (r1, s1) = go s e
          (r2, s2) = goH s1 rest
       in (IS.union r1 r2, s2)
    go2 :: forall m c d. Set.Set Digest -> RawExpr m c -> RawExpr m d -> (IS.IntSet, Set.Set Digest)
    go2 s x y =
      let (r1, s1) = go s x
          (r2, s2) = go s1 y
       in (IS.union r1 r2, s2)
    go3 :: forall m c d. Set.Set Digest -> RawExpr m Bool -> RawExpr m c -> RawExpr m d -> (IS.IntSet, Set.Set Digest)
    go3 s c t f =
      let (r1, s1) = go s c
          (r2, s2) = go2 s1 t f
       in (IS.union r1 r2, s2)
    go :: forall m b. Set.Set Digest -> RawExpr m b -> (IS.IntSet, Set.Set Digest)
    go s expr
      | Set.member ed s = (IS.empty, s)
      | otherwise =
          let s0 = Set.insert ed s
           in case expr of
                EReadMTab _ tid _ ix -> (IS.insert (nameId tid) (ixReadMTabs ix), s0)
                EOrd _ ix -> (ixReadMTabs ix, s0)
                EIndex _ _ ix -> (ixReadMTabs ix, s0)
                EUnOp _ _ x -> go s0 x
                EBinOp _ _ x y -> go2 s0 x y
                ECmp _ _ x y -> go2 s0 x y
                ESelect _ c t f -> go3 s0 c t f
                EIf _ c t f -> go3 s0 c t f
                ELet _ _ r b ->
                  let (r1, s1) = go s0 r
                      (r2, s2) = go s1 b
                   in (IS.union r1 r2, s2)
                ECast _ x -> go s0 x
                ERealPart _ x -> go s0 x
                EImagPart _ x -> go s0 x
                EMkComplex _ r i -> go2 s0 r i
                EReduce _ _ _ _ b -> go s0 b
                EScalarPrim _ _ args -> goH s0 args
                EAnnotate _ _ x -> go s0 x
                ERunSTScalar _ (STProgram stms (RawExprS res)) ->
                  let (rS, _) = stmtsReadWriteMTabs IM.empty stms
                      (rE, s1) = go s0 res
                   in (IS.union rS rE, s1)
                EGuardedAffine _ _ ix _ b ->
                  let (rB, s1) = go s0 b
                   in (IS.union (ixReadMTabs ix) rB, s1)
                _ -> (IS.empty, s0)
      where
        ed = rawExprDigest expr

stContractSliceMTabs :: STMTabSlice n a -> STMTabSlice n a -> STMTabSlice n a -> (IS.IntSet, IS.IntSet)
stContractSliceMTabs sA sB sC =
  let sliceExprs s = IS.unions (map exprReadMTabs [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s])
      rSet = IS.unions [IS.fromList [nameId (smsTabId sA), nameId (smsTabId sB), nameId (smsTabId sC)], sliceExprs sA, sliceExprs sB, sliceExprs sC]
      wSet = IS.singleton (nameId (smsTabId sC))
   in (rSet, wSet)

stContractAccessLocs ::
  STSyncTarget ->
  STUpdateMode ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  STMTabSlice n a ->
  (IM.IntMap STAccessLoc, IM.IntMap STAccessLoc)
stContractAccessLocs tgt mode sA sB sC =
  let sliceExprs s = IS.unions (map exprReadMTabs [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s])
      tA = nameId (smsTabId sA)
      tB = nameId (smsTabId sB)
      tC = nameId (smsTabId sC)
      sExprRead = IS.unions [sliceExprs sA, sliceExprs sB, sliceExprs sC]
      arbR = IS.union (IS.fromList [tA, tB]) sExprRead
      cIsPureSlice =
        tgt == STSyncCUDA
          && tA /= tC
          && tB /= tC
          && not (IS.member tC sExprRead)
      cLoc =
        if cIsPureSlice
          then
            STLocCUDASlice
              (rawExprDigest (smsRowOff sC))
              (rawExprDigest (smsColOff sC))
              (rawExprDigest (smsRows sC))
              (rawExprDigest (smsCols sC))
              (rawExprDigest (smsRowStride sC))
          else STLocArbitrary
      rMap0 = stLocMapFromSet STLocArbitrary arbR
      rMap = if mode /= STAssign then IM.insertWith joinSTLoc tC cLoc rMap0 else rMap0
      wMap = IM.singleton tC cLoc
   in (rMap, wMap)

isIxVarIdentity :: Int -> RawIx n k -> Bool
isIxVarIdentity pv = \case
  RIxVar v _ -> nameId v == pv
  RIxApplyIso iso a -> isOrdinalIdentityIso iso && isIxVarIdentity pv a
  _ -> False

exprReadsMTabOnlyAtVar :: forall n b. Int -> Int -> RawExpr n b -> Bool
exprReadsMTabOnlyAtVar targetTid pv = goE
  where
    ixNoTarget :: forall m k. RawIx m k -> Bool
    ixNoTarget ix = not (IS.member targetTid (ixReadMTabs ix))
    goH :: forall m ts. HExprArgs m ts -> Bool
    goH HANil = True
    goH (HACons e rest) = goE e && goH rest
    goE :: forall m c. RawExpr m c -> Bool
    goE = \case
      EReadMTab _ tid _ ix
        | nameId tid == targetTid -> isIxVarIdentity pv ix
        | otherwise -> ixNoTarget ix
      EOrd _ ix -> ixNoTarget ix
      EIndex _ _ ix -> ixNoTarget ix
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
      EReduce _ _ _ rv b -> binderId rv /= pv && goE b
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      ERunSTScalar _ (STProgram stms (RawExprS res)) ->
        let (rS, _) = stmtsReadWriteMTabs IM.empty stms
         in not (IS.member targetTid rS) && not (IS.member targetTid (exprReadMTabs res))
      EGuardedAffine _ _ ix dv b -> ixNoTarget ix && binderId dv /= pv && goE b
      _ -> True

stmtsReadMTabOnlyAtVar :: forall n. IM.IntMap SomeSTInit -> Int -> Int -> [STStmt n] -> Bool
stmtsReadMTabOnlyAtVar inits targetTid pv = all goS
  where
    ixNoTarget :: forall m k. RawIx m k -> Bool
    ixNoTarget ix = not (IS.member targetTid (ixReadMTabs ix))
    goS :: forall m. STStmt m -> Bool
    goS = \case
      STNewRef _ e -> exprReadsMTabOnlyAtVar targetTid pv e
      STWriteRef _ e -> exprReadsMTabOnlyAtVar targetTid pv e
      STNewMTab tid _ _ ->
        case IM.lookup (nameId tid) inits of
          Just (SomeSTInit _ _ e _) -> not (IS.member targetTid (exprReadMTabs e))
          Nothing -> True
      STWriteMTab _ _ ix e -> ixNoTarget ix && exprReadsMTabOnlyAtVar targetTid pv e
      STAtomicAddMTab tid _ ix e -> nameId tid /= targetTid && ixNoTarget ix && exprReadsMTabOnlyAtVar targetTid pv e
      STFor _ fv b ->
        if binderId fv == pv
          then not (IS.member targetTid (fst (stmtsReadWriteMTabs inits b)))
          else all goS b
      STWhile c b -> exprReadsMTabOnlyAtVar targetTid pv c && all goS b
      STWhen c b -> exprReadsMTabOnlyAtVar targetTid pv c && all goS b
      STParFor _ _ b -> not (IS.member targetTid (fst (stmtsReadWriteMTabs inits b)))
      STReduce _ _ _ e _ -> not (IS.member targetTid (exprReadMTabs e))
      STContractUpdate _ _ sA sB sC _ -> not (IS.member targetTid (fst (stContractSliceMTabs sA sB sC)))

stmtsWriteMTabOnlyAtVar :: forall n. IM.IntMap SomeSTInit -> Int -> Int -> [STStmt n] -> Bool
stmtsWriteMTabOnlyAtVar inits targetTid pv = all goS
  where
    goS :: forall m. STStmt m -> Bool
    goS = \case
      STNewRef {} -> True
      STWriteRef {} -> True
      STNewMTab tid _ _ -> nameId tid /= targetTid
      STWriteMTab tid _ ix _
        | nameId tid == targetTid -> isIxVarIdentity pv ix
        | otherwise -> True
      STAtomicAddMTab tid _ _ _ -> nameId tid /= targetTid
      STFor _ fv b ->
        if binderId fv == pv
          then not (IS.member targetTid (snd (stmtsReadWriteMTabs inits b)))
          else all goS b
      STWhile _ b -> all goS b
      STWhen _ b -> all goS b
      STParFor _ _ b -> not (IS.member targetTid (snd (stmtsReadWriteMTabs inits b)))
      STReduce {} -> True
      STContractUpdate _ _ _ _ sC _ -> nameId (smsTabId sC) /= targetTid

stNewMTabAccessLocs :: IM.IntMap SomeSTInit -> Int -> Int -> (IM.IntMap STAccessLoc, IM.IntMap STAccessLoc)
stNewMTabAccessLocs inits tid n =
  let wLoc = if n <= 1 then STLocThread0 else STLocPointwise n
      wMap = IM.singleton tid wLoc
      rMap = case IM.lookup tid inits of
        Just (SomeSTInit _ lv e _) ->
          IM.fromList
            [ ( rt,
                if n <= 1
                  then STLocThread0
                  else
                    if exprReadsMTabOnlyAtVar rt (nameId lv) e
                      then STLocPointwise n
                      else STLocArbitrary
              )
              | rt <- IS.toList (exprReadMTabs e)
            ]
        Nothing -> IM.empty
   in (rMap, wMap)

stParForAccessLocs :: IM.IntMap SomeSTInit -> Int -> Int -> [STStmt n] -> (IM.IntMap STAccessLoc, IM.IntMap STAccessLoc)
stParForAccessLocs inits n pv body
  | n <= 0 = (IM.empty, IM.empty)
  | n == 1 =
      let (rSet, wSet) = stmtsReadWriteMTabs inits body
       in (stLocMapFromSet STLocThread0 rSet, stLocMapFromSet STLocThread0 wSet)
  | otherwise =
      let (rSet, wSet) = stmtsReadWriteMTabs inits body
          rMap =
            IM.fromList
              [ (t, if stmtsReadMTabOnlyAtVar inits t pv body then STLocPointwise n else STLocArbitrary)
                | t <- IS.toList rSet
              ]
          wMap =
            IM.fromList
              [ (t, if stmtsWriteMTabOnlyAtVar inits t pv body then STLocPointwise n else STLocArbitrary)
                | t <- IS.toList wSet
              ]
       in (rMap, wMap)

stmtsReadWriteMTabs :: forall n. IM.IntMap SomeSTInit -> [STStmt n] -> (IS.IntSet, IS.IntSet)
stmtsReadWriteMTabs inits = foldl' step (IS.empty, IS.empty)
  where
    step :: forall m. (IS.IntSet, IS.IntSet) -> STStmt m -> (IS.IntSet, IS.IntSet)
    step (!rAcc, !wAcc) = \case
      STNewRef _ e -> (IS.union rAcc (exprReadMTabs e), wAcc)
      STWriteRef _ e -> (IS.union rAcc (exprReadMTabs e), wAcc)
      STNewMTab tid _ _ ->
        let tidI = nameId tid
            rInit = case IM.lookup tidI inits of
              Just (SomeSTInit _ _ e _) -> exprReadMTabs e
              Nothing -> IS.empty
         in (IS.union rAcc rInit, IS.insert tidI wAcc)
      STWriteMTab tid _ ix e ->
        (IS.union rAcc (IS.union (ixReadMTabs ix) (exprReadMTabs e)), IS.insert (nameId tid) wAcc)
      STAtomicAddMTab tid _ ix e ->
        let tidI = nameId tid
         in (IS.insert tidI (IS.union rAcc (IS.union (ixReadMTabs ix) (exprReadMTabs e))), IS.insert tidI wAcc)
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

stmtsAccessLocs ::
  forall n.
  STSyncTarget ->
  DimEnv ->
  IM.IntMap SomeSTInit ->
  [STStmt n] ->
  (IM.IntMap STAccessLoc, IM.IntMap STAccessLoc)
stmtsAccessLocs tgt dEnv inits = go (IM.empty, IM.empty)
  where
    addPair (!rAcc, !wAcc) (r1, w1) =
      (IM.unionWith joinSTLoc rAcc r1, IM.unionWith joinSTLoc wAcc w1)
    go :: forall m. (IM.IntMap STAccessLoc, IM.IntMap STAccessLoc) -> [STStmt m] -> (IM.IntMap STAccessLoc, IM.IntMap STAccessLoc)
    go acc [] = acc
    go acc stms@(s : rest) =
      let (serialRun, restAfterSerial) = spanCoalesceableSerialST stms
       in if not (null serialRun)
            then
              let (rSet, wSet) = stmtsReadWriteMTabs inits serialRun
               in go (addPair acc (stLocMapFromSet STLocThread0 rSet, stLocMapFromSet STLocThread0 wSet)) restAfterSerial
            else
              let pair1 = case s of
                    STNewRef _ e -> (stLocMapFromSet STLocArbitrary (exprReadMTabs e), IM.empty)
                    STWriteRef _ e -> (stLocMapFromSet STLocArbitrary (exprReadMTabs e), IM.empty)
                    STNewMTab tid sh _ -> stNewMTabAccessLocs inits (nameId tid) (sixEvalSize dEnv sh)
                    STWriteMTab tid _ ix e ->
                      (stLocMapFromSet STLocThread0 (IS.union (ixReadMTabs ix) (exprReadMTabs e)), IM.singleton (nameId tid) STLocThread0)
                    STAtomicAddMTab tid _ ix e ->
                      let tidI = nameId tid
                       in (stLocMapFromSet STLocThread0 (IS.insert tidI (IS.union (ixReadMTabs ix) (exprReadMTabs e))), IM.singleton tidI STLocThread0)
                    STParFor sh pv b -> stParForAccessLocs inits (sixEvalSize dEnv sh) (binderId pv) b
                    STReduce _ _ _ e _ -> (stLocMapFromSet STLocArbitrary (exprReadMTabs e), IM.empty)
                    STContractUpdate _ mode sA sB sC _ -> stContractAccessLocs tgt mode sA sB sC
                    STFor sh _ b ->
                      if sixEvalSize dEnv sh <= 0
                        then (IM.empty, IM.empty)
                        else stmtsAccessLocs tgt dEnv inits b
                    STWhile c b ->
                      let (rB, wB) = stmtsAccessLocs tgt dEnv inits b
                       in (IM.unionWith joinSTLoc (stLocMapFromSet STLocArbitrary (exprReadMTabs c)) rB, wB)
                    STWhen c b ->
                      let (rB, wB) = stmtsAccessLocs tgt dEnv inits b
                       in (IM.unionWith joinSTLoc (stLocMapFromSet STLocArbitrary (exprReadMTabs c)) rB, wB)
               in go (addPair acc pair1) rest

stWhilePreSyncNeeded ::
  STSyncTarget ->
  DimEnv ->
  IM.IntMap SomeSTInit ->
  STSyncState ->
  RawExpr n Bool ->
  [STStmt n] ->
  Bool
stWhilePreSyncNeeded tgt dEnv inits cur cond body =
  let cur' = stDowngradeSlices cur
      cR = stLocMapFromSet STLocArbitrary (exprReadMTabs cond)
      (rB, wB) = stmtsAccessLocs tgt dEnv inits body
      -- Only hoist a pre-loop barrier when the loop condition itself has a
      -- hazard, OR when a dirty MTab is strictly read-only or strictly
      -- write-only inside the loop body. When the loop body BOTH reads and
      -- writes a dirty MTab, the loop back-edge re-dirties it inside the body
      -- anyway, so hoisting before the loop would only emit a duplicate barrier!
      rBReadOnly = IM.difference rB wB
      wBWriteOnly = IM.difference wB rB
   in stHasHazardLoc cur' cR IM.empty
        || stHasHazardLoc cur' rBReadOnly wBWriteOnly

stForPreSyncNeeded ::
  STSyncTarget ->
  DimEnv ->
  IM.IntMap SomeSTInit ->
  STSyncState ->
  [STStmt n] ->
  Bool
stForPreSyncNeeded tgt dEnv inits cur body =
  let cur' = stDowngradeSlices cur
      (rB, wB) = stmtsAccessLocs tgt dEnv inits body
      rBReadOnly = IM.difference rB wB
      wBWriteOnly = IM.difference wB rB
   in stHasHazardLoc cur' rBReadOnly wBWriteOnly

-- | Exact static simulator of 'STSyncState' transitions across 'STStmt' lists,
-- used to compute sound post-fixpoint entry/exit states for 'STFor', 'STWhile',
-- and 'STWhen'.
stStmtsExitState :: STSyncTarget -> DimEnv -> IM.IntMap SomeSTInit -> STSyncState -> [STStmt n] -> STSyncState
stStmtsExitState _ _ _ cur [] = cur
stStmtsExitState tgt dEnv inits cur stms@(s : rest) =
  let (serialRun, restAfterSerial) = spanCoalesceableSerialST stms
   in if not (null serialRun)
        then
          let (rSet, wSet) = stmtsReadWriteMTabs inits serialRun
              rMap = stLocMapFromSet STLocThread0 rSet
              wMap = stLocMapFromSet STLocThread0 wSet
           in stStmtsExitState tgt dEnv inits (stSyncAfterLoc cur rMap wMap) restAfterSerial
        else
          let nextSt = case s of
                STNewRef _ (EReduce _ _ sh _ bodyE) ->
                  case tgt of
                    STSyncCUDA | sixEvalSize dEnv sh <= 512 ->
                      stDowngradeSlices (stSyncAfterLoc cur (stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)) IM.empty)
                    STSyncCPU ->
                      stDowngradeSlices (stSyncAfterLoc cur (stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)) IM.empty)
                    _ -> stSyncEmpty
                STNewRef _ e ->
                  stDowngradeSlices (stSyncAfterLoc cur (stLocMapFromSet STLocArbitrary (exprReadMTabs e)) IM.empty)
                STWriteRef _ (EReduce _ _ sh _ bodyE) ->
                  case tgt of
                    STSyncCUDA | sixEvalSize dEnv sh <= 512 ->
                      stDowngradeSlices (stSyncAfterLoc cur (stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)) IM.empty)
                    STSyncCPU ->
                      stDowngradeSlices (stSyncAfterLoc cur (stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)) IM.empty)
                    _ -> stSyncEmpty
                STWriteRef _ e ->
                  stDowngradeSlices (stSyncAfterLoc cur (stLocMapFromSet STLocArbitrary (exprReadMTabs e)) IM.empty)
                STNewMTab tid sh _ ->
                  let (rInit, wInit) = stNewMTabAccessLocs inits (nameId tid) (sixEvalSize dEnv sh)
                   in stSyncJoin cur (stSyncAfterLoc cur rInit wInit)
                STWriteMTab tid _ ix e ->
                  let rMap = stLocMapFromSet STLocThread0 (IS.union (ixReadMTabs ix) (exprReadMTabs e))
                      wMap = IM.singleton (nameId tid) STLocThread0
                   in stSyncAfterLoc cur rMap wMap
                STAtomicAddMTab tid _ ix e ->
                  let tidI = nameId tid
                      rMap = stLocMapFromSet STLocThread0 (IS.insert tidI (IS.union (ixReadMTabs ix) (exprReadMTabs e)))
                      wMap = IM.singleton tidI STLocThread0
                   in stSyncAfterLoc cur rMap wMap
                STParFor sh pv b ->
                  let (rMap, wMap) = stParForAccessLocs inits (sixEvalSize dEnv sh) (binderId pv) b
                   in stSyncAfterLoc cur rMap wMap
                STReduce _ sh _ bodyE _ ->
                  case tgt of
                    STSyncCUDA | sixEvalSize dEnv sh <= 512 ->
                      stDowngradeSlices (stSyncAfterLoc cur (stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)) IM.empty)
                    STSyncCPU ->
                      stDowngradeSlices (stSyncAfterLoc cur (stLocMapFromSet STLocArbitrary (exprReadMTabs bodyE)) IM.empty)
                    _ -> stSyncEmpty
                STContractUpdate _ mode sA sB sC _ ->
                  let (rMap, wMap) = stContractAccessLocs tgt mode sA sB sC
                   in stSyncAfterLoc cur rMap wMap
                STWhen cond body ->
                  let stAfterC = stSyncAfterLoc cur (stLocMapFromSet STLocArbitrary (exprReadMTabs cond)) IM.empty
                      stBody = stStmtsExitState tgt dEnv inits stAfterC body
                   in stDowngradeSlices (stSyncJoin stAfterC stBody)
                STFor sh _ body ->
                  let n = sixEvalSize dEnv sh
                   in if n <= 0
                        then cur
                        else
                          let st0 =
                                if stForPreSyncNeeded tgt dEnv inits cur body
                                  then stSyncEmpty
                                  else stDowngradeSlices cur
                              fixF stIn =
                                let nxt = stSyncJoin stIn (stDowngradeSlices (stStmtsExitState tgt dEnv inits stIn body))
                                 in if nxt == stIn then stIn else fixF nxt
                              stLoop = fixF st0
                           in stDowngradeSlices (stStmtsExitState tgt dEnv inits stLoop body)
                STWhile cond body ->
                  let cR = stLocMapFromSet STLocArbitrary (exprReadMTabs cond)
                      st1 =
                        if stWhilePreSyncNeeded tgt dEnv inits cur cond body
                          then stSyncEmpty
                          else stDowngradeSlices cur
                      stepBody stIn =
                        let stBodyIn = stSyncMarkLoc stIn cR IM.empty
                            stBodyEnd = stDowngradeSlices (stStmtsExitState tgt dEnv inits stBodyIn body)
                         in if stHasHazardLoc stBodyEnd cR IM.empty
                              then stSyncEmpty
                              else stBodyEnd
                      fixW stIn =
                        let nxt = stSyncJoin stIn (stepBody stIn)
                         in if nxt == stIn then stIn else fixW nxt
                      stLoop = fixW st1
                   in stSyncMarkLoc stLoop cR IM.empty
           in stStmtsExitState tgt dEnv inits nextSt rest

-- | True when an 'STStmt' contains NO collective ops ('STNewMTab', 'STParFor',
-- 'STReduce', 'STContractUpdate'), does NOT introduce an outer 'STNewRef',
-- mutates ONLY locally-created 'TRef's, and performs at least one 'STWriteMTab'.
-- Contiguous runs of such statements coalesce safely into a single lead-thread
-- block.
isCoalesceableSerialST :: forall n. STStmt n -> Bool
isCoalesceableSerialST stmt =
  case stmt of
    STNewRef {} -> False
    _ ->
      let (ok, hasW) = checkStmt IS.empty stmt
       in ok && hasW
  where
    checkList :: forall m. IS.IntSet -> [STStmt m] -> (Bool, Bool)
    checkList _ [] = (True, False)
    checkList loc (s : rest) = case s of
      STNewRef rid _ -> checkList (IS.insert (nameId rid) loc) rest
      _ ->
        let (ok1, w1) = checkStmt loc s
            (ok2, w2) = checkList loc rest
         in (ok1 && ok2, w1 || w2)

    checkStmt :: forall m. IS.IntSet -> STStmt m -> (Bool, Bool)
    checkStmt loc = \case
      STNewRef {} -> (False, False)
      STWriteRef _ (EReduce {}) -> (False, False)
      STWriteRef rid _ -> (IS.member (nameId rid) loc, False)
      STNewMTab {} -> (False, False)
      STWriteMTab {} -> (True, True)
      STAtomicAddMTab {} -> (True, True)
      STFor _ _ b -> checkList loc b
      STWhile _ b -> checkList loc b
      STWhen _ b -> checkList loc b
      STParFor {} -> (False, False)
      STReduce {} -> (False, False)
      STContractUpdate {} -> (False, False)

-- | Split a maximal leading run of serial 'STStmt's that can safely execute
-- inside a single lead-thread block (including leading or interleaved
-- 'STNewRef' declarations whose 'TRef's are dead in the remaining statements,
-- e.g. @STNewRef i 0; STWhile (i < k) [STWriteMTab ..., STWriteRef i ...]@).
-- Requires at least one 'STWriteMTab', no collective operations, and no writes
-- to 'TRef's declared outside the run.
spanCoalesceableSerialST :: forall n. [STStmt n] -> ([STStmt n], [STStmt n])
spanCoalesceableSerialST stms0 =
  let -- 1. Greedily collect maximal collective-free prefix tracking local refs and hasWriteMTab.
      -- Each entry in revSteps is (stmt, createdTopRefsAfter, hasWriteMTabAfter).
      collect _ _ _ revAcc [] = (revAcc, [])
      collect loc hasW topC revAcc (s : rest) = case s of
        STNewRef _ (EReduce {}) -> (revAcc, s : rest)
        STNewRef rid _ ->
          let r = nameId rid
              loc' = IS.insert r loc
              topC' = IS.insert r topC
           in collect loc' hasW topC' ((s, topC', hasW) : revAcc) rest
        _ ->
          let (ok, w1) = checkSerialStmt loc s
           in if ok
                then
                  let hasW' = hasW || w1
                   in collect loc hasW' topC ((s, topC, hasW') : revAcc) rest
                else (revAcc, s : rest)
      (revCand, tailAfterCand) = collect IS.empty False IS.empty [] stms0
      -- 2. Trim from the right until hasWriteMTab && all top-level created refs are dead in rest.
      trim [] _ _ = ([], stms0)
      trim ((s, topC, hasW) : prevs) rest liveRefs
        | hasW && IS.disjoint topC liveRefs =
            (reverse (s : map (\(x, _, _) -> x) prevs), rest)
        | otherwise =
            trim prevs (s : rest) (IS.union (stmtUsedRefs s) liveRefs)
   in trim revCand tailAfterCand (stmtsUsedRefs tailAfterCand)
  where
    checkSerialList :: forall m. IS.IntSet -> [STStmt m] -> (Bool, Bool)
    checkSerialList _ [] = (True, False)
    checkSerialList loc (s : rest) = case s of
      STNewRef _ (EReduce {}) -> (False, False)
      STNewRef rid _ -> checkSerialList (IS.insert (nameId rid) loc) rest
      _ ->
        let (ok1, w1) = checkSerialStmt loc s
            (ok2, w2) = checkSerialList loc rest
         in (ok1 && ok2, w1 || w2)

    checkSerialStmt :: forall m. IS.IntSet -> STStmt m -> (Bool, Bool)
    checkSerialStmt loc = \case
      STNewRef {} -> (False, False)
      STWriteRef _ (EReduce {}) -> (False, False)
      STWriteRef rid _ -> (IS.member (nameId rid) loc, False)
      STNewMTab {} -> (False, False)
      STWriteMTab {} -> (True, True)
      STAtomicAddMTab {} -> (True, True)
      STFor _ _ b -> checkSerialList loc b
      STWhile _ b -> checkSerialList loc b
      STWhen _ b -> checkSerialList loc b
      STParFor {} -> (False, False)
      STReduce {} -> (False, False)
      STContractUpdate {} -> (False, False)

    stmtsUsedRefs :: forall m. [STStmt m] -> IS.IntSet
    stmtsUsedRefs = foldl' (\acc s -> IS.union acc (stmtUsedRefs s)) IS.empty

    stmtUsedRefs :: forall m. STStmt m -> IS.IntSet
    stmtUsedRefs = \case
      STNewRef _ e -> exprUsedRefs e
      STWriteRef rid e -> IS.insert (nameId rid) (exprUsedRefs e)
      STNewMTab _ _ n -> nodeUsedRefs n
      STWriteMTab _ _ ix e -> IS.union (ixUsedRefs ix) (exprUsedRefs e)
      STAtomicAddMTab _ _ ix e -> IS.union (ixUsedRefs ix) (exprUsedRefs e)
      STFor _ _ b -> stmtsUsedRefs b
      STWhile c b -> IS.union (exprUsedRefs c) (stmtsUsedRefs b)
      STWhen c b -> IS.union (exprUsedRefs c) (stmtsUsedRefs b)
      STParFor _ _ b -> stmtsUsedRefs b
      STReduce _ _ _ e rid -> IS.insert (nameId rid) (exprUsedRefs e)
      STContractUpdate _ _ sA sB sC _ ->
        IS.unions (map sliceUsedRefs [sA, sB, sC])

    sliceUsedRefs :: forall m b. STMTabSlice m b -> IS.IntSet
    sliceUsedRefs s =
      IS.unions (map exprUsedRefs [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s])

    ixUsedRefs :: forall m k. RawIx m k -> IS.IntSet
    ixUsedRefs = \case
      RIxPair a b -> IS.union (ixUsedRefs a) (ixUsedRefs b)
      RIxFst p -> ixUsedRefs p
      RIxSnd p -> ixUsedRefs p
      RIxInL _ a -> ixUsedRefs a
      RIxInR _ b -> ixUsedRefs b
      RIxTag _ a -> ixUsedRefs a
      RIxUntag a -> ixUsedRefs a
      RIxApplyIso _ a -> ixUsedRefs a
      RIxApplyPrism _ a -> ixUsedRefs a
      RIxFromOrd _ e -> exprUsedRefs e
      _ -> IS.empty

    exprUsedRefs :: forall m b. RawExpr m b -> IS.IntSet
    exprUsedRefs root = fst (goE Set.empty root)
      where
        goH :: forall m0 ts. Set.Set Digest -> HExprArgs m0 ts -> (IS.IntSet, Set.Set Digest)
        goH s HANil = (IS.empty, s)
        goH s (HACons e rest) =
          let (r1, s1) = goE s e
              (r2, s2) = goH s1 rest
           in (IS.union r1 r2, s2)
        go2 :: forall m0 c d. Set.Set Digest -> RawExpr m0 c -> RawExpr m0 d -> (IS.IntSet, Set.Set Digest)
        go2 s x y =
          let (r1, s1) = goE s x
              (r2, s2) = goE s1 y
           in (IS.union r1 r2, s2)
        go3 :: forall m0 c d. Set.Set Digest -> RawExpr m0 Bool -> RawExpr m0 c -> RawExpr m0 d -> (IS.IntSet, Set.Set Digest)
        go3 s c t f =
          let (r1, s1) = goE s c
              (r2, s2) = go2 s1 t f
           in (IS.union r1 r2, s2)
        goE :: forall m0 c. Set.Set Digest -> RawExpr m0 c -> (IS.IntSet, Set.Set Digest)
        goE s expr
          | Set.member ed s = (IS.empty, s)
          | otherwise =
              let s0 = Set.insert ed s
               in case expr of
                    EReadSTRef _ rid -> (IS.singleton (nameId rid), s0)
                    EReadMTab _ _ _ ix -> (ixUsedRefs ix, s0)
                    EOrd _ ix -> (ixUsedRefs ix, s0)
                    EIndex _ n ix -> (IS.union (nodeUsedRefs n) (ixUsedRefs ix), s0)
                    EUnOp _ _ x -> goE s0 x
                    EBinOp _ _ x y -> go2 s0 x y
                    ECmp _ _ x y -> go2 s0 x y
                    ESelect _ c t f -> go3 s0 c t f
                    EIf _ c t f -> go3 s0 c t f
                    ELet _ _ r b ->
                      let (r1, s1) = goE s0 r
                          (r2, s2) = goE s1 b
                       in (IS.union r1 r2, s2)
                    ECast _ x -> goE s0 x
                    ERealPart _ x -> goE s0 x
                    EImagPart _ x -> goE s0 x
                    EMkComplex _ r i -> go2 s0 r i
                    EReduce _ _ _ _ b -> goE s0 b
                    EScalarPrim _ _ args -> goH s0 args
                    EAnnotate _ _ x -> goE s0 x
                    ERunSTScalar _ (STProgram stms (RawExprS res)) ->
                      let (rE, s1) = goE s0 res
                       in (IS.union (stmtsUsedRefs stms) rE, s1)
                    EGuardedAffine _ _ ix _ b ->
                      let (rB, s1) = goE s0 b
                       in (IS.union (ixUsedRefs ix) rB, s1)
                    _ -> (IS.empty, s0)
          where
            ed = rawExprDigest expr

    nodeUsedRefs :: forall m j b. RawNode m j b -> IS.IntSet
    nodeUsedRefs root = fst (goN Set.empty root)
      where
        goHN :: forall m0 specs. Set.Set Digest -> HNodeArgs m0 specs -> (IS.IntSet, Set.Set Digest)
        goHN s HNNil = (IS.empty, s)
        goHN s (HNCons n rest) =
          let (r1, s1) = goN s n
              (r2, s2) = goHN s1 rest
           in (IS.union r1 r2, s2)
        goAcc :: forall m0 k c. AccumStmt m0 k c -> IS.IntSet
        goAcc = \case
          AccumWrite ix e -> IS.union (ixUsedRefs ix) (exprUsedRefs e)
          AccumParFor _ _ ss -> IS.unions (map goAcc ss)
          AccumWhen c ss -> IS.union (exprUsedRefs c) (IS.unions (map goAcc ss))
        goN :: forall m0 k c. Set.Set Digest -> RawNode m0 k c -> (IS.IntSet, Set.Set Digest)
        goN s n
          | Set.member nd s = (IS.empty, s)
          | otherwise =
              let s0 = Set.insert nd s
               in case n of
                    NFor _ _ _ body -> (exprUsedRefs body, s0)
                    NReindex _ _ inner -> goN s0 inner
                    NScatter _ _ _ _ _ ix valE -> (IS.union (ixUsedRefs ix) (exprUsedRefs valE), s0)
                    NRunAccum _ _ _ (AccumProgram stms) -> (IS.unions (map goAcc stms), s0)
                    NRunST _ _ (STProgram stms _) -> (stmtsUsedRefs stms, s0)
                    NRunSTOut _ (STMultiCall _ stms _) _ -> (stmtsUsedRefs stms, s0)
                    NScan _ _ initE xs _ _ stepE ->
                      let (rX, s1) = goN s0 xs
                       in (IS.unions [exprUsedRefs initE, rX, exprUsedRefs stepE], s1)
                    NAssocScan _ _ _ xs -> goN s0 xs
                    NContract _ _ spec ->
                      foldl' (\(acc, sv) (ContractOperand opN _) -> let (r, sv') = goN sv opN in (IS.union acc r, sv')) (IS.empty, s0) (csOperands spec)
                    NKernelPrim _ call _ -> goHN s0 (kcArgs call)
                    NIterate _ _ ctxs _ _ initN _ ->
                      let (rC, s1) = goHN s0 ctxs
                          (rI, s2) = goN s1 initN
                       in (IS.union rC rI, s2)
                    NAnnotate _ _ inner -> goN s0 inner
                    _ -> (IS.empty, s0)
          where
            nd = rawNodeDigest n

stMultiOutsNeedCopy :: IS.IntSet -> STOutSpecs n outs -> Bool
stMultiOutsNeedCopy _ STONil = False
stMultiOutsNeedCopy aliasedOuts (STOCons _ resId rest) =
  not (IS.member (nameId resId) aliasedOuts) || stMultiOutsNeedCopy aliasedOuts rest

stMultiOutsDirty :: IS.IntSet -> IM.IntMap STAccessLoc -> STOutSpecs n outs -> Bool
stMultiOutsDirty _ _ STONil = False
stMultiOutsDirty aliasedOuts dirtyW (STOCons _ resId rest) =
  let rid = nameId resId
   in (not (IS.member rid aliasedOuts) && IM.member rid dirtyW)
        || stMultiOutsDirty aliasedOuts dirtyW rest

-- | Check whether @stepInputName@ inside an iterative step body is ONLY ever
-- accessed as a scalar @EIndex _ (NInput d stepInputName SIxUnit) _@ of type
-- 'Int64' (or not accessed at all). When @Just digs@ is returned, the
-- iteration index @t@ can be passed directly in registers via 'leScalarNodes'
-- with ZERO global @tBox@ write and ZERO barrier per iteration!
iterStepScalarDigestsByName :: forall n i a. Text.Text -> RawNode n i a -> Maybe (Set.Set Digest)
iterStepScalarDigestsByName stepInputName root =
  let (_, scDigs, addrTaken) = execState (goNode root) (Set.empty, Set.empty, False)
   in if addrTaken then Nothing else Just scDigs
  where
    markAddrTaken :: State (Set.Set Digest, Set.Set Digest, Bool) ()
    markAddrTaken = modify' (\(v, s, _) -> (v, s, True))

    goNode :: forall m j b. RawNode m j b -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goNode n = do
      let d = rawNodeDigest n
      seen <- gets (\(vis, _, _) -> Set.member d vis)
      unless seen $ do
        modify' (\(vis, sc, at) -> (Set.insert d vis, sc, at))
        case n of
          NInput _ nm _ -> when (nm == stepInputName) markAddrTaken
          NFor _ _ _ body -> goExpr body
          NReindex _ _ inner -> goNode inner
          NScatter _ _ _ _ _ ix valE -> goIx ix >> goExpr valE
          NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
          NRunST _ _ (STProgram stms _) -> mapM_ goST stms
          NRunSTOut _ (STMultiCall _ stms _) _ -> mapM_ goST stms
          NScan _ _ initE xs _ _ stepE -> goExpr initE >> goNode xs >> goExpr stepE
          NAssocScan _ _ _ xs -> goNode xs
          NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> goNode opN) (csOperands spec)
          NKernelPrim _ call _ -> goHNodes (kcArgs call)
          NIterate _ _ ctxs _ _ initN _ -> goHNodes ctxs >> goNode initN
          NAnnotate _ _ inner -> goNode inner

    goHNodes :: forall m specs. HNodeArgs m specs -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = goNode n >> goHNodes rest

    goHExprs :: forall m ts. HExprArgs m ts -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goExpr e >> goHExprs rest

    goIx :: forall m k. RawIx m k -> State (Set.Set Digest, Set.Set Digest, Bool) ()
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
      RIxFromOrd _ e -> goExpr e
      _ -> pure ()

    goExpr :: forall m b. RawExpr m b -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goExpr = \case
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goExpr x
      EBinOp _ _ x y -> goExpr x >> goExpr y
      ECmp _ _ x y -> goExpr x >> goExpr y
      ESelect _ c t f -> goExpr c >> goExpr t >> goExpr f
      EIf _ c t f -> goExpr c >> goExpr t >> goExpr f
      ELet _ _ rhs body -> goExpr rhs >> goExpr body
      ECast _ x -> goExpr x
      ERealPart _ x -> goExpr x
      EImagPart _ x -> goExpr x
      EMkComplex _ r i -> goExpr r >> goExpr i
      EIndex _ n ix ->
        case n of
          NInput d nm SIxUnit
            | nm == stepInputName -> do
                case eqT @b @Int64 of
                  Just Refl -> modify' (\(vis, sc, at) -> (vis, Set.insert d sc, at))
                  Nothing -> markAddrTaken
                goIx ix
          _ -> goNode n >> goIx ix
      EReduce _ _ _ _ body -> goExpr body
      EScalarPrim _ _ args -> goHExprs args
      EAnnotate _ _ e -> goExpr e
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram stms (RawExprS res)) -> mapM_ goST stms >> goExpr res
      EGuardedAffine _ _ ix _ body -> goIx ix >> goExpr body
      _ -> pure ()

    goAcc :: forall m k b. AccumStmt m k b -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goAcc = \case
      AccumWrite ix e -> goIx ix >> goExpr e
      AccumParFor _ _ ss -> mapM_ goAcc ss
      AccumWhen c ss -> goExpr c >> mapM_ goAcc ss

    goSlice :: forall m b. STMTabSlice m b -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goSlice s =
      mapM_ goExpr [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    goST :: forall m. STStmt m -> State (Set.Set Digest, Set.Set Digest, Bool) ()
    goST = \case
      STNewRef _ e -> goExpr e
      STWriteRef _ e -> goExpr e
      STNewMTab _ _ n -> goNode n
      STWriteMTab _ _ ix e -> goIx ix >> goExpr e
      STAtomicAddMTab _ _ ix e -> goIx ix >> goExpr e
      STFor _ _ ss -> mapM_ goST ss
      STWhile c ss -> goExpr c >> mapM_ goST ss
      STWhen c ss -> goExpr c >> mapM_ goST ss
      STParFor _ _ ss -> mapM_ goST ss
      STReduce _ _ _ e _ -> goExpr e
      STContractUpdate _ _ sA sB sC _ -> goSlice sA >> goSlice sB >> goSlice sC
