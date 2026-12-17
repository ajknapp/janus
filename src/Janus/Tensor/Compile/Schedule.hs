{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- | Topological DAG scheduling, liveness-interval buffer coloring, and
-- zero-allocation static scratchpad planning for @Janus.Tensor@.
--
-- For statically-sized graphs, 'planScratchBytes' computes the exact peak byte
-- requirement of all intermediate buffers (with 64-byte SIMD alignment and
-- aggressive slot reuse across non-overlapping lifetimes). Under 'ScratchAuto'
-- (the default, 64 KiB budget) or 'ScratchCallerBuf', compiled C programs emit
-- **zero** @malloc@/@calloc@/@aligned_alloc@/@free@ calls!
module Janus.Tensor.Compile.Schedule
  ( -- * Memory & Scratchpad Allocation Policy
    ScratchPolicy (..),
    defaultScratchPolicy,

    -- * Shared Scratch, Alias & Interval Packing Utilities
    resolvePlanAlias,
    exprReadsDigestOnlyAtVar,
    kernelOutEntries,
    stMultiOutEntries,
    BufferSlot (..),
    slotsPeakBytes,
    collectNodeInputNames,
    iterateExtraBytes,
    align64,
    packIntervals,
    ContractScratchPlan (..),
    ContractStepSrc (..),
    ContractWaveStep (..),
    planContractScratch,
    planContractWavefront,
    planContractWavefrontWith,
    contractTreeMaxElems,
    contractInternalScratchBytes,
    stStmtsExtraBytes,
    STMTabPlan (..),
    emptySTMTabPlan,
    stMultiDirectOutMap,
    analyzeSTMTabPlan,
    stStmtsExtraBytesWithSkip,
    assocScanScratchBytes,
    assocScanCPUScratchBytes,
    stageExtraBytes,
  )
where

import Control.Monad.State.Strict (State, execState, gets, modify')
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Foreign.Storable (Storable (sizeOf))
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    HyperEdge (..),
    Hypergraph (..),
    fromContractSpec,
  )
import Janus.Tensor.Contract.Plan (PlanConfig, defaultPlanConfig)
import Janus.Tensor.Custom (HShapes (..), KernelPrimSpec (..))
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
    RawExpr (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STOutSpecs (..),
    STProgram (..),
    STStmt (..),
    hNodeArgsLen,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    kernelOutDigest,
    monoidSpecAccBytes,
    rawNodeDigest,
    stMultiOutDigest,
  )
import Janus.Tensor.Index (DimEnv, IxKind (..), SIx (..), eqSIx, sixEvalSize, sixStaticSize)

--------------------------------------------------------------------------------
-- 1. Scratchpad Allocation Policy
--------------------------------------------------------------------------------

data ScratchPolicy
  = -- | If all dimensions are static and @spScratchBytes <= budgetBytes@, place
    -- the entire scratchpad on the C stack ('withStackBytes' — ZERO heap
    -- allocation!). Otherwise allocate a single contiguous arena via
    -- 'alignedMalloc' / 'free'.
    ScratchAuto !Int
  | -- | Always use a caller-provided scratch buffer (ZERO heap allocation for
    -- ANY statically-sized program!).
    ScratchCallerBuf
  | -- | Always allocate a single contiguous arena via 'alignedMalloc' / 'free'.
    ScratchAlloc
  deriving (Eq, Ord, Show)

defaultScratchPolicy :: ScratchPolicy
defaultScratchPolicy = ScratchAuto (64 * 1024)

--------------------------------------------------------------------------------
-- 2. Scheduled Stages & Interval-Colored Buffer Slots
--------------------------------------------------------------------------------

stMultiOutEntries :: DimEnv -> STMultiCall outs -> [(Digest, Int, Int)]
stMultiOutEntries env call = go 0 (smcOuts call)
  where
    callD = smcDigest call
    go :: forall os. Int -> STOutSpecs os -> [(Digest, Int, Int)]
    go _ STONil = []
    go !k h@(STOCons {}) = goCons k h
    goCons :: forall sh b rs. (TensorScalar b) => Int -> STOutSpecs ('(sh, b) ': rs) -> [(Digest, Int, Int)]
    goCons !k (STOCons sh _ rest) =
      (stMultiOutDigest callD k, sixEvalSize env sh, sizeOf (undefined :: b)) : go (k + 1) rest

-- | Compute @(outDigest, numElems, elemBytes)@ for every output of a
-- multi-output 'KernelCall'.
kernelOutEntries :: DimEnv -> KernelCall inSpecs outSpecs -> [(Digest, Int, Int)]
kernelOutEntries env call = go 0 (kpOutShapes (kcSpec call))
  where
    callD = kcDigest call
    go :: forall os. Int -> HShapes os -> [(Digest, Int, Int)]
    go _ HSNil = []
    go !k h@(HSCons {}) = goCons k h
    goCons :: forall sh b rs. (TensorScalar b) => Int -> HShapes ('(sh, b) ': rs) -> [(Digest, Int, Int)]
    goCons !k (HSCons sh rest) =
      (kernelOutDigest callD k, sixEvalSize env sh, sizeOf (undefined :: b)) : go (k + 1) rest

data BufferSlot = BufferSlot
  { bsDigest :: !Digest,
    bsOffsetBytes :: !Int,
    bsSizeBytes :: !Int,
    bsNumElems :: !Int,
    bsElemBytes :: !Int
  }
  deriving (Eq, Show)

slotsPeakBytes :: [BufferSlot] -> Int
slotsPeakBytes = foldl (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0

resolvePlanAlias :: Map.Map Digest Digest -> Digest -> Digest
resolvePlanAlias aliases d =
  case Map.lookup d aliases of
    Just d' | d' /= d -> resolvePlanAlias aliases d'
    _ -> d

align64 :: Int -> Int
align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64

-- | Exact post-order interval-colored scratchpad plan for all intermediate
-- tensors inside a binary 'ContractionTree'. Dead child buffers are reclaimed
-- immediately after their parent 'CBinary' step completes, reducing peak
-- contraction scratch from O(depth) monotonic bumping to the exact live peak.
data ContractScratchPlan = ContractScratchPlan
  { -- | Byte offset within the contraction's @extraBuf@ for each non-root
    -- materialized subtree (keyed by post-order node index @0, 1, ...@).
    cspOffsets :: !(IM.IntMap Int),
    -- | Exact peak bytes needed across all concurrent live subtrees.
    cspPeakBytes :: !Int
  }
  deriving (Eq, Show)

-- | Compute an exact reclaimed scratchpad layout for a 'ContractionTree'.
-- Post-order traversal assigns each materialized non-root node a liveness
-- interval @(defStep, parentStep)@ and packs them with 64-byte alignment via
-- 'packIntervals'.
planContractScratch :: Hypergraph -> ContractionTree -> ContractScratchPlan
planContractScratch hg rootTree =
  let verts = hgVerts hg
      elemB = hgElemBytes hg
      spanBytes ls =
        let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 ls
         in align64 (nOut * elemB)
      -- Post-order collect: returns (nextStep, mSelfStepAndSize, accIntervals)
      go :: Bool -> Int -> ContractionTree -> (Int, Maybe (Int, Int), [(Int, Int, Int, Int)])
      go isRoot st0 (CLeaf eid survLs) =
        let rawLs = maybe [] heLabels (IM.lookup eid (hgEdges hg))
            needsBuf = not isRoot && rawLs /= survLs
            sz = spanBytes survLs
         in if needsBuf
              then (st0 + 1, Just (st0, sz), [])
              else (st0 + 1, Nothing, [])
      go isRoot st0 (CBinary m l r) =
        let (st1, mL, ivsL) = go False st0 l
            (st2, mR, ivsR) = go False st1 r
            parentStep = st2
            childIvs =
              [ (defS, parentStep, defS, sz) | Just (defS, sz) <- [mL, mR] ]
            allIvs = ivsL <> ivsR <> childIvs
            outSz = spanBytes (bsOutLabels m)
         in if isRoot
              then (parentStep + 1, Nothing, allIvs)
              else (parentStep + 1, Just (parentStep, outSz), allIvs)
      (_, _, rawIvs) = go True 0 rootTree
      -- First-fit 64-byte aligned interval coloring over integer step IDs
      sorted = sortOn (\(defI, _, _, _) -> defI) rawIvs
      packStep [] _ acc peak = (acc, peak)
      packStep ((defI, endI, nid, sz) : rest) active acc peak =
        let live = filter (\(_, _, e) -> e >= defI) active
            off = findFree 0 sz (sortOn (\(o, _, _) -> o) live)
            newPeak = max peak (off + sz)
         in packStep rest ((off, off + sz, endI) : live) (IM.insert nid off acc) newPeak
      findFree cand _ [] = align64 cand
      findFree cand sz ((o, oEnd, _) : more)
        | align64 cand + sz <= o = align64 cand
        | otherwise = findFree (max cand oEnd) sz more
      (offMap, peakB) = packStep sorted [] IM.empty 0
   in ContractScratchPlan offMap peakB

-- | Operand source for a flattened 'ContractionTree' step: either an
-- unmaterialized leaf operand ID (@rawLs == survLs@) or a materialized
-- intermediate step ID and its output axis labels.
data ContractStepSrc
  = CStepOperand !Int
  | CStepBuf !Int ![Int]
  deriving (Eq, Show)

-- | Single materialized step inside a bottom-up wavefront schedule of a
-- 'ContractionTree', retaining exact post-order @cwsStepId@ numbering.
data ContractWaveStep
  = CWaveLeaf
      { cwsStepId :: !Int,
        cwsWave :: !Int,
        cwsIsRoot :: !Bool,
        cwsOperandId :: !Int,
        cwsSurvLabels :: ![Int]
      }
  | CWaveBinary
      { cwsStepId :: !Int,
        cwsWave :: !Int,
        cwsIsRoot :: !Bool,
        cwsMeta :: !BinaryStepMeta,
        cwsLhs :: !ContractStepSrc,
        cwsRhs :: !ContractStepSrc
      }
  deriving (Eq, Show)

-- | Schedule a 'ContractionTree' into minimum-barrier bottom-up wavefronts and
-- compute a wavefront-safe 64-byte-aligned scratchpad layout ('ContractScratchPlan').
-- Independent sibling subtrees execute in the same wave with disjoint scratch
-- buffers, and same-index elementwise 'CBinary' steps (@null (bsK meta)@ with
-- identical output label order) chain onto their producer's wave with 0 barriers
-- only when @canChainAfterRed nOut totalK@ confirms the producer uses the same
-- thread-per-output mapping as the downstream elementwise consumer.
planContractWavefrontWith ::
  (Int -> Int -> Bool) ->
  Hypergraph ->
  ContractionTree ->
  (ContractScratchPlan, [[ContractWaveStep]])
planContractWavefrontWith canChainAfterRed hg rootTree =
  let verts = hgVerts hg
      elemB = hgElemBytes hg
      spanBytes ls =
        let nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 ls
         in align64 (nOut * elemB)
      -- Post-order traversal assigning exact post-order step IDs 0, 1, ...
      go ::
        Bool ->
        Int ->
        ContractionTree ->
        (Int, ContractStepSrc, Maybe (Int, Int, Int, Bool), [(Int, Int, Int, Int)], [ContractWaveStep])
      go isRoot st0 (CLeaf eid survLs) =
        let rawLs = maybe [] heLabels (IM.lookup eid (hgEdges hg))
            needsBuf = not isRoot && rawLs /= survLs
         in if not isRoot && not needsBuf
              then (st0 + 1, CStepOperand eid, Nothing, [], [])
              else
                let sz = spanBytes survLs
                    nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 survLs
                    contracted = [v | v <- rawLs, v `notElem` survLs]
                    totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
                    isFastTrace = null survLs && length contracted == 1 && totalC >= 4
                    canChain = null contracted || (canChainAfterRed nOut totalC && not isFastTrace)
                    step = CWaveLeaf st0 0 isRoot eid survLs
                    mMat = if isRoot then Nothing else Just (st0, 0, sz, canChain)
                 in (st0 + 1, CStepBuf st0 survLs, mMat, [], [step])
      go isRoot st0 (CBinary meta lTree rTree) =
        let (st1, lSrc, mL, ivsL, stepsL) = go False st0 lTree
            (st2, rSrc, mR, ivsR, stepsR) = go False st1 rTree
            parentStep = st2
            isElwise = null (bsK meta)
            reqWave mChild cSrc = case mChild of
              Nothing -> 0
              Just (_, cW, _, cCanChain) ->
                case cSrc of
                  CStepBuf _ cLs | isElwise && cCanChain && bsOutLabels meta == cLs -> cW
                  _ -> cW + 1
            myW = max (reqWave mL lSrc) (reqWave mR rSrc)
            childIvs = [(cW, myW, cId, cSz) | Just (cId, cW, cSz, _) <- [mL, mR]]
            nOut = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsOutLabels meta)
            totalK = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 (bsK meta)
            outSz = spanBytes (bsOutLabels meta)
            myCanChain = isElwise || canChainAfterRed nOut totalK
            step = CWaveBinary parentStep myW isRoot meta lSrc rSrc
            mMat = if isRoot then Nothing else Just (parentStep, myW, outSz, myCanChain)
         in (parentStep + 1, CStepBuf parentStep (bsOutLabels meta), mMat, ivsL <> ivsR <> childIvs, stepsL <> stepsR <> [step])
      (_, _, _, rawIvs, allSteps) = go True 0 rootTree
      -- Pack intervals over wave numbers so concurrent same-wave steps get strictly disjoint scratch buffers
      sortedIvs = sortOn (\(defW, _, nid, _) -> (defW, nid)) rawIvs
      packStep [] _ acc peak = (acc, peak)
      packStep ((defW, endW, nid, sz) : rest) active acc peak =
        let live = filter (\(_, _, e) -> e >= defW) active
            off = findFree 0 sz (sortOn (\(o, _, _) -> o) live)
            newPeak = max peak (off + sz)
         in packStep rest ((off, off + sz, endW) : live) (IM.insert nid off acc) newPeak
      findFree cand _ [] = align64 cand
      findFree cand sz ((o, oEnd, _) : more)
        | align64 cand + sz <= o = align64 cand
        | otherwise = findFree (max cand oEnd) sz more
      (offMap, peakB) = packStep sortedIvs [] IM.empty 0
      -- Group steps by wave while preserving post-order step ID order within each wave
      waveMap =
        foldl
          (\mp st -> IM.insertWith (\new old -> old <> new) (cwsWave st) [st] mp)
          IM.empty
          allSteps
   in (ContractScratchPlan offMap peakB, map snd (IM.toAscList waveMap))

planContractWavefront :: Bool -> Hypergraph -> ContractionTree -> (ContractScratchPlan, [[ContractWaveStep]])
planContractWavefront allowElwiseAfterContract =
  planContractWavefrontWith (\_ _ -> allowElwiseAfterContract)

-- | Maximum element count across all materialized leaves, intermediates, and
-- root output of a 'ContractionTree' (used to allow multi-step small
-- contractions to execute inside @blockIdx.x == 0@ with fast @syncBlock@).
contractTreeMaxElems :: Hypergraph -> ContractSpec i a -> ContractionTree -> Int
contractTreeMaxElems hg spec = go True
  where
    verts = hgVerts hg
    opArr = IM.fromList (zip [0 ..] (csOperands spec))
    sizeOfLs = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1
    go isRoot = \case
      CLeaf eid survLs ->
        case IM.lookup eid opArr of
          Just (ContractOperand _ rawLs) | not isRoot && rawLs == survLs -> 0
          _ -> sizeOfLs survLs
      CBinary meta l r ->
        max (sizeOfLs (bsOutLabels meta)) (max (go False l) (go False r))

-- | Compute the exact internal scratch bytes needed while executing a binary
-- 'ContractionTree' with dead-buffer reclamation (safe for both DFS post-order
-- and bottom-up wavefront execution, excluding the final root output).
contractInternalScratchBytes :: Hypergraph -> ContractionTree -> Int
contractInternalScratchBytes hg tr =
  max
    (cspPeakBytes (planContractScratch hg tr))
    (max (cspPeakBytes (fst (planContractWavefront True hg tr))) (cspPeakBytes (fst (planContractWavefront False hg tr))))

-- | Destination-Passing Style (DPS) & copy-elimination plan for top-level
-- 'STNewMTab' allocations in a 'TensorST' block.
data STMTabPlan = STMTabPlan
  { -- | Top-level 'MTab' IDs that are NEVER written anywhere in the block
    -- (and not aliased to a direct output): read directly from contiguous
    -- 'initNode' with zero copy and zero scratch!
    stmpReadOnlyIds :: !IS.IntSet,
    -- | Top-level 'MTab' IDs that are unconditionally overwritten across every
    -- element before their first read: skip the initial zero/copy fill loop!
    stmpSkipInitIds :: !IS.IntSet,
    -- | Top-level 'MTab' IDs mapped directly to a final output digest buffer
    -- (eliminates BOTH scratch allocation AND trailing 'copyFrozenMTab'!).
    stmpDirectOutIds :: !(IM.IntMap Digest)
  }
  deriving (Eq, Show)

emptySTMTabPlan :: STMTabPlan
emptySTMTabPlan = STMTabPlan IS.empty IS.empty IM.empty

-- | Map each unique frozen 'MTab' ID in an 'STMultiCall' to its output digest.
-- Any ID returned more than once is omitted so it is never aliased to two
-- distinct output buffers.
stMultiDirectOutMap :: Digest -> STOutSpecs outs -> IM.IntMap Digest
stMultiDirectOutMap callD outs0 =
  let pairs = go 0 outs0
      counts = foldl' (\m (rid, _) -> IM.insertWith (+) rid (1 :: Int) m) IM.empty pairs
   in IM.fromList [(rid, dig) | (rid, dig) <- pairs, IM.lookup rid counts == Just 1]
  where
    go :: forall os. Int -> STOutSpecs os -> [(Int, Digest)]
    go _ STONil = []
    go !k (STOCons _ rid rest) = (rid, stMultiOutDigest callD k) : go (k + 1) rest

-- | Analyze top-level 'STNewMTab' statements in @stms@ for zero-copy read-only
-- aliasing, overwrite-before-read init elision, and direct-output DPS aliasing.
analyzeSTMTabPlan :: [STStmt] -> IM.IntMap Digest -> STMTabPlan
analyzeSTMTabPlan stms directOutCand =
  let -- Top-level MTab allocations (only those allocated exactly once at top-level)
      topAllocs = [(tid, dig) | STNewMTab tid _ _ <- stms, let dig = tid]
      allocCounts = foldl' (\m (tid, _) -> IM.insertWith (+) tid (1 :: Int) m) IM.empty topAllocs
      uniqueTopIds = IS.fromList [tid | (tid, c) <- IM.toList allocCounts, c == 1]
      writtenIds = collectWritten stms
      directOuts = IM.filterWithKey (\tid _ -> IS.member tid uniqueTopIds) directOutCand
      readOnlyIds =
        IS.filter
          (\tid -> not (IS.member tid writtenIds) && IM.notMember tid directOuts)
          uniqueTopIds
      skipInitIds = collectSkipInit uniqueTopIds stms
   in STMTabPlan
        { stmpReadOnlyIds = readOnlyIds,
          stmpSkipInitIds = skipInitIds,
          stmpDirectOutIds = directOuts
        }
  where
    collectWritten :: [STStmt] -> IS.IntSet
    collectWritten = foldl' (\acc s -> IS.union acc (stmtWritten s)) IS.empty

    stmtWritten :: STStmt -> IS.IntSet
    stmtWritten = \case
      STWriteMTab tid _ _ _ -> IS.singleton tid
      STAtomicAddMTab tid _ _ _ -> IS.singleton tid
      STContractUpdate _ _ _ _ sliceC _ -> IS.singleton (smsTabId sliceC)
      STFor _ _ body -> collectWritten body
      STParFor _ _ body -> collectWritten body
      STWhile _ body -> collectWritten body
      STWhen _ body -> collectWritten body
      _ -> IS.empty

    exprReadsTid :: Int -> RawExpr b -> Bool
    exprReadsTid tid = goE
      where
        goE :: RawExpr c -> Bool
        goE = \case
          EReadMTab _ t _ ix -> t == tid || goIx ix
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
          EMkComplex _ r i -> goE r || goE i
          EIndex _ _ ix -> goIx ix
          EReduce _ _ _ _ b -> goE b
          EScalarPrim _ _ args -> goH args
          EAnnotate _ _ x -> goE x
          ERunSTScalar _ (STProgram body r) -> stmtsReadTid tid body || goE r
          EGuardedAffine _ _ ix _ b -> goIx ix || goE b
          _ -> False
        goH :: HExprArgs ts -> Bool
        goH HANil = False
        goH (HACons e rest) = goE e || goH rest
        goIx :: IxExpr k -> Bool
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

    sliceReadsTid :: Int -> STMTabSlice c -> Bool
    sliceReadsTid tid sl =
      smsTabId sl == tid
        || exprReadsTid tid (smsRowOff sl)
        || exprReadsTid tid (smsColOff sl)
        || exprReadsTid tid (smsRows sl)
        || exprReadsTid tid (smsCols sl)
        || exprReadsTid tid (smsRowStride sl)

    stmtReadsTid :: Int -> STStmt -> Bool
    stmtReadsTid tid = \case
      STNewRef _ e -> exprReadsTid tid e
      STWriteRef _ e -> exprReadsTid tid e
      STNewMTab _ _ _ -> False
      STWriteMTab _ _ ix e -> ixReadsTid tid ix || exprReadsTid tid e
      STAtomicAddMTab t _ ix e -> t == tid || ixReadsTid tid ix || exprReadsTid tid e
      STFor _ _ body -> stmtsReadTid tid body
      STParFor _ _ body -> stmtsReadTid tid body
      STWhile c body -> exprReadsTid tid c || stmtsReadTid tid body
      STWhen c body -> exprReadsTid tid c || stmtsReadTid tid body
      STReduce _ _ _ e _ -> exprReadsTid tid e
      STContractUpdate _ _ sA sB sC _ ->
        sliceReadsTid tid sA || sliceReadsTid tid sB || sliceReadsTid tid sC

    stmtsReadTid :: Int -> [STStmt] -> Bool
    stmtsReadTid tid = any (stmtReadsTid tid)

    isFullVarIx :: Int -> IxExpr k -> Bool
    isFullVarIx v = \case
      RIxVar v' _ -> v == v'
      RIxPair (RIxFst (RIxVar v1 _)) (RIxSnd (RIxVar v2 _)) -> v1 == v && v2 == v
      _ -> False

    isFullPairIx :: Int -> Int -> IxExpr k -> Bool
    isFullPairIx v1 v2 = \case
      RIxPair (RIxVar a _) (RIxVar b _) -> a == v1 && b == v2
      _ -> False

    bodyOverwritesFull1D :: Int -> Int -> [STStmt] -> Bool
    bodyOverwritesFull1D _ _ [] = False
    bodyOverwritesFull1D tid v (s : rest) = case s of
      STWriteMTab t _ ix valE
        | t == tid ->
            not (exprReadsTid tid valE)
              && not (ixReadsTid tid ix)
              && isFullVarIx v ix
      _
        | stmtReadsTid tid s || IS.member tid (stmtWritten s) -> False
        | otherwise -> bodyOverwritesFull1D tid v rest

    bodyOverwritesFull2D :: Int -> Int -> Int -> [STStmt] -> Bool
    bodyOverwritesFull2D _ _ _ [] = False
    bodyOverwritesFull2D tid v1 v2 (s : rest) = case s of
      STWriteMTab t _ ix valE
        | t == tid ->
            not (exprReadsTid tid valE)
              && not (ixReadsTid tid ix)
              && isFullPairIx v1 v2 ix
      _
        | stmtReadsTid tid s || IS.member tid (stmtWritten s) -> False
        | otherwise -> bodyOverwritesFull2D tid v1 v2 rest

    -- Check whether @body@ writes every static channel @0 .. k-1@ of
    -- @RIxPair (RIxVar v _) (RIxConst c _)@ before any read of @tid@.
    bodyOverwritesAllChannels :: Int -> Int -> Int -> [STStmt] -> Bool
    bodyOverwritesAllChannels tid v k = go IS.empty
      where
        go seen [] = IS.size seen == k
        go seen (s : rest) = case s of
          STWriteMTab t _ ix valE
            | t == tid ->
                if exprReadsTid tid valE || ixReadsTid tid ix
                  then False
                  else case ix of
                    RIxPair p (RIxConst c _)
                      | isFullVarIx v p && c >= 0 && c < k ->
                          let seen' = IS.insert c seen
                           in if IS.size seen' == k then True else go seen' rest
                    _ -> False
          _
            | stmtReadsTid tid s || IS.member tid (stmtWritten s) -> False
            | otherwise -> go seen rest

    ixReadsTid :: Int -> IxExpr k -> Bool
    ixReadsTid tid = \case
      RIxPair a b -> ixReadsTid tid a || ixReadsTid tid b
      RIxFst p -> ixReadsTid tid p
      RIxSnd p -> ixReadsTid tid p
      RIxInL _ a -> ixReadsTid tid a
      RIxInR _ b -> ixReadsTid tid b
      RIxTag _ a -> ixReadsTid tid a
      RIxUntag a -> ixReadsTid tid a
      RIxApplyIso _ a -> ixReadsTid tid a
      RIxApplyPrism _ a -> ixReadsTid tid a
      RIxFromOrd _ e -> exprReadsTid tid e
      _ -> False

    overwrittenBeforeRead :: forall sh. Int -> SIx sh -> [STStmt] -> Bool
    overwrittenBeforeRead _ _ [] = False
    overwrittenBeforeRead tid sh (s : rest) = case s of
      STParFor sh' v body
        | isJust (eqSIx sh sh') -> bodyOverwritesFull1D tid v body
        | SIxProd a b <- sh,
          isJust (eqSIx a sh'),
          Just k <- sixStaticSize b,
          k >= 1 && k <= 16 ->
            bodyOverwritesAllChannels tid v k body
      STFor sh' v body
        | isJust (eqSIx sh sh') -> bodyOverwritesFull1D tid v body
        | SIxProd a b <- sh,
          isJust (eqSIx a sh'),
          Just k <- sixStaticSize b,
          k >= 1 && k <= 16 ->
            bodyOverwritesAllChannels tid v k body
      STParFor s1 v1 [STFor s2 v2 body]
        | SIxProd a b <- sh, isJust (eqSIx a s1), isJust (eqSIx b s2) ->
            bodyOverwritesFull2D tid v1 v2 body
      STFor s1 v1 [STFor s2 v2 body]
        | SIxProd a b <- sh, isJust (eqSIx a s1), isJust (eqSIx b s2) ->
            bodyOverwritesFull2D tid v1 v2 body
      STParFor s1 v1 [STParFor s2 v2 body]
        | SIxProd a b <- sh, isJust (eqSIx a s1), isJust (eqSIx b s2) ->
            bodyOverwritesFull2D tid v1 v2 body
      _
        | stmtReadsTid tid s || IS.member tid (stmtWritten s) -> False
        | otherwise -> overwrittenBeforeRead tid sh rest

    collectSkipInit :: IS.IntSet -> [STStmt] -> IS.IntSet
    collectSkipInit _ [] = IS.empty
    collectSkipInit validIds (s : rest) =
      let tailSet = collectSkipInit validIds rest
       in case s of
            STNewMTab tid sh _
              | IS.member tid validIds,
                overwrittenBeforeRead tid sh rest ->
                  IS.insert tid tailSet
            _ -> tailSet

-- | Recursively compute exact 64-byte-aligned scratchpad bytes required by all
-- 'STNewMTab' allocations inside a list of 'STStmt's (including nested
-- 'STFor', 'STWhile', and 'STWhen' blocks, using exact element sizes).
stStmtsExtraBytes :: DimEnv -> [STStmt] -> Int
stStmtsExtraBytes env = stStmtsExtraBytesWithSkip env IS.empty

-- | Like 'stStmtsExtraBytes', skipping top-level 'STNewMTab' allocations whose
-- IDs are in @skipTopIds@ (e.g., direct-output DPS aliased or read-only
-- zero-copy 'MTab's).
stStmtsExtraBytesWithSkip :: DimEnv -> IS.IntSet -> [STStmt] -> Int
stStmtsExtraBytesWithSkip env skipTopIds = sum . map goTop
  where
    goTop = \case
      STNewMTab tid s (_ :: RawNode j b)
        | IS.member tid skipTopIds -> 0
        | otherwise -> align64 (sixEvalSize env s * sizeOf (undefined :: b))
      STFor _ _ body -> stStmtsExtraBytes env body
      STWhile _ body -> stStmtsExtraBytes env body
      STWhen _ body -> stStmtsExtraBytes env body
      STParFor _ _ body -> stStmtsExtraBytes env body
      _ -> 0

-- | Compute exact 64-byte-aligned scratchpad bytes required for multi-block
-- associative scan (double buffer + recursive block-total/prefix pyramid)
-- assuming block capacity @>= 4@.
assocScanScratchBytes :: Int -> Int -> Int
assocScanScratchBytes accElemBytes nElems
  | nElems <= 0 = 0
  | otherwise =
      let base = 2 * align64 (nElems * accElemBytes)
          goBlocks m
            | m <= 1 = 0
            | otherwise =
                let lv = 2 * align64 (m * accElemBytes)
                    nextM = (m + 3) `div` 4
                 in lv + if m <= 4 then 0 else goBlocks nextM
       in base + goBlocks ((nElems + 3) `div` 4)

-- | Exact 64-byte-aligned scratchpad bytes required for CPU 2-pass parallel
-- associative scan (at most 32 chunk totals when @not preHasManifest@, or
-- @nElems@ accumulator buffer + 64 chunk totals when @preHasManifest@),
-- instead of CUDA's 4-way pyramid scratch.
assocScanCPUScratchBytes :: Bool -> Int -> Int -> Int
assocScanCPUScratchBytes preHasManifest accElemBytes nElems
  | nElems < 2 = 0
  | not preHasManifest = align64 (33 * accElemBytes)
  | otherwise = align64 (nElems * accElemBytes) + align64 (65 * accElemBytes)

-- | Base extra scratchpad bytes needed for an 'NIterate' stage's ping-pong
-- buffers and @tBox@ (exact sub-plan scratch is computed by 'planClusterIterate').
iterateExtraBytes ::
  (TensorScalar a) =>
  PlanConfig ->
  DimEnv ->
  SIx st ->
  SIx diag ->
  Int ->
  RawNode (IxSum st diag) a ->
  Int
iterateExtraBytes _ env st diag elemB _ =
  let stSize = sixEvalSize env st
      diagSize = sixEvalSize env diag
      bufBytes = align64 (max 1 (stSize + diagSize) * elemB)
   in 2 * bufBytes + 64

-- | Compute extra internal scratchpad bytes needed inside a stage (e.g. local
-- 'MTab' buffers inside 'NRunST', or intermediate contraction tensors inside
-- 'NContract').
stageExtraBytes :: forall i a. (TensorScalar a) => DimEnv -> RawNode i a -> Maybe ContractionTree -> Int
stageExtraBytes env node mTree = case node of
  NContract _ _ spec ->
    case mTree of
      Just tr -> contractInternalScratchBytes (fromContractSpec env spec) tr
      Nothing -> 0
  NRunST _ _ (STProgram stms _) ->
    stStmtsExtraBytes env stms
  NRunSTOut _ call _ ->
    stStmtsExtraBytes env (smcStmts call)
  NAssocScan _ ms s _ ->
    assocScanScratchBytes (monoidSpecAccBytes ms) (sixEvalSize env s)
  NKernelPrim _ call _ ->
    align64 (kpExtraScratchBytes (kcSpec call) env)
  NIterate _ _ _ st diag _ stepBody ->
    iterateExtraBytes defaultPlanConfig env st diag (sizeOf (undefined :: a)) stepBody
  _ -> 0

--------------------------------------------------------------------------------
-- 3. Post-Order DAG Traversal & Linear-Scan Interval Coloring
--------------------------------------------------------------------------------

packIntervals ::
  [(Int, Int, Digest, Int, Int, Int)] ->
  (Map.Map Digest BufferSlot, Int)
packIntervals reqs =
  let sorted = sortOn (\(defI, _, _, _, _, _) -> defI) reqs
      go [] _ acc peak = (acc, peak)
      go ((defI, endI, dig, sz, nE, eB) : rest) active acc peak =
        -- Evict intervals whose lifetime ended strictly before defI
        let live = filter (\(_, _, e) -> e >= defI) active
            -- Find lowest 64-byte-aligned offset not overlapping any live [off, off+len)
            off = findFreeOffset 0 sz (sortOn (\(o, _, _) -> o) live)
            slot = BufferSlot dig off sz nE eB
            newPeak = max peak (off + sz)
         in go rest ((off, off + sz, endI) : live) (Map.insert dig slot acc) newPeak
      findFreeOffset cand _ [] = align64 cand
      findFreeOffset cand sz ((o, oEnd, _) : more)
        | align64 cand + sz <= o = align64 cand
        | otherwise = findFreeOffset (max cand oEnd) sz more
   in go sorted [] Map.empty 0

-- | Repack intermediate scratchpad slots of a 'ScheduledPlan' by true-RAW
-- wavefront intervals rather than DFS post-order step indices, eliminating
-- false WAR \/ WAW slot-reuse hazards between independent parallel branches
-- inside cooperative single-kernel GPU execution. Also recursively repacks
-- nested 'NIterate' step plans and updates 'stExtraScratch' accordingly.
exprReadsDigestOnlyAtVar :: Map.Map Digest Digest -> Digest -> Int -> RawExpr a -> Bool
exprReadsDigestOnlyAtVar aliases targetDig ixVar = goE
  where
    resolveA = resolvePlanAlias aliases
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

-- | Collect all non-'NInput' buffer 'Digest's directly read by a 'SomeStage',
-- resolving zero-copy aliases in @aliases@.
collectNodeInputNames :: RawNode i a -> Set.Set Text.Text
collectNodeInputNames root =
  snd (execState (goNode root) (Set.empty, Set.empty))
  where
    goNode :: forall j b. RawNode j b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goNode n = do
      let d = rawNodeDigest n
      seen <- gets (Set.member d . fst)
      if seen
        then pure ()
        else do
          modify' (\(vis, ins) -> (Set.insert d vis, ins))
          case n of
            NInput _ nm _ -> modify' (\(vis, ins) -> (vis, Set.insert nm ins))
            NFor _ _ _ body -> goExpr body
            NReindex _ _ inner -> goNode inner
            NScatter _ _ _ _ _ ix valE -> goIx ix >> goExpr valE
            NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
            NRunST _ _ (STProgram stms _) -> mapM_ goST stms
            NRunSTOut _ call _ -> mapM_ goST (smcStmts call)
            NScan _ _ initE xs _ _ stepE -> goExpr initE >> goNode xs >> goExpr stepE
            NAssocScan _ _ _ xs -> goNode xs
            NContract _ _ spec -> mapM_ (\(ContractOperand opN _) -> goNode opN) (csOperands spec)
            NKernelPrim _ call _ -> goHNodes (kcArgs call)
            NIterate _ _ ctxs _ _ initN stepBody -> do
              goHNodes ctxs
              goNode initN
              let bound =
                    Set.fromList
                      ( iterStepInputName
                          : iterStateInputName
                          : [iterCtxInputName k | k <- [0 .. hNodeArgsLen ctxs - 1]]
                      )
                  freeBody = Set.difference (collectNodeInputNames stepBody) bound
              modify' (\(vis, ins) -> (vis, Set.union freeBody ins))
            NAnnotate _ _ inner -> goNode inner

    goHNodes :: HNodeArgs specs -> State (Set.Set Digest, Set.Set Text.Text) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = goNode n >> goHNodes rest

    goHExprs :: HExprArgs ts -> State (Set.Set Digest, Set.Set Text.Text) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goExpr e >> goHExprs rest

    goIx :: IxExpr k -> State (Set.Set Digest, Set.Set Text.Text) ()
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

    goExpr :: RawExpr b -> State (Set.Set Digest, Set.Set Text.Text) ()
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
      EIndex _ n ix -> goNode n >> goIx ix
      EReduce _ _ _ _ body -> goExpr body
      EScalarPrim _ _ args -> goHExprs args
      EAnnotate _ _ e -> goExpr e
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram stms res) -> mapM_ goST stms >> goExpr res
      EGuardedAffine _ _ ix _ body -> goIx ix >> goExpr body
      _ -> pure ()

    goAcc :: AccumStmt k b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goAcc = \case
      AccumWrite ix e -> goIx ix >> goExpr e
      AccumParFor _ _ body -> mapM_ goAcc body
      AccumWhen c body -> goExpr c >> mapM_ goAcc body

    goSlice :: STMTabSlice b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goSlice s =
      mapM_ goExpr [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    goST :: STStmt -> State (Set.Set Digest, Set.Set Text.Text) ()
    goST = \case
      STNewRef _ e -> goExpr e
      STWriteRef _ e -> goExpr e
      STNewMTab _ _ n -> goNode n
      STWriteMTab _ _ ix e -> goIx ix >> goExpr e
      STAtomicAddMTab _ _ ix e -> goIx ix >> goExpr e
      STFor _ _ body -> mapM_ goST body
      STWhile c body -> goExpr c >> mapM_ goST body
      STWhen c body -> goExpr c >> mapM_ goST body
      STParFor _ _ body -> mapM_ goST body
      STReduce _ _ _ body _ -> goExpr body
      STContractUpdate _ _ sA sB sC _ -> goSlice sA >> goSlice sB >> goSlice sC
