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

    -- * Scheduled Stages & Buffer Slots
    SomeStage (..),
    stageOutputs,
    stageReadDigests,
    stageDirectDeps,
    stageExtraScratch,
    stageKeyDigest,
    resolvePlanAlias,
    exprReadsDigestOnlyAtVar,
    kernelOutEntries,
    stMultiOutEntries,
    BufferSlot (..),
    ScheduledPlan (..),
    scheduleNode,
    scheduleMultiNodes,
    repackPlanWavefront,
    splitScheduledPlanInvariant,
    collectNodeInputNames,
    iterateExtraBytes,
    planScratchBytes,
    align64,
    packIntervals,
    ContractScratchPlan (..),
    ContractStepSrc (..),
    ContractWaveStep (..),
    planContractScratch,
    planContractWavefront,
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
    adjustPlanForCPUScanScratch,
    stageExtraBytes,
  )
where

import Control.Monad.State.Strict (State, execState, gets, modify', runState)
import qualified Data.ByteString as BS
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
import Janus.Tensor.Contract.Plan (PlanConfig, defaultPlanConfig, planContraction)
import Janus.Tensor.Custom (HShapes (..), KernelPrimSpec (..), PrimPurity (..))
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
    SomeRawNode (..),
    hNodeArgsLen,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    kernelAllOutDigests,
    kernelOutDigest,
    monoidSpecAccBytes,
    rawNodeDigest,
    rawNodeShape,
    stMultiAllOutDigests,
    stMultiOutDigest,
    stOutSpecsShapes,
  )
import Janus.Tensor.Index (DimEnv, IxKind (..), IxMorph (..), SIx (..), eqSIx, isOrdinalIdentityIso, sixEvalSize, sixStaticSize)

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

data SomeStage where
  SomeStage ::
    (TensorScalar a) =>
    { stDigest :: !Digest,
      stNode :: !(RawNode i a),
      stNumElems :: !Int,
      stElemBytes :: !Int,
      stContractTree :: !(Maybe ContractionTree),
      stExtraScratchBytes :: !Int
    } ->
    SomeStage
  SomeKernelStage ::
    { sksCallDigest :: !Digest,
      sksCall :: !(KernelCall inSpecs outSpecs),
      sksOutputs :: ![(Digest, Int, Int)],
      sksExtraScratchBytes :: !Int
    } ->
    SomeStage
  SomeSTMultiStage ::
    { sstsCallDigest :: !Digest,
      sstsCall :: !(STMultiCall outs),
      sstsOutputs :: ![(Digest, Int, Int)],
      sstsExtraScratchBytes :: !Int
    } ->
    SomeStage

stageKeyDigest :: SomeStage -> Digest
stageKeyDigest (SomeStage {stDigest = d}) = d
stageKeyDigest (SomeKernelStage {sksCallDigest = d}) = d
stageKeyDigest (SomeSTMultiStage {sstsCallDigest = d}) = d

stageOutputs :: SomeStage -> [(Digest, Int, Int)]
stageOutputs (SomeStage {stDigest = d, stNumElems = n, stElemBytes = eb}) = [(d, n, eb)]
stageOutputs (SomeKernelStage {sksOutputs = outs}) = outs
stageOutputs (SomeSTMultiStage {sstsOutputs = outs}) = outs

stageExtraScratch :: SomeStage -> Int
stageExtraScratch (SomeStage {stExtraScratchBytes = b}) = b
stageExtraScratch (SomeKernelStage {sksExtraScratchBytes = b}) = b
stageExtraScratch (SomeSTMultiStage {sstsExtraScratchBytes = b}) = b

-- | Compute @(outDigest, numElems, elemBytes)@ for every output of a
-- multi-output 'STMultiCall'.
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

data ScheduledPlan = ScheduledPlan
  { spRootDigest :: !Digest,
    spStages :: ![SomeStage],
    spSlots :: !(Map.Map Digest BufferSlot),
    spAliases :: !(Map.Map Digest Digest),
    spScratchBytes :: !Int,
    spIsStatic :: !Bool
  }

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
-- identical output label order) chain onto their producer's wave with 0 barriers.
planContractWavefront :: Bool -> Hypergraph -> ContractionTree -> (ContractScratchPlan, [[ContractWaveStep]])
planContractWavefront allowElwiseAfterContract hg rootTree =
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
                    contracted = [v | v <- rawLs, v `notElem` survLs]
                    totalC = foldr (\v acc -> acc * IM.findWithDefault 1 v verts) 1 contracted
                    isFastTrace = null survLs && length contracted == 1 && totalC >= 4
                    canChain = allowElwiseAfterContract || not isFastTrace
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
            outSz = spanBytes (bsOutLabels meta)
            myCanChain = allowElwiseAfterContract || isElwise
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

-- | Recompute 'NAssocScan' extra scratchpad bytes in a Classic 'ScheduledPlan'
-- using the exact CPU 2-pass bound instead of CUDA's 4-way pyramid bound.
adjustPlanForCPUScanScratch :: ScheduledPlan -> ScheduledPlan
adjustPlanForCPUScanScratch plan =
  let adjustStg = \case
        s@(SomeStage {stNode = NAssocScan _ ms _ _, stNumElems = nE}) ->
          s {stExtraScratchBytes = assocScanCPUScratchBytes False (monoidSpecAccBytes ms) nE}
        other -> other
      stages' = map adjustStg (spStages plan)
      interPeak =
        foldl (\acc sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)) 0 (Map.elems (spSlots plan))
      maxExtra = foldl max 0 (map stageExtraScratch stages')
      scratch' = align64 interPeak + maxExtra
   in plan {spStages = stages', spScratchBytes = scratch'}

-- | Exact extra scratchpad bytes needed inside an 'NIterate' stage:
-- 2 ping-pong @(st + diag)@ buffers + 64-byte aligned @tBox@ + sub-plan scratch.
iterateExtraBytes ::
  (TensorScalar a) =>
  PlanConfig ->
  DimEnv ->
  SIx st ->
  SIx diag ->
  Int ->
  RawNode (IxSum st diag) a ->
  Int
iterateExtraBytes pCfg env st diag elemB stepBody =
  let stSize = sixEvalSize env st
      diagSize = sixEvalSize env diag
      bufBytes = align64 (max 1 (stSize + diagSize) * elemB)
      stepPlan0 = scheduleNode pCfg env stepBody
      varIns = Set.fromList [iterStepInputName, iterStateInputName]
      stepScratch = case splitScheduledPlanInvariant varIns stepPlan0 of
        Just (_, _, totSc) -> totSc
        Nothing -> spScratchBytes stepPlan0
   in 2 * bufBytes + 64 + stepScratch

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

data CollectState = CollectState
  { csVisited :: !(Set.Set Digest),
    csRevStages :: ![SomeStage],
    csDeps :: !(Map.Map Digest [Digest]),
    csAliases :: !(Map.Map Digest Digest),
    csAllStatic :: !Bool
  }

-- | Topologically schedule a 'RawNode' DAG, plan optimal 'ContractionTree's
-- for every 'NContract' node, and pack all intermediate buffers into a single
-- flat 64-byte-aligned scratchpad via linear-scan liveness interval coloring.
scheduleNode ::
  forall i a.
  (TensorScalar a) =>
  PlanConfig ->
  DimEnv ->
  RawNode i a ->
  ScheduledPlan
scheduleNode planCfg env root =
  fst (scheduleMultiNodes planCfg env [SomeRawNode root])

-- | Topologically schedule a multi-output 'RawNode' DAG into one shared
-- 'ScheduledPlan' (leaving all output roots out of intermediate scratchpad
-- slots so every root writes directly into its caller-supplied output buffer).
scheduleMultiNodes ::
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  (ScheduledPlan, [Digest])
scheduleMultiNodes _ _ [] =
  ( ScheduledPlan
      { spRootDigest = Digest BS.empty,
        spStages = [],
        spSlots = Map.empty,
        spAliases = Map.empty,
        spScratchBytes = 0,
        spIsStatic = True
      },
    []
  )
scheduleMultiNodes planCfg env roots =
  let (rootDigs, finalSt) =
        runState
          (mapM (\(SomeRawNode r) -> visitNode r) roots)
          CollectState
            { csVisited = Set.empty,
              csRevStages = [],
              csDeps = Map.empty,
              csAliases = Map.empty,
              csAllStatic = True
            }
      stages = reverse (csRevStages finalSt)
      rootD = case rootDigs of
        (d : _) -> d
        [] -> Digest BS.empty
      rootSet = Set.fromList rootDigs
      -- Compute liveness intervals (defIdx, lastUseIdx) for intermediate nodes
      -- (inputs are caller-owned; roots write directly into caller output buffers)
      lastUseMap =
        foldl
          ( \acc (idx, stg) ->
              let d = stageKeyDigest stg
                  deps = Map.findWithDefault [] d (csDeps finalSt)
               in foldl (\m dep -> Map.insertWith max dep idx m) acc deps
          )
          Map.empty
          (zip [0 :: Int ..] stages)
      -- Collect intermediate buffer requests: (defIdx, lastUseIdx, digest, sizeBytes, nElems, elemB)
      intermediates =
        [ ( idx,
            Map.findWithDefault idx d lastUseMap,
            d,
            align64 (nEl * eB),
            nEl,
            eB
          )
          | (idx, stg) <- zip [0 :: Int ..] stages,
            not (isInputStage stg),
            (d, nEl, eB) <- stageOutputs stg,
            not (Set.member d rootSet)
        ]
      -- Linear-scan interval coloring for intermediate buffers
      (slotMap, interPeak) = packIntervals intermediates
      -- Plus maximum extra per-stage scratch (non-overlapping across sequential stages!)
      maxExtra = foldl max 0 (map stageExtraScratch stages)
      totalScratch = align64 (interPeak + maxExtra)
   in ( ScheduledPlan
          { spRootDigest = rootD,
            spStages = stages,
            spSlots = slotMap,
            spAliases = csAliases finalSt,
            spScratchBytes = totalScratch,
            spIsStatic = csAllStatic finalSt
          },
        rootDigs
      )
  where
    initRootSet = Set.fromList [rawNodeDigest r | SomeRawNode r <- roots]

    isInputStage (SomeStage _ (NInput {}) _ _ _ _) = True
    isInputStage _ = False

    allOutShapesStatic :: HShapes os -> Bool
    allOutShapesStatic HSNil = True
    allOutShapesStatic (HSCons sh rest) = isJust (sixStaticSize sh) && allOutShapesStatic rest

    visitNode :: forall j b. (TensorScalar b) => RawNode j b -> State CollectState Digest
    visitNode node = case node of
      NReindex d (MorphIso iso) inner
        | isOrdinalIdentityIso iso && not (Set.member d initRootSet) -> do
            seen <- gets (Set.member d . csVisited)
            if seen
              then gets (\st -> resolvePlanAlias (csAliases st) d)
              else do
                modify' (\st -> st {csVisited = Set.insert d (csVisited st)})
                let isSt = isJust (sixStaticSize (rawNodeShape node))
                modify' (\st -> st {csAllStatic = csAllStatic st && isSt})
                targetD <- visitNode inner
                modify' (\st -> st {csAliases = Map.insert d targetD (csAliases st)})
                pure targetD
      NAnnotate d _ inner
        | not (Set.member d initRootSet) -> do
            seen <- gets (Set.member d . csVisited)
            if seen
              then gets (\st -> resolvePlanAlias (csAliases st) d)
              else do
                modify' (\st -> st {csVisited = Set.insert d (csVisited st)})
                let isSt = isJust (sixStaticSize (rawNodeShape node))
                modify' (\st -> st {csAllStatic = csAllStatic st && isSt})
                targetD <- visitNode inner
                modify' (\st -> st {csAliases = Map.insert d targetD (csAliases st)})
                pure targetD
      NKernelPrim outDig call _ -> do
        let callD = kcDigest call
        seen <- gets (Set.member callD . csVisited)
        if seen
          then pure outDig
          else do
            let outDigs = kernelAllOutDigests call
            modify' (\st -> st {csVisited = foldl (flip Set.insert) (Set.insert callD (csVisited st)) outDigs})
            let isSt = allOutShapesStatic (kpOutShapes (kcSpec call))
            modify' (\st -> st {csAllStatic = csAllStatic st && isSt})
            deps <- visitHNodes (kcArgs call)
            let outs = kernelOutEntries env call
                extraB = align64 (kpExtraScratchBytes (kcSpec call) env)
                stg = SomeKernelStage callD call outs extraB
            modify' $ \st ->
              st
                { csRevStages = stg : csRevStages st,
                  csDeps = Map.insert callD deps (csDeps st)
                }
            pure outDig
      NRunSTOut outDig call _ -> do
        let callD = smcDigest call
        seen <- gets (Set.member callD . csVisited)
        if seen
          then pure outDig
          else do
            let outDigs = stMultiAllOutDigests call
            modify' (\st -> st {csVisited = foldl (flip Set.insert) (Set.insert callD (csVisited st)) outDigs})
            let isSt = allOutShapesStatic (stOutSpecsShapes (smcOuts call))
            modify' (\st -> st {csAllStatic = csAllStatic st && isSt})
            deps <- concat <$> mapM visitSTStmt (smcStmts call)
            let outs = stMultiOutEntries env call
                stPlan = analyzeSTMTabPlan (smcStmts call) (stMultiDirectOutMap callD (smcOuts call))
                skipAlloc = IS.union (stmpReadOnlyIds stPlan) (IM.keysSet (stmpDirectOutIds stPlan))
                extraB = stStmtsExtraBytesWithSkip env skipAlloc (smcStmts call)
                stg = SomeSTMultiStage callD call outs extraB
            modify' $ \st ->
              st
                { csRevStages = stg : csRevStages st,
                  csDeps = Map.insert callD deps (csDeps st)
                }
            pure outDig
      _ -> do
        let d = rawNodeDigest node
        seen <- gets (Set.member d . csVisited)
        if seen
          then pure d
          else do
            modify' (\st -> st {csVisited = Set.insert d (csVisited st)})
            let sh = rawNodeShape node
                isSt = isJust (sixStaticSize sh)
            modify' (\st -> st {csAllStatic = csAllStatic st && isSt})
            deps <- case node of
              NInput {} -> pure []
              NFor _ _ _ body -> visitExpr body
              NReindex _ _ inner -> (: []) <$> visitNode inner
              NScatter _ _ _ _ _ dstIx valE -> do
                d1 <- visitIx dstIx
                d2 <- visitExpr valE
                pure (d1 <> d2)
              NRunAccum _ _ _ (AccumProgram stms) -> concat <$> mapM visitAccStmt stms
              NRunST _ _ (STProgram stms _) -> concat <$> mapM visitSTStmt stms
              NScan _ _ initE xs _ _ stepE -> do
                d1 <- visitExpr initE
                d2 <- visitNode xs
                d3 <- visitExpr stepE
                pure (d1 <> (d2 : d3))
              NAssocScan _ _ _ xs -> (: []) <$> visitNode xs
              NContract _ _ spec ->
                mapM (\(ContractOperand opN _) -> visitNode opN) (csOperands spec)
              NIterate _ _ ctxs _ _ initN _ -> do
                dCtx <- visitHNodes ctxs
                dInit <- visitNode initN
                pure (dCtx <> [dInit])
              NAnnotate _ _ inner -> (: []) <$> visitNode inner
            let mTree = case node of
                  NContract _ _ spec ->
                    let hg = fromContractSpec env spec
                     in Just (planContraction planCfg hg)
                  _ -> Nothing
                nElems = sixEvalSize env sh
                elemB = sizeOf (undefined :: b)
                extraB = case node of
                  NRunST _ _ (STProgram stms resId) ->
                    let stPlan = analyzeSTMTabPlan stms (IM.singleton resId d)
                        skipAlloc = IS.union (stmpReadOnlyIds stPlan) (IM.keysSet (stmpDirectOutIds stPlan))
                     in stStmtsExtraBytesWithSkip env skipAlloc stms
                  NIterate _ _ _ st diag _ stepBody ->
                    iterateExtraBytes planCfg env st diag elemB stepBody
                  _ -> stageExtraBytes env node mTree
                stg = SomeStage d node nElems elemB mTree extraB
            modify' $ \st ->
              st
                { csRevStages = stg : csRevStages st,
                  csDeps = Map.insert d deps (csDeps st)
                }
            pure d

    visitHNodes :: HNodeArgs specs -> State CollectState [Digest]
    visitHNodes HNNil = pure []
    visitHNodes (HNCons n rest) = do
      d <- visitNode n
      ds <- visitHNodes rest
      pure (d : ds)

    visitHExprs :: HExprArgs ts -> State CollectState [Digest]
    visitHExprs HANil = pure []
    visitHExprs (HACons e rest) = do
      d1 <- visitExpr e
      d2 <- visitHExprs rest
      pure (d1 <> d2)

    visitIx :: IxExpr k -> State CollectState [Digest]
    visitIx = \case
      RIxPair a b -> (<>) <$> visitIx a <*> visitIx b
      RIxFst p -> visitIx p
      RIxSnd p -> visitIx p
      RIxInL _ a -> visitIx a
      RIxInR _ b -> visitIx b
      RIxTag _ a -> visitIx a
      RIxUntag a -> visitIx a
      RIxApplyIso _ a -> visitIx a
      RIxApplyPrism _ a -> visitIx a
      RIxFromOrd _ e -> visitExpr e
      _ -> pure []

    visitExpr :: RawExpr b -> State CollectState [Digest]
    visitExpr = \case
      ELit {} -> pure []
      EScalarVar {} -> pure []
      EOrd _ ix -> visitIx ix
      EShapeSize {} -> pure []
      EUnOp _ _ x -> visitExpr x
      EBinOp _ _ x y -> (<>) <$> visitExpr x <*> visitExpr y
      ECmp _ _ x y -> (<>) <$> visitExpr x <*> visitExpr y
      ESelect _ c t f -> do
        d1 <- visitExpr c
        d2 <- visitExpr t
        d3 <- visitExpr f
        pure (d1 <> d2 <> d3)
      EIf _ c t f -> do
        d1 <- visitExpr c
        d2 <- visitExpr t
        d3 <- visitExpr f
        pure (d1 <> d2 <> d3)
      ELet _ _ rhs body -> (<>) <$> visitExpr rhs <*> visitExpr body
      ECast _ x -> visitExpr x
      ERealPart _ x -> visitExpr x
      EImagPart _ x -> visitExpr x
      EMkComplex _ r i -> (<>) <$> visitExpr r <*> visitExpr i
      EIndex _ n ix -> do
        dn <- visitNode n
        di <- visitIx ix
        pure (dn : di)
      EReduce _ _ _ _ body -> visitExpr body
      EScalarPrim _ _ args -> visitHExprs args
      EAnnotate _ _ e -> visitExpr e
      EReadSTRef {} -> pure []
      EReadMTab _ _ _ ix -> visitIx ix
      ERunSTScalar _ (STProgram stms res) -> do
        ds <- concat <$> mapM visitSTStmt stms
        dr <- visitExpr res
        pure (ds <> dr)
      EGuardedAffine _ _ ix _ body -> do
        di <- visitIx ix
        db <- visitExpr body
        pure (di <> db)

    visitAccStmt :: AccumStmt k b -> State CollectState [Digest]
    visitAccStmt = \case
      AccumWrite ix e -> (<>) <$> visitIx ix <*> visitExpr e
      AccumParFor _ _ body -> concat <$> mapM visitAccStmt body
      AccumWhen c body -> (<>) <$> visitExpr c <*> (concat <$> mapM visitAccStmt body)

    visitSlice :: STMTabSlice b -> State CollectState [Digest]
    visitSlice s =
      concat <$> mapM visitExpr [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    visitSTStmt :: STStmt -> State CollectState [Digest]
    visitSTStmt = \case
      STNewRef _ e -> visitExpr e
      STWriteRef _ e -> visitExpr e
      STNewMTab _ _ n -> (: []) <$> visitNode n
      STWriteMTab _ _ ix e -> (<>) <$> visitIx ix <*> visitExpr e
      STFor _ _ body -> concat <$> mapM visitSTStmt body
      STWhile c body -> (<>) <$> visitExpr c <*> (concat <$> mapM visitSTStmt body)
      STWhen c body -> (<>) <$> visitExpr c <*> (concat <$> mapM visitSTStmt body)
      STParFor _ _ body -> concat <$> mapM visitSTStmt body
      STReduce _ _ _ body _ -> visitExpr body
      STContractUpdate _ _ sA sB sC _ -> concat <$> mapM visitSlice [sA, sB, sC]

-- | First-fit interval packing of @(defIdx, lastUseIdx, digest, sizeBytes, nElems, elemB)@
-- into a single contiguous byte buffer.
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
repackPlanWavefront :: PlanConfig -> DimEnv -> ScheduledPlan -> ScheduledPlan
repackPlanWavefront planCfg dEnv plan =
  let updateStage stg = case stg of
        SomeStage dig node@(NIterate _ _ _ st diag _ stepBody) nEl eB mTr _ ->
          let stSize = sixEvalSize dEnv st
              diagSize = sixEvalSize dEnv diag
              bufBytes = align64 (max 1 (stSize + diagSize) * eB)
              stepPlan0 = repackPlanWavefront planCfg dEnv (scheduleNode planCfg dEnv stepBody)
              varIns = Set.fromList [iterStepInputName, iterStateInputName]
              stepScratch = case splitScheduledPlanInvariant varIns stepPlan0 of
                Just (_, _, totSc) -> totSc
                Nothing -> spScratchBytes stepPlan0
              exB' = align64 (2 * bufBytes + 64 + stepScratch)
           in SomeStage dig node nEl eB mTr exB'
        other -> other
      stages' = map updateStage (spStages plan)
      aliases = spAliases plan
      isInStg (SomeStage _ (NInput {}) _ _ _ _) = True
      isInStg _ = False
      inputStages = filter isInStg stages'
      active = filter (not . isInStg) stages'
      stagePtInfo stg = case stg of
        SomeStage _ node nElems _ _ _ | nElems > 1 -> case node of
          NFor _ _ v body ->
            let rDigs = stageReadDigests aliases stg
                locSet = Set.filter (\d -> exprReadsDigestOnlyAtVar aliases d v body) rDigs
             in Just (nElems, locSet)
          NAnnotate _ _ inner ->
            Just (nElems, Set.singleton (resolvePlanAlias aliases (rawNodeDigest inner)))
          NReindex _ (MorphIso iso) inner | isOrdinalIdentityIso iso ->
            Just (nElems, Set.singleton (resolvePlanAlias aliases (rawNodeDigest inner)))
          _ -> Nothing
        _ -> Nothing
      assignWaves [] _ acc = reverse acc
      assignWaves (stg : rest) defInfo acc =
        let rDigs = stageReadDigests aliases stg
            mPt = stagePtInfo stg
            w =
              foldl
                ( \best d -> case Map.lookup d defInfo of
                    Nothing -> best
                    Just (dw, mDefN) ->
                      case (mPt, mDefN) of
                        (Just (curN, locSet), Just defN)
                          | curN == defN && Set.member d locSet -> max best dw
                        _ -> max best (dw + 1)
                )
                0
                (Set.toList rDigs)
            mOutN = fmap fst mPt
            defInfo' = foldl (\m (d, _, _) -> Map.insert d (w, mOutN) m) defInfo (stageOutputs stg)
         in assignWaves rest defInfo' ((w, stg) : acc)
      waved = assignWaves active Map.empty []
      lastUseW =
        foldl
          (\m (w, stg) -> foldl (\m2 d -> Map.insertWith max d w m2) m (Set.toList (stageReadDigests aliases stg)))
          Map.empty
          waved
      collectReqs [] _ acc = reverse acc
      collectReqs ((w, stg) : rest) seen acc =
        let (seen', acc') =
              foldl
                ( \(sn, rq) (d, _, _) ->
                    if Set.member d sn
                      then (sn, rq)
                      else case Map.lookup d (spSlots plan) of
                        Just sl ->
                          let endW = Map.findWithDefault w d lastUseW
                           in (Set.insert d sn, (w, endW, d, bsSizeBytes sl, bsNumElems sl, bsElemBytes sl) : rq)
                        Nothing -> (sn, rq)
                )
                (seen, acc)
                (stageOutputs stg)
         in collectReqs rest seen' acc'
      reqs = collectReqs waved Set.empty []
      (slotMap, interPeak) = packIntervals reqs
      (finalStages, finalSlots, finalInterPeak) =
        if Map.size slotMap == Map.size (spSlots plan)
          then (inputStages <> map snd (sortOn fst waved), slotMap, interPeak)
          else
            ( stages',
              spSlots plan,
              foldl (\acc sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)) 0 (Map.elems (spSlots plan))
            )
      maxExtra = foldl max 0 (map stageExtraScratch stages')
      totalScratch = align64 (finalInterPeak + maxExtra)
   in plan
        { spStages = finalStages,
          spSlots = finalSlots,
          spScratchBytes = totalScratch
        }

-- | Compute the exact peak scratchpad size in bytes required to execute a
-- statically-sized (or 'DimEnv'-bound) 'RawNode' DAG without any heap allocation.
planScratchBytes :: (TensorScalar a) => PlanConfig -> DimEnv -> RawNode i a -> Int
planScratchBytes cfg env = spScratchBytes . scheduleNode cfg env

-- | Partition a 'ScheduledPlan' into @(prePlan, loopPlan, totalScratchBytes)@
-- for outer loop-invariant code motion (e.g. 'Janus.Tensor.Pack.iterateStepPtrs').
--
-- Stages that depend solely on constants and loop-invariant inputs (never on
-- any input in @variantInputs@), are pure, and do not write the root output are
-- hoisted into @prePlan@ and run once before the loop. Any invariant buffer
-- read by @loopPlan@ is pinned at the front of the shared scratchpad
-- @[0 .. pinnedBytes)@ while all per-iteration slots start at @>= pinnedBytes@
-- so per-iteration execution can never clobber hoisted values.
splitScheduledPlanInvariant ::
  Set.Set Text.Text ->
  ScheduledPlan ->
  Maybe (ScheduledPlan, ScheduledPlan, Int)
splitScheduledPlanInvariant variantInputs plan =
  let rootD = spRootDigest plan
      aliases = spAliases plan
      stepPart (preAcc, loopAcc, accPreDigs) stg =
        let (inNames, depDigs) = stageDirectDeps aliases stg
            outs = Set.fromList [d | (d, _, _) <- stageOutputs stg]
            isEff = case stg of
              SomeKernelStage {sksCall = call} -> kpPurity (kcSpec call) == PrimEffectful
              _ -> False
            canHoist =
              Set.disjoint inNames variantInputs
                && Set.isSubsetOf depDigs accPreDigs
                && not isEff
                && not (Set.member rootD outs)
         in if canHoist
              then (stg : preAcc, loopAcc, Set.union outs accPreDigs)
              else (preAcc, stg : loopAcc, accPreDigs)
      (revPre, revLoop, preDigs) = foldl stepPart ([], [], Set.empty) (spStages plan)
      preStages = reverse revPre
      loopStages = reverse revLoop
   in if null preStages || null loopStages
        then Nothing
        else
          let loopDepDigs = Set.unions [snd (stageDirectDeps aliases s) | s <- loopStages]
              pinnedDigs = Set.intersection preDigs loopDepDigs
              -- Pack pinned invariant outputs contiguously at [0 .. pinnedBytes)
              (pinnedSlots, pinnedBytes) =
                foldl
                  ( \(acc, off) d ->
                      case Map.lookup d (spSlots plan) of
                        Nothing -> (acc, off)
                        Just sl ->
                          let off' = align64 off
                              sl' = sl {bsOffsetBytes = off'}
                           in (Map.insert d sl' acc, align64 (off' + bsSizeBytes sl))
                  )
                  (Map.empty, 0)
                  (Set.toAscList pinnedDigs)
              shiftSlot sl = sl {bsOffsetBytes = bsOffsetBytes sl + pinnedBytes}
              preOnlySlots =
                Map.map shiftSlot $
                  Map.filterWithKey (\d _ -> Set.member d preDigs && not (Set.member d pinnedDigs)) (spSlots plan)
              loopOwnSlots =
                Map.map shiftSlot $
                  Map.filterWithKey (\d _ -> not (Set.member d preDigs)) (spSlots plan)
              preSlots = Map.union pinnedSlots preOnlySlots
              loopSlots = Map.union pinnedSlots loopOwnSlots
              slotPeak mp = foldl (\acc sl -> max acc (bsOffsetBytes sl + bsSizeBytes sl)) 0 (Map.elems mp)
              preScratch = align64 (slotPeak preSlots) + foldl max 0 (map stageExtraScratch preStages)
              loopScratch = align64 (slotPeak loopSlots) + foldl max 0 (map stageExtraScratch loopStages)
              totalScratch = max preScratch loopScratch
              prePlan =
                plan
                  { spRootDigest = Digest BS.empty,
                    spStages = preStages,
                    spSlots = preSlots,
                    spScratchBytes = totalScratch
                  }
              loopPlan =
                plan
                  { spStages = loopStages,
                    spSlots = loopSlots,
                    spScratchBytes = totalScratch
                  }
           in Just (prePlan, loopPlan, totalScratch)

-- | True iff EVERY reference to canonical digest @targetDig@ inside @expr@ is
-- a direct same-index read @EIndex _ srcNode (RIxVar ixVar _)@ outside any
-- 'EReduce' / 'ERunSTScalar'.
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
stageReadDigests :: Map.Map Digest Digest -> SomeStage -> Set.Set Digest
stageReadDigests aliases = snd . stageDirectDeps aliases

stageDirectDeps :: Map.Map Digest Digest -> SomeStage -> (Set.Set Text.Text, Set.Set Digest)
stageDirectDeps aliases = \case
  SomeStage {stNode = node} -> nodeBodyDeps node
  SomeKernelStage {sksCall = call} -> hNodeDeps (kcArgs call)
  SomeSTMultiStage {sstsCall = call} -> foldMap stDeps (smcStmts call)
  where
    nodeRefDeps :: RawNode j b -> (Set.Set Text.Text, Set.Set Digest)
    nodeRefDeps = \case
      NInput _ nm _ -> (Set.singleton nm, Set.empty)
      NAnnotate d _ inner
        | Map.member d aliases -> nodeRefDeps inner
      NReindex d (MorphIso iso) inner
        | isOrdinalIdentityIso iso && Map.member d aliases -> nodeRefDeps inner
      other -> (Set.empty, Set.singleton (resolvePlanAlias aliases (rawNodeDigest other)))

    nodeBodyDeps :: RawNode j b -> (Set.Set Text.Text, Set.Set Digest)
    nodeBodyDeps = \case
      NInput _ nm _ -> (Set.singleton nm, Set.empty)
      NFor _ _ _ body -> exprDeps body
      NReindex _ _ inner -> nodeRefDeps inner
      NScatter _ _ _ _ _ ix valE -> ixDeps ix <> exprDeps valE
      NRunAccum _ _ _ (AccumProgram stms) -> foldMap accDeps stms
      NRunST _ _ (STProgram stms _) -> foldMap stDeps stms
      NRunSTOut _ call _ -> foldMap stDeps (smcStmts call)
      NScan _ _ initE xs _ _ stepE -> exprDeps initE <> nodeRefDeps xs <> exprDeps stepE
      NAssocScan _ _ _ xs -> nodeRefDeps xs
      NContract _ _ spec -> foldMap (\(ContractOperand opN _) -> nodeRefDeps opN) (csOperands spec)
      NKernelPrim _ call _ -> hNodeDeps (kcArgs call)
      NIterate _ _ ctxs _ _ initN stepBody ->
        let boundIns =
              Set.fromList
                ( iterStepInputName
                    : iterStateInputName
                    : [iterCtxInputName k | k <- [0 .. hNodeArgsLen ctxs - 1]]
                )
            freeStepIns = Set.difference (collectNodeInputNames stepBody) boundIns
         in (freeStepIns, Set.empty) <> hNodeDeps ctxs <> nodeRefDeps initN
      NAnnotate _ _ inner -> nodeRefDeps inner

    hNodeDeps :: HNodeArgs specs -> (Set.Set Text.Text, Set.Set Digest)
    hNodeDeps HNNil = mempty
    hNodeDeps (HNCons n rest) = nodeRefDeps n <> hNodeDeps rest

    hExprDeps :: HExprArgs ts -> (Set.Set Text.Text, Set.Set Digest)
    hExprDeps HANil = mempty
    hExprDeps (HACons e rest) = exprDeps e <> hExprDeps rest

    ixDeps :: IxExpr k -> (Set.Set Text.Text, Set.Set Digest)
    ixDeps = \case
      RIxPair a b -> ixDeps a <> ixDeps b
      RIxFst p -> ixDeps p
      RIxSnd p -> ixDeps p
      RIxInL _ a -> ixDeps a
      RIxInR _ b -> ixDeps b
      RIxTag _ a -> ixDeps a
      RIxUntag a -> ixDeps a
      RIxApplyIso _ a -> ixDeps a
      RIxApplyPrism _ a -> ixDeps a
      RIxFromOrd _ e -> exprDeps e
      _ -> mempty

    exprDeps :: RawExpr b -> (Set.Set Text.Text, Set.Set Digest)
    exprDeps = \case
      ELit {} -> mempty
      EScalarVar {} -> mempty
      EOrd _ ix -> ixDeps ix
      EShapeSize {} -> mempty
      EUnOp _ _ x -> exprDeps x
      EBinOp _ _ x y -> exprDeps x <> exprDeps y
      ECmp _ _ x y -> exprDeps x <> exprDeps y
      ESelect _ c t f -> exprDeps c <> exprDeps t <> exprDeps f
      EIf _ c t f -> exprDeps c <> exprDeps t <> exprDeps f
      ELet _ _ rhs body -> exprDeps rhs <> exprDeps body
      ECast _ x -> exprDeps x
      ERealPart _ x -> exprDeps x
      EImagPart _ x -> exprDeps x
      EMkComplex _ r i -> exprDeps r <> exprDeps i
      EIndex _ n ix -> nodeRefDeps n <> ixDeps ix
      EReduce _ _ _ _ body -> exprDeps body
      EScalarPrim _ _ args -> hExprDeps args
      EAnnotate _ _ e -> exprDeps e
      EReadSTRef {} -> mempty
      EReadMTab _ _ _ ix -> ixDeps ix
      ERunSTScalar _ (STProgram stms res) -> foldMap stDeps stms <> exprDeps res
      EGuardedAffine _ _ ix _ body -> ixDeps ix <> exprDeps body

    accDeps :: AccumStmt k b -> (Set.Set Text.Text, Set.Set Digest)
    accDeps = \case
      AccumWrite ix e -> ixDeps ix <> exprDeps e
      AccumParFor _ _ body -> foldMap accDeps body
      AccumWhen c body -> exprDeps c <> foldMap accDeps body

    sliceDeps :: STMTabSlice b -> (Set.Set Text.Text, Set.Set Digest)
    sliceDeps s =
      exprDeps (smsRowOff s)
        <> exprDeps (smsColOff s)
        <> exprDeps (smsRows s)
        <> exprDeps (smsCols s)
        <> exprDeps (smsRowStride s)

    stDeps :: STStmt -> (Set.Set Text.Text, Set.Set Digest)
    stDeps = \case
      STNewRef _ e -> exprDeps e
      STWriteRef _ e -> exprDeps e
      STNewMTab _ _ n -> nodeRefDeps n
      STWriteMTab _ _ ix e -> ixDeps ix <> exprDeps e
      STFor _ _ body -> foldMap stDeps body
      STWhile c body -> exprDeps c <> foldMap stDeps body
      STWhen c body -> exprDeps c <> foldMap stDeps body
      STParFor _ _ body -> foldMap stDeps body
      STReduce _ _ _ body _ -> exprDeps body
      STContractUpdate _ _ sA sB sC _ -> sliceDeps sA <> sliceDeps sB <> sliceDeps sC

-- | Collect all external 'NInput' names reachable anywhere inside a 'RawNode'
-- DAG (memoized by 'Digest' in @O(|V| + |E|)@ time, excluding loop-bound
-- @__iter_*@ names inside nested 'NIterate' step bodies).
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
      STFor _ _ body -> mapM_ goST body
      STWhile c body -> goExpr c >> mapM_ goST body
      STWhen c body -> goExpr c >> mapM_ goST body
      STParFor _ _ body -> mapM_ goST body
      STReduce _ _ _ body _ -> goExpr body
      STContractUpdate _ _ sA sB sC _ -> goSlice sA >> goSlice sB >> goSlice sC
