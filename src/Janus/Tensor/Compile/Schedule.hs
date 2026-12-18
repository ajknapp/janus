{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- | Topological DAG scheduling, liveness-interval buffer coloring, polymorphic
-- schedule graph construction, and zero-allocation static scratchpad planning
-- for @Janus.Tensor@.
--
-- For statically-sized graphs, 'packIntervalsGeneric' computes the exact peak
-- byte requirement of all intermediate buffers (with 64-byte SIMD alignment and
-- aggressive slot reuse across non-overlapping lifetimes). Under 'ScratchAuto'
-- (the default, 64 KiB budget) or 'ScratchCallerBuf', compiled C programs emit
-- **zero** @malloc@/@calloc@/@aligned_alloc@/@free@ calls!
module Janus.Tensor.Compile.Schedule
  ( -- * Memory & Scratchpad Allocation Policy
    ScratchPolicy (..),
    defaultScratchPolicy,

    -- * Polymorphic Schedule Graph & Greedy Min-Peak Scheduler
    SchedGraph (..),
    buildSchedGraph,
    greedyMinPeakOrder,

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
    packIntervalsGeneric,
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

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Functor.Identity (runIdentity)
import qualified Data.Text as Text
import Foreign.Storable (Storable (sizeOf))
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.DagWalk
  ( DagFoldAlg (..),
    DagRec,
    ExprSummary (..),
    analyzeExprSummary,
    analyzeIxSummary,
    recExpr,
    recIx,
    recNode,
    runMemoDagExpr,
    runMemoDagNode,
  )
import Janus.Tensor.Compile.Verified
  ( DigestAliases,
    resolveDigestKey,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    HyperEdge (..),
    Hypergraph (..),
    fromContractSpec,
  )
import Janus.Tensor.Contract.Plan (PlanConfig, defaultPlanConfig)
import Janus.Tensor.Custom (HShapes (..), KernelPrimSpec (..))
import Janus.Tensor.Foil (Name, S (..), VarRole (..), binderId, nameId)
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest (..),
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
-- 2. Polymorphic Schedule Graph & Greedy Min-Peak Ordering
--------------------------------------------------------------------------------

-- | Polymorphic DAG representation shared by both cluster-level and
-- macro-component-level peak-memory schedulers in "Janus.Tensor.Compile.ILP.Schedule".
data SchedGraph a = SchedGraph
  { sgNodes :: !(IM.IntMap a),
    sgEdges :: ![(Int, Int)],
    sgPreds :: !(IM.IntMap IS.IntSet),
    sgSuccs :: !(IM.IntMap IS.IntSet),
    sgOutBytes :: !(IM.IntMap Int),
    sgExtraBytes :: !(IM.IntMap Int)
  }
  deriving (Eq, Show)

-- | Construct a 'SchedGraph' from indexed nodes, edge list @(u, v)@, and
-- per-node output/extra scratch sizes.
buildSchedGraph ::
  [(Int, a, Int, Int)] -> -- ^ @(nodeId, payload, outBytes, extraBytes)@
  [(Int, Int)] -> -- ^ Directed dependency edges @(producer, consumer)@
  SchedGraph a
buildSchedGraph items edges0 =
  let nodes = IM.fromList [(i, a) | (i, a, _, _) <- items]
      outB = IM.fromList [(i, ob) | (i, _, ob, _) <- items]
      extB = IM.fromList [(i, eb) | (i, _, _, eb) <- items]
      validEdges = [(u, v) | (u, v) <- edges0, u /= v, IM.member u nodes, IM.member v nodes]
      preds =
        foldl'
          (\m (u, v) -> IM.insertWith IS.union v (IS.singleton u) m)
          (IM.map (const IS.empty) nodes)
          validEdges
      succs =
        foldl'
          (\m (u, v) -> IM.insertWith IS.union u (IS.singleton v) m)
          (IM.map (const IS.empty) nodes)
          validEdges
   in SchedGraph nodes validEdges preds succs outB extB

-- | Deterministic Sethi-Ullman \/ greedy minimum-live-memory topological
-- scheduler over any 'SchedGraph'. At each step, chooses the ready node that
-- minimizes net live-memory growth (preferring nodes that free the most dead
-- predecessors and have minimal extra scratch).
greedyMinPeakOrder :: SchedGraph a -> [Int]
greedyMinPeakOrder g =
  let allIds = IM.keys (sgNodes g)
      initRemPred = IM.map IS.size (sgPreds g)
      initRemCons = IM.map IS.size (sgSuccs g)
      initReady = IS.fromList [i | i <- allIds, IM.findWithDefault 0 i initRemPred == 0]
      go ready remPred remCons acc
        | IS.null ready = reverse acc
        | otherwise =
            let score i =
                  let freed =
                        sum
                          [ IM.findWithDefault 0 p (sgOutBytes g)
                            | p <- IS.toList (IM.findWithDefault IS.empty i (sgPreds g)),
                              IM.findWithDefault 0 p remCons == 1
                          ]
                      born = IM.findWithDefault 0 i (sgOutBytes g)
                      ext = IM.findWithDefault 0 i (sgExtraBytes g)
                   in (born + ext - freed, ext, i)
                best = snd $ minimum [(score i, i) | i <- IS.toList ready]
                ready1 = IS.delete best ready
                remCons' =
                  foldl'
                    (\m p -> IM.adjust (\c -> max 0 (c - 1)) p m)
                    remCons
                    (IS.toList (IM.findWithDefault IS.empty best (sgPreds g)))
                (ready2, remPred') =
                  foldl'
                    ( \(r, rp) s ->
                        let c' = max 0 (IM.findWithDefault 1 s rp - 1)
                            rp' = IM.insert s c' rp
                            r' = if c' == 0 then IS.insert s r else r
                         in (r', rp')
                    )
                    (ready1, remPred)
                    (IS.toList (IM.findWithDefault IS.empty best (sgSuccs g)))
             in go ready2 remPred' remCons' (best : acc)
   in go initReady initRemPred initRemCons []

--------------------------------------------------------------------------------
-- 3. Scheduled Stages & Unified Interval-Colored Buffer Slots
--------------------------------------------------------------------------------

stMultiOutEntries :: DimEnv -> STMultiCall n outs -> [(Digest, Int, Int)]
stMultiOutEntries env (STMultiCall callD _ outs) = go 0 outs
  where
    go :: forall l os. Int -> STOutSpecs l os -> [(Digest, Int, Int)]
    go _ STONil = []
    go !k h@(STOCons {}) = goCons k h
    goCons :: forall l sh b rs. (TensorScalar b) => Int -> STOutSpecs l ('(sh, b) ': rs) -> [(Digest, Int, Int)]
    goCons !k (STOCons sh _ rest) =
      (stMultiOutDigest callD k, sixEvalSize env sh, sizeOf (undefined :: b)) : go (k + 1) rest

-- | Compute @(outDigest, numElems, elemBytes)@ for every output of a
-- multi-output 'KernelCall'.
kernelOutEntries :: DimEnv -> KernelCall n inSpecs outSpecs -> [(Digest, Int, Int)]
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
slotsPeakBytes = foldl' (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0

-- | Path-compressed lookup via 'DigestAliases'.
resolvePlanAlias :: DigestAliases -> Digest -> Digest
resolvePlanAlias = resolveDigestKey
{-# INLINE resolvePlanAlias #-}

align64 :: Int -> Int
align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64

-- | Single authoritative first-fit 64-byte-aligned linear-scan interval packer
-- shared by contraction trees, wavefront schedules, and global scratchpad
-- allocation. Input tuples are @(defTime, endTime, key, sizeBytes)@.
packIntervalsGeneric ::
  (Ord k) =>
  [(Int, Int, k, Int)] ->
  (Map.Map k Int, Int)
packIntervalsGeneric reqs =
  let sorted = sortOn (\(defT, _, k, _) -> (defT, k)) reqs
      go [] _ acc peak = (acc, peak)
      go ((defT, endT, k, sz) : rest) active acc peak =
        let live = filter (\(_, _, e) -> e >= defT) active
            off = findFreeOffset 0 sz (sortOn (\(o, _, _) -> o) live)
            newPeak = max peak (off + sz)
         in go rest ((off, off + sz, endT) : live) (Map.insert k off acc) newPeak
      findFreeOffset cand _ [] = align64 cand
      findFreeOffset cand sz ((o, oEnd, _) : more)
        | align64 cand + sz <= o = align64 cand
        | otherwise = findFreeOffset (max cand oEnd) sz more
   in go sorted [] Map.empty 0

packIntervals ::
  [(Int, Int, Digest, Int, Int, Int)] ->
  (Map.Map Digest BufferSlot, Int)
packIntervals reqs =
  let (offMap, peak) = packIntervalsGeneric [(d, e, dig, sz) | (d, e, dig, sz, _, _) <- reqs]
      slotMap =
        Map.fromList
          [ (dig, BufferSlot dig (Map.findWithDefault 0 dig offMap) sz nE eB)
            | (_, _, dig, sz, nE, eB) <- reqs
          ]
   in (slotMap, peak)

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
-- 'packIntervalsGeneric'.
planContractScratch :: Hypergraph -> ContractionTree -> ContractScratchPlan
planContractScratch hg rootTree =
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
         in if needsBuf
              then (st0 + 1, Just (st0, sz), [])
              else (st0 + 1, Nothing, [])
      go isRoot st0 (CBinary m l r) =
        let (st1, mL, ivsL) = go False st0 l
            (st2, mR, ivsR) = go False st1 r
            parentStep = st2
            childIvs =
              [(defS, parentStep, defS, sz) | Just (defS, sz) <- [mL, mR]]
            allIvs = ivsL <> ivsR <> childIvs
            outSz = spanBytes (bsOutLabels m)
         in if isRoot
              then (parentStep + 1, Nothing, allIvs)
              else (parentStep + 1, Just (parentStep, outSz), allIvs)
      (_, _, rawIvs) = go True 0 rootTree
      (offMap, peakB) = packIntervalsGeneric rawIvs
   in ContractScratchPlan (IM.fromList (Map.toList offMap)) peakB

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
      (offMap, peakB) = packIntervalsGeneric rawIvs
      waveMap =
        foldl'
          (\mp st -> IM.insertWith (\new old -> old <> new) (cwsWave st) [st] mp)
          IM.empty
          allSteps
   in (ContractScratchPlan (IM.fromList (Map.toList offMap)) peakB, map snd (IM.toAscList waveMap))

planContractWavefront :: Bool -> Hypergraph -> ContractionTree -> (ContractScratchPlan, [[ContractWaveStep]])
planContractWavefront allowElwiseAfterContract =
  planContractWavefrontWith (\_ _ -> allowElwiseAfterContract)

-- | Maximum element count across all materialized leaves, intermediates, and
-- root output of a 'ContractionTree'.
contractTreeMaxElems :: Hypergraph -> ContractSpec n i a -> ContractionTree -> Int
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
-- 'ContractionTree' with dead-buffer reclamation.
contractInternalScratchBytes :: Hypergraph -> ContractionTree -> Int
contractInternalScratchBytes hg tr =
  max
    (cspPeakBytes (planContractScratch hg tr))
    (max (cspPeakBytes (fst (planContractWavefront True hg tr))) (cspPeakBytes (fst (planContractWavefront False hg tr))))

-- | Destination-Passing Style (DPS) & copy-elimination plan for top-level
-- 'STNewMTab' allocations in a 'TensorST' block.
data STMTabPlan = STMTabPlan
  { stmpReadOnlyIds :: !IS.IntSet,
    stmpSkipInitIds :: !IS.IntSet,
    stmpDirectOutIds :: !(IM.IntMap Digest)
  }
  deriving (Eq, Show)

emptySTMTabPlan :: STMTabPlan
emptySTMTabPlan = STMTabPlan IS.empty IS.empty IM.empty

-- | Map each unique frozen 'MTab' ID in an 'STMultiCall' to its output digest.
stMultiDirectOutMap :: forall n outs. Digest -> STOutSpecs n outs -> IM.IntMap Digest
stMultiDirectOutMap callD outs0 =
  let pairs = go 0 outs0
      counts = foldl' (\m (rid, _) -> IM.insertWith (+) rid (1 :: Int) m) IM.empty pairs
   in IM.fromList [(rid, dig) | (rid, dig) <- pairs, IM.lookup rid counts == Just 1]
  where
    go :: forall os. Int -> STOutSpecs n os -> [(Int, Digest)]
    go _ STONil = []
    go !k (STOCons _ rid rest) = (nameId rid, stMultiOutDigest callD k) : go (k + 1) rest

-- | Analyze top-level 'STNewMTab' statements in @stms@ for zero-copy read-only
-- aliasing, overwrite-before-read init elision, and direct-output DPS aliasing.
analyzeSTMTabPlan :: forall n. [STStmt n] -> IM.IntMap Digest -> STMTabPlan
analyzeSTMTabPlan stms directOutCand =
  let topAllocs = [nameId tid | STNewMTab tid _ _ <- stms]
      allocCounts = foldl' (\m tid -> IM.insertWith (+) tid (1 :: Int) m) IM.empty topAllocs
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
    collectWritten :: forall m. [STStmt m] -> IS.IntSet
    collectWritten = foldl' (\acc s -> IS.union acc (stmtWritten s)) IS.empty

    stmtWritten :: forall m. STStmt m -> IS.IntSet
    stmtWritten = \case
      STWriteMTab tid _ _ _ -> IS.singleton (nameId tid)
      STAtomicAddMTab tid _ _ _ -> IS.singleton (nameId tid)
      STContractUpdate _ _ _ _ sliceC _ -> IS.singleton (nameId (smsTabId sliceC))
      STFor _ _ body -> collectWritten body
      STParFor _ _ body -> collectWritten body
      STWhile _ body -> collectWritten body
      STWhen _ body -> collectWritten body
      _ -> IS.empty

    exprReadsTid :: forall m b. Int -> RawExpr m b -> Bool
    exprReadsTid tid e = IS.member tid (esReadMTabs (analyzeExprSummary Map.empty e))

    ixReadsTid :: forall m k. Int -> RawIx m k -> Bool
    ixReadsTid tid ix = IS.member tid (esReadMTabs (analyzeIxSummary Map.empty ix))

    sliceReadsTid :: forall m c. Int -> STMTabSlice m c -> Bool
    sliceReadsTid tid sl =
      nameId (smsTabId sl) == tid
        || exprReadsTid tid (smsRowOff sl)
        || exprReadsTid tid (smsColOff sl)
        || exprReadsTid tid (smsRows sl)
        || exprReadsTid tid (smsCols sl)
        || exprReadsTid tid (smsRowStride sl)

    stmtReadsTid :: forall m. Int -> STStmt m -> Bool
    stmtReadsTid tid = \case
      STNewRef _ e -> exprReadsTid tid e
      STWriteRef _ e -> exprReadsTid tid e
      STNewMTab _ _ _ -> False
      STWriteMTab _ _ ix e -> ixReadsTid tid ix || exprReadsTid tid e
      STAtomicAddMTab t _ ix e -> nameId t == tid || ixReadsTid tid ix || exprReadsTid tid e
      STFor _ _ body -> stmtsReadTid tid body
      STParFor _ _ body -> stmtsReadTid tid body
      STWhile c body -> exprReadsTid tid c || stmtsReadTid tid body
      STWhen c body -> exprReadsTid tid c || stmtsReadTid tid body
      STReduce _ _ _ e _ -> exprReadsTid tid e
      STContractUpdate _ _ sA sB sC _ ->
        sliceReadsTid tid sA || sliceReadsTid tid sB || sliceReadsTid tid sC

    stmtsReadTid :: forall m. Int -> [STStmt m] -> Bool
    stmtsReadTid tid = any (stmtReadsTid tid)

    isFullVarIx :: Int -> RawIx m k -> Bool
    isFullVarIx v = \case
      RIxVar v' _ -> nameId v' == v
      RIxPair (RIxFst (RIxVar v1 _)) (RIxSnd (RIxVar v2 _)) -> nameId v1 == v && nameId v2 == v
      _ -> False

    isFullPairIx :: Int -> Int -> RawIx m k -> Bool
    isFullPairIx v1 v2 = \case
      RIxPair (RIxVar a _) (RIxVar b _) -> nameId a == v1 && nameId b == v2
      _ -> False

    bodyOverwritesFull1D :: forall m. Int -> Int -> [STStmt m] -> Bool
    bodyOverwritesFull1D _ _ [] = False
    bodyOverwritesFull1D tid v (s : rest) = case s of
      STWriteMTab t _ ix valE
        | nameId t == tid ->
            not (exprReadsTid tid valE)
              && not (ixReadsTid tid ix)
              && isFullVarIx v ix
      _
        | stmtReadsTid tid s || IS.member tid (stmtWritten s) -> False
        | otherwise -> bodyOverwritesFull1D tid v rest

    bodyOverwritesFull2D :: forall m. Int -> Int -> Int -> [STStmt m] -> Bool
    bodyOverwritesFull2D _ _ _ [] = False
    bodyOverwritesFull2D tid v1 v2 (s : rest) = case s of
      STWriteMTab t _ ix valE
        | nameId t == tid ->
            not (exprReadsTid tid valE)
              && not (ixReadsTid tid ix)
              && isFullPairIx v1 v2 ix
      _
        | stmtReadsTid tid s || IS.member tid (stmtWritten s) -> False
        | otherwise -> bodyOverwritesFull2D tid v1 v2 rest

    bodyOverwritesAllChannels :: forall m. Int -> Int -> Int -> [STStmt m] -> Bool
    bodyOverwritesAllChannels tid v k = go IS.empty
      where
        go seen [] = IS.size seen == k
        go seen (s : rest) = case s of
          STWriteMTab t _ ix valE
            | nameId t == tid ->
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

    overwrittenBeforeRead :: forall m sh. Int -> SIx sh -> [STStmt m] -> Bool
    overwrittenBeforeRead _ _ [] = False
    overwrittenBeforeRead tid sh (s : rest) = case s of
      STParFor sh' v body
        | isJust (eqSIx sh sh') -> bodyOverwritesFull1D tid (binderId v) body
        | SIxProd a b <- sh,
          isJust (eqSIx a sh'),
          Just k <- sixStaticSize b,
          k >= 1 && k <= 16 ->
            bodyOverwritesAllChannels tid (binderId v) k body
      STFor sh' v body
        | isJust (eqSIx sh sh') -> bodyOverwritesFull1D tid (binderId v) body
        | SIxProd a b <- sh,
          isJust (eqSIx a sh'),
          Just k <- sixStaticSize b,
          k >= 1 && k <= 16 ->
            bodyOverwritesAllChannels tid (binderId v) k body
      STParFor s1 v1 [STFor s2 v2 body]
        | SIxProd a b <- sh, isJust (eqSIx a s1), isJust (eqSIx b s2) ->
            bodyOverwritesFull2D tid (binderId v1) (binderId v2) body
      STFor s1 v1 [STFor s2 v2 body]
        | SIxProd a b <- sh, isJust (eqSIx a s1), isJust (eqSIx b s2) ->
            bodyOverwritesFull2D tid (binderId v1) (binderId v2) body
      STParFor s1 v1 [STParFor s2 v2 body]
        | SIxProd a b <- sh, isJust (eqSIx a s1), isJust (eqSIx b s2) ->
            bodyOverwritesFull2D tid (binderId v1) (binderId v2) body
      _
        | stmtReadsTid tid s || IS.member tid (stmtWritten s) -> False
        | otherwise -> overwrittenBeforeRead tid sh rest

    collectSkipInit :: IS.IntSet -> [STStmt n] -> IS.IntSet
    collectSkipInit _ [] = IS.empty
    collectSkipInit validIds (s : rest) =
      let tailSet = collectSkipInit validIds rest
       in case s of
            STNewMTab tid sh _
              | let t = nameId tid,
                IS.member t validIds,
                overwrittenBeforeRead t sh rest ->
                  IS.insert t tailSet
            _ -> tailSet

-- | Recursively compute exact 64-byte-aligned scratchpad bytes required by all
-- 'STNewMTab' allocations inside a list of 'STStmt's.
stStmtsExtraBytes :: DimEnv -> [STStmt n] -> Int
stStmtsExtraBytes env = stStmtsExtraBytesWithSkip env IS.empty

-- | Like 'stStmtsExtraBytes', skipping top-level 'STNewMTab' allocations whose
-- IDs are in @skipTopIds@.
stStmtsExtraBytesWithSkip :: DimEnv -> IS.IntSet -> [STStmt n] -> Int
stStmtsExtraBytesWithSkip env skipTopIds = sum . map goTop
  where
    goTop :: STStmt m -> Int
    goTop = \case
      STNewMTab tid s (_ :: RawNode m j b)
        | IS.member (nameId tid) skipTopIds -> 0
        | otherwise -> align64 (sixEvalSize env s * sizeOf (undefined :: b))
      STFor _ _ body -> stStmtsExtraBytes env body
      STWhile _ body -> stStmtsExtraBytes env body
      STWhen _ body -> stStmtsExtraBytes env body
      STParFor _ _ body -> stStmtsExtraBytes env body
      _ -> 0

-- | Compute exact 64-byte-aligned scratchpad bytes required for multi-block
-- associative scan.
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
-- associative scan.
assocScanCPUScratchBytes :: Bool -> Int -> Int -> Int
assocScanCPUScratchBytes preHasManifest accElemBytes nElems
  | nElems < 2 = 0
  | not preHasManifest = align64 (33 * accElemBytes)
  | otherwise = align64 (nElems * accElemBytes) + align64 (65 * accElemBytes)

-- | Base extra scratchpad bytes needed for an 'NIterate' stage's ping-pong
-- buffers and @tBox@.
iterateExtraBytes ::
  (TensorScalar a) =>
  PlanConfig ->
  DimEnv ->
  SIx st ->
  SIx diag ->
  Int ->
  RawNode VoidS (IxSum st diag) a ->
  Int
iterateExtraBytes _ env st diag elemB _ =
  let stSize = sixEvalSize env st
      diagSize = sixEvalSize env diag
      bufBytes = align64 (max 1 (stSize + diagSize) * elemB)
   in 2 * bufBytes + 64

-- | Compute extra internal scratchpad bytes needed inside a stage.
stageExtraBytes :: forall n i a. (TensorScalar a) => DimEnv -> RawNode n i a -> Maybe ContractionTree -> Int
stageExtraBytes env node mTree = case node of
  NContract _ _ spec ->
    case mTree of
      Just tr -> contractInternalScratchBytes (fromContractSpec env spec) tr
      Nothing -> 0
  NRunST _ _ (STProgram stms _) ->
    stStmtsExtraBytes env stms
  NRunSTOut _ (STMultiCall _ stms _) _ ->
    stStmtsExtraBytes env stms
  NAssocScan _ ms s _ ->
    assocScanScratchBytes (monoidSpecAccBytes ms) (sixEvalSize env s)
  NKernelPrim _ call _ ->
    align64 (kpExtraScratchBytes (kcSpec call) env)
  NIterate _ _ _ st diag _ stepBody ->
    iterateExtraBytes defaultPlanConfig env st diag (sizeOf (undefined :: a)) stepBody
  _ -> 0

--------------------------------------------------------------------------------
-- 4. Memoized DAG Queries (`exprReadsDigestOnlyAtVar`, `collectNodeInputNames`)
--------------------------------------------------------------------------------

-- | Memoized check that every read of @targetDig@ (modulo @aliases@) inside
-- @expr@ occurs solely as @EIndex target (RIxVar ixVar _)@ outside nested
-- reductions or ST blocks.
exprReadsDigestOnlyAtVar ::
  DigestAliases ->
  Digest ->
  Name IxR n ->
  RawExpr n a ->
  Bool
exprReadsDigestOnlyAtVar aliases targetDig ixVar =
  runIdentity . runMemoDagExpr id alg True
  where
    targetCanon = resolveDigestKey aliases targetDig
    targetVarId = nameId ixVar
    alg :: forall s m. (Monad m) => DagFoldAlg s Bool Bool m
    alg =
      DagFoldAlg
        { dfNode = \_ _ _ -> pure True,
          dfIx = \rec _ ix -> case ix of
            RIxPair a b -> (&&) <$> recIx rec False a <*> recIx rec False b
            RIxFst p -> recIx rec False p
            RIxSnd p -> recIx rec False p
            RIxInL _ a -> recIx rec False a
            RIxInR _ b -> recIx rec False b
            RIxTag _ a -> recIx rec False a
            RIxUntag a -> recIx rec False a
            RIxApplyIso _ a -> recIx rec False a
            RIxApplyPrism _ a -> recIx rec False a
            RIxFromOrd _ e -> recExpr rec False e
            _ -> pure True,
          dfExpr = \rec allowDirect e -> case e of
            EIndex _ n ix
              | resolveDigestKey aliases (rawNodeDigest n) == targetCanon ->
                  if not allowDirect
                    then pure False
                    else case ix of
                      RIxVar v _ -> pure (nameId v == targetVarId)
                      _ -> pure False
              | otherwise -> recIx rec False ix
            EOrd _ ix -> recIx rec False ix
            EUnOp _ _ x -> recExpr rec allowDirect x
            EBinOp _ _ x y -> (&&) <$> recExpr rec allowDirect x <*> recExpr rec allowDirect y
            ECmp _ _ x y -> (&&) <$> recExpr rec allowDirect x <*> recExpr rec allowDirect y
            ESelect _ c t f -> do
              okC <- recExpr rec allowDirect c
              okT <- recExpr rec allowDirect t
              okF <- recExpr rec allowDirect f
              pure (okC && okT && okF)
            EIf _ c t f -> do
              okC <- recExpr rec allowDirect c
              okT <- recExpr rec allowDirect t
              okF <- recExpr rec allowDirect f
              pure (okC && okT && okF)
            ELet _ _ r b -> (&&) <$> recExpr rec allowDirect r <*> recExpr rec allowDirect b
            ECast _ x -> recExpr rec allowDirect x
            ERealPart _ x -> recExpr rec allowDirect x
            EImagPart _ x -> recExpr rec allowDirect x
            EMkComplex _ r i -> (&&) <$> recExpr rec allowDirect r <*> recExpr rec allowDirect i
            EReduce _ _ _ _ b -> recExpr rec False b
            EScalarPrim _ _ args -> goH rec allowDirect args
            EAnnotate _ _ x -> recExpr rec allowDirect x
            EReadMTab _ _ _ ix -> recIx rec False ix
            ERunSTScalar {} -> pure False
            EGuardedAffine _ _ ix _ b -> (&&) <$> recIx rec False ix <*> recExpr rec allowDirect b
            _ -> pure True
        }
    goH :: forall s m n0 ts. (Monad m) => DagRec s Bool Bool m -> Bool -> HExprArgs n0 ts -> m Bool
    goH _ _ HANil = pure True
    goH rec allowDirect (HACons e rest) =
      (&&) <$> recExpr rec allowDirect e <*> goH rec allowDirect rest

-- | Memoized collection of all external 'NInput' names referenced by a DAG.
-- Memoizes BOTH 'RawNode' and 'RawExpr' via 'runMemoDagNode'.
collectNodeInputNames :: RawNode n i a -> Set.Set Text.Text
collectNodeInputNames = runIdentity . runMemoDagNode id alg ()
  where
    alg :: forall s m. (Monad m) => DagFoldAlg s () (Set.Set Text.Text) m
    alg =
      DagFoldAlg
        { dfNode = \rec () n -> case n of
            NInput _ nm _ -> pure (Set.singleton nm)
            NFor _ _ _ body -> recExpr rec () body
            NReindex _ _ inner -> recNode rec () inner
            NScatter _ _ _ _ _ ix valE -> Set.union <$> recIx rec () ix <*> recExpr rec () valE
            NRunAccum _ _ _ (AccumProgram stms) -> Set.unions <$> mapM (goAcc rec) stms
            NRunST _ _ (STProgram stms _) -> Set.unions <$> mapM (goST rec) stms
            NRunSTOut _ (STMultiCall _ stms _) _ -> Set.unions <$> mapM (goST rec) stms
            NScan _ _ initE xs _ _ stepE -> do
              s1 <- recExpr rec () initE
              s2 <- recNode rec () xs
              s3 <- recExpr rec () stepE
              pure (Set.unions [s1, s2, s3])
            NAssocScan _ _ _ xs -> recNode rec () xs
            NContract _ _ spec ->
              Set.unions <$> mapM (\(ContractOperand opN _) -> recNode rec () opN) (csOperands spec)
            NKernelPrim _ call _ -> goHNodes rec (kcArgs call)
            NIterate _ _ ctxs _ _ initN stepBody -> do
              sCtx <- goHNodes rec ctxs
              sInit <- recNode rec () initN
              sBody <- recNode rec () stepBody
              let bound =
                    Set.fromList
                      ( iterStepInputName
                          : iterStateInputName
                          : [iterCtxInputName k | k <- [0 .. hNodeArgsLen ctxs - 1]]
                      )
              pure (Set.unions [sCtx, sInit, Set.difference sBody bound])
            NAnnotate _ _ inner -> recNode rec () inner,
          dfIx = \rec () ix -> case ix of
            RIxPair a b -> Set.union <$> recIx rec () a <*> recIx rec () b
            RIxFst p -> recIx rec () p
            RIxSnd p -> recIx rec () p
            RIxInL _ a -> recIx rec () a
            RIxInR _ b -> recIx rec () b
            RIxTag _ a -> recIx rec () a
            RIxUntag a -> recIx rec () a
            RIxApplyIso _ a -> recIx rec () a
            RIxApplyPrism _ a -> recIx rec () a
            RIxFromOrd _ e -> recExpr rec () e
            _ -> pure Set.empty,
          dfExpr = \rec () e -> case e of
            EOrd _ ix -> recIx rec () ix
            EUnOp _ _ x -> recExpr rec () x
            EBinOp _ _ x y -> Set.union <$> recExpr rec () x <*> recExpr rec () y
            ECmp _ _ x y -> Set.union <$> recExpr rec () x <*> recExpr rec () y
            ESelect _ c t f -> Set.unions <$> sequence [recExpr rec () c, recExpr rec () t, recExpr rec () f]
            EIf _ c t f -> Set.unions <$> sequence [recExpr rec () c, recExpr rec () t, recExpr rec () f]
            ELet _ _ rhs body -> Set.union <$> recExpr rec () rhs <*> recExpr rec () body
            ECast _ x -> recExpr rec () x
            ERealPart _ x -> recExpr rec () x
            EImagPart _ x -> recExpr rec () x
            EMkComplex _ r i -> Set.union <$> recExpr rec () r <*> recExpr rec () i
            EIndex _ n ix -> Set.union <$> recNode rec () n <*> recIx rec () ix
            EReduce _ _ _ _ body -> recExpr rec () body
            EScalarPrim _ _ args -> goHExprs rec args
            EAnnotate _ _ x -> recExpr rec () x
            EReadMTab _ _ _ ix -> recIx rec () ix
            ERunSTScalar _ (STProgram stms (RawExprS res)) -> do
              ss <- mapM (goST rec) stms
              sr <- recExpr rec () res
              pure (Set.unions (sr : ss))
            EGuardedAffine _ _ ix _ body -> Set.union <$> recIx rec () ix <*> recExpr rec () body
            _ -> pure Set.empty
        }
    goHNodes :: forall s m n0 specs. (Monad m) => DagRec s () (Set.Set Text.Text) m -> HNodeArgs n0 specs -> m (Set.Set Text.Text)
    goHNodes _ HNNil = pure Set.empty
    goHNodes rec (HNCons n rest) = Set.union <$> recNode rec () n <*> goHNodes rec rest
    goHExprs :: forall s m n0 ts. (Monad m) => DagRec s () (Set.Set Text.Text) m -> HExprArgs n0 ts -> m (Set.Set Text.Text)
    goHExprs _ HANil = pure Set.empty
    goHExprs rec (HACons e rest) = Set.union <$> recExpr rec () e <*> goHExprs rec rest
    goAcc :: forall s m n0 k c. (Monad m) => DagRec s () (Set.Set Text.Text) m -> AccumStmt n0 k c -> m (Set.Set Text.Text)
    goAcc rec = \case
      AccumWrite ix e -> Set.union <$> recIx rec () ix <*> recExpr rec () e
      AccumParFor _ _ body -> Set.unions <$> mapM (goAcc rec) body
      AccumWhen c body -> Set.union <$> recExpr rec () c <*> (Set.unions <$> mapM (goAcc rec) body)
    goSlice :: forall s m n0 c. (Monad m) => DagRec s () (Set.Set Text.Text) m -> STMTabSlice n0 c -> m (Set.Set Text.Text)
    goSlice rec s =
      Set.unions
        <$> mapM
          (recExpr rec ())
          [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]
    goST :: forall s m n0. (Monad m) => DagRec s () (Set.Set Text.Text) m -> STStmt n0 -> m (Set.Set Text.Text)
    goST rec = \case
      STNewRef _ e -> recExpr rec () e
      STWriteRef _ e -> recExpr rec () e
      STNewMTab _ _ n -> recNode rec () n
      STWriteMTab _ _ ix e -> Set.union <$> recIx rec () ix <*> recExpr rec () e
      STAtomicAddMTab _ _ ix e -> Set.union <$> recIx rec () ix <*> recExpr rec () e
      STFor _ _ body -> Set.unions <$> mapM (goST rec) body
      STWhile c body -> Set.union <$> recExpr rec () c <*> (Set.unions <$> mapM (goST rec) body)
      STWhen c body -> Set.union <$> recExpr rec () c <*> (Set.unions <$> mapM (goST rec) body)
      STParFor _ _ body -> Set.unions <$> mapM (goST rec) body
      STReduce _ _ _ body _ -> recExpr rec () body
      STContractUpdate _ _ sA sB sC _ ->
        Set.unions <$> sequence [goSlice rec sA, goSlice rec sB, goSlice rec sC]
