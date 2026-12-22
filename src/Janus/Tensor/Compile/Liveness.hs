{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Unified buffer liveness extraction, layout-aware physical sizing, and
-- 64-byte-aligned interval packing for @Janus.Tensor@.
--
-- Single source of truth shared by "Janus.Tensor.Compile.Schedule",
-- "Janus.Tensor.Compile.Cluster", "Janus.Tensor.Compile.ILP.Schedule",
-- "Janus.Tensor.Compile.ILP.Remat", and "Janus.Tensor.Compile.ILP".
module Janus.Tensor.Compile.Liveness
  ( -- * Alignment & Buffer Slots
    align64,
    BufferSlot (..),
    slotsPeakBytes,

    -- * Layout-Aware Physical Sizing
    lookupDigestLayout,
    physElemsOf,
    physBufBytes,

    -- * Parameterized Liveness Extraction
    TimeMap (..),
    resolveStepTime,
    OccurrenceMode (..),
    StepLivenessDesc (..),
    BufferIntervalTag (..),
    ExtractedLiveness (..),
    extractBufferIntervals,
    theoreticalPeakBytes,

    -- * 64-Byte-Aligned Interval Packing
    packIntervalsWith,
    packIntervalsPortfolio,
    packIntervalsGeneric,
    packIntervals,
  )
where

import qualified Data.IntMap.Strict as IM
import Data.List (minimumBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import qualified Data.Set as Set
import Janus.Tensor.Compile.Layout (TensorLayout, layoutPhysicalSize)
import Janus.Tensor.Compile.Verified (DigestAliases, resolveDigestKey)
import Janus.Tensor.IR (Digest)

--------------------------------------------------------------------------------
-- 1. Alignment & Buffer Slots
--------------------------------------------------------------------------------

-- | Round a byte size up to the next 64-byte cache-line / AVX-512 boundary.
align64 :: Int -> Int
align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
{-# INLINE align64 #-}

-- | Allocated scratchpad slot for a materialized intermediate tensor buffer.
data BufferSlot = BufferSlot
  { bsDigest :: !Digest,
    bsOffsetBytes :: !Int,
    bsSizeBytes :: !Int,
    bsNumElems :: !Int,
    bsElemBytes :: !Int
  }
  deriving stock (Eq, Show)

-- | Exact peak byte extent across a list of allocated 'BufferSlot's.
slotsPeakBytes :: [BufferSlot] -> Int
slotsPeakBytes = foldl' (\acc s -> max acc (bsOffsetBytes s + bsSizeBytes s)) 0

--------------------------------------------------------------------------------
-- 2. Layout-Aware Physical Sizing
--------------------------------------------------------------------------------

-- | Look up the physical layout and axis extents for a digest, checking the
-- raw digest first (required for zero-copy transpose views whose layout
-- differs from their canonical storage buffer) before falling back to the
-- canonical alias.
lookupDigestLayout ::
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Digest ->
  Maybe (TensorLayout, [Int])
lookupDigestLayout aliases layouts layoutDims rawDig =
  case (Map.lookup rawDig layouts, Map.lookup rawDig layoutDims) of
    (Just lay, Just ds) -> Just (lay, ds)
    _ ->
      let cd = resolveDigestKey aliases rawDig
       in case (Map.lookup cd layouts, Map.lookup cd layoutDims) of
            (Just lay, Just ds) -> Just (lay, ds)
            _ -> Nothing

-- | Compute physical element count of a manifest buffer, checking the raw
-- digest first via 'lookupDigestLayout' and falling back to the canonical
-- alias.
physElemsOf ::
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Digest ->
  Int ->
  Int
physElemsOf aliases layouts layoutDims rawDig nEl =
  case lookupDigestLayout aliases layouts layoutDims rawDig of
    Just (lay, ds) -> layoutPhysicalSize ds lay
    Nothing -> nEl

-- | Compute physical byte size (64-byte aligned) of a manifest buffer,
-- respecting 'DigestAliases' and any chosen non-default 'TensorLayout'.
physBufBytes ::
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Digest ->
  Int ->
  Int ->
  Int
physBufBytes aliases layouts layoutDims rawDig nEl eB =
  align64 (physElemsOf aliases layouts layoutDims rawDig nEl * eB)

--------------------------------------------------------------------------------
-- 3. Parameterized Liveness Extraction
--------------------------------------------------------------------------------

-- | Time axis used when building buffer liveness intervals.
data TimeMap
  = -- | Sequential step index @0, 1, ..., n-1@.
    StepTime
  | -- | Wavefront barrier index per step (overlapping steps in the same wave
    -- cannot share scratchpad slots).
    WaveTime !(IM.IntMap Int)
  deriving stock (Eq, Show)

-- | Map a sequential step index @idx@ onto its scheduling time coordinate.
resolveStepTime :: TimeMap -> Int -> Int
resolveStepTime StepTime idx = idx
resolveStepTime (WaveTime wm) idx = IM.findWithDefault idx idx wm
{-# INLINE resolveStepTime #-}

-- | How repeated definitions of the same canonical digest are represented.
data OccurrenceMode
  = -- | Merge all definitions/uses of a canonical digest into a single
    -- interval @[minDef, maxLastUse]@ (standard in-place / single-occurrence
    -- schedule packing).
    MergedAlias
  | -- | Track each definition of a canonical digest as a distinct occurrence
    -- interval (used for rematerialized execution traces where a cluster may
    -- be recomputed later in a different scratch slot).
    PerOccurrence
  deriving stock (Eq, Ord, Show)

-- | Cluster-independent summary of a single execution step's memory behavior.
data StepLivenessDesc = StepLivenessDesc
  { -- | Canonicalized dependency digests read by this step.
    sldDeps :: !(Set.Set Digest),
    -- | Raw manifest outputs @(rawDigest, logicalNumElems, elemBytes)@ written
    -- by this step.
    sldOutputs :: ![(Digest, Int, Int)],
    -- | Transient per-step workspace scratch bytes required while executing
    -- this step.
    sldExtraBytes :: !Int
  }
  deriving stock (Eq, Show)

-- | Payload tag distinguishing manifest buffer intervals from per-step
-- transient extra-scratch intervals.
data BufferIntervalTag
  = -- | Merged canonical buffer @(canonDigest, physElems, elemBytes)@.
    BufTagMerged !Digest !Int !Int
  | -- | Distinct occurrence @(occId, canonDigest, physElems, elemBytes)@.
    BufTagOcc !Int !Digest !Int !Int
  | -- | Transient extra scratch for sequential step index @stepIdx@.
    BufTagExtra !Int
  deriving stock (Eq, Ord, Show)

-- | Result of 'extractBufferIntervals'.
data ExtractedLiveness = ExtractedLiveness
  { -- | Indexed intervals @(intervalId, (defTime, endTime, tag, alignedBytes))@.
    elIntervals :: ![(Int, (Int, Int, BufferIntervalTag, Int))],
    -- | Per-occurrence metadata (populated under 'PerOccurrence'):
    -- @occId -> (defTime, canonDigest, alignedBytes, physElems, elemBytes)@.
    elOccMeta :: !(IM.IntMap (Int, Digest, Int, Int, Int)),
    -- | Per-step occurrence reads (populated under 'PerOccurrence'):
    -- @stepIdx -> [(canonDigest, occId)]@.
    elReadMap :: !(IM.IntMap [(Digest, Int)]),
    -- | Per-step occurrence writes (populated under 'PerOccurrence'):
    -- @stepIdx -> [(canonDigest, occId)]@.
    elWriteMap :: !(IM.IntMap [(Digest, Int)])
  }
  deriving stock (Eq, Show)

-- | Single authoritative buffer liveness extractor unifying step-time,
-- wave-time, single-occurrence merged-alias, and rematerialized per-occurrence
-- liveness analysis.
extractBufferIntervals ::
  TimeMap ->
  OccurrenceMode ->
  DigestAliases ->
  Map.Map Digest TensorLayout ->
  Map.Map Digest [Int] ->
  Set.Set Digest ->
  [StepLivenessDesc] ->
  ExtractedLiveness
extractBufferIntervals timeMap mode aliases layouts layoutDims outputDigs steps =
  let resolveA = resolveDigestKey aliases
      outCanon = Set.map resolveA outputDigs
      stepT = resolveStepTime timeMap
      extraIntervals =
        [ (stepT idx, stepT idx, BufTagExtra idx, align64 (sldExtraBytes desc))
          | (idx, desc) <- zip [0 :: Int ..] steps,
            sldExtraBytes desc > 0
        ]
   in case mode of
        MergedAlias ->
          let lastUseMap =
                foldl'
                  ( \acc (idx, desc) ->
                      let t = stepT idx
                       in foldl' (\m dep -> Map.insertWith max (resolveA dep) t m) acc (Set.toList (sldDeps desc))
                  )
                  Map.empty
                  (zip [0 :: Int ..] steps)
              canonBufMap =
                foldl'
                  ( \acc (idx, desc) ->
                      let t = stepT idx
                       in foldl'
                            ( \m (rawD, nEl, eB) ->
                                let cd = resolveA rawD
                                    endT = max t (Map.findWithDefault t cd lastUseMap)
                                    pEl = physElemsOf aliases layouts layoutDims rawD nEl
                                    sz = align64 (pEl * eB)
                                 in if Set.member cd outCanon
                                      then m
                                      else
                                        Map.insertWith
                                          ( \(d1, e1, p1, eb1, s1) (d2, e2, p2, eb2, s2) ->
                                              (min d1 d2, max e1 e2, max p1 p2, max eb1 eb2, max s1 s2)
                                          )
                                          cd
                                          (t, endT, pEl, eB, sz)
                                          m
                            )
                            acc
                            (sldOutputs desc)
                  )
                  Map.empty
                  (zip [0 :: Int ..] steps)
              bufIntervals =
                [ (dI, eI, BufTagMerged cd pEl eB, sz)
                  | (cd, (dI, eI, pEl, eB, sz)) <- Map.toList canonBufMap
                ]
           in ExtractedLiveness
                { elIntervals = zip [0 :: Int ..] (bufIntervals <> extraIntervals),
                  elOccMeta = IM.empty,
                  elReadMap = IM.empty,
                  elWriteMap = IM.empty
                }
        PerOccurrence ->
          let stepWalk (nextOcc, activeDig, occMeta, readMap, writeMap, lastUse) (idx, desc) =
                let t = stepT idx
                    deps = [resolveA d | d <- Set.toList (sldDeps desc)]
                    readsHere =
                      [ (d, oid)
                        | d <- deps,
                          not (Set.member d outCanon),
                          Just oid <- [Map.lookup d activeDig]
                      ]
                    lastUse' =
                      foldl' (\m (_, oid) -> IM.insertWith max oid t m) lastUse readsHere
                    outs =
                      [ (cd, physElemsOf aliases layouts layoutDims rawD nEl, eB)
                        | (rawD, nEl, eB) <- sldOutputs desc,
                          let cd = resolveA rawD,
                          not (Set.member cd outCanon)
                      ]
                    (nextOcc', activeDig', occMeta', writesHere, lastUse'') =
                      foldl'
                        ( \(oid, act, meta, ws, lu) (cd, pEl, eB) ->
                            let sz = align64 (pEl * eB)
                             in case lookup cd readsHere of
                                  -- In-place read-modify-write of an active canonical
                                  -- digest: reuse the exact same occurrence slot so the
                                  -- step reads and writes the same physical buffer!
                                  Just existingOid ->
                                    let meta' =
                                          IM.adjust
                                            (\(d0, dig0, sz0, p0, eb0) -> (d0, dig0, max sz0 sz, max p0 pEl, max eb0 eB))
                                            existingOid
                                            meta
                                     in ( oid,
                                          act,
                                          meta',
                                          (cd, existingOid) : ws,
                                          IM.insertWith max existingOid t lu
                                        )
                                  Nothing ->
                                    ( oid + 1,
                                      Map.insert cd oid act,
                                      IM.insert oid (t, cd, sz, pEl, eB) meta,
                                      (cd, oid) : ws,
                                      IM.insert oid t lu
                                    )
                        )
                        (nextOcc, activeDig, occMeta, [], lastUse')
                        outs
                 in ( nextOcc',
                      activeDig',
                      occMeta',
                      IM.insert idx readsHere readMap,
                      IM.insert idx writesHere writeMap,
                      lastUse''
                    )
              (_, _, occMetaFinal, readMapFinal, writeMapFinal, lastUseFinal) =
                foldl'
                  stepWalk
                  (0 :: Int, Map.empty, IM.empty, IM.empty, IM.empty, IM.empty)
                  (zip [0 :: Int ..] steps)
              occIntervals =
                [ (defT, IM.findWithDefault defT oid lastUseFinal, BufTagOcc oid dig pEl eB, sz)
                  | (oid, (defT, dig, sz, pEl, eB)) <- IM.toList occMetaFinal
                ]
           in ExtractedLiveness
                { elIntervals = zip [0 :: Int ..] (occIntervals <> extraIntervals),
                  elOccMeta = occMetaFinal,
                  elReadMap = readMapFinal,
                  elWriteMap = writeMapFinal
                }

-- | Exact zero-fragmentation lower bound (maximum simultaneous live bytes at
-- any time point) over a list of indexed intervals.
theoreticalPeakBytes :: [(Int, (Int, Int, tag, Int))] -> Int
theoreticalPeakBytes [] = 0
theoreticalPeakBytes ivs =
  let minT = foldl' (\acc (_, (d, _, _, _)) -> min acc d) maxBound ivs
      maxT = foldl' (\acc (_, (_, e, _, _)) -> max acc e) minBound ivs
   in if minT > maxT
        then 0
        else
          foldl'
            max
            0
            [ sum [align64 sz | (_, (d, e, _, sz)) <- ivs, t >= d && t <= e]
              | t <- [minT .. maxT]
            ]

--------------------------------------------------------------------------------
-- 4. 64-Byte-Aligned Interval Packing
--------------------------------------------------------------------------------

-- | General interval packer supporting arbitrary placement orderings (online or
-- offline) with either first-fit (@useBestFit = False@) or tightest-gap
-- best-fit (@useBestFit = True@). Checks overlap against ALL already-placed
-- intervals whose lifetime intersects @[defI, endI]@, enforcing 64-byte
-- alignment on every slot size, offset, and returned peak.
packIntervalsWith ::
  Bool ->
  [(Int, (Int, Int, tag, Int))] ->
  (IM.IntMap Int, Int)
packIntervalsWith useBestFit = go [] IM.empty 0
  where
    go _ offs peak [] = (offs, align64 peak)
    go placed offs peak ((iid, (defI, endI, _, szRaw)) : rest) =
      let sz = align64 szRaw
          overlapping =
            sortOn
              (\(o, _, _, _) -> o)
              [ p
                | p@(_, _, d, e) <- placed,
                  d <= endI && defI <= e
              ]
          off =
            if useBestFit
              then bestFit overlapping sz
              else firstFit 0 overlapping sz
          endOff = off + sz
          peak' = max peak endOff
       in go ((off, endOff, defI, endI) : placed) (IM.insert iid off offs) peak' rest

    firstFit cand [] _ = align64 cand
    firstFit cand ((o, oEnd, _, _) : xs) need
      | align64 cand + need <= o = align64 cand
      | otherwise = firstFit (max cand oEnd) xs need

    bestFit ovs need =
      let scan cand [] mBest =
            case mBest of
              Just (_, bOff) -> bOff
              Nothing -> align64 cand
          scan cand ((o, oEnd, _, _) : xs) mBest =
            let c = align64 cand
                mBest' =
                  if c + need <= o
                    then
                      let gap = o - (c + need)
                       in case mBest of
                            Nothing -> Just (gap, c)
                            Just (bg, _) | gap < bg -> Just (gap, c)
                            _ -> mBest
                    else mBest
             in scan (max cand oEnd) xs mBest'
       in scan 0 ovs Nothing

-- | 4-heuristic offline/online 2D strip-packing portfolio (definition-order
-- first-fit, definition-order best-fit, largest-size-first, largest-area-first),
-- returning the minimum-peak 64-byte-aligned offset assignment.
packIntervalsPortfolio ::
  [(Int, (Int, Int, tag, Int))] ->
  (IM.IntMap Int, Int)
packIntervalsPortfolio [] = (IM.empty, 0)
packIntervalsPortfolio rawIntervals =
  let ordDef = sortOn (\(_, (d, _, _, sz)) -> (d, Down sz)) rawIntervals
      ordSize = sortOn (\(_, (d, _, _, sz)) -> (Down sz, d)) rawIntervals
      ordArea = sortOn (\(_, (d, e, _, sz)) -> (Down (align64 sz * max 1 (e - d + 1)), Down sz, d)) rawIntervals
      cands =
        [ packIntervalsWith False ordDef,
          packIntervalsWith True ordDef,
          packIntervalsWith False ordSize,
          packIntervalsWith False ordArea
        ]
   in minimumBy (comparing snd) cands

-- | First-fit 64-byte-aligned linear-scan interval packer shared by
-- contraction trees, wavefront schedules, and scratchpad allocation.
-- Input tuples are @(defTime, endTime, key, sizeBytes)@.
packIntervalsGeneric ::
  (Ord k) =>
  [(Int, Int, k, Int)] ->
  (Map.Map k Int, Int)
packIntervalsGeneric reqs =
  let sorted = sortOn (\(defT, _, k, _) -> (defT, k)) reqs
      go [] _ acc peak = (acc, align64 peak)
      go ((defT, endT, k, szRaw) : rest) active acc peak =
        let sz = align64 szRaw
            live = filter (\(_, _, e) -> e >= defT) active
            off = findFreeOffset 0 sz (sortOn (\(o, _, _) -> o) live)
            endOff = off + sz
            newPeak = max peak endOff
         in go rest ((off, endOff, endT) : live) (Map.insert k off acc) newPeak
      findFreeOffset cand _ [] = align64 cand
      findFreeOffset cand sz ((o, oEnd, _) : more)
        | align64 cand + sz <= o = align64 cand
        | otherwise = findFreeOffset (max cand oEnd) sz more
   in go sorted [] Map.empty 0

-- | Pack @(defTime, endTime, digest, sizeBytes, numElems, elemBytes)@ into
-- 64-byte-aligned 'BufferSlot's, returning @(slotMap, peakBytes)@.
packIntervals ::
  [(Int, Int, Digest, Int, Int, Int)] ->
  (Map.Map Digest BufferSlot, Int)
packIntervals reqs =
  let (offMap, _peak) = packIntervalsGeneric [(d, e, dig, align64 sz) | (d, e, dig, sz, _, _) <- reqs]
      slotMap =
        Map.fromList
          [ (dig, BufferSlot dig (Map.findWithDefault 0 dig offMap) (align64 sz) nE eB)
            | (_, _, dig, sz, nE, eB) <- reqs
          ]
   in (slotMap, align64 (slotsPeakBytes (Map.elems slotMap)))
