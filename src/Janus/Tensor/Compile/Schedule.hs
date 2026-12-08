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
    stageExtraScratch,
    stageKeyDigest,
    kernelOutEntries,
    stMultiOutEntries,
    BufferSlot (..),
    ScheduledPlan (..),
    scheduleNode,
    planScratchBytes,
    align64,
    packIntervals,
    ContractScratchPlan (..),
    planContractScratch,
    contractInternalScratchBytes,
    stStmtsExtraBytes,
    assocScanScratchBytes,
    stageExtraBytes,
  )
where

import Control.Monad.State.Strict (State, execState, gets, modify')
import qualified Data.IntMap.Strict as IM
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Proxy (Proxy)
import qualified Data.Set as Set
import Foreign.Storable (Storable (sizeOf))
import Janus.Tensor.Algebra (SomeMonoid (..), TensorMonoid (..), TensorScalar)
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    HyperEdge (..),
    Hypergraph (..),
    fromContractSpec,
  )
import Janus.Tensor.Contract.Plan (PlanConfig, planContraction)
import Janus.Tensor.Custom (HShapes (..), KernelPrimSpec (..))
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
    RawExpr (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STOutSpecs (..),
    STProgram (..),
    STStmt (..),
    kernelAllOutDigests,
    kernelOutDigest,
    rawNodeDigest,
    rawNodeShape,
    stMultiAllOutDigests,
    stMultiOutDigest,
    stOutSpecsShapes,
  )
import Janus.Tensor.Index (DimEnv, sixEvalSize, sixStaticSize)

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
    spScratchBytes :: !Int,
    spIsStatic :: !Bool
  }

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

-- | Compute the exact internal scratch bytes needed while executing a binary
-- 'ContractionTree' with post-order dead-buffer reclamation (excluding the
-- final root output, which is written into the stage's own destination buffer).
contractInternalScratchBytes :: Hypergraph -> ContractionTree -> Int
contractInternalScratchBytes hg = cspPeakBytes . planContractScratch hg

-- | Recursively compute exact 64-byte-aligned scratchpad bytes required by all
-- 'STNewMTab' allocations inside a list of 'STStmt's (including nested
-- 'STFor', 'STWhile', and 'STWhen' blocks, using exact element sizes).
stStmtsExtraBytes :: DimEnv -> [STStmt] -> Int
stStmtsExtraBytes env = sum . map go
  where
    go = \case
      STNewMTab _ s (_ :: RawNode j b) ->
        align64 (sixEvalSize env s * sizeOf (undefined :: b))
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
  NAssocScan _ (SomeMonoid (_ :: Proxy op)) s _ ->
    assocScanScratchBytes (sizeOf (undefined :: MonoidAcc op a)) (sixEvalSize env s)
  NKernelPrim _ call _ ->
    align64 (kpExtraScratchBytes (kcSpec call) env)
  _ -> 0

--------------------------------------------------------------------------------
-- 3. Post-Order DAG Traversal & Linear-Scan Interval Coloring
--------------------------------------------------------------------------------

data CollectState = CollectState
  { csVisited :: !(Set.Set Digest),
    csRevStages :: ![SomeStage],
    csDeps :: !(Map.Map Digest [Digest]),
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
  let finalSt =
        execState
          (visitNode root)
          CollectState
            { csVisited = Set.empty,
              csRevStages = [],
              csDeps = Map.empty,
              csAllStatic = True
            }
      stages = reverse (csRevStages finalSt)
      rootD = rawNodeDigest root
      -- Compute liveness intervals (defIdx, lastUseIdx) for intermediate nodes
      -- (inputs are caller-owned; root writes directly into caller output buffer)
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
            d /= rootD
        ]
      -- Linear-scan interval coloring for intermediate buffers
      (slotMap, interPeak) = packIntervals intermediates
      -- Plus maximum extra per-stage scratch (non-overlapping across sequential stages!)
      maxExtra = foldl max 0 (map stageExtraScratch stages)
      totalScratch = align64 (interPeak + maxExtra)
   in ScheduledPlan
        { spRootDigest = rootD,
          spStages = stages,
          spSlots = slotMap,
          spScratchBytes = totalScratch,
          spIsStatic = csAllStatic finalSt
        }
  where
    isInputStage (SomeStage _ (NInput {}) _ _ _ _) = True
    isInputStage _ = False

    allOutShapesStatic :: HShapes os -> Bool
    allOutShapesStatic HSNil = True
    allOutShapesStatic (HSCons sh rest) = isJust (sixStaticSize sh) && allOutShapesStatic rest

    visitNode :: forall j b. (TensorScalar b) => RawNode j b -> State CollectState Digest
    visitNode node = case node of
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
                extraB = stStmtsExtraBytes env (smcStmts call)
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
              NAnnotate _ _ inner -> (: []) <$> visitNode inner
            let mTree = case node of
                  NContract _ _ spec ->
                    let hg = fromContractSpec env spec
                     in Just (planContraction planCfg hg)
                  _ -> Nothing
                nElems = sixEvalSize env sh
                elemB = sizeOf (undefined :: b)
                extraB = stageExtraBytes env node mTree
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

-- | Compute the exact peak scratchpad size in bytes required to execute a
-- statically-sized (or 'DimEnv'-bound) 'RawNode' DAG without any heap allocation.
planScratchBytes :: (TensorScalar a) => PlanConfig -> DimEnv -> RawNode i a -> Int
planScratchBytes cfg env = spScratchBytes . scheduleNode cfg env
