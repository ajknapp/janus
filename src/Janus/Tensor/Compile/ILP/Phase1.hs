{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}

-- | Public Phase-1 ILP Fusion entry point & structured cospan catamorphism
-- solver interpreting 'CospanTree' in the tropical @(min, +)@ optimization
-- algebra via 'Algebra.GraphDecomp.cataCospan'.
--
-- Consolidates the former @ILP.Model@ facade and @ILP.CospanSolve@ solver.
module Janus.Tensor.Compile.ILP.Phase1
  ( -- * Phase-1 Types & Extraction (re-exported from FusionGraph)
    ILPPhase1Config (..),
    SomeRawNode (..),
    DomainKey (..),
    NodeKind (..),
    EdgeRole (..),
    FGNode (..),
    FGEdge (..),
    FusionGraph (..),
    Phase1Solution (..),
    extractFusionGraphMulti,
    extractFusionGraphMultiWithTree,

    -- * Phase-1 Solvers
    solvePhase1Fusion,
    solvePhase1Greedy,

    -- * Cospan Context & Helpers (exported for property testing)
    CospanCtx (..),
    solveCospanTreeWithCtx,
    fgToDagView,
    restrictFusionGraph,
    enumerateBoundaryLayouts,
  )
where

import Data.Bifunctor (first)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (elemIndex, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import Janus.Tensor.Compile.Algebra.GraphDecomp
  ( CospanF (..),
    CospanTree,
    DagView (..),
    RepeatSpec (..),
    cataCospan,
    decomposeDag,
    defaultDecompConfig,
  )
import Janus.Tensor.Compile.Cluster (clusterId)
import Janus.Tensor.Compile.ILP.EdgePrune
  ( canBatchScalarRedPair,
    edgeAssocUnpackOk,
    isRowLocalEdge,
    matchPurePermNDNode,
    separatorLayoutsFor,
  )
import Janus.Tensor.Compile.ILP.FusionGraph
  ( DomainKey (..),
    EdgeRole (..),
    FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    Phase1Decoded (..),
    Phase1Solution (..),
    SomeRawNode (..),
    ZeroCopyTranspose (..),
    anchorsCanCoexist,
    extractFusionGraphMulti,
    extractFusionGraphMultiWithTree,
    fgComputeReachability,
    fgInEdges,
    fgOutEdges,
    nodeAnchorCap,
    rebuildFusionGraphAdj,
  )
import Janus.Tensor.Compile.ILP.Greedy (solvePhase1Greedy)
import Janus.Tensor.Compile.ILP.Phase1MILP
  ( solvePhase1Single,
    solvePhase1SingleDecoded,
  )
import Janus.Tensor.Compile.ILP.Reconstruct (decodePhase1Solution)
import Janus.Tensor.Compile.Layout (TensorLayout, rowMajorLayout)
import Janus.Tensor.Compile.Verified (unionDigestAliases)

-- | Typed context threaded through the cospan catamorphism (replaces 4
-- positional arguments with two adjacent 'IS.IntSet's).
data CospanCtx = CospanCtx
  { ccCidBase :: !Int,
    ccPromotedInputs :: !IS.IntSet,
    ccExtraRoots :: !IS.IntSet,
    ccPinnedLayouts :: !(IM.IntMap TensorLayout)
  }
  deriving stock (Eq, Show)

-- | Solve Phase-1 MILP via HiGHS using structured cospan & periodic-chain
-- decomposition.
solvePhase1Fusion :: ILPPhase1Config -> FusionGraph -> Either String Phase1Solution
solvePhase1Fusion cfg fg =
  let tree = decomposeDag defaultDecompConfig (fgToDagView cfg fg)
   in solveCospanTreeWithCtx cfg fg tree (CospanCtx 0 IS.empty IS.empty IM.empty)

-- | Interpret an explicit 'CospanTree' under a given 'CospanCtx' (used by
-- 'solvePhase1Fusion' and property tests of nested cospan invariants).
solveCospanTreeWithCtx ::
  ILPPhase1Config ->
  FusionGraph ->
  CospanTree Int [Int] ->
  CospanCtx ->
  Either String Phase1Solution
solveCospanTreeWithCtx cfg fg = cataCospan (cospanAlg cfg fg)

mergePhase1Solutions :: FusionGraph -> [Phase1Solution] -> Either String Phase1Solution
mergePhase1Solutions fg sols = do
  mergedAliases <-
    foldl'
      (\accE s -> accE >>= first (\e -> "mergePhase1Solutions: conflicting digest aliases: " <> show e) . unionDigestAliases (p1Aliases s))
      (Right (fgAliases fg))
      sols
  pure $
    Phase1Solution
      { p1Clusters = concatMap p1Clusters sols,
        p1ClusterWork = IM.unions (map p1ClusterWork sols),
        p1Layouts = Map.unions (map p1Layouts sols),
        p1LayoutDims = Map.unions (map p1LayoutDims sols),
        p1Aliases = mergedAliases,
        p1OutputSlices = Map.unions (map p1OutputSlices sols),
        p1Objective = sum (map p1Objective sols),
        p1NumInlined = sum (map p1NumInlined sols),
        p1NumFused = sum (map p1NumFused sols),
        p1SolveTimeMs = sum (map p1SolveTimeMs sols),
        p1MipGap = foldl' max 0.0 (map p1MipGap sols),
        p1NumCols = sum (map p1NumCols sols),
        p1NumRows = sum (map p1NumRows sols),
        p1IsOptimal = all p1IsOptimal sols,
        p1EstTotalFlops = sum (map p1EstTotalFlops sols),
        p1EstMemoryBytes = sum (map p1EstMemoryBytes sols)
      }

nextClusterIdBase :: Int -> Phase1Solution -> Int
nextClusterIdBase cidBase sol =
  max (cidBase + length (p1Clusters sol)) (1 + foldl' max (cidBase - 1) (map clusterId (p1Clusters sol)))

-- | Enumerate all Cartesian boundary layout assignments for a separator @S@,
-- strictly respecting any layouts already pinned in @pinnedL@ (Bug 6 fix!).
enumerateBoundaryLayouts ::
  ILPPhase1Config ->
  FusionGraph ->
  IM.IntMap TensorLayout ->
  [Int] ->
  [IM.IntMap TensorLayout]
enumerateBoundaryLayouts _ _ pinnedL [] = [pinnedL]
enumerateBoundaryLayouts cfg fg pinnedL (s : rest) =
  let lays = case IM.lookup s pinnedL of
        Just fixedLay -> [fixedLay]
        Nothing -> case separatorLayoutsFor cfg fg True s of
          [] -> [rowMajorLayout (maybe 1 (length . fgnDims) (IM.lookup s (fgNodes fg)))]
          ls -> ls
      restMaps = enumerateBoundaryLayouts cfg fg pinnedL rest
   in [IM.insert s lay mp | lay <- lays, mp <- restMaps]

chooseBestBoundaryAssignment ::
  String ->
  [IM.IntMap TensorLayout] ->
  (IM.IntMap TensorLayout -> Either String Phase1Solution) ->
  Either String Phase1Solution
chooseBestBoundaryAssignment label assignments evalOne = do
  candSols <- mapM evalOne assignments
  case sortOn p1Objective candSols of
    (best : _) -> pure best
    [] -> Left ("solveCospanTree: empty " <> label <> " boundary layout assignment")

compressSigKeys :: (Ord k) => [(a, k)] -> [(a, Int)]
compressSigKeys pairs =
  let uniq = Set.toAscList (Set.fromList (map snd pairs))
      keyToInt = Map.fromList (zip uniq [0 :: Int ..])
   in [(a, keyToInt Map.! k) | (a, k) <- pairs]

fgToDagView :: ILPPhase1Config -> FusionGraph -> DagView
fgToDagView cfg fg =
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      edges = fgEdges fg
      edgeMap = Map.fromList [((fgeSrc e, fgeDst e), e) | e <- edges]
      inInputsOf =
        foldl'
          ( \m e -> case IM.lookup (fgeSrc e) nodeMap of
              Just srcN | fgnKind srcN == NKInput -> IM.insertWith IS.union (fgeDst e) (IS.singleton (fgeSrc e)) m
              _ -> m
          )
          IM.empty
          edges
      nInteriorNodes = length [() | n <- nodes, fgnKind n /= NKInput]
      isHighBwInput pid = case IM.lookup pid nodeMap of
        Just p -> nInteriorNodes <= 24 || fgnNumElems p >= 512 || fgnNumElems p * fgnElemBytes p >= 4096
        Nothing -> False
      horizEligible n =
        fgnKind n `elem` [NKFor, NKReindex, NKScanSeq, NKAssocScan, NKScatter]
          && isNothing (matchPurePermNDNode n)
      coupleNodes a b
        | not (p1EnableHorizontal cfg) = False
        | otherwise = case (IM.lookup a nodeMap, IM.lookup b nodeMap) of
            (Just na, Just nb) ->
              let bothBatchableScalarRed = canBatchScalarRedPair 1024 na nb
                  sharedHighBw =
                    any isHighBwInput (IS.toList (IS.intersection (IM.findWithDefault IS.empty a inInputsOf) (IM.findWithDefault IS.empty b inInputsOf)))
               in horizEligible na
                    && horizEligible nb
                    && fgnDomain na == fgnDomain nb
                    && fgnScalarKind na == fgnScalarKind nb
                    && fgnHasST na == fgnHasST nb
                    && (not (fgnHasReduce na && fgnHasReduce nb) || bothBatchableScalarRed)
                    && anchorsCanCoexist (nodeAnchorCap (p1TargetCUDA cfg) na) (nodeAnchorCap (p1TargetCUDA cfg) nb)
                    && (sharedHighBw || bothBatchableScalarRed)
            _ -> False
      isStrictMand e =
        not (fgeCanCluster e)
          && not (fgeCanInline e)
          && not (isRowLocalEdge cfg fg e)
          && not (edgeAssocUnpackOk fg e)
          && maybe False (\sn -> fgnKind sn /= NKInput) (IM.lookup (fgeSrc e) nodeMap)
      estPiMap =
        let step acc nid =
              let ps = [fgeSrc e | e <- fgInEdges fg nid, isStrictMand e]
                  lo = case ps of [] -> 0 :: Int; _ -> 1 + maximum [IM.findWithDefault 0 p acc | p <- ps]
               in IM.insert nid lo acc
         in foldl' step IM.empty (map fgnId nodes)
      reachAll = fgComputeReachability fg
      strictMandReach =
        let step acc nid =
              let outs = fgOutEdges fg nid
                  directMand = IS.unions [IS.insert (fgeDst e) (IM.findWithDefault IS.empty (fgeDst e) reachAll) | e <- outs, isStrictMand e]
                  viaKids = IS.unions [IM.findWithDefault IS.empty (fgeDst e) acc | e <- outs]
               in IM.insert nid (IS.union directMand viaKids) acc
         in foldl' step IM.empty (reverse (map fgnId nodes))
      edgeRepeatCutSafe u v = case Map.lookup (u, v) edgeMap of
        Nothing -> True
        Just e -> case IM.lookup v nodeMap of
          Just dstN ->
            not (isRowLocalEdge cfg fg e)
              && not (edgeAssocUnpackOk fg e)
              && isNothing (matchPurePermNDNode dstN)
              && fgnKind dstN /= NKRunST
          Nothing -> True
      edgeCutSafe u v =
        edgeRepeatCutSafe u v
          && case Map.lookup (u, v) edgeMap of
            Nothing -> True
            Just e ->
              not (fgeCanInline e)
                && (not (fgeCanCluster e) || IS.member v (IM.findWithDefault IS.empty u strictMandReach))
      nodeSepSafe u = case IM.lookup u nodeMap of
        Just n ->
          fgnKind n /= NKInput
            && isNothing (matchPurePermNDNode n)
            && not (IS.member u (fgRootIds fg) && length (fgRootList fg) > 1)
        Nothing -> False
      nodeSigMap =
        IM.fromList $
          compressSigKeys
            [ ( fgnId n,
                ( (fgnKind n, fgnDomain n, fgnNumElems n, fgnElemBytes n, fgnScalarKind n, fgnAstSize n),
                  (round (fgnComputeCost n * 100.0) :: Int, fgnRegPressure n, fgnHasExpensiveOp n, fgnHasReduce n, fgnReduceDim n, fgnHasST n, fgnInlinable n),
                  (fgnIsContigView n, fgnIsEffectful n, fgnIsLoopVariant n, fgnIsStatic n, fgnLayoutHint n, isJust (matchPurePermNDNode n))
                )
              )
              | n <- nodes
            ]
      edgeSigMap =
        Map.fromList $
          compressSigKeys
            [ ( (fgeSrc e, fgeDst e),
                (fgeCanCluster e, fgeCanInline e, round (fgeMult e * 100.0) :: Int, round (fgeStridePenalty e * 100.0) :: Int, fgePrefAxis e, fgeRoles e)
              )
              | e <- edges
            ]
      layCardMap = IM.fromList [(fgnId n, max 1 (length (separatorLayoutsFor cfg fg True (fgnId n)))) | n <- nodes]
   in DagView
        { dvNodes = map fgnId nodes,
          dvEdges = [(fgeSrc e, fgeDst e) | e <- edges],
          dvIsPort = \nid -> maybe False (\n -> fgnKind n == NKInput) (IM.lookup nid nodeMap),
          dvIsRoot = \nid -> IS.member nid (fgRootIds fg),
          dvIsEffectful = \nid -> maybe False fgnIsEffectful (IM.lookup nid nodeMap),
          dvCoupleNodes = coupleNodes,
          dvEdgeCutSafe = edgeCutSafe,
          dvEdgeRepeatCutSafe = edgeRepeatCutSafe,
          dvNodeSepSafe = nodeSepSafe,
          dvLayoutCard = \nid -> IM.findWithDefault 1 nid layCardMap,
          dvEstRank = \nid -> IM.findWithDefault 0 nid estPiMap,
          dvNodeSig = \nid -> IM.findWithDefault (-1) nid nodeSigMap,
          dvEdgeSig = \u v -> Map.findWithDefault (-1) (u, v) edgeSigMap
        }

restrictFusionGraph :: FusionGraph -> [Int] -> CospanCtx -> FusionGraph
restrictFusionGraph fg keepNodes ctx =
  let keepSet = IS.fromList keepNodes
      promotedInputs = ccPromotedInputs ctx
      extraRoots = ccExtraRoots ctx
      pinnedLays = ccPinnedLayouts ctx
      adjustNode nid n =
        let n1 = maybe n (\lay -> n {fgnLayoutHint = Just lay}) (IM.lookup nid pinnedLays)
         in if IS.member nid promotedInputs
              then n1 {fgnKind = NKInput, fgnInlinable = False, fgnIsEffectful = False, fgnComputeCost = 0.0, fgnExtraScratch = 0}
              else n1
      subNodes = IM.mapWithKey adjustNode (IM.filterWithKey (\k _ -> IS.member k keepSet) (fgNodes fg))
      subEdges =
        [ if IS.member (fgeSrc e) promotedInputs
            then e {fgeCanCluster = False, fgeCanInline = False}
            else e
          | e <- fgEdges fg,
            IS.member (fgeSrc e) keepSet,
            IS.member (fgeDst e) keepSet,
            not (IS.member (fgeDst e) promotedInputs)
        ]
      (subOutA, subInA) = rebuildFusionGraphAdj subEdges
      subRoots = IS.difference (IS.union (IS.intersection (fgRootIds fg) keepSet) (IS.intersection extraRoots keepSet)) promotedInputs
   in fg
        { fgNodes = subNodes,
          fgEdges = subEdges,
          fgOutAdj = subOutA,
          fgInAdj = subInA,
          fgRootIds = subRoots,
          fgRootList = fgRootList fg
        }

transportPhase1Decoded :: FusionGraph -> FusionGraph -> IM.IntMap Int -> Phase1Decoded -> Phase1Decoded
transportPhase1Decoded canonFg targetFg phi dec0 =
  let invPhi = IM.fromList [(t, c) | (c, t) <- IM.toList phi]
      fwd u = IM.findWithDefault u u phi
      inv u = IM.findWithDefault u u invPhi
      canonNodes = fgNodes canonFg
      targetNodes = fgNodes targetFg
      canonDigToId = Map.fromList [(fgnDigest n, fgnId n) | n <- IM.elems canonNodes]
      transportLayouts =
        [ (fgnDigest targetN, dims, lay)
          | (cDig, dims, lay) <- pdChosenLayoutsList dec0,
            Just cId <- [Map.lookup cDig canonDigToId],
            Just targetN <- [IM.lookup (fwd cId) targetNodes]
        ]
      transportTree targetN = case IM.lookup (inv (fgnId targetN)) canonNodes of
        Just canonN -> case pdChosenTree dec0 canonN of
          Just ctc0
            | Just idx <- elemIndex ctc0 (fgnContractTreeCands canonN),
              idx < length (fgnContractTreeCands targetN) ->
                Just (fgnContractTreeCands targetN !! idx)
          _ -> case fgnContractTreeCands targetN of (c0 : _) -> Just c0; [] -> Nothing
        Nothing -> case fgnContractTreeCands targetN of (c0 : _) -> Just c0; [] -> Nothing
   in dec0
        { pdExec = pdExec dec0 . inv,
          pdManifest = pdManifest dec0 . inv,
          pdInlined = \u v -> pdInlined dec0 (inv u) (inv v),
          pdClusterFused = \u v -> pdClusterFused dec0 (inv u) (inv v),
          pdRowLocalFused = \u v -> pdRowLocalFused dec0 (inv u) (inv v),
          pdAssocUnpackEdges = [(fwd u, fwd v) | (u, v) <- pdAssocUnpackEdges dec0],
          pdZeroCopyTransposes = [ZeroCopyTranspose (fwd d) (fwd s) p l | ZeroCopyTranspose d s p l <- pdZeroCopyTransposes dec0],
          pdRootDPS = [],
          pdSTHandoffs = [(fwd s, fwd d) | (s, d) <- pdSTHandoffs dec0],
          pdPi = pdPi dec0 . inv,
          pdEvalMult = pdEvalMult dec0 . inv,
          pdChosenTree = transportTree,
          pdChosenLayoutsList = transportLayouts,
          pdSolveTimeMs = 0.0
        }

type CospanSolver = CospanCtx -> Either String Phase1Solution

cospanAlg :: ILPPhase1Config -> FusionGraph -> CospanF Int [Int] CospanSolver -> CospanSolver
cospanAlg cfg fg = \case
  CSLeaf ns -> \ctx ->
    solvePhase1Single cfg (ccCidBase ctx) (restrictFusionGraph fg ns ctx)
  CSParallel _ branchSolvers -> \ctx ->
    let goPar _ [] = pure []
        goPar cb (evalB : rest) = do
          s <- evalB (ctx {ccCidBase = cb})
          (s :) <$> goPar (nextClusterIdBase cb s) rest
     in goPar (ccCidBase ctx) branchSolvers >>= mergePhase1Solutions fg
  CSSeries sepNodes evalL evalR -> \ctx ->
    let sepSet = IS.fromList sepNodes
        assignments = enumerateBoundaryLayouts cfg fg (ccPinnedLayouts ctx) sepNodes
     in chooseBestBoundaryAssignment "CSSeries" assignments $ \sigma -> do
          -- Bug 6 fix: outer pinned layouts take precedence!
          let pin' = IM.union (ccPinnedLayouts ctx) sigma
          solL <- evalL (ctx {ccExtraRoots = IS.union sepSet (ccExtraRoots ctx), ccPinnedLayouts = pin'})
          let cbR = nextClusterIdBase (ccCidBase ctx) solL
          solR <- evalR (ctx {ccCidBase = cbR, ccPromotedInputs = IS.union sepSet (ccPromotedInputs ctx), ccPinnedLayouts = pin'})
          mergePhase1Solutions fg [solL, solR]
  CSRepeat rSpec evalPref evalMid evalSuff -> \ctx ->
    let entryB = rsEntryBoundary rSpec
        exitB = rsExitBoundary rSpec
        lastB = rsLastBoundary rSpec
        invSet = IS.fromList (rsInvariantPorts rSpec)
        portSet = IS.fromList [fgnId n | n <- IM.elems (fgNodes fg), fgnKind n == NKInput]
        portsFor s = IS.fromList [fgeSrc e | e <- fgEdges fg, IS.member (fgeSrc e) portSet, IS.member (fgeDst e) s]
        allFgIds = map fgnId (IM.elems (fgNodes fg))
        assignments = enumerateBoundaryLayouts cfg fg (ccPinnedLayouts ctx) entryB
     in chooseBestBoundaryAssignment "CSRepeat" assignments $ \sigma -> do
          let layVec = [IM.lookup s sigma | s <- entryB]
              pinFrom bs = IM.fromList [(b, l) | (b, Just l) <- zip bs layVec]
              outerPin = ccPinnedLayouts ctx
              outerExtraRoots = ccExtraRoots ctx
              pinPref = IM.union outerPin (pinFrom entryB)
              pinSuff = IM.union outerPin (pinFrom lastB)
              mkRepeatBlockFg cb bSet inB outB =
                let pinB = IM.unions [outerPin, pinFrom inB, pinFrom outB]
                    keep = IS.unions [bSet, IS.fromList inB, invSet, portsFor bSet]
                    nodesList = [v | v <- allFgIds, IS.member v keep]
                    bCtx =
                      CospanCtx
                        { ccCidBase = cb,
                          ccPromotedInputs = IS.unions [IS.fromList inB, invSet, ccPromotedInputs ctx],
                          ccExtraRoots = IS.union (IS.fromList outB) outerExtraRoots,
                          ccPinnedLayouts = pinB
                        }
                 in (bCtx, restrictFusionGraph fg nodesList bCtx, pinB)
          solPref <- evalPref (ctx {ccExtraRoots = IS.unions [IS.fromList entryB, invSet, outerExtraRoots], ccPinnedLayouts = pinPref})
          let cb0 = nextClusterIdBase (ccCidBase ctx) solPref
              canonSet = IS.fromList (rsCanonNodes rSpec)
              (canonCtx, canonFg, pinMid0) = mkRepeatBlockFg cb0 canonSet entryB exitB
              canonInLays = [IM.lookup e pinMid0 | e <- entryB]
              canonOutLays = [IM.lookup e pinMid0 | e <- exitB]
              canonHasOuterRoot = not (IS.null (IS.intersection canonSet outerExtraRoots))
              blockMapsTail = drop 1 (rsBlockMaps rSpec)
              blockNodesTail = drop 1 (rsBlockNodes rSpec)
          midSols <-
            if null blockMapsTail
              then (: []) <$> evalMid canonCtx
              else do
                (solMid0, decMid0) <- solvePhase1SingleDecoded cfg cb0 canonFg
                let transportBlocks _ _ [] = pure []
                    transportBlocks !cb prevOutB ((phi, bNodes) : rest) = do
                      let bSet = IS.fromList bNodes
                          inB = prevOutB
                          outB = [IM.findWithDefault s s phi | s <- exitB]
                          (_, bFg, pinB) = mkRepeatBlockFg cb bSet inB outB
                          pinsMatch =
                            [IM.lookup b pinB | b <- inB] == canonInLays
                              && [IM.lookup b pinB | b <- outB] == canonOutLays
                              && not canonHasOuterRoot
                              && IS.null (IS.intersection bSet outerExtraRoots)
                      solB <-
                        if pinsMatch
                          then case decodePhase1Solution cfg cb bFg (transportPhase1Decoded canonFg bFg phi decMid0) of
                            Right s -> pure s
                            Left _ -> solvePhase1Single cfg cb bFg
                          else solvePhase1Single cfg cb bFg
                      (solB :) <$> transportBlocks (nextClusterIdBase cb solB) outB rest
                solRest <- transportBlocks (nextClusterIdBase cb0 solMid0) exitB (zip blockMapsTail blockNodesTail)
                pure (solMid0 : solRest)
          let cbSuff = foldl' nextClusterIdBase cb0 midSols
          solSuff <-
            evalSuff
              ( ctx
                  { ccCidBase = cbSuff,
                    ccPromotedInputs = IS.unions [IS.fromList lastB, invSet, ccPromotedInputs ctx],
                    ccPinnedLayouts = pinSuff
                  }
              )
          mergePhase1Solutions fg (solPref : midSols <> [solSuff])
