{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}

-- | Structured cospan & coalgebraic Phase-1 solver interpreting a
-- 'CospanTree' in the tropical @(min, +)@ optimization algebra via
-- 'Algebra.GraphDecomp.cataCospan'.
module Janus.Tensor.Compile.ILP.CospanSolve
  ( solvePhase1Fusion,
    fgToDagView,
    restrictFusionGraph,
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
    DagView (..),
    RepeatSpec (..),
    cataCospan,
    decomposeDag,
    defaultDecompConfig,
  )
import Janus.Tensor.Compile.Cluster (clusterId)
import Janus.Tensor.Compile.ILP.EdgePrune
  ( edgeAssocUnpackOk,
    separatorLayoutsFor,
  )
import Janus.Tensor.Compile.ILP.FusionGraph
  ( FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    Phase1Decoded (..),
    Phase1Solution (..),
    anchorsCanCoexist,
    fgComputeReachability,
    fgInEdges,
    fgOutEdges,
    nodeAnchorCap,
    rebuildFusionGraphAdj,
  )
import Janus.Tensor.Compile.ILP.Patterns (isRowLocalEdge, matchPurePermNDNode)
import Janus.Tensor.Compile.ILP.Phase1MILP
  ( solvePhase1Single,
    solvePhase1SingleDecoded,
  )
import Janus.Tensor.Compile.ILP.Reconstruct (decodePhase1Solution)
import Janus.Tensor.Compile.Layout (TensorLayout, rowMajorLayout)
import Janus.Tensor.Compile.Verified (unionDigestAliases)

-- | Solve Phase-1 MILP via HiGHS using structured cospan & periodic-chain
-- decomposition ("Janus.Tensor.Compile.Algebra.GraphDecomp").
solvePhase1Fusion ::
  ILPPhase1Config ->
  FusionGraph ->
  Either String Phase1Solution
solvePhase1Fusion cfg fg =
  let tree = decomposeDag defaultDecompConfig (fgToDagView cfg fg)
   in cataCospan (cospanAlg cfg fg) tree 0 IS.empty IS.empty IM.empty

-- | Merge independent \/ sequential sub-'Phase1Solution's, propagating any
-- conflicting 'DigestAliases' error instead of silently dropping it.
mergePhase1Solutions :: FusionGraph -> [Phase1Solution] -> Either String Phase1Solution
mergePhase1Solutions fg sols = do
  mergedAliases <-
    foldl'
      ( \accE s ->
          accE >>= \a ->
            first (\e -> "mergePhase1Solutions: conflicting digest aliases: " <> show e) (unionDigestAliases (p1Aliases s) a)
      )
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

-- | Enumerate all Cartesian boundary layout assignments for a small separator @S@.
enumerateBoundaryLayouts :: ILPPhase1Config -> FusionGraph -> [Int] -> [IM.IntMap TensorLayout]
enumerateBoundaryLayouts _ _ [] = [IM.empty]
enumerateBoundaryLayouts cfg fg (s : rest) =
  let lays = case separatorLayoutsFor cfg fg True s of
        [] -> [rowMajorLayout (maybe 1 (length . fgnDims) (IM.lookup s (fgNodes fg)))]
        ls -> ls
      restMaps = enumerateBoundaryLayouts cfg fg rest
   in [IM.insert s lay mp | lay <- lays, mp <- restMaps]

-- | Build an abstract 'DagView' from a 'FusionGraph' for structured cospan
-- & coalgebraic decomposition.
fgToDagView :: ILPPhase1Config -> FusionGraph -> DagView
fgToDagView cfg fg =
  let nodeMap = fgNodes fg
      nodes = IM.elems nodeMap
      edges = fgEdges fg
      edgeMap = Map.fromList [((fgeSrc e, fgeDst e), e) | e <- edges]
      inInputsOf =
        foldl'
          ( \m e ->
              case IM.lookup (fgeSrc e) nodeMap of
                Just srcN | fgnKind srcN == NKInput -> IM.insertWith IS.union (fgeDst e) (IS.singleton (fgeSrc e)) m
                _ -> m
          )
          IM.empty
          edges
      nInteriorNodes = length [() | n <- nodes, fgnKind n /= NKInput]
      isHighBwInput pid =
        case IM.lookup pid nodeMap of
          Just p ->
            nInteriorNodes <= 24
              || fgnNumElems p >= 512
              || fgnNumElems p * fgnElemBytes p >= 4096
          Nothing -> False
      horizEligible n =
        fgnKind n `elem` [NKFor, NKReindex, NKScanSeq, NKAssocScan, NKScatter]
          && isNothing (matchPurePermNDNode n)
      coupleNodes a b
        | not (p1EnableHorizontal cfg) = False
        | otherwise =
            case (IM.lookup a nodeMap, IM.lookup b nodeMap) of
              (Just na, Just nb) ->
                horizEligible na
                  && horizEligible nb
                  && fgnDomain na == fgnDomain nb
                  && fgnElemTag na == fgnElemTag nb
                  && fgnHasST na == fgnHasST nb
                  && not (fgnHasReduce na && fgnHasReduce nb)
                  && anchorsCanCoexist (nodeAnchorCap (p1TargetCUDA cfg) na) (nodeAnchorCap (p1TargetCUDA cfg) nb)
                  && let shIns =
                           IS.intersection
                             (IM.findWithDefault IS.empty a inInputsOf)
                             (IM.findWithDefault IS.empty b inInputsOf)
                      in any isHighBwInput (IS.toList shIns)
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
                  directMand =
                    IS.unions
                      [ IS.insert (fgeDst e) (IM.findWithDefault IS.empty (fgeDst e) reachAll)
                        | e <- outs,
                          isStrictMand e
                      ]
                  viaKids =
                    IS.unions
                      [ IM.findWithDefault IS.empty (fgeDst e) acc
                        | e <- outs
                      ]
               in IM.insert nid (IS.union directMand viaKids) acc
         in foldl' step IM.empty (reverse (map fgnId nodes))
      edgeCutBase u v =
        case Map.lookup (u, v) edgeMap of
          Nothing -> True
          Just e ->
            case IM.lookup v nodeMap of
              Just dstN ->
                not (fgeCanInline e)
                  && not (isRowLocalEdge cfg fg e)
                  && not (edgeAssocUnpackOk fg e)
                  && isNothing (matchPurePermNDNode dstN)
                  && fgnKind dstN /= NKRunST
              Nothing -> True
      edgeCutSafe u v =
        edgeCutBase u v
          && case Map.lookup (u, v) edgeMap of
            Nothing -> True
            Just e ->
              not (fgeCanCluster e)
                || IS.member v (IM.findWithDefault IS.empty u strictMandReach)
      edgeRepeatCutSafe u v =
        case Map.lookup (u, v) edgeMap of
          Nothing -> True
          Just e ->
            case IM.lookup v nodeMap of
              Just dstN ->
                not (isRowLocalEdge cfg fg e)
                  && not (edgeAssocUnpackOk fg e)
                  && isNothing (matchPurePermNDNode dstN)
                  && fgnKind dstN /= NKRunST
              Nothing -> True
      -- Forbid multi-output roots (which could otherwise be DPS-eliminated on
      -- the LHS while still referenced by downstream consumers on the RHS!)
      -- and pure transpose nodes from acting as separators.
      nodeSepSafe u =
        case IM.lookup u nodeMap of
          Just n ->
            fgnKind n /= NKInput
              && isNothing (matchPurePermNDNode n)
              && not (IS.member u (fgRootIds fg) && length (fgRootList fg) > 1)
          Nothing -> False
      nodeSigKey n =
        ( ( fgnKind n,
            fgnDomain n,
            fgnNumElems n,
            fgnElemBytes n,
            fgnElemTag n,
            fgnAstSize n
          ),
          ( round (fgnComputeCost n * 100.0) :: Int,
            fgnRegPressure n,
            fgnHasExpensiveOp n,
            fgnHasReduce n,
            fgnHasST n,
            fgnInlinable n
          ),
          ( fgnIsContigView n,
            fgnIsEffectful n,
            fgnIsLoopVariant n,
            fgnIsStatic n,
            fgnLayoutHint n,
            isJust (matchPurePermNDNode n)
          )
        )
      uniqNodeKeys = Set.toAscList (Set.fromList (map nodeSigKey nodes))
      nodeKeyToInt = Map.fromList (zip uniqNodeKeys [0 :: Int ..])
      nodeSigMap = IM.fromList [(fgnId n, nodeKeyToInt Map.! nodeSigKey n) | n <- nodes]
      edgeSigKey e =
        ( fgeCanCluster e,
          fgeCanInline e,
          round (fgeMult e * 100.0) :: Int,
          round (fgeStridePenalty e * 100.0) :: Int,
          fgePrefAxis e,
          fgeRoles e
        )
      uniqEdgeKeys = Set.toAscList (Set.fromList (map edgeSigKey edges))
      edgeKeyToInt = Map.fromList (zip uniqEdgeKeys [0 :: Int ..])
      edgeSigMap = Map.fromList [((fgeSrc e, fgeDst e), edgeKeyToInt Map.! edgeSigKey e) | e <- edges]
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

-- | Restrict a 'FusionGraph' to @keepNodes@, promoting @promotedInputs@ into
-- read-only 'NKInput' boundary ports, adding @extraRoots@ to 'fgRootIds',
-- applying pinned separator layouts, and refreshing cached adjacency maps.
restrictFusionGraph ::
  FusionGraph ->
  [Int] ->
  IS.IntSet ->
  IS.IntSet ->
  IM.IntMap TensorLayout ->
  FusionGraph
restrictFusionGraph fg keepNodes promotedInputs extraRoots pinnedLays =
  let keepSet = IS.fromList keepNodes
      adjustNode nid n =
        let n1 = case IM.lookup nid pinnedLays of
              Just lay -> n {fgnLayoutHint = Just lay}
              Nothing -> n
         in if IS.member nid promotedInputs
              then
                n1
                  { fgnKind = NKInput,
                    fgnInlinable = False,
                    fgnIsEffectful = False,
                    fgnComputeCost = 0.0,
                    fgnExtraScratch = 0
                  }
              else n1
      subNodes = IM.mapWithKey adjustNode (IM.filterWithKey (\k _ -> IS.member k keepSet) (fgNodes fg))
      subEdges =
        [ e
          | e <- fgEdges fg,
            IS.member (fgeSrc e) keepSet,
            IS.member (fgeDst e) keepSet,
            not (IS.member (fgeDst e) promotedInputs)
        ]
      (subOutA, subInA) = rebuildFusionGraphAdj subEdges
      subRoots =
        IS.difference
          (IS.union (IS.intersection (fgRootIds fg) keepSet) (IS.intersection extraRoots keepSet))
          promotedInputs
   in fg
        { fgNodes = subNodes,
          fgEdges = subEdges,
          fgOutAdj = subOutA,
          fgInAdj = subInA,
          fgRootIds = subRoots,
          fgRootList = fgRootList fg
        }

-- | Functorially transport decoded Phase-1 decisions from canonical periodic
-- block @B_0@ to isomorphic block @B_j@ along the verified bijection @phi@.
transportPhase1Decoded ::
  FusionGraph ->
  FusionGraph ->
  IM.IntMap Int ->
  Phase1Decoded ->
  Phase1Decoded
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
      transportTree targetN =
        case IM.lookup (inv (fgnId targetN)) canonNodes of
          Just canonN ->
            case pdChosenTree dec0 canonN of
              Nothing -> case fgnContractTreeCands targetN of (c0 : _) -> Just c0; [] -> Nothing
              Just ctc0 ->
                case elemIndex ctc0 (fgnContractTreeCands canonN) of
                  Just idx | idx < length (fgnContractTreeCands targetN) ->
                    Just (fgnContractTreeCands targetN !! idx)
                  _ -> case fgnContractTreeCands targetN of (c0 : _) -> Just c0; [] -> Nothing
          Nothing -> case fgnContractTreeCands targetN of (c0 : _) -> Just c0; [] -> Nothing
   in dec0
        { pdExec = \nid -> pdExec dec0 (inv nid),
          pdManifest = \nid -> pdManifest dec0 (inv nid),
          pdInlined = \u v -> pdInlined dec0 (inv u) (inv v),
          pdClusterFused = \u v -> pdClusterFused dec0 (inv u) (inv v),
          pdRowLocalFused = \u v -> pdRowLocalFused dec0 (inv u) (inv v),
          pdAssocUnpackEdges = [(fwd u, fwd v) | (u, v) <- pdAssocUnpackEdges dec0],
          pdZeroCopyTransposes = [(fwd nid, fwd srcId, perm, dstLay) | (nid, srcId, perm, dstLay) <- pdZeroCopyTransposes dec0],
          pdRootDPS = [],
          pdSTHandoffs = [(fwd s, fwd d) | (s, d) <- pdSTHandoffs dec0],
          pdPi = \nid -> pdPi dec0 (inv nid),
          pdEvalMult = \nid -> pdEvalMult dec0 (inv nid),
          pdChosenTree = transportTree,
          pdChosenLayoutsList = transportLayouts,
          pdSolveTimeMs = 0.0
        }

type CospanSolver =
  Int ->
  IS.IntSet -> -- promotedInputs
  IS.IntSet -> -- extraRoots
  IM.IntMap TensorLayout -> -- pinnedLayouts
  Either String Phase1Solution

-- | Tropical @(min, +)@ catamorphism algebra over 'CospanF'.
cospanAlg :: ILPPhase1Config -> FusionGraph -> CospanF Int [Int] CospanSolver -> CospanSolver
cospanAlg cfg fg = \case
  CSLeaf ns -> \cidBase promIn extraR pinnedL ->
    let subFg = restrictFusionGraph fg ns promIn extraR pinnedL
     in solvePhase1Single cfg cidBase subFg
  CSParallel _ branchSolvers -> \cidBase promIn extraR pinnedL ->
    let goPar _ [] = pure []
        goPar cb (evalB : rest) = do
          s <- evalB cb promIn extraR pinnedL
          more <- goPar (nextClusterIdBase cb s) rest
          pure (s : more)
     in do
          sols <- goPar cidBase branchSolvers
          mergePhase1Solutions fg sols
  CSSeries sepNodes evalL evalR -> \cidBase promIn extraR pinnedL -> do
    let sepSet = IS.fromList sepNodes
        assignments = enumerateBoundaryLayouts cfg fg sepNodes
        evalOne sigma = do
          let pin' = IM.union sigma pinnedL
          solL <- evalL cidBase promIn (IS.union sepSet extraR) pin'
          let cbR = nextClusterIdBase cidBase solL
          solR <- evalR cbR (IS.union sepSet promIn) extraR pin'
          mergePhase1Solutions fg [solL, solR]
    candSols <- mapM evalOne assignments
    case sortOn p1Objective candSols of
      (best : _) -> pure best
      [] -> Left "solveCospanTree: empty CSSeries boundary layout assignment"
  CSRepeat rSpec evalPref evalMid evalSuff -> \cidBase promIn extraR pinnedL -> do
    let entryB = rsEntryBoundary rSpec
        exitB = rsExitBoundary rSpec
        lastB = rsLastBoundary rSpec
        invSet = IS.fromList (rsInvariantPorts rSpec)
        portSet = IS.fromList [fgnId n | n <- IM.elems (fgNodes fg), fgnKind n == NKInput]
        portsFor s =
          IS.fromList
            [ fgeSrc e
              | e <- fgEdges fg,
                IS.member (fgeSrc e) portSet,
                IS.member (fgeDst e) s
            ]
        allFgIds = map fgnId (IM.elems (fgNodes fg))
        assignments = enumerateBoundaryLayouts cfg fg entryB
        evalOne sigma = do
          let layVec = [IM.lookup s sigma | s <- entryB]
              pinFrom bs = IM.fromList [(b, l) | (b, Just l) <- zip bs layVec]
              pinPref = IM.union (pinFrom entryB) pinnedL
              pinMid0 = IM.unions [pinFrom entryB, pinFrom exitB, pinnedL]
              pinSuff = IM.union (pinFrom lastB) pinnedL
          solPref <- evalPref cidBase promIn (IS.unions [IS.fromList entryB, invSet, extraR]) pinPref
          let cb0 = nextClusterIdBase cidBase solPref
              canonSet = IS.fromList (rsCanonNodes rSpec)
              canonKeep = IS.unions [canonSet, IS.fromList entryB, invSet, portsFor canonSet]
              canonNodesList = [v | v <- allFgIds, IS.member v canonKeep]
              canonPromIn = IS.unions [IS.fromList entryB, invSet, promIn]
              canonExtraR = IS.fromList exitB
              canonFg = restrictFusionGraph fg canonNodesList canonPromIn canonExtraR pinMid0
              blockMapsTail = drop 1 (rsBlockMaps rSpec)
              blockNodesTail = drop 1 (rsBlockNodes rSpec)
          midSols <-
            if null blockMapsTail
              then (: []) <$> evalMid cb0 canonPromIn canonExtraR pinMid0
              else do
                (solMid0, decMid0) <- solvePhase1SingleDecoded cfg cb0 canonFg
                let transportBlocks _ _ [] = pure []
                    transportBlocks !cb prevOutB ((phi, bNodes) : rest) = do
                      let bSet = IS.fromList bNodes
                          inB = prevOutB
                          outB = [IM.findWithDefault s s phi | s <- exitB]
                          bKeep = IS.unions [bSet, IS.fromList inB, invSet, portsFor bSet]
                          bNodesList = [v | v <- allFgIds, IS.member v bKeep]
                          pinB = IM.unions [pinFrom inB, pinFrom outB, pinnedL]
                          bFg =
                            restrictFusionGraph
                              fg
                              bNodesList
                              (IS.unions [IS.fromList inB, invSet, promIn])
                              (IS.fromList outB)
                              pinB
                          decB = transportPhase1Decoded canonFg bFg phi decMid0
                      solB <- case decodePhase1Solution cfg cb bFg decB of
                        Right s -> pure s
                        Left _ -> solvePhase1Single cfg cb bFg
                      more <- transportBlocks (nextClusterIdBase cb solB) outB rest
                      pure (solB : more)
                solRest <- transportBlocks (nextClusterIdBase cb0 solMid0) exitB (zip blockMapsTail blockNodesTail)
                pure (solMid0 : solRest)
          let cbSuff = foldl' nextClusterIdBase cb0 midSols
          solSuff <- evalSuff cbSuff (IS.unions [IS.fromList lastB, invSet, promIn]) extraR pinSuff
          mergePhase1Solutions fg (solPref : midSols <> [solSuff])
    candSols <- mapM evalOne assignments
    case sortOn p1Objective candSols of
      (best : _) -> pure best
      [] -> Left "solveCospanTree: empty CSRepeat boundary layout assignment"
