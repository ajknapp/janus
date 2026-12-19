{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Phase-1 solution decoding, 'FusionAlgebra.validatePartition' verification,
-- and full-DSL Foil-scoped 'FusedCluster' reconstruction.
--
-- Guarantees:
--
-- * Every decoded partition is verified through
--   "Janus.Tensor.Compile.FusionAlgebra.validatePartition" before cluster
--   materialization.
-- * Strictly monotonic cluster ID allocation (no @cid * 100 + k@ collisions).
-- * Zero 'Unsafe.Coerce': @NScan@ step bodies are transported via
--   'Janus.Tensor.Subst.substDualSc'.
-- * Reachability is computed once via 'fgComputeReachability' instead of per
--   anchor cluster.
module Janus.Tensor.Compile.ILP.Reconstruct
  ( decodePhase1Solution,
    reconstructClusters,
  )
where

import Control.Monad.State.Strict (State, gets, modify', runState)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Foreign.Storable (Storable (sizeOf))
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Compile.Algebra.Lattice (Join (..), Lower (..))
import Janus.Tensor.Compile.Cluster
  ( FusedCluster (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeKernelArgPrologue (..),
    SomeSTInit (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    clusterDeps,
    clusterId,
    clusterManifestOutputs,
    clusterRawDeps,
    mkClusterAssocScan,
    mkClusterContractWithSparse,
    mkClusterForWithSparse,
    mkClusterIterate,
    mkClusterKernelPrim,
    mkClusterRunAccum,
    mkClusterRunST,
    mkClusterRunSTMulti,
    mkClusterScanSeq,
    mkClusterScatter,
    mkKernelArgPrologue,
    mkLeafPrologue,
    mkSTInit,
    pruneDeadClusterManifests,
  )
import Janus.Tensor.Compile.DagWalk (withExtendedScope, withSTBlockScope)
import Janus.Tensor.Compile.FusionAlgebra
  ( AnchorCap (..),
    ClusterCap (..),
    ClusterSet (..),
    DAGAdj (..),
    DomainMode (..),
    FusionPartition (..),
    RowLocalCandidate (..),
    capSingletonAnchor,
    capSingletonFor,
    defaultRowLocalBudget,
    materializeAssocScanUnpack,
    materializeRowLocalCluster,
    validatePartition,
  )
import Janus.Tensor.Compile.ILP.Cost (ixIsSimpleVar)
import Janus.Tensor.Compile.ILP.FusionGraph
  ( ContractTreeCandidate (..),
    DomainKey (..),
    FGEdge (..),
    FGNode (..),
    FusionGraph (..),
    ILPPhase1Config (..),
    NodeKind (..),
    Phase1Decoded (..),
    Phase1Solution (..),
    SomeRawNode (..),
    anchorsCanCoexist,
    fgComputeReachability,
    fgInEdges,
    fgnWorkElems,
    isSingletonNodeKind,
    nodeAnchorCap,
  )
import Janus.Tensor.Compile.Layout
  ( layoutIsRowMajor,
    layoutPhysicalSize,
  )
import Janus.Tensor.Compile.Schedule
  ( align64,
    assocScanCPUScratchBytes,
    kernelOutEntries,
    stMultiOutEntries,
  )
import Janus.Tensor.Compile.Verified
  ( digestAliasesToMap,
    insertDigestAliasOrKeep,
    resolveDigestKey,
  )
import Janus.Tensor.Contract.Hypergraph
  ( PlanMetrics (..),
    costModelFromHardware,
    evalTreeMetrics,
    fromContractSpec,
  )
import Janus.Tensor.Custom (KernelPrimSpec (..))
import Janus.Tensor.Foil
  ( Distinct,
    Name,
    S (..),
    Scope,
    VarRole (..),
    emptyScope,
    extendScopeTo,
    nameId,
    nameOf,
    sinkName,
    unsafeFreshBinderIn,
    withFresh,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    HExprArgs (..),
    HNodeArgs (..),
    KernelCall (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    mkAnnotateExpr,
    mkBinOp,
    mkCast,
    mkCmp,
    mkGuardedAffine,
    mkIf,
    mkIRDigest,
    mkImagPart,
    mkIndex,
    mkLet,
    mkMkComplex,
    mkOrd,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkRunSTScalar,
    mkSTMultiCall,
    mkScalarPrim,
    mkScalarVar,
    mkSelect,
    mkUnOp,
    monoidSpecAccBytes,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    sinkClosedNode,
    sinkNode,
    tryCloseNode,
  )
import Janus.Tensor.Index (IxMorph (..), SIx (..), SomeSIx (..), eqSIx, sixEvalSize)
import Janus.Tensor.Subst (substDualSc, substSingleIx, substSingleIxInIx)

-- | Decode a 'Phase1Decoded' decision record into a verified 'Phase1Solution',
-- applying global Root-Slice DPS, N-D zero-copy transpose aliasing,
-- 'EMAssocUnpack', and in-place ST handoffs.
decodePhase1Solution ::
  ILPPhase1Config ->
  Int ->
  FusionGraph ->
  Phase1Decoded ->
  Either String Phase1Solution
decodePhase1Solution cfg cidBase fg dec = do
  let hwCm = costModelFromHardware (p1HardwareProfile cfg)
      chosenContractCtc = pdChosenTree dec
      nodeMap = fgNodes fg
      nodeFlops n =
        case fgnKind n of
          NKInput -> 0.0
          NKContract ->
            case chosenContractCtc n of
              Just ctc -> ctcFlops ctc
              Nothing ->
                case (fgnRaw n, fgnContractTree n) of
                  (SomeRawNode (NContract _ _ spec), Just tr) ->
                    pmFlops (evalTreeMetrics hwCm (fromContractSpec (fgDimEnv fg) spec) tr)
                  _ -> fromIntegral (fgnWorkElems n) * fgnComputeCost n
          _ ->
            let mult = pdEvalMult dec (fgnId n)
             in max 0.0 mult * fromIntegral (fgnWorkElems n) * fgnComputeCost n
  (clusters0, clusterWorkMap) <- reconstructClusters cfg cidBase fg dec chosenContractCtc nodeFlops
  let baseAliases = fgAliases fg
      rootDigs =
        [ resolveDigestKey baseAliases (fgnDigest n)
          | rId <- IS.toList (fgRootIds fg),
            Just n <- [IM.lookup rId nodeMap]
        ]
      outDigSet0 = Set.fromList rootDigs
      -- 1. Apply global Phase-1 Root-Slice Zero-Copy DPS decisions (EMZeroCopyAlias)
      (clustersDPS, outSlices) =
        foldl'
          ( \(cls, slMap) (rId, outIdx, slices) ->
              case IM.lookup rId nodeMap of
                Nothing -> (cls, slMap)
                Just rNode ->
                  let rDig = resolveDigestKey baseAliases (fgnDigest rNode)
                      rEB = fgnElemBytes rNode
                      allDepsOther cid = Set.unions [clusterDeps baseAliases c | c <- cls, clusterId c /= cid]
                   in case [c | c <- cls, [(d, _, _)] <- [clusterManifestOutputs c], resolveDigestKey baseAliases d == rDig] of
                        [cl]
                          | not (Set.member rDig (allDepsOther (clusterId cl))) ->
                              let cls' = filter (\c -> clusterId c /= clusterId cl) cls
                                  slMap' = foldl' (\m (d, off, _) -> Map.insert d (outIdx, off * rEB) m) slMap slices
                               in (cls', slMap')
                        _ -> (cls, slMap)
          )
          (clusters0, Map.empty)
          (pdRootDPS dec)
      directOutDigSet = Set.union outDigSet0 (Map.keysSet outSlices)
      -- 2. Apply global Phase-1 N-D Layout-Matching Zero-Copy Transpose decisions
      baseAliasPairs = Map.toList (digestAliasesToMap baseAliases)
      (aliasesTr, clustersTr, zcTrLayoutEntries) =
        foldl'
          ( \(al, cls, zLays) (dstId, srcId, _, dstLay) ->
              case (IM.lookup dstId nodeMap, IM.lookup srcId nodeMap) of
                (Just dstN, Just srcN) ->
                  let dstRawD = fgnDigest dstN
                      dstD = resolveDigestKey al dstRawD
                      srcD = resolveDigestKey al (fgnDigest srcN)
                   in if Set.member dstD directOutDigSet
                        then (al, cls, zLays)
                        else case [c | c <- cls, [(d, _, _)] <- [clusterManifestOutputs c], resolveDigestKey al d == dstD] of
                          [cl] ->
                            let al' = insertDigestAliasOrKeep dstD srcD al
                                cls' = filter (\c -> clusterId c /= clusterId cl) cls
                                dstDims = fgnDims dstN
                                extraDigs =
                                  [ k
                                    | (k, _) <- baseAliasPairs,
                                      resolveDigestKey baseAliases k == dstD
                                  ]
                                newEntries =
                                  [(dKey, dstDims, dstLay) | dKey <- dstD : dstRawD : extraDigs]
                             in (al', cls', newEntries <> zLays)
                          _ -> (al, cls, zLays)
                _ -> (al, cls, zLays)
          )
          (baseAliases, clustersDPS, [])
          (pdZeroCopyTransposes dec)
      -- 3. Apply global Phase-1 AssocScan + Unpack decisions (EMAssocUnpack)
      clustersAU =
        foldl'
          ( \cls (uId, vId) ->
              case (IM.lookup uId nodeMap, IM.lookup vId nodeMap) of
                (Just uNode, Just vNode) ->
                  let uDig = resolveDigestKey aliasesTr (fgnDigest uNode)
                      vDig = resolveDigestKey aliasesTr (fgnDigest vNode)
                   in case ( [c | c <- cls, any (\(d, _, _) -> resolveDigestKey aliasesTr d == uDig) (clusterManifestOutputs c)],
                             [c | c <- cls, any (\(d, _, _) -> resolveDigestKey aliasesTr d == vDig) (clusterManifestOutputs c)]
                           ) of
                        ([clU], [clV])
                          | clusterId clU /= clusterId clV ->
                              let otherReads =
                                    Set.union
                                      directOutDigSet
                                      (Set.unions [clusterRawDeps aliasesTr c | c <- cls, clusterId c /= clusterId clU && clusterId c /= clusterId clV])
                               in case materializeAssocScanUnpack aliasesTr otherReads clU clV of
                                    Just fused ->
                                      map (\c -> if clusterId c == clusterId clU then fused else c) (filter (\c -> clusterId c /= clusterId clV) cls)
                                    Nothing -> cls
                        _ -> cls
                _ -> cls
          )
          clustersTr
          (pdAssocUnpackEdges dec)
      -- 4. Apply global Phase-1 In-Place ST Handoff decisions (EMZeroCopyAlias)
      manifestSizeAU =
        Map.fromList
          [ (resolveDigestKey aliasesTr d, (nEl, eB))
            | cl <- clustersAU,
              (d, nEl, eB) <- clusterManifestOutputs cl
          ]
      consumerCountsAU =
        foldl'
          (\m cl -> foldl' (\acc d -> Map.insertWith (+) d (1 :: Int) acc) m (Set.toList (clusterDeps aliasesTr cl)))
          Map.empty
          clustersAU
      aliasesFinal =
        foldl'
          ( \al (srcId, dstId) ->
              case (IM.lookup srcId nodeMap, IM.lookup dstId nodeMap) of
                (Just srcN, Just dstN) ->
                  let srcD = resolveDigestKey al (fgnDigest srcN)
                      dstD = resolveDigestKey al (fgnDigest dstN)
                      mSrcSz = Map.lookup srcD manifestSizeAU
                      mDstSz = Map.lookup dstD manifestSizeAU
                   in if srcD == dstD
                        || Set.member srcD directOutDigSet
                        || Set.member dstD directOutDigSet
                        || isNothing mSrcSz
                        || mSrcSz /= mDstSz
                        || Map.lookup srcD consumerCountsAU /= Just 1
                        then al
                        else insertDigestAliasOrKeep srcD dstD al
                _ -> al
          )
          aliasesTr
          (pdSTHandoffs dec)
      clusters = pruneDeadClusterManifests aliasesFinal directOutDigSet clustersAU
      written = Set.fromList [resolveDigestKey aliasesFinal d | cl <- clusters, (d, _, _) <- clusterManifestOutputs cl]
      needed = Set.unions [clusterDeps aliasesFinal cl | cl <- clusters]
      missing = Set.difference needed written
      chosenLayoutsList =
        [ (resolveDigestKey aliasesFinal d, ds, l)
          | (d, ds, l) <- pdChosenLayoutsList dec,
            Set.member (resolveDigestKey aliasesFinal d) written
        ]
      zcTrLayoutsFiltered =
        [ (d, ds, l)
          | (d, ds, l) <- zcTrLayoutEntries,
            Set.member (resolveDigestKey aliasesFinal d) written
        ]
      chosenLayouts =
        Map.union
          (Map.fromList [(d, l) | (d, _, l) <- zcTrLayoutsFiltered])
          (Map.fromList [(d, l) | (d, _, l) <- chosenLayoutsList])
      chosenDims =
        Map.union
          (Map.fromList [(d, ds) | (d, ds, _) <- zcTrLayoutsFiltered])
          (Map.fromList [(d, ds) | (d, ds, _) <- chosenLayoutsList])
      customCanonicalElems d =
        let d' = resolveDigestKey aliasesFinal d
         in case (Map.lookup d' chosenLayouts, Map.lookup d' chosenDims) of
              (Just lay, Just ds) | not (layoutIsRowMajor (length ds) lay) -> Just (product ds)
              _ -> Nothing
      argsStageBytes :: IM.IntMap SomeKernelArgPrologue -> Int -> HNodeArgs VoidS specs -> Int
      argsStageBytes _ _ HNNil = 0
      argsStageBytes argProls idx (HNCons (argN :: RawNode VoidS sh b) rest) =
        let b =
              if IM.member idx argProls
                then 0
                else maybe 0 (\nEl -> align64 (nEl * sizeOf (undefined :: b))) (customCanonicalElems (rawNodeDigest argN))
         in b + argsStageBytes argProls (idx + 1) rest
      patchKernelPrimScratch = \case
        ClusterKernelPrim cid callD call outs argProls baseExtra ->
          let outB = sum [maybe 0 (\outN -> align64 (outN * eb)) (customCanonicalElems d) | (d, _, eb) <- outs]
              inB = argsStageBytes argProls 0 (kcArgs call)
           in mkClusterKernelPrim cid callD call outs argProls (baseExtra + outB + inB)
        cl -> cl
      clustersPatched = map patchKernelPrimScratch clusters
      estTotalFlops = sum (map nodeFlops (IM.elems (fgNodes fg)))
      physBytesOf n =
        let d = resolveDigestKey aliasesFinal (fgnDigest n)
            nEl = case (Map.lookup d chosenLayouts, Map.lookup d chosenDims) of
              (Just lay, Just ds) -> layoutPhysicalSize ds lay
              _ -> fgnNumElems n
         in fromIntegral (nEl * fgnElemBytes n) :: Double
      writeBytes =
        sum
          [ physBytesOf n
            | n <- IM.elems (fgNodes fg),
              fgnKind n /= NKInput,
              pdManifest dec (fgnId n)
          ]
      readBytes =
        sum
          [ case (IM.lookup (fgeSrc e) nodeMap, IM.lookup (fgeDst e) nodeMap) of
              (Just srcN, Just dstN) ->
                let inlined = pdInlined dec (fgeSrc e) (fgeDst e)
                    fused = pdClusterFused dec (fgeSrc e) (fgeDst e) || pdRowLocalFused dec (fgeSrc e) (fgeDst e)
                    dstExec = pdExec dec (fgeDst e)
                 in if dstExec && not inlined && not fused
                      then
                        fromIntegral (fgnElemBytes srcN)
                          * min
                            (fromIntegral (fgnNumElems srcN) * 4.0)
                            (fromIntegral (fgnWorkElems dstN) * fgeMult e)
                      else 0.0
              _ -> 0.0
            | e <- fgEdges fg
          ]
      estMemBytes = writeBytes + readBytes
  if Set.null missing
    then
      pure
        Phase1Solution
          { p1Clusters = clustersPatched,
            p1ClusterWork = clusterWorkMap,
            p1Layouts = chosenLayouts,
            p1LayoutDims = chosenDims,
            p1Aliases = aliasesFinal,
            p1OutputSlices = outSlices,
            p1Objective = pdObjective dec,
            p1NumInlined = pdNumInlined dec,
            p1NumFused = pdNumFused dec,
            p1SolveTimeMs = pdSolveTimeMs dec,
            p1MipGap = pdMipGap dec,
            p1NumCols = pdNumCols dec,
            p1NumRows = pdNumRows dec,
            p1IsOptimal = pdIsOptimal dec,
            p1EstTotalFlops = estTotalFlops,
            p1EstMemoryBytes = estMemBytes
          }
    else
      Left ("solvePhase1Fusion: unmaterialized cluster dependencies " <> show (Set.toList missing))

-- | Validate the decoded partition through 'FusionAlgebra.validatePartition'
-- and reconstruct executable, CSE-canonicalized 'FusedCluster's with strictly
-- monotonic cluster IDs.
reconstructClusters ::
  ILPPhase1Config ->
  Int ->
  FusionGraph ->
  Phase1Decoded ->
  (FGNode -> Maybe ContractTreeCandidate) ->
  (FGNode -> Double) ->
  Either String ([FusedCluster], IM.IntMap Double)
reconstructClusters cfg cidBase fg dec chosenContractCtc nodeFlops = do
  let nodeMap = fgNodes fg
      executedIds =
        [ fgnId n
          | n <- IM.elems nodeMap,
            fgnKind n /= NKInput,
            pdExec dec (fgnId n)
        ]
      executedSet = IS.fromList executedIds
      isManifest nid = pdManifest dec nid || IS.member nid splitForceManIds
      isInlined = pdInlined dec
      isClusterFused = pdClusterFused dec
      isRowLocalFused = pdRowLocalFused dec
      piOf = pdPi dec
      aliases = fgAliases fg
      resolveAliasDig = resolveDigestKey aliases
      digestMap = Map.fromList [(fgnDigest n, n) | n <- IM.elems nodeMap]
      lookupByDigest d = Map.lookup (resolveAliasDig d) digestMap
      rootOutDigs =
        Set.fromList
          [ resolveAliasDig (fgnDigest n)
            | rId <- IS.toList (fgRootIds fg),
              Just n <- [IM.lookup rId nodeMap]
          ]
      -- Compute reachability ONCE (instead of per anchor cluster!).
      cachedReach = fgComputeReachability fg

      byDom =
        Map.fromListWith
          (++)
          [ (fgnDomain n, [nid])
            | nid <- executedIds,
              Just n <- [IM.lookup nid nodeMap]
          ]

      rawGroups0 :: [(Double, Bool, [Int])]
      rawGroups0 =
        sortOn (\(p, _, c) -> (p, c)) $
          concat
            [ [ let hasRL = any (\u -> any (\v -> u < v && isRowLocalFused u v) comp) comp
                 in (minimum (map piOf comp), hasRL, sort comp)
                | comp <- splitComponents (sort grp)
              ]
              | grp <- Map.elems byDom
            ]

      -- Effective dataflow edges among executed nodes (transitively bridging
      -- any pull-inlined intermediate nodes).
      execPredsOf :: Int -> IS.IntSet
      execPredsOf startDst = go IS.empty [startDst]
        where
          go !vis [] = vis
          go !vis (cur : qs) =
            let (directExec, inlSrcs) =
                  foldl'
                    ( \(exA, inlA) e ->
                        let u = fgeSrc e
                         in if isInlined u cur
                              then (exA, u : inlA)
                              else
                                if IS.member u executedSet
                                  then (IS.insert u exA, inlA)
                                  else (exA, inlA)
                    )
                    (vis, [])
                    (fgInEdges fg cur)
             in go directExec (inlSrcs <> qs)

      execDag :: DAGAdj
      execDag =
        DAGAdj
          { daNodes = executedSet,
            daEdges =
              [ (p, v)
                | v <- executedIds,
                  p <- IS.toList (execPredsOf v),
                  p /= v
              ]
          }

      -- Build FusionAlgebra ClusterCap for each executed node and validate
      -- the partition via FusionAlgebra.validatePartition!
      nodeCapOf :: Int -> ClusterCap
      nodeCapOf nid =
        case IM.lookup nid nodeMap of
          Nothing -> lowerBound
          Just n ->
            let domDig = mkIRDigest "DomainKey" [dkShapeDigest (fgnDomain n)] []
                anc = nodeAnchorCap (p1TargetCUDA cfg) n
             in case anc of
                  AncNone -> capSingletonFor domDig
                  _ -> capSingletonAnchor (DomShape domDig) anc

      mkPartFromGroups :: [(Double, Bool, [Int])] -> FusionPartition
      mkPartFromGroups grps =
        FusionPartition
          { fpClusters =
              IM.fromList
                [ ( minimum comp,
                    ClusterSet
                      (IS.fromList comp)
                      (foldl' (\acc nid -> acc \/ nodeCapOf nid) (lowerBound {ccRowLocalBudget = defaultRowLocalBudget}) comp)
                  )
                  | (_, _, comp) <- grps,
                    not (null comp)
                ],
            fpEdgeModes = Map.empty
          }

      -- Belt-and-suspenders: if a tight node-cap cutoff ever produced a
      -- non-convex component, split to singletons and verify via validatePartition.
      rawGroups =
        case validatePartition execDag (mkPartFromGroups rawGroups0) of
          Right _ -> rawGroups0
          Left _ ->
            sortOn (\(p, _, c) -> (p, c)) [(piOf nid, False, [nid]) | nid <- executedIds]

      splitComponents :: [Int] -> [[Int]]
      splitComponents [] = []
      splitComponents xs =
        let xSet = IS.fromList xs
            (singles, mergeable) =
              foldr
                ( \nid (ss, ms) ->
                    if maybe True (isSingletonNodeKind . fgnKind) (IM.lookup nid nodeMap)
                      then ([nid] : ss, ms)
                      else (ss, nid : ms)
                )
                ([], [])
                xs
            adj u =
              [ v
                | v <- mergeable,
                  v /= u,
                  IS.member v xSet,
                  isClusterFused u v || isRowLocalFused u v
              ]
            bfs vis [] = ([], vis)
            bfs vis (q : qs)
              | IS.member q vis = bfs vis qs
              | otherwise =
                  let vis' = IS.insert q vis
                      nbrs = filter (`IS.notMember` vis') (adj q)
                      (rest, vis'') = bfs vis' (qs <> nbrs)
                   in (q : rest, vis'')
            go _ [] = []
            go vis (u : us)
              | IS.member u vis = go vis us
              | otherwise =
                  let (comp, vis') = bfs vis [u]
                      ancs =
                        [ (nid, ac)
                          | nid <- sort comp,
                            Just nd <- [IM.lookup nid nodeMap],
                            let ac = nodeAnchorCap (p1TargetCUDA cfg) nd,
                            ac /= AncNone
                        ]
                      hasConflict =
                        any
                          (\((a1, ac1), (a2, ac2)) -> a1 < a2 && not (anchorsCanCoexist ac1 ac2))
                          [(x, y) | x <- ancs, y <- ancs]
                      splitC = if hasConflict then [[nid] | nid <- sort comp] else [comp]
                   in splitC <> go vis' us
         in singles <> go IS.empty mergeable

      splitForceManIds :: IS.IntSet
      splitForceManIds =
        IS.fromList
          [ fgeSrc e
            | (_, _, comp) <- rawGroups,
              let cSet = IS.fromList comp,
              e <- fgEdges fg,
              IS.member (fgeSrc e) cSet,
              not (IS.member (fgeDst e) cSet),
              not (isInlined (fgeSrc e) (fgeDst e))
          ]

      splitRegStages :: [Int] -> [[Int]]
      splitRegStages xs =
        let xSet = IS.fromList xs
            adj u = [v | v <- xs, v /= u, IS.member v xSet, isClusterFused u v]
            bfs vis [] = ([], vis)
            bfs vis (q : qs)
              | IS.member q vis = bfs vis qs
              | otherwise =
                  let vis' = IS.insert q vis
                      nbrs = filter (`IS.notMember` vis') (adj q)
                      (rest, vis'') = bfs vis' (qs <> nbrs)
                   in (q : rest, vis'')
            go _ [] = []
            go vis (u : us)
              | IS.member u vis = go vis us
              | otherwise =
                  let (comp, vis') = bfs vis [u]
                   in sort comp : go vis' us
         in sortOn (\c -> case c of (x : _) -> x; [] -> maxBound) (go IS.empty xs)

      freshBase = fgMaxVarId fg + 100

      -- Capture-avoiding, Foil-scoped expression & index rewriter
      rewriteIx ::
        forall m k.
        (Distinct m) =>
        Scope m ->
        Int ->
        Maybe Int ->
        IM.IntMap (Name ScR m) ->
        RawIx m k ->
        RawIx m k
      rewriteIx sc dstId mLV regMap = \case
        RIxPair a b -> RIxPair (rewriteIx sc dstId mLV regMap a) (rewriteIx sc dstId mLV regMap b)
        RIxFst p -> RIxFst (rewriteIx sc dstId mLV regMap p)
        RIxSnd p -> RIxSnd (rewriteIx sc dstId mLV regMap p)
        RIxInL sb a -> RIxInL sb (rewriteIx sc dstId mLV regMap a)
        RIxInR sa b -> RIxInR sa (rewriteIx sc dstId mLV regMap b)
        RIxTag p a -> RIxTag p (rewriteIx sc dstId mLV regMap a)
        RIxUntag a -> RIxUntag (rewriteIx sc dstId mLV regMap a)
        RIxApplyIso iso a -> RIxApplyIso iso (rewriteIx sc dstId mLV regMap a)
        RIxApplyPrism pr a -> RIxApplyPrism pr (rewriteIx sc dstId mLV regMap a)
        RIxFromOrd s e -> RIxFromOrd s (rewriteExpr sc dstId mLV regMap e)
        other -> other

      rewriteExpr ::
        forall m b.
        (Distinct m, TensorScalar b) =>
        Scope m ->
        Int ->
        Maybe Int ->
        IM.IntMap (Name ScR m) ->
        RawExpr m b ->
        RawExpr m b
      rewriteExpr sc0 dstId mLoopVar regMap0 = go sc0 mLoopVar regMap0
        where
          go :: forall n c. (Distinct n, TensorScalar c) => Scope n -> Maybe Int -> IM.IntMap (Name ScR n) -> RawExpr n c -> RawExpr n c
          go sc mLV regMap = \case
            e@(ELit {}) -> e
            e@(EScalarVar {}) -> e
            EOrd _ ix -> mkOrd (rewriteIx sc dstId mLV regMap ix)
            e@(EShapeSize {}) -> e
            EUnOp _ op x -> mkUnOp op (go sc mLV regMap x)
            EBinOp _ op x y -> mkBinOp op (go sc mLV regMap x) (go sc mLV regMap y)
            ECmp _ op x y -> mkCmp op (go sc mLV regMap x) (go sc mLV regMap y)
            ESelect _ c t f -> mkSelect (go sc mLV regMap c) (go sc mLV regMap t) (go sc mLV regMap f)
            EIf _ c t f -> mkIf (go sc mLV regMap c) (go sc mLV regMap t) (go sc mLV regMap f)
            ELet _ b rhs body ->
              let rhs' = go sc mLV regMap rhs
                  body' = withExtendedScope sc b $ \sc' -> go sc' mLV (IM.map sinkName regMap) body
               in mkLet b rhs' body'
            ECast _ x -> mkCast (go sc mLV regMap x)
            ERealPart _ x -> mkRealPart (go sc mLV regMap x)
            EImagPart _ x -> mkImagPart (go sc mLV regMap x)
            EMkComplex _ r im -> mkMkComplex (go sc mLV regMap r) (go sc mLV regMap im)
            EIndex _ (rawN :: RawNode n j c) ix ->
              let ix' = rewriteIx sc dstId mLV regMap ix
                  dig = resolveAliasDig (rawNodeDigest rawN)
               in case lookupByDigest dig of
                    Nothing -> mkIndex rawN ix'
                    Just srcN ->
                      let srcId = fgnId srcN
                       in case (IM.lookup srcId regMap, mLV) of
                            (Just sVar, Just lv)
                              | (case rawNodeShape rawN of SIxUnit -> True; _ -> False) || ixIsSimpleVar lv ix' ->
                                  mkScalarVar @c sVar (Text.pack ("fused_" <> show srcId))
                            _ ->
                              if isInlined srcId dstId
                                then inlineNodeAt sc mLV regMap srcN ix'
                                else mkIndex rawN ix'
            EReduce _ m s b body ->
              withExtendedScope sc b $ \sc' ->
                mkReduce m s b (go sc' Nothing (IM.map sinkName regMap) body)
            EScalarPrim _ spec args -> mkScalarPrim spec (goHArgs sc mLV regMap args)
            EAnnotate _ attrs e -> mkAnnotateExpr attrs (go sc mLV regMap e)
            e@(EReadSTRef {}) -> e
            EReadMTab _ tid s ix -> mkReadMTab tid s (rewriteIx sc dstId mLV regMap ix)
            ERunSTScalar _ (STProgram stms (RawExprS res)) ->
              withSTBlockScope sc stms $ \scL ->
                let regL = IM.map sinkName regMap
                    (stms', _) = rewriteSTProgramWith False scL dstId regL stms
                 in mkRunSTScalar (STProgram stms' (RawExprS (go scL Nothing regL res)))
            EGuardedAffine _ aff ix b body ->
              let ix' = rewriteIx sc dstId mLV regMap ix
                  body' = withExtendedScope sc b $ \sc' -> go sc' Nothing (IM.map sinkName regMap) body
               in mkGuardedAffine aff ix' b body'

          goHArgs :: forall n ts. (Distinct n) => Scope n -> Maybe Int -> IM.IntMap (Name ScR n) -> HExprArgs n ts -> HExprArgs n ts
          goHArgs _ _ _ HANil = HANil
          goHArgs sc mLV regMap (HACons e rest) = HACons (go sc mLV regMap e) (goHArgs sc mLV regMap rest)

          inlineNodeAt :: forall n j c. (Distinct n, TensorScalar c) => Scope n -> Maybe Int -> IM.IntMap (Name ScR n) -> FGNode -> RawIx n j -> RawExpr n c
          inlineNodeAt sc mLV regMap srcN ix' =
            case fgnRaw srcN of
              SomeRawNode (rawSrc0 :: RawNode VoidS k d) ->
                case eqT @c @d of
                  Nothing -> error "reconstructClusters: scalar type mismatch during inlining"
                  Just Refl ->
                    let rawSrc = sinkClosedNode rawSrc0 :: RawNode n k c
                     in case rawSrc of
                          NFor _ sh b body ->
                            let replIx = case eqSIx (rawIxShape ix') sh of
                                  Just Refl -> ix'
                                  Nothing -> RIxFromOrd sh (mkOrd ix')
                                substBody = substSingleIx sc b replIx body
                             in rewriteExpr sc (fgnId srcN) mLV regMap substBody
                          NReindex _ morph inner ->
                            let ixForRe = case eqSIx (rawIxShape ix') (rawNodeShape rawSrc) of
                                  Just Refl -> ix'
                                  Nothing -> RIxFromOrd (rawNodeShape rawSrc) (mkOrd ix')
                             in case morph of
                                  MorphIso iso ->
                                    rewriteExpr sc (fgnId srcN) mLV regMap (mkIndex inner (RIxApplyIso iso ixForRe))
                                  MorphPrism pr ->
                                    rewriteExpr sc (fgnId srcN) mLV regMap (mkIndex inner (RIxApplyPrism pr ixForRe))
                                  MorphAffine aff ->
                                    withFresh sc $ \bDv scDv ->
                                      let dstSh = rawNodeShape inner
                                          innerIdxExpr = mkIndex (sinkNode inner) (RIxVar (nameOf bDv) dstSh)
                                          innerRewritten = rewriteExpr scDv (fgnId srcN) Nothing IM.empty innerIdxExpr
                                       in mkGuardedAffine aff ixForRe bDv innerRewritten
                          _ ->
                            let ixForN = case eqSIx (rawIxShape ix') (rawNodeShape rawSrc) of
                                  Just Refl -> ix'
                                  Nothing -> RIxFromOrd (rawNodeShape rawSrc) (mkOrd ix')
                             in mkIndex rawSrc ixForN

      rewriteAccStmt :: forall m k b. (Distinct m, TensorScalar b) => Scope m -> Int -> AccumStmt m k b -> AccumStmt m k b
      rewriteAccStmt sc nid = \case
        AccumWrite ix e -> AccumWrite (rewriteIx sc nid Nothing IM.empty ix) (rewriteExpr sc nid Nothing IM.empty e)
        AccumParFor sh b body ->
          withExtendedScope sc b $ \sc' ->
            AccumParFor sh b (map (rewriteAccStmt sc' nid) body)
        AccumWhen c body -> AccumWhen (rewriteExpr sc nid Nothing IM.empty c) (map (rewriteAccStmt sc nid) body)

      -- Unified ST statement rewriter (used for both top-level NRunST / NRunSTOut
      -- with MTab init inlining AND nested ERunSTScalar with register forwarding).
      rewriteSTProgramWith ::
        forall m.
        (Distinct m) =>
        Bool -> -- collect STNewMTab inline initializers
        Scope m ->
        Int ->
        IM.IntMap (Name ScR m) ->
        [STStmt m] ->
        ([STStmt m], IM.IntMap SomeSTInit)
      rewriteSTProgramWith collectInits sc aid regMap stms =
        let pairs = map go stms
         in (map fst pairs, IM.unions (map snd pairs))
        where
          rwSlice :: forall c. STMTabSlice m c -> STMTabSlice m c
          rwSlice s =
            STMTabSlice
              (smsTabId s)
              (rewriteExpr sc aid Nothing regMap (smsRowOff s))
              (rewriteExpr sc aid Nothing regMap (smsColOff s))
              (rewriteExpr sc aid Nothing regMap (smsRows s))
              (rewriteExpr sc aid Nothing regMap (smsCols s))
              (rewriteExpr sc aid Nothing regMap (smsRowStride s))
              (smsOp s)
          go = \case
            STNewRef r e -> (STNewRef r (rewriteExpr sc aid Nothing regMap e), IM.empty)
            STWriteRef r e -> (STWriteRef r (rewriteExpr sc aid Nothing regMap e), IM.empty)
            s@(STNewMTab tid mSh initN)
              | collectInits ->
                  case lookupByDigest (rawNodeDigest initN) of
                    Just srcN
                      | isInlined (fgnId srcN) aid ->
                          case tryCloseNode initN of
                            Just closedInit ->
                              extendScopeTo emptyScope freshBase $ \(scI :: Scope lI) ->
                                let (lv, scI1) = unsafeFreshBinderIn scI
                                    e' = rewriteExpr scI1 aid Nothing IM.empty (mkIndex (sinkClosedNode closedInit) (RIxVar lv mSh))
                                 in (s, IM.singleton (nameId tid) (mkSTInit scI1 mSh lv e'))
                            Nothing -> (s, IM.empty)
                    _ -> (s, IM.empty)
              | otherwise -> (s, IM.empty)
            STWriteMTab t s ix e -> (STWriteMTab t s (rewriteIx sc aid Nothing regMap ix) (rewriteExpr sc aid Nothing regMap e), IM.empty)
            STAtomicAddMTab t s ix e -> (STAtomicAddMTab t s (rewriteIx sc aid Nothing regMap ix) (rewriteExpr sc aid Nothing regMap e), IM.empty)
            STFor s b body ->
              withExtendedScope sc b $ \sc' ->
                let (b', m) = rewriteSTProgramWith collectInits sc' aid (IM.map sinkName regMap) body
                 in (STFor s b b', m)
            STWhile c body ->
              let (b', m) = rewriteSTProgramWith collectInits sc aid regMap body
               in (STWhile (rewriteExpr sc aid Nothing regMap c) b', m)
            STWhen c body ->
              let (b', m) = rewriteSTProgramWith collectInits sc aid regMap body
               in (STWhen (rewriteExpr sc aid Nothing regMap c) b', m)
            STParFor s b body ->
              withExtendedScope sc b $ \sc' ->
                let (b', m) = rewriteSTProgramWith collectInits sc' aid (IM.map sinkName regMap) body
                 in (STParFor s b b', m)
            STReduce m s b body rid ->
              withExtendedScope sc b $ \sc' ->
                (STReduce m s b (rewriteExpr sc' aid Nothing (IM.map sinkName regMap) body) rid, IM.empty)
            STContractUpdate sr mode sA sB sC tri ->
              (STContractUpdate sr mode (rwSlice sA) (rwSlice sB) (rwSlice sC) tri, IM.empty)

      buildBinding ::
        forall l dom.
        (Distinct l) =>
        SIx dom ->
        Name IxR l ->
        IM.IntMap (Name ScR l) ->
        Int ->
        State (Scope l) (SomeClusterBinding l, IM.IntMap (Name ScR l))
      buildBinding loopSh loopVar regMap nid = do
        sc0 <- gets id
        let (sVar, sc1) = unsafeFreshBinderIn sc0
        modify' (const sc1)
        let n = nodeMap IM.! nid
            regMap' = IM.insert nid sVar regMap
            man = isManifest nid
            nEl = fgnNumElems n
            eB = fgnElemBytes n
            dig = fgnDigest n
            ixV = RIxVar loopVar loopSh
        case fgnRaw n of
          SomeRawNode (rawN0 :: RawNode VoidS k a) ->
            case sinkClosedNode rawN0 :: RawNode l k a of
              NFor _ sh b body ->
                let replIx = case eqSIx loopSh sh of
                      Just Refl -> ixV
                      Nothing -> RIxFromOrd sh (mkOrd ixV)
                    bodyAtLoop = substSingleIx sc1 b replIx body
                    body' = rewriteExpr sc1 nid (Just (nameId loopVar)) regMap bodyAtLoop
                 in pure (SomeClusterBinding dig sVar man nEl eB body', regMap')
              re@(NReindex _ morph inner) ->
                let ixForRe = case eqSIx loopSh (rawNodeShape re) of
                      Just Refl -> ixV
                      Nothing -> RIxFromOrd (rawNodeShape re) (mkOrd ixV)
                    expr' = case morph of
                      MorphIso iso ->
                        rewriteExpr sc1 nid (Just (nameId loopVar)) regMap (mkIndex inner (RIxApplyIso iso ixForRe))
                      MorphPrism pr ->
                        rewriteExpr sc1 nid (Just (nameId loopVar)) regMap (mkIndex inner (RIxApplyPrism pr ixForRe))
                      MorphAffine aff ->
                        withFresh sc1 $ \bDv scDv ->
                          let innerE = rewriteExpr scDv nid Nothing (IM.map sinkName regMap) (mkIndex (sinkNode inner) (RIxVar (nameOf bDv) (rawNodeShape inner)))
                           in mkGuardedAffine aff ixForRe bDv innerE
                 in pure (SomeClusterBinding dig sVar man nEl eB expr', regMap')
              _ -> error "reconstructClusters.buildBinding: unexpected non-For/Reindex node"

      buildBindingsSeq ::
        forall l dom.
        (Distinct l) =>
        SIx dom ->
        Name IxR l ->
        IM.IntMap (Name ScR l) ->
        [Int] ->
        State (Scope l) ([SomeClusterBinding l], IM.IntMap (Name ScR l))
      buildBindingsSeq _ _ regMap [] = pure ([], regMap)
      buildBindingsSeq loopSh loopVar regMap (nid : rest) = do
        (b, reg1) <- buildBinding loopSh loopVar regMap nid
        (bs, reg2) <- buildBindingsSeq loopSh loopVar reg1 rest
        pure (b : bs, reg2)

      splitPrePost :: [Int] -> [Int] -> ([Int], [Int])
      splitPrePost anchorIds comp =
        let ancSet = IS.fromList anchorIds
            isPost nid = any (\a -> IS.member nid (IM.findWithDefault IS.empty a cachedReach)) anchorIds
            others = filter (`IS.notMember` ancSet) comp
         in (filter (not . isPost) others, filter isPost others)

      allocCid :: State Int Int
      allocCid = do
        c <- gets id
        modify' (+ 1)
        pure c

      buildClusterM :: Bool -> [Int] -> State Int (Either String [FusedCluster])
      buildClusterM isRL comp = do
        let compNodes = [nd | nid <- comp, Just nd <- [IM.lookup nid nodeMap]]
            anchors = filter (\n -> nodeAnchorCap (p1TargetCUDA cfg) n /= AncNone) compNodes
        if isRL && null anchors
          then buildRowLocalGroupM comp
          else case anchors of
            [] ->
              case compNodes of
                [n] | fgnKind n == NKRunAccum ->
                  case fgnRaw n of
                    SomeRawNode (NRunAccum _ cm sh (AccumProgram stms)) -> do
                      cid <- allocCid
                      let stms' = map (rewriteAccStmt emptyScope (fgnId n)) stms
                      pure (Right [mkClusterRunAccum cid (fgnDigest n) cm sh (fgnNumElems n) (fgnElemBytes n) (AccumProgram stms')])
                    _ -> pure (Left "reconstructClusters: expected NRunAccum")
                [n] | fgnKind n == NKRunSTMulti ->
                  case fgnRaw n of
                    SomeRawNode (NRunSTOut _ call@(STMultiCall _ stms outsSpec) _) -> do
                      cid <- allocCid
                      pure $ Right $
                        withSTBlockScope emptyScope stms $ \scL ->
                          let (stms', initsMap) = rewriteSTProgramWith True scL (fgnId n) IM.empty stms
                              outs = stMultiOutEntries (fgDimEnv fg) call
                              call' = mkSTMultiCall stms' outsSpec
                           in [mkClusterRunSTMulti cid (smcDigest call) call' outs initsMap (fgnExtraScratch n)]
                    _ -> pure (Left "reconstructClusters: expected NRunSTOut")
                [n] | fgnKind n == NKKernelPrim ->
                  case fgnRaw n of
                    SomeRawNode (NKernelPrim _ call _) -> do
                      cid <- allocCid
                      let outs = kernelOutEntries (fgDimEnv fg) call
                          inPlaceMap = kpInPlaceInitFrom (kcSpec call)
                          collectArgProls :: Int -> HNodeArgs VoidS specs -> IM.IntMap SomeKernelArgPrologue
                          collectArgProls _ HNNil = IM.empty
                          collectArgProls idx (HNCons (argN :: RawNode VoidS sh b) rest) =
                            let restMap = collectArgProls (idx + 1) rest
                             in case (lookup idx inPlaceMap, lookupByDigest (rawNodeDigest argN)) of
                                  (Just targetOutIdx, Just srcN)
                                    | isInlined (fgnId srcN) (fgnId n) ->
                                        extendScopeTo emptyScope freshBase $ \(scP :: Scope lP) ->
                                          let (lv, scP1) = unsafeFreshBinderIn scP
                                              sh = rawNodeShape argN
                                              e' = rewriteExpr scP1 (fgnId n) Nothing IM.empty (mkIndex (sinkClosedNode argN) (RIxVar lv sh))
                                           in IM.insert idx (mkKernelArgPrologue scP1 sh lv e' targetOutIdx) restMap
                                  _ -> restMap
                          argProls = collectArgProls 0 (kcArgs call)
                      pure (Right [mkClusterKernelPrim cid (kcDigest call) call outs argProls (fgnExtraScratch n)])
                    _ -> pure (Left "reconstructClusters: expected NKernelPrim")
                [n] | fgnKind n == NKIterate ->
                  case fgnRaw n of
                    SomeRawNode (NIterate _ steps ctxs st diag initN stepBody) -> do
                      cid <- allocCid
                      pure (Right [mkClusterIterate cid (fgnDigest n) steps ctxs st diag initN stepBody (fgnNumElems n) (fgnElemBytes n) Nothing Nothing (fgnExtraScratch n)])
                    _ -> pure (Left "reconstructClusters: expected NIterate")
                (firstN : _) -> do
                  cid <- allocCid
                  case fgnShape firstN of
                    SomeSIx loopSh ->
                      pure $ Right $
                        extendScopeTo emptyScope freshBase $ \(sc0 :: Scope l) ->
                          let (lv, sc1) = unsafeFreshBinderIn sc0
                              ((bs, _), scFin) = runState (buildBindingsSeq loopSh lv IM.empty comp) sc1
                           in [mkClusterForWithSparse (fgDimEnv fg) scFin cid loopSh (fgnNumElems firstN) lv bs]
                [] -> pure (Left "reconstructClusters: empty component")
            (anc0 : _) -> do
              cid <- allocCid
              case fgnKind anc0 of
                NKScanSeq -> pure (Right [buildScanSeqCluster cid comp])
                NKAssocScan
                  | not (p1TargetCUDA cfg) && any (\a -> fgnKind a == NKScanSeq) anchors ->
                      pure (Right [buildScanSeqCluster cid comp])
                  | not (p1TargetCUDA cfg) && length anchors > 1 ->
                      pure (Right [buildScanSeqCluster cid comp])
                  | otherwise ->
                      pure (fmap (: []) (buildAssocScanCluster cid anc0 comp))
                NKScatter -> pure (Right [buildScatterCluster cid comp])
                NKContract -> pure (fmap (: []) (buildContractCluster cid anc0 comp))
                NKRunST -> pure (fmap (: []) (buildRunSTCluster cid anc0 comp))
                NKRunAccum ->
                  case fgnRaw anc0 of
                    SomeRawNode (NRunAccum _ cm sh (AccumProgram stms)) ->
                      let stms' = map (rewriteAccStmt emptyScope (fgnId anc0)) stms
                       in pure (Right [mkClusterRunAccum cid (fgnDigest anc0) cm sh (fgnNumElems anc0) (fgnElemBytes anc0) (AccumProgram stms')])
                    _ -> pure (Left "reconstructClusters: expected NRunAccum")
                NKRunSTMulti ->
                  case fgnRaw anc0 of
                    SomeRawNode (NRunSTOut _ call@(STMultiCall _ stms outsSpec) _) ->
                      pure $ Right $
                        withSTBlockScope emptyScope stms $ \scL ->
                          let (stms', initsMap) = rewriteSTProgramWith True scL (fgnId anc0) IM.empty stms
                              outs = stMultiOutEntries (fgDimEnv fg) call
                              call' = mkSTMultiCall stms' outsSpec
                           in [mkClusterRunSTMulti cid (smcDigest call) call' outs initsMap (fgnExtraScratch anc0)]
                    _ -> pure (Left "reconstructClusters: expected NRunSTOut")
                NKKernelPrim ->
                  case fgnRaw anc0 of
                    SomeRawNode (NKernelPrim _ call _) ->
                      let outs = kernelOutEntries (fgDimEnv fg) call
                          inPlaceMap = kpInPlaceInitFrom (kcSpec call)
                          collectArgProls :: Int -> HNodeArgs VoidS specs -> IM.IntMap SomeKernelArgPrologue
                          collectArgProls _ HNNil = IM.empty
                          collectArgProls idx (HNCons (argN :: RawNode VoidS sh b) rest) =
                            let restMap = collectArgProls (idx + 1) rest
                             in case (lookup idx inPlaceMap, lookupByDigest (rawNodeDigest argN)) of
                                  (Just targetOutIdx, Just srcN)
                                    | isInlined (fgnId srcN) (fgnId anc0) ->
                                        extendScopeTo emptyScope freshBase $ \(scP :: Scope lP) ->
                                          let (lv, scP1) = unsafeFreshBinderIn scP
                                              sh = rawNodeShape argN
                                              e' = rewriteExpr scP1 (fgnId anc0) Nothing IM.empty (mkIndex (sinkClosedNode argN) (RIxVar lv sh))
                                           in IM.insert idx (mkKernelArgPrologue scP1 sh lv e' targetOutIdx) restMap
                                  _ -> restMap
                          argProls = collectArgProls 0 (kcArgs call)
                       in pure (Right [mkClusterKernelPrim cid (kcDigest call) call outs argProls (fgnExtraScratch anc0)])
                    _ -> pure (Left "reconstructClusters: expected NKernelPrim")
                NKIterate ->
                  case fgnRaw anc0 of
                    SomeRawNode (NIterate _ steps ctxs st diag initN stepBody) ->
                      pure (Right [mkClusterIterate cid (fgnDigest anc0) steps ctxs st diag initN stepBody (fgnNumElems anc0) (fgnElemBytes anc0) Nothing Nothing (fgnExtraScratch anc0)])
                    _ -> pure (Left "reconstructClusters: expected NIterate")
                _ -> pure (Left "reconstructClusters: unexpected anchor kind")

      buildRowLocalGroupM :: [Int] -> State Int (Either String [FusedCluster])
      buildRowLocalGroupM [] = pure (Left "reconstructClusters: empty row-local group")
      buildRowLocalGroupM comp@(firstId : _) =
        case IM.lookup firstId nodeMap of
          Nothing -> pure (Left "reconstructClusters: missing first node in row-local group")
          Just firstN -> do
            let stages = splitRegStages comp
                compSet = IS.fromList comp
                extReads =
                  Set.union
                    rootOutDigs
                    ( Set.fromList
                        [ resolveAliasDig (fgnDigest nd)
                          | e <- fgEdges fg,
                            IS.member (fgeSrc e) compSet,
                            not (IS.member (fgeDst e) compSet),
                            Just nd <- [IM.lookup (fgeSrc e) nodeMap]
                        ]
                    )
            case fgnShape firstN of
              SomeSIx prodSh@(SIxProd outerSh innerSh) -> do
                cid0 <- allocCid
                let mRL =
                      extendScopeTo emptyScope freshBase $ \(sc0 :: Scope l) ->
                        let oDim = sixEvalSize (fgDimEnv fg) outerSh
                            iDim = sixEvalSize (fgDimEnv fg) innerSh
                            buildStage :: [Int] -> State (Scope l) (RowLocalCandidate l)
                            buildStage stIds = do
                              scA <- gets id
                              let (lv, scB) = unsafeFreshBinderIn scA
                              modify' (const scB)
                              (bs, _) <- buildBindingsSeq prodSh lv IM.empty stIds
                              pure (RowLocalCandidate lv bs)
                            (cands, scFin) = runState (mapM buildStage stages) sc0
                         in materializeRowLocalCluster scFin aliases cid0 outerSh innerSh oDim iDim extReads cands
                case mRL of
                  Just rlCl -> pure (Right [rlCl])
                  Nothing -> do
                    -- Fallback with strictly monotonic ClusterIds (zero cid * 100 + k collisions!)
                    let interStageProds =
                          IS.fromList
                            [ fgeSrc e
                              | e <- fgEdges fg,
                                IS.member (fgeSrc e) compSet,
                                IS.member (fgeDst e) compSet
                            ]
                        forceManBinding :: forall lB. SomeClusterBinding lB -> SomeClusterBinding lB
                        forceManBinding (SomeClusterBinding d sv isM nEl eB expr) =
                          let mustMan =
                                isM
                                  || Set.member (resolveAliasDig d) extReads
                                  || case lookupByDigest (resolveAliasDig d) of
                                    Just nd -> IS.member (fgnId nd) interStageProds
                                    Nothing -> False
                           in SomeClusterBinding d sv mustMan nEl eB expr
                    cls <-
                      sequence
                        [ do
                            cidK <- if k == (0 :: Int) then pure cid0 else allocCid
                            pure $
                              extendScopeTo emptyScope freshBase $ \(scF :: Scope lF) ->
                                let (lv, scF1) = unsafeFreshBinderIn scF
                                    ((bs, _), scF2) = runState (buildBindingsSeq prodSh lv IM.empty stIds) scF1
                                 in mkClusterForWithSparse (fgDimEnv fg) scF2 cidK prodSh (fgnNumElems firstN) lv (map forceManBinding bs)
                          | (k, stIds) <- zip [0 :: Int ..] stages
                        ]
                    pure (Right cls)
              SomeSIx loopSh -> do
                cid <- allocCid
                pure $ Right $
                  [ extendScopeTo emptyScope freshBase $ \(scF :: Scope lF) ->
                      let (lv, scF1) = unsafeFreshBinderIn scF
                          ((bs, _), scF2) = runState (buildBindingsSeq loopSh lv IM.empty comp) scF1
                       in mkClusterForWithSparse (fgDimEnv fg) scF2 cid loopSh (fgnNumElems firstN) lv bs
                  ]

      buildScanSeqCluster :: Int -> [Int] -> FusedCluster
      buildScanSeqCluster cid comp =
        let firstN = nodeMap IM.! (case comp of (x : _) -> x; [] -> 0)
         in case fgnShape firstN of
              SomeSIx loopSh ->
                extendScopeTo emptyScope freshBase $ \(sc0 :: Scope l) ->
                  let (lv, sc1) = unsafeFreshBinderIn sc0
                      ((steps, _), scFin) = runState (buildSeqSteps loopSh lv IM.empty comp) sc1
                   in mkClusterScanSeq scFin cid loopSh (fgnNumElems firstN) lv steps
        where
          buildSeqSteps ::
            forall l dom.
            (Distinct l) =>
            SIx dom ->
            Name IxR l ->
            IM.IntMap (Name ScR l) ->
            [Int] ->
            State (Scope l) ([SeqScanStep l], IM.IntMap (Name ScR l))
          buildSeqSteps _ _ reg [] = pure ([], reg)
          buildSeqSteps loopSh lv reg (nid : rest) = do
            let n = nodeMap IM.! nid
            (step, reg1) <-
              if fgnKind n `elem` [NKScanSeq, NKAssocScan]
                then do
                  scA <- gets id
                  let (sVar, scB) = unsafeFreshBinderIn scA
                      reg' = IM.insert nid sVar reg
                      ixV = RIxVar lv loopSh
                  op <- case fgnRaw n of
                    SomeRawNode (rawN0 :: RawNode VoidS k a) ->
                      case sinkClosedNode rawN0 :: RawNode l k a of
                        NScan _ sh initE xs bC bX stepE -> do
                          -- Allocate fresh carry/elem names directly in scope l and transport
                          -- stepE capture-avoidingly via substDualSc (ZERO unsafeCoerce!).
                          let (cNm, scC) = unsafeFreshBinderIn scB
                              (xNm, scX) = unsafeFreshBinderIn scC
                          modify' (const scX)
                          let initE' = rewriteExpr scX nid Nothing reg initE
                              rawIn = case eqSIx loopSh sh of
                                Just Refl -> mkIndex xs ixV
                                Nothing -> mkIndex xs (RIxFromOrd sh (mkOrd ixV))
                              inE' = rewriteExpr scX nid (Just (nameId lv)) reg rawIn
                              stepInL =
                                substDualSc
                                  scX
                                  bC
                                  bX
                                  (mkScalarVar @a cNm (Text.pack "scan_c"))
                                  (mkScalarVar @a xNm (Text.pack "scan_x"))
                                  stepE
                              stepE' = rewriteExpr scX nid Nothing reg stepInL
                          pure (SomeSeqScan (fgnDigest n) sVar (isManifest nid) (fgnNumElems n) (fgnElemBytes n) initE' inE' cNm xNm stepE')
                        NAssocScan _ mon sh xs -> do
                          modify' (const scB)
                          let rawIn = case eqSIx loopSh sh of
                                Just Refl -> mkIndex xs ixV
                                Nothing -> mkIndex xs (RIxFromOrd sh (mkOrd ixV))
                              inE' = rewriteExpr scB nid (Just (nameId lv)) reg rawIn
                          pure (SomeSeqAssocScan (fgnDigest n) sVar (isManifest nid) (fgnNumElems n) (fgnElemBytes n) mon inE')
                        _ -> error "buildSeqSteps: expected scan node"
                  pure (SeqStepScan op, reg')
                else do
                  (b, reg') <- buildBinding loopSh lv reg nid
                  pure (SeqStepBind b, reg')
            (more, regFin) <- buildSeqSteps loopSh lv reg1 rest
            pure (step : more, regFin)

      buildAssocScanCluster :: Int -> FGNode -> [Int] -> Either String FusedCluster
      buildAssocScanCluster cid anc comp =
        let aid = fgnId anc
            (preIds, postIds) = splitPrePost [aid] comp
         in case fgnRaw anc of
              SomeRawNode (NAssocScan _ mon sh xs) ->
                Right $
                  extendScopeTo emptyScope (freshBase + 64) $ \(sc0 :: Scope l) ->
                    let (lv, sc1) = unsafeFreshBinderIn sc0
                        ((preBs, reg1), sc2) = runState (buildBindingsSeq sh lv IM.empty preIds) sc1
                        inE' = rewriteExpr sc2 aid (Just (nameId lv)) reg1 (mkIndex (sinkClosedNode xs) (RIxVar lv sh))
                        (sVar, sc3) = unsafeFreshBinderIn sc2
                        reg2 = IM.singleton aid sVar
                        ((postBs, _), scFin) = runState (buildBindingsSeq sh lv reg2 postIds) sc3
                        preHasMan = any (\(SomeClusterBinding _ _ isM _ _ _) -> isM) preBs
                        extraScanB =
                          if p1TargetCUDA cfg
                            then fgnExtraScratch anc
                            else assocScanCPUScratchBytes preHasMan (monoidSpecAccBytes mon) (fgnNumElems anc)
                     in mkClusterAssocScan
                          scFin
                          cid
                          mon
                          sh
                          (fgnNumElems anc)
                          lv
                          preBs
                          inE'
                          (fgnDigest anc)
                          sVar
                          (isManifest aid)
                          (fgnElemBytes anc)
                          postBs
                          Nothing
                          extraScanB
              _ -> Left "buildAssocScanCluster: expected NAssocScan"

      buildScatterCluster :: Int -> [Int] -> FusedCluster
      buildScatterCluster cid comp =
        let scatIds = [nid | nid <- comp, maybe False (\n -> fgnKind n == NKScatter) (IM.lookup nid nodeMap)]
            preIds = filter (`notElem` scatIds) comp
            firstScat = nodeMap IM.! (case scatIds of (x : _) -> x; [] -> 0)
         in case fgnShape firstScat of
              SomeSIx srcSh ->
                extendScopeTo emptyScope freshBase $ \(sc0 :: Scope l) ->
                  let (lv, sc1) = unsafeFreshBinderIn sc0
                      ((preBs, reg1), sc2) = runState (buildBindingsSeq srcSh lv IM.empty preIds) sc1
                      scOps = map (buildOneScatter sc2 srcSh lv reg1) scatIds
                   in mkClusterScatter sc2 cid srcSh (dkNumElems (fgnDomain firstScat)) lv preBs scOps
        where
          buildOneScatter :: forall l dom. (Distinct l) => Scope l -> SIx dom -> Name IxR l -> IM.IntMap (Name ScR l) -> Int -> SomeScatterOp l
          buildOneScatter sc srcSh lv reg nid =
            let n = nodeMap IM.! nid
                ixV = RIxVar lv srcSh
             in case fgnRaw n of
                  SomeRawNode (rawN0 :: RawNode VoidS k a) ->
                    case sinkClosedNode rawN0 :: RawNode l k a of
                      NScatter _ cm dstSh sj b dstIx valE ->
                        let replIx = case eqSIx srcSh sj of
                              Just Refl -> ixV
                              Nothing -> RIxFromOrd sj (mkOrd ixV)
                            dstIxSubst = substSingleIxInIx sc b replIx dstIx
                            valSubst = substSingleIx sc b replIx valE
                            dstIx' = rewriteIx sc nid Nothing IM.empty dstIxSubst
                            valE' = rewriteExpr sc nid (Just (nameId lv)) reg valSubst
                         in SomeScatterOp (fgnDigest n) cm dstSh (fgnNumElems n) (fgnElemBytes n) dstIx' valE'
                      _ -> error "buildScatterCluster: expected NScatter"

      buildContractCluster :: Int -> FGNode -> [Int] -> Either String FusedCluster
      buildContractCluster cid anc comp =
        let aid = fgnId anc
            postIds = filter (/= aid) comp
         in case fgnRaw anc of
              SomeRawNode (NContract _ sr spec) -> do
                (tree, extraScr) <- case chosenContractCtc anc of
                  Just ctc -> Right (ctcTree ctc, ctcExtraScratch ctc)
                  Nothing -> case fgnContractTree anc of
                    Just t -> Right (t, fgnExtraScratch anc)
                    Nothing -> Left "buildContractCluster: missing ContractionTree"
                let prols =
                      IM.fromList $
                        concatMap
                          ( \(eid, ContractOperand opN _) ->
                              case lookupByDigest (rawNodeDigest opN) of
                                Just srcN
                                  | isInlined (fgnId srcN) aid ->
                                      extendScopeTo emptyScope freshBase $ \(scP :: Scope lP) ->
                                        let (lv, scP1) = unsafeFreshBinderIn scP
                                            sh = rawNodeShape opN
                                            e' = rewriteExpr scP1 aid Nothing IM.empty (mkIndex (sinkClosedNode opN) (RIxVar lv sh))
                                         in [(eid, mkLeafPrologue scP1 sh lv e')]
                                _ -> []
                          )
                          (zip [0 ..] (csOperands spec))
                Right $
                  extendScopeTo emptyScope freshBase $ \(sc0 :: Scope l) ->
                    let (lv, sc1) = unsafeFreshBinderIn sc0
                        (sVar, sc2) = unsafeFreshBinderIn sc1
                        reg1 = IM.singleton aid sVar
                        ((postBs, _), scFin) = runState (buildBindingsSeq (csOutShape spec) lv reg1 postIds) sc2
                     in mkClusterContractWithSparse
                          (fgDimEnv fg)
                          scFin
                          cid
                          (fgnDigest anc)
                          sVar
                          (isManifest aid)
                          sr
                          spec
                          tree
                          (fgnNumElems anc)
                          (fgnElemBytes anc)
                          lv
                          prols
                          postBs
                          extraScr
              _ -> Left "buildContractCluster: expected NContract"

      buildRunSTCluster :: Int -> FGNode -> [Int] -> Either String FusedCluster
      buildRunSTCluster cid anc comp =
        let aid = fgnId anc
            postIds = filter (/= aid) comp
         in case fgnRaw anc of
              SomeRawNode (NRunST _ sh (STProgram stms resId) :: RawNode VoidS stSh stElem) ->
                Right $
                  withSTBlockScope emptyScope stms $ \scL ->
                    let (stms', initsMap) = rewriteSTProgramWith True scL aid IM.empty stms
                     in extendScopeTo emptyScope freshBase $ \(sc0 :: Scope l) ->
                          let (lv, sc1) = unsafeFreshBinderIn sc0
                              (sVar, sc2) = unsafeFreshBinderIn sc1
                              reg1 = IM.singleton aid sVar
                              ((postBs, _), scFin) = runState (buildBindingsSeq sh lv reg1 postIds) sc2
                           in mkClusterRunST
                                scFin
                                cid
                                (Proxy @stElem)
                                (fgnDigest anc)
                                sVar
                                (isManifest aid)
                                sh
                                (fgnNumElems anc)
                                (fgnElemBytes anc)
                                (STProgram stms' resId)
                                initsMap
                                lv
                                postBs
                                (fgnExtraScratch anc)
              _ -> Left "buildRunSTCluster: expected NRunST"

      buildAllM :: State Int (Either String [(FusedCluster, (Int, Double))])
      buildAllM = go rawGroups
        where
          go [] = pure (Right [])
          go ((_, isRL, comp) : rest) = do
            eCls <- buildClusterM isRL comp
            case eCls of
              Left err -> pure (Left err)
              Right cls -> do
                let compFlops = max 1.0 (sum [maybe 0.0 nodeFlops (IM.lookup nid nodeMap) | nid <- comp])
                    pairs = [(cl, (clusterId cl, compFlops)) | cl <- cls]
                eMore <- go rest
                pure (fmap (pairs <>) eMore)

  -- Statically validate the final partition through FusionAlgebra.validatePartition!
  case validatePartition execDag (mkPartFromGroups rawGroups) of
    Left err -> Left ("reconstructClusters: invalid fusion partition: " <> show err)
    Right _ -> do
      let (eBuilt, _) = runState buildAllM cidBase
      builtPairs <- eBuilt
      pure (map fst builtPairs, IM.fromList (map snd builtPairs))
