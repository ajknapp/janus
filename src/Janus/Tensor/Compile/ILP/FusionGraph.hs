{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Phase-1 Fusion Graph IR types, zero-copy view stripping, and single-pass
-- DAG extraction from 'RawNode' trees.
--
-- Features:
--
-- * Cached outgoing\/incoming adjacency maps ('fgOutAdj', 'fgInAdj') computed
--   once during extraction and graph restriction (eliminating 7x downstream
--   rebuilds).
-- * Single 'DagWalk.analyzeExprSummary' pass per node.
-- * Exact 'FusionAlgebra.AnchorCap' classification (replacing ad-hoc anchor
--   enums) and 'GraphUtil.dagReachability'.
-- * Support for explicit 'ContractionTree' overrides (for @WithTree@ APIs) and
--   caller-customized 'PlanConfig' overrides.
module Janus.Tensor.Compile.ILP.FusionGraph
  ( -- * Configuration & Graph Types
    ILPPhase1Config (..),
    SomeRawNode (..),
    DomainKey (..),
    NodeKind (..),
    EdgeRole (..),
    ContractTreeCandidate (..),
    FGNode (..),
    FGEdge (..),
    FusionGraph (..),
    Phase1Decoded (..),
    Phase1Solution (..),

    -- * Graph Helpers & Anchor Capability Classification
    fgnWorkElems,
    fgNodeLookup,
    fgOutEdges,
    fgInEdges,
    rebuildFusionGraphAdj,
    fgComputeReachability,
    isForcedManifestNode,
    isSingletonNodeKind,
    nodeAnchorCap,
    anchorsCanCoexist,

    -- * Extraction & Zero-Copy View Stripping
    stripZeroCopyViews,
    leafPreferredAxis,
    leafTiledReuse,
    extractFusionGraphMulti,
    extractFusionGraphMultiWithTree,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (forM_, when)
import Control.Monad.State.Strict (State, gets, modify', runState)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (elemIndex)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Foreign.Storable (Storable (sizeOf))
import Janus.Backend.C.Hardware (HardwareProfile (..))
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.Algebra.GraphUtil (dagReachability)
import Janus.Tensor.Compile.Algebra.Lattice (Join (..), MaxPlus (..))
import Janus.Tensor.Compile.Cluster (FusedCluster)
import Janus.Tensor.Compile.DagWalk
  ( ExprSummary (..),
    STCostSummary (..),
    analyzeExprSummary,
    analyzeNodeSummary,
    analyzeSTProgramCost,
  )
import Janus.Tensor.Compile.Fuse (absorbIsoOperand)
import Janus.Tensor.Compile.FusionAlgebra (AnchorCap (..))
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    evalSIxSafe,
    isPureContigViewExpr,
    ixGatherInfo,
    morphGatherPenalty,
  )
import Janus.Tensor.Compile.ILP.Solver (SolverConfig (..))
import Janus.Tensor.Compile.Layout
  ( TensorLayout (..),
    layoutHintAttrKey,
    layoutIsRowMajor,
  )
import Janus.Tensor.Compile.Schedule (align64, iterateExtraBytes, stageExtraBytes)
import Janus.Tensor.Compile.Verified
  ( DigestAliases,
    emptyDigestAliases,
    insertDigestAliasOrKeep,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    CostModel (..),
    Hypergraph (..),
    PlanMetrics (..),
    costModelFromHardwareFor,
    evalTreeMetrics,
    fromContractSpec,
    gpuRooflineCostModel,
  )
import Janus.Tensor.Contract.Plan
  ( PlanCandidate (..),
    PlanConfig (..),
    defaultPlanConfig,
    planContraction,
    planTopK,
  )
import Janus.Tensor.Custom (KernelPrimSpec (..), PrimPurity (..))
import Janus.Tensor.Foil (S (..), binderId, nameId)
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
    STProgram (..),
    STStmt (..),
    ScalarCmpOp (..),
    SomeRawNode (..),
    iterStateInputName,
    iterStepInputName,
    kernelAllOutDigests,
    mkContract,
    monoidSpecAccBytes,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    stMultiAllOutDigests,
    tryCloseNode,
  )
import Janus.Tensor.Index
  ( DimEnv,
    DimSpec (..),
    IxMorph (..),
    SIx (..),
    SomeSIx (..),
    isOrdinalIdentityIso,
    sixDigest,
    sixFlatDims,
    sixStaticSize,
  )
import Janus.Tensor.Types (lookupPrimAttr)

--------------------------------------------------------------------------------
-- 1. Phase-1 Configuration & Fusion Graph Representation
--------------------------------------------------------------------------------

data ILPPhase1Config = ILPPhase1Config
  { p1CostModel :: !ILPCostModel,
    p1HardwareProfile :: !HardwareProfile,
    p1SolverConfig :: !SolverConfig,
    p1EnableHorizontal :: !Bool,
    p1EnableDiagonal :: !Bool,
    p1EnableLayoutOpt :: !Bool,
    p1EnableTriangleCuts :: !Bool,
    p1ContractTopK :: !Int,
    p1MaxClusterSize :: !Int,
    p1MaxHorizDegree :: !Int,
    p1TargetCUDA :: !Bool,
    p1UseParallel :: !Bool,
    -- | Barrier penalty (seconds per grid-wide sync barrier) for 'ExecGrid'
    -- targets; @0.0@ for multi-kernel execution.
    p1SyncPenalty :: !Double
  }
  deriving stock (Eq, Show)

-- | Normalized iteration-domain key guaranteeing structural 'eqSIx' equality.
data DomainKey = DomainKey
  { dkNumElems :: !Int,
    dkShapeDigest :: !BS.ByteString
  }
  deriving stock (Eq, Ord, Show)

data NodeKind
  = NKInput
  | NKFor
  | NKReindex
  | NKScanSeq
  | NKAssocScan
  | NKScatter
  | NKContract
  | NKRunAccum
  | NKRunST
  | NKRunSTMulti
  | NKKernelPrim
  | NKIterate
  deriving stock (Eq, Ord, Show)

data EdgeRole
  = RoleExpr
  | RoleScanInput
  | RoleContractOp !Int
  | RoleSTInit !Int
  | RoleKernelArg !Int
  deriving stock (Eq, Ord, Show)

data ContractTreeCandidate = ContractTreeCandidate
  { ctcTree :: !ContractionTree,
    ctcScore :: !Double,
    ctcFlops :: !Double,
    ctcExtraScratch :: !Int,
    ctcLeafPrefs :: !(IM.IntMap (Maybe Int))
  }
  deriving stock (Eq, Show)

data FGNode = FGNode
  { fgnId :: !Int,
    fgnDigest :: !Digest,
    fgnRaw :: !SomeRawNode,
    fgnShape :: !SomeSIx,
    fgnDims :: ![Int],
    fgnLayoutHint :: !(Maybe TensorLayout),
    fgnDomain :: !DomainKey,
    -- | Output element count (buffer footprint). For 'NKScatter', iteration
    -- count is @dkNumElems (fgnDomain n)@ (exposed via 'fgnWorkElems').
    fgnNumElems :: !Int,
    fgnElemBytes :: !Int,
    fgnElemTag :: !Text.Text,
    fgnComputeCost :: !Double,
    fgnTranscCost :: !Double,
    fgnAstSize :: !Int,
    fgnHasExpensiveOp :: !Bool,
    fgnHasWhile :: !Bool,
    fgnHasReduce :: !Bool,
    fgnHasST :: !Bool,
    fgnRegPressure :: !Int,
    fgnKind :: !NodeKind,
    fgnInlinable :: !Bool,
    fgnIsContigView :: !Bool,
    fgnIsEffectful :: !Bool,
    fgnIsLoopVariant :: !Bool,
    fgnIsStatic :: !Bool,
    fgnContractTree :: !(Maybe ContractionTree),
    fgnContractTreeCands :: ![ContractTreeCandidate],
    fgnExtraScratch :: !Int,
    fgnSTCost :: !(Maybe STCostSummary),
    fgnMonoidAccBytes :: !Int
  }

data FGEdge = FGEdge
  { fgeSrc :: !Int,
    fgeDst :: !Int,
    fgeCanCluster :: !Bool,
    fgeCanInline :: !Bool,
    fgeMult :: !Double,
    fgeStridePenalty :: !Double,
    fgePrefAxis :: !(Maybe Int),
    fgeRoles :: !(Set.Set EdgeRole)
  }
  deriving stock (Eq, Show)

data FusionGraph = FusionGraph
  { fgNodes :: !(IM.IntMap FGNode),
    fgEdges :: ![FGEdge],
    -- | Cached outgoing adjacency map @src -> [FGEdge]@.
    fgOutAdj :: !(IM.IntMap [FGEdge]),
    -- | Cached incoming adjacency map @dst -> [FGEdge]@.
    fgInAdj :: !(IM.IntMap [FGEdge]),
    fgRootIds :: !IS.IntSet,
    fgRootList :: ![Int],
    fgAliases :: !DigestAliases,
    fgRowMajorLocked :: !(Set.Set Digest),
    fgAllStatic :: !Bool,
    fgMaxVarId :: !Int,
    fgDimEnv :: !DimEnv
  }

data Phase1Decoded = Phase1Decoded
  { pdExec :: !(Int -> Bool),
    pdManifest :: !(Int -> Bool),
    pdInlined :: !(Int -> Int -> Bool),
    pdClusterFused :: !(Int -> Int -> Bool),
    pdRowLocalFused :: !(Int -> Int -> Bool),
    pdAssocUnpackEdges :: ![(Int, Int)],
    pdZeroCopyTransposes :: ![(Int, Int, [Int], TensorLayout)],
    pdRootDPS :: ![(Int, Int, [(Digest, Int, Int)])],
    pdSTHandoffs :: ![(Int, Int)],
    pdPi :: !(Int -> Double),
    pdEvalMult :: !(Int -> Double),
    pdChosenTree :: !(FGNode -> Maybe ContractTreeCandidate),
    pdChosenLayoutsList :: ![(Digest, [Int], TensorLayout)],
    pdNumInlined :: !Int,
    pdNumFused :: !Int,
    pdObjective :: !Double,
    pdSolveTimeMs :: !Double,
    pdMipGap :: !Double,
    pdNumCols :: !Int,
    pdNumRows :: !Int,
    pdIsOptimal :: !Bool
  }

data Phase1Solution = Phase1Solution
  { p1Clusters :: ![FusedCluster],
    p1ClusterWork :: !(IM.IntMap Double),
    p1Layouts :: !(Map.Map Digest TensorLayout),
    p1LayoutDims :: !(Map.Map Digest [Int]),
    p1Aliases :: !DigestAliases,
    p1OutputSlices :: !(Map.Map Digest (Int, Int)),
    p1Objective :: !Double,
    p1NumInlined :: !Int,
    p1NumFused :: !Int,
    p1SolveTimeMs :: !Double,
    p1MipGap :: !Double,
    p1NumCols :: !Int,
    p1NumRows :: !Int,
    p1IsOptimal :: !Bool,
    p1EstTotalFlops :: !Double,
    p1EstMemoryBytes :: !Double
  }

--------------------------------------------------------------------------------
-- 2. Graph Helpers & FusionAlgebra AnchorCap Classification
--------------------------------------------------------------------------------

-- | Iteration element count for compute\/read work modeling: for 'NKScatter'
-- this is the source iteration domain @dkNumElems (fgnDomain n)@; for all
-- other nodes it equals 'fgnNumElems'.
fgnWorkElems :: FGNode -> Int
fgnWorkElems n =
  case fgnKind n of
    NKScatter -> max 1 (dkNumElems (fgnDomain n))
    _ -> max 1 (fgnNumElems n)
{-# INLINE fgnWorkElems #-}

fgNodeLookup :: FusionGraph -> Int -> Maybe FGNode
fgNodeLookup fg nid = IM.lookup nid (fgNodes fg)
{-# INLINE fgNodeLookup #-}

fgOutEdges :: FusionGraph -> Int -> [FGEdge]
fgOutEdges fg nid = IM.findWithDefault [] nid (fgOutAdj fg)
{-# INLINE fgOutEdges #-}

fgInEdges :: FusionGraph -> Int -> [FGEdge]
fgInEdges fg nid = IM.findWithDefault [] nid (fgInAdj fg)
{-# INLINE fgInEdges #-}

rebuildFusionGraphAdj :: [FGEdge] -> (IM.IntMap [FGEdge], IM.IntMap [FGEdge])
rebuildFusionGraphAdj edges =
  let outA = foldl' (\m e -> IM.insertWith (++) (fgeSrc e) [e] m) IM.empty edges
      inA = foldl' (\m e -> IM.insertWith (++) (fgeDst e) [e] m) IM.empty edges
   in (outA, inA)

fgComputeReachability :: FusionGraph -> IM.IntMap IS.IntSet
fgComputeReachability fg =
  let nodeIds = IM.keys (fgNodes fg)
      outSets = IM.map (IS.fromList . map fgeDst) (fgOutAdj fg)
   in dagReachability nodeIds outSets

isSingletonNodeKind :: NodeKind -> Bool
isSingletonNodeKind k = k `elem` [NKRunAccum, NKRunSTMulti, NKKernelPrim, NKIterate]
{-# INLINE isSingletonNodeKind #-}

isForcedManifestNode :: IS.IntSet -> FGNode -> Bool
isForcedManifestNode rootIds n =
  fgnKind n == NKInput
    || IS.member (fgnId n) rootIds
    || isSingletonNodeKind (fgnKind n)
    || fgnKind n == NKScatter
{-# INLINE isForcedManifestNode #-}

-- | Map an 'FGNode' to its algebraic 'AnchorCap' from
-- "Janus.Tensor.Compile.FusionAlgebra".
nodeAnchorCap :: Bool -> FGNode -> AnchorCap
nodeAnchorCap targetCUDA n = case fgnKind n of
  NKScanSeq -> AncScanSeq
  NKAssocScan -> if targetCUDA then AncAssocScan (fgnId n) else AncScanSeq
  NKScatter -> AncScatter (fgnId n)
  NKContract -> AncContract (fgnId n)
  NKRunST -> AncRunST (fgnId n)
  NKRunAccum -> AncRunAccum (fgnId n)
  NKRunSTMulti -> AncRunST (fgnId n)
  NKKernelPrim -> AncKernelPrim (fgnId n)
  NKIterate -> AncIterate (fgnId n)
  _ -> AncNone

-- | Two anchor capabilities can coexist in a single fused cluster iff their
-- semilattice join is not 'AncConflict'.
anchorsCanCoexist :: AnchorCap -> AnchorCap -> Bool
anchorsCanCoexist a b = (a \/ b) /= AncConflict
{-# INLINE anchorsCanCoexist #-}

--------------------------------------------------------------------------------
-- 3. Preprocessing: Zero-Copy NAnnotate & Identity-Iso Aliasing
--------------------------------------------------------------------------------

data SomeTypedNode a where
  SomeTypedNode :: !(RawNode VoidS j a) -> SomeTypedNode a

isNInputNode :: RawNode n j a -> Bool
isNInputNode (NInput {}) = True
isNInputNode _ = False

-- | Strip outer 'NAnnotate' layers AND zero-copy ordinal-identity 'NReindex'
-- views, returning the underlying node, recorded aliases, outermost explicit
-- 'TensorLayout' hint, and any base digests whose physical layout must stay
-- canonical row-major because a shape-changing reshape/unit-iso aliases them.
stripZeroCopyViews ::
  forall i a.
  (TensorScalar a) =>
  Bool ->
  RawNode VoidS i a ->
  (SomeTypedNode a, [(Digest, Digest)], Maybe TensorLayout, [Digest])
stripZeroCopyViews isRoot = go isRoot Nothing
  where
    go :: forall j. Bool -> Maybe TensorLayout -> RawNode VoidS j a -> (SomeTypedNode a, [(Digest, Digest)], Maybe TensorLayout, [Digest])
    go atRoot mLay n = case n of
      NAnnotate d attrs inner ->
        let mLay' = case mLay of
              Just _ -> mLay
              Nothing -> lookupPrimAttr layoutHintAttrKey attrs
         in case go atRoot mLay' inner of
              (base@(SomeTypedNode baseN), more, finLay, locked) ->
                (base, (d, rawNodeDigest baseN) : more, finLay, locked)
      NReindex d (MorphIso iso) inner
        | isOrdinalIdentityIso iso,
          isNothing mLay ->
            case go False Nothing inner of
              (base@(SomeTypedNode baseN), more, innerLay, locked) ->
                let baseIsRowMajOk = case innerLay of
                      Nothing -> True
                      Just lay -> layoutIsRowMajor (length (sixFlatDims (rawNodeShape baseN))) lay
                 in if baseIsRowMajOk && not (atRoot && isNInputNode baseN)
                      then
                        let baseD = rawNodeDigest baseN
                            dimsChanged = sixFlatDims (rawNodeShape n) /= sixFlatDims (rawNodeShape baseN)
                            locked' = if dimsChanged then baseD : locked else locked
                         in (base, (d, baseD) : more, innerLay, locked')
                      else (SomeTypedNode n, [], mLay, [])
      _ -> (SomeTypedNode n, [], mLay, [])

-- | Compute the preferred innermost unit-stride axis of leaf operand @targetEid@
-- inside a planned 'ContractionTree'.
leafPreferredAxis :: ContractionTree -> Int -> [Int] -> Maybe Int
leafPreferredAxis tr targetEid opLabels =
  case findLeafStep tr of
    Nothing -> Nothing
    Just (isLhs, meta) ->
      let wantLabels =
            if isLhs
              then reverse (bsK meta) <> reverse (bsM meta)
              else reverse (bsN meta) <> reverse (bsK meta)
          inOp = [l | l <- wantLabels, l `elem` opLabels]
       in case inOp of
            (lbl : _) -> elemIndex lbl opLabels
            [] -> Nothing
  where
    findLeafStep (CLeaf _ _) = Nothing
    findLeafStep (CBinary meta l r) =
      case (l, r) of
        (CLeaf eid _, _) | eid == targetEid -> Just (True, meta)
        (_, CLeaf eid _) | eid == targetEid -> Just (False, meta)
        _ -> findLeafStep l <|> findLeafStep r

-- | Compute the tiled evaluation reuse factor of leaf operand @targetEid@
-- inside a planned 'ContractionTree'.
leafTiledReuse :: Bool -> IM.IntMap Int -> ContractionTree -> Int -> Double
leafTiledReuse isCUDA verts tr targetEid =
  case findLeafStep tr of
    Nothing -> 1.0
    Just (isLhs, meta) ->
      let mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
          nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
          kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
       in if null (bsK meta)
            then 1.0
            else
              if isCUDA
                then
                  let (bm, bn) =
                        if mDim >= 64 && nDim >= 64 && kDim >= 8
                          then (128, 128)
                          else (32, 32)
                   in if isLhs
                        then fromIntegral (max 1 ((nDim + bn - 1) `div` bn))
                        else fromIntegral (max 1 ((mDim + bm - 1) `div` bm))
                else
                  if isLhs && mDim >= 2 && nDim >= 2 && kDim >= 2
                    then fromIntegral (max 1 ((nDim + 255) `div` 256))
                    else 1.0
  where
    findLeafStep (CLeaf _ _) = Nothing
    findLeafStep (CBinary meta l r) =
      case (l, r) of
        (CLeaf eid _, _) | eid == targetEid -> Just (True, meta)
        (_, CLeaf eid _) | eid == targetEid -> Just (False, meta)
        _ -> findLeafStep l <|> findLeafStep r

--------------------------------------------------------------------------------
-- 4. Fusion Graph Extraction
--------------------------------------------------------------------------------

data ExtractState = ExtractState
  { esDigestToId :: !(Map.Map Digest Int),
    esNextId :: !Int,
    esNodes :: !(IM.IntMap FGNode),
    esEdgeMap :: !(Map.Map (Int, Int) FGEdge),
    esAliases :: !DigestAliases,
    esRowMajorLocked :: !(Set.Set Digest),
    esAllStatic :: !Bool,
    esMaxVar :: !Int
  }

bumpMaxVar :: Int -> State ExtractState ()
bumpMaxVar v = modify' (\st -> st {esMaxVar = max (esMaxVar st) v})

recordAlias :: Digest -> Digest -> State ExtractState ()
recordAlias fromD toD
  | fromD == toD = pure ()
  | otherwise = modify' (\st -> st {esAliases = insertDigestAliasOrKeep fromD toD (esAliases st)})

addEdgeInfo ::
  Int ->
  Int ->
  Bool ->
  Bool ->
  Double ->
  Double ->
  Maybe Int ->
  EdgeRole ->
  State ExtractState ()
addEdgeInfo src dst canClus canInl mult strideP prefAx role =
  modify' $ \st ->
    let key = (src, dst)
        mergePref (Just a) (Just b) | a == b = Just a
        mergePref _ _ = Nothing
        merge eNew eOld =
          FGEdge
            { fgeSrc = src,
              fgeDst = dst,
              fgeCanCluster = fgeCanCluster eOld && fgeCanCluster eNew,
              fgeCanInline = fgeCanInline eOld && fgeCanInline eNew,
              fgeMult = fgeMult eOld + fgeMult eNew,
              fgeStridePenalty = max (fgeStridePenalty eOld) (fgeStridePenalty eNew),
              fgePrefAxis = mergePref (fgePrefAxis eOld) (fgePrefAxis eNew),
              fgeRoles = Set.union (fgeRoles eOld) (fgeRoles eNew)
            }
        e0 =
          FGEdge
            { fgeSrc = src,
              fgeDst = dst,
              fgeCanCluster = canClus,
              fgeCanInline = canInl,
              fgeMult = mult,
              fgeStridePenalty = strideP,
              fgePrefAxis = prefAx,
              fgeRoles = Set.singleton role
            }
     in st {esEdgeMap = Map.insertWith merge key e0 (esEdgeMap st)}

summaryRegPress :: ExprSummary -> Int
summaryRegPress sm =
  case esRegPressure sm of
    NegInf -> 1
    MaxPlus r -> max 1 r

-- | Extract a shared 'FusionGraph' over multiple output roots.
extractFusionGraphMulti ::
  ILPPhase1Config ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  FusionGraph
extractFusionGraphMulti = extractFusionGraphMultiWithTree Nothing

-- | Extract a shared 'FusionGraph' over multiple output roots, optionally
-- pinning an explicit root 'ContractionTree' override (when the user invoked a
-- @WithTree@ API) so scratchpad sizing, Phase-1 layout preferences, and Phase-3
-- BLIS schedules all match the overridden tree.
extractFusionGraphMultiWithTree ::
  Maybe ContractionTree ->
  ILPPhase1Config ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  FusionGraph
extractFusionGraphMultiWithTree mTreeOverride cfg planCfg dEnv roots0 =
  let initSt =
        ExtractState
          { esDigestToId = Map.empty,
            esNextId = 0,
            esNodes = IM.empty,
            esEdgeMap = Map.empty,
            esAliases = emptyDigestAliases,
            esRowMajorLocked = Set.empty,
            esAllStatic = True,
            esMaxVar = 0
          }
      (rootIds, finSt) = runState (mapM (\(SomeRawNode n) -> visitNodeWith True n) roots0) initSt
      finalEdges = map (finalizeEdge (esNodes finSt)) (Map.elems (esEdgeMap finSt))
      (outA, inA) = rebuildFusionGraphAdj finalEdges
   in FusionGraph
        { fgNodes = esNodes finSt,
          fgEdges = finalEdges,
          fgOutAdj = outA,
          fgInAdj = inA,
          fgRootIds = IS.fromList rootIds,
          fgRootList = rootIds,
          fgAliases = esAliases finSt,
          fgRowMajorLocked = esRowMajorLocked finSt,
          fgAllStatic = esAllStatic finSt,
          fgMaxVarId = esMaxVar finSt,
          fgDimEnv = dEnv
        }
  where
    defDyn = icDefaultDynExtent (p1CostModel cfg)
    callerCustomizedCm =
      cmName (pcCostModel planCfg) /= cmName gpuRooflineCostModel
        || cmMemoryWeight (pcCostModel planCfg) /= cmMemoryWeight gpuRooflineCostModel
    callerCustomizedTopK = pcTopK planCfg /= pcTopK defaultPlanConfig

    finalizeEdge :: IM.IntMap FGNode -> FGEdge -> FGEdge
    finalizeEdge nodeMap e =
      case (IM.lookup (fgeSrc e) nodeMap, IM.lookup (fgeDst e) nodeMap) of
        (Just srcN, Just dstN) ->
          let sameDom = fgnDomain srcN == fgnDomain dstN
              srcCanClusterOut = case fgnKind srcN of
                NKInput -> False
                NKScatter -> False
                NKRunAccum -> False
                NKRunSTMulti -> False
                NKKernelPrim -> False
                NKIterate -> False
                _ -> True
              dstCanClusterIn = case fgnKind dstN of
                NKFor -> True
                NKScanSeq -> True
                NKAssocScan -> True
                NKScatter -> True
                _ -> False
              canClus =
                fgeCanCluster e
                  && sameDom
                  && srcCanClusterOut
                  && dstCanClusterIn
                  && not (fgnKind srcN == NKContract && fgnKind dstN /= NKFor)
                  && not (fgnKind srcN == NKRunST && fgnKind dstN /= NKFor)
                  && not (fgnKind srcN == NKAssocScan && fgnKind dstN /= NKFor)
                  && not (fgnKind srcN == NKScanSeq && fgnKind dstN /= NKFor)
                  && not (fgnKind dstN == NKScatter && fgnKind srcN `notElem` [NKFor, NKReindex])
              canInl = fgeCanInline e && fgnInlinable srcN
           in e {fgeCanCluster = canClus, fgeCanInline = canInl}
        _ -> e {fgeCanCluster = False, fgeCanInline = False}

    visitNode :: forall j b. (TensorScalar b) => RawNode VoidS j b -> State ExtractState Int
    visitNode = visitNodeWith False

    visitNodeWith :: forall j b. (TensorScalar b) => Bool -> RawNode VoidS j b -> State ExtractState Int
    visitNodeWith isRoot raw0 =
      case stripZeroCopyViews isRoot raw0 of
        (SomeTypedNode node0, annAliases, mLayoutHint, lockedDigs) ->
          visitUnwrapped isRoot node0 annAliases mLayoutHint lockedDigs

    visitUnwrapped ::
      forall j b.
      (TensorScalar b) =>
      Bool ->
      RawNode VoidS j b ->
      [(Digest, Digest)] ->
      Maybe TensorLayout ->
      [Digest] ->
      State ExtractState Int
    visitUnwrapped isRoot node0 annAliases mLayoutHint lockedDigs = do
      forM_ annAliases (uncurry recordAlias)
      forM_ lockedDigs $ \ld ->
        modify' (\st -> st {esRowMajorLocked = Set.insert ld (esRowMajorLocked st)})
      let node = case node0 of
            NContract _ sr spec ->
              let ops' = map absorbIsoOperand (csOperands spec)
                  spec' = spec {csOperands = ops'}
               in mkContract sr spec'
            other -> other
      when (rawNodeDigest node /= rawNodeDigest node0) $
        recordAlias (rawNodeDigest node0) (rawNodeDigest node)
      let dig = rawNodeDigest node
      mExisting <- gets (Map.lookup dig . esDigestToId)
      case mExisting of
        Just nid -> do
          -- Merge NAnnotate layout hint onto already-visited shared nodes instead
          -- of silently dropping it when an unannotated path visited first.
          case mLayoutHint of
            Just lay ->
              modify' $ \st ->
                st
                  { esNodes =
                      IM.adjust
                        (\nd -> if isNothing (fgnLayoutHint nd) then nd {fgnLayoutHint = Just lay} else nd)
                        nid
                        (esNodes st)
                  }
            Nothing -> pure ()
          pure nid
        Nothing -> do
          let sh = rawNodeShape node
              nElems = max 1 (evalSIxSafe defDyn dEnv sh)
              elemB = sizeOf (undefined :: b)
              isSt = isJust (sixStaticSize sh)
          modify' (\st -> st {esAllStatic = esAllStatic st && isSt})
          -- Single-pass extraction: compute ExprSummary once per node!
          (domSh, domElems, kind, inlinable, isContigView, isEff, compCost, transcCost, astSz, hasExp, hasWhile, hasRed, hasSt, regPress, mTree, treeCands, extraB, mSTCost, monAccB, pendingEdges) <-
            case node of
              NInput {} ->
                pure (SomeSIx sh, nElems, NKInput, False, False, False, 0.0, 0.0, 1, False, False, False, False, 1, Nothing, [], 0, Nothing, elemB, [])
              NFor _ _ b body -> do
                let v = binderId b
                bumpMaxVar v
                es <- collectExprDeps (Just v) 1.0 body
                let summ = analyzeExprSummary dEnv body
                    hasST' = esHasRunST summ
                    hasRed' = esHasReduce summ
                    isView = not hasST' && not hasRed' && isPureContigViewExpr v body
                    cost = if isView then 0.05 else max 0.5 (esFlops summ)
                    trCost = if isView then 0.0 else esTranscFlops summ
                    rp = if isView then 1 else summaryRegPress summ
                    ast' = if isView then 1 else esAstSize summ
                    exp' = not isView && esHasExpensiveOp summ
                    wh' = not isView && esHasWhile summ
                pure (SomeSIx sh, nElems, NKFor, not hasST' && not hasRed', isView, False, cost, trCost, ast', exp', wh', hasRed', hasST', rp, Nothing, [], 0, Nothing, elemB, es)
              NReindex _ morph inner -> do
                srcId <- visitNode inner
                let sp = morphGatherPenalty morph
                    cost = 2.0 + sp * 2.0
                    edge = (srcId, False, True, 1.0, sp, Nothing, RoleExpr)
                pure (SomeSIx sh, nElems, NKReindex, True, False, False, cost, 0.0, 2, False, False, False, False, 2, Nothing, [], 0, Nothing, elemB, [edge])
              NScatter _ _ _ sj b dstIx valE -> do
                let v = binderId b
                bumpMaxVar v
                let nSrc = max 1 (evalSIxSafe defDyn dEnv sj)
                e1 <- collectIxDeps (Just v) 1.0 dstIx
                e2 <- collectExprDeps (Just v) 1.0 valE
                let summ = analyzeExprSummary dEnv valE
                    cost = 4.0 + esFlops summ
                    trCost = esTranscFlops summ
                    rp = summaryRegPress summ + 2
                pure (SomeSIx sj, nSrc, NKScatter, False, False, False, cost, trCost, 4 + esAstSize summ, esHasExpensiveOp summ, esHasWhile summ, esHasReduce summ, esHasRunST summ, rp, Nothing, [], 0, Nothing, elemB, e1 <> e2)
              NRunAccum _ _ _ (AccumProgram stms) -> do
                -- Scale reads by 1 / nElems so fgeMult is consistently per-dst-element.
                let invDst = 1.0 / fromIntegral (max 1 nElems)
                es <- concat <$> mapM (collectAccDeps invDst) stms
                let summ = analyzeNodeSummary dEnv node
                    cost = max 8.0 (esFlops summ / fromIntegral (max 1 nElems))
                    trCost = esTranscFlops summ / fromIntegral (max 1 nElems)
                pure (SomeSIx sh, nElems, NKRunAccum, False, False, False, cost, trCost, 16, False, False, False, False, 8, Nothing, [], 0, Nothing, elemB, es)
              NRunST _ _ (STProgram stms _) -> do
                es <- concat <$> mapM (collectSTDeps nElems 1.0) stms
                let ex = stageExtraBytes dEnv node Nothing
                    stc = analyzeSTProgramCost dEnv elemB stms
                    totFl = stBlisFlops stc + stParFlops stc + stSerialFlops stc
                    totTr = stParTranscFlops stc + stSerialTranscFlops stc
                    cost = max 16.0 (totFl / fromIntegral (max 1 nElems))
                    trCost = totTr / fromIntegral (max 1 nElems)
                pure (SomeSIx sh, nElems, NKRunST, False, False, False, cost, trCost, 16, False, stHasWhile stc, False, False, 12, Nothing, [], ex, Just stc, elemB, es)
              NRunSTOut _ (STMultiCall _ stms _) _ -> do
                es <- concat <$> mapM (collectSTDeps nElems 1.0) stms
                let ex = stageExtraBytes dEnv node Nothing
                    stc = analyzeSTProgramCost dEnv elemB stms
                    totFl = stBlisFlops stc + stParFlops stc + stSerialFlops stc
                    totTr = stParTranscFlops stc + stSerialTranscFlops stc
                    cost = max 16.0 (totFl / fromIntegral (max 1 nElems))
                    trCost = totTr / fromIntegral (max 1 nElems)
                pure (SomeSIx sh, nElems, NKRunSTMulti, False, False, False, cost, trCost, 16, False, stHasWhile stc, False, False, 12, Nothing, [], ex, Just stc, elemB, es)
              NScan _ _ initE xs bC bX stepE -> do
                bumpMaxVar (binderId bC)
                bumpMaxVar (binderId bX)
                -- initE executes ONCE per scan, not once per element!
                let initMult = 1.0 / fromIntegral (max 1 nElems)
                eInit <- collectExprDeps Nothing initMult initE
                xsId <- visitNode xs
                eStep <- collectExprDeps Nothing 1.0 stepE
                let xsEdge = (xsId, True, True, 1.0, 0.0, Nothing, RoleScanInput)
                    summ = analyzeExprSummary dEnv stepE
                    cost = 2.0 + esFlops summ
                    trCost = esTranscFlops summ
                    rp = summaryRegPress summ + 2
                pure (SomeSIx sh, nElems, NKScanSeq, False, False, False, cost, trCost, 4 + esAstSize summ, esHasExpensiveOp summ, esHasWhile summ, esHasReduce summ, esHasRunST summ, rp, Nothing, [], 0, Nothing, elemB, xsEdge : eInit <> eStep)
              NAssocScan _ mspec _ xs -> do
                xsId <- visitNode xs
                let xsEdge = (xsId, True, True, 1.0, 0.0, Nothing, RoleScanInput)
                    ex = stageExtraBytes dEnv node Nothing
                    accB = max elemB (monoidSpecAccBytes mspec)
                    cost = max 6.0 (2.0 * fromIntegral (max 1 (accB `div` max 1 elemB)))
                pure (SomeSIx sh, nElems, NKAssocScan, False, False, False, cost, 0.0, 16, False, False, False, False, 4, Nothing, [], ex, Nothing, accB, [xsEdge])
              NContract _ _ spec -> do
                let hg = fromContractSpec dEnv spec
                    hwCm =
                      if callerCustomizedCm
                        then pcCostModel planCfg
                        else costModelFromHardwareFor (p1HardwareProfile cfg) (scalarName (Proxy @b)) elemB
                    topK =
                      if callerCustomizedTopK
                        then max 1 (pcTopK planCfg)
                        else max 1 (p1ContractTopK cfg)
                    effPlanCfg = planCfg {pcCostModel = hwCm, pcTopK = topK}
                    opsIndexed = zip [0 ..] (csOperands spec)
                    mkCtc tr m =
                      ContractTreeCandidate
                        { ctcTree = tr,
                          ctcScore = pmScore m,
                          ctcFlops = pmFlops m,
                          ctcExtraScratch = stageExtraBytes dEnv node (Just tr),
                          ctcLeafPrefs =
                            IM.fromList
                              [ (eid, leafPreferredAxis tr eid opLs)
                                | (eid, ContractOperand _ opLs) <- opsIndexed
                              ]
                        }
                    cands =
                      case (isRoot, mTreeOverride) of
                        (True, Just ovTree) ->
                          [mkCtc ovTree (evalTreeMetrics hwCm hg ovTree)]
                        _ ->
                          if length (csOperands spec) >= 3 && topK > 1
                            then case planTopK effPlanCfg hg of
                              [] ->
                                let tr = planContraction effPlanCfg hg
                                 in [mkCtc tr (evalTreeMetrics hwCm hg tr)]
                              pcs -> [mkCtc (pcTree pc) (pcMetrics pc) | pc <- pcs]
                            else
                              let tr = planContraction effPlanCfg hg
                               in [mkCtc tr (evalTreeMetrics hwCm hg tr)]
                    bestCtc = case cands of
                      (c : _) -> c
                      [] ->
                        let tr = planContraction effPlanCfg hg
                         in mkCtc tr (evalTreeMetrics hwCm hg tr)
                    tree = ctcTree bestCtc
                    ex = ctcExtraScratch bestCtc
                    trueFlopsPerOut =
                      max 4.0 (ctcFlops bestCtc / fromIntegral (max 1 nElems))
                opEdges <-
                  mapM
                    ( \(eid, ContractOperand opN opLs) -> do
                        srcId <- visitNode opN
                        let srcElems = max 1 (evalSIxSafe defDyn dEnv (rawNodeShape opN))
                            reuse = leafTiledReuse (p1TargetCUDA cfg) (hgVerts hg) tree eid
                            mult = reuse * (fromIntegral srcElems / fromIntegral (max 1 nElems))
                            prefAx = leafPreferredAxis tree eid opLs
                        pure (srcId, False, True, mult, 0.0, prefAx, RoleContractOp eid)
                    )
                    opsIndexed
                pure (SomeSIx sh, nElems, NKContract, False, False, False, trueFlopsPerOut, 0.0, 16, False, False, False, False, 16, Just tree, cands, ex, Nothing, elemB, opEdges)
              NKernelPrim _ call _ -> do
                argIds <- visitHNodeArgs (kcArgs call)
                curNodes <- gets esNodes
                let spec = kcSpec call
                    inPlaceSet = IS.fromList (map fst (kpInPlaceInitFrom spec))
                    es =
                      [ let srcSz = fromIntegral (max 1 (maybe 1 fgnNumElems (IM.lookup aid curNodes))) :: Double
                            mult = srcSz / fromIntegral (max 1 nElems)
                         in (aid, False, IS.member idx inPlaceSet, mult, 0.0, Nothing, RoleKernelArg idx)
                        | (idx, aid) <- zip [0 ..] argIds
                      ]
                    eff = kpPurity spec == PrimEffectful
                    ex = align64 (kpExtraScratchBytes spec dEnv)
                pure (SomeSIx sh, nElems, NKKernelPrim, False, False, eff, 16.0, 0.0, 16, False, False, False, False, 16, Nothing, [], ex, Nothing, elemB, es)
              NIterate _ stepsSh ctxs st diag initN stepBody -> do
                ctxIds <- visitHNodeArgs ctxs
                initId <- visitNode initN
                curNodes <- gets esNodes
                let depIds = initId : ctxIds
                    lockDigs = dig : [fgnDigest nd | aid <- depIds, Just nd <- [IM.lookup aid curNodes]]
                modify' (\stS -> stS {esRowMajorLocked = foldr Set.insert (esRowMajorLocked stS) lockDigs})
                let es =
                      [ let srcSz = fromIntegral (max 1 (maybe 1 fgnNumElems (IM.lookup aid curNodes))) :: Double
                            mult = srcSz / fromIntegral (max 1 nElems)
                         in (aid, False, False, mult, 0.0, Nothing, RoleExpr)
                        | aid <- depIds
                      ]
                    ex = iterateExtraBytes dEnv st diag elemB
                    nSteps = max 1 (evalSIxSafe defDyn dEnv stepsSh)
                    stepSumm = analyzeNodeSummary dEnv stepBody
                    stepElems = max 1 (evalSIxSafe defDyn dEnv (rawNodeShape stepBody))
                    stepFlops = max (fromIntegral stepElems * 4.0) (esFlops stepSumm)
                    estPerOut = max 64.0 ((fromIntegral nSteps * stepFlops) / fromIntegral (max 1 nElems))
                    estTrPerOut = (fromIntegral nSteps * esTranscFlops stepSumm) / fromIntegral (max 1 nElems)
                pure (SomeSIx sh, nElems, NKIterate, False, False, False, estPerOut, estTrPerOut, 16, False, False, False, False, 16, Nothing, [], ex, Nothing, elemB, es)
              NAnnotate {} -> error "extractFusionGraphMulti: impossible stripped NAnnotate"

          nid <- gets esNextId
          curNodesForVar <- gets esNodes
          let isSelfIterVar = case node of
                NInput _ nm _ -> nm == iterStepInputName || nm == iterStateInputName
                _ -> isEff
              isLoopVar =
                isSelfIterVar
                  || any (\(srcId, _, _, _, _, _, _) -> maybe False fgnIsLoopVariant (IM.lookup srcId curNodesForVar)) pendingEdges
              domKey = case domSh of
                SomeSIx dsh -> DomainKey domElems (sixDigest dsh)
              evalDimSpec (DimStatic k) = max 1 k
              evalDimSpec (DimDyn nm) = max 1 (Map.findWithDefault defDyn nm dEnv)
              nodeDims = case map evalDimSpec (sixFlatDims sh) of
                [] -> [1]
                ds -> ds
              fgNode =
                FGNode
                  { fgnId = nid,
                    fgnDigest = dig,
                    fgnRaw = SomeRawNode node,
                    fgnShape = domSh,
                    fgnDims = nodeDims,
                    fgnLayoutHint = mLayoutHint,
                    fgnDomain = domKey,
                    fgnNumElems = nElems,
                    fgnElemBytes = elemB,
                    fgnElemTag = scalarName (Proxy @b),
                    fgnComputeCost = compCost,
                    fgnTranscCost = transcCost,
                    fgnAstSize = astSz,
                    fgnHasExpensiveOp = hasExp,
                    fgnHasWhile = hasWhile,
                    fgnHasReduce = hasRed,
                    fgnHasST = hasSt,
                    fgnRegPressure = regPress,
                    fgnKind = kind,
                    fgnInlinable = inlinable,
                    fgnIsContigView = isContigView,
                    fgnIsEffectful = isEff,
                    fgnIsLoopVariant = isLoopVar,
                    fgnIsStatic = isSt,
                    fgnContractTree = mTree,
                    fgnContractTreeCands = treeCands,
                    fgnExtraScratch = extraB,
                    fgnSTCost = mSTCost,
                    fgnMonoidAccBytes = monAccB
                  }
              allDigs = case node of
                NKernelPrim _ call _ -> dig : kernelAllOutDigests call
                NRunSTOut _ call _ -> dig : stMultiAllOutDigests call
                _ -> [dig]
          modify' $ \st ->
            st
              { esNextId = nid + 1,
                esDigestToId = foldl' (\m d' -> Map.insert d' nid m) (esDigestToId st) allDigs,
                esNodes = IM.insert nid fgNode (esNodes st)
              }
          forM_ pendingEdges $ \(srcId, canC, canI, mult, sp, prefAx, role) ->
            addEdgeInfo srcId nid canC canI mult sp prefAx role
          pure nid

    visitHNodeArgs :: HNodeArgs VoidS specs -> State ExtractState [Int]
    visitHNodeArgs HNNil = pure []
    visitHNodeArgs (HNCons n rest) = (:) <$> visitNode n <*> visitHNodeArgs rest

    collectHExprDeps :: Maybe Int -> Double -> HExprArgs m ts -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectHExprDeps _ _ HANil = pure []
    collectHExprDeps mLoop mult (HACons e rest) =
      (<>) <$> collectExprDeps mLoop mult e <*> collectHExprDeps mLoop mult rest

    collectIxDeps :: Maybe Int -> Double -> RawIx m k -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectIxDeps mLoop mult = \case
      RIxVar v _ -> bumpMaxVar (nameId v) >> pure []
      RIxPair a b -> (<>) <$> collectIxDeps mLoop mult a <*> collectIxDeps mLoop mult b
      RIxFst p -> collectIxDeps mLoop mult p
      RIxSnd p -> collectIxDeps mLoop mult p
      RIxInL _ a -> collectIxDeps mLoop mult a
      RIxInR _ b -> collectIxDeps mLoop mult b
      RIxTag _ a -> collectIxDeps mLoop mult a
      RIxUntag a -> collectIxDeps mLoop mult a
      RIxApplyIso _ a -> collectIxDeps mLoop mult a
      RIxApplyPrism _ a -> collectIxDeps mLoop mult a
      RIxFromOrd _ e -> collectExprDeps mLoop mult e
      RIxConst {} -> pure []

    collectExprDeps :: Maybe Int -> Double -> RawExpr m b -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectExprDeps = collectExprDepsEnv IM.empty IM.empty

    collectExprDepsEnv ::
      IM.IntMap Int ->
      IM.IntMap (Double -> (Double, Double)) ->
      Maybe Int ->
      Double ->
      RawExpr m b ->
      State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectExprDepsEnv ordEnv condEnv mLoop mult = \case
      ELit {} -> pure []
      EScalarVar _ v _ -> bumpMaxVar (nameId v) >> pure []
      EOrd _ ix -> collectIxDeps mLoop mult ix
      EShapeSize {} -> pure []
      EUnOp _ _ x -> collectExprDepsEnv ordEnv condEnv mLoop mult x
      EBinOp _ _ x y -> (<>) <$> collectExprDepsEnv ordEnv condEnv mLoop mult x <*> collectExprDepsEnv ordEnv condEnv mLoop mult y
      ECmp _ _ x y -> (<>) <$> collectExprDepsEnv ordEnv condEnv mLoop mult x <*> collectExprDepsEnv ordEnv condEnv mLoop mult y
      ESelect _ c t f -> do
        let (mT, mF) = splitBranchMult ordEnv condEnv mult c
        e1 <- collectExprDepsEnv ordEnv condEnv mLoop mult c
        e2 <- collectExprDepsEnv ordEnv condEnv mLoop mT t
        e3 <- collectExprDepsEnv ordEnv condEnv mLoop mF f
        pure (e1 <> e2 <> e3)
      EIf _ c t f -> do
        let (mT, mF) = splitBranchMult ordEnv condEnv mult c
        e1 <- collectExprDepsEnv ordEnv condEnv mLoop mult c
        e2 <- collectExprDepsEnv ordEnv condEnv mLoop mT t
        e3 <- collectExprDepsEnv ordEnv condEnv mLoop mF f
        pure (e1 <> e2 <> e3)
      ELet _ b rhs body -> do
        bumpMaxVar (binderId b)
        let bid = binderId b
            ordEnv' = case exprOrdDomainSize ordEnv rhs of
              Just k -> IM.insert bid k ordEnv
              Nothing -> ordEnv
            condEnv' = case exprBranchSplitter ordEnv condEnv rhs of
              Just sp -> IM.insert bid sp condEnv
              Nothing -> condEnv
        e1 <- collectExprDepsEnv ordEnv condEnv mLoop mult rhs
        e2 <- collectExprDepsEnv ordEnv' condEnv' mLoop mult body
        pure (e1 <> e2)
      ECast _ x -> collectExprDepsEnv ordEnv condEnv mLoop mult x
      ERealPart _ x -> collectExprDepsEnv ordEnv condEnv mLoop mult x
      EImagPart _ x -> collectExprDepsEnv ordEnv condEnv mLoop mult x
      EMkComplex _ r im -> (<>) <$> collectExprDepsEnv ordEnv condEnv mLoop mult r <*> collectExprDepsEnv ordEnv condEnv mLoop mult im
      EIndex _ n ix -> do
        ixEs <- collectIxDeps mLoop mult ix
        case tryCloseNode n of
          Just closedN -> do
            srcId <- visitNode closedN
            let (is1to1, sp) = case mLoop of
                  Just lv -> case rawNodeShape n of
                    SIxUnit -> (True, 0.0)
                    _ -> ixGatherInfo lv ix
                  Nothing -> (False, 0.25)
                canC = is1to1 && mult == 1.0
            pure ((srcId, canC, True, mult, sp, Nothing, RoleExpr) : ixEs)
          Nothing -> pure ixEs
      EReduce _ _ rSh b body -> do
        bumpMaxVar (binderId b)
        let rSize = fromIntegral (max 1 (evalSIxSafe defDyn dEnv rSh))
        collectExprDepsEnv ordEnv condEnv Nothing (mult * rSize) body
      EScalarPrim _ _ args -> collectHExprDeps mLoop mult args
      EAnnotate _ _ x -> collectExprDepsEnv ordEnv condEnv mLoop mult x
      EReadSTRef {} -> pure []
      EReadMTab _ _ _ ix -> collectIxDeps mLoop mult ix
      ERunSTScalar _ (STProgram stms (RawExprS res)) -> do
        e1 <- concat <$> mapM (collectSTDeps 1 mult) stms
        e2 <- collectExprDepsEnv ordEnv condEnv Nothing mult res
        pure (e1 <> e2)
      EGuardedAffine _ _ ix b body -> do
        bumpMaxVar (binderId b)
        e1 <- collectIxDeps mLoop mult ix
        e2 <- collectExprDepsEnv ordEnv condEnv Nothing mult body
        pure (e1 <> e2)
      where
        exprOrdDomainSize :: IM.IntMap Int -> RawExpr m t -> Maybe Int
        exprOrdDomainSize oEnv = \case
          EAnnotate _ _ x -> exprOrdDomainSize oEnv x
          EOrd _ ixC -> Just (max 1 (evalSIxSafe defDyn dEnv (rawIxShape ixC)))
          EScalarVar _ v _ -> IM.lookup (nameId v) oEnv
          _ -> Nothing

        exprBranchSplitter :: IM.IntMap Int -> IM.IntMap (Double -> (Double, Double)) -> RawExpr m t -> Maybe (Double -> (Double, Double))
        exprBranchSplitter oEnv cEnv = \case
          EAnnotate _ _ x -> exprBranchSplitter oEnv cEnv x
          EScalarVar _ v _ -> IM.lookup (nameId v) cEnv
          ECmp _ CLt lhs (EShapeSize _ sa) -> do
            nTot <- exprOrdDomainSize oEnv lhs
            let nA = evalSIxSafe defDyn dEnv sa
            if nA > 0 && nA < nTot
              then
                let fT = fromIntegral nA / fromIntegral nTot
                    fF = fromIntegral (nTot - nA) / fromIntegral nTot
                 in Just (\m0 -> (m0 * fT, m0 * fF))
              else Nothing
          ECmp _ CEq lhs (ELit {}) -> do
            k <- exprOrdDomainSize oEnv lhs
            if k >= 2
              then
                let sl = 1.0 / fromIntegral k
                 in Just (\m0 -> (m0 * sl, m0 * (1.0 - sl)))
              else Nothing
          ECmp _ CEq (ELit {}) rhs -> do
            k <- exprOrdDomainSize oEnv rhs
            if k >= 2
              then
                let sl = 1.0 / fromIntegral k
                 in Just (\m0 -> (m0 * sl, m0 * (1.0 - sl)))
              else Nothing
          _ -> Nothing

        splitBranchMult :: IM.IntMap Int -> IM.IntMap (Double -> (Double, Double)) -> Double -> RawExpr m Bool -> (Double, Double)
        splitBranchMult oEnv cEnv m0 cond =
          case exprBranchSplitter oEnv cEnv cond of
            Just sp -> sp m0
            Nothing -> (m0, m0)

    collectAccDeps :: Double -> AccumStmt m k b -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectAccDeps mult = \case
      AccumWrite ix e -> (<>) <$> collectIxDeps Nothing mult ix <*> collectExprDeps Nothing mult e
      AccumParFor sh b body -> do
        bumpMaxVar (binderId b)
        let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
        concat <$> mapM (collectAccDeps (mult * sz)) body
      AccumWhen c body -> (<>) <$> collectExprDeps Nothing mult c <*> (concat <$> mapM (collectAccDeps mult) body)

    collectSliceDeps :: Double -> STMTabSlice m b -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectSliceDeps mult s =
      concat
        <$> mapM
          (collectExprDeps Nothing mult)
          [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    -- | Collect ST dependencies. @mult@ counts total executions of the current
    -- statement per invocation of the enclosing 'NRunST'\/'ERunSTScalar'; all
    -- emitted edge multiplicities are normalized by @1 / max 1 dstElems@ so
    -- @fgeMult@ is consistently per-dst-element across both 'STNewMTab' and
    -- scalar expression reads!
    collectSTDeps :: Int -> Double -> STStmt m -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectSTDeps dstElems mult =
      let exprMult = mult / fromIntegral (max 1 dstElems)
       in \case
            STNewRef r e -> do
              bumpMaxVar (nameId r)
              collectExprDeps Nothing exprMult e
            STWriteRef r e -> do
              bumpMaxVar (nameId r)
              collectExprDeps Nothing exprMult e
            STNewMTab tid mSh initN -> do
              bumpMaxVar (nameId tid)
              case tryCloseNode initN of
                Just closedInit -> do
                  srcId <- visitNode closedInit
                  let srcSz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv mSh)) :: Double
                      initMult = mult * (srcSz / fromIntegral (max 1 dstElems))
                  pure [(srcId, False, True, initMult, 0.0, Nothing, RoleSTInit (nameId tid))]
                Nothing -> pure []
            STWriteMTab _ _ ix e ->
              (<>) <$> collectIxDeps Nothing exprMult ix <*> collectExprDeps Nothing exprMult e
            STAtomicAddMTab _ _ ix e ->
              (<>) <$> collectIxDeps Nothing exprMult ix <*> collectExprDeps Nothing exprMult e
            STFor sh b body -> do
              bumpMaxVar (binderId b)
              let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
              concat <$> mapM (collectSTDeps dstElems (mult * sz)) body
            STWhile c body ->
              (<>) <$> collectExprDeps Nothing (exprMult * 8.0) c <*> (concat <$> mapM (collectSTDeps dstElems (mult * 8.0)) body)
            STWhen c body ->
              (<>) <$> collectExprDeps Nothing exprMult c <*> (concat <$> mapM (collectSTDeps dstElems mult) body)
            STParFor sh b body -> do
              bumpMaxVar (binderId b)
              let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
              concat <$> mapM (collectSTDeps dstElems (mult * sz)) body
            STReduce _ sh b body rid -> do
              bumpMaxVar (binderId b)
              bumpMaxVar (nameId rid)
              let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
              collectExprDeps Nothing (exprMult * sz) body
            STContractUpdate _ _ sA sB sC _ ->
              concat <$> mapM (collectSliceDeps exprMult) [sA, sB, sC]
