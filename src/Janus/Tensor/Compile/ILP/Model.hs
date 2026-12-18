{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Phase-1 MILP formulation (inspired by van Balen et al., arXiv:2407.13585,
-- extended to the entire @Janus.Tensor@ DSL) and cluster reconstruction:
--
-- * DAG extraction with zero-copy 'NAnnotate' elimination and 'IxIso'
--   ('IsoSwap' / 'IsoReshape' / tag) absorption into 'NContract' operands.
-- * Joint optimization of:
--     1. Vertical, horizontal, and diagonal cluster fusion across 'NFor',
--        'NReindex', 'NScan', 'NAssocScan', 'NScatter', 'NContract' epilogues,
--        and 'NRunST' frozen-copy epilogues.
--     2. Pull-inlining of gathers, 'IxIso', 'IxPrism', 'IxAffine' stencils
--        (via memory-safe 'EGuardedAffine'), 'NContract' leaf prologues, and
--        'STNewMTab' initializers, with exact linearized transitive work
--        duplication (@evals_uv >= alpha_uv * e_v - M * (1 - r_uv)@).
--     3. Sound acyclicity via cluster timestamps (@pi_u@) and earliest
--        inlined-body timestamps (@tau_u@) with zero cubic transitivity rows.
module Janus.Tensor.Compile.ILP.Model
  ( ILPPhase1Config (..),
    SomeRawNode (..),
    DomainKey (..),
    NodeKind (..),
    EdgeRole (..),
    FGNode (..),
    FGEdge (..),
    FusionGraph (..),
    extractFusionGraph,
    extractFusionGraphMulti,
    Phase1Solution (..),
    solvePhase1Fusion,
    solvePhase1Greedy,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (forM_, when)
import Control.Monad.State.Strict (State, gets, modify', runState)
import qualified Data.ByteString as BS
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (elemIndex, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Ord (Down (..))
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Foreign.Storable (Storable (sizeOf))
import qualified Unsafe.Coerce
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    GPUProfile (..),
    HardwareProfile (..),
    PerfCalibrationSource (..),
    cpuEffectiveBandwidth,
    gpuEffectiveBandwidth,
    hardwareMemBandwidth,
  )
import Janus.CBits.HiGHS (HighsSense (..), HighsSolveStatus (..))
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.Algebra.GraphDecomp
  ( CospanF (..),
    CospanTree (..),
    DagView (..),
    RepeatSpec (..),
    decomposeDag,
    defaultDecompConfig,
  )
import Janus.Tensor.Compile.Algebra.Lattice
  ( Interval (..),
    intRange,
  )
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
    matchRootDisjointSlices,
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
import Janus.Tensor.Compile.Fuse (absorbIsoOperand)
import Janus.Tensor.Compile.FusionAlgebra
  ( RowLocalCandidate (..),
    defaultRowLocalBudget,
    materializeAssocScanUnpack,
    materializeRowLocalCluster,
  )
import Janus.Tensor.Compile.DagWalk
  ( ExprSummary (..),
    STCostSummary (..),
    analyzeExprSummary,
    analyzeNodeSummary,
    analyzeSTProgramCost,
  )
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    evalSIxSafe,
    exprContainsReduce,
    exprContainsST,
    exprRegPressure,
    icPeakFlopsFor,
    icTranscFlopsFor,
    isPureContigViewExpr,
    ixGatherInfo,
    ixIsSimpleVar,
    layoutAccessPenaltyBytes,
    layoutIndexAluFlops,
    morphGatherPenalty,
  )
import Janus.Tensor.Compile.ILP.Solver
  ( Cut (..),
    MILPBuilder,
    MILPSolution (..),
    SolverConfig (..),
    VarId,
    addBinaryVar,
    addContVar,
    addObjCoeff,
    addRowEq,
    addRowGe,
    addRowLe,
    cutGe,
    cutLe,
    setVarHint,
    solveMILPWithLazyCuts,
    varBool,
    varValue,
  )
import Janus.Tensor.Compile.Layout
  ( DiagMode (..),
    PadSpec (..),
    TensorLayout (..),
    bandedDiagonalLayout,
    candidateLayoutsForShapeWithPrefs,
    layoutHintAttrKey,
    layoutIsRowMajor,
    layoutPhysicalSize,
    packedLowerTriLayout,
    packedUpperTriLayout,
    rowMajorLayout,
  )
import Janus.Tensor.Compile.Schedule (STMTabPlan (..), align64, analyzeSTMTabPlan, assocScanCPUScratchBytes, iterateExtraBytes, kernelOutEntries, stMultiOutEntries, stageExtraBytes)
import Janus.Tensor.Compile.Verified
  ( DigestAliases,
    digestAliasesToMap,
    emptyDigestAliases,
    insertDigestAliasOrKeep,
    resolveDigestKey,
    unionDigestAliases,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    Hypergraph (..),
    PlanMetrics (..),
    costModelFromHardware,
    costModelFromHardwareFor,
    evalTreeMetrics,
    fromContractSpec,
  )
import Janus.Tensor.Contract.Plan (PlanCandidate (..), PlanConfig (..), planContraction, planTopK)
import Janus.Tensor.Custom (KernelPrimSpec (..), PrimPurity (..))
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder,
    S (..),
    Scope,
    VarRole (..),
    binderExt,
    binderId,
    dExtTrans,
    emptyScope,
    extendScope,
    extendScopeTo,
    nameId,
    nameOf,
    sinkName,
    sinkScope,
    unsafeAdvanceScope,
    unsafeFreshBinderIn,
    unsafeNameInScope,
    withDistinctExt,
    withFresh,
    pattern Binder,
  )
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
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    SomeRawNode (..),
    iterStateInputName,
    iterStepInputName,
    kernelAllOutDigests,
    mkAnnotateExpr,
    mkBinOp,
    mkCast,
    mkCmp,
    mkContract,
    mkGuardedAffine,
    mkIf,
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
    stMultiAllOutDigests,
    tryCloseNode,
  )
import Janus.Tensor.Index
  ( DimEnv,
    DimSpec (..),
    IxIso (..),
    IxKind (IxProd),
    IxMorph (..),
    SIx (..),
    SomeSIx (..),
    eqSIx,
    isOrdinalIdentityIso,
    sixDigest,
    sixEvalSize,
    sixFlatDims,
    sixStaticSize,
  )
import Janus.Tensor.Subst (substSingleIx, substSingleIxInIx)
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
    fgnIterSteps :: !Int,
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
    fgRootId :: !Int,
    fgRootIds :: !IS.IntSet,
    fgRootList :: ![Int],
    fgAliases :: !DigestAliases,
    fgRowMajorLocked :: !(Set.Set Digest),
    fgAllStatic :: !Bool,
    fgMaxVarId :: !Int,
    fgDimEnv :: !DimEnv
  }

--------------------------------------------------------------------------------
-- 2. Preprocessing: Zero-Copy NAnnotate & Identity-Iso Aliasing
--------------------------------------------------------------------------------

data SomeTypedNode a where
  SomeTypedNode :: !(RawNode VoidS j a) -> SomeTypedNode a

isNInputNode :: RawNode n j a -> Bool
isNInputNode (NInput {}) = True
isNInputNode _ = False

-- | Strip outer 'NAnnotate' layers AND zero-copy ordinal-identity 'NReindex'
-- views ('IsoRefl', 'IsoAssocL'/'R', 'IsoUnit*', 'IsoTag'/'Untag', 'IsoReshape',
-- and 'IsoProd'/'IsoSum'/'IsoComp' of identity isos), returning the underlying
-- node, recorded aliases, outermost explicit 'TensorLayout' hint, and any base
-- digests whose physical layout must stay canonical row-major because a
-- shape-changing reshape/unit-iso aliases them.
stripZeroCopyViews ::
  forall i a.
  (TensorScalar a) =>
  Bool -> -- isRoot (never strip NReindex directly wrapping NInput at root!)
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
-- inside a planned 'ContractionTree' (LHS streams @bsK@ innermost; RHS streams
-- @bsN@ innermost).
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

-- | Compute the true tiled evaluation reuse factor of leaf operand @targetEid@
-- inside a planned 'ContractionTree' (how many times each element of that leaf
-- is evaluated when packed into CPU BLIS L1/L2 panels or CUDA @__shared__@ tiles).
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
-- 3. Fusion Graph Extraction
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
              -- Can cluster ONLY if EVERY reference from dst to src is cluster-compatible!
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

-- | Extract a deduplicated, topologically-numbered 'FusionGraph' from any
-- 'RawNode' DAG, stripping 'NAnnotate' aliases and absorbing zero-copy
-- 'IxIso' transposes into 'NContract' operands.
extractFusionGraph ::
  forall i a.
  (TensorScalar a) =>
  ILPPhase1Config ->
  PlanConfig ->
  DimEnv ->
  RawNode VoidS i a ->
  FusionGraph
extractFusionGraph cfg planCfg dEnv root0 =
  extractFusionGraphMulti cfg planCfg dEnv [SomeRawNode root0]

-- | Extract a shared 'FusionGraph' over multiple output roots (e.g., joint
-- reverse-mode AD @(loss, dW_1, ..., dW_L)@), keeping every requested root
-- manifest and directly written to caller-owned output buffers.
extractFusionGraphMulti ::
  ILPPhase1Config ->
  PlanConfig ->
  DimEnv ->
  [SomeRawNode] ->
  FusionGraph
extractFusionGraphMulti cfg planCfg dEnv roots0 =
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
      primaryRoot = case rootIds of
        (r : _) -> r
        [] -> error "extractFusionGraphMulti: empty root list"
      -- Post-process edge flags with complete node knowledge (inlinability & domain match)
      finalEdges = map (finalizeEdge (esNodes finSt)) (Map.elems (esEdgeMap finSt))
   in FusionGraph
        { fgNodes = esNodes finSt,
          fgEdges = finalEdges,
          fgRootId = primaryRoot,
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

    finalizeEdge :: IM.IntMap FGNode -> FGEdge -> FGEdge
    finalizeEdge nodeMap e =
      let srcN = nodeMap IM.! fgeSrc e
          dstN = nodeMap IM.! fgeDst e
          sameDom = fgnDomain srcN == fgnDomain dstN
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
          -- For NKFor consuming NKContract / NKRunST / NKScanSeq / NKAssocScan,
          -- clustering is allowed when domains match and all accesses are 1-to-1!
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
          canInl =
            fgeCanInline e
              && fgnInlinable srcN
       in e {fgeCanCluster = canClus, fgeCanInline = canInl}

    visitNode :: forall j b. (TensorScalar b) => RawNode VoidS j b -> State ExtractState Int
    visitNode = visitNodeWith False

    visitNodeWith :: forall j b. (TensorScalar b) => Bool -> RawNode VoidS j b -> State ExtractState Int
    visitNodeWith isRoot raw0 =
      case stripZeroCopyViews isRoot raw0 of
        (SomeTypedNode node0, annAliases, mLayoutHint, lockedDigs) ->
          visitUnwrapped node0 annAliases mLayoutHint lockedDigs

    visitUnwrapped ::
      forall j b.
      (TensorScalar b) =>
      RawNode VoidS j b ->
      [(Digest, Digest)] ->
      Maybe TensorLayout ->
      [Digest] ->
      State ExtractState Int
    visitUnwrapped node0 annAliases mLayoutHint lockedDigs = do
      forM_ annAliases (uncurry recordAlias)
      forM_ lockedDigs $ \ld ->
        modify' (\st -> st {esRowMajorLocked = Set.insert ld (esRowMajorLocked st)})
      -- Absorb zero-copy IsoSwap / IsoProd / IsoReshape into NContract operands
      let node = case node0 of
            NContract _ sr spec ->
              let ops' = map absorbIsoOperand (csOperands spec)
                  spec' = spec {csOperands = ops'}
                  n' = mkContract sr spec'
               in n'
            other -> other
      when (rawNodeDigest node /= rawNodeDigest node0) $
        recordAlias (rawNodeDigest node0) (rawNodeDigest node)
      let dig = rawNodeDigest node
      mExisting <- gets (Map.lookup dig . esDigestToId)
      case mExisting of
        Just nid -> pure nid
        Nothing -> do
          let sh = rawNodeShape node
              nElems = max 1 (evalSIxSafe defDyn dEnv sh)
              elemB = sizeOf (undefined :: b)
              isSt = isJust (sixStaticSize sh)
          modify' (\st -> st {esAllStatic = esAllStatic st && isSt})
          -- First visit dependencies (ensuring topological numbering: srcId < dstId)
          (domSh, domElems, kind, inlinable, isContigView, isEff, compCost, transcCost, regPress, mTree, treeCands, extraB, mSTCost, iterSteps, monAccB, pendingEdges) <-
            case node of
              NInput {} ->
                pure (SomeSIx sh, nElems, NKInput, False, False, False, 0.0, 0.0, 1, Nothing, [], 0, Nothing, 1, elemB, [])
              NFor _ _ b body -> do
                let v = binderId b
                bumpMaxVar v
                es <- collectExprDeps (Just v) 1.0 body
                let summ = analyzeExprSummary dEnv body
                    hasST = esHasRunST summ
                    hasRed = esHasReduce summ
                    isView = not hasST && not hasRed && isPureContigViewExpr v body
                    cost = if isView then 0.05 else max 0.5 (esFlops summ)
                    trCost = if isView then 0.0 else esTranscFlops summ
                    rp = if isView then 1 else exprRegPressure body
                pure (SomeSIx sh, nElems, NKFor, not hasST && not hasRed, isView, False, cost, trCost, rp, Nothing, [], 0, Nothing, 1, elemB, es)
              NReindex _ morph inner -> do
                srcId <- visitNode inner
                let sp = morphGatherPenalty morph
                    -- For MorphAffine/Prism/Iso, cost of index arithmetic per element
                    cost = 2.0 + sp * 2.0
                    edge = (srcId, False, True, 1.0, sp, Nothing, RoleExpr)
                pure (SomeSIx sh, nElems, NKReindex, True, False, False, cost, 0.0, 2, Nothing, [], 0, Nothing, 1, elemB, [edge])
              NScatter _ _ _ sj b dstIx valE -> do
                let v = binderId b
                bumpMaxVar v
                let nSrc = max 1 (evalSIxSafe defDyn dEnv sj)
                e1 <- collectIxDeps (Just v) 1.0 dstIx
                e2 <- collectExprDeps (Just v) 1.0 valE
                let summ = analyzeExprSummary dEnv valE
                    cost = 4.0 + esFlops summ
                    trCost = esTranscFlops summ
                    rp = exprRegPressure valE + 2
                pure (SomeSIx sj, nSrc, NKScatter, False, False, False, cost, trCost, rp, Nothing, [], 0, Nothing, 1, elemB, e1 <> e2)
              NRunAccum _ _ _ (AccumProgram stms) -> do
                es <- concat <$> mapM (collectAccDeps 1.0) stms
                let summ = analyzeNodeSummary dEnv node
                    cost = max 8.0 (esFlops summ / fromIntegral (max 1 nElems))
                    trCost = esTranscFlops summ / fromIntegral (max 1 nElems)
                pure (SomeSIx sh, nElems, NKRunAccum, False, False, False, cost, trCost, 8, Nothing, [], 0, Nothing, 1, elemB, es)
              NRunST _ _ (STProgram stms _) -> do
                es <- concat <$> mapM (collectSTDeps nElems 1.0) stms
                let ex = stageExtraBytes dEnv node Nothing
                    stc = analyzeSTProgramCost dEnv elemB stms
                    totFl = stBlisFlops stc + stParFlops stc + stSerialFlops stc
                    totTr = stParTranscFlops stc + stSerialTranscFlops stc
                    cost = max 16.0 (totFl / fromIntegral (max 1 nElems))
                    trCost = totTr / fromIntegral (max 1 nElems)
                pure (SomeSIx sh, nElems, NKRunST, False, False, False, cost, trCost, 12, Nothing, [], ex, Just stc, 1, elemB, es)
              NRunSTOut _ (STMultiCall _ stms _) _ -> do
                es <- concat <$> mapM (collectSTDeps nElems 1.0) stms
                let ex = stageExtraBytes dEnv node Nothing
                    stc = analyzeSTProgramCost dEnv elemB stms
                    totFl = stBlisFlops stc + stParFlops stc + stSerialFlops stc
                    totTr = stParTranscFlops stc + stSerialTranscFlops stc
                    cost = max 16.0 (totFl / fromIntegral (max 1 nElems))
                    trCost = totTr / fromIntegral (max 1 nElems)
                pure (SomeSIx sh, nElems, NKRunSTMulti, False, False, False, cost, trCost, 12, Nothing, [], ex, Just stc, 1, elemB, es)
              NScan _ _ initE xs bC bX stepE -> do
                bumpMaxVar (binderId bC)
                bumpMaxVar (binderId bX)
                eInit <- collectExprDeps Nothing 1.0 initE
                xsId <- visitNode xs
                eStep <- collectExprDeps Nothing 1.0 stepE
                let xsEdge = (xsId, True, True, 1.0, 0.0, Nothing, RoleScanInput)
                    summ = analyzeExprSummary dEnv stepE
                    cost = 2.0 + esFlops summ
                    trCost = esTranscFlops summ
                    rp = exprRegPressure stepE + 2
                pure (SomeSIx sh, nElems, NKScanSeq, False, False, False, cost, trCost, rp, Nothing, [], 0, Nothing, 1, elemB, xsEdge : eInit <> eStep)
              NAssocScan _ mspec _ xs -> do
                xsId <- visitNode xs
                let xsEdge = (xsId, True, True, 1.0, 0.0, Nothing, RoleScanInput)
                    ex = stageExtraBytes dEnv node Nothing
                    accB = max elemB (monoidSpecAccBytes mspec)
                    cost = max 6.0 (2.0 * fromIntegral (max 1 (accB `div` max 1 elemB)))
                pure (SomeSIx sh, nElems, NKAssocScan, False, False, False, cost, 0.0, 4, Nothing, [], ex, Nothing, 1, accB, [xsEdge])
              NContract _ _ spec -> do
                let hg = fromContractSpec dEnv spec
                    hwCm = costModelFromHardwareFor (p1HardwareProfile cfg) (scalarName (Proxy @b)) elemB
                    topK = max 1 (p1ContractTopK cfg)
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
                      [] -> error "extractFusionGraph: empty contraction candidates"
                    tree = ctcTree bestCtc
                    ex = ctcExtraScratch bestCtc
                    trueFlopsPerOut =
                      max 4.0 (ctcFlops bestCtc / fromIntegral (max 1 nElems))
                opEdges <-
                  mapM
                    ( \(eid, ContractOperand opN opLs) -> do
                        srcId <- visitNode opN
                        let srcElems = max 1 (evalSIxSafe defDyn dEnv (rawNodeShape opN))
                            -- True tiled panel/CTA reuse factor (so relEdgeMult == reuse
                            -- and readCostOf accounts for exact physical bytes read!).
                            reuse = leafTiledReuse (p1TargetCUDA cfg) (hgVerts hg) tree eid
                            mult = reuse * (fromIntegral srcElems / fromIntegral (max 1 nElems))
                            prefAx = leafPreferredAxis tree eid opLs
                        pure (srcId, False, True, mult, 0.0, prefAx, RoleContractOp eid)
                    )
                    opsIndexed
                pure (SomeSIx sh, nElems, NKContract, False, False, False, trueFlopsPerOut, 0.0, 16, Just tree, cands, ex, Nothing, 1, elemB, opEdges)
              NKernelPrim _ call _ -> do
                argIds <- visitHNodeArgs (kcArgs call)
                curNodes <- gets esNodes
                let spec = kcSpec call
                    inPlaceSet = IS.fromList (map fst (kpInPlaceInitFrom spec))
                    es =
                      [ let srcSz = fromIntegral (max 1 (fgnNumElems (curNodes IM.! aid))) :: Double
                            mult = srcSz / fromIntegral (max 1 nElems)
                         in (aid, False, IS.member idx inPlaceSet, mult, 0.0, Nothing, RoleKernelArg idx)
                        | (idx, aid) <- zip [0 ..] argIds
                      ]
                    eff = kpPurity spec == PrimEffectful
                    ex = align64 (kpExtraScratchBytes spec dEnv)
                pure (SomeSIx sh, nElems, NKKernelPrim, False, False, eff, 16.0, 0.0, 16, Nothing, [], ex, Nothing, 1, elemB, es)
              NIterate _ stepsSh ctxs st diag initN stepBody -> do
                ctxIds <- visitHNodeArgs ctxs
                initId <- visitNode initN
                curNodes <- gets esNodes
                let depIds = initId : ctxIds
                    lockDigs = dig : [fgnDigest (curNodes IM.! aid) | aid <- depIds]
                modify' (\stS -> stS {esRowMajorLocked = foldr Set.insert (esRowMajorLocked stS) lockDigs})
                let es =
                      [ let srcSz = fromIntegral (max 1 (fgnNumElems (curNodes IM.! aid))) :: Double
                            mult = srcSz / fromIntegral (max 1 nElems)
                         in (aid, False, False, mult, 0.0, Nothing, RoleExpr)
                        | aid <- depIds
                      ]
                    ex = iterateExtraBytes planCfg dEnv st diag elemB stepBody
                    nSteps = max 1 (evalSIxSafe defDyn dEnv stepsSh)
                    stepSumm = analyzeNodeSummary dEnv stepBody
                    stepElems = max 1 (evalSIxSafe defDyn dEnv (rawNodeShape stepBody))
                    stepFlops = max (fromIntegral stepElems * 4.0) (esFlops stepSumm)
                    estPerOut = max 64.0 ((fromIntegral nSteps * stepFlops) / fromIntegral (max 1 nElems))
                    estTrPerOut = (fromIntegral nSteps * esTranscFlops stepSumm) / fromIntegral (max 1 nElems)
                pure (SomeSIx sh, nElems, NKIterate, False, False, False, estPerOut, estTrPerOut, 16, Nothing, [], ex, Nothing, nSteps, elemB, es)
              NAnnotate {} -> error "extractFusionGraph: impossible stripped NAnnotate"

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
              (astSz, hasExp, hasWhile, hasRed, hasSt) = case node of
                NFor _ _ _ body ->
                  if isContigView
                    then (1, False, False, False, False)
                    else
                      let sm = analyzeExprSummary dEnv body
                       in (esAstSize sm, esHasExpensiveOp sm, esHasWhile sm, esHasReduce sm, esHasRunST sm)
                NReindex {} -> (2, False, False, False, False)
                NScatter _ _ _ _ _ _ valE ->
                  let sm = analyzeExprSummary dEnv valE
                   in (4 + esAstSize sm, esHasExpensiveOp sm, esHasWhile sm, esHasReduce sm, esHasRunST sm)
                NScan _ _ _ _ _ _ stepE ->
                  let sm = analyzeExprSummary dEnv stepE
                   in (4 + esAstSize sm, esHasExpensiveOp sm, esHasWhile sm, esHasReduce sm, esHasRunST sm)
                _ -> (16, False, maybe False stHasWhile mSTCost, False, False)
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
                    fgnIterSteps = iterSteps,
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
                 in Just (\m0 -> (min m0 sl, max sl (m0 - sl)))
              else Nothing
          ECmp _ CEq (ELit {}) rhs -> do
            k <- exprOrdDomainSize oEnv rhs
            if k >= 2
              then
                let sl = 1.0 / fromIntegral k
                 in Just (\m0 -> (min m0 sl, max sl (m0 - sl)))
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

    collectSTDeps :: Int -> Double -> STStmt m -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectSTDeps dstElems mult = \case
      STNewRef _ e -> collectExprDeps Nothing mult e
      STWriteRef _ e -> collectExprDeps Nothing mult e
      STNewMTab tid mSh initN ->
        case tryCloseNode initN of
          Just closedInit -> do
            srcId <- visitNode closedInit
            let srcSz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv mSh)) :: Double
                initMult = mult * (srcSz / fromIntegral (max 1 dstElems))
            pure [(srcId, False, True, initMult, 0.0, Nothing, RoleSTInit (nameId tid))]
          Nothing -> pure []
      STWriteMTab _ _ ix e -> (<>) <$> collectIxDeps Nothing mult ix <*> collectExprDeps Nothing mult e
      STAtomicAddMTab _ _ ix e -> (<>) <$> collectIxDeps Nothing mult ix <*> collectExprDeps Nothing mult e
      STFor sh b body -> do
        bumpMaxVar (binderId b)
        let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
        concat <$> mapM (collectSTDeps dstElems (mult * sz)) body
      STWhile c body ->
        (<>) <$> collectExprDeps Nothing (mult * 8.0) c <*> (concat <$> mapM (collectSTDeps dstElems (mult * 8.0)) body)
      STWhen c body ->
        (<>) <$> collectExprDeps Nothing mult c <*> (concat <$> mapM (collectSTDeps dstElems mult) body)
      STParFor sh b body -> do
        bumpMaxVar (binderId b)
        let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
        concat <$> mapM (collectSTDeps dstElems (mult * sz)) body
      STReduce _ sh b body _ -> do
        bumpMaxVar (binderId b)
        let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
        collectExprDeps Nothing (mult * sz) body
      STContractUpdate _ _ sA sB sC _ ->
        concat <$> mapM (collectSliceDeps mult) [sA, sB, sC]

--------------------------------------------------------------------------------
-- 4. Phase-1 MILP Construction (van Balen et al. 2024 + Full DSL Extension)
--------------------------------------------------------------------------------

data Phase1Vars s = Phase1Vars
  { pvX :: !(Map.Map (Int, Int) (VarId s)), -- cluster separation x_uv (0 = fused, 1 = separate)
    pvH :: !(Map.Map (Int, Int) (VarId s)), -- horizontal separation h_uv (0 = fused, 1 = separate)
    pvR :: !(Map.Map (Int, Int) (VarId s)), -- pull-inlining r_uv (1 = inline u into v)
    pvM :: !(IM.IntMap (VarId s)), -- manifestness m_u
    pvExec :: !(IM.IntMap (VarId s)), -- executed as cluster node exec_u
    pvPi :: !(IM.IntMap (VarId s)), -- cluster topological rank pi_u
    pvTau :: !(IM.IntMap (VarId s)), -- earliest inlined-body rank tau_u
    pvEval :: !(IM.IntMap (VarId s)), -- total element evaluations e_u
    pvEdgeEval :: !(Map.Map (Int, Int) (VarId s)), -- per-inlined-edge evaluations evals_uv
    pvTree :: !(IM.IntMap [(ContractTreeCandidate, VarId s)]), -- SOS1 top-K contraction-tree choice t_{v,k}
    pvLayout :: !(IM.IntMap [(TensorLayout, VarId s)]), -- one-hot N-D physical layout choice l_{u,p}
    pvRL :: !(Map.Map (Int, Int) (VarId s)), -- EMRowLocal binary rl_uv (1 = co-locate in ClusterRowLocal)
    pvAU :: !(Map.Map (Int, Int) (VarId s)), -- EMAssocUnpack binary au_uv (1 = attach unpack v to AssocScan u)
    pvZeroCopyTr :: !(IM.IntMap [(Int, [Int], VarId s)]), -- EMZeroCopyAlias N-D layout-matching transpose
    pvRootDPS :: !(IM.IntMap (Int, [(Digest, Int, Int)], VarId s)), -- EMZeroCopyAlias root-slice DPS
    pvSTHandoff :: !(Map.Map (Int, Int) (VarId s)), -- EMZeroCopyAlias in-place ST handoff
    pvLargeDomGroups :: ![[Int]], -- domain groups with |grp| > 10 for exact lazy triangle cuts
    pvConflictAnchors :: ![(Int, Int)], -- same-component conflicting anchor pairs enforced via Big-M-free lazy multicuts
    pvObjOffset :: !Double -- exact constant offset for shifted negative bonuses & root output writes
  }

-- | Anchor category for mutual-exclusion checks within a shared domain.
data AnchorClass
  = AnchorNone
  | AnchorScanSeq
  | AnchorScatter
  | AnchorSingleton !Int -- NContract, NRunST, NAssocScan (CUDA): at most 1 per cluster
  deriving stock (Eq, Ord, Show)

nodeAnchorClass :: Bool -> FGNode -> AnchorClass
nodeAnchorClass targetCUDA n = case fgnKind n of
  NKScanSeq -> AnchorScanSeq
  NKAssocScan -> if targetCUDA then AnchorSingleton (fgnId n) else AnchorScanSeq
  NKScatter -> AnchorScatter
  NKContract -> AnchorSingleton (fgnId n)
  NKRunST -> AnchorSingleton (fgnId n)
  _ -> AnchorNone

anchorsCanCoexist :: AnchorClass -> AnchorClass -> Bool
anchorsCanCoexist AnchorNone _ = True
anchorsCanCoexist _ AnchorNone = True
anchorsCanCoexist AnchorScanSeq AnchorScanSeq = True
anchorsCanCoexist AnchorScatter AnchorScatter = True
anchorsCanCoexist _ _ = False

-- | Compute tight upper bounds on relative element evaluation multiplicity
-- @mul_u^max = e_u^max / |D_u|@ via reverse topological pass, combining graph
-- fanout with the economic break-even cap (any solution recomputing a node far
-- beyond the cost of materializing + reading + launching it is strictly
-- dominated). This keeps Big-M constants in @mulEdge_uv >= relMult_uv * mul_v - M_uv * (1 - r_uv)@
-- small and LP relaxations tight even on deep FFT butterfly / MLP chains.
computeMaxMuls ::
  (FGEdge -> Bool) ->
  (FGNode -> Double) ->
  (FGNode -> Double) ->
  FusionGraph ->
  IM.IntMap Double
computeMaxMuls canInlEdge compCostOf matBoundOf fg =
  let nodes = IM.elems (fgNodes fg)
      outAdj =
        foldl'
          (\m e -> IM.insertWith (++) (fgeSrc e) [e] m)
          IM.empty
          (fgEdges fg)
      domSz nid = fromIntegral (max 1 (fgnNumElems (fgNodes fg IM.! nid))) :: Double
      -- Reverse topological order (largest node ID = root first)
      revIds = reverse (map fgnId nodes)
      step acc nid =
        let n = fgNodes fg IM.! nid
            srcSz = domSz nid
            fromConsumers =
              sum
                [ let dstSz = domSz (fgeDst e)
                      relMult = fgeMult e * (dstSz / srcSz)
                   in relMult * IM.findWithDefault 1.0 (fgeDst e) acc
                  | e <- IM.findWithDefault [] nid outAdj,
                    canInlEdge e
                ]
            cc = compCostOf n
            econCap =
              if cc > 0.0
                then max 16.0 (1.0 + 4.0 * (matBoundOf n / cc))
                else 1.0e4
            bound = min econCap (min 1.0e4 (1.0 + fromConsumers))
         in IM.insert nid bound acc
   in foldl' step IM.empty revIds

-- | Build the Phase-1 joint fusion/gather/manifestation/layout MILP (branded by phantom @s@).
buildPhase1MILP ::
  forall s.
  ILPPhase1Config ->
  FusionGraph ->
  MILPBuilder s (Phase1Vars s)
buildPhase1MILP cfg fg = do
  let cm = p1CostModel cfg
      nodes = IM.elems (fgNodes fg)
      nNodes = length nodes
      edges = fgEdges fg
      edgeMap = Map.fromList [((fgeSrc e, fgeDst e), e) | e <- edges]
      rootIds = fgRootIds fg
      domSzOf n = fromIntegral (max 1 (fgnNumElems n)) :: Double

      -- Tight upper bound on cluster rank pi_u: longest DAG path + number of
      -- anchor/effectful nodes (which can add extra ordering edges), capped at nNodes.
      -- Much tighter than nNodes + 1 on wide/branching graphs (NN.step, Sch.strang).
      inAdjAll =
        foldl'
          (\m e -> IM.insertWith (++) (fgeDst e) [fgeSrc e] m)
          IM.empty
          edges
      dagDepth =
        let step acc nid =
              let d =
                    case IM.findWithDefault [] nid inAdjAll of
                      [] -> 0 :: Int
                      ps -> 1 + maximum [IM.findWithDefault 0 p acc | p <- ps]
               in IM.insert nid d acc
            depths = foldl' step IM.empty (map fgnId nodes)
         in if IM.null depths then 1 else maximum (IM.elems depths)
      nExtraOrder =
        length
          [ ()
            | n <- nodes,
              nodeAnchorClass (p1TargetCUDA cfg) n /= AnchorNone || fgnIsEffectful n
          ]
      maxRank = max 1 (min nNodes (dagDepth + nExtraOrder))
      bigM = fromIntegral (max 2 (maxRank + 1)) :: Double

      -- Cost scale: 10-nanosecond units (1e8) so small graphs have costs >= 3e-4
      -- and large graphs stay <= 2e5 (zero HiGHS small/large cost warnings).
      timeScale = 1.0e8 :: Double
      -- Cache-tier-aware effective memory bandwidth (rewarding L1/L2/L3-resident
      -- working sets smoothly relative to DRAM/HBM without overriding custom weights).
      -- Evaluates cache residency against the R+W working-set footprint (2 * bytes).
      tierBwFor bytes =
        let hw0 = p1HardwareProfile cfg
            baseBw = max 1.0 (hardwareMemBandwidth hw0)
            workBytes = max 64 (2 * bytes)
            effHwBw = case hw0 of
              HWProfileCPU cp -> cpuEffectiveBandwidth cp workBytes
              HWProfileGPU gp -> gpuEffectiveBandwidth gp workBytes
            isMeasured = case hw0 of
              HWProfileCPU cp -> cpuPerfSource cp == PerfMeasured
              HWProfileGPU gp -> gpuPerfSource gp == PerfMeasured
            capRatio = if isMeasured then 16.0 else 3.5
            ratio = min capRatio (max 1.0 (effHwBw / baseBw))
         in max 1.0 (icMemBandwidth cm) * ratio
      -- Precision- and parallelism-aware effective compute throughput per node.
      effAluFlopsOf n = effStdPeak n
      gpuSMCount = case p1HardwareProfile cfg of
        HWProfileGPU gp -> max 1 (gpuNumSMs gp)
        HWProfileCPU _ -> 64
      cpuCoreSimd n = case p1HardwareProfile cfg of
        HWProfileCPU cp ->
          ( max 1 (cpuNumCores cp),
            max 1 (cpuSimdBytes cp `div` max 1 (fgnElemBytes n))
          )
        HWProfileGPU _ -> (1, 4)
      effOccGPU n =
        let fullSatElems = fromIntegral (gpuSMCount * 256) :: Double
         in min 1.0 (max (1.0 / fromIntegral gpuSMCount) (domSzOf n / fullSatElems))
      effStdPeak n =
        let basePeak = max 1.0 (icPeakFlopsFor cm (fgnElemTag n) (fgnElemBytes n))
         in if p1TargetCUDA cfg
              then
                let occ = effOccGPU n
                    opDiv = case fgnKind n of
                      NKContract -> 1.0
                      _
                        | fgnHasWhile n -> 2.5
                        | otherwise -> 1.5
                 in max 1.0e7 (basePeak * occ / opDiv)
              else
                let (nCores, simdLanes) = cpuCoreSimd n
                    isParNode =
                      p1UseParallel cfg
                        && ( fgnKind n == NKContract
                               || fgnNumElems n >= 1024
                               || (fgnNumElems n >= 64 && (fgnHasExpensiveOp n || fgnHasWhile n))
                           )
                    coreDiv = if isParNode then 1.0 else fromIntegral nCores
                    simdDiv = case fgnKind n of
                      NKContract -> 1.0
                      _
                        | fgnHasWhile n -> fromIntegral (max 2 simdLanes)
                        | isParNode -> 2.0
                        | otherwise -> fromIntegral (max 2 simdLanes)
                 in max 1.0e6 (basePeak / (coreDiv * simdDiv))
      effTranscPeak n =
        let baseTr = max 1.0 (icTranscFlopsFor cm (fgnElemTag n) (fgnElemBytes n))
         in if p1TargetCUDA cfg
              then
                let occ = effOccGPU n
                    divF = if fgnHasWhile n then 2.5 else 1.0
                 in max 1.0e6 (baseTr * occ / divF)
              else
                let (nCores, _) = cpuCoreSimd n
                    isParNode =
                      p1UseParallel cfg
                        && (fgnNumElems n >= 1024 || (fgnNumElems n >= 64 && (fgnHasExpensiveOp n || fgnHasWhile n)))
                    coreDiv = if isParNode then 1.0 else fromIntegral nCores
                 in max 1.0e6 (baseTr / coreDiv)
      compCostTotal n =
        let barLat = icBarrierLatency cm
            serStep = icSerialStepSec cm
         in case fgnKind n of
              NKInput -> 0.0
              NKScanSeq ->
                -- Sequential scan runs on 1 thread (loop-carried latency-bound recurrence!)
                let stepDepth = max 1.0 (min 4.0 (fgnComputeCost n / 2.0))
                    serFlopRate =
                      if p1TargetCUDA cfg
                        then max 1.0e7 (icPeakFlopsFor cm (fgnElemTag n) (fgnElemBytes n) / fromIntegral (max 1 (gpuSMCount * 64)))
                        else max 1.0e8 (icSingleCoreFlopsF64 cm)
                    perElemT = max (serStep * stepDepth) (fgnComputeCost n / serFlopRate)
                 in timeScale * domSzOf n * perElemT
              NKAssocScan ->
                -- Parallel associative scan: ~3 memory passes at monoid width + 2 barriers
                let accB = max (fgnElemBytes n) (fgnMonoidAccBytes n)
                    scanBytes = 3.0 * domSzOf n * fromIntegral accB
                    memT = scanBytes / tierBwFor (max 64 (round (min 1.0e9 scanBytes)))
                    compT = domSzOf n * (fgnComputeCost n / effStdPeak n)
                 in timeScale * (max compT memT + 2.0 * barLat)
              k
                | k `elem` [NKRunST, NKRunSTMulti],
                  Just stc <- fgnSTCost n ->
                    let parStdFl = stBlisFlops stc + max 0.0 (stParFlops stc - stParTranscFlops stc)
                        parPeak = max 1.0e7 (icPeakFlopsFor cm (fgnElemTag n) (fgnElemBytes n))
                        parTrPeak = max 1.0e6 (icTranscFlopsFor cm (fgnElemTag n) (fgnElemBytes n))
                        serPeak =
                          if p1TargetCUDA cfg
                            then max 1.0e7 (parPeak / fromIntegral (max 1 (gpuSMCount * 32)))
                            else max 1.0e8 (icSingleCoreFlopsF64 cm)
                        parT = parStdFl / parPeak + stParTranscFlops stc / parTrPeak
                        serT = max (stSerialSteps stc * serStep) (stSerialFlops stc / serPeak)
                        wsBytes = max 64 (round (min 1.0e9 (stMemBytes stc / max 1.0 (1.0 + stNumBarriers stc))))
                        memT = stMemBytes stc / tierBwFor wsBytes
                        barT = stNumBarriers stc * barLat
                     in timeScale * (max (parT + serT) memT + barT)
              _ ->
                let stdFl = max 0.0 (fgnComputeCost n - fgnTranscCost n)
                    trFl = max 0.0 (fgnTranscCost n)
                    stdT = domSzOf n * (stdFl / effStdPeak n)
                    trT = domSzOf n * (trFl / effTranscPeak n)
                    trPenalty =
                      if fgnKind n == NKReindex && isJust (matchPurePermNDNode n)
                        then
                          let nBytes = fromIntegral (fgnNumElems n * fgnElemBytes n) :: Double
                              baseBw = tierBwFor (fgnNumElems n * fgnElemBytes n)
                              trRatio = max 0.15 (min 1.0 (icTransposeBwRatio cm))
                           in (1.0 / trRatio - 1.0) * (nBytes / baseBw)
                        else 0.0
                 in timeScale * (stdT + trT + trPenalty)
      rootWriteCostOf n =
        if fgnKind n == NKInput
          then 0.0
          else
            let nBytes = fgnNumElems n * fgnElemBytes n
             in timeScale
                  * icWriteWeight cm
                  * (fromIntegral nBytes / tierBwFor nBytes)
      writeCostOf n =
        if fgnKind n == NKInput || IS.member (fgnId n) rootIds
          then 0.0
          else rootWriteCostOf n
      readCostOf srcN dstN mult =
        let srcBytes = fgnNumElems srcN * fgnElemBytes srcN
            effBytes =
              fromIntegral (fgnElemBytes srcN)
                * min
                  (fromIntegral (fgnNumElems srcN) * 4.0)
                  (fromIntegral (fgnNumElems dstN) * mult)
         in timeScale * icReadWeight cm * (effBytes / tierBwFor srcBytes)
      launchCost = timeScale * icLaunchLatency cm
      -- Sequential CPU loops run inline inside the same C function (~3 ns loop
      -- setup) rather than paying Argobots parallel dispatch or CUDA launch latency.
      -- On CUDA, tiny megakernel-eligible NKFor nodes (<= 256 elems) are amortized
      -- into single-CTA megakernels by groupMegaClusters, so discount launch cost
      -- to prevent pathological multi-index recomputation of expensive math.
      launchCostOf n =
        if p1TargetCUDA cfg
          then
            if fgnKind n == NKFor && fgnNumElems n <= 256
              then 0.2 * launchCost
              else launchCost
          else
            if p1UseParallel cfg && (fgnNumElems n >= 1024 || fgnKind n == NKContract)
              then launchCost
              else min launchCost (timeScale * 3.0e-9)
      outAdjAll =
        foldl'
          (\m e -> IM.insertWith (++) (fgeSrc e) [e] m)
          IM.empty
          edges
      matBoundOf n =
        writeCostOf n
          + 2.0 * launchCostOf n
          + sum
            [ readCostOf n (fgNodes fg IM.! fgeDst e) (fgeMult e)
              | e <- IM.findWithDefault [] (fgnId n) outAdjAll
            ]
      -- Extra per-multiplicity inlining cost: strided gather penalty (scaled
      -- consistently with cache-tier effective bandwidth so L1/L2-resident
      -- gathers aren't unfairly penalized against L1/L2 materialization) plus
      -- CPU parallelism-loss penalty when inlining a large parallelizable loop
      -- (>= 256 elems) into a tiny serial consumer (< 256 elems).
      -- Zero-compute contiguous views (e.g. sliceTab / row slices) preserve
      -- exact unit-stride memory locality and incur zero extra gather penalty.
      inlineEdgeUnitCost srcN dstN e
        | fgnIsContigView srcN = 0.0
        | otherwise =
            let srcBytes = fgnNumElems srcN * fgnElemBytes srcN
                bwRatio = max 1.0 (tierBwFor srcBytes / max 1.0 (icMemBandwidth cm))
                strideC = timeScale * domSzOf srcN * (icStridedGatherPenalty cm / bwRatio) * fgeStridePenalty e
                parLossC =
                  if not (p1TargetCUDA cfg) && p1UseParallel cfg && fgnNumElems srcN >= 256 && fgnNumElems dstN < 256
                    then 3.0 * compCostTotal srcN
                    else 0.0
             in strideC + parLossC
      relEdgeMult e =
        let srcSz = domSzOf (fgNodes fg IM.! fgeSrc e)
            dstSz = domSzOf (fgNodes fg IM.! fgeDst e)
         in fgeMult e * (dstSz / srcSz)
      -- Minimum possible relative multiplicity if node v is live (<= 1.0 for sliced nodes).
      minMuls =
        let revIds = reverse (map fgnId nodes)
            step acc nid =
              let n = fgNodes fg IM.! nid
                  val =
                    if IS.member nid rootIds || not (fgnInlinable n)
                      then 1.0
                      else
                        let outs =
                              [ relEdgeMult e * IM.findWithDefault 1.0 (fgeDst e) acc
                                | e <- IM.findWithDefault [] nid outAdjAll,
                                  fgeCanInline e
                              ]
                         in if null outs then 1.0 else min 1.0 (minimum outs)
               in IM.insert nid val acc
         in foldl' step IM.empty revIds
      -- Prune strictly dominated inlining edges:
      --  1. Zero-compute contiguous views always remain inlinable.
      --  2. Single-consumer same-domain 1-to-1 clusterable edges (x_uv exists
      --     and outDeg(u) == 1) are strictly dominated by register fusion (x_uv=0),
      --     UNLESS consumer `v` can itself transitively inline all of its outgoing
      --     edges (`m_v = 0`) without multiplying multi-input cluster work across
      --     multiple consumers (computed bottom-up via `canRelayMap`).
      --  3. High-multiplicity edges where minimal recomputation exceeds 2.5x
      --     materialization + read + launch cost.
      minInlineEdgeCost e =
        let srcN = fgNodes fg IM.! fgeSrc e
            dstN = fgNodes fg IM.! fgeDst e
            rm = relEdgeMult e
            cc = compCostTotal srcN
            unitInl = cc + inlineEdgeUnitCost srcN dstN e
         in rm * IM.findWithDefault 1.0 (fgeDst e) minMuls * unitInl
      inEdgeAdj =
        foldl'
          (\m e -> IM.insertWith (++) (fgeDst e) [e] m)
          IM.empty
          edges
      isContractOpRole (RoleContractOp _) = True
      isContractOpRole _ = False
      -- Inside an NIterate step body, preserve the loop-invariant / loop-variant
      -- boundary so splitClusterPlanInvariant can hoist invariant subgraphs out
      -- of the iteration loop instead of merging them into loop-variant clusters.
      hasIterMix =
        any fgnIsLoopVariant nodes
          && any (\n -> not (fgnIsLoopVariant n) && fgnKind n /= NKInput) nodes
      crossesLicm u v =
        hasIterMix
          && fgnIsLoopVariant (fgNodes fg IM.! u) /= fgnIsLoopVariant (fgNodes fg IM.! v)
      -- NKScanSeq executes sequentially on a single thread (1 GPU thread or 1 CPU
      -- core with a loop-carried recurrence). Never serialize a large parallel
      -- NKFor (especially transcendental work on GPU/multi-core CPU) into it.
      scanSeqBlocksFusion u v =
        let nu = fgNodes fg IM.! u
            nv = fgNodes fg IM.! v
            isScanPair =
              (fgnKind nu == NKScanSeq && fgnKind nv == NKFor)
                || (fgnKind nv == NKScanSeq && fgnKind nu == NKFor)
            forNode = if fgnKind nu == NKFor then nu else nv
         in isScanPair
              && ( (p1TargetCUDA cfg && fgnNumElems forNode >= 2048)
                     || ( not (p1TargetCUDA cfg)
                            && p1UseParallel cfg
                            && fgnNumElems forNode >= 4096
                            && (fgnHasExpensiveOp forNode || fgnComputeCost forNode >= 8.0)
                        )
                 )
      baseEdgeCanInline e
        | not (fgeCanInline e) = False
        | fgnIsContigView (fgNodes fg IM.! fgeSrc e) = True
        | crossesLicm (fgeSrc e) (fgeDst e) && fgnNumElems (fgNodes fg IM.! fgeSrc e) > 1 = False
        | scanSeqBlocksFusion (fgeSrc e) (fgeDst e) = False
        | otherwise =
            let srcN = fgNodes fg IM.! fgeSrc e
                dstN = fgNodes fg IM.! fgeDst e
                rm = relEdgeMult e
                isContractOp = any isContractOpRole (Set.toList (fgeRoles e))
                astMult = if isContractOp then 1 else max 1 (min 32 (round rm :: Int))
                cc = compCostTotal srcN
                minInlCost = minInlineEdgeCost e
                maxMatCost = cc + writeCostOf srcN + launchCostOf srcN + readCostOf srcN dstN (fgeMult e)
                srcOuts = IM.findWithDefault [] (fgeSrc e) outAdjAll
                -- Guardrails preventing exponential AST/code blowup & redundant
                -- recomputation of transcendentals/PRNGs across multi-index fanouts
                -- or tiled contraction leaf prologues (quaternions, pca-whitening,
                -- mcmc, raytrace, fft-conv-deblur).
                expensiveMultiRef = fgnComputeCost srcN >= 20.0 && rm >= 1.8
                largeAstMultiRef = not isContractOp && fgnAstSize srcN >= 24 && rm >= 1.9
                singleEdgeAstBlowup = not isContractOp && fgnAstSize srcN * astMult > 160
                expensiveContractProl =
                  isContractOp
                    && fgnKind srcN == NKFor
                    && ( (fgnHasExpensiveOp srcN && (rm > 1.05 || length srcOuts >= 2))
                           || ( let dstWork = fgnComputeCost dstN * fromIntegral (fgnNumElems dstN)
                                    srcInNonScalar =
                                      length
                                        [ ()
                                          | ie <- IM.findWithDefault [] (fgeSrc e) inEdgeAdj,
                                            fgnNumElems (fgNodes fg IM.! fgeSrc ie) > 1
                                        ]
                                 in dstWork >= 65536.0
                                      && fgnNumElems srcN >= 4096
                                      && ( (srcInNonScalar >= 2 && (rm > 1.05 || length srcOuts >= 2 || fgnNumElems srcN >= 16384))
                                             || (rm >= 2.0 && fgnAstSize srcN >= 8)
                                             || length srcOuts >= 2
                                         )
                              )
                       )
             in not
                  ( (rm > 1.5 && cc > 0.0 && minInlCost > 2.5 * maxMatCost)
                      || expensiveMultiRef
                      || largeAstMultiRef
                      || singleEdgeAstBlowup
                      || expensiveContractProl
                  )
      -- Topological bound on transitive expanded AST size when pull-inlining chains
      -- of non-view nodes, plus barrier-crossing deferred-epilogue checkpointing
      -- (caps unbounded live-vector accumulation across barrier stages, e.g. 24-step CG).
      transAstMap =
        let step acc nid =
              let n = fgNodes fg IM.! nid
                  inAst =
                    sum
                      [ let srcN = fgNodes fg IM.! fgeSrc e
                            isContractOp = any isContractOpRole (Set.toList (fgeRoles e))
                            astMult = if isContractOp then 1 else max 1 (min 32 (round (relEdgeMult e) :: Int))
                         in if baseEdgeCanInline e && not (fgnIsContigView srcN)
                              then min 240 (astMult * IM.findWithDefault (fgnAstSize srcN) (fgeSrc e) acc)
                              else 0
                        | e <- IM.findWithDefault [] nid inEdgeAdj
                      ]
               in IM.insert nid (min 400 (fgnAstSize n + inAst)) acc
         in foldl' step IM.empty (map fgnId nodes)
      transHasExpMap =
        let step acc nid =
              let n = fgNodes fg IM.! nid
                  inExp =
                    any
                      ( \e ->
                          let srcN = fgNodes fg IM.! fgeSrc e
                           in baseEdgeCanInline e
                                && not (fgnIsContigView srcN)
                                && IM.findWithDefault (fgnHasExpensiveOp srcN) (fgeSrc e) acc
                      )
                      (IM.findWithDefault [] nid inEdgeAdj)
               in IM.insert nid (fgnHasExpensiveOp n || inExp) acc
         in foldl' step IM.empty (map fgnId nodes)
      baseEstPiMap =
        let step acc nid =
              let lo =
                    foldl'
                      ( \best e ->
                          let p = fgeSrc e
                           in if fgnKind (fgNodes fg IM.! p) == NKInput
                                then best
                                else
                                  let pLo = IM.findWithDefault 0 p acc
                                      inc = if not (fgeCanCluster e) && not (baseEdgeCanInline e) then 1 else 0
                                   in min maxRank (max best (pLo + inc))
                      )
                      (0 :: Int)
                      (IM.findWithDefault [] nid inEdgeAdj)
               in IM.insert nid lo acc
         in foldl' step IM.empty (map fgnId nodes)
      (_, deferBreakEdges) =
        let maxDeferSpan = 4 :: Int
            maxNonInputPredBytes nid =
              foldl'
                ( \acc ie ->
                    let pN = fgNodes fg IM.! fgeSrc ie
                     in if fgnKind pN == NKInput
                          then acc
                          else max acc (fgnNumElems pN * fgnElemBytes pN)
                )
                (0 :: Int)
                (IM.findWithDefault [] nid inEdgeAdj)
            step (spanMap, breaks) nid =
              let dstN = fgNodes fg IM.! nid
                  dstPi = IM.findWithDefault 0 nid baseEstPiMap
                  goEdge (bestSpan, brk) e =
                    let srcId = fgeSrc e
                        srcN = fgNodes fg IM.! srcId
                        srcPi = IM.findWithDefault 0 srcId baseEstPiMap
                        srcSpan = IM.findWithDefault 0 srcId spanMap
                        srcBytes = fgnNumElems srcN * fgnElemBytes srcN
                        shrinksLargeInput =
                          dstPi > srcPi
                            && srcBytes > 0
                            && maxNonInputPredBytes srcId >= 2 * srcBytes
                     in if fgeCanCluster e && not (fgnIsContigView srcN) && fgnKind srcN /= NKInput
                          then
                            if dstPi - srcPi >= maxDeferSpan || shrinksLargeInput
                              then (bestSpan, Set.insert (srcId, nid) brk)
                              else
                                if fgnKind srcN == NKFor && fgnKind dstN == NKFor
                                  then
                                    if dstPi > srcPi
                                      then
                                        let cand = srcSpan + 1
                                         in if cand >= maxDeferSpan
                                              then (bestSpan, Set.insert (srcId, nid) brk)
                                              else (max bestSpan cand, brk)
                                      else (max bestSpan srcSpan, brk)
                                  else (bestSpan, brk)
                          else (bestSpan, brk)
                  (mySpan, breaks') = foldl' goEdge (0, breaks) (IM.findWithDefault [] nid inEdgeAdj)
               in (IM.insert nid mySpan spanMap, breaks')
         in foldl' step (IM.empty, Set.empty) (map fgnId nodes)
      effCanCluster e =
        fgeCanCluster e
          && not (Set.member (fgeSrc e, fgeDst e) deferBreakEdges)
          && not (crossesLicm (fgeSrc e) (fgeDst e))
          && not (scanSeqBlocksFusion (fgeSrc e) (fgeDst e))
      inClusDeg =
        foldl'
          (\m e -> if effCanCluster e then IM.insertWith (+) (fgeDst e) (1 :: Int) m else m)
          IM.empty
          edges
      canRelayMap =
        let revIds = reverse (map fgnId nodes)
            step acc vid =
              let vNode = fgNodes fg IM.! vid
                  vOuts = IM.findWithDefault [] vid outAdjAll
                  edgeOk oe =
                    baseEdgeCanInline oe
                      && not (Set.member (fgeSrc oe, fgeDst oe) deferBreakEdges)
                      && ( not (effCanCluster oe && length vOuts == 1)
                             || fgnIsContigView vNode
                             || IM.findWithDefault False (fgeDst oe) acc
                         )
                  allOutInl =
                    not (IS.member vid rootIds)
                      && fgnInlinable vNode
                      && not (null vOuts)
                      && all edgeOk vOuts
                  sumOutMult =
                    sum
                      [ relEdgeMult oe * IM.findWithDefault 1.0 (fgeDst oe) minMuls
                        | oe <- vOuts
                      ]
                  vMatSave =
                    writeCostOf vNode
                      + launchCostOf vNode
                      + sum [readCostOf vNode (fgNodes fg IM.! fgeDst oe) (fgeMult oe) | oe <- vOuts]
                  relayOk =
                    allOutInl
                      && ( sumOutMult <= 1.05
                             || ( IM.findWithDefault 0 vid inClusDeg <= 1
                                    && compCostTotal vNode * (sumOutMult - 1.0) <= 1.5 * vMatSave
                                )
                         )
               in IM.insert vid relayOk acc
         in foldl' step IM.empty revIds
      effCanInline e
        | not (baseEdgeCanInline e) = False
        | Set.member (fgeSrc e, fgeDst e) deferBreakEdges = False
        | fgnIsContigView (fgNodes fg IM.! fgeSrc e) = True
        | let srcN = fgNodes fg IM.! fgeSrc e
              srcOuts = IM.findWithDefault [] (fgeSrc e) outAdjAll
              estSrcAst = IM.findWithDefault (fgnAstSize srcN) (fgeSrc e) transAstMap
              isContractOp = any isContractOpRole (Set.toList (fgeRoles e))
              rm = relEdgeMult e
              astMult = if isContractOp then 1 else max 1 (min 32 (round rm :: Int))
              expanded = estSrcAst * astMult
           in not isContractOp
                && ( (expanded > 200 && (rm > 1.05 || length srcOuts >= 2))
                       || (not (p1TargetCUDA cfg) && fgeMult e < 0.95 && fgnNumElems srcN >= 1024 && estSrcAst >= 36)
                   ) =
            False
        | let srcN = fgNodes fg IM.! fgeSrc e
              srcOuts = IM.findWithDefault [] (fgeSrc e) outAdjAll
              totOutRel = sum [relEdgeMult oe | oe <- srcOuts]
              isContractOp = any isContractOpRole (Set.toList (fgeRoles e))
              hasTransExp = IM.findWithDefault (fgnHasExpensiveOp srcN) (fgeSrc e) transHasExpMap
           in (fgnHasExpensiveOp srcN && length srcOuts >= 2 && totOutRel > 2.2)
                || (not isContractOp && hasTransExp && fgnNumElems srcN >= 256 && (relEdgeMult e >= 1.5 || (length srcOuts >= 2 && totOutRel > 1.8))) =
            False
        | effCanCluster e
            && length (IM.findWithDefault [] (fgeSrc e) outAdjAll) == 1
            && not (IM.findWithDefault False (fgeDst e) canRelayMap) =
            False
        | otherwise = True
      maxMuls = computeMaxMuls effCanInline compCostTotal matBoundOf fg

  -- 1. Allocate per-node variables (m_u, exec_u, pi_u, tau_u, mul_u).
  --    Only m_u (when not fixed) is binary; exec_u, pi_u, tau_u, mul_u are
  --    continuous (exec_u is forced to {0, 1} by integrality of m/x/h and
  --    positive marginal cost, and continuous pi_u suffices for DAG acyclicity).
  mMap <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
    let nid = fgnId n
        forcedManifest =
          fgnKind n == NKInput
            || IS.member nid rootIds
            || fgnKind n == NKKernelPrim
            || fgnKind n == NKIterate
            || fgnKind n == NKRunSTMulti
            || fgnKind n == NKRunAccum
            || fgnKind n == NKScatter
    v <-
      if forcedManifest
        then addContVar 1.0 1.0 (writeCostOf n)
        else addBinaryVar (writeCostOf n)
    pure (nid, v)

  execMap <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
    let nid = fgnId n
    v <-
      if fgnKind n == NKInput
        then addContVar 0.0 0.0 0.0
        else
          if not (fgnInlinable n) || IS.member nid rootIds
            then addContVar 1.0 1.0 0.0
            else addContVar 0.0 1.0 0.0
    pure (nid, v)

  -- Exact forward/backward Galois Interval rank bounds [estPi(u), lstPi(u)]
  -- along strictly mandatory edges (non-clusterable, non-inlinable, non-row-local,
  -- non-assoc-unpack, non-input predecessors) for tight per-edge local Big-Ms.
  let edgeAssocUnpackOk e =
        let srcN = fgNodes fg IM.! fgeSrc e
            dstN = fgNodes fg IM.! fgeDst e
         in fgnKind srcN == NKAssocScan
              && fgnKind dstN == NKFor
              && not (IS.member (fgeSrc e) rootIds)
              && length (IM.findWithDefault [] (fgeSrc e) outAdjAll) == 1
              && case (fgnShape srcN, fgnShape dstN) of
                (SomeSIx scanSh, SomeSIx (SIxProd oSh iSh)) ->
                  isJust (eqSIx oSh scanSh)
                    && case sixStaticSize iSh of
                      Just k -> k >= 2 && k <= 8
                      Nothing -> False
                _ -> False
      isRowLocalCandEdge e =
        not (crossesLicm (fgeSrc e) (fgeDst e))
          && isRowLocalEdge cfg fg e
      isStrictMandatoryEdge e =
        not (effCanCluster e)
          && not (effCanInline e)
          && not (isRowLocalCandEdge e)
          && not (edgeAssocUnpackOk e)
          && fgnKind (fgNodes fg IM.! fgeSrc e) /= NKInput
      estPiMap =
        let step acc nid =
              let lo =
                    foldl'
                      ( \best e ->
                          let p = fgeSrc e
                           in if fgnKind (fgNodes fg IM.! p) == NKInput
                                then best
                                else
                                  let pLo = IM.findWithDefault 0 p acc
                                      inc = if isStrictMandatoryEdge e then 1 else 0
                                   in min maxRank (max best (pLo + inc))
                      )
                      (0 :: Int)
                      (IM.findWithDefault [] nid inEdgeAdj)
               in IM.insert nid lo acc
         in foldl' step IM.empty (map fgnId nodes)
      lstPiMap =
        let step acc nid =
              let hi0 =
                    foldl'
                      ( \best e ->
                          if effCanInline e
                            then best
                            else
                              let s = fgeDst e
                                  sHi = IM.findWithDefault maxRank s acc
                                  dec = if isStrictMandatoryEdge e then 1 else 0
                               in min best (sHi - dec)
                      )
                      maxRank
                      (IM.findWithDefault [] nid outAdjAll)
                  hi = max (IM.findWithDefault 0 nid estPiMap) hi0
               in IM.insert nid hi acc
         in foldl' step IM.empty (reverse (map fgnId nodes))
      rankIntervals :: IM.IntMap Interval
      rankIntervals =
        IM.fromList
          [ ( nid,
              intRange
                (IM.findWithDefault 0 nid estPiMap)
                (IM.findWithDefault maxRank nid lstPiMap + 1)
            )
            | n <- nodes,
              let nid = fgnId n
          ]
      estPiOf u = case IM.lookup u rankIntervals of
        Just (IntRange lo _) -> lo
        _ -> 0
      lstPiOf u = case IM.lookup u rankIntervals of
        Just (IntRange _ hi) -> hi - 1
        _ -> maxRank
      -- Per-edge tight local Big-M constants derived from Galois Interval bounds:
      mSepOf u v = fromIntegral (max 1 (lstPiOf u - estPiOf v + 1)) :: Double
      mFuseOf u v = fromIntegral (max 1 (lstPiOf v - estPiOf u)) :: Double
      mHorizOf u v = fromIntegral (max 1 (lstPiOf u - estPiOf v)) :: Double
      mTauOf v = fromIntegral (max 1 (maxRank + 1 - estPiOf v)) :: Double

  piMap <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
    let nid = fgnId n
        loRank = fromIntegral (estPiOf nid) :: Double
        hiRank = fromIntegral (lstPiOf nid) :: Double
    v <-
      if fgnKind n == NKInput
        then addContVar 0.0 0.0 0.0
        else addContVar loRank (max loRank hiRank) 0.0
    pure (nid, v)

  tauMap <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
    let nid = fgnId n
    v <- addContVar 0.0 (fromIntegral (maxRank + 1)) 0.0
    pure (nid, v)

  evalMap <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
    let nid = fgnId n
        hiM = IM.findWithDefault 1.0e4 nid maxMuls
        loM =
          if fgnKind n == NKInput
            then 0.0
            else min hiM (IM.findWithDefault 0.0 nid minMuls)
    v <- addContVar loM hiM (compCostTotal n)
    pure (nid, v)

  -- 2. Allocate per-edge variables (x_uv, r_uv, mulEdge_uv)
  --    Include a vertical register-pressure spill guard for heavy NKFor -> NKFor
  --    chains whose combined register footprint exceeds the occupancy knee.
  let vertRegKnee = if p1TargetCUDA cfg then 40 else 32
  xEntries <-
    sequence
      [ do
          let nu = fgNodes fg IM.! fgeSrc e
              nv = fgNodes fg IM.! fgeDst e
              combReg = fgnRegPressure nu + fgnRegPressure nv
              -- x_uv = 0 means fused, x_uv = 1 means separate.
              -- spillCost * (1 - x_uv) = spillCost - spillCost * x_uv (track +spillCost in pvObjOffset!).
              spillBonus =
                if combReg > vertRegKnee && fgnKind nu == NKFor && fgnKind nv == NKFor
                  then
                    let excess = fromIntegral (combReg - vertRegKnee) / fromIntegral vertRegKnee
                        domElems = fromIntegral (max 1 (fgnNumElems nu)) :: Double
                        spillCost = timeScale * excess * 0.15 * (domElems * 8.0 / tierBwFor (fgnNumElems nu * 8))
                     in negate (min (0.5 * (launchCostOf nu + writeCostOf nu)) spillCost)
                  else 0.0
          v <- addBinaryVar spillBonus
          pure (((fgeSrc e, fgeDst e), v), negate spillBonus)
        | e <- edges,
          effCanCluster e
      ]
  let xPairs = map fst xEntries
      xSpillOffset = sum (map snd xEntries)
      xMap = Map.fromList xPairs

  rPairs <-
    sequence
      [ do
          v <- addBinaryVar 0.0
          pure ((fgeSrc e, fgeDst e), v)
        | e <- edges,
          effCanInline e
      ]
  let rMap = Map.fromList rPairs

  edgeEvalPairs <-
    sequence
      [ do
          let key = (fgeSrc e, fgeDst e)
              srcN = fgNodes fg IM.! fgeSrc e
              dstN = fgNodes fg IM.! fgeDst e
              hiEv = relEdgeMult e * IM.findWithDefault 1.0e4 (fgeDst e) maxMuls
              unitCost = inlineEdgeUnitCost srcN dstN e
          v <- addContVar 0.0 hiEv unitCost
          pure (key, v)
        | e <- edges,
          effCanInline e
      ]
  let edgeEvalMap = Map.fromList edgeEvalPairs

  -- 3. Identify compatible horizontal fusion pairs H (same domain, non-edge, compatible anchors).
  --    Rank candidates by shared producer + shared clusterable consumer I/O bytes so
  --    V-shaped clusters (u1 -> w, u2 -> w) and high-traffic shared inputs are always
  --    prioritized over arbitrary node-ID order!
  let domGroups =
        Map.fromListWith
          (++)
          [ (fgnDomain n, [fgnId n])
            | n <- nodes,
              fgnKind n `elem` [NKFor, NKReindex, NKScanSeq, NKAssocScan, NKScatter, NKContract, NKRunST]
          ]
      inProdsMap =
        foldl'
          (\mp e -> IM.insertWith IS.union (fgeDst e) (IS.singleton (fgeSrc e)) mp)
          IM.empty
          edges
      outClusConsMap =
        foldl'
          (\mp e -> if effCanCluster e then IM.insertWith IS.union (fgeSrc e) (IS.singleton (fgeDst e)) mp else mp)
          IM.empty
          edges
      nodeBytesOf nid =
        let nd = fgNodes fg IM.! nid
         in fgnNumElems nd * fgnElemBytes nd
      sharedIOBytes u v =
        let shProds = IS.intersection (IM.findWithDefault IS.empty u inProdsMap) (IM.findWithDefault IS.empty v inProdsMap)
            shCons = IS.intersection (IM.findWithDefault IS.empty u outClusConsMap) (IM.findWithDefault IS.empty v outClusConsMap)
         in sum (map nodeBytesOf (IS.toList shProds)) + sum (map nodeBytesOf (IS.toList shCons))
      largeMemThreshold = 524288 :: Int -- 512 KB peak-memory horizontal fusion guard
      largeScratchProds nid =
        IS.filter
          (\p -> nodeBytesOf p >= largeMemThreshold && fgnKind (fgNodes fg IM.! p) /= NKInput)
          (IM.findWithDefault IS.empty nid inProdsMap)
      isSmallIndexOnly nid =
        IS.null (IM.findWithDefault IS.empty nid inProdsMap)
          && fgnNumElems (fgNodes fg IM.! nid) <= 1024
      peakMemBlocksHoriz u v shB =
        let bu = nodeBytesOf u
            bv = nodeBytesOf v
            -- Two large (>= 512 KB) unrelated producers (e.g. pi 8MB + 8MB):
            -- horizontally fusing forces both live simultaneously (2x peak heap!).
            bothLargeUnrelated =
              bu >= largeMemThreshold
                && bv >= largeMemThreshold
                && shB < min bu bv `div` 4
            -- Two consumers whose >= 512 KB intermediate inputs are disjoint:
            -- keeping them separate lets Phase-2 color reuse the first buffer for the second.
            lu = largeScratchProds u
            lv = largeScratchProds v
            disjointLargeInputs =
              not (IS.null lu)
                && not (IS.null lv)
                && IS.null (IS.intersection lu lv)
                && shB < largeMemThreshold
         in bothLargeUnrelated || disjointLargeInputs
      -- Compute transitive reachability so we only create h_uv for incomparable pairs!
      reachMap = computeReachability fg
      horizPairs =
        if not (p1EnableHorizontal cfg)
          then []
          else
            concat
              [ let sortedGrp = sort grp
                    largeGrp = length sortedGrp > 8
                    maxPerNode
                      | nNodes > 150 = min 2 (p1MaxHorizDegree cfg)
                      | largeGrp = min 6 (p1MaxHorizDegree cfg)
                      | otherwise = p1MaxHorizDegree cfg
                 in concat
                      [ map snd $
                          take maxPerNode $
                            sortOn (\(shB, (_, v)) -> (Down shB, v))
                              [ (shB, (u, v))
                                | v <- sortedGrp,
                                  u < v,
                                  not (Map.member (u, v) edgeMap),
                                  not (IS.member v (IM.findWithDefault IS.empty u reachMap)),
                                  let shB = sharedIOBytes u v,
                                  not largeGrp || shB > 0 || (isSmallIndexOnly u && isSmallIndexOnly v),
                                  not (peakMemBlocksHoriz u v shB),
                                  let nu = fgNodes fg IM.! u
                                      nv = fgNodes fg IM.! v
                                      au = nodeAnchorClass (p1TargetCUDA cfg) nu
                                      av = nodeAnchorClass (p1TargetCUDA cfg) nv,
                                  anchorsCanCoexist au av,
                                  fgnKind nu `notElem` [NKContract, NKRunST, NKAssocScan],
                                  fgnKind nv `notElem` [NKContract, NKRunST, NKAssocScan],
                                  -- Never horizontally fuse two reductions (secondary reductions lose
                                  -- SIMD on CPU & run on 1/32 CUDA threads), or any scalar nElems==1
                                  -- reduction (triggers bindingsHaveBigReduce single-thread fallback).
                                  not (fgnHasReduce nu && fgnHasReduce nv),
                                  not (fgnNumElems nu == 1 && (fgnHasReduce nu || fgnHasReduce nv)),
                                  -- Preserve SIMD vectorization (homogeneous dtype & no ST mixing)
                                  -- and tiled transpose pattern matches.
                                  not (crossesLicm u v),
                                  not (scanSeqBlocksFusion u v),
                                  fgnElemTag nu == fgnElemTag nv,
                                  fgnHasST nu == fgnHasST nv,
                                  isNothing (matchPurePermNDNode nu),
                                  isNothing (matchPurePermNDNode nv),
                                  -- Respect CUDA single-CTA megakernel weight cap on small clusters.
                                  not (p1TargetCUDA cfg && fgnNumElems nu <= 256 && fgnAstSize nu + fgnAstSize nv > 80)
                              ]
                        | u <- sortedGrp
                      ]
                | grp <- Map.elems domGroups
              ]

  -- Register-pressure spill guard: penalize horizontal fusion of two heavy independent
  -- loops whose combined live register footprint exceeds the hardware occupancy knee.
  let regKnee = if p1TargetCUDA cfg then 32 else 24
  hEntries <-
    sequence
      [ do
          let nu = fgNodes fg IM.! u
              nv = fgNodes fg IM.! v
              combReg = fgnRegPressure nu + fgnRegPressure nv
              -- spillCost * (1 - h_uv) = spillCost - spillCost * h_uv (track +spillCost in pvObjOffset!).
              spillBonus =
                if combReg > regKnee
                  then
                    let excess = fromIntegral (combReg - regKnee) / fromIntegral regKnee
                        domElems = fromIntegral (max 1 (fgnNumElems nu)) :: Double
                        spillCost = timeScale * excess * 0.15 * (domElems * 8.0 / tierBwFor (fgnNumElems nu * 8))
                     in negate (min (0.5 * launchCostOf nu) spillCost)
                  else 0.0
          vVar <- addBinaryVar spillBonus
          pure ((p, vVar), negate spillBonus)
        | p@(u, v) <- horizPairs
      ]
  let hPairs = map fst hEntries
      hSpillOffset = sum (map snd hEntries)
      hMap = Map.fromList hPairs

  -- 3c. Global Row-Local Vertical Fusion (EMRowLocal) & AssocScan-Unpack
  --     (EMAssocUnpack) decision variables allocated BEFORE Step 4e/6b so
  --     pi/lambda acyclicity constraints cleanly relax when rl_uv == 1 or au_uv == 1!
  rlPairs <-
    sequence
      [ do
          let u = fgeSrc e
              v = fgeDst e
              srcN = fgNodes fg IM.! u
              dstN = fgNodes fg IM.! v
              outCnt = length (IM.findWithDefault [] u outAdjAll)
              saveWrite = if not (IS.member u rootIds) && outCnt == 1 then writeCostOf srcN else 0.0
              saveRead = readCostOf srcN dstN (fgeMult e)
              saveLaunch = 0.8 * launchCostOf dstN
              rlCredit = saveWrite + saveRead + saveLaunch
          rlV <- addBinaryVar (negate rlCredit)
          addRowLe [(rlV, 1.0), (execMap IM.! u, -1.0)] 0.0
          addRowLe [(rlV, 1.0), (execMap IM.! v, -1.0)] 0.0
          case Map.lookup (u, v) rMap of
            Just rV -> addRowLe [(rlV, 1.0), (rV, 1.0)] 1.0
            Nothing -> pure ()
          case Map.lookup (u, v) xMap of
            Just xV -> addRowLe [(rlV, 1.0), (xV, -1.0)] 0.0
            Nothing -> pure ()
          -- If v consumes a private row-local buffer (rl_uv == 1), v cannot be
          -- pull-inlined into an external consumer w (inlining v would expose u,
          -- which is only materialized inside ClusterRowLocal's shared memory!).
          forM_ (IM.findWithDefault [] v outAdjAll) $ \oe ->
            case Map.lookup (v, fgeDst oe) rMap of
              Just rOut -> addRowLe [(rlV, 1.0), (rOut, 1.0)] 1.0
              Nothing -> pure ()
          -- Convexity: if rl_uv == 1, u and v share the same ClusterRowLocal rank pi!
          let piU = piMap IM.! u
              piV = piMap IM.! v
              mVU = mFuseOf u v
              mUV = mHorizOf u v
          addRowLe [(piV, 1.0), (piU, -1.0), (rlV, mVU)] mVU
          addRowLe [(piU, 1.0), (piV, -1.0), (rlV, mUV)] mUV
          pure ((u, v), rlV)
        | e <- edges,
          isRowLocalCandEdge e
      ]
  let rlMap = Map.fromList rlPairs
  -- Enforce FusionAlgebra's 32 KiB defaultRowLocalBudget on 2-step row-local chains:
  -- if two simultaneously live ping-pong row buffers exceed defaultRowLocalBudget,
  -- at most one of any two consecutive row-local edges (u->v, v->w) may fire.
  let align8 x = ((x + 7) `div` 8) * 8
      rowBytesOf nid = case fgnShape (fgNodes fg IM.! nid) of
        SomeSIx (SIxProd _ iSh) ->
          align8 (evalSIxSafe (icDefaultDynExtent cm) (fgDimEnv fg) iSh * fgnElemBytes (fgNodes fg IM.! nid))
        _ -> 0
  forM_ rlPairs $ \((u, v), rlUV) ->
    forM_ rlPairs $ \((v', w), rlVW) ->
      when (v == v' && u /= w && rowBytesOf u + rowBytesOf v > defaultRowLocalBudget) $
        addRowLe [(rlUV, 1.0), (rlVW, 1.0)] 1.0

  auPairs <-
    sequence
      [ do
          let u = fgeSrc e
              v = fgeDst e
              srcN = fgNodes fg IM.! u
              dstN = fgNodes fg IM.! v
              credit = writeCostOf srcN + readCostOf srcN dstN (fgeMult e) + launchCostOf dstN
          auV <- addBinaryVar (negate credit)
          addRowLe [(auV, 1.0), (execMap IM.! u, -1.0)] 0.0
          addRowLe [(auV, 1.0), (execMap IM.! v, -1.0)] 0.0
          let piU = piMap IM.! u
              piV = piMap IM.! v
              mVU = mFuseOf u v
              mUV = mHorizOf u v
          addRowLe [(piV, 1.0), (piU, -1.0), (auV, mVU)] mVU
          addRowLe [(piU, 1.0), (piV, -1.0), (auV, mUV)] mUV
          pure ((u, v), auV)
        | e <- edges,
          edgeAssocUnpackOk e
      ]
  let auMap = Map.fromList auPairs

  -- 3b. Enforce p1MaxClusterSize (degree cap per node in large domain groups) and
  --     optional triangle transitivity cuts so MILP launch/read counts match connected components.
  let maxClSz = max 2 (p1MaxClusterSize cfg)
  forM_ (Map.elems domGroups) $ \grp -> do
    let sortedGrp = sort grp
    when (length sortedGrp > maxClSz) $
      forM_ sortedGrp $ \u -> do
        let linked =
              [ sepVar
                | v <- sortedGrp,
                  v /= u,
                  let (a, b) = if u < v then (u, v) else (v, u),
                  Just sepVar <- [Map.lookup (a, b) xMap <|> Map.lookup (a, b) hMap]
              ]
            deg = length linked
        when (deg > maxClSz - 1) $
          -- sum (1 - sep) <= maxClSz - 1  <=>  sum sep >= deg - (maxClSz - 1)
          addRowGe [(sv, 1.0) | sv <- linked] (fromIntegral (deg - (maxClSz - 1)))
    when (p1EnableTriangleCuts cfg && length sortedGrp >= 3 && length sortedGrp <= 10) $
      forM_
        [ (sUV, sVW, sUW)
          | u <- sortedGrp,
            v <- sortedGrp,
            u < v,
            w <- sortedGrp,
            v < w,
            Just sUV <- [Map.lookup (u, v) xMap <|> Map.lookup (u, v) hMap],
            Just sVW <- [Map.lookup (v, w) xMap <|> Map.lookup (v, w) hMap],
            Just sUW <- [Map.lookup (u, w) xMap <|> Map.lookup (u, w) hMap]
        ]
        $ \(sUV, sVW, sUW) -> do
          -- Triangle transitivity: sUW <= sUV + sVW, sUV <= sUW + sVW, sVW <= sUV + sUW
          addRowLe [(sUW, 1.0), (sUV, -1.0), (sVW, -1.0)] 0.0
          addRowLe [(sUV, 1.0), (sUW, -1.0), (sVW, -1.0)] 0.0
          addRowLe [(sVW, 1.0), (sUV, -1.0), (sUW, -1.0)] 0.0

  -- 4. Core constraints: Manifestness, Execution, Inlining, Diagonal Fusion
  forM_ nodes $ \n -> do
    let nid = fgnId n
        mU = mMap IM.! nid
        exU = execMap IM.! nid
    -- If manifest (and not input), must execute as a cluster node
    when (fgnKind n /= NKInput) $
      addRowGe [(exU, 1.0), (mU, -1.0)] 0.0
    -- Tightened upper bound on exec_u for inlinable non-root nodes:
    -- exec_u <= m_u + sum(1 - x_e) + sum(1 - h_p)
    -- <=> exec_u - m_u + sum x_e + sum h_p <= deg_x + deg_h
    when (fgnKind n /= NKInput && fgnInlinable n && not (IS.member nid rootIds)) $ do
      let incX =
            [ xV
              | ((a, b), xV) <- xPairs,
                a == nid || b == nid
            ]
          incH =
            [ hV
              | ((a, b), hV) <- hPairs,
                a == nid || b == nid
            ]
          degAll = length incX + length incH
      addRowLe
        ((exU, 1.0) : (mU, -1.0) : [(v, 1.0) | v <- incX <> incH])
        (fromIntegral degAll)

  -- Track whether node v is inlined into ANY downstream consumer w (anyInlOut_v >= r_{v,w}).
  -- Whenever anyInlOut_v == 1, v's body executes outside v's own cluster (with an empty
  -- register map), so every incoming dependency u of v must EITHER be transitively inlined
  -- into v (r_{u,v} == 1) OR materialized in memory (m_u == 1) — never register-fused-only!
  let outInlEdgesMap =
        foldl'
          (\mp e -> if effCanInline e then IM.insertWith (++) (fgeSrc e) [e] mp else mp)
          IM.empty
          edges
  anyInlOutMap <-
    fmap IM.fromList $
      sequence
        [ do
            vVar <- addContVar 0.0 1.0 0.0
            forM_ outEs $ \oe ->
              addRowGe [(vVar, 1.0), (rMap Map.! (fgeSrc oe, fgeDst oe), -1.0)] 0.0
            pure (nid, vVar)
          | (nid, outEs) <- IM.toList outInlEdgesMap
        ]

  forM_ edges $ \e -> do
    let u = fgeSrc e
        v = fgeDst e
        key = (u, v)
        mU = mMap IM.! u
        exU = execMap IM.! u
        exV = execMap IM.! v
        piU = piMap IM.! u
        piV = piMap IM.! v
        tauU = tauMap IM.! u
        tauV = tauMap IM.! v
        mX = Map.lookup key xMap
        mR = Map.lookup key rMap
        srcN = fgNodes fg IM.! u

    -- 4a) Mutual exclusivity: r_uv <= x_uv (don't both inline & cluster-fuse)
    case (mX, mR) of
      (Just xV, Just rV) -> addRowLe [(rV, 1.0), (xV, -1.0)] 0.0
      _ -> pure ()

    -- 4a') Transitive inlining soundness: if v is inlined anywhere (anyInlOut_v == 1),
    --      u cannot be an unmaterialized register-fused-only producer (m_u + r_uv >= anyInlOut_v).
    case IM.lookup v anyInlOutMap of
      Just inlOutV ->
        case mR of
          Just rV -> addRowGe [(mU, 1.0), (rV, 1.0), (inlOutV, -1.0)] 0.0
          Nothing -> addRowGe [(mU, 1.0), (inlOutV, -1.0)] 0.0
      Nothing -> pure ()

    -- 4b) If diagonal fusion is disabled, prevent a node from being BOTH cluster-fused
    --     (x_uv == 0) AND manifest (m_u == 1)
    when (not (p1EnableDiagonal cfg)) $
      case mX of
        Just xV -> addRowLe [(mU, 1.0), (xV, -1.0)] 0.0
        Nothing -> pure ()

    -- 4c) Manifestness: m_u >= x_uv - r_uv (with x_uv = 1 if non-cluster-fusible)
    --     and if u is NOT executed when v IS executed, v must inline u.
    case (mX, mR) of
      (Just xV, Just rV) -> do
        addRowGe [(mU, 1.0), (xV, -1.0), (rV, 1.0)] 0.0
        -- If cluster-fused (x_uv == 0), both u and v must execute
        addRowGe [(exU, 1.0), (xV, 1.0)] 1.0
        addRowGe [(exV, 1.0), (xV, 1.0)] 1.0
      (Just xV, Nothing) -> do
        addRowGe [(mU, 1.0), (xV, -1.0)] 0.0
        addRowGe [(exU, 1.0), (xV, 1.0)] 1.0
        addRowGe [(exV, 1.0), (xV, 1.0)] 1.0
      (Nothing, Just rV) ->
        -- m_u >= 1 - r_uv  <=>  m_u + r_uv >= 1 (only needed if v executes OR v is itself inlined somewhere!
        -- Even when v is inlined, if r_uv == 0 then u's buffer must still exist!)
        addRowGe [(mU, 1.0), (rV, 1.0)] 1.0
      (Nothing, Nothing) ->
        addRowGe [(mU, 1.0)] 1.0

    -- 4d) Earliest valid inlined-body timestamp tau_v (tight per-edge Big-M):
    --     tau_v >= pi_u + 1 - M_tauInl * r_uv  (if u not inlined into v, v's body needs u's buffer!)
    --     tau_v >= tau_u - bigM * (1 - r_uv)   (if u IS inlined into v, inherit u's body deps!)
    let mTauInl = fromIntegral (max 1 (lstPiOf u + 1)) :: Double
        mSep = mSepOf u v
        mFuse = mFuseOf u v
        mTauV = mTauOf v
    case mR of
      Just rV -> do
        addRowGe [(tauV, 1.0), (piU, -1.0), (rV, mTauInl)] 1.0
        addRowGe [(tauV, 1.0), (tauU, -1.0), (rV, -bigM)] (negate bigM)
      Nothing ->
        addRowGe [(tauV, 1.0), (piU, -1.0)] 1.0

    -- 4e) Acyclicity & cluster timestamp pi (relaxing by +f_uv for EMRowLocal/EMAssocUnpack):
    let mExtraF = Map.lookup key rlMap <|> Map.lookup key auMap
        extraFTerm = maybe [] (\fv -> [(fv, 1.0)]) mExtraF
    case (mX, mR) of
      (Just xV, Just rV) -> do
        -- When r_uv == 0: pi_v - pi_u >= x_uv AND pi_v - pi_u <= mFuse * x_uv
        addRowGe [(piV, 1.0), (piU, -1.0), (xV, -1.0), (rV, mSep)] 0.0
        addRowLe [(piV, 1.0), (piU, -1.0), (xV, negate mFuse), (rV, negate mFuse)] 0.0
        -- When r_uv == 1: pi_v >= tau_u
        addRowGe [(piV, 1.0), (tauU, -1.0), (rV, negate mTauV)] (negate mTauV)
      (Just xV, Nothing) -> do
        addRowGe [(piV, 1.0), (piU, -1.0), (xV, -1.0)] 0.0
        addRowLe [(piV, 1.0), (piU, -1.0), (xV, negate mFuse)] 0.0
      (Nothing, Just rV) -> do
        -- When r_uv == 0 && f_uv == 0: pi_v >= pi_u + 1
        addRowGe ([(piV, 1.0), (piU, -1.0), (rV, mSep)] <> extraFTerm) 1.0
        -- When r_uv == 1: pi_v >= tau_u
        addRowGe [(piV, 1.0), (tauU, -1.0), (rV, negate mTauV)] (negate mTauV)
      (Nothing, Nothing) ->
        when (fgnKind srcN /= NKInput) $
          addRowGe ([(piV, 1.0), (piU, -1.0)] <> extraFTerm) 1.0

    -- 4f) Exact normalized work-duplication accounting for inlinable edges:
    --     mulEdge_uv >= relMult_uv * mul_v - M_uv * (1 - r_uv)
    --     plus exact Big-M-free cuts:
    --       mulEdge_uv >= relMult_uv * minMul_v * r_uv  (tight even when exec_v == 0!)
    --       mulEdge_uv >= relMult_uv * (r_uv + exec_v - 1)
    case mR of
      Just rV -> do
        let evUV = edgeEvalMap Map.! key
            eV = evalMap IM.! v
            rm = relEdgeMult e
            minMulV = IM.findWithDefault 1.0 v minMuls
            mUV = rm * IM.findWithDefault 1.0e4 v maxMuls
        addRowGe [(evUV, 1.0), (eV, negate rm), (rV, negate mUV)] (negate mUV)
        when (minMulV > 0.0) $
          addRowGe [(evUV, 1.0), (rV, negate (rm * minMulV))] 0.0
        addRowGe [(evUV, 1.0), (rV, negate rm), (exV, negate rm)] (negate rm)
      Nothing -> pure ()

  -- 5. Total relative evaluation multiplicity per node:
  --    mul_u >= exec_u + sum_{(u,v) in E_inl} mulEdge_uv
  let outInlEdges =
        foldl'
          (\m e -> if effCanInline e then IM.insertWith (++) (fgeSrc e) [e] m else m)
          IM.empty
          edges
  forM_ nodes $ \n -> do
    let nid = fgnId n
        eU = evalMap IM.! nid
        exU = execMap IM.! nid
        inlVars = [(edgeEvalMap Map.! (nid, fgeDst e), -1.0) | e <- IM.findWithDefault [] nid outInlEdges]
    addRowGe ((eU, 1.0) : (exU, -1.0) : inlVars) 0.0

  -- 6. Horizontal fusion constraints: -mVU * h_uv <= pi_u - pi_v <= mUV * h_uv
  --    and both nodes must execute if horizontally fused (exec_u >= 1 - h_uv, exec_v >= 1 - h_uv)
  forM_ (Map.toList hMap) $ \((u, v), hV) -> do
    let piU = piMap IM.! u
        piV = piMap IM.! v
        exU = execMap IM.! u
        exV = execMap IM.! v
        mUV = mHorizOf u v
        mVU = mHorizOf v u
    addRowLe [(piU, 1.0), (piV, -1.0), (hV, negate mUV)] 0.0
    addRowLe [(piV, 1.0), (piU, -1.0), (hV, negate mVU)] 0.0
    addRowGe [(exU, 1.0), (hV, 1.0)] 1.0
    addRowGe [(exV, 1.0), (hV, 1.0)] 1.0

  -- 6b. Barrier-level critical path objective for cooperative grid targets (ExecGrid):
  --     Continuous wave depth variables (lambda_u, lamTau_u) and makespan L = max_u lambda_u
  --     with objective term + (timeScale * p1SyncPenalty) * L. Same-size pointwise NKFor
  --     chains, cluster-fused edges (x_uv = 0), and inlined edges (r_uv = 1) incur 0
  --     barrier increment, biasing Phase 1 to fuse/inline along the critical sync path!
  when (p1SyncPenalty cfg > 0.0) $ do
    let syncCost = timeScale * p1SyncPenalty cfg
    maxLamVar <- addContVar 0.0 (fromIntegral maxRank) syncCost
    lamMap <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
      let nid = fgnId n
      v <-
        if fgnKind n == NKInput
          then addContVar 0.0 0.0 0.0
          else addContVar 0.0 (fromIntegral maxRank) 0.0
      when (fgnKind n /= NKInput) $
        addRowGe [(maxLamVar, 1.0), (v, -1.0)] 0.0
      pure (nid, v)
    lamTauMap <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
      v <- addContVar 0.0 (fromIntegral (maxRank + 1)) 0.0
      pure (fgnId n, v)
    forM_ edges $ \e -> do
      let u = fgeSrc e
          v = fgeDst e
          key = (u, v)
          srcN = fgNodes fg IM.! u
          dstN = fgNodes fg IM.! v
          lamU = lamMap IM.! u
          lamV = lamMap IM.! v
          ltU = lamTauMap IM.! u
          ltV = lamTauMap IM.! v
          mX = Map.lookup key xMap
          mR = Map.lookup key rMap
          samePt =
            fgeCanCluster e
              && fgnKind srcN == NKFor
              && fgnKind dstN == NKFor
              && fgnNumElems srcN == fgnNumElems dstN
          bothTinySerial =
            not (p1TargetCUDA cfg)
              && fgnNumElems srcN < 1024
              && fgnNumElems dstN < 1024
              && fgnKind srcN /= NKIterate
              && fgnKind dstN /= NKIterate
          stepInc = if samePt || bothTinySerial then 0.0 else 1.0
      let mExtraF = Map.lookup key rlMap <|> Map.lookup key auMap
          extraLamTerm = maybe [] (\fv -> [(fv, stepInc)]) mExtraF
      when (fgnKind srcN /= NKInput) $ do
        case mR of
          Just rV -> do
            addRowGe ([(ltV, 1.0), (lamU, -1.0), (rV, bigM)] <> extraLamTerm) stepInc
            addRowGe [(ltV, 1.0), (ltU, -1.0), (rV, -bigM)] (negate bigM)
          Nothing ->
            addRowGe ([(ltV, 1.0), (lamU, -1.0)] <> extraLamTerm) stepInc
        case (mX, mR) of
          (Just xV, Just rV) -> do
            addRowGe [(lamV, 1.0), (lamU, -1.0), (xV, negate stepInc), (rV, bigM)] 0.0
            addRowLe [(lamV, 1.0), (lamU, -1.0), (xV, -bigM), (rV, -bigM)] 0.0
            addRowGe [(lamV, 1.0), (ltU, -1.0), (rV, -bigM)] (negate bigM)
          (Just xV, Nothing) -> do
            addRowGe [(lamV, 1.0), (lamU, -1.0), (xV, negate stepInc)] 0.0
            addRowLe [(lamV, 1.0), (lamU, -1.0), (xV, -bigM)] 0.0
          (Nothing, Just rV) -> do
            addRowGe ([(lamV, 1.0), (lamU, -1.0), (rV, bigM)] <> extraLamTerm) stepInc
            addRowGe [(lamV, 1.0), (ltU, -1.0), (rV, -bigM)] (negate bigM)
          (Nothing, Nothing) ->
            addRowGe ([(lamV, 1.0), (lamU, -1.0)] <> extraLamTerm) stepInc
    forM_ (Map.toList hMap) $ \((u, v), hV) -> do
      let lamU = lamMap IM.! u
          lamV = lamMap IM.! v
      addRowLe [(lamU, 1.0), (lamV, -1.0), (hV, -bigM)] 0.0
      addRowLe [(lamV, 1.0), (lamU, -1.0), (hV, -bigM)] 0.0

  -- 7. Big-M-free Anchor Mutual Exclusion via Potential-Fusion Component Pruning
  --    + Direct 1-Hop/2-Hop Facet Cuts + Lazy Multicut Path Separation:
  --    Two conflicting anchors in different connected components of the
  --    potential-fusion graph G_{xh} = (V, E_x ∪ E_h) can NEVER merge into the
  --    same cluster (zero binaries, zero Big-M!). Same-component pairs get
  --    direct Big-M-free facet cuts on 1-hop/2-hop bridges plus exact lazy
  --    multicut path cuts ∑_{e ∈ P} s_e >= 1 in sepPhase1Cuts.
  let lookupSepXH a b =
        let p = if a < b then (a, b) else (b, a)
         in Map.lookup p xMap <|> Map.lookup p hMap
      xhAdj =
        foldl'
          (\m ((a, b), _) -> IM.insertWith (++) a [b] (IM.insertWith (++) b [a] m))
          IM.empty
          (Map.toList xMap <> Map.toList hMap)
      xhCompOf :: IM.IntMap Int
      xhCompOf =
        let bfs vis _ [] = (IM.empty, vis)
            bfs vis cid (q : qs)
              | IS.member q vis = bfs vis cid qs
              | otherwise =
                  let vis' = IS.insert q vis
                      nbrs = filter (`IS.notMember` vis') (IM.findWithDefault [] q xhAdj)
                      (mp, vis'') = bfs vis' cid (qs <> nbrs)
                   in (IM.insert q cid mp, vis'')
            go _ _ [] = IM.empty
            go vis !cid (u : us)
              | IS.member u vis = go vis cid us
              | otherwise =
                  let (mp, vis') = bfs vis cid [u]
                   in IM.union mp (go vis' (cid + 1) us)
         in go IS.empty 0 (map fgnId nodes)
      sameCompConflictAnchors =
        [ (u1, u2)
          | grp <- Map.elems domGroups,
            let anchors =
                  [ (nid, ac)
                    | nid <- sort grp,
                      let ac = nodeAnchorClass (p1TargetCUDA cfg) (fgNodes fg IM.! nid),
                      ac /= AnchorNone
                  ],
            (u1, ac1) <- anchors,
            (u2, ac2) <- anchors,
            u1 < u2,
            not (anchorsCanCoexist ac1 ac2),
            IM.lookup u1 xhCompOf == IM.lookup u2 xhCompOf
        ]
      -- Partition same-component conflicting anchors into:
      --   (a) Transitively ordered pairs (u1 ->+ u2 or u2 ->+ u1): separated
      --       exactly with ZERO binaries & ZERO Big-M via linear pi_hi - pi_lo >= 1
      --       (transitively reduced so O(A) rows instead of O(A^2)!).
      --   (b) Incomparable pairs: separated via 1-hop/2-hop facet cuts + Big-M-free
      --       lazy multicut path separation in sepPhase1Cuts.
      orderedConflictEdges =
        [ if IS.member u2 (IM.findWithDefault IS.empty u1 reachMap)
            then (u1, u2)
            else (u2, u1)
          | (u1, u2) <- sameCompConflictAnchors,
            IS.member u2 (IM.findWithDefault IS.empty u1 reachMap)
              || IS.member u1 (IM.findWithDefault IS.empty u2 reachMap)
        ]
      orderedConflictAdj =
        foldl' (\m (a, b) -> IM.insertWith IS.union a (IS.singleton b) m) IM.empty orderedConflictEdges
      reducedOrderedConflicts =
        [ (a, b)
          | (a, b) <- orderedConflictEdges,
            not $
              any
                (\w -> IS.member b (IM.findWithDefault IS.empty w reachMap))
                (IS.toList (IS.delete b (IM.findWithDefault IS.empty a orderedConflictAdj)))
        ]
      incompConflictAnchors =
        [ (u1, u2)
          | (u1, u2) <- sameCompConflictAnchors,
            not (IS.member u2 (IM.findWithDefault IS.empty u1 reachMap)),
            not (IS.member u1 (IM.findWithDefault IS.empty u2 reachMap))
        ]
  forM_ reducedOrderedConflicts $ \(loA, hiA) ->
    addRowGe [(piMap IM.! hiA, 1.0), (piMap IM.! loA, -1.0)] 1.0
  forM_ incompConflictAnchors $ \(u1, u2) -> do
    -- 1-hop direct edge separation: s_{u1,u2} == 1
    case lookupSepXH u1 u2 of
      Just s12 -> addRowGe [(s12, 1.0)] 1.0
      Nothing -> pure ()
    -- 2-hop common-neighbor facet cuts: s_{u1,w} + s_{w,u2} >= 1
    let n1 = IS.fromList (IM.findWithDefault [] u1 xhAdj)
        n2 = IS.fromList (IM.findWithDefault [] u2 xhAdj)
        common2 = IS.toAscList (IS.intersection n1 n2)
    forM_ common2 $ \w ->
      case (lookupSepXH u1 w, lookupSepXH w u2) of
        (Just s1w, Just sw2) -> addRowGe [(s1w, 1.0), (sw2, 1.0)] 1.0
        _ -> pure ()
    -- 3-hop bridge facet cuts: s_{u1,w1} + s_{w1,w2} + s_{w2,u2} >= 1
    -- Anchors (NContract/NRunST) have tiny degree in G_{xh} (usually 1 epilogue),
    -- so enumerating 3-hop bridges up front eliminates nearly all lazy rounds!
    when (IS.size n1 <= 4 && IS.size n2 <= 4) $
      forM_ (IS.toAscList n1) $ \w1 ->
        when (w1 /= u2) $
          forM_ (IS.toAscList n2) $ \w2 ->
            when (w2 /= u1 && w2 /= w1) $
              case (lookupSepXH u1 w1, lookupSepXH w1 w2, lookupSepXH w2 u2) of
                (Just s1, Just s2, Just s3) -> addRowGe [(s1, 1.0), (s2, 1.0), (s3, 1.0)] 1.0
                _ -> pure ()

  -- 7b. Cross-AssocScan barrier manifestness: in parallel CPU and multi-block
  --     CUDA ClusterAssocScan, preBs executes in Phase 1 and postBs executes
  --     in Phase 3 (a separate loop/kernel). Any edge (u, v) crossing an
  --     NKAssocScan anchor in the same domain (u not downstream of a, v
  --     downstream of a) cannot rely on unmaterialized scalar forwarding, so
  --     u must be either manifest (m_u = 1) or inlined into v (r_uv = 1).
  let assocScanIds = [fgnId n | n <- nodes, fgnKind n == NKAssocScan]
  forM_ assocScanIds $ \aid -> do
    let aDom = fgnDomain (fgNodes fg IM.! aid)
        aDesc = IM.findWithDefault IS.empty aid reachMap
    forM_ edges $ \e -> do
      let u = fgeSrc e
          v = fgeDst e
          nu = fgNodes fg IM.! u
          nv = fgNodes fg IM.! v
      when (u /= aid && fgnDomain nu == aDom && fgnDomain nv == aDom && not (IS.member u aDesc) && IS.member v aDesc) $ do
        let mU = mMap IM.! u
        case Map.lookup (u, v) rMap of
          Just rV -> addRowGe [(mU, 1.0), (rV, 1.0)] 1.0
          Nothing -> addRowGe [(mU, 1.0)] 1.0

  -- 8. Effectful NKernelPrim precedence ordering
  let effectfulIds = sort [fgnId n | n <- nodes, fgnIsEffectful n]
  forM_ (zip effectfulIds (drop 1 effectfulIds)) $ \(e1, e2) ->
    addRowGe [(piMap IM.! e2, 1.0), (piMap IM.! e1, -1.0)] 1.0

  -- 9. Exact cluster-launch counting (rep_u) & shared-input read accounting (load_{p,u})
  --    Only pay 1 launch per cluster and 1 read per shared manifest buffer per cluster!
  forM_ (Map.elems domGroups) $ \grp -> do
    let sortedGrp = sort grp
    forM_ sortedGrp $ \u -> do
      let exU = execMap IM.! u
          earlierLinked =
            [ sepVar
              | prev <- sortedGrp,
                prev < u,
                Just sepVar <- [Map.lookup (prev, u) xMap <|> Map.lookup (prev, u) hMap]
            ]
      -- rep_u >= exec_u - sum_{prev < u} (1 - sep_{prev,u})
      --       = exec_u - k + sum sep_{prev,u}
      -- Continuous in [0, 1] since launchCostOf > 0 and RHS is integral for binary vars.
      repU <- addContVar 0.0 1.0 (launchCostOf (fgNodes fg IM.! u))
      let k = fromIntegral (length earlierLinked) :: Double
      addRowGe ((repU, 1.0) : (exU, -1.0) : [(sv, -1.0) | sv <- earlierLinked]) (negate k)

  -- Launch cost for singleton-domain nodes (NKRunAccum, NKRunSTMulti, NKKernelPrim, NKIterate)
  forM_ nodes $ \n ->
    when (fgnKind n `elem` [NKRunAccum, NKRunSTMulti, NKKernelPrim, NKIterate]) $
      addObjCoeff (execMap IM.! fgnId n) (launchCostOf n)

  -- Shared-input read accounting: for each producer p and consumer u (grouped by domain),
  -- load_{p, u} = 1 unless u does not execute, u inlines p, u vertically fuses with p,
  -- OR u horizontally/vertically fuses with an earlier consumer prev of p in the same domain!
  let consumersByProdDom =
        Map.fromListWith
          (++)
          [ ((fgeSrc e, fgnDomain (fgNodes fg IM.! fgeDst e)), [e])
            | e <- edges
          ]
  forM_ (Map.elems consumersByProdDom) $ \cEdges -> do
    let sortedCons = sortOn fgeDst cEdges
    forM_ sortedCons $ \e -> do
      let p = fgeSrc e
          u = fgeDst e
          srcN = fgNodes fg IM.! p
          dstN = fgNodes fg IM.! u
          exU = execMap IM.! u
          rCost = readCostOf srcN dstN (fgeMult e)
      loadPU <- addContVar 0.0 1.0 rCost
      let mX = Map.lookup (p, u) xMap
          mR = Map.lookup (p, u) rMap
          earlierSameProd =
            [ sepVar
              | ePrev <- sortedCons,
                fgeDst ePrev < u,
                let prev = fgeDst ePrev,
                Just sepVar <- [Map.lookup (prev, u) xMap <|> Map.lookup (prev, u) hMap]
            ]
          -- load >= exec_u - r_{p,u} - (1 - x_{p,u}) - sum (1 - sep_{prev,u})
          -- Rewrite: load - exec_u + r_{p,u} - x_{p,u} - sum sep_{prev,u} >= -(hasX + k)
          hasX = maybe 0.0 (const 1.0) mX
          k = fromIntegral (length earlierSameProd) :: Double
          terms =
            [(loadPU, 1.0), (exU, -1.0)]
              <> maybe [] (\rv -> [(rv, 1.0)]) mR
              <> maybe [] (\xv -> [(xv, -1.0)]) mX
              <> [(sv, -1.0) | sv <- earlierSameProd]
      addRowGe terms (negate (hasX + k))

  -- 10. Guaranteed-feasible greedy vertical-fusion primal warm-start for HiGHS.
  --     Single-consumer non-anchor, non-forced-manifest cluster edges fuse (x=0, m=0);
  --     all other edges stay separated (x=1, h=1, r=0, m=1). This ensures HiGHS starts
  --     at t=0 with an incumbent >= classic vertical fusion and never times out with
  --     no feasible solution on large graphs (NN.step, Sch.strang).
  let isForcedManifest n =
        fgnKind n == NKInput
          || IS.member (fgnId n) rootIds
          || fgnKind n == NKKernelPrim
          || fgnKind n == NKIterate
          || fgnKind n == NKRunSTMulti
          || fgnKind n == NKRunAccum
          || fgnKind n == NKScatter
      greedyInlinedViews =
        IS.fromList
          [ fgnId n
            | n <- nodes,
              not (isForcedManifest n),
              fgnInlinable n,
              let outs = IM.findWithDefault [] (fgnId n) outAdjAll,
              not (null outs),
              all (\e -> Map.member (fgeSrc e, fgeDst e) rMap) outs,
              fgnIsContigView n
                || ( case outs of
                       [e] ->
                         not (effCanCluster e)
                           && fgeMult e <= 1.05
                           && fgnAstSize n <= 48
                           && not (fgnHasExpensiveOp n)
                       _ -> False
                   )
          ]
      maxWarmClSz = max 1 (p1MaxClusterSize cfg)
      (greedyFusedEdges, _) =
        foldl'
          ( \(fSet, szMap) n ->
              let u = fgnId n
               in if isForcedManifest n
                    || IS.member u greedyInlinedViews
                    || nodeAnchorClass (p1TargetCUDA cfg) n /= AnchorNone
                    then (fSet, szMap)
                    else case IM.findWithDefault [] u outAdjAll of
                      [e] ->
                        let v = fgeDst e
                            szU = IM.findWithDefault 1 u szMap
                            szV = IM.findWithDefault 1 v szMap
                         in if not (IS.member v greedyInlinedViews)
                              && Map.member (u, v) xMap
                              && szU + szV <= maxWarmClSz
                              then (Set.insert (u, v) fSet, IM.insert v (szU + szV) szMap)
                              else (fSet, szMap)
                      _ -> (fSet, szMap)
          )
          (Set.empty, IM.empty)
          nodes
      greedyFusedSrcs = IS.fromList [u | (u, _) <- Set.toList greedyFusedEdges]
      greedyRowLocalEdges =
        computeGreedyRowLocalEdges cfg fg greedyInlinedViews greedyFusedEdges
      rlBlockedNodes =
        IS.fromList (concat [[u, v] | (u, v) <- Set.toList greedyRowLocalEdges])
      greedyHorizEdges =
        computeGreedyHorizPairs
          cfg
          fg
          greedyInlinedViews
          greedyFusedEdges
          (\k@(u, v) -> Map.member k hMap && not (IS.member u rlBlockedNodes) && not (IS.member v rlBlockedNodes))
      -- Compute consistent quotient topological ranks for piMap warm-start hints
      -- (respecting vertical fusion, row-local fusion, and effectful ordering).
      warmRepOf u =
        case [ v
               | e <- IM.findWithDefault [] u outAdjAll,
                 let v = fgeDst e,
                 Set.member (u, v) greedyFusedEdges || Set.member (u, v) greedyRowLocalEdges
             ] of
          (v : _) -> warmRepOf v
          [] -> u
      warmPiMap =
        let effPrev = IM.fromList (zip (drop 1 effectfulIds) effectfulIds)
            step acc n =
              let nid = fgnId n
                  r = warmRepOf nid
                  dagPreds =
                    [ warmRepOf (fgeSrc e)
                      | e <- IM.findWithDefault [] nid inEdgeAdj,
                        let sr = warmRepOf (fgeSrc e),
                        sr /= r,
                        not (IS.member (fgeSrc e) greedyInlinedViews),
                        fgnKind (fgNodes fg IM.! fgeSrc e) /= NKInput
                    ]
                  effPreds = maybe [] (\p -> [warmRepOf p]) (IM.lookup nid effPrev)
                  baseLo = max (estPiOf nid) (IM.findWithDefault 0 r acc)
                  rank1 = foldl' (\best p -> max best (1 + IM.findWithDefault 0 p acc)) baseLo (dagPreds <> effPreds)
               in IM.insert r (min (lstPiOf nid) rank1) acc
            repRanks = foldl' step IM.empty nodes
         in IM.fromList
              [ ( fgnId n,
                  fromIntegral (max (estPiOf (fgnId n)) (min (lstPiOf (fgnId n)) (IM.findWithDefault 0 (warmRepOf (fgnId n)) repRanks))) :: Double
                )
                | n <- nodes,
                  fgnKind n /= NKInput
              ]
  forM_ nodes $ \n -> do
    let nid = fgnId n
        isInl = IS.member nid greedyInlinedViews
    when (not (isForcedManifest n)) $
      setVarHint (mMap IM.! nid) (if IS.member nid greedyFusedSrcs || isInl then 0.0 else 1.0)
    when (fgnKind n /= NKInput && fgnInlinable n && not (IS.member nid rootIds)) $
      setVarHint (execMap IM.! nid) (if isInl then 0.0 else 1.0)
    when (fgnKind n /= NKInput) $
      setVarHint (piMap IM.! nid) (IM.findWithDefault (fromIntegral (estPiOf nid)) nid warmPiMap)
  forM_ (Map.toList xMap) $ \(key, xV) ->
    setVarHint xV (if Set.member key greedyFusedEdges then 0.0 else 1.0)
  forM_ (Map.toList rMap) $ \((u, _), rV) ->
    setVarHint rV (if IS.member u greedyInlinedViews then 1.0 else 0.0)
  forM_ (Map.toList hMap) $ \(key, hV) ->
    setVarHint hV (if Set.member key greedyHorizEdges then 0.0 else 1.0)
  forM_ (Map.toList rlMap) $ \(key, rlV) ->
    setVarHint rlV (if Set.member key greedyRowLocalEdges then 1.0 else 0.0)
  forM_ (Map.toList auMap) $ \(_, auV) ->
    setVarHint auV 0.0

  -- 10b. Phase-1 <-> planTopK Contraction-Tree Co-Optimization:
  --      For any N-ary contraction (N >= 3) with multiple top-K candidate trees,
  --      allocate SOS1 binary tree-choice variables t_{v,k} (sum_k t_{v,k} == 1)
  --      carrying the exact hardware Roofline time delta + scratch tie-break,
  --      then couple each tree's operand preferred axes with upstream layouts.
  treeVarsMap <- fmap IM.fromList $ do
    pairs <- forM_nodes nodes $ \n ->
      case fgnContractTreeCands n of
        cands@(ctc0 : _ : _) -> do
          let baseScore = ctcScore ctc0
              baseScratch = ctcExtraScratch ctc0
          tVars <- sequence
            [ do
                let deltaTime = timeScale * (ctcScore ctc - baseScore)
                    deltaScratch =
                      timeScale * 1.0e-12 * fromIntegral (ctcExtraScratch ctc - baseScratch)
                v <- addBinaryVar (deltaTime + deltaScratch)
                setVarHint v (if idx == (0 :: Int) then 1.0 else 0.0)
                pure (ctc, v)
              | (idx, ctc) <- zip [0 ..] cands
            ]
          addRowEq [(v, 1.0) | (_, v) <- tVars] 1.0
          pure [(fgnId n, tVars)]
        _ -> pure []
    pure (concat pairs)

  -- 11. Joint N-D Physical Data Layout Selection (one-hot l_{u,p} + exact
  --     continuous McCormick edge-layout activation q_{u,v,p} >= l_{u,p} + x_uv - r_uv - 1,
  --     and joint layout <-> contraction-tree coupling q_{u,v,p,k} for multi-tree contractions)
  let hw = p1HardwareProfile cfg
      edgePrefAxis :: FGNode -> FGEdge -> Maybe Int
      edgePrefAxis srcN e =
        case fgePrefAxis e of
          Just ax -> Just ax
          Nothing ->
            let d = length (fgnDims srcN)
                dstN = fgNodes fg IM.! fgeDst e
             in case fgnKind dstN of
                  NKReindex
                    | fgeStridePenalty e >= 0.8 && d >= 2 -> Just (d - 2)
                    | otherwise -> Just (max 0 (d - 1))
                  NKContract ->
                    if fgeStridePenalty e >= 0.5 && d >= 2 then Just (d - 2) else Just (max 0 (d - 1))
                  _ ->
                    if fgeStridePenalty e >= 0.35 then Nothing else Just (max 0 (d - 1))
      edgeAllPrefAxes :: FGNode -> FGEdge -> [Int]
      edgeAllPrefAxes srcN e =
        let dstId = fgeDst e
            roleEids = [eid | RoleContractOp eid <- Set.toList (fgeRoles e)]
            treePrefs =
              case IM.lookup dstId treeVarsMap of
                Just tVars | not (null roleEids) ->
                  catMaybes
                    [ IM.findWithDefault Nothing eid (ctcLeafPrefs ctc)
                      | (ctc, _) <- tVars,
                        eid <- roleEids
                    ]
                _ -> []
         in catMaybes [edgePrefAxis srcN e] <> treePrefs
      addEdgeReadPen ::
        FGNode ->
        FGNode ->
        Int ->
        [Int] ->
        Double ->
        Double ->
        Maybe (VarId s) ->
        Maybe (VarId s) ->
        TensorLayout ->
        Maybe (VarId s) -> -- Nothing => fixed layout (l == 1)
        Maybe (VarId s) -> -- Just tVar => conditioned on contraction tree t_{dst,k}
        Maybe Int ->
        MILPBuilder s ()
      addEdgeReadPen srcN dstN d dims baseReadC effReads mX mR lay mLVar mTVar prefAx = do
        let isNonRow = not (layoutIsRowMajor d lay)
            isCompactStruct = case lay of
              LayoutPackedTriangular {} -> True
              LayoutDiagonal {ldBand = Just _} -> True
              _ -> False
            isTiled = case lay of LayoutTiled {} -> True; LayoutHierarchical {} -> True; _ -> False
            isStrided = case lay of LayoutStrided {} -> True; _ -> False
            isPureTranspDst = isJust (matchPurePermNDNode dstN)
            srcOrthogonal =
              let prefs = concatMap (edgeAllPrefAxes srcN) (IM.findWithDefault [] (fgnId srcN) outAdjAll)
               in Set.size (Set.fromList prefs) >= 2
            physElems = layoutPhysicalSize dims lay
            sizeRatio = fromIntegral physElems / fromIntegral (max 1 (fgnNumElems srcN))
            opExtraPen
              | not isNonRow || isCompactStruct = 0.0
              | fgnKind dstN == NKKernelPrim = 1.5
              | fgnKind dstN `elem` [NKRunST, NKRunSTMulti] = 1.5
              | fgnKind dstN == NKContract && p1TargetCUDA cfg = 4.0
              | fgnKind dstN == NKContract && (not isStrided || fgnNumElems dstN <= 64) = 1.5
              | fgnKind dstN == NKFor && not isPureTranspDst && p1TargetCUDA cfg = 0.85
              | fgnKind dstN == NKFor && not isPureTranspDst && not isStrided && not (isTiled && srcOrthogonal) = 0.65
              | otherwise = 0.0
            effReadRatio =
              if physElems < fgnNumElems srcN
                then layoutAccessPenaltyBytes hw (fgnElemBytes srcN) dims lay prefAx * sizeRatio
                else layoutAccessPenaltyBytes hw (fgnElemBytes srcN) dims lay prefAx
            penFactor = (effReadRatio - 1.0) + opExtraPen
            aluReadC =
              timeScale
                * effReads
                * (layoutIndexAluFlops lay / max 1.0 (effAluFlopsOf srcN))
            penCost = penFactor * baseReadC + aluReadC
            posVars = catMaybes [mLVar, mTVar, mX]
            nPos = length posVars
        if penCost > 1.0e-9
          then
            case (posVars, mR) of
              ([], Nothing) -> pure ()
              ([singleV], Nothing) -> addObjCoeff singleV penCost
              _ -> do
                -- q >= sum posVars - r - (nPos - 1)  <=>  q - sum posVars + r >= -(nPos - 1)
                qVar <- addContVar 0.0 1.0 penCost
                let terms =
                      (qVar, 1.0)
                        : [(v, -1.0) | v <- posVars]
                        <> maybe [] (\rV -> [(rV, 1.0)]) mR
                addRowGe terms (negate (fromIntegral (max 0 (nPos - 1))))
          else
            when (penCost < -1.0e-9) $
              case (posVars, mR) of
                ([], Nothing) -> pure ()
                ([singleV], Nothing) -> addObjCoeff singleV penCost
                _ -> do
                  -- Exact negative read-savings linearization: q <= v for v in posVars, q <= 1 - r
                  qVar <- addContVar 0.0 1.0 penCost
                  forM_ posVars $ \v ->
                    addRowLe [(qVar, 1.0), (v, -1.0)] 0.0
                  case mR of
                    Just rV -> addRowLe [(qVar, 1.0), (rV, 1.0)] 1.0
                    Nothing -> pure ()
  let trueRootSet = IS.fromList (fgRootList fg)
  layoutPairs <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
    let nid = fgnId n
        dims = fgnDims n
        d = length dims
        outEs = IM.findWithDefault [] nid outAdjAll
        isExtBoundary = fgnKind n == NKInput || IS.member nid rootIds
        isTrueRoot = IS.member nid trueRootSet
        isRowMajLocked = Set.member (fgnDigest n) (fgRowMajorLocked fg)
        -- Every internal tensor operation (everything except external inputs
        -- and program output roots) has full layout-aware lowering on CPU and
        -- CUDA. Prune layout binaries on tiny L1-resident tensors (< 4 KiB
        -- unless feeding a contraction >= 1 KiB, structurally triangular/banded,
        -- or user-hinted) to keep Phase-1 MILPs compact and fast.
        totalBytes = fgnNumElems n * fgnElemBytes n
        structCands =
          if isExtBoundary || isRowMajLocked || not (p1EnableLayoutOpt cfg) || (d /= 2 && d /= 3) || totalBytes < 512
            then []
            else detectStructuralLayouts n
        allPrefAxes = concatMap (edgeAllPrefAxes n) outEs
        cands =
          case fgnLayoutHint n of
            -- Respect explicit layout hints on interior nodes AND cospan separator
            -- ports (promoted NKInputs or non-root separator outputs in CSSeries/CSRepeat).
            Just pinned | not isTrueRoot && not isRowMajLocked -> [pinned]
            _ ->
              if isExtBoundary || isRowMajLocked || not (p1EnableLayoutOpt cfg) || d <= 1
                then [rowMajorLayout d]
                else
                  let hasMulti =
                        any (\e -> fgeStridePenalty e >= 0.35 || edgePrefAxis n e /= Just (d - 1)) outEs
                          || any (/= d - 1) allPrefAxes
                      feedsContract = any (\e -> fgnKind (fgNodes fg IM.! fgeDst e) == NKContract) outEs
                      worthLayoutOpt =
                        totalBytes >= 4096
                          || ((feedsContract || hasMulti) && totalBytes >= 1024)
                          || not (null structCands)
                   in if not worthLayoutOpt
                        then [rowMajorLayout d]
                        else
                          let baseCands =
                                candidateLayoutsForShapeWithPrefs
                                  hw
                                  dims
                                  (fgnElemBytes n)
                                  hasMulti
                                  feedsContract
                                  allPrefAxes
                                  Nothing
                           in baseCands <> filter (`notElem` baseCands) structCands
    case cands of
      [] -> pure (nid, [])
      [onlyLay] -> do
        v <- addContVar 1.0 1.0 0.0
        -- When a cospan separator output is pinned to a non-row-major layout,
        -- account for its incremental write/ALU cost so tropical (min, +)
        -- comparison across boundary layouts matches the monolithic MILP.
        let isPinnedNonRow = not (layoutIsRowMajor d onlyLay)
        when (isPinnedNonRow && fgnKind n /= NKInput) $ do
          let physElems = layoutPhysicalSize dims onlyLay
              isCompactStruct = case onlyLay of
                LayoutPackedTriangular {} -> True
                LayoutDiagonal {ldBand = Just _} -> True
                _ -> False
              isTiled = case onlyLay of LayoutTiled {} -> True; LayoutHierarchical {} -> True; _ -> False
              isStrided = case onlyLay of LayoutStrided {} -> True; _ -> False
              hasOrthogonalReads = Set.size (Set.fromList allPrefAxes) >= 2
              stagingExtraElems =
                if not isCompactStruct && fgnKind n `elem` [NKKernelPrim, NKRunST, NKRunSTMulti]
                  then fgnNumElems n
                  else 0
              nonRowWriteExtraElems
                | isCompactStruct = 0
                | isTiled && hasOrthogonalReads && not (p1TargetCUDA cfg) = 0
                | fgnKind n == NKContract = fgnNumElems n
                | p1TargetCUDA cfg = (fgnNumElems n * 3) `div` 4
                | not isStrided = fgnNumElems n `div` 2
                | otherwise = 0
              deltaElems = fromIntegral (physElems - fgnNumElems n + stagingExtraElems + nonRowWriteExtraElems) :: Double
              aluWriteC =
                timeScale
                  * fromIntegral (fgnNumElems n)
                  * (layoutIndexAluFlops onlyLay / max 1.0 (effAluFlopsOf n))
              deltaWriteC =
                timeScale
                  * icWriteWeight cm
                  * (deltaElems * fromIntegral (fgnElemBytes n) / tierBwFor (max 64 (physElems * fgnElemBytes n)))
                  + aluWriteC
          when (abs deltaWriteC > 1.0e-9) $
            addObjCoeff (mMap IM.! nid) deltaWriteC
        -- Even when u's layout is fixed (e.g. NKInput row-major or pinned separator),
        -- couple its read-locality cost with downstream contraction trees AND
        -- with all consumers when pinned to a non-row-major boundary layout.
        forM_ outEs $ \e -> do
          let dstId = fgeDst e
              dstN = fgNodes fg IM.! dstId
              roleEids = [eid | RoleContractOp eid <- Set.toList (fgeRoles e)]
              baseReadC = readCostOf n dstN (fgeMult e)
              effReads =
                min
                  (fromIntegral (fgnNumElems n) * 4.0)
                  (fromIntegral (fgnNumElems dstN) * fgeMult e)
              mX = Map.lookup (nid, dstId) xMap
              mR = Map.lookup (nid, dstId) rMap
          case IM.lookup dstId treeVarsMap of
            Just tVars | not (null roleEids) -> do
              let perOpReadC = baseReadC / fromIntegral (length roleEids)
                  perOpEffReads = effReads / fromIntegral (length roleEids)
              forM_ roleEids $ \eid ->
                forM_ tVars $ \(ctc, tVar) ->
                  let prefAxK = IM.findWithDefault (edgePrefAxis n e) eid (ctcLeafPrefs ctc)
                   in addEdgeReadPen n dstN d dims perOpReadC perOpEffReads mX mR onlyLay Nothing (Just tVar) prefAxK
            _ ->
              when isPinnedNonRow $
                addEdgeReadPen n dstN d dims baseReadC effReads mX mR onlyLay (Just v) Nothing (edgePrefAxis n e)
        pure (nid, [(onlyLay, v)])
      _ -> do
        layVars <- sequence
          [ do
              v <- addBinaryVar 0.0
              setVarHint v (if idx == (0 :: Int) then 1.0 else 0.0)
              -- Incremental write-traffic delta relative to canonical row-major
              -- plus per-element index-calculation ALU overhead for non-strided layouts.
              let physElems = layoutPhysicalSize dims lay
                  isNonRow = not (layoutIsRowMajor d lay)
                  isCompactStruct = case lay of
                    LayoutPackedTriangular {} -> True
                    LayoutDiagonal {ldBand = Just _} -> True
                    _ -> False
                  isTiled = case lay of LayoutTiled {} -> True; LayoutHierarchical {} -> True; _ -> False
                  isStrided = case lay of LayoutStrided {} -> True; _ -> False
                  hasOrthogonalReads = Set.size (Set.fromList allPrefAxes) >= 2
                  stagingExtraElems =
                    if isNonRow && not isCompactStruct && fgnKind n `elem` [NKKernelPrim, NKRunST, NKRunSTMulti]
                      then fgnNumElems n
                      else 0
                  -- Non-row-major writes disable SIMD/vector stores on CPU/CUDA,
                  -- disable BLIS useSharedL3 on NKContract outputs, and disable
                  -- zero-barrier pointwise chaining in ExecGrid mode.
                  nonRowWriteExtraElems
                    | not isNonRow || isCompactStruct = 0
                    | isTiled && hasOrthogonalReads && not (p1TargetCUDA cfg) = 0
                    | fgnKind n == NKContract = fgnNumElems n
                    | p1TargetCUDA cfg = (fgnNumElems n * 3) `div` 4
                    | not isStrided = fgnNumElems n `div` 2
                    | otherwise = 0
                  deltaElems = fromIntegral (physElems - fgnNumElems n + stagingExtraElems + nonRowWriteExtraElems) :: Double
                  aluWriteC =
                    timeScale
                      * fromIntegral (fgnNumElems n)
                      * (layoutIndexAluFlops lay / max 1.0 (effAluFlopsOf n))
                  deltaWriteC =
                    timeScale
                      * icWriteWeight cm
                      * (deltaElems * fromIntegral (fgnElemBytes n) / tierBwFor (max 64 (physElems * fgnElemBytes n)))
                      + aluWriteC
              when (abs deltaWriteC > 1.0e-9) $ do
                -- mLay >= l_{u,p} + m_u - 1 (exact when deltaWriteC > 0; bounded <= l_{u,p} when < 0)
                if deltaWriteC > 0.0
                  then do
                    mLay <- addContVar 0.0 1.0 deltaWriteC
                    addRowGe [(mLay, 1.0), (v, -1.0), (mMap IM.! nid, -1.0)] (-1.0)
                  else do
                    mLay <- addContVar 0.0 1.0 deltaWriteC
                    addRowLe [(mLay, 1.0), (v, -1.0)] 0.0
                    addRowLe [(mLay, 1.0), (mMap IM.! nid, -1.0)] 0.0
              pure (lay, v)
            | (idx, lay) <- zip [0 ..] cands
          ]
        -- Exactly one layout chosen: sum_p l_{u,p} == 1
        addRowEq [(v, 1.0) | (_, v) <- layVars] 1.0
        -- Edge read-locality + compressed-layout bandwidth savings + index-ALU cost
        forM_ outEs $ \e -> do
          let dstId = fgeDst e
              dstN = fgNodes fg IM.! dstId
              prefAx = edgePrefAxis n e
              baseReadC = readCostOf n dstN (fgeMult e)
              effReads =
                min
                  (fromIntegral (fgnNumElems n) * 4.0)
                  (fromIntegral (fgnNumElems dstN) * fgeMult e)
              mX = Map.lookup (nid, dstId) xMap
              mR = Map.lookup (nid, dstId) rMap
              roleEids = [eid | RoleContractOp eid <- Set.toList (fgeRoles e)]
          case IM.lookup dstId treeVarsMap of
            Just tVars | not (null roleEids) -> do
              let perOpReadC = baseReadC / fromIntegral (length roleEids)
                  perOpEffReads = effReads / fromIntegral (length roleEids)
              forM_ roleEids $ \eid ->
                forM_ tVars $ \(ctc, tVar) ->
                  let prefAxK = IM.findWithDefault prefAx eid (ctcLeafPrefs ctc)
                   in forM_ layVars $ \(lay, lVar) ->
                        addEdgeReadPen n dstN d dims perOpReadC perOpEffReads mX mR lay (Just lVar) (Just tVar) prefAxK
            _ ->
              forM_ layVars $ \(lay, lVar) ->
                addEdgeReadPen n dstN d dims baseReadC effReads mX mR lay (Just lVar) Nothing prefAx
        pure (nid, layVars)

  -- 9b. Zero-copy layout-matching N-D transpose credit & decision:
  --     when layout optimization gives a producer u and a pure N-D axis
  --     permutation consumer v matching unpadded strided layouts
  --     ([perm !! a | a <- dstPerm] == srcPerm), v is eliminated at zero cost
  --     via EMZeroCopyAlias directly inside Phase-1!
  zcTrEntries <-
    if not (p1EnableLayoutOpt cfg)
      then pure []
      else fmap catMaybes $
        forM_nodes nodes $ \n -> do
          let nid = fgnId n
              d = length (fgnDims n)
          if fgnKind n `elem` [NKFor, NKReindex] && not (IS.member nid rootIds) && d >= 2
            then case matchPurePermNDNode n of
              Just perm ->
                case [fgeSrc e | e <- IM.findWithDefault [] nid inEdgeAdj] of
                  [srcId]
                    | let srcNd = fgNodes fg IM.! srcId,
                      fgnKind srcNd /= NKInput,
                      length (fgnDims srcNd) == d,
                      [fgnDims n !! a | a <- perm] == fgnDims srcNd -> do
                        let srcLVs = IM.findWithDefault [] srcId layoutPairs
                            dstLVs = IM.findWithDefault [] nid layoutPairs
                            credit = writeCostOf n + launchCostOf n + readCostOf srcNd n 1.0
                            mT = mMap IM.! nid
                        if credit <= 1.0e-9
                          then pure Nothing
                          else do
                            zVars <- fmap catMaybes $
                              sequence
                                [ do
                                    z <- addContVar 0.0 1.0 (negate credit)
                                    addRowLe [(z, 1.0), (sv, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (dv, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (mT, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (execMap IM.! nid, -1.0)] 0.0
                                    -- Zero-copy transpose aliases dstD -> srcD, so srcId MUST
                                    -- be executed and materialized (never inlined/fused away!).
                                    addRowLe [(z, 1.0), (mMap IM.! srcId, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (execMap IM.! srcId, -1.0)] 0.0
                                    -- Zero-copy transpose only eliminates a standalone materialized
                                    -- transpose kernel (not one fused, row-local, or pull-inlined).
                                    case Map.lookup (srcId, nid) xMap of
                                      Just xIn -> addRowLe [(z, 1.0), (xIn, -1.0)] 0.0
                                      Nothing -> pure ()
                                    case Map.lookup (srcId, nid) rMap of
                                      Just rIn -> addRowLe [(z, 1.0), (rIn, 1.0)] 1.0
                                      Nothing -> pure ()
                                    case Map.lookup (srcId, nid) rlMap of
                                      Just rlIn -> addRowLe [(z, 1.0), (rlIn, 1.0)] 1.0
                                      Nothing -> pure ()
                                    forM_ (Map.toList hMap) $ \((ha, hb), hV) ->
                                      when (ha == nid || hb == nid) $
                                        addRowLe [(z, 1.0), (hV, -1.0)] 0.0
                                    forM_ (IM.findWithDefault [] nid outAdjAll) $ \oe -> do
                                      let oKey = (nid, fgeDst oe)
                                      case Map.lookup oKey xMap of
                                        Just xOut -> addRowLe [(z, 1.0), (xOut, -1.0)] 0.0
                                        Nothing -> pure ()
                                      case Map.lookup oKey rMap of
                                        Just rOut -> addRowLe [(z, 1.0), (rOut, 1.0)] 1.0
                                        Nothing -> pure ()
                                      case Map.lookup oKey rlMap of
                                        Just rlOut -> addRowLe [(z, 1.0), (rlOut, 1.0)] 1.0
                                        Nothing -> pure ()
                                    pure (Just (srcId, perm, z))
                                  | (LayoutStrided sPerm sPads, sv) <- srcLVs,
                                    all (== PadNone) (take d sPads),
                                    (LayoutStrided dPerm dPads, dv) <- dstLVs,
                                    all (== PadNone) (take d dPads),
                                    length sPerm == d && length dPerm == d,
                                    [perm !! a | a <- dPerm] == sPerm
                                ]
                            when (length zVars >= 2) $
                              addRowLe [(z, 1.0) | (_, _, z) <- zVars] 1.0
                            pure (if null zVars then Nothing else Just (nid, zVars))
                  _ -> pure Nothing
              Nothing -> pure Nothing
            else pure Nothing
  let zcTrMap = IM.fromList zcTrEntries

  -- 9c. Row-Local physical layout constraints (ClusterRowLocal accesses rows
  --     contiguously in canonical row-major order).
  forM_ (Map.toList rlMap) $ \((u, v), rlV) -> do
    let requireRLRM nid =
          let nLays = IM.findWithDefault [] nid layoutPairs
              nRank = length (fgnDims (fgNodes fg IM.! nid))
           in case [lv | (lay, lv) <- nLays, layoutIsRowMajor nRank lay] of
                (rmV : _) -> addRowLe [(rlV, 1.0), (rmV, -1.0)] 0.0
                [] -> pure ()
    requireRLRM u
    requireRLRM v

  -- 9e. Global Root-Slice Zero-Copy DPS (EMZeroCopyAlias)
  let rootCountsMap = foldl' (\m r -> IM.insertWith (+) r (1 :: Int) m) IM.empty (fgRootList fg)
      digestToNodeId = Map.fromList [(fgnDigest nd, fgnId nd) | nd <- nodes]
  rootDPSEntries <- fmap catMaybes $
    forM_nodes (zip [0 :: Int ..] (fgRootList fg)) $ \(outIdx, rId) ->
      case IM.lookup rId (fgNodes fg) of
        Just rN
          | IM.lookup rId rootCountsMap == Just 1,
            fgnKind rN == NKFor,
            isNothing (fgnLayoutHint rN),
            SomeRawNode (NFor _ _ b body) <- fgnRaw rN,
            Just rawSlices <- matchRootDisjointSlices (fgDimEnv fg) (fgnNumElems rN) (nameOf b) body ->
              let resA = resolveDigestKey (fgAliases fg)
                  resolved = [(resA d, off, cnt) | (d, off, cnt) <- rawSlices]
                  sliceDigs = [d | (d, _, _) <- resolved]
                  eB = fgnElemBytes rN
                  sliceSrcIds =
                    [ (sid, off, cnt)
                      | (d, off, cnt) <- resolved,
                        Just sid <- [Map.lookup d digestToNodeId],
                        let sN = fgNodes fg IM.! sid,
                        fgnKind sN /= NKInput,
                        not (IS.member sid rootIds),
                        fgnNumElems sN == cnt,
                        fgnElemBytes sN == eB,
                        ((off * eB) `mod` 16 == 0 || cnt == 1)
                    ]
               in if length sliceSrcIds == length resolved && length sliceDigs == Set.size (Set.fromList sliceDigs)
                    then do
                      let credit = writeCostOf rN + launchCostOf rN + sum [readCostOf (fgNodes fg IM.! sid) rN 1.0 | (sid, _, _) <- sliceSrcIds]
                      dpsV <- addBinaryVar (negate credit)
                      setVarHint dpsV 0.0
                      forM_ sliceSrcIds $ \(sid, _, _) -> do
                        addRowLe [(dpsV, 1.0), (mMap IM.! sid, -1.0)] 0.0
                        -- Slice producer must stay canonical row-major for direct DPS memcpy offset!
                        let sLays = IM.findWithDefault [] sid layoutPairs
                            sRank = length (fgnDims (fgNodes fg IM.! sid))
                        case [lv | (lay, lv) <- sLays, layoutIsRowMajor sRank lay] of
                          (rmV : _) -> addRowLe [(dpsV, 1.0), (rmV, -1.0)] 0.0
                          [] -> addRowLe [(dpsV, 1.0)] 0.0
                      pure (Just (rId, (outIdx, resolved, dpsV)))
                    else pure Nothing
        _ -> pure Nothing
  let rootDPSMap = IM.fromList rootDPSEntries

  -- 9f. Global In-Place ST Handoff (EMZeroCopyAlias)
  let collectSTHandoffs :: forall m. Int -> [STStmt m] -> STMTabPlan -> MILPBuilder s [((Int, Int), VarId s)]
      collectSTHandoffs dstId stms stPlan =
        let resA = resolveDigestKey (fgAliases fg)
            dstNd = fgNodes fg IM.! dstId
            digestToId = Map.fromList [(fgnDigest nd, fgnId nd) | nd <- nodes]
            cands =
              [ (srcId, srcNd)
                | STNewMTab tid _ initN <- stms,
                  let tidInt = nameId tid,
                  IM.member tidInt (stmpDirectOutIds stPlan),
                  not (IS.member tidInt (stmpSkipInitIds stPlan)),
                  Just srcId <- [Map.lookup (resA (rawNodeDigest initN)) digestToId],
                  let srcNd = fgNodes fg IM.! srcId,
                  fgnKind srcNd /= NKInput,
                  not (IS.member srcId rootIds),
                  fgnNumElems srcNd == fgnNumElems dstNd,
                  fgnElemBytes srcNd == fgnElemBytes dstNd,
                  length (IM.findWithDefault [] srcId outAdjAll) == 1
              ]
         in sequence
              [ do
                  let isNonFusableSrc =
                        not (Map.member (srcId, dstId) xMap)
                          && not (Map.member (srcId, dstId) rMap)
                      -- Eliminating STNewMTab's copy loop saves copy read+write traffic;
                      -- for non-fusable/non-inlinable producers (e.g. ST -> ST chains like cholesky -> triSolve),
                      -- it also avoids an extra-scratchpad allocation & barrier.
                      credit =
                        writeCostOf srcNd
                          + readCostOf srcNd dstNd 1.0
                          + if isNonFusableSrc
                            then launchCostOf dstNd + timeScale * p1SyncPenalty cfg
                            else 0.0
                  v <- addContVar 0.0 1.0 (negate credit)
                  -- In-place ST handoff writes src directly into dst's manifest
                  -- output slot, so src and dst must be separate clusters (if
                  -- fusable, fusion already dominates handoff), BOTH src and dst
                  -- must be manifest, canonical row-major, not aliased by a
                  -- zero-copy transpose, and not fusing a post-binding onto dst.
                  case Map.lookup (srcId, dstId) xMap of
                    Just xIn -> addRowLe [(v, 1.0), (xIn, -1.0)] 0.0
                    Nothing -> pure ()
                  addRowLe [(v, 1.0), (mMap IM.! srcId, -1.0)] 0.0
                  addRowLe [(v, 1.0), (mMap IM.! dstId, -1.0)] 0.0
                  forM_ (IM.findWithDefault [] srcId zcTrMap) $ \(_, _, zV) ->
                    addRowLe [(v, 1.0), (zV, 1.0)] 1.0
                  forM_ (IM.elems zcTrMap) $ \zs ->
                    forM_ zs $ \(zSrc, _, zV) ->
                      when (zSrc == srcId) $
                        addRowLe [(v, 1.0), (zV, 1.0)] 1.0
                  forM_ (IM.findWithDefault [] dstId outAdjAll) $ \oe ->
                    case Map.lookup (dstId, fgeDst oe) xMap of
                      Just xOut -> addRowLe [(v, 1.0), (xOut, -1.0)] 0.0
                      Nothing -> pure ()
                  let requireRM nid =
                        let nLays = IM.findWithDefault [] nid layoutPairs
                            nRank = length (fgnDims (fgNodes fg IM.! nid))
                         in case [lv | (lay, lv) <- nLays, layoutIsRowMajor nRank lay] of
                              (rmV : _) -> addRowLe [(v, 1.0), (rmV, -1.0)] 0.0
                              [] -> pure ()
                  requireRM srcId
                  requireRM dstId
                  case Map.lookup (srcId, dstId) rMap of
                    Just rV -> addRowLe [(v, 1.0), (rV, 1.0)] 1.0
                    Nothing -> pure ()
                  pure ((srcId, dstId), v)
                | (srcId, srcNd) <- cands
              ]
  stHandoffPairs <- fmap concat $
    forM_nodes nodes $ \n ->
      case fgnRaw n of
        SomeRawNode (NRunST _ _ (STProgram stms resNm)) ->
          let stPlan = analyzeSTMTabPlan stms (IM.singleton (nameId resNm) (fgnDigest n))
           in collectSTHandoffs (fgnId n) stms stPlan
        _ -> pure []
  let stHandoffMap = Map.fromList stHandoffPairs

  -- Record domain groups with |grp| > 10 for exact lazy triangle cut separation!
  let largeDomGroups =
        [ sort grp
          | grp <- Map.elems domGroups,
            p1EnableTriangleCuts cfg && length grp > 10
        ]

  let rootWriteOffset =
        sum
          [ rootWriteCostOf n
            | n <- nodes,
              IS.member (fgnId n) rootIds,
              fgnKind n /= NKInput
          ]
      totalObjOffset = xSpillOffset + hSpillOffset + rootWriteOffset

  pure
    Phase1Vars
      { pvX = xMap,
        pvH = hMap,
        pvR = rMap,
        pvM = mMap,
        pvExec = execMap,
        pvPi = piMap,
        pvTau = tauMap,
        pvEval = evalMap,
        pvEdgeEval = edgeEvalMap,
        pvTree = treeVarsMap,
        pvLayout = layoutPairs,
        pvRL = rlMap,
        pvAU = auMap,
        pvZeroCopyTr = zcTrMap,
        pvRootDPS = rootDPSMap,
        pvSTHandoff = stHandoffMap,
        pvLargeDomGroups = largeDomGroups,
        pvConflictAnchors = incompConflictAnchors,
        pvObjOffset = totalObjOffset
      }
  where
    forM_nodes :: [a] -> (a -> MILPBuilder s b) -> MILPBuilder s [b]
    forM_nodes xs f = mapM f xs

-- | Detect 2D or 3D batched square triangular, unit-diagonal triangular,
-- diagonal, and banded @NFor@ producers (e.g., @select (i <= j) expr 0@,
-- @select (i < j) expr (select (i == j) 1 0)@, @select (i == j) expr 0@,
-- @select (abs (i - j) <= bw) expr 0@) to propose compressed
-- 'LayoutPackedTriangular' / 'LayoutDiagonal' candidates to Phase-1 MILP.
detectStructuralLayouts :: FGNode -> [TensorLayout]
detectStructuralLayouts n =
  case (fgnDims n, fgnRaw n) of
    ([r, c], SomeRawNode (NFor _ _ b body))
      | r == c && r >= 8 -> detectForAxes (binderId b) r 0 1 [] body
    ([_b, r, c], SomeRawNode (NFor _ _ b body))
      | r == c && r >= 8 -> detectForAxes (binderId b) r 1 2 [0] body
    _ -> []
  where
    detectForAxes ::
      forall m a.
      (TensorScalar a) =>
      Int ->
      Int ->
      Int ->
      Int ->
      [Int] ->
      RawExpr m a ->
      [TensorLayout]
    detectForAxes lv matN axI axJ batchAxes body =
      let triCands = case matchTriMask IM.empty lv axI axJ body of
            Just (True, dm) -> [packedUpperTriLayout [axI, axJ] batchAxes dm]
            Just (False, dm) -> [packedLowerTriLayout [axI, axJ] batchAxes dm]
            Nothing -> []
          bandCands = case matchBandMask IM.empty lv matN axI axJ body of
            Just (lo, hi) -> [bandedDiagonalLayout [axI, axJ] batchAxes lo hi]
            Nothing -> []
       in triCands <> bandCands

    extendAxEnv :: forall m c. IM.IntMap Int -> Int -> Int -> RawExpr m c -> IM.IntMap Int
    extendAxEnv axEnv lv v rhs =
      case matchAxisExpr axEnv lv rhs of
        Just ax -> IM.insert v ax axEnv
        Nothing -> IM.delete v axEnv

    matchAxisExpr :: forall m c. IM.IntMap Int -> Int -> RawExpr m c -> Maybe Int
    matchAxisExpr axEnv lv = \case
      EOrd _ ix -> extractAxisCoord lv ix
      EScalarVar _ v _ -> IM.lookup (nameId v) axEnv
      EAnnotate _ _ x -> matchAxisExpr axEnv lv x
      _ -> Nothing

    matchInt64Lit :: forall m c. (TensorScalar c) => RawExpr m c -> Maybe Int
    matchInt64Lit (ELit _ v) =
      case eqT @c @Int64 of
        Just Refl -> Just (fromIntegral v)
        Nothing -> Nothing
    matchInt64Lit _ = Nothing

    isZeroLit :: forall m a. (TensorScalar a) => RawExpr m a -> Bool
    isZeroLit (ELit _ z) = z == runIdentity (scalarZeroE (Proxy @a))
    isZeroLit _ = False

    isOneLit :: forall m a. (TensorScalar a) => RawExpr m a -> Bool
    isOneLit (ELit _ o) = o == runIdentity (scalarOneE (Proxy @a))
    isOneLit _ = False

    -- Match triangular or unit-diagonal triangular mask (tracking CSE ELet-bound axis ordinals).
    matchTriMask :: forall m a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> RawExpr m a -> Maybe (Bool, DiagMode)
    matchTriMask axEnv lv axI axJ = \case
      ELet _ b rhs x -> matchTriMask (extendAxEnv axEnv lv (binderId b) rhs) lv axI axJ x
      EAnnotate _ _ x -> matchTriMask axEnv lv axI axJ x
      ESelect _ cond _ fallback
        | Just (isUpper, DiagImplicitZero) <- matchTriCond axEnv lv axI axJ False cond,
          isUnitDiagFallback axEnv lv axI axJ fallback ->
            Just (isUpper, DiagImplicitUnit)
      EIf _ cond _ fallback
        | Just (isUpper, DiagImplicitZero) <- matchTriCond axEnv lv axI axJ False cond,
          isUnitDiagFallback axEnv lv axI axJ fallback ->
            Just (isUpper, DiagImplicitUnit)
      ESelect _ cond tBr fBr
        | isEqCond axEnv lv axI axJ False cond,
          isOneLit tBr,
          Just (isUpper, DiagImplicitZero) <- matchTriMask axEnv lv axI axJ fBr ->
            Just (isUpper, DiagImplicitUnit)
      EIf _ cond tBr fBr
        | isEqCond axEnv lv axI axJ False cond,
          isOneLit tBr,
          Just (isUpper, DiagImplicitZero) <- matchTriMask axEnv lv axI axJ fBr ->
            Just (isUpper, DiagImplicitUnit)
      ESelect _ cond tBr fBr
        | isZeroLit fBr,
          Just (isUpper, DiagStored) <- matchTriCond axEnv lv axI axJ False cond,
          hasUnitDiagOnEq axEnv lv axI axJ tBr ->
            Just (isUpper, DiagImplicitUnit)
      EIf _ cond tBr fBr
        | isZeroLit fBr,
          Just (isUpper, DiagStored) <- matchTriCond axEnv lv axI axJ False cond,
          hasUnitDiagOnEq axEnv lv axI axJ tBr ->
            Just (isUpper, DiagImplicitUnit)
      ESelect _ cond _ fBr
        | isZeroLit fBr -> matchTriCond axEnv lv axI axJ False cond
      ESelect _ cond tBr _
        | isZeroLit tBr -> matchTriCond axEnv lv axI axJ True cond
      EIf _ cond _ fBr
        | isZeroLit fBr -> matchTriCond axEnv lv axI axJ False cond
      EIf _ cond tBr _
        | isZeroLit tBr -> matchTriCond axEnv lv axI axJ True cond
      _ -> Nothing

    isUnitDiagFallback :: forall m a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> RawExpr m a -> Bool
    isUnitDiagFallback axEnv lv axI axJ = \case
      ELet _ b rhs x -> isUnitDiagFallback (extendAxEnv axEnv lv (binderId b) rhs) lv axI axJ x
      EAnnotate _ _ x -> isUnitDiagFallback axEnv lv axI axJ x
      ESelect _ c t f ->
        (isEqCond axEnv lv axI axJ False c && isOneLit t && isZeroLit f)
          || (isEqCond axEnv lv axI axJ True c && isZeroLit t && isOneLit f)
      EIf _ c t f ->
        (isEqCond axEnv lv axI axJ False c && isOneLit t && isZeroLit f)
          || (isEqCond axEnv lv axI axJ True c && isZeroLit t && isOneLit f)
      _ -> False

    hasUnitDiagOnEq :: forall m a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> RawExpr m a -> Bool
    hasUnitDiagOnEq axEnv lv axI axJ = \case
      ELet _ b rhs x -> hasUnitDiagOnEq (extendAxEnv axEnv lv (binderId b) rhs) lv axI axJ x
      EAnnotate _ _ x -> hasUnitDiagOnEq axEnv lv axI axJ x
      ESelect _ c t _ -> isEqCond axEnv lv axI axJ False c && isOneLit t
      EIf _ c t _ -> isEqCond axEnv lv axI axJ False c && isOneLit t
      _ -> False

    isEqCond :: forall m. IM.IntMap Int -> Int -> Int -> Int -> Bool -> RawExpr m Bool -> Bool
    isEqCond axEnv lv axI axJ invert = \case
      ECmp _ op0 lhs rhs
        | (matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ)
            || (matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI) ->
            case (if invert then invertOp op0 else op0) of
              CEq -> True
              _ -> False
      _ -> False

    matchTriCond :: forall m. IM.IntMap Int -> Int -> Int -> Int -> Bool -> RawExpr m Bool -> Maybe (Bool, DiagMode)
    matchTriCond axEnv lv axI axJ invert = \case
      ECmp _ op0 lhs rhs
        | matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ ->
            case (if invert then invertOp op0 else op0) of
              CLe -> Just (True, DiagStored)
              CLt -> Just (True, DiagImplicitZero)
              CGe -> Just (False, DiagStored)
              CGt -> Just (False, DiagImplicitZero)
              _ -> Nothing
        | matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI ->
            case (if invert then invertOp op0 else op0) of
              CLe -> Just (False, DiagStored)
              CLt -> Just (False, DiagImplicitZero)
              CGe -> Just (True, DiagStored)
              CGt -> Just (True, DiagImplicitZero)
              _ -> Nothing
      _ -> Nothing

    matchBandMask :: forall m a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> Int -> RawExpr m a -> Maybe (Int, Int)
    matchBandMask axEnv lv matN axI axJ = \case
      ELet _ b rhs x -> matchBandMask (extendAxEnv axEnv lv (binderId b) rhs) lv matN axI axJ x
      EAnnotate _ _ x -> matchBandMask axEnv lv matN axI axJ x
      ESelect _ cond _ fBr
        | isZeroLit fBr -> matchBandCond axEnv lv matN axI axJ False cond
      ESelect _ cond tBr _
        | isZeroLit tBr -> matchBandCond axEnv lv matN axI axJ True cond
      EIf _ cond _ fBr
        | isZeroLit fBr -> matchBandCond axEnv lv matN axI axJ False cond
      EIf _ cond tBr _
        | isZeroLit tBr -> matchBandCond axEnv lv matN axI axJ True cond
      _ -> Nothing

    matchBandCond :: forall m. IM.IntMap Int -> Int -> Int -> Int -> Int -> Bool -> RawExpr m Bool -> Maybe (Int, Int)
    matchBandCond axEnv lv matN axI axJ invert cond
      | isEqCond axEnv lv axI axJ invert cond = Just (0, 0)
      | not invert = case cond of
          ECmp _ op0 (EUnOp _ UAbs (EBinOp _ BSub lhs rhs)) bwExpr
            | Just bw <- matchInt64Lit bwExpr,
              (matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ)
                || (matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI) ->
                case op0 of
                  CLe | bw >= 0 && (2 * bw + 1) < matN -> Just (-bw, bw)
                  CLt | bw >= 1 && (2 * (bw - 1) + 1) < matN -> Just (-(bw - 1), bw - 1)
                  _ -> Nothing
          EBinOp _ BAnd c1 c2 -> do
            (lo1, hi1) <- matchHalfBand axEnv lv axI axJ c1
            (lo2, hi2) <- matchHalfBand axEnv lv axI axJ c2
            lo <- lo1 <|> lo2
            hi <- hi1 <|> hi2
            if hi >= lo && (hi - lo + 1) < matN
              then Just (lo, hi)
              else Nothing
          _ -> Nothing
      | otherwise = Nothing

    matchHalfBand :: forall m. IM.IntMap Int -> Int -> Int -> Int -> RawExpr m Bool -> Maybe (Maybe Int, Maybe Int)
    matchHalfBand axEnv lv axI axJ = \case
      ECmp _ op0 (EBinOp _ BSub lhs rhs) kExpr
        | Just k <- matchInt64Lit kExpr ->
            if matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI
              then case op0 of
                CGe -> Just (Just k, Nothing)
                CGt -> Just (Just (k + 1), Nothing)
                CLe -> Just (Nothing, Just k)
                CLt -> Just (Nothing, Just (k - 1))
                _ -> Nothing
              else
                if matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ
                  then case op0 of
                    CLe -> Just (Just (-k), Nothing)
                    CLt -> Just (Just (-(k - 1)), Nothing)
                    CGe -> Just (Nothing, Just (-k))
                    CGt -> Just (Nothing, Just (-(k + 1)))
                    _ -> Nothing
                  else Nothing
      _ -> Nothing

    invertOp CLe = CGt
    invertOp CLt = CGe
    invertOp CGe = CLt
    invertOp CGt = CLe
    invertOp CEq = CNe
    invertOp CNe = CEq

    extractAxisSpan :: forall m sh. Int -> RawIx m sh -> Maybe [Int]
    extractAxisSpan lv = \case
      RIxVar v s | nameId v == lv -> Just [0 .. length (sixFlatDims s) - 1]
      RIxFst p -> do
        spanP <- extractAxisSpan lv p
        case rawIxShape p of
          SIxProd sa _ -> Just (take (length (sixFlatDims sa)) spanP)
      RIxSnd p -> do
        spanP <- extractAxisSpan lv p
        case rawIxShape p of
          SIxProd sa _ -> Just (drop (length (sixFlatDims sa)) spanP)
      RIxTag _ p -> extractAxisSpan lv p
      RIxUntag p -> extractAxisSpan lv p
      _ -> Nothing

    extractAxisCoord :: forall m sh. Int -> RawIx m sh -> Maybe Int
    extractAxisCoord lv ix = case extractAxisSpan lv ix of
      Just [ax] -> Just ax
      _ -> Nothing

computeReachability :: FusionGraph -> IM.IntMap IS.IntSet
computeReachability fg =
  let nodes = IM.elems (fgNodes fg)
      outAdj =
        foldl'
          (\m e -> IM.insertWith (++) (fgeSrc e) [fgeDst e] m)
          IM.empty
          (fgEdges fg)
      -- Reverse topological order
      step acc nid =
        let kids = IM.findWithDefault [] nid outAdj
            rs = IS.unions (IS.fromList kids : [IM.findWithDefault IS.empty k acc | k <- kids])
         in IM.insert nid rs acc
   in foldl' step IM.empty (reverse (map fgnId nodes))

--------------------------------------------------------------------------------
-- 5. Solution Decoding & Full-DSL Cluster Reconstruction
--------------------------------------------------------------------------------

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

-- | Solve Phase-1 MILP via HiGHS and reconstruct executable 'FusedCluster's.
-- Uses structured cospan & coalgebraic decomposition ("Algebra.GraphDecomp")
-- to factor large and wide graphs via:
--   1. 'CSParallel': input-port-removed WCC tensor product (recoupling only on
--      effectful ordering or shared high-bandwidth horizontal fusion).
--   2. 'CSRepeat': Weisfeiler–Lehman periodic-chain quotienting with exact
--      functorial transport across isomorphic interior iterations.
--   3. 'CSSeries': balanced directed frontier-separator composition via
--      tropical @(min, +)@ pushout over boundary layouts.
solvePhase1Fusion ::
  ILPPhase1Config ->
  FusionGraph ->
  Either String Phase1Solution
solvePhase1Fusion cfg fg =
  let tree = decomposeDag defaultDecompConfig (fgToDagView cfg fg)
   in solveCospanTree cfg fg 0 IS.empty IS.empty IM.empty tree

-- | Merge a list of independent / sequential sub-'Phase1Solution's cleanly.
mergePhase1Solutions :: FusionGraph -> [Phase1Solution] -> Either String Phase1Solution
mergePhase1Solutions fg sols = do
  mergedAliases <-
    foldl'
      (\accE s -> accE >>= \a -> either (const (Right a)) Right (unionDigestAliases (p1Aliases s) a))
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

-- | Candidate physical layouts for a potential separator node @nid@ in @fg@.
separatorLayoutsFor :: ILPPhase1Config -> FusionGraph -> Int -> [TensorLayout]
separatorLayoutsFor cfg fg nid =
  case IM.lookup nid (fgNodes fg) of
    Nothing -> []
    Just n ->
      let dims = fgnDims n
          d = length dims
          isRowMajLocked = Set.member (fgnDigest n) (fgRowMajorLocked fg)
          isTrueRoot = nid `elem` fgRootList fg
          totalBytes = fgnNumElems n * fgnElemBytes n
       in case fgnLayoutHint n of
            Just pinned | not isTrueRoot && not isRowMajLocked -> [pinned]
            _ ->
              if fgnKind n == NKInput || isTrueRoot || isRowMajLocked || not (p1EnableLayoutOpt cfg) || d <= 1
                then [rowMajorLayout d]
                else
                  let outEs = [e | e <- fgEdges fg, fgeSrc e == nid]
                      hasMulti = any (\e -> fgeStridePenalty e >= 0.35) outEs
                      feedsContract = any (\e -> fgnKind (fgNodes fg IM.! fgeDst e) == NKContract) outEs
                      structCands =
                        if (d /= 2 && d /= 3) || totalBytes < 512
                          then []
                          else detectStructuralLayouts n
                      worthLayoutOpt =
                        totalBytes >= 4096
                          || ((feedsContract || hasMulti) && totalBytes >= 1024)
                          || not (null structCands)
                   in if not worthLayoutOpt
                        then [rowMajorLayout d]
                        else
                          let baseCands =
                                candidateLayoutsForShapeWithPrefs
                                  (p1HardwareProfile cfg)
                                  dims
                                  (fgnElemBytes n)
                                  hasMulti
                                  feedsContract
                                  []
                                  Nothing
                           in baseCands <> filter (`notElem` baseCands) structCands

-- | Enumerate all Cartesian boundary layout assignments for a small separator @S@.
enumerateBoundaryLayouts :: ILPPhase1Config -> FusionGraph -> [Int] -> [IM.IntMap TensorLayout]
enumerateBoundaryLayouts _ _ [] = [IM.empty]
enumerateBoundaryLayouts cfg fg (s : rest) =
  let lays = case separatorLayoutsFor cfg fg s of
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
      outAdjAll = foldl' (\m e -> IM.insertWith (++) (fgeSrc e) [e] m) IM.empty edges
      inEdgeAdj = foldl' (\m e -> IM.insertWith (++) (fgeDst e) [e] m) IM.empty edges
      edgeMap = Map.fromList [((fgeSrc e, fgeDst e), e) | e <- edges]
      inInputsOf =
        foldl'
          ( \m e ->
              let srcN = nodeMap IM.! fgeSrc e
               in if fgnKind srcN == NKInput
                    then IM.insertWith IS.union (fgeDst e) (IS.singleton (fgeSrc e)) m
                    else m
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
                  && anchorsCanCoexist (nodeAnchorClass (p1TargetCUDA cfg) na) (nodeAnchorClass (p1TargetCUDA cfg) nb)
                  && let shIns =
                           IS.intersection
                             (IM.findWithDefault IS.empty a inInputsOf)
                             (IM.findWithDefault IS.empty b inInputsOf)
                      in any isHighBwInput (IS.toList shIns)
              _ -> False
      edgeAssocUnpackOkLocal e =
        let srcN = nodeMap IM.! fgeSrc e
            dstN = nodeMap IM.! fgeDst e
         in fgnKind srcN == NKAssocScan
              && fgnKind dstN == NKFor
              && not (IS.member (fgeSrc e) (fgRootIds fg))
              && length (IM.findWithDefault [] (fgeSrc e) outAdjAll) == 1
              && case (fgnShape srcN, fgnShape dstN) of
                (SomeSIx scanSh, SomeSIx (SIxProd oSh iSh)) ->
                  isJust (eqSIx oSh scanSh)
                    && case sixStaticSize iSh of
                      Just k -> k >= 2 && k <= 8
                      Nothing -> False
                _ -> False
      isStrictMand e =
        not (fgeCanCluster e)
          && not (fgeCanInline e)
          && not (isRowLocalEdge cfg fg e)
          && not (edgeAssocUnpackOkLocal e)
          && fgnKind (nodeMap IM.! fgeSrc e) /= NKInput
      estPiMap =
        let step acc nid =
              let ps = [fgeSrc e | e <- IM.findWithDefault [] nid inEdgeAdj, isStrictMand e]
                  lo = case ps of [] -> 0 :: Int; _ -> 1 + maximum [IM.findWithDefault 0 p acc | p <- ps]
               in IM.insert nid lo acc
         in foldl' step IM.empty (map fgnId nodes)
      -- Reachability along paths containing >= 1 strict mandatory barrier edge:
      -- if v is strictly-barrier-reachable from u, then pi_v >= pi_u + 1 holds
      -- unconditionally so u and v can NEVER cluster-fuse!
      reachAll = computeReachability fg
      strictMandReach =
        let step acc nid =
              let outs = IM.findWithDefault [] nid outAdjAll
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
            let dstN = nodeMap IM.! v
             in not (fgeCanInline e)
                  && not (isRowLocalEdge cfg fg e)
                  && not (edgeAssocUnpackOkLocal e)
                  && isNothing (matchPurePermNDNode dstN)
                  && fgnKind dstN /= NKRunST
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
            let dstN = nodeMap IM.! v
             in not (isRowLocalEdge cfg fg e)
                  && not (edgeAssocUnpackOkLocal e)
                  && isNothing (matchPurePermNDNode dstN)
                  && fgnKind dstN /= NKRunST
      nodeSepSafe u =
        case IM.lookup u nodeMap of
          Just n -> fgnKind n /= NKInput && isNothing (matchPurePermNDNode n)
          Nothing -> False
      -- Deterministic structural node/edge signatures for Weisfeiler–Lehman coloring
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
      layCardMap = IM.fromList [(fgnId n, max 1 (length (separatorLayoutsFor cfg fg (fgnId n)))) | n <- nodes]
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
-- read-only 'NKInput' boundary ports, adding @extraRoots@ to 'fgRootIds'
-- (preserving global 'fgRootList' for exact root-DPS output indices!), and
-- applying pinned separator layouts @pinnedLays@.
restrictFusionGraph ::
  FusionGraph ->
  [Int] ->
  IS.IntSet -> -- promotedInputs (boundary ports on RHS)
  IS.IntSet -> -- extraRoots (boundary outputs on LHS)
  IM.IntMap TensorLayout -> -- pinned separator layouts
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
      subRoots =
        IS.difference
          (IS.union (IS.intersection (fgRootIds fg) keepSet) (IS.intersection extraRoots keepSet))
          promotedInputs
      primRoot = case IS.toList subRoots of
        (r : _) -> r
        [] -> case reverse keepNodes of (x : _) -> x; [] -> 0
   in fg
        { fgNodes = subNodes,
          fgEdges = subEdges,
          fgRootId = primRoot,
          fgRootIds = subRoots,
          -- Keep global fgRootList intact so zip [0..] fgRootList preserves exact
          -- global output indices for Root-Slice DPS and ignores non-present roots!
          fgRootList = fgRootList fg
        }

-- | Functorially transport decoded Phase-1 decisions from canonical periodic
-- block @B_0@ to isomorphic block @B_j@ along the verified bijection @phi@.
transportPhase1Decoded ::
  FusionGraph -> -- canonical block B_0
  FusionGraph -> -- target block B_j
  IM.IntMap Int -> -- phi : (inB_0 ++ B_0) -> (inB_j ++ B_j)
  Phase1Decoded ->
  Phase1Decoded
transportPhase1Decoded canonFg targetFg phi dec0 =
  let invPhi = IM.fromList [(t, c) | (c, t) <- IM.toList phi]
      fwd u = IM.findWithDefault u u phi
      inv u = IM.findWithDefault u u invPhi
      canonNodes = fgNodes canonFg
      targetNodes = fgNodes targetFg
      -- Map canonical digest -> canonical node ID for layout transport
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

-- | Interpret a 'CospanTree' in the tropical @(min, +)@ Phase-1 optimization algebra.
solveCospanTree ::
  ILPPhase1Config ->
  FusionGraph ->
  Int ->
  IS.IntSet -> -- promotedInputs
  IS.IntSet -> -- extraRoots
  IM.IntMap TensorLayout -> -- pinnedLayouts
  CospanTree Int [Int] ->
  Either String Phase1Solution
solveCospanTree cfg fg cidBase promIn extraR pinnedL (FixCospan node) =
  case node of
    CSLeaf ns ->
      let subFg = restrictFusionGraph fg ns promIn extraR pinnedL
       in solvePhase1Single cfg cidBase subFg
    CSParallel _ branches -> do
      sols <- goPar cidBase branches
      mergePhase1Solutions fg sols
      where
        goPar _ [] = pure []
        goPar cb (b : bs) = do
          s <- solveCospanTree cfg fg cb promIn extraR pinnedL b
          more <- goPar (nextClusterIdBase cb s) bs
          pure (s : more)
    CSSeries sepNodes leftTree rightTree -> do
      let sepSet = IS.fromList sepNodes
          assignments = enumerateBoundaryLayouts cfg fg sepNodes
          evalOne sigma = do
            let pin' = IM.union sigma pinnedL
            solL <- solveCospanTree cfg fg cidBase promIn (IS.union sepSet extraR) pin' leftTree
            let cbR = nextClusterIdBase cidBase solL
            solR <- solveCospanTree cfg fg cbR (IS.union sepSet promIn) extraR pin' rightTree
            mergePhase1Solutions fg [solL, solR]
      candSols <- mapM evalOne assignments
      case sortOn p1Objective candSols of
        (best : _) -> pure best
        [] -> Left "solveCospanTree: empty CSSeries boundary layout assignment"
    CSRepeat rSpec prefTree _midTree suffTree -> do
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
            -- Align pinned boundary layouts across entryB -> exitB -> lastB (periodic fixed point!)
            let layVec = [IM.lookup s sigma | s <- entryB]
                pinFrom bs = IM.fromList [(b, l) | (b, Just l) <- zip bs layVec]
                pinPref = IM.union (pinFrom entryB) pinnedL
                pinMid0 = IM.unions [pinFrom entryB, pinFrom exitB, pinnedL]
                pinSuff = IM.union (pinFrom lastB) pinnedL
            solPref <-
              solveCospanTree
                cfg
                fg
                cidBase
                promIn
                (IS.unions [IS.fromList entryB, invSet, extraR])
                pinPref
                prefTree
            let cb0 = nextClusterIdBase cidBase solPref
                canonSet = IS.fromList (rsCanonNodes rSpec)
                canonKeep = IS.unions [canonSet, IS.fromList entryB, invSet, portsFor canonSet]
                canonNodesList = [v | v <- allFgIds, IS.member v canonKeep]
                canonFg =
                  restrictFusionGraph
                    fg
                    canonNodesList
                    (IS.unions [IS.fromList entryB, invSet, promIn])
                    (IS.fromList exitB)
                    pinMid0
            (solMid0, decMid0) <- solvePhase1SingleDecoded cfg cb0 canonFg
            -- Functorially transport decMid0 across remaining interior blocks B_1 .. B_{m-1}
            let blockMapsTail = drop 1 (rsBlockMaps rSpec)
                blockNodesTail = drop 1 (rsBlockNodes rSpec)
                transportBlocks _ _ [] = pure []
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
            let cbSuff = foldl' nextClusterIdBase cb0 (solMid0 : solRest)
            solSuff <-
              solveCospanTree
                cfg
                fg
                cbSuff
                (IS.unions [IS.fromList lastB, invSet, promIn])
                extraR
                pinSuff
                suffTree
            mergePhase1Solutions fg (solPref : solMid0 : solRest <> [solSuff])
      candSols <- mapM evalOne assignments
      case sortOn p1Objective candSols of
        (best : _) -> pure best
        [] -> Left "solveCospanTree: empty CSRepeat boundary layout assignment"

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

-- | Recognize a pure N-D axis-permutation node ('NFor' indexing with an exact
-- axis permutation, or 'NReindex' 'IsoSwap').
matchPurePermNDNode :: FGNode -> Maybe [Int]
matchPurePermNDNode nd = case fgnRaw nd of
  SomeRawNode (NFor _ _ b (EIndex _ _ ix)) ->
    let d = length (fgnDims nd)
     in case extractAxisSpanPerm (binderId b) ix of
          Just p | length p == d && sort p == [0 .. d - 1] && p /= [0 .. d - 1] -> Just p
          _ -> Nothing
  SomeRawNode (NReindex _ (MorphIso (IsoSwap sa _)) _) ->
    let d = length (fgnDims nd)
        k = length (sixFlatDims sa)
     in if d >= 2 && k > 0 && k < d
          then Just ([k .. d - 1] <> [0 .. k - 1])
          else Nothing
  _ -> Nothing
  where
    extractAxisSpanPerm :: forall m sh. Int -> RawIx m sh -> Maybe [Int]
    extractAxisSpanPerm lv = \case
      RIxVar v s | nameId v == lv -> Just [0 .. length (sixFlatDims s) - 1]
      RIxFst p -> do
        sp <- extractAxisSpanPerm lv p
        case rawIxShape p of SIxProd sa _ -> Just (take (length (sixFlatDims sa)) sp)
      RIxSnd p -> do
        sp <- extractAxisSpanPerm lv p
        case rawIxShape p of SIxProd sa _ -> Just (drop (length (sixFlatDims sa)) sp)
      RIxPair a b -> (<>) <$> extractAxisSpanPerm lv a <*> extractAxisSpanPerm lv b
      RIxTag _ p -> extractAxisSpanPerm lv p
      RIxUntag p -> extractAxisSpanPerm lv p
      RIxApplyIso (IsoRefl _) p -> extractAxisSpanPerm lv p
      RIxApplyIso (IsoSwap sa _) p -> do
        sp <- extractAxisSpanPerm lv p
        let k = length (sixFlatDims sa)
            (aSp, bSp) = splitAt k sp
        Just (bSp <> aSp)
      _ -> Nothing

-- | Predicate testing whether a non-pointwise same-domain @NKFor -> NKFor@
-- edge over @SIxProd outer inner@ is strictly row-local within the 32 KiB
-- L1\/@__shared__@ row budget (e.g., 1D radix-2 row FFT butterfly chains).
isRowLocalEdge :: ILPPhase1Config -> FusionGraph -> FGEdge -> Bool
isRowLocalEdge cfg fg e =
  let cm = p1CostModel cfg
      srcN = fgNodes fg IM.! fgeSrc e
      dstN = fgNodes fg IM.! fgeDst e
      minOuterPar = case p1HardwareProfile cfg of
        HWProfileGPU gp -> max 4 (gpuNumSMs gp `div` 2)
        HWProfileCPU cp -> max 2 (cpuNumCores cp)
      -- On CUDA, ClusterRowLocal assigns 1 row per 256-thread CTA (`if (tx < innerDim)`):
      -- tiny rows (e.g. D=16 in HMC/MCMC) idle 93.75% of GPU threads per block!
      minInnerDim :: Int
      minInnerDim = if p1TargetCUDA cfg then 64 else 2
      nodeRowLocalOk nd = case fgnRaw nd of
        SomeRawNode (NFor _ (SIxProd oSh iSh) _ body) ->
          let oDim = evalSIxSafe (icDefaultDynExtent cm) (fgDimEnv fg) oSh
              iDim = evalSIxSafe (icDefaultDynExtent cm) (fgDimEnv fg) iSh
              rowB = iDim * fgnElemBytes nd
           in oDim >= minOuterPar
                && iDim >= minInnerDim
                && rowB > 0
                && rowB <= defaultRowLocalBudget
                && not (exprContainsST body)
                && not (exprContainsReduce body)
        _ -> False
      allReadsRowLocal :: forall m outer inner t. (Digest -> Digest) -> Digest -> Int -> SIx (IxProd outer inner) -> SIx inner -> RawExpr m t -> Bool
      allReadsRowLocal resA targetD ixV prodSh iSh = goE
        where
          targetC = resA targetD
          isOuterFst :: forall m2 k2. RawIx m2 k2 -> Bool
          isOuterFst = \case
            RIxFst (RIxVar v s) -> nameId v == ixV && isJust (eqSIx s prodSh)
            RIxTag _ a -> isOuterFst a
            RIxUntag a -> isOuterFst a
            RIxApplyIso (IsoRefl _) a -> isOuterFst a
            _ -> False
          isRowIx :: forall m2 k2. RawIx m2 k2 -> Bool
          isRowIx = \case
            RIxVar v s -> nameId v == ixV && isJust (eqSIx s prodSh)
            RIxPair a b -> isOuterFst a && isJust (eqSIx (rawIxShape b) iSh)
            RIxTag _ a -> isRowIx a
            RIxUntag a -> isRowIx a
            RIxApplyIso (IsoRefl _) a -> isRowIx a
            _ -> False
          goIx :: forall m2 k2. RawIx m2 k2 -> Bool
          goIx = \case
            RIxPair a b -> goIx a && goIx b
            RIxFst a -> goIx a
            RIxSnd a -> goIx a
            RIxInL _ a -> goIx a
            RIxInR _ b -> goIx b
            RIxTag _ a -> goIx a
            RIxUntag a -> goIx a
            RIxApplyIso _ a -> goIx a
            RIxApplyPrism _ a -> goIx a
            RIxFromOrd _ e' -> goE e'
            _ -> True
          goH :: forall m2 ts. HExprArgs m2 ts -> Bool
          goH HANil = True
          goH (HACons e' r) = goE e' && goH r
          goE :: forall m2 c. RawExpr m2 c -> Bool
          goE = \case
            EOrd _ ix -> goIx ix
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> goE x && goE y
            ECmp _ _ x y -> goE x && goE y
            ESelect _ c t f -> goE c && goE t && goE f
            EIf _ c t f -> goE c && goE t && goE f
            ELet _ _ r bd -> goE r && goE bd
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r im -> goE r && goE im
            EIndex _ sNode ix ->
              goIx ix && (resA (rawNodeDigest sNode) /= targetC || isRowIx ix)
            EReduce _ _ _ b bd -> binderId b == ixV || goE bd
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> goE x
            EGuardedAffine {} -> False
            ERunSTScalar {} -> False
            _ -> True
   in fgnKind srcN == NKFor
        && fgnKind dstN == NKFor
        && fgnDomain srcN == fgnDomain dstN
        && not (fgeCanCluster e)
        && nodeRowLocalOk srcN
        && nodeRowLocalOk dstN
        && case fgnRaw dstN of
          SomeRawNode (NFor _ prodSh@(SIxProd _ iSh) b body) ->
            allReadsRowLocal (resolveDigestKey (fgAliases fg)) (fgnDigest srcN) (binderId b) prodSh iSh body
          _ -> False

-- | Linear single-consumer row-local chains (guaranteed convex & acyclic and
-- within the 32 KiB ping-pong row budget), shared by 'solvePhase1Greedy' and
-- 'buildPhase1MILP' warm-start hints.
computeGreedyRowLocalEdges ::
  ILPPhase1Config ->
  FusionGraph ->
  IS.IntSet ->
  Set.Set (Int, Int) ->
  Set.Set (Int, Int)
computeGreedyRowLocalEdges cfg fg inlinedSet vertFusedEdges =
  let edges = fgEdges fg
      rootIds = fgRootIds fg
      outAdjAll = foldl' (\m e -> IM.insertWith (++) (fgeSrc e) [e] m) IM.empty edges
      vertNodes = IS.fromList (concat [[u, v] | (u, v) <- Set.toList vertFusedEdges])
      step (acc, usedDst) e =
        let u = fgeSrc e
            v = fgeDst e
         in if isRowLocalEdge cfg fg e
              && not (IS.member u rootIds)
              && not (IS.member u inlinedSet)
              && not (IS.member v inlinedSet)
              && not (IS.member u vertNodes)
              && not (IS.member v vertNodes)
              && not (IS.member v usedDst)
              && length (IM.findWithDefault [] u outAdjAll) == 1
              then (Set.insert (u, v) acc, IS.insert v usedDst)
              else (acc, usedDst)
   in fst (foldl' step (Set.empty, IS.empty) edges)

-- | Equal-rank shared-input horizontal fusion for same-domain non-anchor
-- @NKFor@ components. Because any two components with identical topological
-- rank in the quotient DAG have no directed path between them and share no
-- intermediate vertex of strictly-between rank, merging them is O(1)-guaranteed
-- convex and acyclic and preserves existing topological @pi@ ranks.
computeGreedyHorizPairs ::
  ILPPhase1Config ->
  FusionGraph ->
  IS.IntSet ->
  Set.Set (Int, Int) ->
  ((Int, Int) -> Bool) ->
  Set.Set (Int, Int)
computeGreedyHorizPairs cfg fg inlinedSet vertFusedEdges allowedPair =
  let nodes = IM.elems (fgNodes fg)
      nodeMap = fgNodes fg
      edges = fgEdges fg
      maxSz = max 1 (p1MaxClusterSize cfg)
      maxHorizOuts = 4 :: Int
      outAdjAll = foldl' (\m e -> IM.insertWith (++) (fgeSrc e) [e] m) IM.empty edges
      repOf u =
        case [v | e <- IM.findWithDefault [] u outAdjAll, let v = fgeDst e, Set.member (u, v) vertFusedEdges] of
          (v : _) -> repOf v
          [] -> u
      repRanks =
        let step acc n =
              let nid = fgnId n
                  r = repOf nid
                  preds =
                    [ repOf (fgeSrc e)
                      | e <- edges,
                        fgeDst e == nid,
                        let sr = repOf (fgeSrc e),
                        sr /= r,
                        fgnKind (nodeMap IM.! fgeSrc e) /= NKInput
                    ]
                  rank0 = IM.findWithDefault (0 :: Int) r acc
                  rank1 = foldl' (\best p -> max best (1 + IM.findWithDefault 0 p acc)) rank0 preds
               in IM.insert r rank1 acc
         in foldl' step IM.empty nodes
      compMembers =
        foldl'
          ( \m n ->
              let nid = fgnId n
               in if fgnKind n == NKInput || IS.member nid inlinedSet
                    then m
                    else IM.insertWith (++) (repOf nid) [nid] m
          )
          IM.empty
          nodes
      compInputs =
        foldl'
          ( \m e ->
              let u = fgeSrc e
                  v = fgeDst e
                  ru = repOf u
                  rv = repOf v
                  nu = nodeMap IM.! u
               in if ru /= rv && fgnNumElems nu >= 2 && not (IS.member v inlinedSet)
                    then IM.insertWith IS.union rv (IS.singleton u) m
                    else m
          )
          IM.empty
          edges
      isHorizEligible r mems =
        not (null mems)
          && all
            ( \nid ->
                let n = nodeMap IM.! nid
                 in fgnKind n == NKFor
                      && nodeAnchorClass (p1TargetCUDA cfg) n == AnchorNone
                      && not (fgnHasReduce n)
                      && not (fgnHasST n)
                      && isNothing (matchPurePermNDNode n)
            )
            mems
          && IM.member r repRanks
      buckets =
        foldl'
          ( \m (r, mems) ->
              if isHorizEligible r mems
                then
                  let rn = nodeMap IM.! r
                      dom = fgnDomain rn
                      eTag = fgnElemTag rn
                      rk = IM.findWithDefault 0 r repRanks
                      isVar = any (fgnIsLoopVariant . (nodeMap IM.!)) mems
                   in Map.insertWith (++) (dom, eTag, rk, isVar) [(r, sort mems, IM.findWithDefault IS.empty r compInputs)] m
                else m
          )
          Map.empty
          (IM.toList compMembers)
      mergeBucket comps =
        let sorted = sortOn (\(r, _, _) -> r) comps
            addComp groups (_, mems, ins) =
              let szM = length mems
                  fits (gMems, gIns, gOuts) =
                    length gMems + szM <= maxSz
                      && gOuts + 1 <= maxHorizOuts
                      && not (IS.null (IS.intersection gIns ins))
                      && all (\a -> all (\b -> allowedPair (if a < b then (a, b) else (b, a))) mems) gMems
                  go [] = ([(mems, ins, 1)], False)
                  go (g@(gMems, gIns, gOuts) : rest)
                    | fits g = ((sort (gMems <> mems), IS.union gIns ins, gOuts + 1) : rest, True)
                    | otherwise =
                        let (rest', placed) = go rest
                         in (g : rest', placed)
               in fst (go groups)
            finalGroups = foldl' addComp [] sorted
         in Set.fromList
              [ (a, b)
                | (gMems, _, _) <- finalGroups,
                  a <- gMems,
                  b <- gMems,
                  a < b
              ]
   in Set.unions (map mergeBucket (Map.elems buckets))

-- | Fast, deterministic, zero-solver greedy Phase-1 fusion decoder
-- (replaces classic local beta-fusion & serves as both 'ILPTierGreedy'
-- and the guaranteed-feasible fallback).
solvePhase1Greedy ::
  ILPPhase1Config ->
  FusionGraph ->
  Either String Phase1Solution
solvePhase1Greedy cfg fg =
  let nodes = IM.elems (fgNodes fg)
      nodeMap = fgNodes fg
      edges = fgEdges fg
      rootIds = fgRootIds fg
      outAdjAll =
        foldl'
          (\m e -> IM.insertWith (++) (fgeSrc e) [e] m)
          IM.empty
          edges
      isForcedManifest n =
        fgnKind n == NKInput
          || IS.member (fgnId n) rootIds
          || fgnKind n == NKKernelPrim
          || fgnKind n == NKIterate
          || fgnKind n == NKRunSTMulti
          || fgnKind n == NKRunAccum
          || fgnKind n == NKScatter
      isSingletonKind k = k `elem` [NKRunAccum, NKRunSTMulti, NKKernelPrim, NKIterate]
      -- Inline zero-copy views and cheap single-consumer non-clusterable expressions
      -- (matching classic local beta-fusion for reindexes/broadcasts/single-use tables).
      greedyInlinedViews =
        IS.fromList
          [ fgnId n
            | n <- nodes,
              not (isForcedManifest n),
              fgnInlinable n,
              let outs = IM.findWithDefault [] (fgnId n) outAdjAll,
              not (null outs),
              all fgeCanInline outs,
              fgnIsContigView n
                || ( case outs of
                       [e] ->
                         not (fgeCanCluster e)
                           && fgeMult e <= 1.05
                           && fgnAstSize n <= 48
                           && not (fgnHasExpensiveOp n)
                       _ -> False
                   )
          ]
      -- Vertical single-consumer fusion into same-domain downstream nodes,
      -- bounded by p1MaxClusterSize to prevent runaway clusters.
      maxSz = max 1 (p1MaxClusterSize cfg)
      (greedyFusedEdges, _) =
        foldl'
          ( \(fSet, szMap) n ->
              let u = fgnId n
               in if isForcedManifest n
                    || IS.member u greedyInlinedViews
                    || nodeAnchorClass (p1TargetCUDA cfg) n /= AnchorNone
                    then (fSet, szMap)
                    else case IM.findWithDefault [] u outAdjAll of
                      [e]
                        | fgeCanCluster e ->
                            let v = fgeDst e
                                dstN = nodeMap IM.! v
                                szU = IM.findWithDefault 1 u szMap
                                szV = IM.findWithDefault 1 v szMap
                             in if not (IS.member v greedyInlinedViews)
                                  && not (isSingletonKind (fgnKind dstN))
                                  && szU + szV <= maxSz
                                  then (Set.insert (u, v) fSet, IM.insert v (szU + szV) szMap)
                                  else (fSet, szMap)
                      _ -> (fSet, szMap)
          )
          (Set.empty, IM.empty)
          nodes
      greedyFusedSrcs = IS.fromList [u | (u, _) <- Set.toList greedyFusedEdges]
      greedyRowLocalEdges =
        computeGreedyRowLocalEdges cfg fg greedyInlinedViews greedyFusedEdges
      rlBlockedNodes =
        IS.fromList (concat [[u, v] | (u, v) <- Set.toList greedyRowLocalEdges])
      greedyHorizEdges =
        computeGreedyHorizPairs
          cfg
          fg
          greedyInlinedViews
          greedyFusedEdges
          (\(u, v) -> not (IS.member u rlBlockedNodes) && not (IS.member v rlBlockedNodes))
      isExec nid =
        case IM.lookup nid nodeMap of
          Just n -> fgnKind n /= NKInput && not (IS.member nid greedyInlinedViews)
          Nothing -> False
      isMan nid =
        case IM.lookup nid nodeMap of
          Just n ->
            isForcedManifest n
              || (not (IS.member nid greedyFusedSrcs) && not (IS.member nid greedyInlinedViews))
          Nothing -> False
      -- Compute topological pi respecting fused components:
      -- find the sink representative of each vertical chain, then longest path on the DAG.
      repOf u =
        case [v | e <- IM.findWithDefault [] u outAdjAll, let v = fgeDst e, Set.member (u, v) greedyFusedEdges || Set.member (u, v) greedyRowLocalEdges] of
          (v : _) -> repOf v
          [] -> u
      piMap =
        let -- Contract edges onto chain representatives; topological longest path
            step acc n =
              let nid = fgnId n
                  r = repOf nid
                  preds =
                    [ repOf (fgeSrc e)
                      | e <- edges,
                        fgeDst e == nid,
                        let sr = repOf (fgeSrc e),
                        sr /= r,
                        fgnKind (nodeMap IM.! fgeSrc e) /= NKInput
                    ]
                  rank0 = IM.findWithDefault (0 :: Int) r acc
                  rank1 = foldl' (\best p -> max best (1 + IM.findWithDefault 0 p acc)) rank0 preds
               in IM.insert r rank1 acc
            repRanks = foldl' step IM.empty nodes
         in IM.fromList [(fgnId n, fromIntegral (IM.findWithDefault 0 (repOf (fgnId n)) repRanks) :: Double) | n <- nodes]
      numInl = length [() | e <- edges, IS.member (fgeSrc e) greedyInlinedViews]
      numFused = Set.size greedyFusedEdges + Set.size greedyHorizEdges + Set.size greedyRowLocalEdges
      decoded =
        Phase1Decoded
          { pdExec = isExec,
            pdManifest = isMan,
            pdInlined = \u _ -> IS.member u greedyInlinedViews,
            pdClusterFused = \u v ->
              Set.member (u, v) greedyFusedEdges
                || Set.member (v, u) greedyFusedEdges
                || Set.member (u, v) greedyHorizEdges
                || Set.member (v, u) greedyHorizEdges,
            pdRowLocalFused = \u v ->
              Set.member (u, v) greedyRowLocalEdges
                || Set.member (v, u) greedyRowLocalEdges,
            pdAssocUnpackEdges = [],
            pdZeroCopyTransposes = [],
            pdRootDPS = [],
            pdSTHandoffs = [],
            pdPi = \nid -> IM.findWithDefault 0.0 nid piMap,
            pdEvalMult = \nid -> if isExec nid then 1.0 else 0.0,
            pdChosenTree = \n -> case fgnContractTreeCands n of (c0 : _) -> Just c0; [] -> Nothing,
            pdChosenLayoutsList = [],
            pdNumInlined = numInl,
            pdNumFused = numFused,
            pdObjective = 0.0,
            pdSolveTimeMs = 0.0,
            pdMipGap = 0.0,
            pdNumCols = 0,
            pdNumRows = 0,
            pdIsOptimal = False
          }
   in decodePhase1Solution cfg 0 fg decoded

solvePhase1Single ::
  ILPPhase1Config ->
  Int ->
  FusionGraph ->
  Either String Phase1Solution
solvePhase1Single cfg cidBase fg = fst <$> solvePhase1SingleDecoded cfg cidBase fg

solvePhase1SingleDecoded ::
  ILPPhase1Config ->
  Int ->
  FusionGraph ->
  Either String (Phase1Solution, Phase1Decoded)
solvePhase1SingleDecoded cfg cidBase fg = do
  -- Branded MILP solve with exact lazy separation:
  --   1. Big-M-free multicut path cuts ∑_{e ∈ P} s_e >= 1 separating any
  --      conflicting anchor pair connected by fused edges (x == 0 or h == 0).
  --   2. Exact lazy triangle transitivity cuts for |grp| > 10.
  let sepPhase1Cuts :: forall s. Phase1Vars s -> MILPSolution s -> [Cut s]
      sepPhase1Cuts vars sol =
        let lookupSep a b =
              let p = if a < b then (a, b) else (b, a)
               in Map.lookup p (pvX vars) <|> Map.lookup p (pvH vars)
            fusedAdjGlobal =
              foldl'
                ( \m ((a, b), sv) ->
                    if not (varBool sol sv)
                      then IM.insertWith (++) a [(b, sv)] (IM.insertWith (++) b [(a, sv)] m)
                      else m
                )
                IM.empty
                (Map.toList (pvX vars) <> Map.toList (pvH vars))
            -- Extract ALL edge-disjoint shortest fused paths between conflicting
            -- anchors (u1, u2) in a single round to minimize lazy-cut iterations!
            bfsDisjointPaths src dst = goDisjoint Set.empty
              where
                bfsOne usedEdges = go IS.empty [(src, [])]
                  where
                    go _ [] = Nothing
                    go vis ((q, path) : qs)
                      | q == dst = Just path
                      | IS.member q vis = go vis qs
                      | otherwise =
                          let vis' = IS.insert q vis
                              nbrs =
                                [ (nxt, ((min q nxt, max q nxt), sv) : path)
                                  | (nxt, sv) <- IM.findWithDefault [] q fusedAdjGlobal,
                                    not (IS.member nxt vis'),
                                    not (Set.member (min q nxt, max q nxt) usedEdges)
                                ]
                           in go vis' (qs <> nbrs)
                goDisjoint usedEdges =
                  case bfsOne usedEdges of
                    Nothing -> []
                    Just edgePath ->
                      let used' = foldl' (\s (ek, _) -> Set.insert ek s) usedEdges edgePath
                       in map snd edgePath : goDisjoint used'
            anchorCuts =
              take 64
                [ cutGe [(sv, 1.0) | sv <- pathVars] 1.0
                  | (u1, u2) <- pvConflictAnchors vars,
                    pathVars <- bfsDisjointPaths u1 u2,
                    not (null pathVars)
                ]
            triCuts =
              if p1EnableTriangleCuts cfg && IM.size (fgNodes fg) <= 80
                then concatMap (sepGroup lookupSep sol) (pvLargeDomGroups vars)
                else []
         in anchorCuts <> triCuts
      sepGroup :: forall s. (Int -> Int -> Maybe (VarId s)) -> MILPSolution s -> [Int] -> [Cut s]
      sepGroup lookupSep sol grp =
        let fusedAdj =
              foldl'
                ( \m (u, v) ->
                    case lookupSep u v of
                      Just sv | not (varBool sol sv) -> IM.insertWith (++) u [v] (IM.insertWith (++) v [u] m)
                      _ -> m
                )
                IM.empty
                [(u, v) | u <- grp, v <- grp, u < v]
            cuts =
              [ cutLe [(sUW, 1.0), (sUV, -1.0), (sVW, -1.0)] 0.0
                | u <- grp,
                  v <- IM.findWithDefault [] u fusedAdj,
                  Just sUV <- [lookupSep u v],
                  w <- IM.findWithDefault [] v fusedAdj,
                  w > u,
                  w /= v,
                  Just sVW <- [lookupSep v w],
                  Just sUW <- [lookupSep u w],
                  varBool sol sUW
              ]
         in take 64 cuts
  -- Deterministic size-aware lazy-cut & solver-work scaling:
  -- Cospan + periodic decomposition already factors structured large graphs into
  -- small bags (<= 48 nodes); for genuinely monolithic large bags, give
  -- ILPTierAggressive a wider node/gap budget so it can close near 0.1%.
  let nFgNodes = IM.size (fgNodes fg)
      lazyRounds = if nFgNodes > 60 then 2 :: Int else 4 :: Int
      baseSc = p1SolverConfig cfg
      isAggressive = maybe False (>= 500) (scMaxMipNodes baseSc)
      effSc
        | nFgNodes > 150 && isAggressive =
            baseSc
              { scMaxMipNodes = fmap (min 128) (scMaxMipNodes baseSc),
                scMipRelGap = max 5.0e-3 (scMipRelGap baseSc)
              }
        | nFgNodes > 150 =
            baseSc
              { scMaxMipNodes = fmap (min 64) (scMaxMipNodes baseSc),
                scMipRelGap = max 1.0e-2 (scMipRelGap baseSc)
              }
        | nFgNodes > 80 && isAggressive =
            baseSc
              { scMaxMipNodes = fmap (min 256) (scMaxMipNodes baseSc),
                scMipRelGap = max 1.0e-3 (scMipRelGap baseSc)
              }
        | nFgNodes > 80 =
            baseSc
              { scMaxMipNodes = fmap (min 128) (scMaxMipNodes baseSc),
                scMipRelGap = max 5.0e-3 (scMipRelGap baseSc)
              }
        | otherwise = baseSc
  decoded <-
    solveMILPWithLazyCuts
      HighsMinimize
      effSc
      lazyRounds
      (buildPhase1MILP cfg fg)
      sepPhase1Cuts
      ( \vars sol ->
          let chosenContractCtc :: FGNode -> Maybe ContractTreeCandidate
              chosenContractCtc n =
                case IM.lookup (fgnId n) (pvTree vars) of
                  Just opts@((c0, _) : _) ->
                    case [ctc | (ctc, v) <- opts, varBool sol v] of
                      (c : _) -> Just c
                      [] -> Just c0
                  _ -> case fgnContractTreeCands n of
                    (c0 : _) -> Just c0
                    [] -> Nothing
              pickChosen [] = Nothing
              pickChosen [(l, _)] = Just l
              pickChosen opts@((l0, _) : _) =
                case [l | (l, v) <- opts, varBool sol v] of
                  (l : _) -> Just l
                  [] -> Just l0
              zcTransposes =
                [ (nid, srcId, perm, dstLay)
                  | (nid, entries) <- IM.toList (pvZeroCopyTr vars),
                    (srcId, perm, zV) <- entries,
                    varValue sol zV > 0.5,
                    let n = fgNodes fg IM.! nid
                        layOpts = IM.findWithDefault [] nid (pvLayout vars)
                        dstLay = maybe (rowMajorLayout (length (fgnDims n))) id (pickChosen layOpts)
                ]
              zcTrNodeIds = IS.fromList [nid | (nid, _, _, _) <- zcTransposes]
              chosenLayoutsList =
                [ (fgnDigest n, fgnDims n, lay)
                  | n <- IM.elems (fgNodes fg),
                    let nid = fgnId n,
                    not (IS.member nid zcTrNodeIds),
                    let layOpts = IM.findWithDefault [] nid (pvLayout vars),
                    Just lay <- [pickChosen layOpts],
                    not (layoutIsRowMajor (length (fgnDims n)) lay) || isJust (fgnLayoutHint n)
                ]
              rootDPSList =
                [ (rId, outIdx, slices)
                  | (rId, (outIdx, slices, dpsV)) <- IM.toList (pvRootDPS vars),
                    varBool sol dpsV
                ]
              stHandoffsList =
                [ (srcId, dstId)
                  | ((srcId, dstId), hV) <- Map.toList (pvSTHandoff vars),
                    varValue sol hV > 0.5
                ]
              auEdges =
                [ (u, v)
                  | ((u, v), auV) <- Map.toList (pvAU vars),
                    varBool sol auV
                ]
           in Phase1Decoded
                { pdExec = \nid -> varBool sol (pvExec vars IM.! nid),
                  pdManifest = \nid -> varBool sol (pvM vars IM.! nid),
                  pdInlined = \u v -> maybe False (varBool sol) (Map.lookup (u, v) (pvR vars)),
                  pdClusterFused = \u v ->
                    maybe False (not . varBool sol) (Map.lookup (u, v) (pvX vars))
                      || maybe False (not . varBool sol) (Map.lookup (v, u) (pvX vars))
                      || maybe False (not . varBool sol) (Map.lookup (u, v) (pvH vars))
                      || maybe False (not . varBool sol) (Map.lookup (v, u) (pvH vars)),
                  pdRowLocalFused = \u v ->
                    maybe False (varBool sol) (Map.lookup (u, v) (pvRL vars))
                      || maybe False (varBool sol) (Map.lookup (v, u) (pvRL vars)),
                  pdAssocUnpackEdges = auEdges,
                  pdZeroCopyTransposes = zcTransposes,
                  pdRootDPS = rootDPSList,
                  pdSTHandoffs = stHandoffsList,
                  pdPi = \nid -> varValue sol (pvPi vars IM.! nid),
                  pdEvalMult = \nid -> varValue sol (pvEval vars IM.! nid),
                  pdChosenTree = chosenContractCtc,
                  pdChosenLayoutsList = chosenLayoutsList,
                  pdNumInlined = length [() | v <- Map.elems (pvR vars), varBool sol v],
                  pdNumFused =
                    length [() | v <- Map.elems (pvX vars), not (varBool sol v)]
                      + length [() | v <- Map.elems (pvH vars), not (varBool sol v)]
                      + length [() | v <- Map.elems (pvRL vars), varBool sol v]
                      + length auEdges,
                  pdObjective = max 0.0 (msObjective sol + pvObjOffset vars),
                  pdSolveTimeMs = msSolveTimeMs sol,
                  pdMipGap = msMipGap sol,
                  pdNumCols = msNumCols sol,
                  pdNumRows = msNumRows sol,
                  pdIsOptimal = msStatus sol == HighsOptimal
                }
      )
  sol <- decodePhase1Solution cfg cidBase fg decoded
  pure (sol, decoded)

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
                  _ -> fromIntegral (fgnNumElems n) * fgnComputeCost n
          _ ->
            let mult = pdEvalMult dec (fgnId n)
             in max 0.0 mult * fromIntegral (fgnNumElems n) * fgnComputeCost n
      (clusters0, clusterWorkMap) = reconstructClusters cfg cidBase fg dec chosenContractCtc nodeFlops
      baseAliases = fgAliases fg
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
              let rDig = resolveDigestKey baseAliases (fgnDigest (nodeMap IM.! rId))
                  rEB = fgnElemBytes (nodeMap IM.! rId)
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
              let dstN = nodeMap IM.! dstId
                  dstRawD = fgnDigest dstN
                  dstD = resolveDigestKey al dstRawD
                  srcD = resolveDigestKey al (fgnDigest (nodeMap IM.! srcId))
               in if Set.member dstD directOutDigSet
                    then (al, cls, zLays)
                    else case [c | c <- cls, [(d, _, _)] <- [clusterManifestOutputs c], resolveDigestKey al d == dstD] of
                      [cl] ->
                        let al' = insertDigestAliasOrKeep dstD srcD al
                            cls' = filter (\c -> clusterId c /= clusterId cl) cls
                            dstDims = fgnDims dstN
                            -- Record dst's own physical layout under dstD (and any
                            -- pre-existing alias pointing to dstD) WITHOUT resolving
                            -- through dstD -> srcD, so digestLayoutInfo reads dst with
                            -- dstLay instead of inheriting srcD's transposed layout!
                            extraDigs =
                              [ k
                                | (k, _) <- baseAliasPairs,
                                  resolveDigestKey baseAliases k == dstD
                              ]
                            newEntries =
                              [(dKey, dstDims, dstLay) | dKey <- dstD : dstRawD : extraDigs]
                         in (al', cls', newEntries <> zLays)
                      _ -> (al, cls, zLays)
          )
          (baseAliases, clustersDPS, [])
          (pdZeroCopyTransposes dec)
      -- 3. Apply global Phase-1 AssocScan + Unpack decisions (EMAssocUnpack)
      clustersAU =
        foldl'
          ( \cls (uId, vId) ->
              let uDig = resolveDigestKey aliasesTr (fgnDigest (nodeMap IM.! uId))
                  vDig = resolveDigestKey aliasesTr (fgnDigest (nodeMap IM.! vId))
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
              let srcD = resolveDigestKey al (fgnDigest (nodeMap IM.! srcId))
                  dstD = resolveDigestKey al (fgnDigest (nodeMap IM.! dstId))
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
          [ let srcN = fgNodes fg IM.! fgeSrc e
                dstN = fgNodes fg IM.! fgeDst e
                inlined = pdInlined dec (fgeSrc e) (fgeDst e)
                fused = pdClusterFused dec (fgeSrc e) (fgeDst e) || pdRowLocalFused dec (fgeSrc e) (fgeDst e)
                dstExec = pdExec dec (fgeDst e)
             in if dstExec && not inlined && not fused
                  then
                    fromIntegral (fgnElemBytes srcN)
                      * min
                        (fromIntegral (fgnNumElems srcN) * 4.0)
                        (fromIntegral (fgnNumElems dstN) * fgeMult e)
                  else 0.0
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

reconstructClusters ::
  ILPPhase1Config ->
  Int ->
  FusionGraph ->
  Phase1Decoded ->
  (FGNode -> Maybe ContractTreeCandidate) ->
  (FGNode -> Double) ->
  ([FusedCluster], IM.IntMap Double)
reconstructClusters cfg cidBase fg dec chosenContractCtc nodeFlops =
  let nodeMap = fgNodes fg
      executedIds =
        [ fgnId n
          | n <- IM.elems nodeMap,
            fgnKind n /= NKInput,
            pdExec dec (fgnId n)
        ]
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

      -- Group executed nodes by domain and partition into connected components
      -- of fused edges (x == 0 or h == 0 or rl == 1), ordered canonically by pi.
      byDom =
        Map.fromListWith
          (++)
          [ (fgnDomain (nodeMap IM.! nid), [nid])
            | nid <- executedIds
          ]

      rawGroups :: [(Double, Bool, [Int])]
      rawGroups =
        sortOn (\(p, _, c) -> (p, c)) $
          concat
            [ [ let hasRL = any (\u -> any (\v -> u < v && isRowLocalFused u v) comp) comp
                 in (minimum (map piOf comp), hasRL, sort comp)
                | comp <- splitComponents (sort grp)
              ]
              | grp <- Map.elems byDom
            ]

      splitComponents :: [Int] -> [[Int]]
      splitComponents [] = []
      splitComponents xs =
        let xSet = IS.fromList xs
            (singles, mergeable) =
              foldr
                ( \nid (ss, ms) ->
                    if fgnKind (nodeMap IM.! nid) `elem` [NKRunAccum, NKRunSTMulti, NKKernelPrim, NKIterate]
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
                      -- Belt-and-suspenders guard: if two conflicting anchors ever
                      -- landed in one component (e.g. node-cap cutoff before lazy
                      -- multicut finished), split conflicting anchors safely.
                      ancs =
                        [ (nid, ac)
                          | nid <- sort comp,
                            let ac = nodeAnchorClass (p1TargetCUDA cfg) (nodeMap IM.! nid),
                            ac /= AnchorNone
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

      -- Split a row-local group into sub-stages (maximal register-fused sub-components
      -- ordered topologically by node ID).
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
         in sortOn head' (go IS.empty xs)

      -- Foil scope helpers
      freshBase = fgMaxVarId fg + 100

      withExtendedScope ::
        forall r n l a.
        (Distinct n) =>
        Scope n ->
        NameBinder r n l ->
        ((Distinct l, DExt n l) => Scope l -> a) ->
        a
      withExtendedScope sc b@(Binder _) k =
        withDistinctExt (binderExt b) (k (extendScope sc b))

      withSTScopeLocal ::
        forall n l a.
        (Distinct n, DExt n l) =>
        Scope n ->
        [STStmt l] ->
        ((Distinct l) => Scope l -> a) ->
        a
      withSTScopeLocal sc stms k =
        withDistinctExt (Ext @n @l) (k (unsafeAdvanceScope (sinkScope sc :: Scope l) (maxST stms + 1)))
        where
          maxST :: forall m. [STStmt m] -> Int
          maxST = foldl' go (-1)
          go :: forall m. Int -> STStmt m -> Int
          go !acc = \case
            STNewRef r _ -> max acc (nameId r)
            STNewMTab t _ _ -> max acc (nameId t)
            STFor _ _ bd -> max acc (maxST bd)
            STParFor _ _ bd -> max acc (maxST bd)
            STWhile _ bd -> max acc (maxST bd)
            STWhen _ bd -> max acc (maxST bd)
            _ -> acc

      -- Capture-avoiding, Foil-scoped expression rewriter inside consumer `dstId`:
      --   * Register fusion (`EMRegFuse`, `regMap` hit at direct 1-to-1 `ixIsSimpleVar`)
      --     and pull-inlining (`EMPullInline`, `isInlined srcId dstId`) are mutually
      --     exclusive in the Phase-1 MILP; direct 1-to-1 intra-cluster references
      --     resolve to `EScalarVar`, while inlined edges β-substitute capture-avoidingly
      --     via `Subst.substSingleIx`.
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
            EOrd _ ix -> mkOrd (goIx sc mLV regMap ix)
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
              let ix' = goIx sc mLV regMap ix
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
            EReadMTab _ tid s ix -> mkReadMTab tid s (goIx sc mLV regMap ix)
            ERunSTScalar _ (STProgram stms (RawExprS res)) ->
              withSTScopeLocal sc stms $ \scL ->
                let regL = IM.map sinkName regMap
                 in mkRunSTScalar (STProgram (map (goST scL regL) stms) (RawExprS (go scL Nothing regL res)))
            EGuardedAffine _ aff ix b body ->
              let ix' = goIx sc mLV regMap ix
                  body' = withExtendedScope sc b $ \sc' -> go sc' Nothing (IM.map sinkName regMap) body
               in mkGuardedAffine aff ix' b body'

          goHArgs :: forall n ts. (Distinct n) => Scope n -> Maybe Int -> IM.IntMap (Name ScR n) -> HExprArgs n ts -> HExprArgs n ts
          goHArgs _ _ _ HANil = HANil
          goHArgs sc mLV regMap (HACons e rest) = HACons (go sc mLV regMap e) (goHArgs sc mLV regMap rest)

          goIx :: forall n k. (Distinct n) => Scope n -> Maybe Int -> IM.IntMap (Name ScR n) -> RawIx n k -> RawIx n k
          goIx sc mLV regMap = \case
            RIxPair a b -> RIxPair (goIx sc mLV regMap a) (goIx sc mLV regMap b)
            RIxFst p -> RIxFst (goIx sc mLV regMap p)
            RIxSnd p -> RIxSnd (goIx sc mLV regMap p)
            RIxInL sb a -> RIxInL sb (goIx sc mLV regMap a)
            RIxInR sa b -> RIxInR sa (goIx sc mLV regMap b)
            RIxTag p a -> RIxTag p (goIx sc mLV regMap a)
            RIxUntag a -> RIxUntag (goIx sc mLV regMap a)
            RIxApplyIso iso a -> RIxApplyIso iso (goIx sc mLV regMap a)
            RIxApplyPrism pr a -> RIxApplyPrism pr (goIx sc mLV regMap a)
            RIxFromOrd s e -> RIxFromOrd s (go sc mLV regMap e)
            other -> other

          goSlice :: forall n c. (Distinct n) => Scope n -> IM.IntMap (Name ScR n) -> STMTabSlice n c -> STMTabSlice n c
          goSlice sc regMap s =
            STMTabSlice
              (smsTabId s)
              (go sc Nothing regMap (smsRowOff s))
              (go sc Nothing regMap (smsColOff s))
              (go sc Nothing regMap (smsRows s))
              (go sc Nothing regMap (smsCols s))
              (go sc Nothing regMap (smsRowStride s))
              (smsOp s)

          goST :: forall n. (Distinct n) => Scope n -> IM.IntMap (Name ScR n) -> STStmt n -> STStmt n
          goST sc regMap = \case
            STNewRef r e -> STNewRef r (go sc Nothing regMap e)
            STWriteRef r e -> STWriteRef r (go sc Nothing regMap e)
            s@(STNewMTab {}) -> s
            STWriteMTab t s ix e -> STWriteMTab t s (goIx sc Nothing regMap ix) (go sc Nothing regMap e)
            STAtomicAddMTab t s ix e -> STAtomicAddMTab t s (goIx sc Nothing regMap ix) (go sc Nothing regMap e)
            STFor s b body -> withExtendedScope sc b $ \sc' -> STFor s b (map (goST sc' (IM.map sinkName regMap)) body)
            STWhile c body -> STWhile (go sc Nothing regMap c) (map (goST sc regMap) body)
            STWhen c body -> STWhen (go sc Nothing regMap c) (map (goST sc regMap) body)
            STParFor s b body -> withExtendedScope sc b $ \sc' -> STParFor s b (map (goST sc' (IM.map sinkName regMap)) body)
            STReduce m s b body rid -> withExtendedScope sc b $ \sc' -> STReduce m s b (go sc' Nothing (IM.map sinkName regMap) body) rid
            STContractUpdate sr mode sA sB sC tri ->
              STContractUpdate sr mode (goSlice sc regMap sA) (goSlice sc regMap sB) (goSlice sc regMap sC) tri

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

      rewriteIxOnly :: forall m k. (Distinct m) => Scope m -> Int -> RawIx m k -> RawIx m k
      rewriteIxOnly sc nid = \case
        RIxPair a b -> RIxPair (rewriteIxOnly sc nid a) (rewriteIxOnly sc nid b)
        RIxFst p -> RIxFst (rewriteIxOnly sc nid p)
        RIxSnd p -> RIxSnd (rewriteIxOnly sc nid p)
        RIxInL sb a -> RIxInL sb (rewriteIxOnly sc nid a)
        RIxInR sa b -> RIxInR sa (rewriteIxOnly sc nid b)
        RIxTag p a -> RIxTag p (rewriteIxOnly sc nid a)
        RIxUntag a -> RIxUntag (rewriteIxOnly sc nid a)
        RIxApplyIso iso a -> RIxApplyIso iso (rewriteIxOnly sc nid a)
        RIxApplyPrism pr a -> RIxApplyPrism pr (rewriteIxOnly sc nid a)
        RIxFromOrd s e -> RIxFromOrd s (rewriteExpr sc nid Nothing IM.empty e)
        other -> other

      rewriteAccStmt :: forall m k b. (Distinct m, TensorScalar b) => Scope m -> Int -> AccumStmt m k b -> AccumStmt m k b
      rewriteAccStmt sc nid = \case
        AccumWrite ix e -> AccumWrite (rewriteIxOnly sc nid ix) (rewriteExpr sc nid Nothing IM.empty e)
        AccumParFor sh b body ->
          withExtendedScope sc b $ \sc' ->
            AccumParFor sh b (map (rewriteAccStmt sc' nid) body)
        AccumWhen c body -> AccumWhen (rewriteExpr sc nid Nothing IM.empty c) (map (rewriteAccStmt sc nid) body)

      rewriteSTProgram :: forall m. (Distinct m) => Scope m -> Int -> [STStmt m] -> ([STStmt m], IM.IntMap SomeSTInit)
      rewriteSTProgram sc aid stms =
        let pairs = map go stms
         in (map fst pairs, IM.unions (map snd pairs))
        where
          go = \case
            STNewRef r e -> (STNewRef r (rewriteExpr sc aid Nothing IM.empty e), IM.empty)
            STWriteRef r e -> (STWriteRef r (rewriteExpr sc aid Nothing IM.empty e), IM.empty)
            s@(STNewMTab tid mSh initN) ->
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
            STWriteMTab t s ix e -> (STWriteMTab t s (rewriteIxOnly sc aid ix) (rewriteExpr sc aid Nothing IM.empty e), IM.empty)
            STAtomicAddMTab t s ix e -> (STAtomicAddMTab t s (rewriteIxOnly sc aid ix) (rewriteExpr sc aid Nothing IM.empty e), IM.empty)
            STFor s b body ->
              withExtendedScope sc b $ \sc' ->
                let (b', m) = rewriteSTProgram sc' aid body
                 in (STFor s b b', m)
            STWhile c body ->
              let (b', m) = rewriteSTProgram sc aid body
               in (STWhile (rewriteExpr sc aid Nothing IM.empty c) b', m)
            STWhen c body ->
              let (b', m) = rewriteSTProgram sc aid body
               in (STWhen (rewriteExpr sc aid Nothing IM.empty c) b', m)
            STParFor s b body ->
              withExtendedScope sc b $ \sc' ->
                let (b', m) = rewriteSTProgram sc' aid body
                 in (STParFor s b b', m)
            STReduce m s b body rid ->
              withExtendedScope sc b $ \sc' ->
                (STReduce m s b (rewriteExpr sc' aid Nothing IM.empty body) rid, IM.empty)
            STContractUpdate sr mode sA sB sC tri ->
              let rwSl s =
                    STMTabSlice
                      (smsTabId s)
                      (rewriteExpr sc aid Nothing IM.empty (smsRowOff s))
                      (rewriteExpr sc aid Nothing IM.empty (smsColOff s))
                      (rewriteExpr sc aid Nothing IM.empty (smsRows s))
                      (rewriteExpr sc aid Nothing IM.empty (smsCols s))
                      (rewriteExpr sc aid Nothing IM.empty (smsRowStride s))
                      (smsOp s)
               in (STContractUpdate sr mode (rwSl sA) (rwSl sB) (rwSl sC) tri, IM.empty)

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
        let reach = computeReachability fg
            ancSet = IS.fromList anchorIds
            isPost nid = any (\a -> IS.member nid (IM.findWithDefault IS.empty a reach)) anchorIds
            others = filter (`IS.notMember` ancSet) comp
         in (filter (not . isPost) others, filter isPost others)

      buildCluster :: Int -> Bool -> [Int] -> [FusedCluster]
      buildCluster cid isRL comp =
        let compNodes = map (nodeMap IM.!) comp
            anchors = filter (\n -> nodeAnchorClass (p1TargetCUDA cfg) n /= AnchorNone) compNodes
         in if isRL && null anchors
              then buildRowLocalGroup cid comp
              else case anchors of
                [] ->
                  case compNodes of
                    [n] | fgnKind n == NKRunAccum ->
                      case fgnRaw n of
                        SomeRawNode (NRunAccum _ cm sh (AccumProgram stms)) ->
                          let stms' = map (rewriteAccStmt emptyScope (fgnId n)) stms
                           in [mkClusterRunAccum cid (fgnDigest n) cm sh (fgnNumElems n) (fgnElemBytes n) (AccumProgram stms')]
                        _ -> error "buildCluster: expected NRunAccum"
                    [n] | fgnKind n == NKRunSTMulti ->
                      case fgnRaw n of
                        SomeRawNode (NRunSTOut _ call@(STMultiCall _ stms outsSpec) _) ->
                          withSTScopeLocal emptyScope stms $ \scL ->
                            let (stms', initsMap) = rewriteSTProgram scL (fgnId n) stms
                                outs = stMultiOutEntries (fgDimEnv fg) call
                                call' = mkSTMultiCall stms' outsSpec
                             in [mkClusterRunSTMulti cid (smcDigest call) call' outs initsMap (fgnExtraScratch n)]
                        _ -> error "buildCluster: expected NRunSTOut"
                    [n] | fgnKind n == NKKernelPrim ->
                      case fgnRaw n of
                        SomeRawNode (NKernelPrim _ call _) ->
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
                           in [mkClusterKernelPrim cid (kcDigest call) call outs argProls (fgnExtraScratch n)]
                        _ -> error "buildCluster: expected NKernelPrim"
                    [n] | fgnKind n == NKIterate ->
                      case fgnRaw n of
                        SomeRawNode (NIterate _ steps ctxs st diag initN stepBody) ->
                          [mkClusterIterate cid (fgnDigest n) steps ctxs st diag initN stepBody (fgnNumElems n) (fgnElemBytes n) Nothing Nothing (fgnExtraScratch n)]
                        _ -> error "buildCluster: expected NIterate"
                    (firstN : _) ->
                      case fgnShape firstN of
                        SomeSIx loopSh ->
                          extendScopeTo emptyScope freshBase $ \(sc0 :: Scope l) ->
                            let (lv, sc1) = unsafeFreshBinderIn sc0
                                ((bs, _), scFin) = runState (buildBindingsSeq loopSh lv IM.empty comp) sc1
                             in [mkClusterForWithSparse (fgDimEnv fg) scFin cid loopSh (fgnNumElems firstN) lv bs]
                    [] -> error "buildCluster: empty component"
                (anc0 : _) ->
                  case fgnKind anc0 of
                    NKScanSeq -> [buildScanSeqCluster cid comp]
                    NKAssocScan
                      | not (p1TargetCUDA cfg) && any (\a -> fgnKind a == NKScanSeq) anchors ->
                          [buildScanSeqCluster cid comp]
                      | not (p1TargetCUDA cfg) && length anchors > 1 ->
                          [buildScanSeqCluster cid comp]
                      | otherwise ->
                          [buildAssocScanCluster cid anc0 comp]
                    NKScatter -> [buildScatterCluster cid comp]
                    NKContract -> [buildContractCluster cid anc0 comp]
                    NKRunST -> [buildRunSTCluster cid anc0 comp]
                    _ -> error "buildCluster: unexpected anchor kind"

      buildRowLocalGroup :: Int -> [Int] -> [FusedCluster]
      buildRowLocalGroup cid comp =
        let firstN = nodeMap IM.! head' comp
            stages = splitRegStages comp
            compSet = IS.fromList comp
            extReads =
              Set.union
                rootOutDigs
                ( Set.fromList
                    [ resolveAliasDig (fgnDigest (nodeMap IM.! fgeSrc e))
                      | e <- fgEdges fg,
                        IS.member (fgeSrc e) compSet,
                        not (IS.member (fgeDst e) compSet)
                    ]
                )
         in case fgnShape firstN of
              SomeSIx prodSh@(SIxProd outerSh innerSh) ->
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
                   in case materializeRowLocalCluster scFin aliases cid outerSh innerSh oDim iDim extReads cands of
                        Just rlCl -> [rlCl]
                        Nothing ->
                          -- Fallback if dynamic row-local budget exceeded: emit individual
                          -- ClusterFors and force manifest=True on every inter-stage producer
                          -- so downstream stages never reference an unmaterialized buffer!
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
                           in [ extendScopeTo emptyScope freshBase $ \(scF :: Scope lF) ->
                                  let (lv, scF1) = unsafeFreshBinderIn scF
                                      ((bs, _), scF2) = runState (buildBindingsSeq prodSh lv IM.empty stIds) scF1
                                   in mkClusterForWithSparse (fgDimEnv fg) scF2 (cid * 100 + k) prodSh (fgnNumElems firstN) lv (map forceManBinding bs)
                                | (k, stIds) <- zip [0 :: Int ..] stages
                              ]
              _ ->
                [ extendScopeTo emptyScope freshBase $ \(scF :: Scope lF) ->
                    case fgnShape firstN of
                      SomeSIx loopSh ->
                        let (lv, scF1) = unsafeFreshBinderIn scF
                            ((bs, _), scF2) = runState (buildBindingsSeq loopSh lv IM.empty comp) scF1
                         in mkClusterForWithSparse (fgDimEnv fg) scF2 cid loopSh (fgnNumElems firstN) lv bs
                ]

      buildScanSeqCluster :: Int -> [Int] -> FusedCluster
      buildScanSeqCluster cid comp =
        let firstN = nodeMap IM.! head' comp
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
                  modify' (const scB)
                  let reg' = IM.insert nid sVar reg
                      ixV = RIxVar lv loopSh
                  op <- case fgnRaw n of
                    SomeRawNode (rawN0 :: RawNode VoidS k a) ->
                      case sinkClosedNode rawN0 :: RawNode l k a of
                        NScan _ sh initE xs bC bX stepE ->
                          let initE' = rewriteExpr scB nid Nothing reg initE
                              rawIn = case eqSIx loopSh sh of
                                Just Refl -> mkIndex xs ixV
                                Nothing -> mkIndex xs (RIxFromOrd sh (mkOrd ixV))
                              inE' = rewriteExpr scB nid (Just (nameId lv)) reg rawIn
                              -- Transport stepE into cluster scope l with fresh carry/elem names
                              cNm = unsafeNameInScope (binderId bC) :: Name ScR l
                              xNm = unsafeNameInScope (binderId bX) :: Name ScR l
                              scStep = unsafeAdvanceScope scB (max (binderId bC) (binderId bX) + 1)
                              stepE' =
                                withExtendedScope scStep bC $ \sc1 ->
                                  withExtendedScope sc1 bX $ \sc2 ->
                                    case dExtTrans (binderExt bC) (binderExt bX) of
                                      Ext -> rewriteExpr sc2 nid Nothing (IM.map sinkName reg) stepE
                           in pure (SomeSeqScan (fgnDigest n) sVar (isManifest nid) (fgnNumElems n) (fgnElemBytes n) initE' inE' cNm xNm (unsafeCoerceStep stepE'))
                        NAssocScan _ mon sh xs ->
                          let rawIn = case eqSIx loopSh sh of
                                Just Refl -> mkIndex xs ixV
                                Nothing -> mkIndex xs (RIxFromOrd sh (mkOrd ixV))
                              inE' = rewriteExpr scB nid (Just (nameId lv)) reg rawIn
                           in pure (SomeSeqAssocScan (fgnDigest n) sVar (isManifest nid) (fgnNumElems n) (fgnElemBytes n) mon inE')
                        _ -> error "buildSeqSteps: expected scan node"
                  pure (SeqStepScan op, reg')
                else do
                  (b, reg') <- buildBinding loopSh lv reg nid
                  pure (SeqStepBind b, reg')
            (more, regFin) <- buildSeqSteps loopSh lv reg1 rest
            pure (step : more, regFin)

      buildAssocScanCluster :: Int -> FGNode -> [Int] -> FusedCluster
      buildAssocScanCluster cid anc comp =
        let aid = fgnId anc
            (preIds, postIds) = splitPrePost [aid] comp
         in case fgnRaw anc of
              SomeRawNode (NAssocScan _ mon sh xs) ->
                extendScopeTo emptyScope freshBase $ \(sc0 :: Scope l) ->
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
              _ -> error "buildAssocScanCluster: expected NAssocScan"

      buildScatterCluster :: Int -> [Int] -> FusedCluster
      buildScatterCluster cid comp =
        let scatIds = [nid | nid <- comp, fgnKind (nodeMap IM.! nid) == NKScatter]
            preIds = filter (`notElem` scatIds) comp
            firstScat = nodeMap IM.! head' scatIds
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
                            dstIx' = rewriteIxOnly sc nid dstIxSubst
                            valE' = rewriteExpr sc nid (Just (nameId lv)) reg valSubst
                         in SomeScatterOp (fgnDigest n) cm dstSh (fgnNumElems n) (fgnElemBytes n) dstIx' valE'
                      _ -> error "buildScatterCluster: expected NScatter"

      buildContractCluster :: Int -> FGNode -> [Int] -> FusedCluster
      buildContractCluster cid anc comp =
        let aid = fgnId anc
            postIds = filter (/= aid) comp
         in case fgnRaw anc of
              SomeRawNode (NContract _ sr spec) ->
                let (tree, extraScr) = case chosenContractCtc anc of
                      Just ctc -> (ctcTree ctc, ctcExtraScratch ctc)
                      Nothing -> case fgnContractTree anc of
                        Just t -> (t, fgnExtraScratch anc)
                        Nothing -> error "buildContractCluster: missing ContractionTree"
                    prols =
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
                 in extendScopeTo emptyScope freshBase $ \(sc0 :: Scope l) ->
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
              _ -> error "buildContractCluster: expected NContract"

      buildRunSTCluster :: Int -> FGNode -> [Int] -> FusedCluster
      buildRunSTCluster cid anc comp =
        let aid = fgnId anc
            postIds = filter (/= aid) comp
         in case fgnRaw anc of
              SomeRawNode (NRunST _ sh (STProgram stms resId) :: RawNode VoidS stSh stElem) ->
                withSTScopeLocal emptyScope stms $ \scL ->
                  let (stms', initsMap) = rewriteSTProgram scL aid stms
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
              _ -> error "buildRunSTCluster: expected NRunST"

      -- Zero-cost scope transport for NScan step body whose carry/elem binders
      -- live at the exact IDs bound in SomeSeqScan.
      unsafeCoerceStep :: forall s1 s2 a. RawExpr s1 a -> RawExpr s2 a
      unsafeCoerceStep = Unsafe.Coerce.unsafeCoerce

      builtPairs =
        [ (cl, (clusterId cl, max 1.0 (sum [nodeFlops (nodeMap IM.! nid) | nid <- comp])))
          | (cid, (_, isRL, comp)) <- zip [cidBase ..] rawGroups,
            cl <- buildCluster cid isRL comp
        ]

      head' (x : _) = x
      head' [] = error "reconstructClusters: empty list"
   in (map fst builtPairs, IM.fromList (map snd builtPairs))
