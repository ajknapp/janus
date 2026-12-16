{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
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
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    GPUProfile (..),
    HardwareProfile (..),
    cpuEffectiveBandwidth,
    gpuEffectiveBandwidth,
    hardwareMemBandwidth,
  )
import Janus.CBits.HiGHS (HighsSense (..), HighsSolveStatus (..))
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.Cluster
  ( FusedCluster (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeKernelArgPrologue (..),
    SomeLeafPrologue (..),
    SomeSTInit (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    clusterDeps,
    clusterManifestOutputs,
  )
import Janus.Tensor.Compile.CSE (cseRawExprShallowAbove)
import Janus.Tensor.Compile.Fuse (absorbIsoOperand, substIxVarInIxWithFresh, substIxVarWithFresh)
import Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    evalSIxSafe,
    exprAstSize,
    exprComputeCost,
    exprContainsReduce,
    exprContainsST,
    exprHasExpensiveOp,
    exprRegPressure,
    isPureContigViewExpr,
    ixGatherInfo,
    ixIsSimpleVar,
    layoutAccessPenaltyBytes,
    layoutIndexAluFlops,
    morphGatherPenalty,
  )
import Janus.Tensor.Compile.ILP.Solver
  ( MILPBuilder,
    MILPSolution (..),
    SolverConfig,
    VarId,
    addBinaryVar,
    addContVar,
    addObjCoeff,
    addRowEq,
    addRowGe,
    addRowLe,
    runMILPBuilderWith,
    setVarHint,
    solveMILP,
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
import Janus.Tensor.Compile.Schedule (align64, assocScanCPUScratchBytes, iterateExtraBytes, kernelOutEntries, stMultiOutEntries, stageExtraBytes)
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    Hypergraph (..),
    PlanMetrics (..),
    costModelFromHardware,
    evalTreeMetrics,
    fromContractSpec,
  )
import Janus.Tensor.Contract.Plan (PlanCandidate (..), PlanConfig (..), planContraction, planTopK)
import Janus.Tensor.Custom (KernelPrimSpec (..), PrimPurity (..))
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
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    SomeRawNode (..),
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
    mkScalarPrim,
    mkScalarVar,
    mkSelect,
    mkUnOp,
    monoidSpecAccBytes,
    ixExprShape,
    rawNodeDigest,
    rawNodeShape,
    stMultiAllOutDigests,
  )
import Janus.Tensor.Index
  ( DimEnv,
    DimSpec (..),
    IxIso (..),
    IxMorph (..),
    SIx (..),
    SomeSIx (..),
    eqSIx,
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
    fgnNumElems :: !Int,
    fgnElemBytes :: !Int,
    fgnComputeCost :: !Double,
    fgnAstSize :: !Int,
    fgnHasExpensiveOp :: !Bool,
    fgnRegPressure :: !Int,
    fgnKind :: !NodeKind,
    fgnInlinable :: !Bool,
    fgnIsContigView :: !Bool,
    fgnIsEffectful :: !Bool,
    fgnIsStatic :: !Bool,
    fgnContractTree :: !(Maybe ContractionTree),
    fgnContractTreeCands :: ![ContractTreeCandidate],
    fgnExtraScratch :: !Int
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
    fgAliases :: !(Map.Map Digest Digest),
    fgRowMajorLocked :: !(Set.Set Digest),
    fgAllStatic :: !Bool,
    fgMaxVarId :: !Int,
    fgDimEnv :: !DimEnv
  }

--------------------------------------------------------------------------------
-- 2. Preprocessing: Zero-Copy NAnnotate & Identity-Iso Aliasing
--------------------------------------------------------------------------------

data SomeTypedNode a where
  SomeTypedNode :: !(RawNode j a) -> SomeTypedNode a

isNInputNode :: RawNode j a -> Bool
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
  RawNode i a ->
  (SomeTypedNode a, [(Digest, Digest)], Maybe TensorLayout, [Digest])
stripZeroCopyViews isRoot = go isRoot Nothing
  where
    go :: forall j. Bool -> Maybe TensorLayout -> RawNode j a -> (SomeTypedNode a, [(Digest, Digest)], Maybe TensorLayout, [Digest])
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
    esAliases :: !(Map.Map Digest Digest),
    esRowMajorLocked :: !(Set.Set Digest),
    esAllStatic :: !Bool,
    esMaxVar :: !Int
  }

bumpMaxVar :: Int -> State ExtractState ()
bumpMaxVar v = modify' (\st -> st {esMaxVar = max (esMaxVar st) v})

recordAlias :: Digest -> Digest -> State ExtractState ()
recordAlias fromD toD
  | fromD == toD = pure ()
  | otherwise = modify' (\st -> st {esAliases = Map.insert fromD toD (esAliases st)})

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
  RawNode i a ->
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
            esAliases = Map.empty,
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

    visitNode :: forall j b. (TensorScalar b) => RawNode j b -> State ExtractState Int
    visitNode = visitNodeWith False

    visitNodeWith :: forall j b. (TensorScalar b) => Bool -> RawNode j b -> State ExtractState Int
    visitNodeWith isRoot raw0 =
      case stripZeroCopyViews isRoot raw0 of
        (SomeTypedNode node0, annAliases, mLayoutHint, lockedDigs) ->
          visitUnwrapped node0 annAliases mLayoutHint lockedDigs

    visitUnwrapped ::
      forall j b.
      (TensorScalar b) =>
      RawNode j b ->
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
          (domSh, domElems, kind, inlinable, isContigView, isEff, compCost, regPress, mTree, treeCands, extraB, pendingEdges) <-
            case node of
              NInput {} ->
                pure (SomeSIx sh, nElems, NKInput, False, False, False, 0.0, 1, Nothing, [], 0, [])
              NFor _ _ v body -> do
                bumpMaxVar v
                es <- collectExprDeps (Just v) 1.0 body
                let hasST = exprContainsST body
                    hasRed = exprContainsReduce body
                    isView = not hasST && not hasRed && isPureContigViewExpr v body
                    cost = if isView then 0.05 else max 0.5 (exprComputeCost defDyn dEnv body)
                    rp = if isView then 1 else exprRegPressure body
                pure (SomeSIx sh, nElems, NKFor, not hasST && not hasRed, isView, False, cost, rp, Nothing, [], 0, es)
              NReindex _ morph inner -> do
                srcId <- visitNode inner
                let sp = morphGatherPenalty morph
                    -- For MorphAffine/Prism/Iso, cost of index arithmetic per element
                    cost = 2.0 + sp * 2.0
                    edge = (srcId, False, True, 1.0, sp, Nothing, RoleExpr)
                pure (SomeSIx sh, nElems, NKReindex, True, False, False, cost, 2, Nothing, [], 0, [edge])
              NScatter _ _ _ sj v dstIx valE -> do
                bumpMaxVar v
                let nSrc = max 1 (evalSIxSafe defDyn dEnv sj)
                e1 <- collectIxDeps (Just v) 1.0 dstIx
                e2 <- collectExprDeps (Just v) 1.0 valE
                let cost = 4.0 + exprComputeCost defDyn dEnv valE
                    rp = exprRegPressure valE + 2
                pure (SomeSIx sj, nSrc, NKScatter, False, False, False, cost, rp, Nothing, [], 0, e1 <> e2)
              NRunAccum _ _ _ (AccumProgram stms) -> do
                es <- concat <$> mapM (collectAccDeps 1.0) stms
                pure (SomeSIx sh, nElems, NKRunAccum, False, False, False, 8.0, 8, Nothing, [], 0, es)
              NRunST _ _ (STProgram stms _) -> do
                es <- concat <$> mapM (collectSTDeps nElems 1.0) stms
                let ex = stageExtraBytes dEnv node Nothing
                pure (SomeSIx sh, nElems, NKRunST, False, False, False, 16.0, 12, Nothing, [], ex, es)
              NRunSTOut _ call _ -> do
                es <- concat <$> mapM (collectSTDeps nElems 1.0) (smcStmts call)
                let ex = stageExtraBytes dEnv node Nothing
                pure (SomeSIx sh, nElems, NKRunSTMulti, False, False, False, 16.0, 12, Nothing, [], ex, es)
              NScan _ _ initE xs cv xv stepE -> do
                bumpMaxVar cv
                bumpMaxVar xv
                eInit <- collectExprDeps Nothing 1.0 initE
                xsId <- visitNode xs
                eStep <- collectExprDeps Nothing 1.0 stepE
                let xsEdge = (xsId, True, True, 1.0, 0.0, Nothing, RoleScanInput)
                    cost = 2.0 + exprComputeCost defDyn dEnv stepE
                    rp = exprRegPressure stepE + 2
                pure (SomeSIx sh, nElems, NKScanSeq, False, False, False, cost, rp, Nothing, [], 0, xsEdge : eInit <> eStep)
              NAssocScan _ _ _ xs -> do
                xsId <- visitNode xs
                let xsEdge = (xsId, True, True, 1.0, 0.0, Nothing, RoleScanInput)
                    ex = stageExtraBytes dEnv node Nothing
                pure (SomeSIx sh, nElems, NKAssocScan, False, False, False, 6.0, 4, Nothing, [], ex, [xsEdge])
              NContract _ _ spec -> do
                let hg = fromContractSpec dEnv spec
                    hwCm = costModelFromHardware (p1HardwareProfile cfg)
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
                pure (SomeSIx sh, nElems, NKContract, False, False, False, trueFlopsPerOut, 16, Just tree, cands, ex, opEdges)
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
                pure (SomeSIx sh, nElems, NKKernelPrim, False, False, eff, 16.0, 16, Nothing, [], ex, es)
              NIterate _ _ ctxs st diag initN stepBody -> do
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
                pure (SomeSIx sh, nElems, NKIterate, False, False, False, 64.0, 16, Nothing, [], ex, es)
              NAnnotate {} -> error "extractFusionGraph: impossible stripped NAnnotate"

          nid <- gets esNextId
          let domKey = case domSh of
                SomeSIx dsh -> DomainKey domElems (sixDigest dsh)
              evalDimSpec (DimStatic k) = max 1 k
              evalDimSpec (DimDyn nm) = max 1 (Map.findWithDefault defDyn nm dEnv)
              nodeDims = case map evalDimSpec (sixFlatDims sh) of
                [] -> [1]
                ds -> ds
              (astSz, hasExp) = case node of
                NFor _ _ _ body ->
                  if isContigView
                    then (1, False)
                    else (exprAstSize body, exprHasExpensiveOp body)
                NReindex {} -> (2, False)
                NScatter _ _ _ _ _ _ valE -> (4 + exprAstSize valE, exprHasExpensiveOp valE)
                NScan _ _ _ _ _ _ stepE -> (4 + exprAstSize stepE, exprHasExpensiveOp stepE)
                _ -> (16, False)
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
                    fgnComputeCost = compCost,
                    fgnAstSize = astSz,
                    fgnHasExpensiveOp = hasExp,
                    fgnRegPressure = regPress,
                    fgnKind = kind,
                    fgnInlinable = inlinable,
                    fgnIsContigView = isContigView,
                    fgnIsEffectful = isEff,
                    fgnIsStatic = isSt,
                    fgnContractTree = mTree,
                    fgnContractTreeCands = treeCands,
                    fgnExtraScratch = extraB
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

    visitHNodeArgs :: HNodeArgs specs -> State ExtractState [Int]
    visitHNodeArgs HNNil = pure []
    visitHNodeArgs (HNCons n rest) = (:) <$> visitNode n <*> visitHNodeArgs rest

    collectHExprDeps :: Maybe Int -> Double -> HExprArgs ts -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectHExprDeps _ _ HANil = pure []
    collectHExprDeps mLoop mult (HACons e rest) =
      (<>) <$> collectExprDeps mLoop mult e <*> collectHExprDeps mLoop mult rest

    collectIxDeps :: Maybe Int -> Double -> IxExpr k -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectIxDeps mLoop mult = \case
      RIxVar v _ -> bumpMaxVar v >> pure []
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

    collectExprDeps :: Maybe Int -> Double -> RawExpr b -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectExprDeps mLoop mult = \case
      ELit {} -> pure []
      EScalarVar _ v _ -> bumpMaxVar v >> pure []
      EOrd _ ix -> collectIxDeps mLoop mult ix
      EShapeSize {} -> pure []
      EUnOp _ _ x -> collectExprDeps mLoop mult x
      EBinOp _ _ x y -> (<>) <$> collectExprDeps mLoop mult x <*> collectExprDeps mLoop mult y
      ECmp _ _ x y -> (<>) <$> collectExprDeps mLoop mult x <*> collectExprDeps mLoop mult y
      ESelect _ c t f -> do
        e1 <- collectExprDeps mLoop mult c
        e2 <- collectExprDeps mLoop mult t
        e3 <- collectExprDeps mLoop mult f
        pure (e1 <> e2 <> e3)
      EIf _ c t f -> do
        e1 <- collectExprDeps mLoop mult c
        e2 <- collectExprDeps mLoop mult t
        e3 <- collectExprDeps mLoop mult f
        pure (e1 <> e2 <> e3)
      ELet _ v rhs body -> do
        bumpMaxVar v
        e1 <- collectExprDeps mLoop mult rhs
        e2 <- collectExprDeps mLoop mult body
        pure (e1 <> e2)
      ECast _ x -> collectExprDeps mLoop mult x
      ERealPart _ x -> collectExprDeps mLoop mult x
      EImagPart _ x -> collectExprDeps mLoop mult x
      EMkComplex _ r i -> (<>) <$> collectExprDeps mLoop mult r <*> collectExprDeps mLoop mult i
      EIndex _ n ix -> do
        srcId <- visitNode n
        ixEs <- collectIxDeps mLoop mult ix
        let (is1to1, sp) = case mLoop of
              Just lv -> case rawNodeShape n of
                SIxUnit -> (True, 0.0)
                _ -> ixGatherInfo lv ix
              Nothing -> (False, 0.25)
            -- Only allow cluster-fusion when we are NOT nested inside an inner reduction/loop (mult == 1.0)
            canC = is1to1 && mult == 1.0
        pure ((srcId, canC, True, mult, sp, Nothing, RoleExpr) : ixEs)
      EReduce _ _ rSh rv body -> do
        bumpMaxVar rv
        let rSize = fromIntegral (max 1 (evalSIxSafe defDyn dEnv rSh))
        -- Inside an EReduce, outer loopVar is no longer a 1-to-1 cluster access
        collectExprDeps Nothing (mult * rSize) body
      EScalarPrim _ _ args -> collectHExprDeps mLoop mult args
      EAnnotate _ _ x -> collectExprDeps mLoop mult x
      EReadSTRef {} -> pure []
      EReadMTab _ _ _ ix -> collectIxDeps mLoop mult ix
      ERunSTScalar _ (STProgram stms res) -> do
        e1 <- concat <$> mapM (collectSTDeps 1 mult) stms
        e2 <- collectExprDeps Nothing mult res
        pure (e1 <> e2)
      EGuardedAffine _ _ ix dv body -> do
        bumpMaxVar dv
        e1 <- collectIxDeps mLoop mult ix
        e2 <- collectExprDeps Nothing mult body
        pure (e1 <> e2)

    collectAccDeps :: Double -> AccumStmt k b -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectAccDeps mult = \case
      AccumWrite ix e -> (<>) <$> collectIxDeps Nothing mult ix <*> collectExprDeps Nothing mult e
      AccumParFor sh v body -> do
        bumpMaxVar v
        let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
        concat <$> mapM (collectAccDeps (mult * sz)) body
      AccumWhen c body -> (<>) <$> collectExprDeps Nothing mult c <*> (concat <$> mapM (collectAccDeps mult) body)

    collectSliceDeps :: Double -> STMTabSlice b -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectSliceDeps mult s =
      concat
        <$> mapM
          (collectExprDeps Nothing mult)
          [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]

    collectSTDeps :: Int -> Double -> STStmt -> State ExtractState [(Int, Bool, Bool, Double, Double, Maybe Int, EdgeRole)]
    collectSTDeps dstElems mult = \case
      STNewRef _ e -> collectExprDeps Nothing mult e
      STWriteRef _ e -> collectExprDeps Nothing mult e
      STNewMTab tid mSh initN -> do
        srcId <- visitNode initN
        let srcSz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv mSh)) :: Double
            initMult = mult * (srcSz / fromIntegral (max 1 dstElems))
        pure [(srcId, False, True, initMult, 0.0, Nothing, RoleSTInit tid)]
      STWriteMTab _ _ ix e -> (<>) <$> collectIxDeps Nothing mult ix <*> collectExprDeps Nothing mult e
      STAtomicAddMTab _ _ ix e -> (<>) <$> collectIxDeps Nothing mult ix <*> collectExprDeps Nothing mult e
      STFor sh v body -> do
        bumpMaxVar v
        let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
        concat <$> mapM (collectSTDeps dstElems (mult * sz)) body
      STWhile c body ->
        (<>) <$> collectExprDeps Nothing (mult * 8.0) c <*> (concat <$> mapM (collectSTDeps dstElems (mult * 8.0)) body)
      STWhen c body ->
        (<>) <$> collectExprDeps Nothing mult c <*> (concat <$> mapM (collectSTDeps dstElems mult) body)
      STParFor sh v body -> do
        bumpMaxVar v
        let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
        concat <$> mapM (collectSTDeps dstElems (mult * sz)) body
      STReduce _ sh v body _ -> do
        bumpMaxVar v
        let sz = fromIntegral (max 1 (evalSIxSafe defDyn dEnv sh))
        collectExprDeps Nothing (mult * sz) body
      STContractUpdate _ _ sA sB sC _ ->
        concat <$> mapM (collectSliceDeps mult) [sA, sB, sC]

--------------------------------------------------------------------------------
-- 4. Phase-1 MILP Construction (van Balen et al. 2024 + Full DSL Extension)
--------------------------------------------------------------------------------

data Phase1Vars = Phase1Vars
  { pvX :: !(Map.Map (Int, Int) VarId), -- cluster separation x_uv (0 = fused, 1 = separate)
    pvH :: !(Map.Map (Int, Int) VarId), -- horizontal separation h_uv (0 = fused, 1 = separate)
    pvR :: !(Map.Map (Int, Int) VarId), -- pull-inlining r_uv (1 = inline u into v)
    pvM :: !(IM.IntMap VarId), -- manifestness m_u
    pvExec :: !(IM.IntMap VarId), -- executed as cluster node exec_u
    pvPi :: !(IM.IntMap VarId), -- cluster topological rank pi_u
    pvTau :: !(IM.IntMap VarId), -- earliest inlined-body rank tau_u
    pvEval :: !(IM.IntMap VarId), -- total element evaluations e_u
    pvEdgeEval :: !(Map.Map (Int, Int) VarId), -- per-inlined-edge evaluations evals_uv
    pvTree :: !(IM.IntMap [(ContractTreeCandidate, VarId)]), -- SOS1 top-K contraction-tree choice t_{v,k}
    pvLayout :: !(IM.IntMap [(TensorLayout, VarId)]) -- one-hot N-D physical layout choice l_{u,p}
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

-- | Build the Phase-1 joint fusion/gather/manifestation MILP.
buildPhase1MILP ::
  ILPPhase1Config ->
  FusionGraph ->
  MILPBuilder Phase1Vars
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
      tierBwFor bytes =
        let hw0 = p1HardwareProfile cfg
            baseBw = max 1.0 (hardwareMemBandwidth hw0)
            effHwBw = case hw0 of
              HWProfileCPU cp -> cpuEffectiveBandwidth cp bytes
              HWProfileGPU gp -> gpuEffectiveBandwidth gp bytes
            ratio = min 3.5 (max 1.0 (effHwBw / baseBw))
         in max 1.0 (icMemBandwidth cm) * ratio
      -- Effective compute throughput per node: multi-core SIMD peak only applies
      -- to parallel contractions on CPU; serial CPU loops (or scalar/transcendental
      -- elementwise loops) run on a single core without full multi-core FMA peak.
      -- On GPU, small kernels cannot saturate all SMs, so scale peak FLOPs by
      -- active SM occupancy to avoid underestimating small-kernel recomputation.
      effPeakFlopsOf n =
        let basePeak = max 1.0 (icPeakFlops cm)
         in if p1TargetCUDA cfg
              then
                let gpuSMs = case p1HardwareProfile cfg of
                      HWProfileGPU gp -> max 1 (gpuNumSMs gp)
                      HWProfileCPU _ -> 64
                    fullSatElems = fromIntegral (gpuSMs * 256) :: Double
                    occ = min 1.0 (max (1.0 / fromIntegral gpuSMs) (domSzOf n / fullSatElems))
                    opDiv = case fgnKind n of
                      NKContract -> 1.0
                      _ -> if fgnHasExpensiveOp n then 8.0 else 2.0
                 in max 1.0e8 (basePeak * occ / opDiv)
              else
                let (nCores, simdLanes) = case p1HardwareProfile cfg of
                      HWProfileCPU cp ->
                        ( max 1 (cpuNumCores cp),
                          max 1 (cpuSimdBytes cp `div` max 1 (fgnElemBytes n))
                        )
                      HWProfileGPU _ -> (1, 4)
                    isParNode = p1UseParallel cfg && fgnNumElems n >= 256
                    coreDiv = if isParNode then 1.0 else fromIntegral nCores
                    simdDiv = case fgnKind n of
                      NKContract -> 1.0
                      _ ->
                        if isParNode
                          then 4.0
                          else fromIntegral (max 4 (simdLanes * 2))
                 in max 1.0e6 (basePeak / (coreDiv * simdDiv))
      compCostTotal n =
        timeScale * domSzOf n * (fgnComputeCost n / effPeakFlopsOf n)
      writeCostOf n =
        if fgnKind n == NKInput || IS.member (fgnId n) rootIds
          then 0.0
          else
            let nBytes = fgnNumElems n * fgnElemBytes n
             in timeScale
                  * icWriteWeight cm
                  * (fromIntegral nBytes / tierBwFor nBytes)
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
            if p1UseParallel cfg && fgnNumElems n >= 256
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
      inlineEdgeUnitCost srcN dstN sp
        | fgnIsContigView srcN = 0.0
        | otherwise =
            let srcBytes = fgnNumElems srcN * fgnElemBytes srcN
                bwRatio = max 1.0 (tierBwFor srcBytes / max 1.0 (icMemBandwidth cm))
                strideC = timeScale * domSzOf srcN * (icStridedGatherPenalty cm / bwRatio) * sp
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
            unitInl = cc + inlineEdgeUnitCost srcN dstN (fgeStridePenalty e)
         in rm * IM.findWithDefault 1.0 (fgeDst e) minMuls * unitInl
      inEdgeAdj =
        foldl'
          (\m e -> IM.insertWith (++) (fgeDst e) [e] m)
          IM.empty
          edges
      isContractOpRole (RoleContractOp _) = True
      isContractOpRole _ = False
      baseEdgeCanInline e
        | not (fgeCanInline e) = False
        | fgnIsContigView (fgNodes fg IM.! fgeSrc e) = True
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
                    && fgnHasExpensiveOp srcN
                    && (rm > 1.05 || length srcOuts >= 2)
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
      baseEstPiMap =
        let step acc nid =
              let nonClusPreds =
                    [ fgeSrc e
                      | e <- IM.findWithDefault [] nid inEdgeAdj,
                        not (fgeCanCluster e),
                        not (baseEdgeCanInline e),
                        fgnKind (fgNodes fg IM.! fgeSrc e) /= NKInput
                    ]
                  lo = case nonClusPreds of
                    [] -> 0 :: Int
                    ps -> min maxRank (1 + maximum [IM.findWithDefault 0 p acc | p <- ps])
               in IM.insert nid lo acc
         in foldl' step IM.empty (map fgnId nodes)
      (_, deferBreakEdges) =
        let maxDeferSpan = 4 :: Int
            step (spanMap, breaks) nid =
              let dstN = fgNodes fg IM.! nid
                  dstPi = IM.findWithDefault 0 nid baseEstPiMap
                  goEdge (bestSpan, brk) e =
                    let srcId = fgeSrc e
                        srcN = fgNodes fg IM.! srcId
                        srcPi = IM.findWithDefault 0 srcId baseEstPiMap
                        srcSpan = IM.findWithDefault 0 srcId spanMap
                     in if fgeCanCluster e && fgnKind srcN == NKFor && fgnKind dstN == NKFor && not (fgnIsContigView srcN)
                          then
                            if dstPi > srcPi
                              then
                                let cand = srcSpan + 1
                                 in if cand >= maxDeferSpan
                                      then (bestSpan, Set.insert (srcId, nid) brk)
                                      else (max bestSpan cand, brk)
                              else (max bestSpan srcSpan, brk)
                          else (bestSpan, brk)
                  (mySpan, breaks') = foldl' goEdge (0, breaks) (IM.findWithDefault [] nid inEdgeAdj)
               in (IM.insert nid mySpan spanMap, breaks')
         in foldl' step (IM.empty, Set.empty) (map fgnId nodes)
      effCanCluster e = fgeCanCluster e && not (Set.member (fgeSrc e, fgeDst e) deferBreakEdges)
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
              estSrcAst = IM.findWithDefault (fgnAstSize srcN) (fgeSrc e) transAstMap
              isContractOp = any isContractOpRole (Set.toList (fgeRoles e))
              rm = relEdgeMult e
              astMult = if isContractOp then 1 else max 1 (min 32 (round rm :: Int))
              expanded = estSrcAst * astMult
           in not isContractOp && expanded > 200 && (rm > 1.05 || estSrcAst > 180) =
            False
        | let srcN = fgNodes fg IM.! fgeSrc e
              srcOuts = IM.findWithDefault [] (fgeSrc e) outAdjAll
              totOutRel = sum [relEdgeMult oe | oe <- srcOuts]
           in fgnHasExpensiveOp srcN && length srcOuts >= 2 && totOutRel > 2.2 =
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

  -- Tight longest-path lower bound estPi(u) along strictly mandatory edges
  -- (non-clusterable, non-inlinable, non-input predecessors) to tighten LP relaxations.
  let estPiMap =
        let step acc nid =
              let mandatoryPreds =
                    [ fgeSrc e
                      | e <- edges,
                        fgeDst e == nid,
                        not (effCanCluster e),
                        not (effCanInline e),
                        fgnKind (fgNodes fg IM.! fgeSrc e) /= NKInput
                    ]
                  lo = case mandatoryPreds of
                    [] -> 0 :: Int
                    ps -> min maxRank (1 + maximum [IM.findWithDefault 0 p acc | p <- ps])
               in IM.insert nid lo acc
         in foldl' step IM.empty (map fgnId nodes)

  piMap <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
    let nid = fgnId n
        loRank = fromIntegral (IM.findWithDefault 0 nid estPiMap) :: Double
    v <-
      if fgnKind n == NKInput
        then addContVar 0.0 0.0 0.0
        else addContVar loRank (fromIntegral maxRank) 0.0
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
  xPairs <-
    sequence
      [ do
          let nu = fgNodes fg IM.! fgeSrc e
              nv = fgNodes fg IM.! fgeDst e
              combReg = fgnRegPressure nu + fgnRegPressure nv
              -- x_uv = 0 means fused, x_uv = 1 means separate.
              -- Negative coeff on x_uv = positive spill penalty when fused!
              spillBonus =
                if combReg > vertRegKnee && fgnKind nu == NKFor && fgnKind nv == NKFor
                  then
                    let excess = fromIntegral (combReg - vertRegKnee) / fromIntegral vertRegKnee
                        domElems = fromIntegral (max 1 (fgnNumElems nu)) :: Double
                        spillCost = timeScale * excess * 0.15 * (domElems * 8.0 / tierBwFor (fgnNumElems nu * 8))
                     in negate (min (0.5 * (launchCostOf nu + writeCostOf nu)) spillCost)
                  else 0.0
          v <- addBinaryVar spillBonus
          pure ((fgeSrc e, fgeDst e), v)
        | e <- edges,
          effCanCluster e
      ]
  let xMap = Map.fromList xPairs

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
              unitCost = inlineEdgeUnitCost srcN dstN (fgeStridePenalty e)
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
                    maxPerNode = if largeGrp then min 6 (p1MaxHorizDegree cfg) else p1MaxHorizDegree cfg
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
                                  fgnKind nv `notElem` [NKContract, NKRunST, NKAssocScan]
                              ]
                        | u <- sortedGrp
                      ]
                | grp <- Map.elems domGroups
              ]

  -- Register-pressure spill guard: penalize horizontal fusion of two heavy independent
  -- loops whose combined live register footprint exceeds the hardware occupancy knee.
  let regKnee = if p1TargetCUDA cfg then 32 else 24
  hPairs <-
    sequence
      [ do
          let nu = fgNodes fg IM.! u
              nv = fgNodes fg IM.! v
              combReg = fgnRegPressure nu + fgnRegPressure nv
              -- Objective coeff on h_uv (0 = fused, 1 = separate): a negative coeff on h_uv
              -- is equivalent to a positive spill penalty on (1 - h_uv) when fused!
              spillBonus =
                if combReg > regKnee
                  then
                    let excess = fromIntegral (combReg - regKnee) / fromIntegral regKnee
                        domElems = fromIntegral (max 1 (fgnNumElems nu)) :: Double
                        spillCost = timeScale * excess * 0.15 * (domElems * 8.0 / tierBwFor (fgnNumElems nu * 8))
                     in negate (min (0.5 * launchCostOf nu) spillCost)
                  else 0.0
          vVar <- addBinaryVar spillBonus
          pure (p, vVar)
        | p@(u, v) <- horizPairs
      ]
  let hMap = Map.fromList hPairs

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

    -- 4d) Earliest valid inlined-body timestamp tau_v:
    --     tau_v >= pi_u + 1 - M * r_uv  (if u not inlined into v, v's body needs u's buffer!)
    --     tau_v >= tau_u - M * (1 - r_uv) (if u IS inlined into v, inherit u's body deps!)
    case mR of
      Just rV -> do
        addRowGe [(tauV, 1.0), (piU, -1.0), (rV, bigM)] 1.0
        addRowGe [(tauV, 1.0), (tauU, -1.0), (rV, -bigM)] (negate bigM)
      Nothing ->
        addRowGe [(tauV, 1.0), (piU, -1.0)] 1.0

    -- 4e) Acyclicity & cluster timestamp pi:
    case (mX, mR) of
      (Just xV, Just rV) -> do
        -- When r_uv == 0: pi_v - pi_u >= x_uv AND pi_v - pi_u <= M * x_uv
        addRowGe [(piV, 1.0), (piU, -1.0), (xV, -1.0), (rV, bigM)] 0.0
        addRowLe [(piV, 1.0), (piU, -1.0), (xV, -bigM), (rV, -bigM)] 0.0
        -- When r_uv == 1: pi_v >= tau_u
        addRowGe [(piV, 1.0), (tauU, -1.0), (rV, -bigM)] (negate bigM)
      (Just xV, Nothing) -> do
        addRowGe [(piV, 1.0), (piU, -1.0), (xV, -1.0)] 0.0
        addRowLe [(piV, 1.0), (piU, -1.0), (xV, -bigM)] 0.0
      (Nothing, Just rV) -> do
        -- When r_uv == 0: pi_v >= pi_u + 1
        addRowGe [(piV, 1.0), (piU, -1.0), (rV, bigM)] 1.0
        -- When r_uv == 1: pi_v >= tau_u
        addRowGe [(piV, 1.0), (tauU, -1.0), (rV, -bigM)] (negate bigM)
      (Nothing, Nothing) ->
        when (fgnKind srcN /= NKInput) $
          addRowGe [(piV, 1.0), (piU, -1.0)] 1.0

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

  -- 6. Horizontal fusion constraints: -M * h_uv <= pi_u - pi_v <= M * h_uv
  --    and both nodes must execute if horizontally fused (exec_u >= 1 - h_uv, exec_v >= 1 - h_uv)
  forM_ (Map.toList hMap) $ \((u, v), hV) -> do
    let piU = piMap IM.! u
        piV = piMap IM.! v
        exU = execMap IM.! u
        exV = execMap IM.! v
    addRowLe [(piU, 1.0), (piV, -1.0), (hV, -bigM)] 0.0
    addRowLe [(piV, 1.0), (piU, -1.0), (hV, -bigM)] 0.0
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
      when (fgnKind srcN /= NKInput) $ do
        case mR of
          Just rV -> do
            addRowGe [(ltV, 1.0), (lamU, -1.0), (rV, bigM)] stepInc
            addRowGe [(ltV, 1.0), (ltU, -1.0), (rV, -bigM)] (negate bigM)
          Nothing ->
            addRowGe [(ltV, 1.0), (lamU, -1.0)] stepInc
        case (mX, mR) of
          (Just xV, Just rV) -> do
            addRowGe [(lamV, 1.0), (lamU, -1.0), (xV, negate stepInc), (rV, bigM)] 0.0
            addRowLe [(lamV, 1.0), (lamU, -1.0), (xV, -bigM), (rV, -bigM)] 0.0
            addRowGe [(lamV, 1.0), (ltU, -1.0), (rV, -bigM)] (negate bigM)
          (Just xV, Nothing) -> do
            addRowGe [(lamV, 1.0), (lamU, -1.0), (xV, negate stepInc)] 0.0
            addRowLe [(lamV, 1.0), (lamU, -1.0), (xV, -bigM)] 0.0
          (Nothing, Just rV) -> do
            addRowGe [(lamV, 1.0), (lamU, -1.0), (rV, bigM)] stepInc
            addRowGe [(lamV, 1.0), (ltU, -1.0), (rV, -bigM)] (negate bigM)
          (Nothing, Nothing) ->
            addRowGe [(lamV, 1.0), (lamU, -1.0)] stepInc
    forM_ (Map.toList hMap) $ \((u, v), hV) -> do
      let lamU = lamMap IM.! u
          lamV = lamMap IM.! v
      addRowLe [(lamU, 1.0), (lamV, -1.0), (hV, -bigM)] 0.0
      addRowLe [(lamV, 1.0), (lamU, -1.0), (hV, -bigM)] 0.0

  -- 7. Anchor mutual exclusion within each domain (ensuring at most 1 NContract /
  --    NRunST / CUDA NAssocScan and no mixed Scan+Scatter in the same cluster!)
  forM_ (Map.elems domGroups) $ \grp -> do
    let anchors =
          [ (nid, ac)
            | nid <- sort grp,
              let ac = nodeAnchorClass (p1TargetCUDA cfg) (fgNodes fg IM.! nid),
              ac /= AnchorNone
          ]
    forM_ [(a1, a2) | a1@(u1, ac1) <- anchors, a2@(u2, ac2) <- anchors, u1 < u2, not (anchorsCanCoexist ac1 ac2)] $
      \((u1, _), (u2, _)) -> do
        let pi1 = piMap IM.! u1
            pi2 = piMap IM.! u2
        -- Enforce pi1 /= pi2 via binary order variable ord_12
        ordV <- addBinaryVar 0.0
        setVarHint ordV 0.0
        -- ordV == 1 => pi1 >= pi2 + 1
        addRowGe [(pi1, 1.0), (pi2, -1.0), (ordV, -bigM)] (1.0 - bigM)
        -- ordV == 0 => pi2 >= pi1 + 1
        addRowGe [(pi2, 1.0), (pi1, -1.0), (ordV, bigM)] 1.0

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
              fgnIsContigView n,
              not (isForcedManifest n),
              let outs = IM.findWithDefault [] (fgnId n) outAdjAll,
              not (null outs),
              all (\e -> Map.member (fgeSrc e, fgeDst e) rMap) outs
          ]
      greedyFusedEdges =
        Set.fromList
          [ (u, fgeDst e)
            | n <- nodes,
              let u = fgnId n,
              not (isForcedManifest n),
              not (IS.member u greedyInlinedViews),
              nodeAnchorClass (p1TargetCUDA cfg) n == AnchorNone,
              [e] <- [IM.findWithDefault [] u outAdjAll],
              Map.member (u, fgeDst e) xMap
          ]
      greedyFusedSrcs = IS.fromList [u | (u, _) <- Set.toList greedyFusedEdges]
  forM_ nodes $ \n -> do
    let nid = fgnId n
    when (not (isForcedManifest n)) $
      setVarHint (mMap IM.! nid) (if IS.member nid greedyFusedSrcs || IS.member nid greedyInlinedViews then 0.0 else 1.0)
  forM_ (Map.toList xMap) $ \(key, xV) ->
    setVarHint xV (if Set.member key greedyFusedEdges then 0.0 else 1.0)
  forM_ (Map.toList rMap) $ \((u, _), rV) ->
    setVarHint rV (if IS.member u greedyInlinedViews then 1.0 else 0.0)
  forM_ (Map.elems hMap) $ \hV ->
    setVarHint hV 1.0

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
        Maybe VarId ->
        Maybe VarId ->
        TensorLayout ->
        Maybe VarId -> -- Nothing => fixed layout (l == 1)
        Maybe VarId -> -- Just tVar => conditioned on contraction tree t_{dst,k}
        Maybe Int ->
        MILPBuilder ()
      addEdgeReadPen srcN dstN d dims baseReadC effReads mX mR lay mLVar mTVar prefAx = do
        let isNonRow = not (layoutIsRowMajor d lay)
            physElems = layoutPhysicalSize dims lay
            sizeRatio = fromIntegral physElems / fromIntegral (max 1 (fgnNumElems srcN))
            opExtraPen
              | not isNonRow = 0.0
              | fgnKind dstN == NKKernelPrim = 1.0
              | fgnKind dstN == NKContract && p1TargetCUDA cfg = 4.0
              | otherwise = 0.0
            effReadRatio =
              if physElems < fgnNumElems srcN
                then layoutAccessPenaltyBytes hw (fgnElemBytes srcN) dims lay prefAx * sizeRatio
                else layoutAccessPenaltyBytes hw (fgnElemBytes srcN) dims lay prefAx
            penFactor = (effReadRatio - 1.0) + opExtraPen
            aluReadC =
              timeScale
                * effReads
                * (layoutIndexAluFlops lay / max 1.0 (effPeakFlopsOf srcN))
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
  layoutPairs <- fmap IM.fromList $ forM_nodes nodes $ \n -> do
    let nid = fgnId n
        dims = fgnDims n
        d = length dims
        outEs = IM.findWithDefault [] nid outAdjAll
        isExtBoundary = fgnKind n == NKInput || IS.member nid rootIds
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
            Just pinned | not isExtBoundary && not isRowMajLocked -> [pinned]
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
        -- Even when u's layout is fixed (e.g. NKInput row-major), couple its
        -- read-locality cost with any downstream multi-tree contraction choice!
        forM_ outEs $ \e -> do
          let dstId = fgeDst e
              dstN = fgNodes fg IM.! dstId
              roleEids = [eid | RoleContractOp eid <- Set.toList (fgeRoles e)]
          case IM.lookup dstId treeVarsMap of
            Just tVars | not (null roleEids) -> do
              let baseReadC = readCostOf n dstN (fgeMult e) / fromIntegral (length roleEids)
                  effReads =
                    min
                      (fromIntegral (fgnNumElems n) * 4.0)
                      (fromIntegral (fgnNumElems dstN) * fgeMult e)
                      / fromIntegral (length roleEids)
                  mX = Map.lookup (nid, dstId) xMap
                  mR = Map.lookup (nid, dstId) rMap
              forM_ roleEids $ \eid ->
                forM_ tVars $ \(ctc, tVar) ->
                  let prefAxK = IM.findWithDefault (edgePrefAxis n e) eid (ctcLeafPrefs ctc)
                   in addEdgeReadPen n dstN d dims baseReadC effReads mX mR onlyLay Nothing (Just tVar) prefAxK
            _ -> pure ()
        pure (nid, [(onlyLay, v)])
      _ -> do
        layVars <- sequence
          [ do
              v <- addBinaryVar 0.0
              setVarHint v (if idx == (0 :: Int) then 1.0 else 0.0)
              -- Incremental write-traffic delta relative to canonical row-major
              -- plus per-element index-calculation ALU overhead for non-strided layouts.
              let physElems = layoutPhysicalSize dims lay
                  stagingExtraElems =
                    if fgnKind n == NKKernelPrim && not (layoutIsRowMajor d lay)
                      then fgnNumElems n
                      else 0
                  deltaElems = fromIntegral (physElems - fgnNumElems n + stagingExtraElems) :: Double
                  aluWriteC =
                    timeScale
                      * fromIntegral (fgnNumElems n)
                      * (layoutIndexAluFlops lay / max 1.0 (effPeakFlopsOf n))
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

  -- 9b. Zero-copy layout-matching 2D transpose credit: when layout optimization
  --     gives a 2D producer and its pure 2D transpose consumer opposite unpadded
  --     layouts ([0,1] vs [1,0]), eliminateLayoutMatchingTransposes deletes the
  --     transpose cluster at zero cost. Credit -(write + launch + read) in the
  --     Phase-1 objective using continuous variables (0 new binaries!).
  when (p1EnableLayoutOpt cfg) $ do
    let findUnpadded2D isCol lvs =
          let wantPerm = if isCol then [1, 0] else [0, 1]
           in case [v | (LayoutStrided perm pads, v) <- lvs, perm == wantPerm, all (== PadNone) (take 2 pads)] of
                (v : _) -> Just v
                [] -> Nothing
        isPureSwapIx :: forall k. Int -> IxExpr k -> Bool
        isPureSwapIx ixVar = goIx
          where
            isFstV :: forall m. IxExpr m -> Bool
            isFstV = \case
              RIxFst (RIxVar v _) -> v == ixVar
              RIxTag _ a -> isFstV a
              RIxUntag a -> isFstV a
              RIxApplyIso (IsoRefl _) a -> isFstV a
              _ -> False
            isSndV :: forall m. IxExpr m -> Bool
            isSndV = \case
              RIxSnd (RIxVar v _) -> v == ixVar
              RIxTag _ a -> isSndV a
              RIxUntag a -> isSndV a
              RIxApplyIso (IsoRefl _) a -> isSndV a
              _ -> False
            goIx :: forall m. IxExpr m -> Bool
            goIx = \case
              RIxApplyIso (IsoSwap _ _) (RIxVar v _) -> v == ixVar
              RIxPair a b -> isSndV a && isFstV b
              RIxTag _ a -> goIx a
              RIxUntag a -> goIx a
              RIxApplyIso (IsoRefl _) a -> goIx a
              _ -> False
    forM_ nodes $ \n -> do
      let nid = fgnId n
      when (fgnKind n == NKFor && not (IS.member nid rootIds) && length (fgnDims n) == 2) $
        case fgnRaw n of
          SomeRawNode (NFor _ (SIxProd _ _) ixVar (EIndex _ _srcN ix))
            | isPureSwapIx ixVar ix ->
                case [fgeSrc e | e <- IM.findWithDefault [] nid inEdgeAdj] of
                  [srcId]
                    | let srcNd = fgNodes fg IM.! srcId,
                      fgnKind srcNd /= NKInput,
                      length (fgnDims srcNd) == 2,
                      fgnDims srcNd == reverse (fgnDims n) -> do
                        let srcLVs = IM.findWithDefault [] srcId layoutPairs
                            dstLVs = IM.findWithDefault [] nid layoutPairs
                            credit = writeCostOf n + launchCostOf n + readCostOf srcNd n 1.0
                            mT = mMap IM.! nid
                        when (credit > 1.0e-9) $ do
                          zVars <- fmap catMaybes $
                            sequence
                              [ case (findUnpadded2D sCol srcLVs, findUnpadded2D dCol dstLVs) of
                                  (Just sv, Just dv) -> do
                                    z <- addContVar 0.0 1.0 (negate credit)
                                    addRowLe [(z, 1.0), (sv, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (dv, -1.0)] 0.0
                                    addRowLe [(z, 1.0), (mT, -1.0)] 0.0
                                    pure (Just z)
                                  _ -> pure Nothing
                                | (sCol, dCol) <- [(True, False), (False, True)]
                              ]
                          when (length zVars == 2) $
                            addRowLe [(z, 1.0) | z <- zVars] 1.0
                  _ -> pure ()
          _ -> pure ()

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
        pvLayout = layoutPairs
      }
  where
    forM_nodes :: [FGNode] -> (FGNode -> MILPBuilder b) -> MILPBuilder [b]
    forM_nodes xs f = mapM f xs

-- | Detect 2D or 3D batched square triangular, unit-diagonal triangular,
-- diagonal, and banded @NFor@ producers (e.g., @select (i <= j) expr 0@,
-- @select (i < j) expr (select (i == j) 1 0)@, @select (i == j) expr 0@,
-- @select (abs (i - j) <= bw) expr 0@) to propose compressed
-- 'LayoutPackedTriangular' / 'LayoutDiagonal' candidates to Phase-1 MILP.
detectStructuralLayouts :: FGNode -> [TensorLayout]
detectStructuralLayouts n =
  case (fgnDims n, fgnRaw n) of
    ([r, c], SomeRawNode (NFor _ _ lv body))
      | r == c && r >= 8 -> detectForAxes lv r 0 1 [] body
    ([_b, r, c], SomeRawNode (NFor _ _ lv body))
      | r == c && r >= 8 -> detectForAxes lv r 1 2 [0] body
    _ -> []
  where
    detectForAxes ::
      forall a.
      (TensorScalar a) =>
      Int ->
      Int ->
      Int ->
      Int ->
      [Int] ->
      RawExpr a ->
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

    extendAxEnv :: IM.IntMap Int -> Int -> Int -> RawExpr c -> IM.IntMap Int
    extendAxEnv axEnv lv v rhs =
      case matchAxisExpr axEnv lv rhs of
        Just ax -> IM.insert v ax axEnv
        Nothing -> IM.delete v axEnv

    matchAxisExpr :: IM.IntMap Int -> Int -> RawExpr c -> Maybe Int
    matchAxisExpr axEnv lv = \case
      EOrd _ ix -> extractAxisCoord lv ix
      EScalarVar _ v _ -> IM.lookup v axEnv
      EAnnotate _ _ x -> matchAxisExpr axEnv lv x
      _ -> Nothing

    matchInt64Lit :: forall c. (TensorScalar c) => RawExpr c -> Maybe Int
    matchInt64Lit (ELit _ v) =
      case eqT @c @Int64 of
        Just Refl -> Just (fromIntegral v)
        Nothing -> Nothing
    matchInt64Lit _ = Nothing

    isZeroLit :: forall a. (TensorScalar a) => RawExpr a -> Bool
    isZeroLit (ELit _ z) = z == runIdentity (scalarZeroE (Proxy @a))
    isZeroLit _ = False

    isOneLit :: forall a. (TensorScalar a) => RawExpr a -> Bool
    isOneLit (ELit _ o) = o == runIdentity (scalarOneE (Proxy @a))
    isOneLit _ = False

    -- Match triangular or unit-diagonal triangular mask (tracking CSE ELet-bound axis ordinals).
    matchTriMask :: forall a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> RawExpr a -> Maybe (Bool, DiagMode)
    matchTriMask axEnv lv axI axJ = \case
      ELet _ v rhs x -> matchTriMask (extendAxEnv axEnv lv v rhs) lv axI axJ x
      EAnnotate _ _ x -> matchTriMask axEnv lv axI axJ x
      -- Unit-diagonal: select (i < j) expr (select (i == j) 1 0) or (i > j)
      ESelect _ cond _ fallback
        | Just (isUpper, DiagImplicitZero) <- matchTriCond axEnv lv axI axJ False cond,
          isUnitDiagFallback axEnv lv axI axJ fallback ->
            Just (isUpper, DiagImplicitUnit)
      EIf _ cond _ fallback
        | Just (isUpper, DiagImplicitZero) <- matchTriCond axEnv lv axI axJ False cond,
          isUnitDiagFallback axEnv lv axI axJ fallback ->
            Just (isUpper, DiagImplicitUnit)
      -- Unit-diagonal: select (i == j) 1 (select (i < j) expr 0)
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
      -- Unit-diagonal: select (i <= j) (select (i == j) 1 expr) 0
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
      -- Standard triangular: off-simplex branch is exact scalarZero
      ESelect _ cond _ fBr
        | isZeroLit fBr -> matchTriCond axEnv lv axI axJ False cond
      ESelect _ cond tBr _
        | isZeroLit tBr -> matchTriCond axEnv lv axI axJ True cond
      EIf _ cond _ fBr
        | isZeroLit fBr -> matchTriCond axEnv lv axI axJ False cond
      EIf _ cond tBr _
        | isZeroLit tBr -> matchTriCond axEnv lv axI axJ True cond
      _ -> Nothing

    isUnitDiagFallback :: forall a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> RawExpr a -> Bool
    isUnitDiagFallback axEnv lv axI axJ = \case
      ELet _ v rhs x -> isUnitDiagFallback (extendAxEnv axEnv lv v rhs) lv axI axJ x
      EAnnotate _ _ x -> isUnitDiagFallback axEnv lv axI axJ x
      ESelect _ c t f ->
        (isEqCond axEnv lv axI axJ False c && isOneLit t && isZeroLit f)
          || (isEqCond axEnv lv axI axJ True c && isZeroLit t && isOneLit f)
      EIf _ c t f ->
        (isEqCond axEnv lv axI axJ False c && isOneLit t && isZeroLit f)
          || (isEqCond axEnv lv axI axJ True c && isZeroLit t && isOneLit f)
      _ -> False

    hasUnitDiagOnEq :: forall a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> RawExpr a -> Bool
    hasUnitDiagOnEq axEnv lv axI axJ = \case
      ELet _ v rhs x -> hasUnitDiagOnEq (extendAxEnv axEnv lv v rhs) lv axI axJ x
      EAnnotate _ _ x -> hasUnitDiagOnEq axEnv lv axI axJ x
      ESelect _ c t _ -> isEqCond axEnv lv axI axJ False c && isOneLit t
      EIf _ c t _ -> isEqCond axEnv lv axI axJ False c && isOneLit t
      _ -> False

    isEqCond :: IM.IntMap Int -> Int -> Int -> Int -> Bool -> RawExpr Bool -> Bool
    isEqCond axEnv lv axI axJ invert = \case
      ECmp _ op0 lhs rhs
        | (matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ)
            || (matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI) ->
            case (if invert then invertOp op0 else op0) of
              CEq -> True
              _ -> False
      _ -> False

    matchTriCond :: IM.IntMap Int -> Int -> Int -> Int -> Bool -> RawExpr Bool -> Maybe (Bool, DiagMode)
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

    -- Match exact diagonal (i == j) or banded (abs(i - j) <= bw or lo <= j - i <= hi).
    matchBandMask :: forall a. (TensorScalar a) => IM.IntMap Int -> Int -> Int -> Int -> Int -> RawExpr a -> Maybe (Int, Int)
    matchBandMask axEnv lv matN axI axJ = \case
      ELet _ v rhs x -> matchBandMask (extendAxEnv axEnv lv v rhs) lv matN axI axJ x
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

    matchBandCond :: IM.IntMap Int -> Int -> Int -> Int -> Int -> Bool -> RawExpr Bool -> Maybe (Int, Int)
    matchBandCond axEnv lv matN axI axJ invert cond
      | isEqCond axEnv lv axI axJ invert cond = Just (0, 0)
      | not invert = case cond of
          -- abs (i - j) <= bw  or  abs (j - i) < bw
          ECmp _ op0 (EUnOp _ UAbs (EBinOp _ BSub lhs rhs)) bwExpr
            | Just bw <- matchInt64Lit bwExpr,
              (matchAxisExpr axEnv lv lhs == Just axI && matchAxisExpr axEnv lv rhs == Just axJ)
                || (matchAxisExpr axEnv lv lhs == Just axJ && matchAxisExpr axEnv lv rhs == Just axI) ->
                case op0 of
                  CLe | bw >= 0 && (2 * bw + 1) < matN -> Just (-bw, bw)
                  CLt | bw >= 1 && (2 * (bw - 1) + 1) < matN -> Just (-(bw - 1), bw - 1)
                  _ -> Nothing
          -- Conjunction: (j - i >= lo) && (j - i <= hi)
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

    -- Returns (Just lo, Nothing) for j - i >= lo, or (Nothing, Just hi) for j - i <= hi.
    matchHalfBand :: IM.IntMap Int -> Int -> Int -> Int -> RawExpr Bool -> Maybe (Maybe Int, Maybe Int)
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
                    -- i - j <= k  <=>  j - i >= -k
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

    extractAxisSpan :: forall sh. Int -> IxExpr sh -> Maybe [Int]
    extractAxisSpan lv = \case
      RIxVar v s | v == lv -> Just [0 .. length (sixFlatDims s) - 1]
      RIxFst p -> do
        spanP <- extractAxisSpan lv p
        case ixExprShape p of
          SIxProd sa _ -> Just (take (length (sixFlatDims sa)) spanP)
      RIxSnd p -> do
        spanP <- extractAxisSpan lv p
        case ixExprShape p of
          SIxProd sa _ -> Just (drop (length (sixFlatDims sa)) spanP)
      RIxTag _ p -> extractAxisSpan lv p
      RIxUntag p -> extractAxisSpan lv p
      _ -> Nothing

    extractAxisCoord :: forall sh. Int -> IxExpr sh -> Maybe Int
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
-- Automatically decomposes disconnected weakly connected components (when no
-- shared inputs or cross-component same-domain horizontal fusion exists) into
-- independent sub-MILPs for zero-loss speedup on multi-output / independent DAGs.
solvePhase1Fusion ::
  ILPPhase1Config ->
  FusionGraph ->
  Either String Phase1Solution
solvePhase1Fusion cfg fg =
  case splitFusionGraphWCCs fg of
    [_] -> solvePhase1Single cfg 0 fg
    subFgs -> do
      sols <- goSub 0 subFgs
      pure $
        Phase1Solution
          { p1Clusters = concatMap p1Clusters sols,
            p1ClusterWork = IM.unions (map p1ClusterWork sols),
            p1Layouts = Map.unions (map p1Layouts sols),
            p1LayoutDims = Map.unions (map p1LayoutDims sols),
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
  where
    goSub _ [] = pure []
    goSub cidBase (sfg : rest) = do
      sol <- solvePhase1Single cfg cidBase sfg
      more <- goSub (cidBase + length (p1Clusters sol)) rest
      pure (sol : more)

-- | Partition a 'FusionGraph' into independent weakly connected components,
-- merging any components that share an effectful node or a same-domain
-- horizontally-fusible node so decomposition has strictly zero optimality loss.
splitFusionGraphWCCs :: FusionGraph -> [FusionGraph]
splitFusionGraphWCCs fg
  | IM.size (fgNodes fg) <= 12 = [fg]
  | otherwise =
      let allIds = IM.keys (fgNodes fg)
          baseAdj =
            foldl'
              (\m e -> IM.insertWith (++) (fgeSrc e) [fgeDst e] (IM.insertWith (++) (fgeDst e) [fgeSrc e] m))
              IM.empty
              (fgEdges fg)
          -- Also link effectful nodes so effect ordering stays within one component
          effIds = [fgnId n | n <- IM.elems (fgNodes fg), fgnIsEffectful n]
          adjWithEff =
            foldl'
              (\m (a, b) -> IM.insertWith (++) a [b] (IM.insertWith (++) b [a] m))
              baseAdj
              (zip effIds (drop 1 effIds))
          bfs vis [] = ([], vis)
          bfs vis (q : qs)
            | IS.member q vis = bfs vis qs
            | otherwise =
                let vis' = IS.insert q vis
                    nbrs = [y | y <- IM.findWithDefault [] q adjWithEff, not (IS.member y vis')]
                    (r, vis'') = bfs vis' (qs <> nbrs)
                 in (q : r, vis'')
          collect _ [] = []
          collect vis (u : us)
            | IS.member u vis = collect vis us
            | otherwise =
                let (comp, vis') = bfs vis [u]
                 in sort comp : collect vis' us
          rawComps = collect IS.empty allIds
       in if length rawComps <= 1
            then [fg]
            else
              [ let cSet = IS.fromList comp
                    subNodes = IM.filterWithKey (\k _ -> IS.member k cSet) (fgNodes fg)
                    subEdges = [e | e <- fgEdges fg, IS.member (fgeSrc e) cSet && IS.member (fgeDst e) cSet]
                    subRoots = IS.intersection (fgRootIds fg) cSet
                    primRoot = case IS.toList subRoots of
                      (r : _) -> r
                      [] -> case reverse comp of (x : _) -> x; [] -> 0
                 in fg
                      { fgNodes = subNodes,
                        fgEdges = subEdges,
                        fgRootId = primRoot,
                        fgRootIds = subRoots
                      }
                | comp <- rawComps
              ]

data Phase1Decoded = Phase1Decoded
  { pdExec :: !(Int -> Bool),
    pdManifest :: !(Int -> Bool),
    pdInlined :: !(Int -> Int -> Bool),
    pdClusterFused :: !(Int -> Int -> Bool),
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
        case [v | e <- IM.findWithDefault [] u outAdjAll, let v = fgeDst e, Set.member (u, v) greedyFusedEdges] of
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
      numFused = Set.size greedyFusedEdges
      decoded =
        Phase1Decoded
          { pdExec = isExec,
            pdManifest = isMan,
            pdInlined = \u _ -> IS.member u greedyInlinedViews,
            pdClusterFused = \u v -> Set.member (u, v) greedyFusedEdges || Set.member (v, u) greedyFusedEdges,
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
solvePhase1Single cfg cidBase fg = do
  let (vars, prob) = runMILPBuilderWith HighsMinimize (buildPhase1MILP cfg fg)
  sol <- solveMILP (p1SolverConfig cfg) prob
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
      chosenLayoutsList =
        [ (fgnDigest n, fgnDims n, lay)
          | n <- IM.elems (fgNodes fg),
            let nid = fgnId n,
            let layOpts = IM.findWithDefault [] nid (pvLayout vars),
            Just lay <- [pickChosen layOpts],
            not (layoutIsRowMajor (length (fgnDims n)) lay) || isJust (fgnLayoutHint n)
        ]
      decoded =
        Phase1Decoded
          { pdExec = \nid -> varBool sol (pvExec vars IM.! nid),
            pdManifest = \nid -> varBool sol (pvM vars IM.! nid),
            pdInlined = \u v -> maybe False (varBool sol) (Map.lookup (u, v) (pvR vars)),
            pdClusterFused = \u v ->
              maybe False (not . varBool sol) (Map.lookup (u, v) (pvX vars))
                || maybe False (not . varBool sol) (Map.lookup (v, u) (pvX vars))
                || maybe False (not . varBool sol) (Map.lookup (u, v) (pvH vars))
                || maybe False (not . varBool sol) (Map.lookup (v, u) (pvH vars)),
            pdPi = \nid -> varValue sol (pvPi vars IM.! nid),
            pdEvalMult = \nid -> varValue sol (pvEval vars IM.! nid),
            pdChosenTree = chosenContractCtc,
            pdChosenLayoutsList = chosenLayoutsList,
            pdNumInlined = length [() | v <- Map.elems (pvR vars), varBool sol v],
            pdNumFused =
              length [() | v <- Map.elems (pvX vars), not (varBool sol v)]
                + length [() | v <- Map.elems (pvH vars), not (varBool sol v)],
            pdObjective = msObjective sol,
            pdSolveTimeMs = msSolveTimeMs sol,
            pdMipGap = msMipGap sol,
            pdNumCols = msNumCols sol,
            pdNumRows = msNumRows sol,
            pdIsOptimal = msStatus sol == HighsOptimal
          }
  decodePhase1Solution cfg cidBase fg decoded

decodePhase1Solution ::
  ILPPhase1Config ->
  Int ->
  FusionGraph ->
  Phase1Decoded ->
  Either String Phase1Solution
decodePhase1Solution cfg cidBase fg dec = do
  let hwCm = costModelFromHardware (p1HardwareProfile cfg)
      chosenContractCtc = pdChosenTree dec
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
      (clusters, clusterWorkMap) = reconstructClusters cfg cidBase fg dec chosenContractCtc nodeFlops
      written = Set.fromList [d | cl <- clusters, (d, _, _) <- clusterManifestOutputs cl]
      needed = Set.unions [clusterDeps (fgAliases fg) cl | cl <- clusters]
      missing = Set.difference needed written
      chosenLayoutsList =
        [ (d, ds, l)
          | (d, ds, l) <- pdChosenLayoutsList dec,
            Set.member d written
        ]
      chosenLayouts = Map.fromList [(d, l) | (d, _, l) <- chosenLayoutsList]
      chosenDims = Map.fromList [(d, ds) | (d, ds, _) <- chosenLayoutsList]
      resolveAlias0 d =
        case Map.lookup d (fgAliases fg) of
          Just d' | d' /= d -> resolveAlias0 d'
          _ -> d
      customCanonicalElems d =
        let d' = resolveAlias0 d
         in case (Map.lookup d' chosenLayouts, Map.lookup d' chosenDims) of
              (Just lay, Just ds) | not (layoutIsRowMajor (length ds) lay) -> Just (product ds)
              _ -> Nothing
      argsStageBytes :: IM.IntMap SomeKernelArgPrologue -> Int -> HNodeArgs specs -> Int
      argsStageBytes _ _ HNNil = 0
      argsStageBytes argProls idx (HNCons (argN :: RawNode sh b) rest) =
        let b =
              if IM.member idx argProls
                then 0
                else maybe 0 (\nEl -> align64 (nEl * sizeOf (undefined :: b))) (customCanonicalElems (rawNodeDigest argN))
         in b + argsStageBytes argProls (idx + 1) rest
      patchKernelPrimScratch = \case
        ClusterKernelPrim cid callD call outs argProls baseExtra ->
          let outB = sum [maybe 0 (\outN -> align64 (outN * eb)) (customCanonicalElems d) | (d, _, eb) <- outs]
              inB = argsStageBytes argProls 0 (kcArgs call)
           in ClusterKernelPrim cid callD call outs argProls (baseExtra + outB + inB)
        cl -> cl
      clustersPatched = map patchKernelPrimScratch clusters
      estTotalFlops = sum (map nodeFlops (IM.elems (fgNodes fg)))
      physBytesOf n =
        let d = fgnDigest n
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
                fused = pdClusterFused dec (fgeSrc e) (fgeDst e)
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
      isManifest = pdManifest dec
      isInlined = pdInlined dec
      isClusterFused = pdClusterFused dec
      piOf = pdPi dec

      -- Group executed nodes by domain and partition into connected components
      -- of fused edges (x == 0 or h == 0), then order by continuous cluster rank pi.
      byDom =
        Map.fromListWith
          (++)
          [ (fgnDomain (nodeMap IM.! nid), [nid])
            | nid <- executedIds
          ]

      rawGroups :: [(Double, [Int])]
      rawGroups =
        sortOn (\(p, c) -> (p, c)) $
          concat
            [ [ (minimum (map piOf comp), sort comp)
                | comp <- splitComponents (sort grp)
              ]
              | grp <- Map.elems byDom
            ]

      splitComponents :: [Int] -> [[Int]]
      splitComponents [] = []
      splitComponents xs =
        let xSet = IS.fromList xs
            -- Singleton kinds never merge with others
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
                  isClusterFused u v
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
                   in comp : go vis' us
         in singles <> go IS.empty mergeable

      -- Global fresh variable counter starting well above any IR variable ID
      freshStart = fgMaxVarId fg + 1000
      aliases = fgAliases fg

      -- Map each digest -> FGNode for inline substitution
      digestMap = Map.fromList [(fgnDigest n, n) | n <- IM.elems nodeMap]

      resolveAliasDig d =
        case Map.lookup d aliases of
          Just d' | d' /= d -> resolveAliasDig d'
          _ -> d

      lookupByDigest d = Map.lookup (resolveAliasDig d) digestMap

      -- State monad for fresh variable allocation while building clusters
      buildAll :: State Int ([FusedCluster], IM.IntMap Double)
      buildAll = do
        pairs <-
          mapM
            ( \(cid, (_, comp)) -> do
                cl <- buildCluster cid comp
                let work = max 1.0 (sum [nodeFlops (nodeMap IM.! nid) | nid <- comp])
                pure (cl, (cid, work))
            )
            (zip [cidBase ..] rawGroups)
        pure (map fst pairs, IM.fromList (map snd pairs))

      freshVar :: State Int Int
      freshVar = do
        v <- gets id
        modify' (+ 1)
        pure v

      -- Rewrite an expression inside consumer `dstId`:
      --   * First: if `isInlined u dstId`, ALWAYS pull-inline `u` at `ix'`
      --     (even if `u` also happens to live in the same cluster via another path!).
      --   * Second: if `u` is in the SAME cluster (`regMap`), AND we are at top-level
      --     of `mLoopVar` with a direct 1-to-1 access `ixIsSimpleVar lv ix'`,
      --     replace `EIndex u ix'` with `EScalarVar sVar` (register fusion!).
      rewriteExpr ::
        forall b.
        Int ->
        Maybe Int -> -- active 1-to-1 cluster loop variable (Nothing inside EReduce/ST/Affine)
        IM.IntMap Int -> -- nodeId -> scalarVarId for already-computed cluster bindings
        RawExpr b ->
        State Int (RawExpr b)
      rewriteExpr dstId mLoopVar regMap = go mLoopVar
        where
          go :: forall c. Maybe Int -> RawExpr c -> State Int (RawExpr c)
          go mLV = \case
            e@(ELit {}) -> pure e
            e@(EScalarVar {}) -> pure e
            EOrd _ ix -> mkOrd <$> goIx mLV ix
            e@(EShapeSize {}) -> pure e
            EUnOp _ op x -> mkUnOp op <$> go mLV x
            EBinOp _ op x y -> mkBinOp op <$> go mLV x <*> go mLV y
            ECmp _ op x y -> mkCmp op <$> go mLV x <*> go mLV y
            ESelect _ c t f -> mkSelect <$> go mLV c <*> go mLV t <*> go mLV f
            EIf _ c t f -> mkIf <$> go mLV c <*> go mLV t <*> go mLV f
            ELet _ v rhs body -> mkLet v <$> go mLV rhs <*> go mLV body
            ECast _ x -> mkCast <$> go mLV x
            ERealPart _ x -> mkRealPart <$> go mLV x
            EImagPart _ x -> mkImagPart <$> go mLV x
            EMkComplex _ r i -> mkMkComplex <$> go mLV r <*> go mLV i
            EIndex _ (rawN :: RawNode j c) ix -> do
              ix' <- goIx mLV ix
              let dig = resolveAliasDig (rawNodeDigest rawN)
              case lookupByDigest dig of
                Nothing -> pure (mkIndex rawN ix')
                Just srcN ->
                  let srcId = fgnId srcN
                   in case (IM.lookup srcId regMap, mLV) of
                        (Just sVar, Just lv)
                          | (case rawNodeShape rawN of SIxUnit -> True; _ -> False) || ixIsSimpleVar lv ix' ->
                              -- Vertical/diagonal register fusion takes priority over pull-inlining!
                              pure (mkScalarVar sVar (Text.pack ("fused_" <> show srcId)))
                        _ ->
                          if isInlined srcId dstId
                            then inlineNodeAt mLV srcN ix'
                            else pure (mkIndex rawN ix')
            EReduce _ m s v body -> mkReduce m s v <$> go Nothing body
            EScalarPrim _ spec args -> mkScalarPrim spec <$> goHArgs mLV args
            EAnnotate _ attrs e -> mkAnnotateExpr attrs <$> go mLV e
            e@(EReadSTRef {}) -> pure e
            EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIx mLV ix
            ERunSTScalar _ (STProgram stms res) -> do
              stms' <- mapM goST stms
              res' <- go Nothing res
              pure (mkRunSTScalar (STProgram stms' res'))
            EGuardedAffine _ aff ix dv body -> do
              ix' <- goIx mLV ix
              body' <- go Nothing body
              pure (mkGuardedAffine aff ix' dv body')

          goHArgs :: Maybe Int -> HExprArgs ts -> State Int (HExprArgs ts)
          goHArgs _ HANil = pure HANil
          goHArgs mLV (HACons e rest) = HACons <$> go mLV e <*> goHArgs mLV rest

          goIx :: forall k. Maybe Int -> IxExpr k -> State Int (IxExpr k)
          goIx mLV = \case
            RIxPair a b -> RIxPair <$> goIx mLV a <*> goIx mLV b
            RIxFst p -> RIxFst <$> goIx mLV p
            RIxSnd p -> RIxSnd <$> goIx mLV p
            RIxInL sb a -> RIxInL sb <$> goIx mLV a
            RIxInR sa b -> RIxInR sa <$> goIx mLV b
            RIxTag p a -> RIxTag p <$> goIx mLV a
            RIxUntag a -> RIxUntag <$> goIx mLV a
            RIxApplyIso iso a -> RIxApplyIso iso <$> goIx mLV a
            RIxApplyPrism pr a -> RIxApplyPrism pr <$> goIx mLV a
            RIxFromOrd s e -> RIxFromOrd s <$> go mLV e
            other -> pure other

          goSlice :: forall c. STMTabSlice c -> State Int (STMTabSlice c)
          goSlice s =
            STMTabSlice (smsTabId s)
              <$> go Nothing (smsRowOff s)
              <*> go Nothing (smsColOff s)
              <*> go Nothing (smsRows s)
              <*> go Nothing (smsCols s)
              <*> go Nothing (smsRowStride s)
              <*> pure (smsOp s)

          goST :: STStmt -> State Int STStmt
          goST = \case
            STNewRef r e -> STNewRef r <$> go Nothing e
            STWriteRef r e -> STWriteRef r <$> go Nothing e
            s@(STNewMTab {}) -> pure s
            STWriteMTab t s ix e -> STWriteMTab t s <$> goIx Nothing ix <*> go Nothing e
            STAtomicAddMTab t s ix e -> STAtomicAddMTab t s <$> goIx Nothing ix <*> go Nothing e
            STFor s v body -> STFor s v <$> mapM goST body
            STWhile c body -> STWhile <$> go Nothing c <*> mapM goST body
            STWhen c body -> STWhen <$> go Nothing c <*> mapM goST body
            STParFor s v body -> STParFor s v <$> mapM goST body
            STReduce m s v body rid -> STReduce m s v <$> go Nothing body <*> pure rid
            STContractUpdate sr mode sA sB sC tri ->
              STContractUpdate sr mode <$> goSlice sA <*> goSlice sB <*> goSlice sC <*> pure tri

          -- Inline node `srcN` evaluated at index `ix'` (with recursive transitive inlining!)
          inlineNodeAt :: forall j c. (TensorScalar c) => Maybe Int -> FGNode -> IxExpr j -> State Int (RawExpr c)
          inlineNodeAt mLV srcN ix' =
            case fgnRaw srcN of
              SomeRawNode (rawSrc :: RawNode k d) ->
                case eqT @c @d of
                  Nothing -> error "reconstructClusters: scalar type mismatch during inlining"
                  Just Refl ->
                    case rawSrc of
                      NFor _ sh v body ->
                        case eqSIx (ixExprShape ix') sh of
                          Just Refl -> do
                            substBody <- substIxVarWithFresh v ix' body
                            rewriteExpr (fgnId srcN) mLV regMap substBody
                          Nothing -> do
                            substBody <- substIxVarWithFresh v (RIxFromOrd sh (mkOrd ix')) body
                            rewriteExpr (fgnId srcN) mLV regMap substBody
                      NReindex _ morph inner ->
                        case morph of
                          MorphIso iso ->
                            case eqSIx (ixExprShape ix') (rawNodeShape rawSrc) of
                              Just Refl ->
                                rewriteExpr (fgnId srcN) mLV regMap (mkIndex inner (RIxApplyIso iso ix'))
                              Nothing ->
                                let ixCast = RIxFromOrd (rawNodeShape rawSrc) (mkOrd ix')
                                 in rewriteExpr (fgnId srcN) mLV regMap (mkIndex inner (RIxApplyIso iso ixCast))
                          MorphPrism pr ->
                            case eqSIx (ixExprShape ix') (rawNodeShape rawSrc) of
                              Just Refl ->
                                rewriteExpr (fgnId srcN) mLV regMap (mkIndex inner (RIxApplyPrism pr ix'))
                              Nothing ->
                                let ixCast = RIxFromOrd (rawNodeShape rawSrc) (mkOrd ix')
                                 in rewriteExpr (fgnId srcN) mLV regMap (mkIndex inner (RIxApplyPrism pr ixCast))
                          MorphAffine aff -> do
                            dv <- freshVar
                            let dstSh = rawNodeShape inner
                                innerIdxExpr = mkIndex inner (RIxVar dv dstSh)
                            innerRewritten <- rewriteExpr (fgnId srcN) Nothing IM.empty innerIdxExpr
                            case eqSIx (ixExprShape ix') (rawNodeShape rawSrc) of
                              Just Refl ->
                                pure (mkGuardedAffine aff ix' dv innerRewritten)
                              Nothing ->
                                let ixCast = RIxFromOrd (rawNodeShape rawSrc) (mkOrd ix')
                                 in pure (mkGuardedAffine aff ixCast dv innerRewritten)
                      _ ->
                        case eqSIx (ixExprShape ix') (rawNodeShape rawSrc) of
                          Just Refl -> pure (mkIndex rawSrc ix')
                          Nothing -> pure (mkIndex rawSrc (RIxFromOrd (rawNodeShape rawSrc) (mkOrd ix')))

      -- Convert a single NFor or NReindex node into a ClusterBinding inside a loop
      -- parameterized by (loopShape, loopVar)
      buildBinding ::
        forall dom.
        SIx dom ->
        Int ->
        IM.IntMap Int ->
        Int ->
        State Int (SomeClusterBinding, IM.IntMap Int)
      buildBinding loopSh loopVar regMap nid = do
        let n = nodeMap IM.! nid
        sVar <- freshVar
        let regMap' = IM.insert nid sVar regMap
            man = isManifest nid
            nEl = fgnNumElems n
            eB = fgnElemBytes n
            dig = fgnDigest n
            ixV = RIxVar loopVar loopSh
        case fgnRaw n of
          SomeRawNode (NFor _ sh v body) -> do
            bodyAtLoop <- case eqSIx loopSh sh of
              Just Refl -> substIxVarWithFresh v ixV body
              Nothing -> substIxVarWithFresh v (RIxFromOrd sh (mkOrd ixV)) body
            body' <- rewriteExpr nid (Just loopVar) regMap bodyAtLoop
            curV <- gets id
            let bodyCSE = cseRawExprShallowAbove (curV + 10000) body'
            pure (SomeClusterBinding dig sVar man nEl eB bodyCSE, regMap')
          SomeRawNode (NReindex _ morph inner) -> do
            expr' <- case morph of
              MorphIso iso ->
                let rawExpr = case eqSIx loopSh (rawNodeShape (mkReindexTmp morph inner)) of
                      Just Refl -> mkIndex inner (RIxApplyIso iso ixV)
                      Nothing -> mkIndex inner (RIxApplyIso iso (RIxFromOrd (rawNodeShape (mkReindexTmp morph inner)) (mkOrd ixV)))
                 in rewriteExpr nid (Just loopVar) regMap rawExpr
              MorphPrism pr ->
                let rawExpr = case eqSIx loopSh (rawNodeShape (mkReindexTmp morph inner)) of
                      Just Refl -> mkIndex inner (RIxApplyPrism pr ixV)
                      Nothing -> mkIndex inner (RIxApplyPrism pr (RIxFromOrd (rawNodeShape (mkReindexTmp morph inner)) (mkOrd ixV)))
                 in rewriteExpr nid (Just loopVar) regMap rawExpr
              MorphAffine aff -> do
                dv <- freshVar
                let ixArg = case eqSIx loopSh (rawNodeShape (mkReindexTmp morph inner)) of
                      Just Refl -> ixV
                      Nothing -> RIxFromOrd (rawNodeShape (mkReindexTmp morph inner)) (mkOrd ixV)
                innerE <- rewriteExpr nid Nothing regMap (mkIndex inner (RIxVar dv (rawNodeShape inner)))
                pure (mkGuardedAffine aff ixArg dv innerE)
            curV <- gets id
            let exprCSE = cseRawExprShallowAbove (curV + 10000) expr'
            pure (SomeClusterBinding dig sVar man nEl eB exprCSE, regMap')
          _ -> error "reconstructClusters.buildBinding: unexpected non-For/Reindex node"
        where
          mkReindexTmp :: (TensorScalar c) => IxMorph p q -> RawNode q c -> RawNode p c
          mkReindexTmp m inn = case fgnRaw (nodeMap IM.! nid) of
            SomeRawNode _ -> NReindex (fgnDigest (nodeMap IM.! nid)) m inn

      buildBindingsSeq ::
        forall dom.
        SIx dom ->
        Int ->
        IM.IntMap Int ->
        [Int] ->
        State Int ([SomeClusterBinding], IM.IntMap Int)
      buildBindingsSeq _ _ regMap [] = pure ([], regMap)
      buildBindingsSeq loopSh loopVar regMap (nid : rest) = do
        (b, reg1) <- buildBinding loopSh loopVar regMap nid
        (bs, reg2) <- buildBindingsSeq loopSh loopVar reg1 rest
        pure (b : bs, reg2)

      -- Build a single FusedCluster from a sorted list of node IDs in the component
      buildCluster :: Int -> [Int] -> State Int FusedCluster
      buildCluster cid comp =
        let compNodes = map (nodeMap IM.!) comp
            anchors = filter (\n -> nodeAnchorClass (p1TargetCUDA cfg) n /= AnchorNone) compNodes
         in case anchors of
              -- Singleton non-anchor barriers
              [] ->
                case compNodes of
                  [n] | fgnKind n == NKRunAccum ->
                    case fgnRaw n of
                      SomeRawNode (NRunAccum _ cm sh (AccumProgram stms)) -> do
                        stms' <- mapM (rewriteAccStmt (fgnId n)) stms
                        pure (ClusterRunAccum cid (fgnDigest n) cm sh (fgnNumElems n) (fgnElemBytes n) (AccumProgram stms'))
                      _ -> error "buildCluster: expected NRunAccum"
                  [n] | fgnKind n == NKRunSTMulti ->
                    case fgnRaw n of
                      SomeRawNode (NRunSTOut _ call _) -> do
                        (stms', initsMap) <- rewriteSTProgram (fgnId n) (smcStmts call)
                        let outs = stMultiOutEntries (fgDimEnv fg) call
                            call' = call {smcStmts = stms'}
                        pure (ClusterRunSTMulti cid (smcDigest call) call' outs initsMap (fgnExtraScratch n))
                      _ -> error "buildCluster: expected NRunSTOut"
                  [n] | fgnKind n == NKKernelPrim ->
                    case fgnRaw n of
                      SomeRawNode (NKernelPrim _ call _) -> do
                        let outs = kernelOutEntries (fgDimEnv fg) call
                            inPlaceMap = kpInPlaceInitFrom (kcSpec call)
                            collectArgProls :: Int -> HNodeArgs specs -> State Int (IM.IntMap SomeKernelArgPrologue)
                            collectArgProls _ HNNil = pure IM.empty
                            collectArgProls idx (HNCons (argN :: RawNode sh b) rest) = do
                              restMap <- collectArgProls (idx + 1) rest
                              case (lookup idx inPlaceMap, lookupByDigest (rawNodeDigest argN)) of
                                (Just targetOutIdx, Just srcN)
                                  | isInlined (fgnId srcN) (fgnId n) -> do
                                      lv <- freshVar
                                      let sh = rawNodeShape argN
                                      e' <- rewriteExpr (fgnId n) Nothing IM.empty (mkIndex argN (RIxVar lv sh))
                                      pure (IM.insert idx (SomeKernelArgPrologue sh lv e' targetOutIdx) restMap)
                                _ -> pure restMap
                        argProls <- collectArgProls 0 (kcArgs call)
                        pure (ClusterKernelPrim cid (kcDigest call) call outs argProls (fgnExtraScratch n))
                      _ -> error "buildCluster: expected NKernelPrim"
                  [n] | fgnKind n == NKIterate ->
                    case fgnRaw n of
                      SomeRawNode (NIterate _ steps ctxs st diag initN stepBody) ->
                        pure (ClusterIterate cid (fgnDigest n) steps ctxs st diag initN stepBody (fgnNumElems n) (fgnElemBytes n) Nothing Nothing (fgnExtraScratch n))
                      _ -> error "buildCluster: expected NIterate"
                  (firstN : _) ->
                    -- Pure ClusterFor over shared domain!
                    case fgnShape firstN of
                      SomeSIx loopSh -> do
                        lv <- freshVar
                        (bs, _) <- buildBindingsSeq loopSh lv IM.empty comp
                        pure (ClusterFor cid loopSh (fgnNumElems firstN) lv bs)
                  [] -> error "buildCluster: empty component"
              -- Anchored clusters (ScanSeq, AssocScan, Scatter, Contract, RunST)
              (anc0 : _) ->
                case fgnKind anc0 of
                  NKScanSeq -> buildScanSeqCluster cid comp
                  NKAssocScan
                    | not (p1TargetCUDA cfg) && any (\a -> fgnKind a == NKScanSeq) anchors ->
                        buildScanSeqCluster cid comp
                    | not (p1TargetCUDA cfg) && length anchors > 1 ->
                        buildScanSeqCluster cid comp
                    | otherwise ->
                        buildAssocScanCluster cid anc0 comp
                  NKScatter -> buildScatterCluster cid comp
                  NKContract -> buildContractCluster cid anc0 comp
                  NKRunST -> buildRunSTCluster cid anc0 comp
                  _ -> error "buildCluster: unexpected anchor kind"

      rewriteAccStmt :: Int -> AccumStmt k b -> State Int (AccumStmt k b)
      rewriteAccStmt nid = \case
        AccumWrite ix e -> AccumWrite <$> rewriteIxOnly nid ix <*> rewriteExpr nid Nothing IM.empty e
        AccumParFor sh v body -> AccumParFor sh v <$> mapM (rewriteAccStmt nid) body
        AccumWhen c body -> AccumWhen <$> rewriteExpr nid Nothing IM.empty c <*> mapM (rewriteAccStmt nid) body

      rewriteIxOnly :: forall k. Int -> IxExpr k -> State Int (IxExpr k)
      rewriteIxOnly nid = \case
        RIxPair a b -> RIxPair <$> rewriteIxOnly nid a <*> rewriteIxOnly nid b
        RIxFst p -> RIxFst <$> rewriteIxOnly nid p
        RIxSnd p -> RIxSnd <$> rewriteIxOnly nid p
        RIxInL sb a -> RIxInL sb <$> rewriteIxOnly nid a
        RIxInR sa b -> RIxInR sa <$> rewriteIxOnly nid b
        RIxTag p a -> RIxTag p <$> rewriteIxOnly nid a
        RIxUntag a -> RIxUntag <$> rewriteIxOnly nid a
        RIxApplyIso iso a -> RIxApplyIso iso <$> rewriteIxOnly nid a
        RIxApplyPrism pr a -> RIxApplyPrism pr <$> rewriteIxOnly nid a
        RIxFromOrd s e -> RIxFromOrd s <$> rewriteExpr nid Nothing IM.empty e
        other -> pure other

      -- Split non-anchor nodes into (preNodes, postNodes) relative to anchor set using reachability
      splitPrePost :: [Int] -> [Int] -> ([Int], [Int])
      splitPrePost anchorIds comp =
        let reach = computeReachability fg
            ancSet = IS.fromList anchorIds
            isPost nid =
              any (\a -> IS.member nid (IM.findWithDefault IS.empty a reach)) anchorIds
            others = filter (`IS.notMember` ancSet) comp
            posts = filter isPost others
            pres = filter (not . isPost) others
         in (pres, posts)

      buildScanSeqCluster :: Int -> [Int] -> State Int FusedCluster
      buildScanSeqCluster cid comp =
        let firstN = nodeMap IM.! head' comp
         in case fgnShape firstN of
              SomeSIx loopSh -> do
                lv <- freshVar
                (steps, _) <- buildSeqSteps loopSh lv IM.empty comp
                pure (ClusterScanSeq cid loopSh (fgnNumElems firstN) lv steps)

      buildSeqSteps ::
        forall dom.
        SIx dom ->
        Int ->
        IM.IntMap Int ->
        [Int] ->
        State Int ([SeqScanStep], IM.IntMap Int)
      buildSeqSteps _ _ reg [] = pure ([], reg)
      buildSeqSteps loopSh lv reg (nid : rest) = do
        let n = nodeMap IM.! nid
        (step, reg1) <-
          if fgnKind n `elem` [NKScanSeq, NKAssocScan]
            then do
              sVar <- freshVar
              let reg' = IM.insert nid sVar reg
                  ixV = RIxVar lv loopSh
              op <- case fgnRaw n of
                SomeRawNode (NScan _ sh initE xs cv xv stepE) -> do
                  initE' <- rewriteExpr nid Nothing reg initE
                  let rawIn = case eqSIx loopSh sh of
                        Just Refl -> mkIndex xs ixV
                        Nothing -> mkIndex xs (RIxFromOrd sh (mkOrd ixV))
                  inE' <- rewriteExpr nid (Just lv) reg rawIn
                  stepE' <- rewriteExpr nid Nothing reg stepE
                  pure (SomeSeqScan (fgnDigest n) sVar (isManifest nid) (fgnNumElems n) (fgnElemBytes n) initE' inE' cv xv stepE')
                SomeRawNode (NAssocScan _ mon sh xs) -> do
                  let rawIn = case eqSIx loopSh sh of
                        Just Refl -> mkIndex xs ixV
                        Nothing -> mkIndex xs (RIxFromOrd sh (mkOrd ixV))
                  inE' <- rewriteExpr nid (Just lv) reg rawIn
                  pure (SomeSeqAssocScan (fgnDigest n) sVar (isManifest nid) (fgnNumElems n) (fgnElemBytes n) mon inE')
                _ -> error "buildSeqSteps: expected scan node"
              pure (SeqStepScan op, reg')
            else do
              (b, reg') <- buildBinding loopSh lv reg nid
              pure (SeqStepBind b, reg')
        (more, regFin) <- buildSeqSteps loopSh lv reg1 rest
        pure (step : more, regFin)

      buildAssocScanCluster :: Int -> FGNode -> [Int] -> State Int FusedCluster
      buildAssocScanCluster cid anc comp =
        let aid = fgnId anc
            (preIds, postIds) = splitPrePost [aid] comp
         in case fgnRaw anc of
              SomeRawNode (NAssocScan _ mon sh xs) -> do
                lv <- freshVar
                (preBs, reg1) <- buildBindingsSeq sh lv IM.empty preIds
                inE' <- rewriteExpr aid (Just lv) reg1 (mkIndex xs (RIxVar lv sh))
                sVar <- freshVar
                -- Only bind the scan's own result scalar var for postBs: preBs
                -- runs in Phase 1 while postBs runs in Phase 3 (separate kernel
                -- / parallel loop), so any preBs node referenced by postBs is
                -- guaranteed manifest (via constraint 7b) and read from memory!
                let reg2 = IM.singleton aid sVar
                (postBs, _) <- buildBindingsSeq sh lv reg2 postIds
                let preHasMan = any (\(SomeClusterBinding _ _ isM _ _ _) -> isM) preBs
                    extraScanB =
                      if p1TargetCUDA cfg
                        then fgnExtraScratch anc
                        else assocScanCPUScratchBytes preHasMan (monoidSpecAccBytes mon) (fgnNumElems anc)
                pure $
                  ClusterAssocScan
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

      buildScatterCluster :: Int -> [Int] -> State Int FusedCluster
      buildScatterCluster cid comp =
        let scatIds = [nid | nid <- comp, fgnKind (nodeMap IM.! nid) == NKScatter]
            preIds = filter (`notElem` scatIds) comp
            firstScat = nodeMap IM.! head' scatIds
         in case fgnShape firstScat of
              SomeSIx srcSh -> do
                lv <- freshVar
                (preBs, reg1) <- buildBindingsSeq srcSh lv IM.empty preIds
                scOps <- mapM (buildOneScatter srcSh lv reg1) scatIds
                pure (ClusterScatter cid srcSh (dkNumElems (fgnDomain firstScat)) lv preBs scOps)
        where
          buildOneScatter :: forall dom. SIx dom -> Int -> IM.IntMap Int -> Int -> State Int SomeScatterOp
          buildOneScatter srcSh lv reg nid = do
            let n = nodeMap IM.! nid
                ixV = RIxVar lv srcSh
            case fgnRaw n of
              SomeRawNode (NScatter _ cm dstSh sj v dstIx valE) -> do
                let replIx = case eqSIx srcSh sj of
                      Just Refl -> ixV
                      Nothing -> RIxFromOrd sj (mkOrd ixV)
                dstIxSubst <- substIxVarInIxWithFresh v replIx dstIx
                valSubst <- substIxVarWithFresh v replIx valE
                dstIx' <- rewriteIxOnly nid dstIxSubst
                valE' <- rewriteExpr nid (Just lv) reg valSubst
                pure (SomeScatterOp (fgnDigest n) cm dstSh (fgnNumElems n) (fgnElemBytes n) dstIx' valE')
              _ -> error "buildScatterCluster: expected NScatter"

      buildContractCluster :: Int -> FGNode -> [Int] -> State Int FusedCluster
      buildContractCluster cid anc comp =
        let aid = fgnId anc
            postIds = filter (/= aid) comp
         in case fgnRaw anc of
              SomeRawNode (NContract _ sr spec) -> do
                let (tree, extraScr) = case chosenContractCtc anc of
                      Just ctc -> (ctcTree ctc, ctcExtraScratch ctc)
                      Nothing -> case fgnContractTree anc of
                        Just t -> (t, fgnExtraScratch anc)
                        Nothing -> error "buildContractCluster: missing ContractionTree"
                prols <-
                  fmap IM.fromList $
                    fmap concat $
                      mapM
                        ( \(eid, ContractOperand opN _) ->
                            case lookupByDigest (rawNodeDigest opN) of
                              Just srcN
                                | isInlined (fgnId srcN) aid -> do
                                    lv <- freshVar
                                    let sh = rawNodeShape opN
                                    e' <- rewriteExpr aid Nothing IM.empty (mkIndex opN (RIxVar lv sh))
                                    pure [(eid, SomeLeafPrologue sh lv e')]
                              _ -> pure []
                        )
                        (zip [0 ..] (csOperands spec))
                lv <- freshVar
                sVar <- freshVar
                let reg1 = IM.singleton aid sVar
                (postBs, _) <- buildBindingsSeq (csOutShape spec) lv reg1 postIds
                pure $
                  ClusterContract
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

      buildRunSTCluster :: Int -> FGNode -> [Int] -> State Int FusedCluster
      buildRunSTCluster cid anc comp =
        let aid = fgnId anc
            postIds = filter (/= aid) comp
         in case fgnRaw anc of
              SomeRawNode (NRunST _ sh (STProgram stms resId) :: RawNode stSh stElem) -> do
                (stms', initsMap) <- rewriteSTProgram aid stms
                lv <- freshVar
                sVar <- freshVar
                let reg1 = IM.singleton aid sVar
                (postBs, _) <- buildBindingsSeq sh lv reg1 postIds
                pure $
                  ClusterRunST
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

      rewriteSTProgram :: Int -> [STStmt] -> State Int ([STStmt], IM.IntMap SomeSTInit)
      rewriteSTProgram aid stms = do
        pairs <- mapM go stms
        pure (map fst pairs, IM.unions (map snd pairs))
        where
          go = \case
            STNewRef r e -> do
              e' <- rewriteExpr aid Nothing IM.empty e
              pure (STNewRef r e', IM.empty)
            STWriteRef r e -> do
              e' <- rewriteExpr aid Nothing IM.empty e
              pure (STWriteRef r e', IM.empty)
            s@(STNewMTab tid mSh initN) ->
              case lookupByDigest (rawNodeDigest initN) of
                Just srcN
                  | isInlined (fgnId srcN) aid -> do
                      lv <- freshVar
                      e' <- rewriteExpr aid Nothing IM.empty (mkIndex initN (RIxVar lv mSh))
                      pure (s, IM.singleton tid (SomeSTInit mSh lv e'))
                _ -> pure (s, IM.empty)
            STWriteMTab t s ix e -> do
              ix' <- rewriteIxOnly aid ix
              e' <- rewriteExpr aid Nothing IM.empty e
              pure (STWriteMTab t s ix' e', IM.empty)
            STAtomicAddMTab t s ix e -> do
              ix' <- rewriteIxOnly aid ix
              e' <- rewriteExpr aid Nothing IM.empty e
              pure (STAtomicAddMTab t s ix' e', IM.empty)
            STFor s v body -> do
              (b', m) <- rewriteSTProgram aid body
              pure (STFor s v b', m)
            STWhile c body -> do
              c' <- rewriteExpr aid Nothing IM.empty c
              (b', m) <- rewriteSTProgram aid body
              pure (STWhile c' b', m)
            STWhen c body -> do
              c' <- rewriteExpr aid Nothing IM.empty c
              (b', m) <- rewriteSTProgram aid body
              pure (STWhen c' b', m)
            STParFor s v body -> do
              (b', m) <- rewriteSTProgram aid body
              pure (STParFor s v b', m)
            STReduce m s v body rid -> do
              body' <- rewriteExpr aid Nothing IM.empty body
              pure (STReduce m s v body' rid, IM.empty)
            STContractUpdate sr mode sA sB sC tri -> do
              let rwSl s =
                    STMTabSlice (smsTabId s)
                      <$> rewriteExpr aid Nothing IM.empty (smsRowOff s)
                      <*> rewriteExpr aid Nothing IM.empty (smsColOff s)
                      <*> rewriteExpr aid Nothing IM.empty (smsRows s)
                      <*> rewriteExpr aid Nothing IM.empty (smsCols s)
                      <*> rewriteExpr aid Nothing IM.empty (smsRowStride s)
                      <*> pure (smsOp s)
              sA' <- rwSl sA
              sB' <- rwSl sB
              sC' <- rwSl sC
              pure (STContractUpdate sr mode sA' sB' sC' tri, IM.empty)

      head' (x : _) = x
      head' [] = error "reconstructClusters: empty list"
   in fst (runState buildAll freshStart)
