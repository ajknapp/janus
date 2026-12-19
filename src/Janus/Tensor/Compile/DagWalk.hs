{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Kiselyov-style Lightweight Static Guarantee for universal DAG memoization
-- over @Janus.Tensor@ IR, plus modular Galois-transformer static analyses and
-- one-layer scope-aware traversal combinators:
--
-- 1. 'DagRec' / 'runMemoDag': an opaque rank-2 branded recursion capability
--    backed by 'MemoGT'. Step algebras CANNOT recurse directly on child
--    'RawNode's or 'RawExpr's without calling 'recNode' \/ 'recExpr', which
--    unconditionally memoize BOTH nodes and expressions by @(Digest, envKey)@.
-- 2. 'ExprSummary' & 'analyzeExprSummary'[Cached]: single-pass memoized Galois
--    analysis computing free vars, ST effects (including open 'EIndex' nodes,
--    'STContractUpdate', 'STAtomicAddMTab', and 'NIterate.stepBody'),
--    speculation safety, FLOPs, AST size, register pressure, external read
--    counts, transpose-swap and stencil-offset flags in ONE traversal.
-- 3. 'matchRootDisjointSlicesGalois': memoized 'AffineInterval' Galois
--    interpreter for root-slice DPS.
-- 4. One-layer generic child traversals ('traverseIxExprs', 'ScopeOps',
--    'traverseExprChildrenOps', 'traverseNodeChildrenOps',
--    'traverseSTStmtChildrenOps', 'traverseAccStmtChildrenOps') + sound
--    'withExtendedScope' \/ 'withSTBlockScope' eliminating duplicated
--    60-constructor boilerplate across @CSE@, @Fuse@, @Cluster@, and @ILP@.
module Janus.Tensor.Compile.DagWalk
  ( -- * Kiselyov-Branded Universal DAG Memoization Kernel
    DagRec,
    recNode,
    recExpr,
    recIx,
    DagFoldAlg (..),
    MemoTag (..),
    runMemoDagNode,
    runMemoDagExpr,
    runMemoDagIx,

    -- * Single-Pass Galois `ExprSummary` Analysis
    ExprSummary (..),
    ExprSummaryCache,
    emptyExprSummaryCache,
    STCostSummary (..),
    analyzeExprSummary,
    analyzeNodeSummary,
    analyzeIxSummary,
    analyzeExprSummaryCached,
    analyzeNodeSummaryCached,
    analyzeIxSummaryCached,
    analyzeSTProgramCost,
    estimateWhileIters,
    sixEvalSizeMaybe,
    sixEvalSizeDefault,
    unOpSpecSafe,
    binOpSpecSafe,
    unOpFlops,
    binOpFlops,
    ixHasSwap,
    ixHasStencilOffset,
    isoHasSwap,

    -- * Galois `AffineInterval` Disjoint-Slice Interpreter
    DisjointSlice (..),
    matchRootDisjointSlicesGalois,

    -- * Memoized Maximum Binder / Variable ID Query & Safe Scope Helpers
    maxBinderIdNode,
    maxBinderIdExpr,
    maxBinderIdSTStmts,
    withExtendedScope,
    withSTBlockScope,

    -- * Generic One-Layer IR Child Traversals
    traverseIxExprs,
    traverseHExprArgs,
    traverseHNodeArgs,
    traverseSTSliceExprs,
    ScopeOps (..),
    traverseExprChildrenOps,
    traverseNodeChildrenOps,
    traverseSTStmtChildrenOps,
    traverseAccStmtChildrenOps,
  )
where

import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.Algebra (TensorScalar)
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeLits (symbolVal)
import GHC.TypeNats (natVal)
import Janus.Tensor.Compile.Algebra.GaloisT
  ( GaloisId (..),
    MemoGT,
    evalMemoGT,
    memoGT,
    runMemoGTWith,
  )
import Janus.Tensor.Compile.Algebra.Lattice
  ( AffineForm (..),
    AffineInterval,
    Interval (IntClosed, IntEmpty, IntTop),
    Join (..),
    Lower (..),
    MaxPlus (..),
    aiAdd,
    aiAffine,
    aiConst,
    aiRefineEq,
    aiRefineGe,
    aiRefineGt,
    aiRefineLe,
    aiRefineLt,
    aiScale,
    aiSub,
    aiVar,
    intClosed,
    intDisjoint,
    intRange,
    mkAffineInterval,
  )
import Janus.Tensor.Custom (ScalarPrimSpec (..))
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder,
    Scope,
    VarRole (..),
    binderExt,
    binderId,
    extendScope,
    nameId,
    sinkScope,
    unsafeAdvanceScope,
    withDistinctExt,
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
    STTriMask (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    leviCivitaDimAttrKey,
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkContract,
    mkFor,
    mkGuardedAffine,
    mkIf,
    mkImagPart,
    mkIndex,
    mkIterate,
    mkKernelCall,
    mkKernelPrimOut,
    mkLet,
    mkMkComplex,
    mkOrd,
    mkRawIxPair,
    mkRawIxTag,
    mkReadMTab,
    mkRealPart,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTOut,
    mkRunSTScalar,
    mkSTMultiCall,
    mkScalarPrim,
    mkScan,
    mkScatter,
    mkSelect,
    mkUnOp,
    nodeIsClosed,
    rawExprDigest,
    rawIxDigest,
    rawIxShape,
    rawNodeDigest,
  )
import Janus.Tensor.Index (DimEnv, IxIso (..), SIx (..))
import Janus.Tensor.Types (lookupPrimAttr)

sixEvalSizeMaybe :: DimEnv -> SIx i -> Maybe Int
sixEvalSizeMaybe dEnv = \case
  SIxUnit -> Just 1
  SIxFin p -> Just (fromIntegral (natVal p))
  SIxDyn p -> Map.lookup (Text.pack (symbolVal p)) dEnv
  SIxProd a b -> (*) <$> sixEvalSizeMaybe dEnv a <*> sixEvalSizeMaybe dEnv b
  SIxSum a b -> (+) <$> sixEvalSizeMaybe dEnv a <*> sixEvalSizeMaybe dEnv b
  SIxTagged _ s -> sixEvalSizeMaybe dEnv s

sixEvalSizeDefault :: Int -> DimEnv -> SIx i -> Int
sixEvalSizeDefault def dEnv sh = fromMaybe def (sixEvalSizeMaybe dEnv sh)

--------------------------------------------------------------------------------
-- 1. Kiselyov-Branded Universal DAG Memoization (`DagRec`)
--------------------------------------------------------------------------------

-- | Opaque recursion handle branded by rank-2 phantom @s@. Unexported
-- constructor ensures step algebras can ONLY recurse through 'recNode',
-- 'recExpr', and 'recIx', which unconditionally memoize on @(Digest, envKey)@.
data DagRec s env res (m :: K.Type -> K.Type) = UnsafeDagRec
  { dagRecNode :: forall n i a. env -> RawNode n i a -> m res,
    dagRecExpr :: forall n a. env -> RawExpr n a -> m res,
    dagRecIx :: forall n i. env -> RawIx n i -> m res
  }

type role DagRec nominal representational nominal representational

recNode :: DagRec s env res m -> env -> RawNode n i a -> m res
recNode = dagRecNode
{-# INLINE recNode #-}

recExpr :: DagRec s env res m -> env -> RawExpr n a -> m res
recExpr = dagRecExpr
{-# INLINE recExpr #-}

recIx :: DagRec s env res m -> env -> RawIx n i -> m res
recIx = dagRecIx
{-# INLINE recIx #-}

-- | Non-recursive one-layer algebra over 'RawNode', 'RawExpr', and 'RawIx'.
data DagFoldAlg s env res m = DagFoldAlg
  { dfNode :: forall n i a. DagRec s env res m -> env -> RawNode n i a -> m res,
    dfExpr :: forall n a. DagRec s env res m -> env -> RawExpr n a -> m res,
    dfIx :: forall n i. DagRec s env res m -> env -> RawIx n i -> m res
  }

data MemoTag = TagNode | TagExpr | TagIx
  deriving stock (Eq, Ord, Show)

mkMemoRec ::
  forall s env envKey res m.
  (Ord envKey, Monad m) =>
  (env -> envKey) ->
  DagFoldAlg s env res (MemoGT (MemoTag, Digest, envKey) res m) ->
  DagRec s env res (MemoGT (MemoTag, Digest, envKey) res m)
mkMemoRec envKey alg = rec
  where
    rec :: DagRec s env res (MemoGT (MemoTag, Digest, envKey) res m)
    rec =
      UnsafeDagRec
        { dagRecNode = \env n ->
            memoGT (TagNode, rawNodeDigest n, envKey env) (dfNode alg rec env n),
          dagRecExpr = \env e ->
            memoGT (TagExpr, rawExprDigest e, envKey env) (dfExpr alg rec env e),
          dagRecIx = \env ix ->
            memoGT (TagIx, rawIxDigest ix, envKey env) (dfIx alg rec env ix)
        }

runMemoDagNode ::
  (Ord envKey, Monad m) =>
  (env -> envKey) ->
  (forall s. DagFoldAlg s env res (MemoGT (MemoTag, Digest, envKey) res m)) ->
  env ->
  RawNode n i a ->
  m res
runMemoDagNode envKey alg env root =
  evalMemoGT (recNode (mkMemoRec envKey alg) env root)

runMemoDagExpr ::
  (Ord envKey, Monad m) =>
  (env -> envKey) ->
  (forall s. DagFoldAlg s env res (MemoGT (MemoTag, Digest, envKey) res m)) ->
  env ->
  RawExpr n a ->
  m res
runMemoDagExpr envKey alg env root =
  evalMemoGT (recExpr (mkMemoRec envKey alg) env root)

runMemoDagIx ::
  (Ord envKey, Monad m) =>
  (env -> envKey) ->
  (forall s. DagFoldAlg s env res (MemoGT (MemoTag, Digest, envKey) res m)) ->
  env ->
  RawIx n i ->
  m res
runMemoDagIx envKey alg env root =
  evalMemoGT (recIx (mkMemoRec envKey alg) env root)

--------------------------------------------------------------------------------
-- 2. Single-Pass Galois `ExprSummary` Analysis
--------------------------------------------------------------------------------

-- | Product join-semilattice summarizing EVERY static property of a 'RawExpr'
-- / 'RawNode' in a single memoized pass:
--
-- * Free variable sets (@esFreeIx@, @esFreeSc@) and ST read sets (@esReadRefs@,
--   @esReadMTabs@)
-- * Effect & control flags (@esHasRunST@, @esHasReduce@, @esHasMemOrCtrl@,
--   @esUnsafeSpec@, @esHasExpensiveOp@, @esHasWhile@)
-- * Access pattern flags (@esHasSwap@, @esHasStencil@, @esExtReads@)
-- * Cost metrics (@esFlops@, @esTranscFlops@, @esAstSize@, @esRegPressure@)
data ExprSummary = ExprSummary
  { esFreeIx :: !IS.IntSet,
    esFreeSc :: !IS.IntSet,
    esReadRefs :: !IS.IntSet,
    esReadMTabs :: !IS.IntSet,
    esHasRunST :: !Bool,
    esHasReduce :: !Bool,
    esHasMemOrCtrl :: !Bool,
    esUnsafeSpec :: !Bool,
    esHasExpensiveOp :: !Bool,
    esHasWhile :: !Bool,
    esHasSwap :: !Bool,
    esHasStencil :: !Bool,
    esExtReads :: !(Map.Map Digest Int),
    esFlops :: !Double,
    esTranscFlops :: !Double,
    esAstSize :: !Int,
    esRegPressure :: !(MaxPlus Int)
  }
  deriving stock (Eq, Show)

-- | Join-semilattice over 'ExprSummary' (strictly associative, commutative,
-- idempotent, with 'lowerBound' identity). Sequential combination of distinct
-- subexpressions uses 'combineSummary'.
instance Join ExprSummary where
  a \/ b =
    ExprSummary
      { esFreeIx = IS.union (esFreeIx a) (esFreeIx b),
        esFreeSc = IS.union (esFreeSc a) (esFreeSc b),
        esReadRefs = IS.union (esReadRefs a) (esReadRefs b),
        esReadMTabs = IS.union (esReadMTabs a) (esReadMTabs b),
        esHasRunST = esHasRunST a || esHasRunST b,
        esHasReduce = esHasReduce a || esHasReduce b,
        esHasMemOrCtrl = esHasMemOrCtrl a || esHasMemOrCtrl b,
        esUnsafeSpec = esUnsafeSpec a || esUnsafeSpec b,
        esHasExpensiveOp = esHasExpensiveOp a || esHasExpensiveOp b,
        esHasWhile = esHasWhile a || esHasWhile b,
        esHasSwap = esHasSwap a || esHasSwap b,
        esHasStencil = esHasStencil a || esHasStencil b,
        esExtReads = Map.unionWith max (esExtReads a) (esExtReads b),
        esFlops = max (esFlops a) (esFlops b),
        esTranscFlops = max (esTranscFlops a) (esTranscFlops b),
        esAstSize = max (esAstSize a) (esAstSize b),
        esRegPressure = esRegPressure a \/ esRegPressure b
      }

instance Lower ExprSummary where
  lowerBound =
    ExprSummary
      { esFreeIx = IS.empty,
        esFreeSc = IS.empty,
        esReadRefs = IS.empty,
        esReadMTabs = IS.empty,
        esHasRunST = False,
        esHasReduce = False,
        esHasMemOrCtrl = False,
        esUnsafeSpec = False,
        esHasExpensiveOp = False,
        esHasWhile = False,
        esHasSwap = False,
        esHasStencil = False,
        esExtReads = Map.empty,
        esFlops = 0.0,
        esTranscFlops = 0.0,
        esAstSize = 0,
        esRegPressure = lowerBound
      }

-- | Combine two sibling subexpression summaries (additive FLOPs/AST/extReads,
-- Ershov register pressure, and join-semilattice effect/free-var union).
combineSummary :: ExprSummary -> ExprSummary -> ExprSummary
combineSummary a b =
  let rA = case esRegPressure a of NegInf -> 0; MaxPlus x -> x
      rB = case esRegPressure b of NegInf -> 0; MaxPlus x -> x
      rComb = if rA == rB then rA + 1 else max rA rB
   in ExprSummary
        { esFreeIx = IS.union (esFreeIx a) (esFreeIx b),
          esFreeSc = IS.union (esFreeSc a) (esFreeSc b),
          esReadRefs = IS.union (esReadRefs a) (esReadRefs b),
          esReadMTabs = IS.union (esReadMTabs a) (esReadMTabs b),
          esHasRunST = esHasRunST a || esHasRunST b,
          esHasReduce = esHasReduce a || esHasReduce b,
          esHasMemOrCtrl = esHasMemOrCtrl a || esHasMemOrCtrl b,
          esUnsafeSpec = esUnsafeSpec a || esUnsafeSpec b,
          esHasExpensiveOp = esHasExpensiveOp a || esHasExpensiveOp b,
          esHasWhile = esHasWhile a || esHasWhile b,
          esHasSwap = esHasSwap a || esHasSwap b,
          esHasStencil = esHasStencil a || esHasStencil b,
          esExtReads = Map.unionWith (+) (esExtReads a) (esExtReads b),
          esFlops = esFlops a + esFlops b,
          esTranscFlops = esTranscFlops a + esTranscFlops b,
          esAstSize = min 100000 (esAstSize a + esAstSize b),
          esRegPressure = MaxPlus rComb
        }

addCost :: Double -> Int -> Bool -> ExprSummary -> ExprSummary
addCost fl ast expOp s =
  s
    { esFlops = esFlops s + fl,
      esTranscFlops = esTranscFlops s + (if expOp then fl else 0.0),
      esAstSize = min 100000 (esAstSize s + ast),
      esHasExpensiveOp = esHasExpensiveOp s || expOp,
      esRegPressure = esRegPressure s \/ MaxPlus 1
    }

-- | Detect transpose/swap index patterns (single source of truth shared by
-- @ILP.Estimate@ and @ILP.LoopModel@).
ixHasSwap :: RawIx n k -> Bool
ixHasSwap = \case
  RIxApplyIso iso inner -> isoHasSwap iso || ixHasSwap inner
  RIxPair a b -> (ixMentionsSnd a && ixMentionsFst b) || ixHasSwap a || ixHasSwap b
  RIxFst p -> ixHasSwap p
  RIxSnd p -> ixHasSwap p
  RIxTag _ a -> ixHasSwap a
  RIxUntag a -> ixHasSwap a
  RIxApplyPrism _ a -> ixHasSwap a
  _ -> False
  where
    ixMentionsFst :: RawIx m k' -> Bool
    ixMentionsFst = \case
      RIxFst _ -> True
      RIxPair a b -> ixMentionsFst a || ixMentionsFst b
      RIxTag _ a -> ixMentionsFst a
      RIxUntag a -> ixMentionsFst a
      RIxApplyIso _ a -> ixMentionsFst a
      RIxApplyPrism _ a -> ixMentionsFst a
      _ -> False
    ixMentionsSnd :: RawIx m k' -> Bool
    ixMentionsSnd = \case
      RIxSnd _ -> True
      RIxPair a b -> ixMentionsSnd a || ixMentionsSnd b
      RIxTag _ a -> ixMentionsSnd a
      RIxUntag a -> ixMentionsSnd a
      RIxApplyIso _ a -> ixMentionsSnd a
      RIxApplyPrism _ a -> ixMentionsSnd a
      _ -> False

-- | Detect stencil / shifted-offset index patterns.
ixHasStencilOffset :: RawIx n k -> Bool
ixHasStencilOffset = \case
  RIxApplyIso (IsoShift {}) _ -> True
  RIxFromOrd _ _ -> True
  RIxPair a b -> ixHasStencilOffset a || ixHasStencilOffset b
  RIxFst p -> ixHasStencilOffset p
  RIxSnd p -> ixHasStencilOffset p
  RIxTag _ a -> ixHasStencilOffset a
  RIxUntag a -> ixHasStencilOffset a
  RIxApplyIso _ a -> ixHasStencilOffset a
  RIxApplyPrism _ a -> ixHasStencilOffset a
  _ -> False

isoHasSwap :: IxIso i j -> Bool
isoHasSwap = \case
  IsoSwap _ _ -> True
  IsoComp a b -> isoHasSwap a || isoHasSwap b
  IsoProd a b -> isoHasSwap a || isoHasSwap b
  IsoSum a b -> isoHasSwap a || isoHasSwap b
  _ -> False

unOpSpecSafe :: ScalarUnOp a -> Bool
unOpSpecSafe = \case
  UNeg -> True
  UAbs -> True
  USignum -> True
  UExp -> True
  USin -> True
  UCos -> True
  UTan -> True
  UAtan -> True
  USinh -> True
  UCosh -> True
  UTanh -> True
  UAsinh -> True
  UErf -> True
  UErfc -> True
  UExpm1 -> True
  UFloor -> True
  UCeil -> True
  UTrunc -> True
  URound -> True
  UConj -> True
  UNot -> True
  _ -> False

binOpSpecSafe :: ScalarBinOp a -> Bool
binOpSpecSafe = \case
  BAdd -> True
  BSub -> True
  BMul -> True
  BAnd -> True
  BOr -> True
  _ -> False

unOpFlops :: ScalarUnOp a -> (Double, Bool)
unOpFlops = \case
  UNeg -> (1.0, False)
  UAbs -> (1.0, False)
  USignum -> (2.0, False)
  UNot -> (1.0, False)
  UConj -> (1.0, False)
  UFloor -> (2.0, False)
  UCeil -> (2.0, False)
  UTrunc -> (2.0, False)
  URound -> (2.0, False)
  URecip -> (6.0, False)
  USqrt -> (8.0, False)
  URsqrt -> (6.0, False)
  UExp -> (20.0, True)
  UExpm1 -> (24.0, True)
  ULog -> (20.0, True)
  ULog1p -> (24.0, True)
  USin -> (22.0, True)
  UCos -> (22.0, True)
  UTan -> (28.0, True)
  UAsin -> (32.0, True)
  UAcos -> (32.0, True)
  UAtan -> (28.0, True)
  USinh -> (28.0, True)
  UCosh -> (28.0, True)
  UTanh -> (26.0, True)
  UAsinh -> (32.0, True)
  UAcosh -> (32.0, True)
  UAtanh -> (32.0, True)
  UErf -> (40.0, True)
  UErfc -> (40.0, True)
  UErfInv -> (48.0, True)
  ULGamma -> (64.0, True)
  UDigamma -> (64.0, True)
  UTrigamma -> (64.0, True)

binOpFlops :: ScalarBinOp a -> (Double, Bool)
binOpFlops = \case
  BAdd -> (1.0, False)
  BSub -> (1.0, False)
  BMul -> (1.0, False)
  BAnd -> (1.0, False)
  BOr -> (1.0, False)
  BDiv -> (8.0, False)
  BQuot -> (10.0, False)
  BRem -> (10.0, False)
  BFMod -> (24.0, True)
  BPow -> (28.0, True)

exprSummaryAlg ::
  DimEnv ->
  DagFoldAlg s () ExprSummary (MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId)
exprSummaryAlg dEnv =
  DagFoldAlg
    { dfIx = \rec () -> \case
        RIxVar v _ -> pure (lowerBound {esFreeIx = IS.singleton (nameId v), esAstSize = 1, esRegPressure = MaxPlus 1})
        RIxConst {} -> pure (lowerBound {esAstSize = 1, esRegPressure = MaxPlus 1})
        RIxPair a b -> combineSummary <$> recIx rec () a <*> recIx rec () b
        RIxFst p -> addCost 1.0 1 False <$> recIx rec () p
        RIxSnd p -> addCost 1.0 1 False <$> recIx rec () p
        RIxInL _ a -> addCost 1.0 1 False <$> recIx rec () a
        RIxInR _ b -> addCost 1.0 1 False <$> recIx rec () b
        RIxTag _ a -> recIx rec () a
        RIxUntag a -> recIx rec () a
        RIxApplyIso _ a -> addCost 2.0 1 False <$> recIx rec () a
        RIxApplyPrism _ a -> addCost 2.0 1 False <$> recIx rec () a
        RIxFromOrd _ e -> addCost 1.0 1 False <$> recExpr rec () e,
      dfExpr = \rec () -> \case
        ELit {} -> pure (lowerBound {esAstSize = 1, esRegPressure = MaxPlus 1})
        EScalarVar _ v _ -> pure (lowerBound {esFreeSc = IS.singleton (nameId v), esAstSize = 1, esRegPressure = MaxPlus 1})
        EOrd _ ix -> addCost 1.0 1 False <$> recIx rec () ix
        EShapeSize {} -> pure (lowerBound {esAstSize = 1, esRegPressure = MaxPlus 1})
        EUnOp _ op x -> do
          sx <- recExpr rec () x
          let (fl, ex) = unOpFlops op
          pure (addCost fl 1 ex sx {esUnsafeSpec = esUnsafeSpec sx || not (unOpSpecSafe op)})
        EBinOp _ op x y -> do
          sx <- recExpr rec () x
          sy <- recExpr rec () y
          let (fl, ex) = binOpFlops op
              sc = combineSummary sx sy
          pure (addCost fl 1 ex sc {esUnsafeSpec = esUnsafeSpec sc || not (binOpSpecSafe op)})
        ECmp _ _ x y -> addCost 1.0 1 False <$> (combineSummary <$> recExpr rec () x <*> recExpr rec () y)
        ESelect _ c t f -> do
          sc <- recExpr rec () c
          st <- recExpr rec () t
          sf <- recExpr rec () f
          pure (addCost 1.0 1 False (combineSummary sc (combineSummary st sf)))
        EIf _ c t f -> do
          sc <- recExpr rec () c
          st <- recExpr rec () t
          sf <- recExpr rec () f
          let comb = combineSummary sc (combineSummary st sf)
          pure (addCost 2.0 1 False comb {esHasMemOrCtrl = True})
        ELet _ b rhs body -> do
          sr <- recExpr rec () rhs
          sb <- recExpr rec () body
          let sb' = sb {esFreeSc = IS.delete (binderId b) (esFreeSc sb)}
          pure (addCost 0.0 1 False (combineSummary sr sb'))
        ECast _ x -> addCost 1.0 1 False <$> recExpr rec () x
        ERealPart _ x -> addCost 1.0 1 False <$> recExpr rec () x
        EImagPart _ x -> addCost 1.0 1 False <$> recExpr rec () x
        EMkComplex _ r im -> addCost 1.0 1 False <$> (combineSummary <$> recExpr rec () r <*> recExpr rec () im)
        EIndex _ nd ix -> do
          six' <- recIx rec () ix
          let base =
                six'
                  { esHasMemOrCtrl = True,
                    esHasSwap = esHasSwap six' || ixHasSwap ix,
                    esHasStencil = esHasStencil six' || ixHasStencilOffset ix,
                    esExtReads = Map.insertWith (+) (rawNodeDigest nd) 1 (esExtReads six')
                  }
          if nodeIsClosed nd
            then pure (addCost 1.0 1 False base)
            else do
              -- Open RawNode inside EIndex: capture its free vars, ST reads, and
              -- effect/spec-safety flags so CSE/Lift/dead-ELet never drop live
              -- binders or misclassify side-effecting open targets!
              snd' <- recNode rec () nd
              let merged =
                    base
                      { esFreeIx = IS.union (esFreeIx base) (esFreeIx snd'),
                        esFreeSc = IS.union (esFreeSc base) (esFreeSc snd'),
                        esReadRefs = IS.union (esReadRefs base) (esReadRefs snd'),
                        esReadMTabs = IS.union (esReadMTabs base) (esReadMTabs snd'),
                        esHasRunST = esHasRunST base || esHasRunST snd',
                        esHasReduce = esHasReduce base || esHasReduce snd',
                        esUnsafeSpec = esUnsafeSpec base || esUnsafeSpec snd',
                        esHasWhile = esHasWhile base || esHasWhile snd',
                        esHasExpensiveOp = esHasExpensiveOp base || esHasExpensiveOp snd'
                      }
              pure (addCost 1.0 1 False merged)
        EReduce _ _ sh b body -> do
          sb <- recExpr rec () body
          let n = max 1 (sixEvalSizeDefault 8 dEnv sh)
              sb' =
                sb
                  { esFreeIx = IS.delete (binderId b) (esFreeIx sb),
                    esHasReduce = True,
                    esHasMemOrCtrl = True,
                    esHasExpensiveOp = True,
                    esFlops = fromIntegral n * max 1.0 (esFlops sb + 1.0),
                    esTranscFlops = fromIntegral n * esTranscFlops sb,
                    esAstSize = min 100000 (esAstSize sb + 2)
                  }
          pure sb'
        EScalarPrim _ sp args -> do
          sa <- goHExprs rec args
          let isLC = case lookupPrimAttr leviCivitaDimAttrKey (spAttrs sp) of Just _ -> True; Nothing -> False
          pure (addCost (if isLC then 4.0 else 12.0) (if isLC then 2 else 4) False (if isLC then sa else sa {esUnsafeSpec = True}))
        EAnnotate _ _ x -> recExpr rec () x
        EReadSTRef _ r ->
          pure (lowerBound {esReadRefs = IS.singleton (nameId r), esHasMemOrCtrl = True, esAstSize = 1, esRegPressure = MaxPlus 1})
        EReadMTab _ t _ ix -> do
          six' <- recIx rec () ix
          pure (addCost 1.0 1 False six' {esReadMTabs = IS.insert (nameId t) (esReadMTabs six'), esHasMemOrCtrl = True})
        ERunSTScalar _ (STProgram stms (RawExprS resE)) -> do
          ss <- goSTStmts rec stms
          sr <- recExpr rec () resE
          let (locR, locM) = collectSTLocalIds stms
              c = combineSummary ss sr
              cClean =
                c
                  { esReadRefs = IS.difference (esReadRefs c) locR,
                    esReadMTabs = IS.difference (esReadMTabs c) locM,
                    esHasRunST = True,
                    esHasMemOrCtrl = True,
                    esUnsafeSpec = True
                  }
          pure (addCost 16.0 4 True cClean)
        EGuardedAffine _ _ ix b body -> do
          six' <- recIx rec () ix
          sb <- recExpr rec () body
          let sb' = sb {esFreeIx = IS.delete (binderId b) (esFreeIx sb)}
          pure (addCost 2.0 2 False (combineSummary six' sb') {esHasMemOrCtrl = True, esHasStencil = True}),
      dfNode = \rec () -> \case
        NInput {} -> pure lowerBound
        NFor _ _ b body -> do
          sb <- recExpr rec () body
          pure sb {esFreeIx = IS.delete (binderId b) (esFreeIx sb)}
        NReindex _ _ inner -> recNode rec () inner
        NScatter _ _ _ _ b dstIx valE -> do
          sd <- recIx rec () dstIx
          sv <- recExpr rec () valE
          let c = combineSummary sd sv
          pure c {esFreeIx = IS.delete (binderId b) (esFreeIx c)}
        NRunAccum _ _ _ (AccumProgram stms) -> goAccStmts rec stms
        NRunST _ _ (STProgram stms _) -> do
          s <- goSTStmts rec stms
          let (locR, locM) = collectSTLocalIds stms
          pure
            s
              { esReadRefs = IS.difference (esReadRefs s) locR,
                esReadMTabs = IS.difference (esReadMTabs s) locM,
                esHasRunST = True,
                esHasMemOrCtrl = True,
                esUnsafeSpec = True
              }
        NRunSTOut _ (STMultiCall _ stms _) _ -> do
          s <- goSTStmts rec stms
          let (locR, locM) = collectSTLocalIds stms
          pure
            s
              { esReadRefs = IS.difference (esReadRefs s) locR,
                esReadMTabs = IS.difference (esReadMTabs s) locM,
                esHasRunST = True,
                esHasMemOrCtrl = True,
                esUnsafeSpec = True
              }
        NScan _ _ initE xs bC bX stepE -> do
          si <- recExpr rec () initE
          sx <- recNode rec () xs
          ss <- recExpr rec () stepE
          let ss' = ss {esFreeSc = IS.delete (binderId bC) (IS.delete (binderId bX) (esFreeSc ss))}
          pure (combineSummary si (combineSummary sx ss'))
        NAssocScan _ _ _ xs -> recNode rec () xs
        NContract _ _ spec ->
          foldl' combineSummary lowerBound <$> mapM (\(ContractOperand n _) -> recNode rec () n) (csOperands spec)
        NKernelPrim _ call _ -> goHNodes rec (kcArgs call)
        NIterate _ _ ctxs _ _ initN stepBody -> do
          sCtx <- goHNodes rec ctxs
          sInit <- recNode rec () initN
          sBody <- recNode rec () stepBody
          pure (combineSummary sCtx (combineSummary sInit sBody))
        NAnnotate _ _ inner -> recNode rec () inner
    }
  where
    goHExprs ::
      DagRec s () ExprSummary (MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId) ->
      HExprArgs n ts ->
      MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId ExprSummary
    goHExprs _ HANil = pure lowerBound
    goHExprs rec (HACons e rest) = combineSummary <$> recExpr rec () e <*> goHExprs rec rest

    goHNodes ::
      DagRec s () ExprSummary (MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId) ->
      HNodeArgs n ts ->
      MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId ExprSummary
    goHNodes _ HNNil = pure lowerBound
    goHNodes rec (HNCons n rest) = combineSummary <$> recNode rec () n <*> goHNodes rec rest

    goAccStmts ::
      DagRec s () ExprSummary (MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId) ->
      [AccumStmt n i a] ->
      MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId ExprSummary
    goAccStmts rec = fmap (foldl' combineSummary lowerBound) . mapM goA
      where
        goA = \case
          AccumWrite ix e -> combineSummary <$> recIx rec () ix <*> recExpr rec () e
          AccumParFor _ b body -> do
            s <- goAccStmts rec body
            pure s {esFreeIx = IS.delete (binderId b) (esFreeIx s)}
          AccumWhen c body -> combineSummary <$> recExpr rec () c <*> goAccStmts rec body

    collectSTLocalIds :: forall m. [STStmt m] -> (IS.IntSet, IS.IntSet)
    collectSTLocalIds = foldl' step (IS.empty, IS.empty)
      where
        step :: forall m0. (IS.IntSet, IS.IntSet) -> STStmt m0 -> (IS.IntSet, IS.IntSet)
        step (!rs, !ms) = \case
          STNewRef r _ -> (IS.insert (nameId r) rs, ms)
          STNewMTab t _ _ -> (rs, IS.insert (nameId t) ms)
          STFor _ _ bd ->
            let (rs', ms') = collectSTLocalIds bd
             in (IS.union rs rs', IS.union ms ms')
          STParFor _ _ bd ->
            let (rs', ms') = collectSTLocalIds bd
             in (IS.union rs rs', IS.union ms ms')
          STWhile _ bd ->
            let (rs', ms') = collectSTLocalIds bd
             in (IS.union rs rs', IS.union ms ms')
          STWhen _ bd ->
            let (rs', ms') = collectSTLocalIds bd
             in (IS.union rs rs', IS.union ms ms')
          _ -> (rs, ms)

    goSTStmts ::
      DagRec s () ExprSummary (MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId) ->
      [STStmt n] ->
      MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId ExprSummary
    goSTStmts rec = fmap (foldl' combineSummary lowerBound) . mapM goS
      where
        goSlice :: STMTabSlice n a -> MemoGT (MemoTag, Digest, ()) ExprSummary GaloisId ExprSummary
        goSlice sl = do
          s <-
            foldl' combineSummary lowerBound
              <$> mapM (recExpr rec ()) [smsRowOff sl, smsColOff sl, smsRows sl, smsCols sl, smsRowStride sl]
          pure s {esReadMTabs = IS.insert (nameId (smsTabId sl)) (esReadMTabs s), esHasMemOrCtrl = True}
        goS = \case
          STNewRef _ e -> recExpr rec () e
          STWriteRef _ e -> recExpr rec () e
          STNewMTab _ _ n -> recNode rec () n
          STWriteMTab _ _ ix e -> combineSummary <$> recIx rec () ix <*> recExpr rec () e
          STAtomicAddMTab t _ ix e -> do
            s <- combineSummary <$> recIx rec () ix <*> recExpr rec () e
            pure s {esReadMTabs = IS.insert (nameId t) (esReadMTabs s), esHasMemOrCtrl = True}
          STFor sh b body -> do
            s <- goSTStmts rec body
            let n = fromIntegral (max 1 (sixEvalSizeDefault 8 dEnv sh)) :: Double
            pure s {esFreeIx = IS.delete (binderId b) (esFreeIx s), esFlops = n * esFlops s, esTranscFlops = n * esTranscFlops s}
          STWhile c body -> do
            sc <- recExpr rec () c
            sb <- goSTStmts rec body
            let iters = estimateWhileIters dEnv (resolveWhileCond c body)
                comb = combineSummary sc sb
                bodyFl = max 2.0 (esFlops sc + esFlops sb)
                bodyTr = esTranscFlops sc + esTranscFlops sb
            pure
              comb
                { esFlops = iters * bodyFl,
                  esTranscFlops = iters * bodyTr,
                  esAstSize = min 100000 (esAstSize comb + 2),
                  esHasExpensiveOp = True,
                  esHasWhile = True
                }
          STWhen c body -> combineSummary <$> recExpr rec () c <*> goSTStmts rec body
          STParFor sh b body -> do
            s <- goSTStmts rec body
            let n = fromIntegral (max 1 (sixEvalSizeDefault 8 dEnv sh)) :: Double
            pure s {esFreeIx = IS.delete (binderId b) (esFreeIx s), esFlops = n * esFlops s, esTranscFlops = n * esTranscFlops s}
          STReduce _ sh b body _ -> do
            sb <- recExpr rec () body
            let n = fromIntegral (max 1 (sixEvalSizeDefault 8 dEnv sh)) :: Double
            pure sb {esFreeIx = IS.delete (binderId b) (esFreeIx sb), esHasReduce = True, esFlops = n * max 1.0 (esFlops sb + 1.0), esTranscFlops = n * esTranscFlops sb}
          STContractUpdate _ _ sA sB sC triMask -> do
            a <- goSlice sA
            b <- goSlice sB
            c <- goSlice sC
            let mDim = max 1.0 (evalIntExprApprox dEnv IM.empty (smsRows sC))
                nDim = max 1.0 (evalIntExprApprox dEnv IM.empty (smsCols sC))
                kDim = max 1.0 (evalIntExprApprox dEnv IM.empty (smsCols sA))
                triF = if triMask == STTriNone then 1.0 else 0.5
                fl = max 64.0 (2.0 * triF * mDim * nDim * kDim)
            pure (addCost fl 4 True (combineSummary a (combineSummary b c)))

-- | Persistent cache for repeated 'analyzeExprSummaryCached' queries (e.g.,
-- across a whole CSE pass without re-walking shared sub-DAGs).
newtype ExprSummaryCache = ExprSummaryCache (Map.Map (MemoTag, Digest, ()) ExprSummary)

emptyExprSummaryCache :: ExprSummaryCache
emptyExprSummaryCache = ExprSummaryCache Map.empty
{-# INLINE emptyExprSummaryCache #-}

analyzeExprSummaryCached :: DimEnv -> ExprSummaryCache -> RawExpr n a -> (ExprSummary, ExprSummaryCache)
analyzeExprSummaryCached dEnv (ExprSummaryCache tbl) e =
  let (res, tbl') = runGaloisId (runMemoGTWith tbl (recExpr (mkMemoRec id (exprSummaryAlg dEnv)) () e))
   in (res, ExprSummaryCache tbl')

analyzeNodeSummaryCached :: DimEnv -> ExprSummaryCache -> RawNode n i a -> (ExprSummary, ExprSummaryCache)
analyzeNodeSummaryCached dEnv (ExprSummaryCache tbl) n =
  let (res, tbl') = runGaloisId (runMemoGTWith tbl (recNode (mkMemoRec id (exprSummaryAlg dEnv)) () n))
   in (res, ExprSummaryCache tbl')

analyzeIxSummaryCached :: DimEnv -> ExprSummaryCache -> RawIx n i -> (ExprSummary, ExprSummaryCache)
analyzeIxSummaryCached dEnv (ExprSummaryCache tbl) ix =
  let (res, tbl') = runGaloisId (runMemoGTWith tbl (recIx (mkMemoRec id (exprSummaryAlg dEnv)) () ix))
   in (res, ExprSummaryCache tbl')

analyzeExprSummary :: DimEnv -> RawExpr n a -> ExprSummary
analyzeExprSummary dEnv e = runGaloisId (runMemoDagExpr id (exprSummaryAlg dEnv) () e)

analyzeNodeSummary :: DimEnv -> RawNode n i a -> ExprSummary
analyzeNodeSummary dEnv n = runGaloisId (runMemoDagNode id (exprSummaryAlg dEnv) () n)

analyzeIxSummary :: DimEnv -> RawIx n i -> ExprSummary
analyzeIxSummary dEnv ix = runGaloisId (runMemoDagIx id (exprSummaryAlg dEnv) () ix)

-- | Memoized extraction of a static numeric constant from a scalar expression.
extractConstDouble :: forall m a. DimEnv -> IM.IntMap Double -> RawExpr m a -> Maybe Double
extractConstDouble dEnv scEnv e0 = fst (go Map.empty e0)
  where
    go :: forall b. Map.Map Digest (Maybe Double) -> RawExpr m b -> (Maybe Double, Map.Map Digest (Maybe Double))
    go !memo expr =
      let d = rawExprDigest expr
       in case Map.lookup d memo of
            Just hit -> (hit, memo)
            Nothing ->
              let (res, memo') = case expr of
                    EAnnotate _ _ x -> go memo x
                    ECast _ x -> go memo x
                    ELit _ (v :: b)
                      | Just Refl <- eqT @b @Int64 -> (Just (fromIntegral v), memo)
                      | Just Refl <- eqT @b @Int32 -> (Just (fromIntegral v), memo)
                      | Just Refl <- eqT @b @Double -> (Just v, memo)
                      | Just Refl <- eqT @b @Float -> (Just (realToFrac v), memo)
                      | otherwise -> (Nothing, memo)
                    EShapeSize _ sh -> (fromIntegral <$> sixEvalSizeMaybe dEnv sh, memo)
                    EScalarVar _ v _ -> (IM.lookup (nameId v) scEnv, memo)
                    EUnOp _ UNeg x -> let (r, m1) = go memo x in (negate <$> r, m1)
                    EBinOp _ BAdd x y ->
                      let (rx, m1) = go memo x
                          (ry, m2) = go m1 y
                       in ((+) <$> rx <*> ry, m2)
                    EBinOp _ BSub x y ->
                      let (rx, m1) = go memo x
                          (ry, m2) = go m1 y
                       in ((-) <$> rx <*> ry, m2)
                    EBinOp _ BMul x y ->
                      let (rx, m1) = go memo x
                          (ry, m2) = go m1 y
                       in ((*) <$> rx <*> ry, m2)
                    _ -> (Nothing, memo)
               in (res, Map.insert d res memo')

-- | Resolve the effective boolean loop condition of an 'STWhile'.
resolveWhileCond :: RawExpr n Bool -> [STStmt n] -> RawExpr n Bool
resolveWhileCond cond0 body =
  case unwrapRef cond0 of
    Nothing -> cond0
    Just rid ->
      case [e | STWriteRef r (e :: RawExpr n b) <- reverse body, nameId r == rid, Just Refl <- [eqT @b @Bool]] of
        (cNext : _) -> cNext
        [] -> cond0
  where
    unwrapRef :: RawExpr m Bool -> Maybe Int
    unwrapRef = \case
      EAnnotate _ _ x -> unwrapRef x
      EReadSTRef _ r -> Just (nameId r)
      _ -> Nothing

-- | Estimate expected trip count of an 'STWhile' loop by inspecting bounded
-- counter comparisons.
estimateWhileIters :: DimEnv -> RawExpr n Bool -> Double
estimateWhileIters dEnv cond0 =
  case extractBound IM.empty cond0 of
    (Just k, _, True) | k > 0.0 -> max 4.0 (min 2000.0 (0.25 * k))
    (Just k, _, False) | k > 0.0 -> max 4.0 (min 2000.0 (0.5 * k))
    _ -> 16.0
  where
    isSimpleCounter :: forall m b. RawExpr m b -> Bool
    isSimpleCounter = \case
      EAnnotate _ _ x -> isSimpleCounter x
      ECast _ x -> isSimpleCounter x
      EScalarVar {} -> True
      EReadSTRef {} -> True
      _ -> False

    extractBound :: IM.IntMap Double -> RawExpr m Bool -> (Maybe Double, Bool, Bool)
    extractBound scEnv = \case
      EAnnotate _ _ x -> extractBound scEnv x
      ELet _ b rhs body ->
        let scEnv' = case extractConstDouble dEnv scEnv rhs of
              Just c -> IM.insert (binderId b) c scEnv
              Nothing -> scEnv
         in extractBound scEnv' body
      EBinOp _ BAnd a b ->
        let (ka, ca, ea) = extractBound scEnv a
            (kb, cb, eb) = extractBound scEnv b
         in case (ka, kb) of
              (Just x, Just y)
                | ca && not cb -> (Just x, True, True)
                | cb && not ca -> (Just y, True, True)
                | otherwise -> (Just (max x y), ca || cb, True)
              (Just x, Nothing) -> (Just x, ca, True)
              (Nothing, Just y) -> (Just y, cb, True)
              (Nothing, Nothing) -> (Nothing, False, ea || eb)
      ECmp _ op lhs rhs ->
        case op of
          CLt -> (extractConstDouble dEnv scEnv rhs, isSimpleCounter lhs, False)
          CLe -> (extractConstDouble dEnv scEnv rhs, isSimpleCounter lhs, False)
          CGt -> (extractConstDouble dEnv scEnv lhs, isSimpleCounter rhs, False)
          CGe -> (extractConstDouble dEnv scEnv lhs, isSimpleCounter rhs, False)
          _ -> (Nothing, False, False)
      _ -> (Nothing, False, False)

-- | Memoized approximate integer expression evaluator using 'DimEnv',
-- scalar/index loop variables (@varVals@), and mutable 'STNewRef' bindings.
evalIntExprApprox :: DimEnv -> IM.IntMap Double -> RawExpr n Int64 -> Double
evalIntExprApprox dEnv varVals = evalIntExprApproxWithRefs dEnv varVals IM.empty

evalIntExprApproxWithRefs :: DimEnv -> IM.IntMap Double -> IM.IntMap Double -> RawExpr n Int64 -> Double
evalIntExprApproxWithRefs dEnv varVals0 refVals expr0 = fst (goI varVals0 Map.empty expr0)
  where
    goI :: forall m. IM.IntMap Double -> Map.Map Digest Double -> RawExpr m Int64 -> (Double, Map.Map Digest Double)
    goI vv !memo expr =
      let d = rawExprDigest expr
       in case Map.lookup d memo of
            Just hit -> (hit, memo)
            Nothing ->
              let (res, memo') = case expr of
                    EAnnotate _ _ x -> goI vv memo x
                    ELit _ k -> (fromIntegral k, memo)
                    EShapeSize _ sh -> (fromIntegral (max 1 (sixEvalSizeDefault 16 dEnv sh)), memo)
                    EScalarVar _ v _ -> (IM.findWithDefault 16.0 (nameId v) vv, memo)
                    EReadSTRef _ r -> (IM.findWithDefault 0.0 (nameId r) refVals, memo)
                    EOrd _ ix -> goIx vv memo ix
                    EUnOp _ UNeg x -> let (v, m1) = goI vv memo x in (negate v, m1)
                    EBinOp _ BAdd x y ->
                      let (vx, m1) = goI vv memo x
                          (vy, m2) = goI vv m1 y
                       in (vx + vy, m2)
                    EBinOp _ BSub x y ->
                      let (vx, m1) = goI vv memo x
                          (vy, m2) = goI vv m1 y
                       in (vx - vy, m2)
                    EBinOp _ BMul x y ->
                      let (vx, m1) = goI vv memo x
                          (vy, m2) = goI vv m1 y
                       in (vx * vy, m2)
                    EBinOp _ BQuot x y ->
                      let (vx, m1) = goI vv memo x
                          (vy, m2) = goI vv m1 y
                       in (if abs vy > 1.0e-6 then vx / vy else vx, m2)
                    EBinOp _ BRem x y ->
                      let (vx, m1) = goI vv memo x
                          (vy, m2) = goI vv m1 y
                          dv = max 1.0 (abs vy)
                       in (min (abs vx) (0.5 * dv), m2)
                    ESelect _ cond t f ->
                      let (mb, m1) = evalBoolApprox vv memo cond
                       in case mb of
                            Just True -> goI vv m1 t
                            Just False -> goI vv m1 f
                            Nothing ->
                              let (vt, m2) = goI vv m1 t
                                  (vf, m3) = goI vv m2 f
                               in (0.5 * (vt + vf), m3)
                    EIf _ cond t f ->
                      let (mb, m1) = evalBoolApprox vv memo cond
                       in case mb of
                            Just True -> goI vv m1 t
                            Just False -> goI vv m1 f
                            Nothing ->
                              let (vt, m2) = goI vv m1 t
                                  (vf, m3) = goI vv m2 f
                               in (0.5 * (vt + vf), m3)
                    ELet _ b (rhs :: RawExpr m rTy) body ->
                      case eqT @rTy @Int64 of
                        Just Refl ->
                          let (vr, m1) = goI vv memo rhs
                              vv' = IM.insert (binderId b) vr vv
                              -- Fresh memo under extended vv' so binder shadowing stays sound
                              (vb, _) = goI vv' Map.empty body
                           in (vb, m1)
                        Nothing -> goI vv memo body
                    _ -> (16.0, memo)
               in (res, Map.insert d res memo')

    evalBoolApprox :: forall m. IM.IntMap Double -> Map.Map Digest Double -> RawExpr m Bool -> (Maybe Bool, Map.Map Digest Double)
    evalBoolApprox vv !memo = \case
      EAnnotate _ _ x -> evalBoolApprox vv memo x
      ELit _ b -> (Just b, memo)
      ECmp _ op (l :: RawExpr m b) (r :: RawExpr m b)
        | Just Refl <- eqT @b @Int64 ->
            let (lv, m1) = goI vv memo l
                (rv, m2) = goI vv m1 r
                ans = case op of
                  CEq -> abs (lv - rv) < 0.5
                  CNe -> abs (lv - rv) >= 0.5
                  CLt -> lv < rv
                  CLe -> lv <= rv
                  CGt -> lv > rv
                  CGe -> lv >= rv
             in (Just ans, m2)
      EBinOp _ BAnd a b ->
        let (ra, m1) = evalBoolApprox vv memo a
            (rb, m2) = evalBoolApprox vv m1 b
         in ((&&) <$> ra <*> rb, m2)
      EBinOp _ BOr a b ->
        let (ra, m1) = evalBoolApprox vv memo a
            (rb, m2) = evalBoolApprox vv m1 b
         in ((||) <$> ra <*> rb, m2)
      EUnOp _ UNot a ->
        let (ra, m1) = evalBoolApprox vv memo a
         in (not <$> ra, m1)
      _ -> (Nothing, memo)

    goIx :: forall m k. IM.IntMap Double -> Map.Map Digest Double -> RawIx m k -> (Double, Map.Map Digest Double)
    goIx vv !memo = \case
      RIxVar v _ -> (IM.findWithDefault 8.0 (nameId v) vv, memo)
      RIxConst c _ -> (fromIntegral c, memo)
      RIxPair a b ->
        let nB = fromIntegral (max 1 (sixEvalSizeDefault 16 dEnv (rawIxShape b)))
            (va, m1) = goIx vv memo a
            (vb, m2) = goIx vv m1 b
         in (va * nB + vb, m2)
      RIxFst p ->
        let nSnd = fromIntegral (max 1 (sixEvalSizeDefault 16 dEnv (rawIxShape p)))
            (vp, m1) = goIx vv memo p
         in (vp / max 1.0 (sqrt nSnd), m1)
      RIxSnd p -> goIx vv memo p
      RIxInL _ a -> goIx vv memo a
      RIxInR sa b ->
        let (vb, m1) = goIx vv memo b
         in (fromIntegral (max 0 (sixEvalSizeDefault 0 dEnv sa)) + vb, m1)
      RIxTag _ a -> goIx vv memo a
      RIxUntag a -> goIx vv memo a
      RIxApplyIso _ a -> goIx vv memo a
      RIxApplyPrism _ a -> goIx vv memo a
      RIxFromOrd _ e -> goI vv memo e

-- | Structured cost breakdown for a 'STProgram' ('NRunST' / 'NRunSTOut').
data STCostSummary = STCostSummary
  { stBlisFlops :: !Double,
    stParFlops :: !Double,
    stParTranscFlops :: !Double,
    stSerialFlops :: !Double,
    stSerialTranscFlops :: !Double,
    stSerialSteps :: !Double,
    stMemBytes :: !Double,
    stNumBarriers :: !Double,
    stHasWhile :: !Bool
  }
  deriving stock (Eq, Ord, Show)

emptySTCost :: STCostSummary
emptySTCost = STCostSummary 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 False

addSTCost :: STCostSummary -> STCostSummary -> STCostSummary
addSTCost a b =
  STCostSummary
    { stBlisFlops = stBlisFlops a + stBlisFlops b,
      stParFlops = stParFlops a + stParFlops b,
      stParTranscFlops = stParTranscFlops a + stParTranscFlops b,
      stSerialFlops = stSerialFlops a + stSerialFlops b,
      stSerialTranscFlops = stSerialTranscFlops a + stSerialTranscFlops b,
      stSerialSteps = stSerialSteps a + stSerialSteps b,
      stMemBytes = stMemBytes a + stMemBytes b,
      stNumBarriers = stNumBarriers a + stNumBarriers b,
      stHasWhile = stHasWhile a || stHasWhile b
    }

scaleSTCost :: Double -> STCostSummary -> STCostSummary
scaleSTCost k s =
  STCostSummary
    { stBlisFlops = k * stBlisFlops s,
      stParFlops = k * stParFlops s,
      stParTranscFlops = k * stParTranscFlops s,
      stSerialFlops = k * stSerialFlops s,
      stSerialTranscFlops = k * stSerialTranscFlops s,
      stSerialSteps = k * stSerialSteps s,
      stMemBytes = k * stMemBytes s,
      stNumBarriers = k * stNumBarriers s,
      stHasWhile = stHasWhile s
    }

-- | Analyze an 'STStmt' list with a shared 'ExprSummaryCache' (updating @rEnv@
-- on 'STWriteRef' and accounting for 'STNewMTab' initializer node costs).
analyzeSTProgramCost :: DimEnv -> Int -> [STStmt n] -> STCostSummary
analyzeSTProgramCost dEnv defaultElemBytes stms0 =
  let (cost, _, _) = goList False (0 :: Int) IM.empty IM.empty emptyExprSummaryCache stms0
   in cost
  where
    ebDefault = fromIntegral (max 1 defaultElemBytes) :: Double

    exprCost :: Bool -> ExprSummaryCache -> RawExpr m a -> (STCostSummary, ExprSummaryCache)
    exprCost inPar cache e =
      let (s, cache') = analyzeExprSummaryCached dEnv cache e
          fl = esFlops s
          tr = esTranscFlops s
          memB = fromIntegral (IS.size (esReadMTabs s)) * ebDefault
          c =
            if inPar
              then emptySTCost {stParFlops = fl, stParTranscFlops = tr, stMemBytes = memB, stHasWhile = esHasWhile s}
              else emptySTCost {stSerialFlops = fl, stSerialTranscFlops = tr, stSerialSteps = if fl > 0 then 1.0 else 0.0, stMemBytes = memB, stHasWhile = esHasWhile s}
       in (c, cache')

    matchForRangeCond :: forall m. RawExpr m Bool -> Maybe (Int, RawExpr m Int64, Bool)
    matchForRangeCond = \case
      EAnnotate _ _ x -> matchForRangeCond x
      ECmp _ CLt (lhs :: RawExpr m b) rhs
        | Just Refl <- eqT @b @Int64,
          Just rid <- unwrapRef lhs ->
            Just (rid, rhs, False)
      ECmp _ CLe (lhs :: RawExpr m b) rhs
        | Just Refl <- eqT @b @Int64,
          Just rid <- unwrapRef lhs ->
            Just (rid, rhs, True)
      _ -> Nothing
      where
        unwrapRef :: RawExpr m Int64 -> Maybe Int
        unwrapRef = \case
          EAnnotate _ _ x -> unwrapRef x
          EReadSTRef _ r -> Just (nameId r)
          _ -> Nothing

    goList ::
      Bool ->
      Int ->
      IM.IntMap Double ->
      IM.IntMap Double ->
      ExprSummaryCache ->
      [STStmt m] ->
      (STCostSummary, IM.IntMap Double, ExprSummaryCache)
    goList inPar depth vEnv = go emptySTCost
      where
        go !acc !rEnv !cache [] = (acc, rEnv, cache)
        go !acc !rEnv !cache (st : rest) =
          let (c, rEnv', cache') = goStmt inPar depth vEnv rEnv cache st
           in go (addSTCost acc c) rEnv' cache' rest

    goStmt ::
      Bool ->
      Int ->
      IM.IntMap Double ->
      IM.IntMap Double ->
      ExprSummaryCache ->
      STStmt m ->
      (STCostSummary, IM.IntMap Double, ExprSummaryCache)
    goStmt inPar depth vEnv rEnv cache = \case
      STNewRef r (e :: RawExpr m b) ->
        let (c, cache') = exprCost inPar cache e
            rEnv' = case eqT @b @Int64 of
              Just Refl ->
                let val = evalIntExprApproxWithRefs dEnv vEnv rEnv e
                 in IM.insert (nameId r) val rEnv
              Nothing -> rEnv
         in (c, rEnv', cache')
      STWriteRef r (e :: RawExpr m b) ->
        let (c, cache') = exprCost inPar cache e
            rEnv' = case eqT @b @Int64 of
              Just Refl ->
                let val = evalIntExprApproxWithRefs dEnv vEnv rEnv e
                 in IM.insert (nameId r) val rEnv
              Nothing -> IM.delete (nameId r) rEnv
         in (c, rEnv', cache')
      STNewMTab _ sh (initN :: RawNode m j b) ->
        let n = fromIntegral (max 1 (sixEvalSizeDefault 16 dEnv sh))
            eb = fromIntegral (sizeOf (undefined :: b))
            (sInit, cache') = analyzeNodeSummaryCached dEnv cache initN
            initFl = n * esFlops sInit
            initTr = n * esTranscFlops sInit
            c =
              if inPar
                then
                  emptySTCost
                    { stParFlops = initFl,
                      stParTranscFlops = initTr,
                      stMemBytes = 2.0 * n * eb,
                      stHasWhile = esHasWhile sInit
                    }
                else
                  emptySTCost
                    { stParFlops = initFl,
                      stParTranscFlops = initTr,
                      stMemBytes = 2.0 * n * eb,
                      stNumBarriers = 1.0,
                      stHasWhile = esHasWhile sInit
                    }
         in (c, rEnv, cache')
      STWriteMTab _ _ _ (e :: RawExpr m b) ->
        let (c, cache') = exprCost inPar cache e
            eb = fromIntegral (sizeOf (undefined :: b))
         in (c {stMemBytes = stMemBytes c + eb}, rEnv, cache')
      STAtomicAddMTab _ _ _ (e :: RawExpr m b) ->
        let (c, cache') = exprCost inPar cache e
            eb = fromIntegral (sizeOf (undefined :: b))
         in (c {stMemBytes = stMemBytes c + 2.0 * eb}, rEnv, cache')
      STFor sh b body ->
        let nInt = max 1 (sixEvalSizeDefault 8 dEnv sh)
            n = fromIntegral nInt :: Double
            bid = binderId b
            (res, cache') =
              if not inPar && depth == 0 && nInt >= 4
                then
                  let x1 = 0.2113248654 * (n - 1.0)
                      x2 = 0.7886751346 * (n - 1.0)
                      (c1, _, cache1) = goList False (depth + 1) (IM.insert bid x1 vEnv) rEnv cache body
                      (c2, _, cache2) = goList False (depth + 1) (IM.insert bid x2 vEnv) rEnv cache1 body
                   in (scaleSTCost (0.5 * n) (addSTCost c1 c2), cache2)
                else
                  let mid = 0.5 * max 0.0 (n - 1.0)
                      (cBody, _, cache1) = goList inPar (depth + 1) (IM.insert bid mid vEnv) rEnv cache body
                   in (scaleSTCost n cBody, cache1)
         in (res, rEnv, cache')
      STParFor sh b body ->
        let n = fromIntegral (max 1 (sixEvalSizeDefault 8 dEnv sh)) :: Double
            mid = 0.5 * max 0.0 (n - 1.0)
            (cBody, _, cache') = goList True (depth + 1) (IM.insert (binderId b) mid vEnv) rEnv cache body
            scaled = scaleSTCost n cBody
            bar = if inPar then 0.0 else 1.0
         in (scaled {stNumBarriers = stNumBarriers scaled + bar}, rEnv, cache')
      STWhile c body ->
        case matchForRangeCond c of
          Just (rid, hiE, isIncl) ->
            let lo = IM.findWithDefault 0.0 rid rEnv
                hi = evalIntExprApproxWithRefs dEnv vEnv rEnv hiE + if isIncl then 1.0 else 0.0
                trip = max 0.0 (hi - lo)
                (cCond, cache0) = exprCost inPar cache c
                (res, cache')
                  | trip <= 0.0 = (cCond, cache0)
                  | not inPar && depth == 0 && trip >= 2.0 =
                      let x1 = lo + 0.2113248654 * max 0.0 (trip - 1.0)
                          x2 = lo + 0.7886751346 * max 0.0 (trip - 1.0)
                          (c1, _, cache1) = goList False (depth + 1) vEnv (IM.insert rid x1 rEnv) cache0 body
                          (c2, _, cache2) = goList False (depth + 1) vEnv (IM.insert rid x2 rEnv) cache1 body
                       in (scaleSTCost (0.5 * trip) (addSTCost (addSTCost cCond c1) (addSTCost cCond c2)), cache2)
                  | otherwise =
                      let mid = lo + 0.5 * max 0.0 (trip - 1.0)
                          (cBody, _, cache1) = goList inPar (depth + 1) vEnv (IM.insert rid mid rEnv) cache0 body
                          scaled = scaleSTCost trip (addSTCost cCond cBody)
                       in (scaled {stHasWhile = stHasWhile scaled || inPar}, cache1)
             in (res, IM.insert rid hi rEnv, cache')
          Nothing ->
            let rawIters = estimateWhileIters dEnv (resolveWhileCond c body)
                iters = if inPar then rawIters else min 8.0 rawIters
                (cCond, cache0) = exprCost inPar cache c
                (cBody, _, cache1) = goList inPar (depth + 1) vEnv rEnv cache0 body
                scaled = scaleSTCost iters (addSTCost cCond cBody)
             in (scaled {stHasWhile = stHasWhile scaled || inPar}, rEnv, cache1)
      STWhen c body ->
        let (cCond, cache0) = exprCost inPar cache c
            (cBody, _, cache1) = goList inPar depth vEnv rEnv cache0 body
            prob = case c of
              ECmp _ op (l :: RawExpr m b) (r :: RawExpr m b)
                | Just Refl <- eqT @b @Int64 ->
                    let lv = evalIntExprApproxWithRefs dEnv vEnv rEnv l
                        rv = evalIntExprApproxWithRefs dEnv vEnv rEnv r
                        ok = case op of
                          CEq -> abs (lv - rv) < 0.5
                          CNe -> abs (lv - rv) >= 0.5
                          CLt -> lv < rv
                          CLe -> lv <= rv
                          CGt -> lv > rv
                          CGe -> lv >= rv
                     in if ok then 1.0 else 0.0
                | op `elem` [CLt, CLe, CGt, CGe] -> 0.5
              _ -> 0.75
         in (addSTCost cCond (scaleSTCost prob cBody), rEnv, cache1)
      STReduce _ sh _b body _ ->
        let n = fromIntegral (max 1 (sixEvalSizeDefault 8 dEnv sh)) :: Double
            (cBody, cache') = exprCost True cache body
            scaled = scaleSTCost n (cBody {stParFlops = max 1.0 (stParFlops cBody + 1.0)})
         in (scaled {stNumBarriers = stNumBarriers scaled + (if inPar then 0.0 else 1.0)}, rEnv, cache')
      STContractUpdate _ _ (sA :: STMTabSlice m b) _sB sC triMask ->
        let mDim = max 0.0 (evalIntExprApproxWithRefs dEnv vEnv rEnv (smsRows sC))
            nDim = max 0.0 (evalIntExprApproxWithRefs dEnv vEnv rEnv (smsCols sC))
            kDim = max 0.0 (evalIntExprApproxWithRefs dEnv vEnv rEnv (smsCols sA))
            eb = fromIntegral (sizeOf (undefined :: b)) :: Double
            triF = if triMask == STTriNone then 1.0 else 0.5
            fl = 2.0 * triF * mDim * nDim * kDim
            ioB = (mDim * kDim + kDim * nDim + 2.0 * triF * mDim * nDim) * eb
            subBlks = max 1.0 (mDim / 48.0)
            estBars = if inPar then 0.0 else if triMask == STTriNone then 1.0 else subBlks
         in ( emptySTCost
                { stBlisFlops = fl,
                  stMemBytes = ioB,
                  stNumBarriers = estBars
                },
              rEnv,
              cache
            )

--------------------------------------------------------------------------------
-- 3. Galois `AffineInterval` Disjoint-Slice Interpreter
--------------------------------------------------------------------------------

-- | A matched contiguous slice @(srcDigest, dstOffsetElems, sliceElems)@ inside
-- a root concatenation/pack expression.
data DisjointSlice = DisjointSlice
  { dsSrcDigest :: !Digest,
    dsDstOffset :: !Int,
    dsCount :: !Int
  }
  deriving stock (Eq, Ord, Show)

-- | Memoized Galois abstract interpreter over 'AffineInterval' matching
-- piecewise disjoint contiguous slices covering @[0, totalElems)@ of a root
-- 'ClusterFor' expression.
matchRootDisjointSlicesGalois ::
  DimEnv ->
  Int ->
  Name IxR n ->
  RawExpr n a ->
  Maybe [DisjointSlice]
matchRootDisjointSlicesGalois dEnv totalElems ixVar rootE
  | totalElems <= 0 = Nothing
  | otherwise = do
      slices <- goExpr (intRange 0 totalElems) Map.empty rootE
      verifyCover totalElems slices
  where
    ixId = nameId ixVar
    aiTop = mkAffineInterval IntTop AffineTop

    evalAI :: Interval -> Map.Map Int AffineInterval -> RawExpr m Int64 -> AffineInterval
    evalAI dom env e0 = fst (goE Map.empty e0)
      where
        goE :: Map.Map Digest AffineInterval -> RawExpr m Int64 -> (AffineInterval, Map.Map Digest AffineInterval)
        goE !memo expr =
          let d = rawExprDigest expr
           in case Map.lookup d memo of
                Just hit -> (hit, memo)
                Nothing ->
                  let (res, m') = case expr of
                        ELit _ c -> (aiConst (fromIntegral c), memo)
                        EScalarVar _ v _ -> (Map.findWithDefault aiTop (nameId v) env, memo)
                        EOrd _ ix -> goIx memo ix
                        EShapeSize _ sh -> (maybe aiTop aiConst (sixEvalSizeMaybe dEnv sh), memo)
                        EUnOp _ UNeg x -> let (r, m1) = goE memo x in (aiScale (-1) r, m1)
                        EBinOp _ BAdd x y ->
                          let (rx, m1) = goE memo x
                              (ry, m2) = goE m1 y
                           in (aiAdd rx ry, m2)
                        EBinOp _ BSub x y ->
                          let (rx, m1) = goE memo x
                              (ry, m2) = goE m1 y
                           in (aiSub rx ry, m2)
                        EBinOp _ BMul (ELit _ k) y -> let (ry, m1) = goE memo y in (aiScale (fromIntegral k) ry, m1)
                        EBinOp _ BMul x (ELit _ k) -> let (rx, m1) = goE memo x in (aiScale (fromIntegral k) rx, m1)
                        EAnnotate _ _ x -> goE memo x
                        _ -> (aiTop, memo)
                   in (res, Map.insert d res m')

        goIx :: Map.Map Digest AffineInterval -> RawIx m k -> (AffineInterval, Map.Map Digest AffineInterval)
        goIx !memo = \case
          RIxVar v _ | nameId v == ixId -> (aiVar dom, memo)
          RIxConst c _ -> (aiConst c, memo)
          RIxTag _ a -> goIx memo a
          RIxUntag a -> goIx memo a
          RIxApplyIso (IsoRefl _) a -> goIx memo a
          RIxFromOrd _ e -> goE memo e
          RIxInL _ a -> goIx memo a
          RIxInR sa b ->
            case sixEvalSizeMaybe dEnv sa of
              Just nA -> let (rb, m1) = goIx memo b in (aiAdd (aiConst nA) rb, m1)
              Nothing -> (aiTop, memo)
          RIxPair a b ->
            case sixEvalSizeMaybe dEnv (rawIxShape b) of
              Just nB ->
                let (ra, m1) = goIx memo a
                    (rb, m2) = goIx m1 b
                 in (aiAdd (aiScale nB ra) rb, m2)
              Nothing -> (aiTop, memo)
          _ -> (aiTop, memo)

    evalIxAI :: Interval -> Map.Map Int AffineInterval -> RawIx m k -> AffineInterval
    evalIxAI dom env ix = evalAI dom env (mkOrd ix)

    -- Exact domain refinement for @x /= k@ when @k@ lies on a boundary of @dom@.
    refineNe :: Int -> Interval -> Interval
    refineNe k dom = case dom of
      IntClosed lo hi
        | k == lo -> if lo == hi then IntEmpty else intClosed (lo + 1) hi
        | k == hi -> intClosed lo (hi - 1)
        | otherwise -> dom
      _ -> dom

    splitCond :: forall m. Interval -> Map.Map Int AffineInterval -> RawExpr m Bool -> Maybe (Interval, Interval)
    splitCond dom env = \case
      EAnnotate _ _ c -> splitCond dom env c
      EUnOp _ UNot c -> (\(t, f) -> (f, t)) <$> splitCond dom env c
      ECmp _ op (lhs :: RawExpr m b) rhs
        | Just Refl <- eqT @b @Int64 ->
            let al = evalAI dom env lhs
                ar = evalAI dom env rhs
             in case (aiAffine al, aiAffine ar) of
                  (Affine 1 b, Affine 0 c) ->
                    let k = c - b
                     in Just $ case op of
                          CLt -> (aiRefineLt k dom, aiRefineGe k dom)
                          CLe -> (aiRefineLe k dom, aiRefineGt k dom)
                          CGt -> (aiRefineGt k dom, aiRefineLe k dom)
                          CGe -> (aiRefineGe k dom, aiRefineLt k dom)
                          CEq -> (aiRefineEq k dom, refineNe k dom)
                          CNe -> (refineNe k dom, aiRefineEq k dom)
                  (Affine 0 c, Affine 1 b) ->
                    let k = c - b
                     in Just $ case op of
                          CLt -> (aiRefineGt k dom, aiRefineLe k dom)
                          CLe -> (aiRefineGe k dom, aiRefineLt k dom)
                          CGt -> (aiRefineLt k dom, aiRefineGe k dom)
                          CGe -> (aiRefineLe k dom, aiRefineGt k dom)
                          CEq -> (aiRefineEq k dom, refineNe k dom)
                          CNe -> (refineNe k dom, aiRefineEq k dom)
                  _ -> Nothing
      _ -> Nothing

    goExpr :: forall m b. Interval -> Map.Map Int AffineInterval -> RawExpr m b -> Maybe [DisjointSlice]
    goExpr IntEmpty _ _ = Just []
    goExpr IntTop _ _ = Nothing
    goExpr dom@(IntClosed lo hi) env expr = case expr of
      EAnnotate _ _ x -> goExpr dom env x
      ELet _ b (rhs :: RawExpr m rTy) body ->
        let env' = case eqT @rTy @Int64 of
              Just Refl -> Map.insert (binderId b) (evalAI dom env rhs) env
              Nothing -> env
         in goExpr dom env' body
      ESelect _ c t f -> branch dom env c t f
      EIf _ c t f -> branch dom env c t f
      EIndex _ srcN ix
        | not (nodeIsClosed srcN) -> Nothing
        | otherwise ->
            let ai = evalIxAI dom env ix
                cnt = hi - lo + 1
             in case sixEvalSizeMaybe dEnv (rawIxShape ix) of
                  Nothing -> Nothing
                  Just srcSz -> case aiAffine ai of
                    Affine 1 b
                      | lo + b == 0 && cnt == srcSz ->
                          Just [DisjointSlice (rawNodeDigest srcN) lo cnt]
                    Affine 0 0
                      | cnt == 1 && srcSz == 1 ->
                          Just [DisjointSlice (rawNodeDigest srcN) lo 1]
                    _ -> Nothing
      _ -> Nothing

    branch :: forall m b. Interval -> Map.Map Int AffineInterval -> RawExpr m Bool -> RawExpr m b -> RawExpr m b -> Maybe [DisjointSlice]
    branch dom env c t f = do
      (tDom, fDom) <- splitCond dom env c
      if not (intDisjoint tDom fDom) && tDom /= IntEmpty && fDom /= IntEmpty
        then Nothing
        else (<>) <$> goExpr tDom env t <*> goExpr fDom env f

    verifyCover :: Int -> [DisjointSlice] -> Maybe [DisjointSlice]
    verifyCover total ss =
      let sorted = Map.toAscList (Map.fromList [(dsDstOffset s, s) | s <- ss])
          go !pos [] = if pos == total then Just (map snd sorted) else Nothing
          go !pos ((off, s) : rest)
            | off == pos && dsCount s > 0 = go (pos + dsCount s) rest
            | otherwise = Nothing
       in if length sorted == length ss then go 0 sorted else Nothing

--------------------------------------------------------------------------------
-- 4. Memoized O(|DAG|) Maximum Binder / Variable ID Query & Scope Helpers
--------------------------------------------------------------------------------

maxBinderIdAlg :: DagFoldAlg s () (MaxPlus Int) (MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId)
maxBinderIdAlg =
  DagFoldAlg
    { dfIx = \rec () -> \case
        RIxVar v _ -> pure (MaxPlus (nameId v))
        RIxConst {} -> pure lowerBound
        RIxPair a b -> (\/) <$> recIx rec () a <*> recIx rec () b
        RIxFst a -> recIx rec () a
        RIxSnd a -> recIx rec () a
        RIxInL _ a -> recIx rec () a
        RIxInR _ b -> recIx rec () b
        RIxTag _ a -> recIx rec () a
        RIxUntag a -> recIx rec () a
        RIxApplyIso _ a -> recIx rec () a
        RIxApplyPrism _ a -> recIx rec () a
        RIxFromOrd _ e -> recExpr rec () e,
      dfExpr = \rec () -> \case
        ELit {} -> pure lowerBound
        EScalarVar _ v _ -> pure (MaxPlus (nameId v))
        EOrd _ ix -> recIx rec () ix
        EShapeSize {} -> pure lowerBound
        EUnOp _ _ x -> recExpr rec () x
        EBinOp _ _ x y -> (\/) <$> recExpr rec () x <*> recExpr rec () y
        ECmp _ _ x y -> (\/) <$> recExpr rec () x <*> recExpr rec () y
        ESelect _ c t f -> (\a b d -> a \/ b \/ d) <$> recExpr rec () c <*> recExpr rec () t <*> recExpr rec () f
        EIf _ c t f -> (\a b d -> a \/ b \/ d) <$> recExpr rec () c <*> recExpr rec () t <*> recExpr rec () f
        ELet _ b rhs body -> (\r bd -> MaxPlus (binderId b) \/ r \/ bd) <$> recExpr rec () rhs <*> recExpr rec () body
        ECast _ x -> recExpr rec () x
        ERealPart _ x -> recExpr rec () x
        EImagPart _ x -> recExpr rec () x
        EMkComplex _ r im -> (\/) <$> recExpr rec () r <*> recExpr rec () im
        EIndex _ n ix -> (\/) <$> recNode rec () n <*> recIx rec () ix
        EReduce _ _ _ b body -> (MaxPlus (binderId b) \/) <$> recExpr rec () body
        EScalarPrim _ _ args -> goHExprs rec args
        EAnnotate _ _ x -> recExpr rec () x
        EReadSTRef _ r -> pure (MaxPlus (nameId r))
        EReadMTab _ t _ ix -> (MaxPlus (nameId t) \/) <$> recIx rec () ix
        ERunSTScalar _ (STProgram stms (RawExprS resE)) -> (\/) <$> goSTStmtsMax rec stms <*> recExpr rec () resE
        EGuardedAffine _ _ ix b body -> (\a bd -> MaxPlus (binderId b) \/ a \/ bd) <$> recIx rec () ix <*> recExpr rec () body,
      dfNode = \rec () -> \case
        NInput {} -> pure lowerBound
        NFor _ _ b body -> (MaxPlus (binderId b) \/) <$> recExpr rec () body
        NReindex _ _ inner -> recNode rec () inner
        NScatter _ _ _ _ b dstIx valE -> (\a bd -> MaxPlus (binderId b) \/ a \/ bd) <$> recIx rec () dstIx <*> recExpr rec () valE
        NRunAccum _ _ _ (AccumProgram stms) -> goAccStmts rec stms
        NRunST _ _ (STProgram stms _) -> goSTStmtsMax rec stms
        NRunSTOut _ (STMultiCall _ stms _) _ -> goSTStmtsMax rec stms
        NScan _ _ initE xs bC bX stepE ->
          (\a b c -> MaxPlus (binderId bC) \/ MaxPlus (binderId bX) \/ a \/ b \/ c)
            <$> recExpr rec () initE
            <*> recNode rec () xs
            <*> recExpr rec () stepE
        NAssocScan _ _ _ xs -> recNode rec () xs
        NContract _ _ spec ->
          foldl' (\/) lowerBound <$> mapM (\(ContractOperand n _) -> recNode rec () n) (csOperands spec)
        NKernelPrim _ call _ -> goHNodes rec (kcArgs call)
        NIterate _ _ ctxs _ _ initN stepBody ->
          (\a b c -> a \/ b \/ c) <$> goHNodes rec ctxs <*> recNode rec () initN <*> recNode rec () stepBody
        NAnnotate _ _ inner -> recNode rec () inner
    }
  where
    goHExprs ::
      DagRec s () (MaxPlus Int) (MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId) ->
      HExprArgs m ts ->
      MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId (MaxPlus Int)
    goHExprs _ HANil = pure lowerBound
    goHExprs rec (HACons e rest) = (\/) <$> recExpr rec () e <*> goHExprs rec rest

    goHNodes ::
      DagRec s () (MaxPlus Int) (MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId) ->
      HNodeArgs m ts ->
      MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId (MaxPlus Int)
    goHNodes _ HNNil = pure lowerBound
    goHNodes rec (HNCons n rest) = (\/) <$> recNode rec () n <*> goHNodes rec rest

    goAccStmts ::
      DagRec s () (MaxPlus Int) (MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId) ->
      [AccumStmt m i a] ->
      MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId (MaxPlus Int)
    goAccStmts rec = fmap (foldl' (\/) lowerBound) . mapM goA
      where
        goA = \case
          AccumWrite ix e -> (\/) <$> recIx rec () ix <*> recExpr rec () e
          AccumParFor _ b body -> (MaxPlus (binderId b) \/) <$> goAccStmts rec body
          AccumWhen c body -> (\/) <$> recExpr rec () c <*> goAccStmts rec body

goSTStmtsMax ::
  DagRec s () (MaxPlus Int) (MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId) ->
  [STStmt m] ->
  MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId (MaxPlus Int)
goSTStmtsMax rec = fmap (foldl' (\/) lowerBound) . mapM goS
  where
    goSlice :: STMTabSlice m a -> MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId (MaxPlus Int)
    goSlice sl =
      foldl' (\/) (MaxPlus (nameId (smsTabId sl)))
        <$> mapM (recExpr rec ()) [smsRowOff sl, smsColOff sl, smsRows sl, smsCols sl, smsRowStride sl]
    goS = \case
      STNewRef r e -> (MaxPlus (nameId r) \/) <$> recExpr rec () e
      STWriteRef r e -> (MaxPlus (nameId r) \/) <$> recExpr rec () e
      STNewMTab t _ n -> (MaxPlus (nameId t) \/) <$> recNode rec () n
      STWriteMTab t _ ix e -> (\a b -> MaxPlus (nameId t) \/ a \/ b) <$> recIx rec () ix <*> recExpr rec () e
      STAtomicAddMTab t _ ix e -> (\a b -> MaxPlus (nameId t) \/ a \/ b) <$> recIx rec () ix <*> recExpr rec () e
      STFor _ b body -> (MaxPlus (binderId b) \/) <$> goSTStmtsMax rec body
      STWhile c body -> (\/) <$> recExpr rec () c <*> goSTStmtsMax rec body
      STWhen c body -> (\/) <$> recExpr rec () c <*> goSTStmtsMax rec body
      STParFor _ b body -> (MaxPlus (binderId b) \/) <$> goSTStmtsMax rec body
      STReduce _ _ b body r -> (\bd -> MaxPlus (binderId b) \/ MaxPlus (nameId r) \/ bd) <$> recExpr rec () body
      STContractUpdate _ _ sA sB sC _ -> (\a b c -> a \/ b \/ c) <$> goSlice sA <*> goSlice sB <*> goSlice sC

unMaxBinder :: MaxPlus Int -> Int
unMaxBinder NegInf = -1
unMaxBinder (MaxPlus v) = v

-- | Memoized O(|DAG|) maximum binder\/variable ID appearing anywhere inside a 'RawNode'.
maxBinderIdNode :: RawNode n i a -> Int
maxBinderIdNode n = unMaxBinder (runGaloisId (runMemoDagNode id maxBinderIdAlg () n))

-- | Memoized O(|DAG|) maximum binder\/variable ID appearing anywhere inside a 'RawExpr'.
maxBinderIdExpr :: RawExpr n a -> Int
maxBinderIdExpr e = unMaxBinder (runGaloisId (runMemoDagExpr id maxBinderIdAlg () e))

-- | Memoized O(|DAG|) maximum binder\/variable\/ref\/mtab ID appearing anywhere
-- inside a list of 'STStmt's (including all nested 'STFor', 'ELet', 'EReduce',
-- 'STContractUpdate', and nested 'ERunSTScalar' scopes).
maxBinderIdSTStmts :: [STStmt n] -> Int
maxBinderIdSTStmts stms =
  unMaxBinder (runGaloisId (evalMemoGT (goSTStmtsMax (mkMemoRec id maxBinderIdAlg) stms)))

-- | Safely enter a 'NameBinder' scope with 'Distinct' evidence.
withExtendedScope ::
  forall r n l a.
  (Distinct n) =>
  Scope n ->
  NameBinder r n l ->
  ((Distinct l, DExt n l) => Scope l -> a) ->
  a
withExtendedScope sc b k =
  case binderExt b of
    Ext -> withDistinctExt (binderExt b) (k (extendScope sc b))
{-# INLINE withExtendedScope #-}

-- | Safely enter an 'STProgram' / 'STMultiCall' block scope, advancing the
-- monotonic fresh counter strictly past EVERY binder, ref, and MTab ID inside
-- @stms@ (preventing collisions with inner 'STFor'/'ELet'/'EReduce' binders).
withSTBlockScope ::
  forall n l a.
  (Distinct n, DExt n l) =>
  Scope n ->
  [STStmt l] ->
  ((Distinct l) => Scope l -> a) ->
  a
withSTBlockScope sc stms k =
  withDistinctExt (Ext :: ExtEvidence n l) $
    let scL = unsafeAdvanceScope (sinkScope sc) (maxBinderIdSTStmts stms + 1)
     in k scL
{-# INLINE withSTBlockScope #-}

--------------------------------------------------------------------------------
-- 5. Generic One-Layer Scope-Aware IR Child Traversals
--------------------------------------------------------------------------------

-- | Traverse every immediate 'RawExpr' inside a 'RawIx' (covers all 12
-- constructors including 'RIxTag' and 'RIxUntag').
traverseIxExprs ::
  forall m n i.
  (Applicative m) =>
  (RawExpr n Int64 -> m (RawExpr n Int64)) ->
  RawIx n i ->
  m (RawIx n i)
traverseIxExprs f = go
  where
    go :: forall k. RawIx n k -> m (RawIx n k)
    go = \case
      v@(RIxVar {}) -> pure v
      c@(RIxConst {}) -> pure c
      RIxPair a b -> mkRawIxPair <$> go a <*> go b
      RIxFst p -> RIxFst <$> go p
      RIxSnd p -> RIxSnd <$> go p
      RIxInL sb a -> RIxInL sb <$> go a
      RIxInR sa b -> RIxInR sa <$> go b
      RIxTag p a -> mkRawIxTag p <$> go a
      RIxUntag a -> RIxUntag <$> go a
      RIxApplyIso iso a -> RIxApplyIso iso <$> go a
      RIxApplyPrism pr a -> RIxApplyPrism pr <$> go a
      RIxFromOrd sh e -> RIxFromOrd sh <$> f e

traverseHExprArgs ::
  (Applicative m) =>
  (forall a. (TensorScalar a) => RawExpr n a -> m (RawExpr n a)) ->
  HExprArgs n ts ->
  m (HExprArgs n ts)
traverseHExprArgs _ HANil = pure HANil
traverseHExprArgs f (HACons e rest) = HACons <$> f e <*> traverseHExprArgs f rest

traverseHNodeArgs ::
  (Applicative m) =>
  (forall i a. (TensorScalar a) => RawNode n i a -> m (RawNode n i a)) ->
  HNodeArgs n ts ->
  m (HNodeArgs n ts)
traverseHNodeArgs _ HNNil = pure HNNil
traverseHNodeArgs f (HNCons n rest) = HNCons <$> f n <*> traverseHNodeArgs f rest

traverseSTSliceExprs ::
  (Applicative m) =>
  (RawExpr n Int64 -> m (RawExpr n Int64)) ->
  STMTabSlice n a ->
  m (STMTabSlice n a)
traverseSTSliceExprs f sl =
  (\r c rs cs st -> sl {smsRowOff = r, smsColOff = c, smsRows = rs, smsCols = cs, smsRowStride = st})
    <$> f (smsRowOff sl)
    <*> f (smsColOff sl)
    <*> f (smsRows sl)
    <*> f (smsCols sl)
    <*> f (smsRowStride sl)

-- | Mutually recursive scope-aware rewrite callbacks used by
-- 'traverseExprChildrenOps', 'traverseNodeChildrenOps',
-- 'traverseSTStmtChildrenOps', and 'traverseAccStmtChildrenOps'.
data ScopeOps m = ScopeOps
  { soExpr :: forall n a. (Distinct n, TensorScalar a) => Scope n -> RawExpr n a -> m (RawExpr n a),
    soNode :: forall n i a. (Distinct n, TensorScalar a) => Scope n -> RawNode n i a -> m (RawNode n i a),
    soIx :: forall n i. (Distinct n) => Scope n -> RawIx n i -> m (RawIx n i),
    soSTStmts :: forall n. (Distinct n) => Scope n -> [STStmt n] -> m [STStmt n],
    soAccStmts :: forall n i a. (Distinct n, TensorScalar a) => Scope n -> [AccumStmt n i a] -> m [AccumStmt n i a]
  }

-- | Rebuild all 22 'RawExpr' constructors by applying @ops@ to immediate
-- children with proper Foil scope extension on binders and ST blocks.
traverseExprChildrenOps ::
  (Applicative m, Distinct n, TensorScalar a) =>
  ScopeOps m ->
  Scope n ->
  RawExpr n a ->
  m (RawExpr n a)
traverseExprChildrenOps ops sc = \case
  e@(ELit {}) -> pure e
  e@(EScalarVar {}) -> pure e
  EOrd _ ix -> mkOrd <$> soIx ops sc ix
  e@(EShapeSize {}) -> pure e
  EUnOp _ op x -> mkUnOp op <$> soExpr ops sc x
  EBinOp _ op x y -> mkBinOp op <$> soExpr ops sc x <*> soExpr ops sc y
  ECmp _ op x y -> mkCmp op <$> soExpr ops sc x <*> soExpr ops sc y
  ESelect _ c t f -> mkSelect <$> soExpr ops sc c <*> soExpr ops sc t <*> soExpr ops sc f
  EIf _ c t f -> mkIf <$> soExpr ops sc c <*> soExpr ops sc t <*> soExpr ops sc f
  ELet _ b rhs body ->
    mkLet b <$> soExpr ops sc rhs <*> withExtendedScope sc b (\sc1 -> soExpr ops sc1 body)
  ECast _ x -> mkCast <$> soExpr ops sc x
  ERealPart _ x -> mkRealPart <$> soExpr ops sc x
  EImagPart _ x -> mkImagPart <$> soExpr ops sc x
  EMkComplex _ r im -> mkMkComplex <$> soExpr ops sc r <*> soExpr ops sc im
  EIndex _ nd ix -> mkIndex <$> soNode ops sc nd <*> soIx ops sc ix
  EReduce _ mon sh b body ->
    mkReduce mon sh b <$> withExtendedScope sc b (\sc1 -> soExpr ops sc1 body)
  EScalarPrim _ sp args -> mkScalarPrim sp <$> traverseHExprArgs (soExpr ops sc) args
  EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> soExpr ops sc x
  e@(EReadSTRef {}) -> pure e
  EReadMTab _ t sh ix -> mkReadMTab t sh <$> soIx ops sc ix
  ERunSTScalar _ (STProgram stms (RawExprS resE)) ->
    withSTBlockScope sc stms $ \scL ->
      (\s' r' -> mkRunSTScalar (STProgram s' (RawExprS r')))
        <$> soSTStmts ops scL stms
        <*> soExpr ops scL resE
  EGuardedAffine _ aff ix b body ->
    mkGuardedAffine aff <$> soIx ops sc ix <*> pure b <*> withExtendedScope sc b (\sc1 -> soExpr ops sc1 body)

-- | Rebuild all 13 'RawNode' constructors by applying @ops@ to immediate
-- children with proper Foil scope extension.
traverseNodeChildrenOps ::
  (Applicative m, Distinct n, TensorScalar a) =>
  ScopeOps m ->
  Scope n ->
  RawNode n i a ->
  m (RawNode n i a)
traverseNodeChildrenOps ops sc = \case
  nd@(NInput {}) -> pure nd
  NFor _ sh b body ->
    mkFor sh b <$> withExtendedScope sc b (\sc1 -> soExpr ops sc1 body)
  NReindex _ morph inner -> mkReindex morph <$> soNode ops sc inner
  NScatter _ mon shDst shSrc b dstIx valE ->
    withExtendedScope sc b $ \sc1 ->
      mkScatter mon shDst shSrc b <$> soIx ops sc1 dstIx <*> soExpr ops sc1 valE
  NRunAccum _ mon sh (AccumProgram stms) ->
    mkRunAccum mon sh . AccumProgram <$> soAccStmts ops sc stms
  NRunST _ sh (STProgram stms outTab) ->
    withSTBlockScope sc stms $ \scL ->
      (\s' -> mkRunST sh (STProgram s' outTab)) <$> soSTStmts ops scL stms
  NRunSTOut _ (STMultiCall _ stms outSpecs) outIdx ->
    withSTBlockScope sc stms $ \scL ->
      (\s' -> mkRunSTOut (mkSTMultiCall s' outSpecs) outIdx) <$> soSTStmts ops scL stms
  NScan _ sh initE xs bC bX stepE ->
    mkScan sh
      <$> soExpr ops sc initE
      <*> soNode ops sc xs
      <*> pure bC
      <*> pure bX
      <*> withExtendedScope sc bC (\sc1 -> withExtendedScope sc1 bX (\sc2 -> soExpr ops sc2 stepE))
  NAssocScan _ mon sh xs -> mkAssocScan mon sh <$> soNode ops sc xs
  NContract _ sr spec ->
    mkContract sr . (\ops' -> spec {csOperands = ops'})
      <$> traverse (\(ContractOperand n lbls) -> (`ContractOperand` lbls) <$> soNode ops sc n) (csOperands spec)
  NKernelPrim _ (KernelCall _ ksp args) outIdx ->
    (\args' -> mkKernelPrimOut (mkKernelCall ksp args') outIdx)
      <$> traverseHNodeArgs (soNode ops sc) args
  NIterate _ nSteps ctxs stSh diagSh initN stepBody ->
    mkIterate nSteps
      <$> traverseHNodeArgs (soNode ops sc) ctxs
      <*> pure stSh
      <*> pure diagSh
      <*> soNode ops sc initN
      <*> pure stepBody
  NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> soNode ops sc inner

-- | Rebuild an 'STStmt' by applying @ops@ to immediate children.
traverseSTStmtChildrenOps ::
  (Applicative m, Distinct n) =>
  ScopeOps m ->
  Scope n ->
  STStmt n ->
  m (STStmt n)
traverseSTStmtChildrenOps ops sc = \case
  STNewRef r e -> STNewRef r <$> soExpr ops sc e
  STWriteRef r e -> STWriteRef r <$> soExpr ops sc e
  STNewMTab t sh initN -> STNewMTab t sh <$> soNode ops sc initN
  STWriteMTab t sh ix e -> STWriteMTab t sh <$> soIx ops sc ix <*> soExpr ops sc e
  STAtomicAddMTab t sh ix e -> STAtomicAddMTab t sh <$> soIx ops sc ix <*> soExpr ops sc e
  STFor sh b body -> STFor sh b <$> withExtendedScope sc b (\sc1 -> soSTStmts ops sc1 body)
  STWhile c body -> STWhile <$> soExpr ops sc c <*> soSTStmts ops sc body
  STWhen c body -> STWhen <$> soExpr ops sc c <*> soSTStmts ops sc body
  STParFor sh b body -> STParFor sh b <$> withExtendedScope sc b (\sc1 -> soSTStmts ops sc1 body)
  STReduce mon sh b body r ->
    (\bd' -> STReduce mon sh b bd' r) <$> withExtendedScope sc b (\sc1 -> soExpr ops sc1 body)
  STContractUpdate tA tB sA sB sC triMask ->
    (\a' b' c' -> STContractUpdate tA tB a' b' c' triMask)
      <$> traverseSTSliceExprs (soExpr ops sc) sA
      <*> traverseSTSliceExprs (soExpr ops sc) sB
      <*> traverseSTSliceExprs (soExpr ops sc) sC

-- | Rebuild an 'AccumStmt' by applying @ops@ to immediate children.
traverseAccStmtChildrenOps ::
  (Applicative m, Distinct n, TensorScalar a) =>
  ScopeOps m ->
  Scope n ->
  AccumStmt n i a ->
  m (AccumStmt n i a)
traverseAccStmtChildrenOps ops sc = \case
  AccumWrite ix e -> AccumWrite <$> soIx ops sc ix <*> soExpr ops sc e
  AccumParFor sh b body -> AccumParFor sh b <$> withExtendedScope sc b (\sc1 -> soAccStmts ops sc1 body)
  AccumWhen c body -> AccumWhen <$> soExpr ops sc c <*> soAccStmts ops sc body
