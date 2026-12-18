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
-- over @Janus.Tensor@ IR, plus modular Galois-transformer static analyses:
--
-- 1. 'DagRec' / 'runMemoDag': an opaque rank-2 branded recursion capability
--    backed by 'MemoGT'. Step algebras CANNOT recurse directly on child
--    'RawNode's or 'RawExpr's without calling 'recNode' \/ 'recExpr', which
--    unconditionally memoize BOTH nodes and expressions by @(Digest, envKey)@.
-- 2. 'ExprSummary' & 'analyzeExprSummary': single-pass memoized Galois analysis
--    computing free vars, ST effects, speculation safety, FLOPs, AST size,
--    expensive-op flag, register pressure, and contiguous-view info in ONE
--    traversal (replacing 6+ separate traversals in @Cost.hs@ and @CSE.hs@).
-- 3. 'matchRootDisjointSlicesGalois': ~70-line 'AffineInterval' Galois
--    interpreter replacing the 285-line hand-rolled slice matcher in @Cluster.hs@.
module Janus.Tensor.Compile.DagWalk
  ( -- * Kiselyov-Branded Universal DAG Memoization Kernel
    DagRec,
    recNode,
    recExpr,
    recIx,
    DagFoldAlg (..),
    runMemoDagNode,
    runMemoDagExpr,
    runMemoDagIx,

    -- * Single-Pass Galois `ExprSummary` Analysis
    ExprSummary (..),
    analyzeExprSummary,
    analyzeNodeSummary,
    analyzeIxSummary,
    unOpSpecSafe,
    binOpSpecSafe,
    unOpFlops,
    binOpFlops,

    -- * Galois `AffineInterval` Disjoint-Slice Interpreter
    DisjointSlice (..),
    matchRootDisjointSlicesGalois,

    -- * Memoized Maximum Binder / Variable ID Query
    maxBinderIdNode,
    maxBinderIdExpr,
    maxBinderIdIx,
  )
where

import Data.Int (Int64)
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import GHC.TypeLits (symbolVal)
import GHC.TypeNats (natVal)
import Janus.Tensor.Compile.Algebra.GaloisT
  ( GaloisId (..),
    MemoGT,
    evalMemoGT,
    memoGT,
  )
import Janus.Tensor.Compile.Algebra.Lattice
  ( AffineForm (..),
    AffineInterval (..),
    Interval (..),
    Join (..),
    Lower (..),
    MaxPlus (..),
    aiAdd,
    aiConst,
    aiRefineEq,
    aiRefineGe,
    aiRefineGt,
    aiRefineLe,
    aiRefineLt,
    aiScale,
    aiSub,
    aiVar,
    intDisjoint,
    intRange,
  )
import Janus.Tensor.Foil (Name, VarRole (..), binderId, nameId)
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
    rawExprDigest,
    rawIxDigest,
    rawIxShape,
    rawNodeDigest,
  )
import Janus.Tensor.Index (DimEnv, IxIso (..), SIx (..))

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
  deriving stock (Eq, Ord)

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
-- * Effect & control flags (@esHasRunST@, @esHasReduce@, @esHasMemOrCtrl@)
-- * Speculation safety (@esSpecSafe@: dual meet-flag stored as @esUnsafeSpec = not specSafe@
--   so the whole record is a pure join-semilattice!)
-- * Cost metrics (@esFlops@, @esAstSize@, @esHasExpensiveOp@, @esRegPressure@)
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
    esFlops :: !Double,
    esAstSize :: !Int,
    esRegPressure :: !(MaxPlus Int)
  }
  deriving stock (Eq, Show)

-- | Join-semilattice over 'ExprSummary' (pointwise union / OR / max / sum-capped).
-- Note: For exact lattice laws (idempotence!), '(\/)' uses @max@ on cost fields;
-- sequential combination of distinct subexpressions uses 'combineSummary'.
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
        esFlops = max (esFlops a) (esFlops b),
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
        esFlops = 0.0,
        esAstSize = 0,
        esRegPressure = lowerBound
      }

-- | Combine two sibling subexpression summaries (additive FLOPs/AST, Ershov
-- register pressure, and join-semilattice effect/free-var union).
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
          esFlops = esFlops a + esFlops b,
          esAstSize = min 100000 (esAstSize a + esAstSize b),
          esRegPressure = MaxPlus rComb
        }

addCost :: Double -> Int -> Bool -> ExprSummary -> ExprSummary
addCost fl ast expOp s =
  s
    { esFlops = esFlops s + fl,
      esAstSize = min 100000 (esAstSize s + ast),
      esHasExpensiveOp = esHasExpensiveOp s || expOp,
      esRegPressure = esRegPressure s \/ MaxPlus 1
    }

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
  USqrt -> (12.0, True)
  URsqrt -> (10.0, True)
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
        EIndex _ _ ix -> do
          six' <- recIx rec () ix
          pure (addCost 1.0 1 False six' {esHasMemOrCtrl = True})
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
                    esAstSize = min 100000 (esAstSize sb + 2)
                  }
          pure sb'
        EScalarPrim _ _ args -> do
          sa <- goHExprs rec args
          pure (addCost 48.0 4 True sa {esUnsafeSpec = True})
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
          pure (addCost 2.0 2 False (combineSummary six' sb') {esHasMemOrCtrl = True}),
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
          pure s {esReadRefs = IS.difference (esReadRefs s) locR, esReadMTabs = IS.difference (esReadMTabs s) locM, esHasRunST = True}
        NRunSTOut _ (STMultiCall _ stms _) _ -> do
          s <- goSTStmts rec stms
          let (locR, locM) = collectSTLocalIds stms
          pure s {esReadRefs = IS.difference (esReadRefs s) locR, esReadMTabs = IS.difference (esReadMTabs s) locM, esHasRunST = True}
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
        NIterate _ _ ctxs _ _ initN _ -> combineSummary <$> goHNodes rec ctxs <*> recNode rec () initN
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
        goSlice sl =
          foldl' combineSummary lowerBound
            <$> mapM (recExpr rec ()) [smsRowOff sl, smsColOff sl, smsRows sl, smsCols sl, smsRowStride sl]
        goS = \case
          STNewRef _ e -> recExpr rec () e
          STWriteRef _ e -> recExpr rec () e
          STNewMTab _ _ n -> recNode rec () n
          STWriteMTab _ _ ix e -> combineSummary <$> recIx rec () ix <*> recExpr rec () e
          STAtomicAddMTab _ _ ix e -> combineSummary <$> recIx rec () ix <*> recExpr rec () e
          STFor sh b body -> do
            s <- goSTStmts rec body
            let n = max 1 (sixEvalSizeDefault 8 dEnv sh)
            pure s {esFreeIx = IS.delete (binderId b) (esFreeIx s), esFlops = fromIntegral n * esFlops s}
          STWhile c body -> do
            sc <- recExpr rec () c
            sb <- goSTStmts rec body
            pure (addCost (16.0 * max 1.0 (esFlops sb)) 2 True (combineSummary sc sb))
          STWhen c body -> combineSummary <$> recExpr rec () c <*> goSTStmts rec body
          STParFor sh b body -> do
            s <- goSTStmts rec body
            let n = max 1 (sixEvalSizeDefault 8 dEnv sh)
            pure s {esFreeIx = IS.delete (binderId b) (esFreeIx s), esFlops = fromIntegral n * esFlops s}
          STReduce _ sh b body _ -> do
            sb <- recExpr rec () body
            let n = max 1 (sixEvalSizeDefault 8 dEnv sh)
            pure sb {esFreeIx = IS.delete (binderId b) (esFreeIx sb), esHasReduce = True, esFlops = fromIntegral n * max 1.0 (esFlops sb + 1.0)}
          STContractUpdate _ _ sA sB sC _ -> do
            a <- goSlice sA
            b <- goSlice sB
            c <- goSlice sC
            pure (addCost 4096.0 4 True (combineSummary a (combineSummary b c)))

analyzeExprSummary :: DimEnv -> RawExpr n a -> ExprSummary
analyzeExprSummary dEnv e = runGaloisId (runMemoDagExpr id (exprSummaryAlg dEnv) () e)

analyzeNodeSummary :: DimEnv -> RawNode n i a -> ExprSummary
analyzeNodeSummary dEnv n = runGaloisId (runMemoDagNode id (exprSummaryAlg dEnv) () n)

analyzeIxSummary :: DimEnv -> RawIx n i -> ExprSummary
analyzeIxSummary dEnv ix = runGaloisId (runMemoDagIx id (exprSummaryAlg dEnv) () ix)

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

-- | Galois abstract interpreter over 'AffineInterval' matching piecewise
-- disjoint contiguous slices covering @[0, totalElems)@ of a root 'ClusterFor'
-- expression (replaces the 285-line hand-rolled @matchRootDisjointSlices@).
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

    evalAI :: Interval -> Map.Map Int AffineInterval -> RawExpr m Int64 -> AffineInterval
    evalAI dom env = \case
      ELit _ c -> aiConst (fromIntegral c)
      EScalarVar _ v _ -> Map.findWithDefault (AffineInterval IntTop AffineTop) (nameId v) env
      EOrd _ ix -> evalIxAI dom env ix
      EShapeSize _ sh -> maybe (AffineInterval IntTop AffineTop) aiConst (sixEvalSizeMaybe dEnv sh)
      EUnOp _ UNeg x -> aiScale (-1) (evalAI dom env x)
      EBinOp _ BAdd x y -> aiAdd (evalAI dom env x) (evalAI dom env y)
      EBinOp _ BSub x y -> aiSub (evalAI dom env x) (evalAI dom env y)
      EBinOp _ BMul (ELit _ k) y -> aiScale (fromIntegral k) (evalAI dom env y)
      EBinOp _ BMul x (ELit _ k) -> aiScale (fromIntegral k) (evalAI dom env x)
      EAnnotate _ _ x -> evalAI dom env x
      _ -> AffineInterval IntTop AffineTop

    evalIxAI :: Interval -> Map.Map Int AffineInterval -> RawIx m k -> AffineInterval
    evalIxAI dom env = \case
      RIxVar v _ | nameId v == ixId -> aiVar dom
      RIxConst c _ -> aiConst c
      RIxTag _ a -> evalIxAI dom env a
      RIxUntag a -> evalIxAI dom env a
      RIxApplyIso (IsoRefl _) a -> evalIxAI dom env a
      RIxFromOrd _ e -> evalAI dom env e
      RIxInL _ a -> evalIxAI dom env a
      RIxInR sa b ->
        case sixEvalSizeMaybe dEnv sa of
          Just nA -> aiAdd (aiConst nA) (evalIxAI dom env b)
          Nothing -> AffineInterval IntTop AffineTop
      RIxPair a b ->
        case sixEvalSizeMaybe dEnv (rawIxShape b) of
          Just nB -> aiAdd (aiScale nB (evalIxAI dom env a)) (evalIxAI dom env b)
          Nothing -> AffineInterval IntTop AffineTop
      _ -> AffineInterval IntTop AffineTop

    -- Refine interval domain for @cond@ being True vs False.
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
                          CEq -> (aiRefineEq k dom, dom)
                          CNe -> (dom, aiRefineEq k dom)
                  (Affine 0 c, Affine 1 b) ->
                    let k = c - b
                     in Just $ case op of
                          CLt -> (aiRefineGt k dom, aiRefineLe k dom)
                          CLe -> (aiRefineGe k dom, aiRefineLt k dom)
                          CGt -> (aiRefineLt k dom, aiRefineGe k dom)
                          CGe -> (aiRefineLe k dom, aiRefineGt k dom)
                          CEq -> (aiRefineEq k dom, dom)
                          CNe -> (dom, aiRefineEq k dom)
                  _ -> Nothing
      _ -> Nothing

    goExpr :: forall m b. Interval -> Map.Map Int AffineInterval -> RawExpr m b -> Maybe [DisjointSlice]
    goExpr IntEmpty _ _ = Just []
    goExpr IntTop _ _ = Nothing
    goExpr dom@(IntRange lo hi) env expr = case expr of
      EAnnotate _ _ x -> goExpr dom env x
      ELet _ b (rhs :: RawExpr m rTy) body ->
        let env' = case eqT @rTy @Int64 of
              Just Refl -> Map.insert (binderId b) (evalAI dom env rhs) env
              Nothing -> env
         in goExpr dom env' body
      ESelect _ c t f -> branch dom env c t f
      EIf _ c t f -> branch dom env c t f
      EIndex _ srcN ix ->
        let ai = evalIxAI dom env ix
            cnt = hi - lo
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
-- 4. Memoized O(|DAG|) Maximum Binder / Variable ID Query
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
        ERunSTScalar _ (STProgram stms (RawExprS resE)) -> (\/) <$> goSTStmts rec stms <*> recExpr rec () resE
        EGuardedAffine _ _ ix b body -> (\a bd -> MaxPlus (binderId b) \/ a \/ bd) <$> recIx rec () ix <*> recExpr rec () body,
      dfNode = \rec () -> \case
        NInput {} -> pure lowerBound
        NFor _ _ b body -> (MaxPlus (binderId b) \/) <$> recExpr rec () body
        NReindex _ _ inner -> recNode rec () inner
        NScatter _ _ _ _ b dstIx valE -> (\a bd -> MaxPlus (binderId b) \/ a \/ bd) <$> recIx rec () dstIx <*> recExpr rec () valE
        NRunAccum _ _ _ (AccumProgram stms) -> goAccStmts rec stms
        NRunST _ _ (STProgram stms _) -> goSTStmts rec stms
        NRunSTOut _ (STMultiCall _ stms _) _ -> goSTStmts rec stms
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

    goSTStmts ::
      DagRec s () (MaxPlus Int) (MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId) ->
      [STStmt m] ->
      MemoGT (MemoTag, Digest, ()) (MaxPlus Int) GaloisId (MaxPlus Int)
    goSTStmts rec = fmap (foldl' (\/) lowerBound) . mapM goS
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
          STFor _ b body -> (MaxPlus (binderId b) \/) <$> goSTStmts rec body
          STWhile c body -> (\/) <$> recExpr rec () c <*> goSTStmts rec body
          STWhen c body -> (\/) <$> recExpr rec () c <*> goSTStmts rec body
          STParFor _ b body -> (MaxPlus (binderId b) \/) <$> goSTStmts rec body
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

-- | Memoized O(|DAG|) maximum binder\/variable ID appearing anywhere inside a 'RawIx'.
maxBinderIdIx :: RawIx n i -> Int
maxBinderIdIx ix = unMaxBinder (runGaloisId (runMemoDagIx id maxBinderIdAlg () ix))
