{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Shrinking Hedgehog generators for @Janus.Tensor@ optimization property tests.
--
-- All generators produce compact, 'Show'-able specification ASTs that compile
-- deterministically to typed 'RawExpr' / 'RawNode' / 'ContractionTree' /
-- interval instances, ensuring clean counterexample printing and fast shrinking.
module Test.Janus.Tensor.OptProps.Gen
  ( -- * Scalar Expression Specs
    MonoidChoice (..),
    ExprSpec (..),
    genExprSpec,
    compileExprSpec,
    reifyMonoidChoice,

    -- * 1D & 2D Tensor DAG Specs
    SemiringChoice (..),
    Stage1DSpec (..),
    Dag1DSpec (..),
    genDag1DSpec,
    compileDag1DSpec,
    compileDag1DMulti,
    genHostInputs1D,
    genHostInputs2D,
    forAllHostInputs1D,
    forAllHostInputs2D,

    -- * 2D Matrix / Contraction / Row-Local / Virtual-Fusion Specs
    Stage2DSpec (..),
    Dag2DSpec (..),
    genDag2DSpec,
    compileDag2DSpec,

    -- * Specialized Targeted Specs
    STProgSpec (..),
    STOpSpec (..),
    genSTProgSpec,
    compileSTProgSpec,
    IterateSpec (..),
    genIterateSpec,
    compileIterateSpec,
    ImplicitContractSpec (..),
    genImplicitContractSpec,
    compileImplicitContractSpec,

    -- * Scheduling & Packing Generators
    genIntervals,
    genRandomHypergraphAndTree,

    -- * Alpha-Renaming Helper (for Alpha-Canonicalization Properties)
    scrambleNodeVarIds,

    -- * Convenience Shapes & Runners
    Mat4,
    rawNodeToTab,
  )
where

import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Monoid (Sum (..))
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Vector.Storable as VS
import Foreign.Storable (sizeOf)
import Hedgehog (Gen, PropertyT, forAll)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Tensor.Algebra
  ( LogSR,
    LogSumExp (..),
    MaxT (..),
    MinT (..),
    SomeSemiring (..),
    StandardSR,
    TensorScalar,
    TropicalMaxSR,
    TropicalMinSR,
    someSemiring,
  )
import Janus.Tensor.Compile.Layout
  ( colMajorLayout,
    layoutHintAttrKey,
    rowMajorLayout,
  )
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
    HyperEdge (..),
    Hypergraph (..),
  )
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    S (VoidS),
    Scope,
    VarRole (..),
    binderId,
    dExtRefl,
    emptyScope,
    nameId,
    nameOf,
    sinkName,
    unsafeBinderAtId,
    unsafeFreshBinderIn,
    unsafeNameInScope,
    withFresh,
    withFresh2,
    withOpenedScope,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest (..),
    Expr,
    HExprArgs (..),
    HNodeArgs (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    ScalarUnOp (..),
    SomeRawNode (..),
    Tab,
    fromNode,
    iterCtxInputName,
    iterStateInputName,
    iterStepInputName,
    liftRawNode,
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
    mkInput,
    mkIterate,
    mkLet,
    mkLit,
    mkMkComplex,
    mkMonoidSpecWithKind,
    mkOrd,
    mkReadMTab,
    mkReadSTRef,
    mkRealPart,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTScalar,
    mkScalarPrim,
    mkScalarVar,
    mkScan,
    mkScatter,
    mkSelect,
    mkUnOp,
    reifyMonoid,
    sinkClosedNode,
    sinkExpr,
  )
import Janus.Tensor.Index
  ( DimSpec (..),
    IxFin,
    IxKind (..),
    IxMorph (..),
    SIx (..),
    ixRev,
    ixShift,
    ixSwap,
    ixWindow1D,
    six,
    sixStaticSize,
  )
import Janus.Tensor.Lower.CPU (HostInputMap, bindHostInput, emptyHostInputs)
import Janus.Tensor.Types (emptyPrimAttrs, insertPrimAttr, primTagAttrKey)

--------------------------------------------------------------------------------
-- 0. Helpers
--------------------------------------------------------------------------------

-- | Wrap a closed 'RawNode' as a surface 'Tab' without adding an extra 'NFor'
-- layer (thanks to η-contraction in 'materialize').
rawNodeToTab :: (TensorScalar a) => RawNode VoidS i a -> Tab i (Expr a)
rawNodeToTab = fromNode . liftRawNode

--------------------------------------------------------------------------------
-- 1. Scalar Expression Specs (`ExprSpec`)
--------------------------------------------------------------------------------

data MonoidChoice = MonSum | MonMax | MonMin | MonLSE
  deriving stock (Eq, Ord, Show, Enum, Bounded)

reifyMonoidChoice :: MonoidChoice -> MonoidSpec Double
reifyMonoidChoice = \case
  MonSum -> reifyMonoid @(Sum (Expr Double))
  MonMax -> reifyMonoid @(MaxT (Expr Double))
  MonMin -> reifyMonoid @(MinT (Expr Double))
  MonLSE -> reifyMonoid @(LogSumExp (Expr Double))

data ExprSpec
  = ESConst !Double
  | ESIxOrd
  | ESReadIn !Int !Bool -- input index (0 or 1), True = at outer ixVar, False = at const 0 (loop-invariant!)
  | ESReadConstIdx !Int !Int -- input index, constant ordinal index
  | ESNeg !ExprSpec
  | ESAbs !ExprSpec
  | ESSin !ExprSpec
  | ESCos !ExprSpec
  | ESExpClamp !ExprSpec -- exp(0.25 * sin(x)) (bounded, no overflow)
  | ESAdd !ExprSpec !ExprSpec
  | ESSub !ExprSpec !ExprSpec
  | ESMul !ExprSpec !ExprSpec
  | ESDivSafe !ExprSpec !ExprSpec -- x / (abs y + 0.5)
  | ESDupCSE !ExprSpec !ExprSpec -- shares subexpr twice: (a * a + a) + b
  | ESLetBind !ExprSpec !ExprSpec -- let t = rhs in body referencing t (via ESRefLet)
  | ESRefLet !Int -- reference to bound let var
  | ESSelect !ExprSpec !ExprSpec !ExprSpec -- select (c > 0) t f
  | ESIfGuardDiv !ExprSpec !ExprSpec !ExprSpec -- if abs d > 0.25 then n / d else f (TRUE TRAP GUARD!)
  | ESIfGuardLog !ExprSpec !ExprSpec -- if a > 0.05 then log a else f (TRUE TRAP GUARD!)
  | ESIfGuardSqrt !ExprSpec !ExprSpec -- if a >= 0.0 then sqrt a else f (TRUE TRAP GUARD!)
  | ESIfIxZero !ExprSpec !ExprSpec -- if ixOrd == 0 then t else f (tests peelIxZero!)
  | ESReduceInv !MonoidChoice !Int !ExprSpec -- invariant reduction over 4 or 16 (inner var independent of outer!)
  | ESReduceVar !MonoidChoice !Int !ExprSpec -- variant reduction depending on outer ixVar & inner red var
  | ESRunSTScalarLoop !Int !ExprSpec -- short STFor/STWhile scalar loop using TRef
  deriving stock (Eq, Show)

genSmallDouble :: Gen Double
genSmallDouble = do
  k <- Gen.int (Range.linear (-12) 12)
  pure (fromIntegral k * 0.25)

genExprSpec :: Int -> Bool -> Bool -> Gen ExprSpec
genExprSpec depth allowReduce allowST = go depth []
  where
    go :: Int -> [Int] -> Gen ExprSpec
    go d lets
      | d <= 0 =
          Gen.choice $
            [ ESConst <$> genSmallDouble,
              pure ESIxOrd,
              ESReadIn <$> Gen.int (Range.linear 0 1) <*> Gen.bool,
              ESReadConstIdx <$> Gen.int (Range.linear 0 1) <*> Gen.int (Range.linear 0 3)
            ]
              <> [ESRefLet <$> Gen.element lets | not (null lets)]
      | otherwise =
          let sub = go (d - 1) lets
              nextLet = case lets of [] -> 50; (v : _) -> v + 1
           in Gen.frequency $
                [ (3, ESConst <$> genSmallDouble),
                  (2, ESReadIn <$> Gen.int (Range.linear 0 1) <*> Gen.bool),
                  (2, ESNeg <$> sub),
                  (2, ESAbs <$> sub),
                  (2, ESSin <$> sub),
                  (2, ESCos <$> sub),
                  (2, ESExpClamp <$> sub),
                  (4, ESAdd <$> sub <*> sub),
                  (3, ESSub <$> sub <*> sub),
                  (4, ESMul <$> sub <*> sub),
                  (3, ESDivSafe <$> sub <*> sub),
                  (4, ESDupCSE <$> sub <*> sub),
                  (3, ESLetBind <$> sub <*> go (d - 1) (nextLet : lets)),
                  (3, ESSelect <$> sub <*> sub <*> sub),
                  (3, ESIfGuardDiv <$> sub <*> sub <*> sub),
                  (3, ESIfGuardLog <$> sub <*> sub),
                  (2, ESIfGuardSqrt <$> sub <*> sub),
                  (2, ESIfIxZero <$> sub <*> sub)
                ]
                  <> [ (3, ESReduceInv <$> Gen.enumBounded <*> Gen.element [4, 16] <*> go (d - 2) lets)
                       | allowReduce && d >= 1
                     ]
                  <> [ (3, ESReduceVar <$> Gen.enumBounded <*> Gen.element [4, 16] <*> go (d - 2) lets)
                       | allowReduce && d >= 1
                     ]
                  <> [ (2, ESRunSTScalarLoop <$> Gen.int (Range.linear 0 4) <*> go (d - 2) lets)
                       | allowST && d >= 1
                     ]

compileExprSpec ::
  forall n i.
  (Distinct n) =>
  Scope n ->
  SIx i ->
  Name IxR n -> -- outer ix var
  RawNode VoidS i Double -> -- input 0
  RawNode VoidS i Double -> -- input 1
  ExprSpec ->
  RawExpr n Double
compileExprSpec sc0 sh outerVar0 in0 in1 = go sc0 50 outerVar0 IM.empty Nothing
  where
    pickIn :: Int -> RawNode m i Double
    pickIn 0 = sinkClosedNode in0
    pickIn _ = sinkClosedNode in1
    nStatic = maybe 8 (max 1) (sixStaticSize sh)

    -- Safe constant index in [0, n)
    mkConstIx :: Int -> RawIx m i
    mkConstIx k = RIxConst (k `mod` max 1 nStatic) sh

    go ::
      forall m.
      (Distinct m) =>
      Scope m ->
      Int ->
      Name IxR m ->
      IM.IntMap (Name ScR m) ->
      Maybe (Name IxR m, RawExpr m Double) ->
      ExprSpec ->
      RawExpr m Double
    go sc nextLet outerVar letEnv mRed = \case
      ESConst c -> mkLit c
      ESIxOrd ->
        case mRed of
          Just (_, rOrd) -> mkBinOp BAdd (mkCast (mkOrd (RIxVar outerVar sh))) rOrd
          Nothing -> mkCast (mkOrd (RIxVar outerVar sh))
      ESReadIn idx useOuter ->
        let n = pickIn idx
            ix = if useOuter then RIxVar outerVar sh else mkConstIx 0
         in mkIndex n ix
      ESReadConstIdx idx k ->
        mkIndex (pickIn idx) (mkConstIx k)
      ESNeg a -> mkUnOp UNeg (go sc nextLet outerVar letEnv mRed a)
      ESAbs a -> mkUnOp UAbs (go sc nextLet outerVar letEnv mRed a)
      ESSin a -> mkUnOp USin (go sc nextLet outerVar letEnv mRed a)
      ESCos a -> mkUnOp UCos (go sc nextLet outerVar letEnv mRed a)
      ESExpClamp a -> mkUnOp UExp (mkBinOp BMul (mkLit (0.25 :: Double)) (mkUnOp USin (go sc nextLet outerVar letEnv mRed a)))
      ESAdd a b -> mkBinOp BAdd (go sc nextLet outerVar letEnv mRed a) (go sc nextLet outerVar letEnv mRed b)
      ESSub a b -> mkBinOp BSub (go sc nextLet outerVar letEnv mRed a) (go sc nextLet outerVar letEnv mRed b)
      ESMul a b -> mkBinOp BMul (go sc nextLet outerVar letEnv mRed a) (go sc nextLet outerVar letEnv mRed b)
      ESDivSafe a b ->
        mkBinOp BDiv (go sc nextLet outerVar letEnv mRed a) (mkBinOp BAdd (mkUnOp UAbs (go sc nextLet outerVar letEnv mRed b)) (mkLit (0.5 :: Double)))
      ESDupCSE a b ->
        let ea = go sc nextLet outerVar letEnv mRed a
            eb = go sc nextLet outerVar letEnv mRed b
         in mkBinOp BAdd (mkBinOp BAdd (mkBinOp BMul ea ea) ea) eb
      ESLetBind rhs body ->
        let er = go sc (nextLet + 1) outerVar letEnv mRed rhs
         in withFresh sc $ \bLet scL ->
              let letEnv' = IM.insert nextLet (nameOf bLet) (IM.map sinkName letEnv)
                  mRed' = fmap (\(rv, rOrd) -> (sinkName rv, sinkExpr rOrd)) mRed
                  eb = go scL (nextLet + 1) (sinkName outerVar) letEnv' mRed' body
               in mkLet bLet er eb
      ESRefLet v ->
        case IM.lookup v letEnv of
          Just nm -> mkScalarVar nm "t"
          Nothing -> mkLit (0.0 :: Double)
      ESSelect c t f ->
        mkSelect
          (mkCmp CGt (go sc nextLet outerVar letEnv mRed c) (mkLit (0.0 :: Double)))
          (go sc nextLet outerVar letEnv mRed t)
          (go sc nextLet outerVar letEnv mRed f)
      ESIfGuardDiv d n f ->
        let ed = go sc nextLet outerVar letEnv mRed d
            en = go sc nextLet outerVar letEnv mRed n
            ef = go sc nextLet outerVar letEnv mRed f
         in mkIf (mkCmp CGt (mkUnOp UAbs ed) (mkLit (0.25 :: Double))) (mkBinOp BDiv en ed) ef
      ESIfGuardLog a f ->
        let ea = go sc nextLet outerVar letEnv mRed a
            ef = go sc nextLet outerVar letEnv mRed f
         in mkIf (mkCmp CGt ea (mkLit (0.05 :: Double))) (mkUnOp ULog ea) ef
      ESIfGuardSqrt a f ->
        let ea = go sc nextLet outerVar letEnv mRed a
            ef = go sc nextLet outerVar letEnv mRed f
         in mkIf (mkCmp CGe ea (mkLit (0.0 :: Double))) (mkUnOp USqrt ea) ef
      ESIfIxZero t f ->
        mkIf (mkCmp CEq (mkOrd (RIxVar outerVar sh)) (mkLit (0 :: Int64))) (go sc nextLet outerVar letEnv mRed t) (go sc nextLet outerVar letEnv mRed f)
      ESReduceInv mc rLen bodySpec ->
        let mon = reifyMonoidChoice mc
            evalR :: forall k. SIx (IxFin k) -> RawExpr m Double
            evalR rSh =
              withFresh sc $ \bRv scR ->
                let rv = nameOf bRv
                    rVal = mkBinOp BMul (mkCast (mkOrd (RIxVar rv rSh))) (mkLit (0.125 :: Double))
                    -- Replace outerVar reads with invariant const index so this reduction is genuinely loop-invariant!
                    bInv = goInv scR (nextLet + 1) (IM.map sinkName letEnv) rv rSh rVal bodySpec
                 in mkReduce mon rSh bRv bInv
         in if rLen >= 16 then evalR (six @(IxFin 16)) else evalR (six @(IxFin 4))
      ESReduceVar mc rLen bodySpec ->
        let mon = reifyMonoidChoice mc
            evalR :: forall k. SIx (IxFin k) -> RawExpr m Double
            evalR rSh =
              withFresh sc $ \bRv scR ->
                let rv = nameOf bRv
                    rVal = mkBinOp BMul (mkCast (mkOrd (RIxVar rv rSh))) (mkLit (0.125 :: Double))
                    bVar = go scR (nextLet + 1) (sinkName outerVar) (IM.map sinkName letEnv) (Just (rv, rVal)) bodySpec
                 in mkReduce mon rSh bRv bVar
         in if rLen >= 16 then evalR (six @(IxFin 16)) else evalR (six @(IxFin 4))
      ESRunSTScalarLoop nIters initSpec ->
        withOpenedScope sc $ \scST ->
          let (accRef, scST1) = unsafeFreshBinderIn scST
              (cntRef, _) = unsafeFreshBinderIn scST1
              initE = sinkExpr (go sc nextLet outerVar letEnv mRed initSpec)
              -- Bounded STWhile loop that executes nIters times (including 0 times!)
              condE = mkCmp CLt (mkReadSTRef cntRef) (mkLit (fromIntegral nIters :: Int64))
              bodyStms =
                [ STWriteRef accRef (mkBinOp BAdd (mkBinOp BMul (mkReadSTRef accRef) (mkLit (0.5 :: Double))) (mkLit (0.25 :: Double))),
                  STWriteRef cntRef (mkBinOp BAdd (mkReadSTRef cntRef) (mkLit (1 :: Int64)))
                ]
              stms =
                [ STNewRef accRef initE,
                  STNewRef cntRef (mkLit (0 :: Int64)),
                  STWhile condE bodyStms
                ]
           in mkRunSTScalar (STProgram stms (RawExprS (mkReadSTRef accRef)))

    -- Compile an expression inside an invariant reduction (no reference to outerVar!)
    goInv ::
      forall m k.
      (Distinct m) =>
      Scope m ->
      Int ->
      IM.IntMap (Name ScR m) ->
      Name IxR m ->
      SIx (IxFin k) ->
      RawExpr m Double ->
      ExprSpec ->
      RawExpr m Double
    goInv sc nextLet letEnv rv rSh rVal = \case
      ESConst c -> mkLit c
      ESIxOrd -> rVal
      ESReadIn idx _ ->
        -- Index input using rv mod 4 (purely dependent on rv, NOT outerVar!)
        let idxE = mkBinOp BRem (mkOrd (RIxVar rv rSh)) (mkLit (4 :: Int64))
         in mkIndex (pickIn idx) (RIxFromOrd sh idxE)
      ESReadConstIdx idx k -> mkIndex (pickIn idx) (mkConstIx k)
      ESNeg a -> mkUnOp UNeg (goInv sc nextLet letEnv rv rSh rVal a)
      ESAbs a -> mkUnOp UAbs (goInv sc nextLet letEnv rv rSh rVal a)
      ESSin a -> mkUnOp USin (goInv sc nextLet letEnv rv rSh rVal a)
      ESCos a -> mkUnOp UCos (goInv sc nextLet letEnv rv rSh rVal a)
      ESExpClamp a -> mkUnOp UExp (mkBinOp BMul (mkLit (0.25 :: Double)) (mkUnOp USin (goInv sc nextLet letEnv rv rSh rVal a)))
      ESAdd a b -> mkBinOp BAdd (goInv sc nextLet letEnv rv rSh rVal a) (goInv sc nextLet letEnv rv rSh rVal b)
      ESSub a b -> mkBinOp BSub (goInv sc nextLet letEnv rv rSh rVal a) (goInv sc nextLet letEnv rv rSh rVal b)
      ESMul a b -> mkBinOp BMul (goInv sc nextLet letEnv rv rSh rVal a) (goInv sc nextLet letEnv rv rSh rVal b)
      ESDivSafe a b ->
        mkBinOp BDiv (goInv sc nextLet letEnv rv rSh rVal a) (mkBinOp BAdd (mkUnOp UAbs (goInv sc nextLet letEnv rv rSh rVal b)) (mkLit (0.5 :: Double)))
      ESDupCSE a b ->
        let ea = goInv sc nextLet letEnv rv rSh rVal a
            eb = goInv sc nextLet letEnv rv rSh rVal b
         in mkBinOp BAdd (mkBinOp BAdd (mkBinOp BMul ea ea) ea) eb
      ESLetBind rhs body ->
        let er = goInv sc (nextLet + 1) letEnv rv rSh rVal rhs
         in withFresh sc $ \bLet scL ->
              let letEnv' = IM.insert nextLet (nameOf bLet) (IM.map sinkName letEnv)
                  eb = goInv scL (nextLet + 1) letEnv' (sinkName rv) rSh (sinkExpr rVal) body
               in mkLet bLet er eb
      ESRefLet v ->
        case IM.lookup v letEnv of
          Just nm -> mkScalarVar nm "t"
          Nothing -> rVal
      ESSelect c t f ->
        mkSelect
          (mkCmp CGt (goInv sc nextLet letEnv rv rSh rVal c) (mkLit (0.0 :: Double)))
          (goInv sc nextLet letEnv rv rSh rVal t)
          (goInv sc nextLet letEnv rv rSh rVal f)
      ESIfGuardDiv d n f ->
        let ed = goInv sc nextLet letEnv rv rSh rVal d
            en = goInv sc nextLet letEnv rv rSh rVal n
            ef = goInv sc nextLet letEnv rv rSh rVal f
         in mkIf (mkCmp CGt (mkUnOp UAbs ed) (mkLit (0.25 :: Double))) (mkBinOp BDiv en ed) ef
      ESIfGuardLog a f ->
        let ea = goInv sc nextLet letEnv rv rSh rVal a
            ef = goInv sc nextLet letEnv rv rSh rVal f
         in mkIf (mkCmp CGt ea (mkLit (0.05 :: Double))) (mkUnOp ULog ea) ef
      ESIfGuardSqrt a f ->
        let ea = goInv sc nextLet letEnv rv rSh rVal a
            ef = goInv sc nextLet letEnv rv rSh rVal f
         in mkIf (mkCmp CGe ea (mkLit (0.0 :: Double))) (mkUnOp USqrt ea) ef
      ESIfIxZero t f ->
        mkIf (mkCmp CEq (mkOrd (RIxVar rv rSh)) (mkLit (0 :: Int64))) (goInv sc nextLet letEnv rv rSh rVal t) (goInv sc nextLet letEnv rv rSh rVal f)
      ESReduceInv {} -> rVal
      ESReduceVar {} -> rVal
      ESRunSTScalarLoop _ initS -> goInv sc nextLet letEnv rv rSh rVal initS

--------------------------------------------------------------------------------
-- 2. 1D Multi-Stage Tensor DAG Specs (`Dag1DSpec`, shape `IxFin 8`)
--------------------------------------------------------------------------------

data SemiringChoice = SRStd | SRTropMax | SRTropMin | SRLog
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data Stage1DSpec
  = S1For !Int !Int !ExprSpec -- combine earlier nodes a, b via ExprSpec
  | S1Rev !Int -- NReindex IsoRev
  | S1Shift !Int !Int -- NReindex IsoShift k
  | S1WindowSum !Int !Int -- window1DTab (size 3, pad 1) + sum over tap (exercises EGuardedAffine!)
  | S1Scan !Int !Double !Double -- NScan: carry' = alpha * carry + beta * x
  | S1AssocScan !MonoidChoice !Int -- NAssocScan
  | S1Scatter !MonoidChoice !Int !Int -- NScatter (dst = (i * stride + off) mod 8)
  | S1RunAccum !Int !Int -- NRunAccum with AccumParFor + AccumWhen
  | S1DotBroadcast !Int !Int -- closed inner dot product (EReduce) broadcast into NFor (tests NFor closed reduce hoisting!)
  | S1RunSTSimple !Int !Bool -- NRunST: copy, mutate in STFor or STParFor, freeze
  | S1Annotate !Int !Int -- NAnnotate with tag
  deriving stock (Eq, Show)

data Dag1DSpec = Dag1DSpec
  { d1Stages :: ![Stage1DSpec],
    d1OutIndices :: ![Int] -- 1..3 output stage indices (modulo available nodes)
  }
  deriving stock (Eq, Show)

genStage1DSpec :: Int -> Gen Stage1DSpec
genStage1DSpec numAvail =
  let pickNode = Gen.int (Range.linear 0 (numAvail - 1))
   in Gen.frequency
        [ (6, S1For <$> pickNode <*> pickNode <*> genExprSpec 2 True True),
          (2, S1Rev <$> pickNode),
          (2, S1Shift <$> pickNode <*> Gen.int (Range.linear 1 7)),
          (3, S1WindowSum <$> pickNode <*> Gen.int (Range.linear 1 3)),
          (2, S1Scan <$> pickNode <*> Gen.element [0.25, 0.5, -0.5] <*> Gen.element [0.5, 1.0]),
          (3, S1AssocScan <$> Gen.element [MonSum, MonMax, MonMin, MonLSE] <*> pickNode),
          (2, S1Scatter <$> Gen.element [MonSum, MonMax] <*> pickNode <*> Gen.int (Range.linear 1 5)),
          (2, S1RunAccum <$> pickNode <*> Gen.int (Range.linear 0 4)),
          (3, S1DotBroadcast <$> pickNode <*> pickNode),
          (2, S1RunSTSimple <$> pickNode <*> Gen.bool),
          (1, S1Annotate <$> pickNode <*> Gen.int (Range.linear 0 3))
        ]

genDag1DSpec :: Int -> Int -> Gen Dag1DSpec
genDag1DSpec minStages maxStages = do
  nStages <- Gen.int (Range.linear minStages maxStages)
  stages <- go 2 nStages []
  nOuts <- Gen.int (Range.linear 1 3)
  let total = 2 + nStages
  outIdxs <- Gen.list (Range.singleton nOuts) (Gen.int (Range.linear 2 (total - 1)))
  pure (Dag1DSpec stages outIdxs)
  where
    go _ 0 acc = pure (reverse acc)
    go avail k acc = do
      st <- genStage1DSpec avail
      go (avail + 1) (k - 1) (st : acc)

compileDag1DNodes :: Dag1DSpec -> [RawNode VoidS (IxFin 8) Double]
compileDag1DNodes spec =
  let sh8 = six @(IxFin 8)
      in0 :: RawNode VoidS (IxFin 8) Double
      in0 = mkInput "x0" sh8
      in1 :: RawNode VoidS (IxFin 8) Double
      in1 = mkInput "x1" sh8
      step nodes st =
        let pick i = nodes !! (i `mod` length nodes)
            newN = case st of
              S1For a b es ->
                withFresh emptyScope $ \b0 sc1 ->
                  mkFor sh8 b0 (compileExprSpec sc1 sh8 (nameOf b0) (pick a) (pick b) es)
              S1Rev a ->
                mkReindex (MorphIso ixRev) (pick a)
              S1Shift a k ->
                mkReindex (MorphIso (ixShift k)) (pick a)
              S1WindowSum a stride ->
                let winAff = ixWindow1D @(IxFin 8) @(IxFin 3) @(IxFin 8) (max 1 stride) 1 1
                    winN = mkReindex (MorphAffine winAff) (pick a)
                    sh3 = six @(IxFin 3)
                 in withFresh emptyScope $ \b0 sc1 ->
                      withFresh sc1 $ \b1 _ ->
                        let body =
                              mkReduce
                                (reifyMonoidChoice MonSum)
                                sh3
                                b1
                                (mkBinOp BMul (mkIndex (sinkClosedNode winN) (RIxPair (RIxVar (sinkName (nameOf b0)) sh8) (RIxVar (nameOf b1) sh3))) (mkBinOp BAdd (mkCast (mkOrd (RIxVar (nameOf b1) sh3))) (mkLit (1.0 :: Double))))
                         in mkFor sh8 b0 body
              S1Scan a alpha beta ->
                withFresh2 emptyScope $ \bC bX _ ->
                  mkScan
                    sh8
                    (mkLit (0.0 :: Double))
                    (pick a)
                    bC
                    bX
                    (mkBinOp BAdd (mkBinOp BMul (mkLit alpha) (sinkExpr (mkScalarVar (nameOf bC) "c"))) (mkBinOp BMul (mkLit beta) (mkScalarVar (nameOf bX) "x")))
              S1AssocScan mc a ->
                mkAssocScan (reifyMonoidChoice mc) sh8 (pick a)
              S1Scatter mc a stride ->
                let effStride = case mc of
                      MonSum -> stride
                      _ -> if even stride then stride + 1 else stride
                 in withFresh emptyScope $ \b0 _ ->
                      let dstOrd = mkBinOp BRem (mkBinOp BAdd (mkBinOp BMul (mkOrd (RIxVar (nameOf b0) sh8)) (mkLit (fromIntegral effStride :: Int64))) (mkLit (1 :: Int64))) (mkLit (8 :: Int64))
                       in mkScatter (reifyMonoidChoice mc) sh8 sh8 b0 (RIxFromOrd sh8 dstOrd) (mkIndex (sinkClosedNode (pick a)) (RIxVar (nameOf b0) sh8))
              S1RunAccum a thresh ->
                withFresh emptyScope $ \b0 _ ->
                  let src = sinkClosedNode (pick a)
                      cond = mkCmp CGe (mkOrd (RIxVar (nameOf b0) sh8)) (mkLit (fromIntegral thresh :: Int64))
                      dstOrd = mkBinOp BRem (mkBinOp BAdd (mkOrd (RIxVar (nameOf b0) sh8)) (mkLit (3 :: Int64))) (mkLit (8 :: Int64))
                      stms =
                        [ AccumParFor
                            sh8
                            b0
                            [ AccumWhen cond [AccumWrite (RIxFromOrd sh8 dstOrd) (mkIndex src (RIxVar (nameOf b0) sh8))]
                            ]
                        ]
                   in mkRunAccum (reifyMonoidChoice MonSum) sh8 (AccumProgram stms)
              S1DotBroadcast a b ->
                let na = pick a
                    nb = pick b
                 in withFresh emptyScope $ \b0 sc1 ->
                      withFresh sc1 $ \b1 _ ->
                        let dotE =
                              mkReduce
                                (reifyMonoidChoice MonSum)
                                sh8
                                b1
                                (mkBinOp BMul (mkIndex (sinkClosedNode na) (RIxVar (nameOf b1) sh8)) (mkIndex (sinkClosedNode nb) (RIxVar (nameOf b1) sh8)))
                         in mkFor sh8 b0 (mkBinOp BAdd (mkIndex (sinkClosedNode na) (RIxVar (nameOf b0) sh8)) (mkBinOp BMul (mkLit (0.1 :: Double)) dotE))
              S1RunSTSimple a usePar ->
                withOpenedScope emptyScope $ \scST ->
                  let (mt0, scST1) = unsafeFreshBinderIn scST
                      src = sinkClosedNode (pick a)
                      loopStmt =
                        withFresh scST1 $ \b0 _ ->
                          let mt0' = sinkName mt0
                              ix0 = RIxVar (nameOf b0) sh8
                           in if usePar
                                then
                                  STParFor
                                    sh8
                                    b0
                                    [ STWriteMTab mt0' sh8 ix0 (mkBinOp BAdd (mkBinOp BMul (mkReadMTab mt0' sh8 ix0) (mkLit (1.5 :: Double))) (mkLit (0.25 :: Double)))
                                    ]
                                else
                                  STFor
                                    sh8
                                    b0
                                    [ STWriteMTab mt0' sh8 ix0 (mkBinOp BAdd (mkReadMTab mt0' sh8 ix0) (mkLit (0.5 :: Double)))
                                    ]
                      stms = [STNewMTab mt0 sh8 src, loopStmt]
                   in mkRunST sh8 (STProgram stms mt0)
              S1Annotate a tagId ->
                let attrs = insertPrimAttr primTagAttrKey (Text.pack ("tag_" <> show tagId)) emptyPrimAttrs
                 in mkAnnotateNode attrs (pick a)
         in nodes <> [newN]
   in foldl step [in0, in1] (d1Stages spec)

compileDag1DSpec :: Dag1DSpec -> RawNode VoidS (IxFin 8) Double
compileDag1DSpec spec =
  let nodes = compileDag1DNodes spec
   in last nodes

compileDag1DMulti :: Dag1DSpec -> [SomeRawNode]
compileDag1DMulti spec =
  let nodes = compileDag1DNodes spec
      n = length nodes
      idxs = if null (d1OutIndices spec) then [n - 1] else d1OutIndices spec
   in [SomeRawNode (nodes !! (i `mod` n)) | i <- idxs]

genHostInputs1D :: Gen HostInputMap
genHostInputs1D = do
  xs0 <- Gen.list (Range.singleton 8) genSmallDouble
  xs1 <- Gen.list (Range.singleton 8) genSmallDouble
  pure
    . bindHostInput @(IxFin 8) "x0" (VS.fromList xs0)
    . bindHostInput @(IxFin 8) "x1" (VS.fromList xs1)
    $ emptyHostInputs

forAllHostInputs1D :: (Monad m) => PropertyT m HostInputMap
forAllHostInputs1D = do
  (xs0, xs1) <-
    forAll $
      (,)
        <$> Gen.list (Range.singleton 8) genSmallDouble
        <*> Gen.list (Range.singleton 8) genSmallDouble
  pure
    . bindHostInput @(IxFin 8) "x0" (VS.fromList xs0)
    . bindHostInput @(IxFin 8) "x1" (VS.fromList xs1)
    $ emptyHostInputs

--------------------------------------------------------------------------------
-- 3. 2D Matrix / Contraction / Row-Local / Virtual-Fusion DAG Specs (`4 x 4`)
--------------------------------------------------------------------------------

type Mat4 = IxProd (IxFin 4) (IxFin 4)

data Stage2DSpec
  = S2Elem !Int !Int !Double !Double -- a * alpha + b * beta
  | S2Transpose !Int -- IsoSwap
  | S2Contract !SemiringChoice !Int !Int -- 2-op matmul in chosen semiring
  | S2ContractVirt !SemiringChoice !Int !Int !Double !Double !Double -- virtual prologue A/B + matmul + epilogue
  | S2RowNorm !Int -- 2D row-wise map -> row sum/max -> normalize (triggers fuseRowLocalChains!)
  | S2LayoutHint !Int !Bool -- NAnnotate with colMajor (True) or rowMajor (False) layout hint
  | S2STUpdate !Int !Bool -- NRunST in-place mutate on 4x4 matrix (triggers findInPlaceSTHandoffs!)
  deriving stock (Eq, Show)

data Dag2DSpec = Dag2DSpec
  { d2Stages :: ![Stage2DSpec]
  }
  deriving stock (Eq, Show)

genDag2DSpec :: Int -> Int -> Gen Dag2DSpec
genDag2DSpec minS maxS = do
  nS <- Gen.int (Range.linear minS maxS)
  stages <- go 2 nS []
  pure (Dag2DSpec stages)
  where
    go _ 0 acc = pure (reverse acc)
    go avail k acc = do
      let pick = Gen.int (Range.linear 0 (avail - 1))
      st <-
        Gen.frequency
          [ (4, S2Elem <$> pick <*> pick <*> Gen.element [0.5, 1.0, -0.5] <*> Gen.element [0.25, 0.5, -0.25]),
            (3, S2Transpose <$> pick),
            (3, S2Contract <$> Gen.enumBounded <*> pick <*> pick),
            (3, S2ContractVirt <$> Gen.enumBounded <*> pick <*> pick <*> Gen.element [0.5, 1.25] <*> Gen.element [0.25, -0.25] <*> Gen.element [0.5, 1.0]),
            (3, S2RowNorm <$> pick),
            (2, S2LayoutHint <$> pick <*> Gen.bool),
            (2, S2STUpdate <$> pick <*> Gen.bool)
          ]
      go (avail + 1) (k - 1) (st : acc)

semiringOf :: SemiringChoice -> SomeSemiring Double
semiringOf = \case
  SRStd -> someSemiring @StandardSR @Double
  SRTropMax -> someSemiring @TropicalMaxSR @Double
  SRTropMin -> someSemiring @TropicalMinSR @Double
  SRLog -> someSemiring @LogSR @Double

mkMatmulNode :: SemiringChoice -> RawNode VoidS Mat4 Double -> RawNode VoidS Mat4 Double -> RawNode VoidS Mat4 Double
mkMatmulNode src a b =
  let sh44 = six @Mat4
      verts = Map.fromList [(0, DimStatic 4), (1, DimStatic 4), (2, DimStatic 4)]
      spec =
        ContractSpec
          { csOutShape = sh44,
            csOutLabels = [0, 2],
            csVertices = verts,
            csOperands = [ContractOperand a [0, 1], ContractOperand b [1, 2]]
          }
   in mkContract (semiringOf src) spec

compileDag2DSpec :: Dag2DSpec -> RawNode VoidS Mat4 Double
compileDag2DSpec spec =
  let sh44 = six @Mat4
      sh4 = six @(IxFin 4)
      m0 = mkInput "m0" sh44
      m1 = mkInput "m1" sh44
      step nodes st =
        let pick i = nodes !! (i `mod` length nodes)
            newN = case st of
              S2Elem a b al be ->
                withFresh emptyScope $ \b0 _ ->
                  mkFor sh44 b0 $
                    mkBinOp
                      BAdd
                      (mkBinOp BMul (mkLit al) (mkIndex (sinkClosedNode (pick a)) (RIxVar (nameOf b0) sh44)))
                      (mkBinOp BMul (mkLit be) (mkIndex (sinkClosedNode (pick b)) (RIxVar (nameOf b0) sh44)))
              S2Transpose a ->
                mkReindex (MorphIso ixSwap) (pick a)
              S2Contract src a b ->
                mkMatmulNode src (pick a) (pick b)
              S2ContractVirt src a b sA sB sE ->
                let aVirt =
                      withFresh emptyScope $ \b0 _ ->
                        mkFor sh44 b0 (mkBinOp BAdd (mkBinOp BMul (mkIndex (sinkClosedNode (pick a)) (RIxVar (nameOf b0) sh44)) (mkLit sA)) (mkLit (0.125 :: Double)))
                    bVirt =
                      withFresh emptyScope $ \b0 _ ->
                        mkFor sh44 b0 (mkBinOp BAdd (mkIndex (sinkClosedNode (pick b)) (RIxVar (nameOf b0) sh44)) (mkLit sB))
                    mm = mkMatmulNode src aVirt bVirt
                 in withFresh emptyScope $ \b0 _ ->
                      mkFor sh44 b0 (mkBinOp BAdd (mkBinOp BMul (mkIndex (sinkClosedNode mm) (RIxVar (nameOf b0) sh44)) (mkLit sE)) (mkLit (0.25 :: Double)))
              S2RowNorm a ->
                let shifted =
                      withFresh emptyScope $ \b0 _ ->
                        mkFor sh44 b0 $
                          mkBinOp BAdd (mkIndex (sinkClosedNode (pick a)) (RIxVar (nameOf b0) sh44)) (mkLit (0.1 :: Double))
                    rowMax =
                      withFresh emptyScope $ \b0 sc1 ->
                        withFresh sc1 $ \b1 _ ->
                          mkFor sh4 b0 $
                            mkReduce (reifyMonoidChoice MonMax) sh4 b1 (mkIndex (sinkClosedNode shifted) (RIxPair (RIxVar (sinkName (nameOf b0)) sh4) (RIxVar (nameOf b1) sh4)))
                    exps =
                      withFresh emptyScope $ \b0 _ ->
                        mkFor sh44 b0 $
                          mkUnOp UExp (mkBinOp BSub (mkIndex (sinkClosedNode shifted) (RIxVar (nameOf b0) sh44)) (mkIndex (sinkClosedNode rowMax) (RIxFst (RIxVar (nameOf b0) sh44))))
                    rowSum =
                      withFresh emptyScope $ \b0 sc1 ->
                        withFresh sc1 $ \b1 _ ->
                          mkFor sh4 b0 $
                            mkReduce (reifyMonoidChoice MonSum) sh4 b1 (mkIndex (sinkClosedNode exps) (RIxPair (RIxVar (sinkName (nameOf b0)) sh4) (RIxVar (nameOf b1) sh4)))
                 in withFresh emptyScope $ \b0 _ ->
                      mkFor sh44 b0 $
                        mkBinOp BDiv (mkIndex (sinkClosedNode exps) (RIxVar (nameOf b0) sh44)) (mkIndex (sinkClosedNode rowSum) (RIxFst (RIxVar (nameOf b0) sh44)))
              S2LayoutHint a useCol ->
                let lay = if useCol then colMajorLayout 2 else rowMajorLayout 2
                    attrs = insertPrimAttr layoutHintAttrKey lay emptyPrimAttrs
                 in mkAnnotateNode attrs (pick a)
              S2STUpdate a usePar ->
                withOpenedScope emptyScope $ \scST ->
                  let (mt0, scST1) = unsafeFreshBinderIn scST
                      src = sinkClosedNode (pick a)
                      loopS =
                        withFresh scST1 $ \b0 _ ->
                          let mt0' = sinkName mt0
                              ix0 = RIxVar (nameOf b0) sh44
                           in if usePar
                                then
                                  STParFor
                                    sh44
                                    b0
                                    [ STWriteMTab mt0' sh44 ix0 (mkBinOp BAdd (mkBinOp BMul (mkReadMTab mt0' sh44 ix0) (mkLit (0.75 :: Double))) (mkLit (0.5 :: Double)))
                                    ]
                                else
                                  STFor
                                    sh44
                                    b0
                                    [ STWriteMTab mt0' sh44 ix0 (mkBinOp BSub (mkReadMTab mt0' sh44 ix0) (mkLit (0.25 :: Double)))
                                    ]
                   in mkRunST sh44 (STProgram [STNewMTab mt0 sh44 src, loopS] mt0)
         in nodes <> [newN]
   in last (foldl step [m0, m1] (d2Stages spec))

genHostInputs2D :: Gen HostInputMap
genHostInputs2D = do
  xs0 <- Gen.list (Range.singleton 16) genSmallDouble
  xs1 <- Gen.list (Range.singleton 16) genSmallDouble
  pure
    . bindHostInput @Mat4 "m0" (VS.fromList xs0)
    . bindHostInput @Mat4 "m1" (VS.fromList xs1)
    $ emptyHostInputs

forAllHostInputs2D :: (Monad m) => PropertyT m HostInputMap
forAllHostInputs2D = do
  (xs0, xs1) <-
    forAll $
      (,)
        <$> Gen.list (Range.singleton 16) genSmallDouble
        <*> Gen.list (Range.singleton 16) genSmallDouble
  pure
    . bindHostInput @Mat4 "m0" (VS.fromList xs0)
    . bindHostInput @Mat4 "m1" (VS.fromList xs1)
    $ emptyHostInputs

--------------------------------------------------------------------------------
-- 4. Stateful TensorST Program Specs (for ST LICM & ST Plan Properties)
--------------------------------------------------------------------------------

data STOpSpec
  = STOWriteRefMut !Bool -- True = write inside STFor (invalidates LICM on ref0!), False = read-only ref0
  | STOWriteMTabMut !Int !Bool -- mtab id (0 or 1), True = mutate inside loop (blocks LICM on that mtab!)
  | STOWhileCount !Int !Bool -- STWhile with n iters (including 0!), reads invariant & variant reduce
  | STOWhenGuard !Bool -- STWhen (guarded division inside ST!)
  | STOParForScale !Int -- STParFor writing mtab0 using ref0 + invariant/variant reduce
  | STOReduceIntoRef !MonoidChoice !Int -- STReduce over mtab into ref0
  deriving stock (Eq, Show)

newtype STProgSpec = STProgSpec {stpOps :: [STOpSpec]}
  deriving stock (Eq, Show)

genSTProgSpec :: Gen STProgSpec
genSTProgSpec =
  STProgSpec
    <$> Gen.list
      (Range.linear 2 5)
      ( Gen.choice
          [ STOWriteRefMut <$> Gen.bool,
            STOWriteMTabMut <$> Gen.int (Range.linear 0 1) <*> Gen.bool,
            STOWhileCount <$> Gen.int (Range.linear 0 4) <*> Gen.bool,
            STOWhenGuard <$> Gen.bool,
            STOParForScale <$> Gen.int (Range.linear 0 1),
            STOReduceIntoRef <$> Gen.element [MonSum, MonMax] <*> Gen.int (Range.linear 0 1)
          ]
      )

compileSTProgSpec :: STProgSpec -> RawNode VoidS (IxFin 8) Double
compileSTProgSpec (STProgSpec ops) =
  let sh8 = six @(IxFin 8)
      in0 :: RawNode VoidS (IxFin 8) Double
      in0 = mkInput "x0" sh8
      in1 :: RawNode VoidS (IxFin 8) Double
      in1 = mkInput "x1" sh8
   in withOpenedScope emptyScope $ \sc0 ->
        let (mt0, sc1) = unsafeFreshBinderIn sc0
            (mt1, sc2) = unsafeFreshBinderIn sc1
            (ref0, sc3) = unsafeFreshBinderIn sc2
            (ref1, sc4) = unsafeFreshBinderIn sc3
            pickMt :: (DExt l m) => Name MTabR l -> Name MTabR l -> Int -> Name MTabR m
            pickMt t0 _ 0 = sinkName t0
            pickMt _ t1 _ = sinkName t1
            initStms =
              [ STNewMTab mt0 sh8 (sinkClosedNode in0),
                STNewMTab mt1 sh8 (sinkClosedNode in1),
                STNewRef ref0 (mkLit (1.0 :: Double)),
                STNewRef ref1 (mkLit (0 :: Int64))
              ]
            invRedIn1 :: (Distinct m) => Scope m -> RawExpr m Double
            invRedIn1 scM =
              withFresh scM $ \bR _ ->
                mkReduce (reifyMonoidChoice MonSum) sh8 bR (mkIndex (sinkClosedNode in1) (RIxVar (nameOf bR) sh8))
            redMTab :: (Distinct m) => Scope m -> Name MTabR m -> RawExpr m Double
            redMTab scM tid =
              withFresh scM $ \bR _ ->
                mkReduce (reifyMonoidChoice MonSum) sh8 bR (mkReadMTab (sinkName tid) sh8 (RIxVar (nameOf bR) sh8))
            compileOp = \case
              STOWriteRefMut mutRef ->
                withFresh sc4 $ \b0 scB ->
                  let r0 = sinkName ref0
                      t0 = sinkName mt0
                      ix0 = RIxVar (nameOf b0) sh8
                   in STFor
                        sh8
                        b0
                        ( [STWriteRef r0 (mkBinOp BAdd (mkReadSTRef r0) (mkLit (0.25 :: Double))) | mutRef]
                            <> [ STWriteMTab
                                   t0
                                   sh8
                                   ix0
                                   (mkBinOp BAdd (mkReadMTab t0 sh8 ix0) (mkBinOp BAdd (mkReadSTRef r0) (mkBinOp BMul (mkLit (0.1 :: Double)) (invRedIn1 scB))))
                               ]
                        )
              STOWriteMTabMut tid mutTab ->
                withFresh sc4 $ \b1 scB ->
                  let t0 = sinkName mt0
                      tSel = pickMt mt0 mt1 tid
                      ix1 = RIxVar (nameOf b1) sh8
                   in STFor
                        sh8
                        b1
                        ( [ STWriteMTab tSel sh8 ix1 (mkBinOp BAdd (mkReadMTab tSel sh8 ix1) (mkLit (0.5 :: Double)))
                            | mutTab
                          ]
                            <> [ STWriteMTab
                                   t0
                                   sh8
                                   ix1
                                   (mkBinOp BAdd (mkReadMTab t0 sh8 ix1) (mkBinOp BMul (mkLit (0.1 :: Double)) (redMTab scB tSel)))
                               ]
                        )
              STOWhileCount nIters mutMTab0 ->
                withFresh sc4 $ \b2 scB ->
                  let r1 = sinkName ref1
                      t0 = sinkName mt0
                      tSel = if mutMTab0 then sinkName mt0 else sinkName mt1
                      idxE = RIxFromOrd sh8 (mkBinOp BRem (mkReadSTRef r1) (mkLit (8 :: Int64)))
                   in STFor
                        (six @(IxFin 1))
                        b2
                        [ STWriteRef r1 (mkLit (0 :: Int64)),
                          STWhile
                            (mkCmp CLt (mkReadSTRef r1) (mkLit (fromIntegral nIters :: Int64)))
                            ( [ STWriteMTab
                                  t0
                                  sh8
                                  idxE
                                  (mkBinOp BAdd (mkReadMTab t0 sh8 idxE) (mkBinOp BMul (mkLit (0.1 :: Double)) (redMTab scB tSel)))
                              ]
                                <> [STWriteRef r1 (mkBinOp BAdd (mkReadSTRef r1) (mkLit (1 :: Int64)))]
                            )
                        ]
              STOWhenGuard guardTrue ->
                let denom = if guardTrue then mkLit (2.0 :: Double) else mkLit (0.0 :: Double)
                    cond = mkCmp CGt (mkUnOp UAbs denom) (mkLit (0.5 :: Double))
                 in STWhen
                      cond
                      [ STWriteMTab mt0 sh8 (RIxConst 0 sh8) (mkBinOp BAdd (mkReadMTab mt0 sh8 (RIxConst 0 sh8)) (mkBinOp BDiv (mkLit (1.0 :: Double)) denom))
                      ]
              STOParForScale tid ->
                withFresh sc4 $ \b3 _ ->
                  let t0 = sinkName mt0
                      tSel = pickMt mt0 mt1 tid
                      r0 = sinkName ref0
                      ix3 = RIxVar (nameOf b3) sh8
                   in STParFor
                        sh8
                        b3
                        [ STWriteMTab
                            t0
                            sh8
                            ix3
                            (mkBinOp BAdd (mkReadMTab tSel sh8 ix3) (mkBinOp BMul (mkReadSTRef r0) (mkLit (0.25 :: Double))))
                        ]
              STOReduceIntoRef mc tid ->
                withFresh sc4 $ \b4 _ ->
                  let tSel = pickMt mt0 mt1 tid
                   in STReduce (reifyMonoidChoice mc) sh8 b4 (mkReadMTab tSel sh8 (RIxVar (nameOf b4) sh8)) ref0
         in mkRunST sh8 (STProgram (initStms <> map compileOp ops) mt0)

--------------------------------------------------------------------------------
-- 5. Iterate Spec (for `splitClusterPlanInvariant` & Phase-2 Order Properties)
--------------------------------------------------------------------------------

data IterateSpec = IterateSpec
  { itSteps :: !Int,
    itInvDepth :: !Int,
    itVarDepth :: !Int,
    itUseSTInLoop :: !Bool,
    itUseSharedInv :: !Bool
  }
  deriving stock (Eq, Show)

genIterateSpec :: Gen IterateSpec
genIterateSpec =
  IterateSpec
    <$> Gen.int (Range.linear 2 6)
    <*> Gen.int (Range.linear 1 4)
    <*> Gen.int (Range.linear 1 4)
    <*> Gen.bool
    <*> Gen.bool

compileIterateSpec :: IterateSpec -> RawNode VoidS (IxSum (IxFin 8) (IxProd (IxFin 4) (IxFin 2))) Double
compileIterateSpec spec =
  let sh8 = six @(IxFin 8)
      sh4 = six @(IxFin 4)
      sh2 = six @(IxFin 2)
      shOut = SIxSum sh8 sh2
      ctx0 :: RawNode VoidS (IxFin 8) Double
      ctx0 = mkInput "x0" sh8
      initN = mkInput "x1" sh8
      -- Inside stepBody: context input is iterCtxInputName 0, state is iterStateInputName, step is iterStepInputName
      symCtx :: RawNode VoidS (IxFin 8) Double
      symCtx = mkInput (iterCtxInputName 0) sh8
      symSt :: RawNode VoidS (IxFin 8) Double
      symSt = mkInput iterStateInputName sh8
      symT :: RawNode VoidS IxUnit Int64
      symT = mkInput iterStepInputName SIxUnit
      -- Build multi-stage loop-INVARIANT chain (depends ONLY on symCtx)
      mkInvChain :: Int -> RawNode VoidS (IxFin 8) Double -> RawNode VoidS (IxFin 8) Double
      mkInvChain 0 n = n
      mkInvChain k n =
        let n' =
              withFresh emptyScope $ \b0 sc1 ->
                withFresh sc1 $ \b1 _ ->
                  mkFor sh8 b0 $
                    mkBinOp
                      BAdd
                      (mkUnOp USin (mkIndex (sinkClosedNode n) (RIxVar (nameOf b0) sh8)))
                      (mkBinOp BMul (mkLit (0.1 * fromIntegral k :: Double)) (mkReduce (reifyMonoidChoice MonSum) sh8 b1 (mkIndex (sinkClosedNode n) (RIxVar (nameOf b1) sh8))))
         in mkInvChain (k - 1) n'
      invA = mkInvChain (itInvDepth spec) symCtx
      invB =
        if itUseSharedInv spec
          then
            withFresh emptyScope $ \b0 _ ->
              mkFor sh8 b0 (mkBinOp BAdd (mkIndex (sinkClosedNode invA) (RIxVar (nameOf b0) sh8)) (mkUnOp UCos (mkIndex (sinkClosedNode symCtx) (RIxVar (nameOf b0) sh8))))
          else invA
      -- Build loop-VARIANT chain depending on symSt, symT, invA, invB
      mkVarChain :: Int -> RawNode VoidS (IxFin 8) Double -> RawNode VoidS (IxFin 8) Double
      mkVarChain 0 n = n
      mkVarChain k n =
        let n' =
              withFresh emptyScope $ \b0 _ ->
                let tScale = mkBinOp BMul (mkCast (mkIndex (sinkClosedNode symT) (RIxConst 0 SIxUnit))) (mkLit (0.05 :: Double))
                 in mkFor sh8 b0 $
                      mkBinOp
                        BAdd
                        (mkBinOp BMul (mkLit (0.5 :: Double)) (mkIndex (sinkClosedNode n) (RIxVar (nameOf b0) sh8)))
                        (mkBinOp BAdd (mkBinOp BMul (mkLit (0.25 :: Double)) (mkIndex (sinkClosedNode invB) (RIxVar (nameOf b0) sh8))) (mkBinOp BMul (mkLit (0.1 * fromIntegral k :: Double)) tScale))
         in mkVarChain (k - 1) n'
      varBase = mkVarChain (itVarDepth spec) symSt
      nxtSt =
        if itUseSTInLoop spec
          then
            withOpenedScope emptyScope $ \scST ->
              let (mt0, sc1) = unsafeFreshBinderIn scST
                  loopS =
                    withFresh sc1 $ \b0 _ ->
                      let mt0' = sinkName mt0
                          ix0 = RIxVar (nameOf b0) sh8
                       in STFor sh8 b0 [STWriteMTab mt0' sh8 ix0 (mkBinOp BAdd (mkReadMTab mt0' sh8 ix0) (mkBinOp BMul (mkLit (0.1 :: Double)) (mkIndex (sinkClosedNode invA) ix0)))]
               in mkRunST sh8 (STProgram [STNewMTab mt0 sh8 (sinkClosedNode varBase), loopS] mt0)
          else varBase
      -- Pack state (8) + diag (2) into IxSum (IxFin 8) (IxFin 2)
      stepBody =
        withFresh emptyScope $ \b0 _ ->
          mkFor shOut b0 $
            let o = mkOrd (RIxVar (nameOf b0) shOut)
                isSt = mkCmp CLt o (mkLit (8 :: Int64))
                diagIdx = mkBinOp BSub o (mkLit (8 :: Int64))
             in mkIf
                  isSt
                  (mkIndex (sinkClosedNode nxtSt) (RIxFromOrd sh8 o))
                  (mkBinOp BAdd (mkIndex (sinkClosedNode nxtSt) (RIxFromOrd sh8 diagIdx)) (mkIndex (sinkClosedNode invA) (RIxFromOrd sh8 diagIdx)))
   in mkIterate sh4 (HNCons ctx0 HNNil) sh8 sh2 initN stepBody

--------------------------------------------------------------------------------
-- 6. Implicit Contraction Spec (for `recognizeContractions` & `lowerUnaryContracts`)
--------------------------------------------------------------------------------

data ImplicitContractSpec = ImplicitContractSpec
  { icSemiring :: !SemiringChoice,
    icScale :: !Double,
    icUsePeeledScale :: !Bool,
    icUseUnaryWrap :: !Bool,
    icTransposeA :: !Bool,
    icInnerEmbed :: !Bool -- embed contraction inside a pointwise outer expression (tests liftInnerContractions!)
  }
  deriving stock (Eq, Show)

genImplicitContractSpec :: Gen ImplicitContractSpec
genImplicitContractSpec =
  ImplicitContractSpec
    <$> Gen.enumBounded
    <*> Gen.element [0.5, 1.5, -0.75]
    <*> Gen.bool
    <*> Gen.bool
    <*> Gen.bool
    <*> Gen.bool

compileImplicitContractSpec :: ImplicitContractSpec -> RawNode VoidS Mat4 Double
compileImplicitContractSpec spec =
  let sh44 = six @Mat4
      sh4 = six @(IxFin 4)
      m0 = mkInput "m0" sh44
      m1 = mkInput "m1" sh44
      mon = case icSemiring spec of
        SRStd -> reifyMonoidChoice MonSum
        SRTropMax -> reifyMonoidChoice MonMax
        SRTropMin -> reifyMonoidChoice MonMin
        SRLog -> reifyMonoidChoice MonLSE
      mulOp = case icSemiring spec of
        SRStd -> BMul
        _ -> BAdd
   in withFresh emptyScope $ \b0 sc1 ->
        let redE =
              withFresh sc1 $ \b1 _ ->
                let iIx = RIxFst (RIxVar (sinkName (nameOf b0)) sh44)
                    jIx = RIxSnd (RIxVar (sinkName (nameOf b0)) sh44)
                    kIx = RIxVar (nameOf b1) sh4
                    aIx = if icTransposeA spec then RIxPair kIx iIx else RIxPair iIx kIx
                    bIx = RIxPair kIx jIx
                    aRaw = mkIndex (sinkClosedNode m0) aIx
                    aVal = if icUseUnaryWrap spec then mkUnOp USin aRaw else aRaw
                    bVal = mkIndex (sinkClosedNode m1) bIx
                    prodCore = mkBinOp mulOp aVal bVal
                    -- Optional peeled reduction-invariant scalar factor inside reduction body
                    redBody =
                      if icUsePeeledScale spec && icSemiring spec == SRStd
                        then mkBinOp BMul (mkLit (icScale spec)) prodCore
                        else prodCore
                 in mkReduce mon sh4 b1 redBody
            fullBody =
              if icInnerEmbed spec
                then mkBinOp BAdd (mkBinOp BMul (mkLit (0.5 :: Double)) redE) (mkIndex (sinkClosedNode m0) (RIxVar (nameOf b0) sh44))
                else redE
         in mkFor sh44 b0 fullBody

--------------------------------------------------------------------------------
-- 7. Scheduling, Interval Packing & Contraction Tree Generators
--------------------------------------------------------------------------------

genIntervals :: Gen [(Int, Int, Digest, Int, Int, Int)]
genIntervals = do
  n <- Gen.int (Range.linear 1 24)
  mapM mkIv [0 .. n - 1]
  where
    mkIv i = do
      d <- Gen.int (Range.linear 0 15)
      len <- Gen.int (Range.linear 0 10)
      nEl <- Gen.int (Range.linear 1 128)
      eB <- Gen.element [4, 8]
      let sz = nEl * eB
          dig = Digest (Text.encodeUtf8 (Text.pack ("iv_" <> show i)))
      pure (d, d + len, dig, sz, nEl, eB)

-- | Generate a valid random matrix-chain 'Hypergraph' and random parenthesized
-- binary 'ContractionTree' for testing 'planContractScratch' & 'planContractWavefront'.
genRandomHypergraphAndTree :: Gen (Hypergraph, ContractionTree)
genRandomHypergraphAndTree = do
  k <- Gen.int (Range.linear 2 7) -- number of matrices in chain
  dims <- Gen.list (Range.singleton (k + 1)) (Gen.int (Range.linear 2 16))
  let verts = IM.fromList (zip [0 .. k] dims)
      edges =
        IM.fromList
          [ (eid, HyperEdge eid [eid, eid + 1])
            | eid <- [0 .. k - 1]
          ]
      hg =
        Hypergraph
          { hgVerts = verts,
            hgEdges = edges,
            hgOutLabels = [0, k],
            hgElemBytes = sizeOf (undefined :: Double)
          }
  tree <- buildTree dims 0 (k - 1)
  pure (hg, tree)
  where
    buildTree :: [Int] -> Int -> Int -> Gen ContractionTree
    buildTree dims lo hi
      | lo == hi = pure (CLeaf lo [lo, lo + 1])
      | otherwise = do
          mid <- Gen.int (Range.linear lo (hi - 1))
          lT <- buildTree dims lo mid
          rT <- buildTree dims (mid + 1) hi
          let mDim = fromIntegral (dims !! lo)
              nDim = fromIntegral (dims !! (hi + 1))
              kDim = fromIntegral (dims !! (mid + 1))
              meta =
                BinaryStepMeta
                  { bsBatch = [],
                    bsM = [lo],
                    bsN = [hi + 1],
                    bsK = [mid + 1],
                    bsLhsLabels = [lo, mid + 1],
                    bsRhsLabels = [mid + 1, hi + 1],
                    bsOutLabels = [lo, hi + 1],
                    bsFlops = 2.0 * mDim * nDim * kDim,
                    bsIoBytes = 8.0 * (mDim * kDim + kDim * nDim + mDim * nDim),
                    bsOutBytes = 8.0 * mDim * nDim
                  }
          pure (CBinary meta lT rT)

--------------------------------------------------------------------------------
-- 8. Alpha-Renaming Scrambler (for `alphaCanonicalizeMulti` unification tests)
--------------------------------------------------------------------------------

-- | Shift every bound index, scalar, ST ref, and ST MTab ID inside a closed
-- 'RawNode' by fixed positive offsets, producing a semantically identical
-- alpha-equivalent IR graph with different digests.
scrambleNodeVarIds :: (TensorScalar a) => Int -> Int -> Int -> RawNode VoidS i a -> RawNode VoidS i a
scrambleNodeVarIds vOff rOff mOff = goNode
  where
    goNode :: forall m m' j b. (TensorScalar b) => RawNode m j b -> RawNode m' j b
    goNode = \case
      NInput _ nm sh -> mkInput nm sh
      NFor _ s b body ->
        unsafeBinderAtId (binderId b + vOff) $ \b' ->
          mkFor s b' (goExpr body)
      NReindex _ m inner -> mkReindex m (goNode inner)
      NScatter _ cm si sj b ix e ->
        unsafeBinderAtId (binderId b + vOff) $ \b' ->
          mkScatter (goMon cm) si sj b' (goIx ix) (goExpr e)
      NRunAccum _ cm s (AccumProgram stms) -> mkRunAccum (goMon cm) s (AccumProgram (map goAcc stms))
      NRunST _ s (STProgram stms res) ->
        case dExtRefl @m' of
          Ext -> mkRunST s (STProgram (map (goST @_ @m') stms) (unsafeNameInScope @MTabR @m' (nameId res + mOff)))
      NRunSTOut _ _ _ -> error "scrambleNodeVarIds: NRunSTOut not supported"
      NScan _ s initE xs bC bX stepE ->
        unsafeBinderAtId (binderId bC + vOff) $ \bC' ->
          unsafeBinderAtId (binderId bX + vOff) $ \bX' ->
            mkScan s (goExpr initE) (goNode xs) bC' bX' (goExpr stepE)
      NAssocScan _ mon s xs -> mkAssocScan (goMon mon) s (goNode xs)
      NContract _ sr spec ->
        mkContract sr (spec {csOperands = [ContractOperand (goNode n) ls | ContractOperand n ls <- csOperands spec]})
      NKernelPrim _ _ _ -> error "scrambleNodeVarIds: NKernelPrim not supported"
      NIterate _ steps ctxs st diag initN body ->
        mkIterate steps (goHNodes ctxs) st diag (goNode initN) (scrambleNodeVarIds vOff rOff mOff body)
      NAnnotate _ attrs inner -> mkAnnotateNode attrs (goNode inner)

    goHNodes :: forall m m' specs. HNodeArgs m specs -> HNodeArgs m' specs
    goHNodes HNNil = HNNil
    goHNodes (HNCons n rest) = HNCons (goNode n) (goHNodes rest)

    goMon :: (TensorScalar b) => MonoidSpec b -> MonoidSpec b
    goMon (MonoidSpec _ emptyE bL bR combE _ _ fk) =
      unsafeBinderAtId (binderId bL + vOff) $ \bL' ->
        unsafeBinderAtId (binderId bR + vOff) $ \bR' ->
          mkMonoidSpecWithKind fk (goExpr emptyE) bL' bR' (goExpr combE)

    goIx :: forall m m' k. RawIx m k -> RawIx m' k
    goIx = \case
      RIxVar v s -> RIxVar (unsafeNameInScope (nameId v + vOff)) s
      RIxConst c s -> RIxConst c s
      RIxPair a b -> RIxPair (goIx a) (goIx b)
      RIxFst p -> RIxFst (goIx p)
      RIxSnd p -> RIxSnd (goIx p)
      RIxInL s a -> RIxInL s (goIx a)
      RIxInR s b -> RIxInR s (goIx b)
      RIxTag p a -> RIxTag p (goIx a)
      RIxUntag a -> RIxUntag (goIx a)
      RIxApplyIso iso a -> RIxApplyIso iso (goIx a)
      RIxApplyPrism pr a -> RIxApplyPrism pr (goIx a)
      RIxFromOrd s e -> RIxFromOrd s (goExpr e)

    goExpr :: forall m m' b. RawExpr m b -> RawExpr m' b
    goExpr = \case
      ELit _ v -> mkLit v
      EScalarVar _ v nm -> mkScalarVar (unsafeNameInScope (nameId v + vOff)) nm
      EOrd _ ix -> mkOrd (goIx ix)
      EShapeSize d s -> EShapeSize d s
      EUnOp _ op x -> mkUnOp op (goExpr x)
      EBinOp _ op x y -> mkBinOp op (goExpr x) (goExpr y)
      ECmp _ op x y -> mkCmp op (goExpr x) (goExpr y)
      ESelect _ c t f -> mkSelect (goExpr c) (goExpr t) (goExpr f)
      EIf _ c t f -> mkIf (goExpr c) (goExpr t) (goExpr f)
      ELet _ b r body ->
        unsafeBinderAtId (binderId b + vOff) $ \b' ->
          mkLet b' (goExpr r) (goExpr body)
      ECast _ x -> mkCast (goExpr x)
      ERealPart _ x -> mkRealPart (goExpr x)
      EImagPart _ x -> mkImagPart (goExpr x)
      EMkComplex _ r i -> mkMkComplex (goExpr r) (goExpr i)
      EIndex _ n ix -> mkIndex (goNode n) (goIx ix)
      EReduce _ mon s b body ->
        unsafeBinderAtId (binderId b + vOff) $ \b' ->
          mkReduce (goMon mon) s b' (goExpr body)
      EScalarPrim _ sp args -> mkScalarPrim sp (goHExprs args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (goExpr x)
      EReadSTRef _ rid -> mkReadSTRef (unsafeNameInScope (nameId rid + rOff))
      EReadMTab _ tid s ix -> mkReadMTab (unsafeNameInScope (nameId tid + mOff)) s (goIx ix)
      ERunSTScalar _ (STProgram stms (RawExprS r)) ->
        case dExtRefl @m' of
          Ext -> mkRunSTScalar (STProgram (map (goST @_ @m') stms) (RawExprS (goExpr @_ @m' r)))
      EGuardedAffine _ aff ix dv b ->
        unsafeBinderAtId (binderId dv + vOff) $ \dv' ->
          mkGuardedAffine aff (goIx ix) dv' (goExpr b)

    goHExprs :: forall m m' ts. HExprArgs m ts -> HExprArgs m' ts
    goHExprs HANil = HANil
    goHExprs (HACons e r) = HACons (goExpr e) (goHExprs r)

    goAcc :: forall m m' k b. AccumStmt m k b -> AccumStmt m' k b
    goAcc = \case
      AccumWrite ix e -> AccumWrite (goIx ix) (goExpr e)
      AccumParFor s b body ->
        unsafeBinderAtId (binderId b + vOff) $ \b' ->
          AccumParFor s b' (map goAcc body)
      AccumWhen c body -> AccumWhen (goExpr c) (map goAcc body)

    goSlice :: forall m m' b. STMTabSlice m b -> STMTabSlice m' b
    goSlice sl =
      STMTabSlice
        (unsafeNameInScope (nameId (smsTabId sl) + mOff))
        (goExpr (smsRowOff sl))
        (goExpr (smsColOff sl))
        (goExpr (smsRows sl))
        (goExpr (smsCols sl))
        (goExpr (smsRowStride sl))
        (smsOp sl)

    goST :: forall m m'. STStmt m -> STStmt m'
    goST = \case
      STNewRef rid e -> STNewRef (unsafeNameInScope (nameId rid + rOff)) (goExpr e)
      STWriteRef rid e -> STWriteRef (unsafeNameInScope (nameId rid + rOff)) (goExpr e)
      STNewMTab tid s n -> STNewMTab (unsafeNameInScope (nameId tid + mOff)) s (goNode n)
      STWriteMTab tid s ix e -> STWriteMTab (unsafeNameInScope (nameId tid + mOff)) s (goIx ix) (goExpr e)
      STAtomicAddMTab tid s ix e -> STAtomicAddMTab (unsafeNameInScope (nameId tid + mOff)) s (goIx ix) (goExpr e)
      STFor s b body ->
        unsafeBinderAtId (binderId b + vOff) $ \b' ->
          STFor s b' (map goST body)
      STParFor s b body ->
        unsafeBinderAtId (binderId b + vOff) $ \b' ->
          STParFor s b' (map goST body)
      STWhile c body -> STWhile (goExpr c) (map goST body)
      STWhen c body -> STWhen (goExpr c) (map goST body)
      STReduce mon s b body rid ->
        unsafeBinderAtId (binderId b + vOff) $ \b' ->
          STReduce (goMon mon) s b' (goExpr body) (unsafeNameInScope (nameId rid + rOff))
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode (goSlice sA) (goSlice sB) (goSlice sC) tri
