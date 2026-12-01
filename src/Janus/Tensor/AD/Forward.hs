{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Forward-mode automatic differentiation for @Janus.Tensor@ via dual numbers:
--
-- 1. **Polymorphic value-level dual numbers ('Dual')**: rank-2 tag @s@
--    prevents perturbation confusion and allows arbitrary nesting
--    (@Dual s1 (Dual s2 a)@, @Dual s1 (Rev s2 a)@, @Dual s (Expr Double)@).
-- 2. **Staged whole-tensor IR forward mode ('jvp', 'jvpScalar', 'jvpScalar1',
--    'jvp2', 'jacobianFwd')**: differentiates plain pure @Tab@ / @Expr@
--    functions across EVERY IR construct ('NFor', 'NReindex', 'EReduce',
--    parallel Kogge-Stone 'NAssocScan', 'NScan', 'NScatter', 'AccumM',
--    'TensorST', 'NContract', 'NAnnotate', and custom primitives) while
--    preserving DAG sharing via Merkle digests.
module Janus.Tensor.AD.Forward
  ( -- * Polymorphic Rank-2 Scoped Dual Numbers
    Dual (..),
    dualConst,
    dualVar,
    diffDual,
    jvpDual1,
    jvpDual,

    -- * Staged Whole-Tensor IR Forward Mode (Pure `Tab` / `Expr` Functions)
    jvp,
    jvpScalar,
    jvpScalar1,
    jvp2,
    jvp2Scalar,
    directionalDeriv,
    jacobianFwd,

    -- * Low-Level IR Transformation & Substitution Utilities
    jvpNode,
    substInputNode,
    substInputExpr,
    collectInputNamesNode,
    freshADInputName,
    substIxVarExpr,
    substScalarVarsInExpr,
    mkReadRef,
    maxSTId,
  )
where

import Control.Monad.State.Strict (State, evalState, execState, gets, modify')
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (Typeable, eqT)
import Janus.Tensor.AD.Algebra
  ( commMonoidElementWeight,
    commMonoidIsAdd,
    jvpAssocScanIR,
    jvpContractIR,
    jvpReduceIR,
    jvpScatterIR,
  )
import Janus.Tensor.AD.Types
  ( ADScalar (..),
    CustomKernelADRule (..),
    CustomScalarADRule (..),
    RawNodeDyn (..),
    SomeRawNodeBox (..),
    addRawExpr,
    binOpDeriv1,
    kernelADRuleKey,
    maxVarInExpr,
    maxVarInNode,
    mulRawExpr,
    rawExprToExpr,
    rawNodeToTab,
    scalarADRuleKey,
    scalarUnOp1,
    subRawExpr,
    unOpDeriv1,
    withFloatScalar,
    withIxSet,
    zeroRawExpr,
    zeroRawNode,
  )
import Janus.Tensor.Algebra
  ( AddOp,
    MaxOp,
    MinOp,
    MulOp,
    SomeCommMonoid (..),
    TensorCommMonoid,
    TensorScalar,
    someCommMonoid,
  )
import Janus.Tensor.Compile.CSE (cseRawNode, maxVarInRawNode)
import Janus.Tensor.Custom (KernelPrimSpec (..), ScalarPrimSpec (..))
import Janus.Tensor.DSL
  ( forIx,
    inputTab,
    ixConst,
    ixFst,
    ixOrd,
    ixSnd,
    lit,
    select,
    (!),
    (.==),
    (.>),
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    Expr (..),
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    RawExpr (..),
    RawNode (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    Tab (..),
    buildNode,
    ixExprShape,
    mapExpr2,
    materialize,
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkContract,
    mkFor,
    mkGuardedAffine,
    mkIndex,
    mkKernelPrimNode,
    mkLit,
    mkOrd,
    mkReadMTab,
    mkReadSTRef,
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
    mkIf,
    mkLet,
    mkUnOp,
    rawExprDigest,
    rawNodeDigest,
    rawNodeShape,
    unExpr,
  )
import Janus.Tensor.Index (IxKind (..), IxSet (..), SIx (..), eqSIx, sixStaticSize)
import Janus.Tensor.Types (lookupPrimAttr)

--------------------------------------------------------------------------------
-- 1. Polymorphic Value-Level Dual Numbers (`Dual s a`)
--------------------------------------------------------------------------------

-- | First-order dual number @a + eps * da@ tagged by a rank-2 phantom skolem
-- @s@ to statically rule out perturbation confusion when nesting AD modes.
data Dual s a = Dual
  { dPrimal :: !a,
    dTangent :: !a
  }
  deriving stock (Eq, Ord, Show, Functor)

dualConst :: (Num a) => a -> Dual s a
dualConst x = Dual x 0

dualVar :: a -> a -> Dual s a
dualVar = Dual

instance (Num a) => Num (Dual s a) where
  fromInteger n = Dual (fromInteger n) 0
  Dual x dx + Dual y dy = Dual (x + y) (dx + dy)
  Dual x dx - Dual y dy = Dual (x - y) (dx - dy)
  Dual x dx * Dual y dy = Dual (x * y) (dx * y + x * dy)
  negate (Dual x dx) = Dual (negate x) (negate dx)
  abs (Dual x dx) = Dual (abs x) (signum x * dx)
  signum (Dual x _) = Dual (signum x) 0

instance (Fractional a) => Fractional (Dual s a) where
  fromRational q = Dual (fromRational q) 0
  Dual x dx / Dual y dy = Dual (x / y) ((dx * y - x * dy) / (y * y))
  recip (Dual x dx) = Dual (recip x) (negate dx / (x * x))

instance (Floating a) => Floating (Dual s a) where
  pi = Dual pi 0
  exp (Dual x dx) = let ex = exp x in Dual ex (ex * dx)
  log (Dual x dx) = Dual (log x) (dx / x)
  sqrt (Dual x dx) = let s = sqrt x in Dual s (0.5 * dx / s)
  Dual x dx ** Dual y dy =
    let p = x ** y
     in Dual p (y * (x ** (y - 1)) * dx + p * log x * dy)
  sin (Dual x dx) = Dual (sin x) (cos x * dx)
  cos (Dual x dx) = Dual (cos x) (negate (sin x) * dx)
  tan (Dual x dx) = let t = tan x in Dual t ((1 + t * t) * dx)
  asin (Dual x dx) = Dual (asin x) (dx / sqrt (1 - x * x))
  acos (Dual x dx) = Dual (acos x) (negate dx / sqrt (1 - x * x))
  atan (Dual x dx) = Dual (atan x) (dx / (1 + x * x))
  sinh (Dual x dx) = Dual (sinh x) (cosh x * dx)
  cosh (Dual x dx) = Dual (cosh x) (sinh x * dx)
  tanh (Dual x dx) = let t = tanh x in Dual t ((1 - t * t) * dx)
  asinh (Dual x dx) = Dual (asinh x) (dx / sqrt (1 + x * x))
  acosh (Dual x dx) = Dual (acosh x) (dx / sqrt (x * x - 1))
  atanh (Dual x dx) = Dual (atanh x) (dx / (1 - x * x))

instance (ADScalar a) => ADScalar (Dual s a) where
  adLGamma (Dual x dx) = Dual (adLGamma x) (adDigamma x * dx)
  adDigamma (Dual x dx) = Dual (adDigamma x) (adTrigamma x * dx)
  adTrigamma (Dual x dx) = Dual (adTrigamma x) (adTetragamma x * dx)
  adTetragamma (Dual x dx) = Dual (adTetragamma x) (adPentagamma x * dx)
  adPentagamma (Dual x dx) = Dual (adPentagamma x) (scalarUnOp1 "pentagamma" x * dx)
  adErf (Dual x dx) = Dual (adErf x) (scalarUnOp1 "erf" x * dx)
  adErfc (Dual x dx) = Dual (adErfc x) (scalarUnOp1 "erfc" x * dx)
  adErfInv (Dual x dx) = Dual (adErfInv x) (scalarUnOp1 "erfinv" x * dx)
  adLog1p (Dual x dx) = Dual (adLog1p x) (dx / (1 + x))
  adExpm1 (Dual x dx) = Dual (adExpm1 x) (exp x * dx)
  adRsqrt (Dual x dx) = Dual (adRsqrt x) (scalarUnOp1 "rsqrt" x * dx)

-- | Scalar derivative @f'(x)@ via rank-2 scoped dual numbers.
diffDual :: (Num a) => (forall s. Dual s a -> Dual s a) -> a -> a
diffDual f x = dTangent (f (Dual x 1))

-- | Scalar @(f(x), f'(x) * dx)@ via rank-2 scoped dual numbers.
jvpDual1 :: (forall s. Dual s a -> Dual s a) -> a -> a -> (a, a)
jvpDual1 f x dx =
  let Dual y dy = f (Dual x dx)
   in (y, dy)

-- | Container JVP via rank-2 scoped dual numbers (e.g. 'Tab', 'V3', '[]').
jvpDual ::
  (Applicative f, Functor g) =>
  (forall s. f (Dual s a) -> g (Dual s a)) ->
  f a ->
  f a ->
  (g a, g a)
jvpDual f xs dxs =
  let res = f (Dual <$> xs <*> dxs)
   in (fmap dPrimal res, fmap dTangent res)

--------------------------------------------------------------------------------
-- 2. Staged Whole-Tensor IR Forward Mode (`jvpNode`)
--------------------------------------------------------------------------------

data SomeDualNode a where
  SomeDualNode :: !(SIx i) -> !(RawNode i a) -> !(RawNode i a) -> SomeDualNode a

data FwdEnv a = FwdEnv
  { feInputTangents :: !(Map.Map Text.Text (RawNodeDyn a)),
    feScalarTangents :: !(IM.IntMap (RawExpr a)),
    -- | Offset added to primal STRef/MTab IDs to obtain companion tangent IDs
    feSTOffset :: !Int
  }

type FwdM a = State (Int, Map.Map Digest (SomeDualNode a))

allocFwdVar :: FwdM a Int
allocFwdVar = do
  v <- gets fst
  modify' (\(_, m) -> (v + 1, m))
  pure v

-- | Differentiate a 'RawNode' DAG in dual-number semantics, memoizing by Merkle
-- 'Digest' so shared subgraphs are differentiated exactly once.
jvpNode ::
  forall i a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  Map.Map Text.Text (RawNodeDyn a) ->
  RawNode i a ->
  (RawNode i a, RawNode i a)
jvpNode tangents root0 =
  let root = cseRawNode root0
      initEnv = FwdEnv {feInputTangents = tangents, feScalarTangents = IM.empty, feSTOffset = 0}
      initNextVar = 1 + maxVarInRawNode root
      (pOut, dOut) = evalState (jvpNodeM initEnv root) (initNextVar, Map.empty)
   in (pOut, cseRawNode dOut)

jvpNodeM ::
  forall i a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  FwdEnv a ->
  RawNode i a ->
  FwdM a (RawNode i a, RawNode i a)
jvpNodeM env0 node = do
  let dig = rawNodeDigest node
      sh = rawNodeShape node
  mCached <- gets (Map.lookup dig . snd)
  case mCached of
    Just (SomeDualNode sh' pN dN)
      | Just Refl <- eqSIx sh sh' -> pure (pN, dN)
    _ -> do
      (pN, dN) <- computeNode node
      modify' (\(nv, m) -> (nv, Map.insert dig (SomeDualNode sh pN dN) m))
      pure (pN, dN)
  where
    -- A RawNode is an independent table scope: never leak an enclosing
    -- consumer's local ELet / TensorST bindings into a child RawNode!
    env = env0 {feScalarTangents = IM.empty, feSTOffset = 0}
    computeNode :: RawNode i a -> FwdM a (RawNode i a, RawNode i a)
    computeNode = \case
      n@(NInput _ nm sh) ->
        case Map.lookup nm (feInputTangents env) of
          Just (RawNodeDyn sh' tNode)
            | Just Refl <- eqSIx sh sh' -> pure (n, tNode)
          _ -> pure (n, zeroRawNode sh)
      n@(NFor _ sh v body) -> do
        (_, dBody) <- jvpExprM env body
        pure (n, mkFor sh v dBody)
      n@(NReindex _ morph inner) -> do
        (_, dInner) <- jvpNodeM env inner
        pure (n, mkReindex morph dInner)
      n@(NScatter _ cm si sj v dstIx valE) -> do
        (_, dValE) <- jvpExprM env valE
        pure (n, jvpScatterIR cm si sj v dstIx valE dValE n)
      n@(NRunAccum _ cm sh (AccumProgram stms)) -> do
        dNode <- jvpRunAccumM env cm sh stms n
        pure (n, dNode)
      n@(NRunST _ sh (STProgram stms resId)) -> do
        let off = 1 + maxSTId stms
            envST = env {feSTOffset = off}
        stms' <- concat <$> mapM (jvpSTStmtM envST) stms
        pure (n, mkRunST sh (STProgram stms' (resId + off)))
      n@(NScan _ sh initE xs cVar xVar stepE) -> do
        (_, dInitE) <- jvpExprM env initE
        (pXs, dXs) <- jvpNodeM env xs
        let off = 1 + maximum [cVar, xVar, maxVarInExpr initE, maxVarInExpr stepE, maxVarInNode pXs, maxVarInNode dXs]
            -- Allocate a single TensorST loop propagating (carry, dCarry) in lockstep!
            cRefId = 0
            dcRefId = 1
            outTabId = 2
            ixVar = off
            envStep =
              env
                { feScalarTangents =
                    IM.insert cVar (mkReadRef @a dcRefId) $
                      IM.insert xVar (mkIndex dXs (IxVar ixVar sh)) (feScalarTangents env)
                }
        -- Rewrite cVar -> EReadSTRef cRefId, xVar -> EIndex pXs (IxVar ixVar sh)
        let substStep = substScalarVarsInExpr (IM.fromList [(cVar, mkReadRef @a cRefId), (xVar, mkIndex pXs (IxVar ixVar sh))])
            stepP = substStep stepE
        (_, stepD0) <- jvpExprM envStep stepE
        let stepD = substStep stepD0
            stProg =
              STProgram
                { stStmts =
                    [ STNewRef cRefId initE,
                      STNewRef dcRefId dInitE,
                      STNewMTab outTabId sh (zeroRawNode sh :: RawNode i a),
                      STFor
                        sh
                        ixVar
                        [ STNewRef 3 stepP,
                          STNewRef 4 stepD,
                          STWriteRef cRefId (mkReadRef @a 3),
                          STWriteRef dcRefId (mkReadRef @a 4),
                          STWriteMTab outTabId sh (IxVar ixVar sh) (mkReadRef @a 4)
                        ]
                    ],
                  stResult = outTabId
                }
        pure (n, mkRunST sh stProg)
      n@(NAssocScan _ mon sh xs) -> do
        (pXs, dXs) <- jvpNodeM env xs
        pure (n, jvpAssocScanIR mon sh pXs n dXs)
      n@(NContract _ sr spec) -> do
        dOps <-
          mapM
            ( \(ContractOperand opN ls) -> do
                (_, dN) <- jvpNodeM env opN
                pure (ContractOperand dN ls)
            )
            (csOperands spec)
        pure (n, jvpContractIR sr spec n dOps)
      n@(NKernelPrim _ spec args) ->
        case lookupPrimAttr kernelADRuleKey (kpAttrs spec) of
          Just rule -> do
            (pBoxes, dBoxes) <- jvpHNodeArgsM env args
            withIxSet (kpOutShape spec) $
              pure (n, ckadJVP rule pBoxes dBoxes)
          Nothing ->
            error ("jvpNode: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no ad_kernel_rule in PrimAttrMap")
      NAnnotate _ attrs inner -> do
        (pInner, dInner) <- jvpNodeM env inner
        pure (mkAnnotateNode attrs pInner, dInner)

mkReadRef :: (TensorScalar a) => Int -> RawExpr a
mkReadRef = mkReadSTRef

jvpHNodeArgsM ::
  (TensorScalar a, Floating a, Ord a, Show a) =>
  FwdEnv a ->
  HNodeArgs shs a ->
  FwdM a ([SomeRawNodeBox a], [SomeRawNodeBox a])
jvpHNodeArgsM _ HNNil = pure ([], [])
jvpHNodeArgsM env (HNCons n rest) = do
  (pN, dN) <- jvpNodeM env n
  (pR, dR) <- jvpHNodeArgsM env rest
  pure (SomeRawNodeBox pN : pR, SomeRawNodeBox dN : dR)

-- | Dualize a 'NRunAccum' ('AccumM') block over any differentiable 'TensorCommMonoid'.
jvpRunAccumM ::
  forall i a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  FwdEnv a ->
  SomeCommMonoid a ->
  SIx i ->
  [AccumStmt i a] ->
  RawNode i a ->
  FwdM a (RawNode i a)
jvpRunAccumM env cm@(SomeCommMonoid (_ :: Proxy op)) sh stms primalOut =
  withIxSet sh $
    case eqT @a @Double of
      Just Refl -> goWithAdd
      Nothing -> case eqT @a @Float of
        Just Refl -> goWithAdd
        Nothing -> pure (zeroRawNode sh)
  where
    goWithAdd :: (TensorCommMonoid AddOp a, TensorCommMonoid MulOp a) => FwdM a (RawNode i a)
    goWithAdd
      | commMonoidIsAdd cm = do
          dStms <- mapM (dualAccumStmt (\_ _ dE -> dE)) stms
          pure (mkRunAccum (someCommMonoid @AddOp @a) sh (AccumProgram dStms))
      | isSameOpT @op @MaxOp || isSameOpT @op @MinOp = do
          let outTab = rawNodeToTab primalOut
              cntStms = map (mapAccumWrite (\ix vE -> unExpr (select (rawExprToExpr vE .== (outTab ! ix)) 1 0) (1 + maxVarInExpr vE))) stms
              cntNode = mkRunAccum (someCommMonoid @AddOp @a) sh (AccumProgram cntStms)
              cntTab = rawNodeToTab cntNode
          dStms <-
            mapM
              ( dualAccumStmt $ \ix vE dE ->
                  let lvl = 1 + max (maxVarInExpr vE) (maxVarInExpr dE)
                      c = cntTab ! ix
                      w = select (rawExprToExpr vE .== (outTab ! ix)) (1 / select (c .> 0) c 1) 0
                   in unExpr (w * rawExprToExpr dE) lvl
              )
              stms
          pure (mkRunAccum (someCommMonoid @AddOp @a) sh (AccumProgram dStms))
      | isSameOpT @op @MulOp = do
          let nzStms = map (mapAccumWrite (\_ vE -> unExpr (select (rawExprToExpr vE .== 0) 1 (rawExprToExpr vE)) (1 + maxVarInExpr vE))) stms
              zcStms = map (mapAccumWrite (\_ vE -> unExpr (select (rawExprToExpr vE .== 0) 1 0) (1 + maxVarInExpr vE))) stms
              nzTab = rawNodeToTab (mkRunAccum (someCommMonoid @MulOp @a) sh (AccumProgram nzStms))
              zcTab = rawNodeToTab (mkRunAccum (someCommMonoid @AddOp @a) sh (AccumProgram zcStms))
          dStms <-
            mapM
              ( dualAccumStmt $ \ix vE dE ->
                  let lvl = 1 + max (maxVarInExpr vE) (maxVarInExpr dE)
                      ve = rawExprToExpr vE
                      nzP = nzTab ! ix
                      zc = zcTab ! ix
                      andB = mapExpr2 (mkBinOp BAnd)
                      w = select (zc .== 0) (nzP / select (ve .== 0) 1 ve) (select ((zc .== 1) `andB` (ve .== 0)) nzP 0)
                   in unExpr (w * rawExprToExpr dE) lvl
              )
              stms
          pure (mkRunAccum (someCommMonoid @AddOp @a) sh (AccumProgram dStms))
      | otherwise = do
          let outTab = rawNodeToTab primalOut
          dStms <-
            mapM
              ( dualAccumStmt $ \ix vE dE ->
                  let lvl = 1 + max (maxVarInExpr vE) (maxVarInExpr dE)
                      w = commMonoidElementWeight cm (rawExprToExpr vE) (outTab ! ix)
                   in unExpr (w * rawExprToExpr dE) lvl
              )
              stms
          pure (mkRunAccum (someCommMonoid @AddOp @a) sh (AccumProgram dStms))

    dualAccumStmt ::
      (IxExpr i -> RawExpr a -> RawExpr a -> RawExpr a) ->
      AccumStmt i a ->
      FwdM a (AccumStmt i a)
    dualAccumStmt mkVal = \case
      AccumWrite ix valE -> do
        (pV, dV) <- jvpExprM env valE
        pure (AccumWrite ix (mkVal ix pV dV))
      AccumParFor jSh v body ->
        AccumParFor jSh v <$> mapM (dualAccumStmt mkVal) body
      AccumWhen c body ->
        AccumWhen c <$> mapM (dualAccumStmt mkVal) body

    mapAccumWrite :: (IxExpr i -> RawExpr a -> RawExpr a) -> AccumStmt i a -> AccumStmt i a
    mapAccumWrite f = \case
      AccumWrite ix v -> AccumWrite ix (f ix v)
      AccumParFor s v body -> AccumParFor s v (map (mapAccumWrite f) body)
      AccumWhen c body -> AccumWhen c (map (mapAccumWrite f) body)

-- Typeable helper for checking monoid tags cleanly
isSameOpT :: forall x y. (Typeable x, Typeable y) => Bool
isSameOpT = case eqT @x @y of
  Just Refl -> True
  Nothing -> False

-- | Dualize a single 'STStmt' in lockstep (primal + companion tangent IDs).
jvpSTStmtM ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  FwdEnv a ->
  STStmt ->
  FwdM a [STStmt]
jvpSTStmtM env = \case
  STNewRef rid (e :: RawExpr b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, dE) <- jvpExprM env e
        pure [STNewRef rid pE, STNewRef (rid + feSTOffset env) dE]
      Nothing -> pure [STNewRef rid e]
  STWriteRef rid (e :: RawExpr b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, dE) <- jvpExprM env e
        pure [STWriteRef rid pE, STWriteRef (rid + feSTOffset env) dE]
      Nothing -> pure [STWriteRef rid e]
  STNewMTab tid sh (n :: RawNode j b) ->
    case eqT @a @b of
      Just Refl -> do
        (pN, dN) <- jvpNodeM env n
        pure [STNewMTab tid sh pN, STNewMTab (tid + feSTOffset env) sh dN]
      Nothing -> pure [STNewMTab tid sh n]
  STWriteMTab tid sh ix (e :: RawExpr b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, dE) <- jvpExprM env e
        pure [STWriteMTab tid sh ix pE, STWriteMTab (tid + feSTOffset env) sh ix dE]
      Nothing -> pure [STWriteMTab tid sh ix e]
  STFor sh v body -> do
    body' <- concat <$> mapM (jvpSTStmtM env) body
    pure [STFor sh v body']
  STWhile cond body -> do
    body' <- concat <$> mapM (jvpSTStmtM env) body
    pure [STWhile cond body']
  STWhen cond body -> do
    body' <- concat <$> mapM (jvpSTStmtM env) body
    pure [STWhen cond body']

maxSTId :: [STStmt] -> Int
maxSTId = foldl' (\acc s -> max acc (go s)) 0
  where
    go = \case
      STNewRef r _ -> r
      STWriteRef r _ -> r
      STNewMTab t _ _ -> t
      STWriteMTab t _ _ _ -> t
      STFor _ _ body -> maxSTId body
      STWhile _ body -> maxSTId body
      STWhen _ body -> maxSTId body

-- | Dual-number abstract interpretation of a scalar 'RawExpr a'.
jvpExprM ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  FwdEnv a ->
  RawExpr a ->
  FwdM a (RawExpr a, RawExpr a)
jvpExprM env = \case
  e@(ELit {}) -> pure (e, zeroRawExpr)
  e@(EScalarVar _ vid _) ->
    case IM.lookup vid (feScalarTangents env) of
      Just dE -> pure (e, dE)
      Nothing -> pure (e, zeroRawExpr)
  e@(EOrd {}) -> pure (e, zeroRawExpr)
  e@(EShapeSize {}) -> pure (e, zeroRawExpr)
  e@(EUnOp _ op x) -> do
    (px, dx) <- jvpExprM env x
    let lvl = 1 + max (maxVarInExpr px) (maxVarInExpr dx)
        fp = unExpr (unOpDeriv1 op (rawExprToExpr px)) lvl
    pure (e, mulRawExpr fp dx)
  e@(EBinOp _ op x y) -> do
    (px, dx) <- jvpExprM env x
    (py, dy) <- jvpExprM env y
    case op of
      BAdd -> pure (e, addRawExpr dx dy)
      BSub -> pure (e, subRawExpr dx dy)
      BMul -> pure (e, addRawExpr (mulRawExpr dx py) (mulRawExpr px dy))
      _ ->
        let lvl = 1 + maximum [maxVarInExpr px, maxVarInExpr py, maxVarInExpr dx, maxVarInExpr dy]
            (fxE, fyE) = binOpDeriv1 op (rawExprToExpr px) (rawExprToExpr py)
            fx = unExpr fxE lvl
            fy = unExpr fyE lvl
         in pure (e, addRawExpr (mulRawExpr fx dx) (mulRawExpr fy dy))
  e@(ECmp {}) -> pure (e, zeroRawExpr)
  e@(ESelect _ c t f) -> do
    (_, dt) <- jvpExprM env t
    (_, df) <- jvpExprM env f
    pure (e, mkSelect c dt df)
  e@(EIf _ c t f) -> do
    (_, dt) <- jvpExprM env t
    (_, df) <- jvpExprM env f
    pure (e, mkIf c dt df)
  e@(ELet _ v (rhs :: RawExpr b) body) ->
    case eqT @a @b of
      Just Refl -> do
        (_, drhs) <- jvpExprM env rhs
        dv <- allocFwdVar
        let dvExpr = mkScalarVar dv (Text.pack ("dlet_" <> show v))
            env' = env {feScalarTangents = IM.insert v dvExpr (feScalarTangents env)}
        (_, dbody) <- jvpExprM env' body
        pure (e, mkLet v rhs (mkLet dv drhs dbody))
      Nothing -> do
        (_, dbody) <- jvpExprM env body
        pure (e, mkLet v rhs dbody)
  e@(ECast _ (x :: RawExpr b)) ->
    withFloatScalar @b
      (pure (e, zeroRawExpr))
      ( case eqT @a @b of
          Just Refl -> jvpExprM env x
          Nothing -> pure (e, zeroRawExpr)
      )
  e@(EIndex _ node ix) -> do
    (_, dNode) <- jvpNodeM env node
    pure (e, mkIndex dNode ix)
  e@(EReduce _ mon sh v body) -> do
    (pBody, dBody) <- jvpExprM env body
    let lvl = 1 + maximum [v, maxVarInExpr pBody, maxVarInExpr dBody]
        substV ix ex = substIxVarExpr v ix ex
        fFn ix = rawExprToExpr (substV ix pBody)
        dfFn ix = rawExprToExpr (substV ix dBody)
        dRed = unExpr (jvpReduceIR mon sh fFn dfFn (rawExprToExpr e)) lvl
    pure (e, dRed)
  e@(EScalarPrim _ spec args) ->
    case lookupPrimAttr scalarADRuleKey (spAttrs spec) of
      Just rule -> do
        (pEs, dEs) <- jvpHExprArgsM env args
        let lvl = 1 + maxVarInExpr e
        pure (e, unExpr (csadJVP rule pEs dEs) lvl)
      Nothing ->
        error ("jvpExprM: ScalarPrimSpec " <> Text.unpack (spName spec) <> " has no ad_scalar_rule in PrimAttrMap")
  EAnnotate _ attrs x -> do
    (px, dx) <- jvpExprM env x
    pure (mkAnnotateExpr attrs px, dx)
  e@(EReadSTRef _ rid) ->
    if feSTOffset env > 0
      then pure (e, mkReadRef (rid + feSTOffset env))
      else pure (e, zeroRawExpr)
  e@(EReadMTab _ tid sh ix) ->
    if feSTOffset env > 0
      then pure (e, mkReadMTab (tid + feSTOffset env) sh ix)
      else pure (e, zeroRawExpr)
  e@(ERunSTScalar _ (STProgram stms resE)) -> do
    let off = 1 + maxSTId stms
        envST = env {feSTOffset = off}
    stms' <- concat <$> mapM (jvpSTStmtM envST) stms
    (_, dResE) <- jvpExprM envST resE
    pure (e, mkRunSTScalar (STProgram stms' dResE))
  e@(EGuardedAffine _ aff ix dv body) -> do
    (_, dBody) <- jvpExprM env body
    pure (e, mkGuardedAffine aff ix dv dBody)

jvpHExprArgsM ::
  forall a ts.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  FwdEnv a ->
  HExprArgs ts ->
  FwdM a ([Expr a], [Expr a])
jvpHExprArgsM _ HANil = pure ([], [])
jvpHExprArgsM env (HACons (e :: RawExpr b) rest) = do
  (pR, dR) <- jvpHExprArgsM env rest
  case eqT @a @b of
    Just Refl -> do
      (pe, de) <- jvpExprM env e
      pure (rawExprToExpr pe : pR, rawExprToExpr de : dR)
    Nothing -> pure (pR, dR)

--------------------------------------------------------------------------------
-- 3. Capture-Avoiding Input & Variable Substitution Helpers
--------------------------------------------------------------------------------

substScalarVarsInExpr ::
  forall a.
  (TensorScalar a) =>
  IM.IntMap (RawExpr a) ->
  RawExpr a ->
  RawExpr a
substScalarVarsInExpr m = go
  where
    go :: forall b. RawExpr b -> RawExpr b
    go = \case
      e@(EScalarVar _ vid _) ->
        case eqT @a @b of
          Just Refl -> IM.findWithDefault e vid m
          Nothing -> e
      EUnOp _ op x -> mkUnOp op (go x)
      EBinOp _ op x y -> mkBinOp op (go x) (go y)
      ECmp _ op x y -> mkCmp op (go x) (go y)
      ESelect _ c t f -> mkSelect (go c) (go t) (go f)
      EIf _ c t f -> mkIf (go c) (go t) (go f)
      ELet _ v rhs body -> mkLet v (go rhs) (if IM.member v m then body else go body)
      ECast _ x -> mkCast (go x)
      EIndex _ n ix -> mkIndex n (goIx ix)
      EReduce _ mon s v body -> mkReduce mon s v (go body)
      EScalarPrim _ spec args -> mkScalarPrim spec (goH args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (go x)
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar (STProgram (map goST stms) (go r))
      EGuardedAffine _ aff ix dv body -> mkGuardedAffine aff (goIx ix) dv (go body)
      other -> other
    goH :: HExprArgs ts -> HExprArgs ts
    goH HANil = HANil
    goH (HACons e rest) = HACons (go e) (goH rest)
    goIx :: IxExpr k -> IxExpr k
    goIx = \case
      IxPair x y -> IxPair (goIx x) (goIx y)
      IxFst p -> IxFst (goIx p)
      IxSnd p -> IxSnd (goIx p)
      IxInL s x -> IxInL s (goIx x)
      IxInR s x -> IxInR s (goIx x)
      IxTagE p x -> IxTagE p (goIx x)
      IxUntagE x -> IxUntagE (goIx x)
      IxApplyIso iso x -> IxApplyIso iso (goIx x)
      IxApplyPrism pr x -> IxApplyPrism pr (goIx x)
      IxFromOrd s e -> IxFromOrd s (go e)
      other -> other
    goST = \case
      STNewRef r e -> STNewRef r (go e)
      STWriteRef r e -> STWriteRef r (go e)
      STWriteMTab t s ix e -> STWriteMTab t s (goIx ix) (go e)
      STFor s v body -> STFor s v (map goST body)
      STWhile c body -> STWhile (go c) (map goST body)
      STWhen c body -> STWhen (go c) (map goST body)
      other -> other

substIxVarExpr :: forall k a. Int -> IxExpr k -> RawExpr a -> RawExpr a
substIxVarExpr targetVar repl = goE
  where
    goIx :: forall j. IxExpr j -> IxExpr j
    goIx = \case
      v@(IxVar vid s)
        | vid == targetVar, Just Refl <- eqSIx (ixExprShape repl) s -> repl
        | otherwise -> v
      IxPair x y -> IxPair (goIx x) (goIx y)
      IxFst p -> IxFst (goIx p)
      IxSnd p -> IxSnd (goIx p)
      IxInL s x -> IxInL s (goIx x)
      IxInR s x -> IxInR s (goIx x)
      IxTagE p x -> IxTagE p (goIx x)
      IxUntagE x -> IxUntagE (goIx x)
      IxApplyIso iso x -> IxApplyIso iso (goIx x)
      IxApplyPrism pr x -> IxApplyPrism pr (goIx x)
      IxFromOrd s e -> IxFromOrd s (goE e)
      other -> other

    goE :: forall b. RawExpr b -> RawExpr b
    goE = \case
      EOrd _ ix -> mkOrd (goIx ix)
      EUnOp _ op x -> mkUnOp op (goE x)
      EBinOp _ op x y -> mkBinOp op (goE x) (goE y)
      ECmp _ op x y -> mkCmp op (goE x) (goE y)
      ESelect _ c t f -> mkSelect (goE c) (goE t) (goE f)
      EIf _ c t f -> mkIf (goE c) (goE t) (goE f)
      ELet _ v rhs body -> mkLet v (goE rhs) (goE body)
      ECast _ x -> mkCast (goE x)
      EIndex _ n ix -> mkIndex n (goIx ix)
      EReduce _ mon s v body ->
        if v == targetVar then mkReduce mon s v body else mkReduce mon s v (goE body)
      EScalarPrim _ spec args -> mkScalarPrim spec (goH args)
      EAnnotate _ attrs x -> mkAnnotateExpr attrs (goE x)
      EReadMTab _ tid s ix -> mkReadMTab tid s (goIx ix)
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar (STProgram (map goST stms) (goE r))
      EGuardedAffine _ aff ix dv body ->
        if dv == targetVar
          then mkGuardedAffine aff (goIx ix) dv body
          else mkGuardedAffine aff (goIx ix) dv (goE body)
      other -> other

    goH :: HExprArgs ts -> HExprArgs ts
    goH HANil = HANil
    goH (HACons e rest) = HACons (goE e) (goH rest)

    goST = \case
      STNewRef r e -> STNewRef r (goE e)
      STWriteRef r e -> STWriteRef r (goE e)
      STWriteMTab t s ix e -> STWriteMTab t s (goIx ix) (goE e)
      STFor s v body ->
        if v == targetVar then STFor s v body else STFor s v (map goST body)
      STWhile c body -> STWhile (goE c) (map goST body)
      STWhen c body -> STWhen (goE c) (map goST body)
      other -> other

data SubstNodeBox where
  SubstNodeBox :: (TensorScalar b) => !(SIx k) -> !(RawNode k b) -> SubstNodeBox

-- | Replace every occurrence of @NInput nm@ inside a 'RawNode' DAG with a
-- concrete 'RawNode', memoized by Merkle 'Digest' so shared DAGs (such as
-- Kogge-Stone networks and higher-order AD graphs) are rewritten in strict
-- @O(|V| + |E|)@ time!
substInputNode ::
  forall a j.
  (TensorScalar a) =>
  Map.Map Text.Text (RawNodeDyn a) ->
  RawNode j a ->
  RawNode j a
substInputNode repls rootNode
  | Map.null repls = rootNode
  | otherwise = evalState (goN rootNode) Map.empty
  where
    goN :: forall k b. (TensorScalar b) => RawNode k b -> State (Map.Map Digest SubstNodeBox) (RawNode k b)
    goN node = do
      let dig = rawNodeDigest node
          sh0 = rawNodeShape node
      mCached <- gets (Map.lookup dig)
      case mCached of
        Just (SubstNodeBox sh' (n' :: RawNode k' b'))
          | Just Refl <- eqT @b @b', Just Refl <- eqSIx sh0 sh' -> pure n'
        _ -> do
          res <- computeN node
          modify' (Map.insert dig (SubstNodeBox sh0 res))
          pure res

    computeN :: forall k b. (TensorScalar b) => RawNode k b -> State (Map.Map Digest SubstNodeBox) (RawNode k b)
    computeN = \case
      n@(NInput _ nm sh) ->
        case eqT @a @b of
          Just Refl ->
            case Map.lookup nm repls of
              Just (RawNodeDyn sh' replN)
                | Just Refl <- eqSIx sh sh' -> pure replN
              _ -> pure n
          Nothing -> pure n
      NFor _ s v body -> mkFor s v <$> goE body
      NReindex _ m inner -> mkReindex m <$> goN inner
      NScatter _ cm si sj v ix e -> mkScatter cm si sj v <$> goIx ix <*> goE e
      NRunAccum _ cm s (AccumProgram stms) -> mkRunAccum cm s . AccumProgram <$> mapM goAcc stms
      NRunST _ s (STProgram stms r) -> mkRunST s . (`STProgram` r) <$> mapM goST stms
      NScan _ s initE xs cv xv stepE -> (\ie xn se -> mkScan s ie xn cv xv se) <$> goE initE <*> goN xs <*> goE stepE
      NAssocScan _ m s xs -> mkAssocScan m s <$> goN xs
      NContract _ sr spec -> do
        ops' <- mapM (\(ContractOperand n ls) -> (`ContractOperand` ls) <$> goN n) (csOperands spec)
        pure (mkContract sr (spec {csOperands = ops'}))
      NKernelPrim _ spec args -> mkKernelPrimNode spec <$> goHNodes args
      NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> goN inner

    goHNodes :: (TensorScalar b) => HNodeArgs shs b -> State (Map.Map Digest SubstNodeBox) (HNodeArgs shs b)
    goHNodes HNNil = pure HNNil
    goHNodes (HNCons n rest) = HNCons <$> goN n <*> goHNodes rest

    goE :: forall b. RawExpr b -> State (Map.Map Digest SubstNodeBox) (RawExpr b)
    goE = \case
      EOrd _ ix -> mkOrd <$> goIx ix
      EUnOp _ op x -> mkUnOp op <$> goE x
      EBinOp _ op x y -> mkBinOp op <$> goE x <*> goE y
      ECmp _ op x y -> mkCmp op <$> goE x <*> goE y
      ESelect _ c t f -> mkSelect <$> goE c <*> goE t <*> goE f
      EIf _ c t f -> mkIf <$> goE c <*> goE t <*> goE f
      ELet _ v rhs body -> mkLet v <$> goE rhs <*> goE body
      ECast _ x -> mkCast <$> goE x
      EIndex _ n ix -> mkIndex <$> goN n <*> goIx ix
      EReduce _ mon s v body -> mkReduce mon s v <$> goE body
      EScalarPrim _ spec args -> mkScalarPrim spec <$> goHExprs args
      EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> goE x
      EReadMTab _ tid s ix -> mkReadMTab tid s <$> goIx ix
      ERunSTScalar _ (STProgram stms r) -> mkRunSTScalar <$> (STProgram <$> mapM goST stms <*> goE r)
      EGuardedAffine _ aff ix dv body -> (\ix' b' -> mkGuardedAffine aff ix' dv b') <$> goIx ix <*> goE body
      other -> pure other

    goHExprs :: HExprArgs ts -> State (Map.Map Digest SubstNodeBox) (HExprArgs ts)
    goHExprs HANil = pure HANil
    goHExprs (HACons e rest) = HACons <$> goE e <*> goHExprs rest

    goIx :: IxExpr k -> State (Map.Map Digest SubstNodeBox) (IxExpr k)
    goIx = \case
      IxPair x y -> IxPair <$> goIx x <*> goIx y
      IxFst p -> IxFst <$> goIx p
      IxSnd p -> IxSnd <$> goIx p
      IxInL s x -> IxInL s <$> goIx x
      IxInR s x -> IxInR s <$> goIx x
      IxTagE p x -> IxTagE p <$> goIx x
      IxUntagE x -> IxUntagE <$> goIx x
      IxApplyIso iso x -> IxApplyIso iso <$> goIx x
      IxApplyPrism pr x -> IxApplyPrism pr <$> goIx x
      IxFromOrd s e -> IxFromOrd s <$> goE e
      other -> pure other

    goAcc :: AccumStmt k b -> State (Map.Map Digest SubstNodeBox) (AccumStmt k b)
    goAcc = \case
      AccumWrite ix e -> AccumWrite <$> goIx ix <*> goE e
      AccumParFor s v body -> AccumParFor s v <$> mapM goAcc body
      AccumWhen c body -> AccumWhen <$> goE c <*> mapM goAcc body

    goST :: STStmt -> State (Map.Map Digest SubstNodeBox) STStmt
    goST = \case
      STNewRef r e -> STNewRef r <$> goE e
      STWriteRef r e -> STWriteRef r <$> goE e
      STNewMTab t s n -> STNewMTab t s <$> goN n
      STWriteMTab t s ix e -> STWriteMTab t s <$> goIx ix <*> goE e
      STFor s v body -> STFor s v <$> mapM goST body
      STWhile c body -> STWhile <$> goE c <*> mapM goST body
      STWhen c body -> STWhen <$> goE c <*> mapM goST body

substInputExpr ::
  forall a.
  (TensorScalar a) =>
  Map.Map Text.Text (RawNodeDyn a) ->
  RawExpr a ->
  RawExpr a
substInputExpr repls expr =
  case substInputNode repls (mkFor SIxUnit 0 expr) of
    NFor _ _ _ body -> body
    other -> mkIndex other (IxConst 0 SIxUnit)

--------------------------------------------------------------------------------
-- 4. Pure High-Level Surface Forward-Mode AD API
--------------------------------------------------------------------------------

freshADInputName :: Text.Text -> [Text.Text] -> Text.Text
freshADInputName prefix used = go (0 :: Int)
  where
    go k =
      let cand = prefix <> "_" <> Text.pack (show k)
       in if cand `elem` used then go (k + 1) else cand

collectInputNamesNode :: RawNode i a -> [Text.Text]
collectInputNamesNode root =
  Set.toList (snd (execState (goN root) (Set.empty, Set.empty)))
  where
    goN :: forall k b. RawNode k b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goN node = do
      let dig = rawNodeDigest node
      seen <- gets (Set.member dig . fst)
      if seen
        then pure ()
        else do
          modify' (\(s, nms) -> (Set.insert dig s, nms))
          case node of
            NInput _ nm _ -> modify' (\(s, nms) -> (s, Set.insert nm nms))
            NFor _ _ _ body -> goE body
            NReindex _ _ inner -> goN inner
            NScatter _ _ _ _ _ ix e -> goIx ix >> goE e
            NRunAccum _ _ _ (AccumProgram stms) -> mapM_ goAcc stms
            NRunST _ _ (STProgram stms _) -> mapM_ goST stms
            NScan _ _ initE xs _ _ stepE -> goE initE >> goN xs >> goE stepE
            NAssocScan _ _ _ xs -> goN xs
            NContract _ _ spec -> mapM_ (\(ContractOperand n _) -> goN n) (csOperands spec)
            NKernelPrim _ _ args -> goHNodes args
            NAnnotate _ _ inner -> goN inner

    goHNodes :: HNodeArgs shs b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goHNodes HNNil = pure ()
    goHNodes (HNCons n rest) = goN n >> goHNodes rest

    goAcc :: AccumStmt k b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goAcc (AccumWrite ix e) = goIx ix >> goE e
    goAcc (AccumParFor _ _ b) = mapM_ goAcc b
    goAcc (AccumWhen c b) = goE c >> mapM_ goAcc b

    goST :: STStmt -> State (Set.Set Digest, Set.Set Text.Text) ()
    goST (STNewRef _ e) = goE e
    goST (STWriteRef _ e) = goE e
    goST (STNewMTab _ _ n) = goN n
    goST (STWriteMTab _ _ ix e) = goIx ix >> goE e
    goST (STFor _ _ b) = mapM_ goST b
    goST (STWhile c b) = goE c >> mapM_ goST b
    goST (STWhen c b) = goE c >> mapM_ goST b

    goE :: RawExpr b -> State (Set.Set Digest, Set.Set Text.Text) ()
    goE expr = do
      let dig = rawExprDigest expr
      seen <- gets (Set.member dig . fst)
      if seen
        then pure ()
        else do
          modify' (\(s, nms) -> (Set.insert dig s, nms))
          case expr of
            EOrd _ ix -> goIx ix
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> goE x >> goE y
            ECmp _ _ x y -> goE x >> goE y
            ESelect _ c t f -> goE c >> goE t >> goE f
            EIf _ c t f -> goE c >> goE t >> goE f
            ELet _ _ rhs body -> goE rhs >> goE body
            ECast _ x -> goE x
            EIndex _ n ix -> goN n >> goIx ix
            EReduce _ _ _ _ body -> goE body
            EScalarPrim _ _ args -> goHExprs args
            EAnnotate _ _ x -> goE x
            EReadMTab _ _ _ ix -> goIx ix
            ERunSTScalar _ (STProgram stms r) -> mapM_ goST stms >> goE r
            EGuardedAffine _ _ ix _ body -> goIx ix >> goE body
            _ -> pure ()

    goHExprs :: HExprArgs ts -> State (Set.Set Digest, Set.Set Text.Text) ()
    goHExprs HANil = pure ()
    goHExprs (HACons e rest) = goE e >> goHExprs rest

    goIx :: IxExpr k -> State (Set.Set Digest, Set.Set Text.Text) ()
    goIx = \case
      IxPair x y -> goIx x >> goIx y
      IxFst p -> goIx p
      IxSnd p -> goIx p
      IxInL _ x -> goIx x
      IxInR _ x -> goIx x
      IxTagE _ x -> goIx x
      IxUntagE x -> goIx x
      IxApplyIso _ x -> goIx x
      IxApplyPrism _ x -> goIx x
      IxFromOrd _ e -> goE e
      _ -> pure ()

-- | Jacobian-vector product @(f(x), J_f(x) * dx)@ for any pure Tensor DSL
-- function @f :: Tab i (Expr a) -> Tab j (Expr a)@.
-- Composes arbitrarily with 'jvp', 'vjp', 'grad', 'forwardLaplacian', and 'ihvp'!
jvp ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  (Tab j (Expr a), Tab j (Expr a))
jvp f x dx =
  let xNode = buildNode (materialize x)
      dxNode = buildNode (materialize dx)
      used = collectInputNamesNode xNode <> collectInputNamesNode dxNode
      nm = freshADInputName "__ad_fwd" used
      rawOut = buildNode (materialize (f (inputTab @i @a nm)))
      (pOut0, dOut0) = jvpNode (Map.singleton nm (RawNodeDyn (six @i) dxNode)) rawOut
      repl = Map.singleton nm (RawNodeDyn (six @i) xNode)
      pOut = substInputNode repl pOut0
      dOut = substInputNode repl dOut0
   in (rawNodeToTab pOut, rawNodeToTab dOut)

-- | Scalar-output JVP @(f(x), nabla f(x) . dx)@.
jvpScalar ::
  forall i a.
  (IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  (Expr a, Expr a)
jvpScalar f x dx =
  let (pTab, dTab) = jvp (\t -> forIx @'IxUnit (\_ -> f t)) x dx
   in (pTab ! ixConst 0, dTab ! ixConst 0)

-- | Scalar-to-scalar JVP @(f(x), f'(x) * dx)@.
jvpScalar1 ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  (Expr a -> Expr a) ->
  Expr a ->
  Expr a ->
  (Expr a, Expr a)
jvpScalar1 f x dx =
  jvpScalar (\t -> f (t ! ixConst 0)) (forIx @'IxUnit (\_ -> x)) (forIx @'IxUnit (\_ -> dx))

-- | Two-argument tensor JVP @(f(x, y), J_x f * dx + J_y f * dy)@.
jvp2 ::
  forall i j k a.
  (IxSet i, IxSet j, IxSet k, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a) -> Tab k (Expr a)) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  (Tab k (Expr a), Tab k (Expr a))
jvp2 f (x, y) (dx, dy) =
  let xNode = buildNode (materialize x)
      yNode = buildNode (materialize y)
      dxNode = buildNode (materialize dx)
      dyNode = buildNode (materialize dy)
      used = concatMap collectInputNamesNode [xNode, dxNode] <> concatMap collectInputNamesNode [yNode, dyNode]
      nmX = freshADInputName "__ad_fwd0" used
      nmY = freshADInputName "__ad_fwd1" (nmX : used)
      rawOut = buildNode (materialize (f (inputTab @i @a nmX) (inputTab @j @a nmY)))
      tMap = Map.fromList [(nmX, RawNodeDyn (six @i) dxNode), (nmY, RawNodeDyn (six @j) dyNode)]
      (pOut0, dOut0) = jvpNode tMap rawOut
      rMap = Map.fromList [(nmX, RawNodeDyn (six @i) xNode), (nmY, RawNodeDyn (six @j) yNode)]
   in (rawNodeToTab (substInputNode rMap pOut0), rawNodeToTab (substInputNode rMap dOut0))

-- | Two-argument scalar-output JVP.
jvp2Scalar ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a) -> Expr a) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  (Tab i (Expr a), Tab j (Expr a)) ->
  (Expr a, Expr a)
jvp2Scalar f xy dxy =
  let (pTab, dTab) = jvp2 (\a b -> forIx @'IxUnit (\_ -> f a b)) xy dxy
   in (pTab ! ixConst 0, dTab ! ixConst 0)

-- | Directional derivative @J_f(x) * v@ (discarding the primal value).
directionalDeriv ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  Tab i (Expr a) ->
  Tab j (Expr a)
directionalDeriv f x v = snd (jvp f x v)

-- | Full forward-mode Jacobian @J[j, i] = d(f(x)[j]) / d(x[i])@ computed by
-- sweeping basis vectors over input index @i@ (works for static and dynamic
-- index sets with zero Haskell unrolling!).
jacobianFwd ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  Tab ('IxProd j i) (Expr a)
jacobianFwd f x =
  case sixStaticSize (six @i) of
    Just n ->
      let xNode = buildNode (materialize x)
          used = collectInputNamesNode xNode
          nmX = freshADInputName "__ad_jfw_x" used
          nmV = freshADInputName "__ad_jfw_v" (nmX : used)
          rawOut = buildNode (materialize (f (inputTab @i @a nmX)))
          (_, d0) = jvpNode (Map.singleton nmX (RawNodeDyn (six @i) (buildNode (materialize (inputTab @i @a nmV))))) rawOut
          dOutSym = substInputNode (Map.singleton nmX (RawNodeDyn (six @i) xNode)) d0
          oneHot c =
            mkFor (six @i) 0 (mkSelect (mkCmp CEq (mkOrd (IxVar 0 (six @i))) (mkLit (fromIntegral c :: Int64))) (mkLit 1) (mkLit 0))
          cols =
            [ rawNodeToTab (substInputNode (Map.singleton nmV (RawNodeDyn (six @i) (oneHot c))) dOutSym)
              | c <- [0 .. n - 1]
            ]
       in forIx @('IxProd j i) $ \p ->
            let jIx = ixFst p
                iOrd = ixOrd (ixSnd p)
             in foldr
                  (\(c, colTab) acc -> select (iOrd .== lit (fromIntegral c :: Int64)) (colTab ! jIx) acc)
                  0
                  (zip [0 :: Int ..] cols)
    Nothing ->
      forIx @('IxProd j i) $ \p ->
        let jIx = ixFst p
            iIx = ixSnd p
            basis = forIx @i (\k -> select (ixOrd k .== ixOrd iIx) 1 0)
         in snd (jvp f x basis) ! jIx
