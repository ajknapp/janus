{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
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

-- | Forward-on-Laplacian & General Second-Order Differential Operators via
-- Forward Propagation (DOF), following Li et al., /DOF: Accelerating
-- High-order Differential Operators with Forward Propagation/
-- (<https://arxiv.org/abs/2402.09730>):
--
-- For any symmetric second-order differential operator
-- @L[u] = sum_{a,b} A_{ab} d^2 u / (dx_a dx_b)@ factored as @A = L^T D L@
-- (with @L :: r x n@ and diagonal metric @D :: r@ in @{-1, 0, +1}@, or
-- @L = I, D = 1@ for the isotropic Laplacian @Delta u@), DOF propagates the
-- triple @(v, g = L * grad u, s = L[u])@ in a single forward pass without
-- materializing a full Hessian matrix.
--
-- Because every staged output is an ordinary @Tab@ / @Expr@, 'forwardLaplacian'
-- and 'forwardDOF' compose directly with reverse-mode 'grad' (e.g., training
-- PINNs or Neural Quantum States via @grad (\\theta -> (lap u_theta x - rhs)^2)@).
module Janus.Tensor.AD.Laplacian
  ( -- * Polymorphic Value-Level DOF Jet (`DOFJet`)
    DOFInner (..),
    DOFJet (..),
    dofConst,
    laplacianDOFPoly,

    -- * Staged Whole-Tensor IR Forward Laplacian & General DOF
    forwardLaplacian,
    forwardLaplacianF,
    forwardLaplacianTab,
    forwardLaplacianTabF,
    forwardDOF,
    forwardDOFF,
    forwardDOFTab,
    forwardDOFTabF,

    -- * Symmetric Second-Order Operator Factorization (`A = L^T D L`)
    decomposeSymOperator,

    -- * Low-Level IR DOF Transformation
    DOFTripleNode (..),
    DOFInputSeed (..),
    dofNode,
  )
where

import Control.Monad.State.Strict (State, evalState, get, gets, modify', put, runState)
import Data.HKD (FFunctor (..), FTraversable (..))
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.Algebra
  ( addMonoidSpec,
    commMonoidElementWeight,
    commMonoidIsAdd,
    dofAffineScanIR,
    dofAssocScanIR,
    dofContractIR,
    dofReduceIR,
    dofScatterIR,
  )
import Janus.Tensor.AD.Forward
  ( adCollectInputNames,
    collectInputNamesNode,
    desugarCustomReduceExpr,
    freshADInputName,
    maxSTId,
    mkReadRef,
    substInputNode,
    substInputNodeHetero,
    substIxVarExpr,
    substScalarVarsInExpr,
  )
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    ADVal (..),
    DOFGrad (..),
    JacBlock (..),
    JacRow (..),
    adMkSymbolic,
    adRebuildFromNodes,
    adZeroLike,
  )
import Janus.Tensor.AD.Types
  ( ADScalar (..),
    CustomKernelDOFRule (..),
    CustomNodeADAttr (..),
    CustomNodeADCall (..),
    CustomScalarADRule (..),
    CustomScalarDOFRule (..),
    RawNodeDyn (..),
    SomeRawNodeAny (..),
    addRawExpr,
    binOpDeriv1,
    binOpDeriv2,
    customNodeADKey,
    isZeroRawExpr,
    kernelDOFRuleKey,
    maxVarInExpr,
    maxVarInIx,
    maxVarInNode,
    mulRawExpr,
    normalizeCustomADNodeWith,
    rawExprToExpr,
    rawNodeToTab,
    scalarADRuleKey,
    scalarBinOp1,
    scalarBinOp2,
    scalarUnOp1,
    scalarUnOp2,
    subRawExpr,
    tabToRawNode,
    unOpDeriv1,
    unOpDeriv2,
    withIxSet,
    zeroRawExpr,
    zeroRawNode,
  )
import Janus.Tensor.Algebra
  ( TensorScalar,
  )
import Janus.Tensor.Compile.CSE (cseRawNodeStopAt, maxVarInRawNode)
import Janus.Tensor.Custom (KernelPrimSpec (..), ScalarPrimSpec (..), outIdxInt)
import Janus.Tensor.DSL
  ( IxExpr (IxPair, IxUnit),
    forIx,
    inputTab,
    ixOrd,
    koggeStoneAffineScan,
    select,
    sumIx,
    (!),
    (.==),
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    AffineScanAttr (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    affineScanAttrKey,
    Expr (..),
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (..),
    KernelCall (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawNode (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    Tab (..),
    buildNode,
    materialize,
    mkAnnotateNode,
    mkFor,
    mkGuardedAffine,
    mkIf,
    mkIndex,
    mkLet,
    mkLit,
    mkReadMTab,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTScalar,
    mkScalarVar,
    mkSelect,
    rawNodeDigest,
    rawNodeShape,
    stOutSpecsIds,
    unExpr,
  )
import Janus.Tensor.Index (IxIso (..), IxKind (..), IxMorph (..), IxPrism (..), IxSet (..), SIx (..), eqSIx, sixStaticSize)
import Janus.Tensor.Types (lookupPrimAttr)

--------------------------------------------------------------------------------
-- 1. Polymorphic Value-Level DOF Jet (`DOFJet s r a`)
--------------------------------------------------------------------------------

-- | Weighted inner product @<u, v>_D = sum_{k in r} D_k * u_k * v_k@
-- specialized to O(1)-IR 'sumIx' for staged 'Expr's and static host summation
-- for host scalars.
class (IxSet r, Num a) => DOFInner (r :: IxKind) a where
  dofDotD :: Tab r a -> Tab r a -> Tab r a -> a

hostDofDotD :: forall r a. (IxSet r, Num a) => Tab r a -> Tab r a -> Tab r a -> a
hostDofDotD d u v =
  let sh = six @r :: SIx r
   in case sixStaticSize sh of
        Just n -> sum [let ix = RIxConst k sh in tabIndex d ix * tabIndex u ix * tabIndex v ix | k <- [0 .. n - 1]]
        Nothing -> error "Janus.Tensor.AD.Laplacian: host DOFJet requires statically-sized index set"

instance (IxSet r) => DOFInner r Double where
  dofDotD = hostDofDotD

instance (IxSet r) => DOFInner r Float where
  dofDotD = hostDofDotD

instance (IxSet r) => DOFInner r (Expr Double) where
  dofDotD d u v = sumIx @r (\k -> (d ! k) * (u ! k) * (v ! k))

instance (IxSet r) => DOFInner r (Expr Float) where
  dofDotD d u v = sumIx @r (\k -> (d ! k) * (u ! k) * (v ! k))

-- | Polymorphic second-order DOF jet carrying @(val, L * grad, L[u])@ with
-- diagonal metric @D :: Tab r a@, tagged by rank-2 phantom skolem @s@.
data DOFJet s (r :: IxKind) a = DOFJet
  { dofVal :: !a,
    dofGrad :: !(Tab r a),
    dofLap :: !a,
    dofDiag :: !(Tab r a)
  }

dofConst :: (IxSet r, Num a) => Tab r a -> a -> DOFJet s r a
dofConst diagD x = DOFJet x (pure 0) 0 diagD

dofUnary ::
  (DOFInner r a) =>
  (a -> a) ->
  (a -> a) ->
  (a -> a) ->
  DOFJet s r a ->
  DOFJet s r a
dofUnary f fp fpp (DOFJet v g s d) =
  let df = fp v
      d2f = fpp v
      g2 = dofDotD d g g
   in DOFJet (f v) (fmap (df *) g) (df * s + d2f * g2) d

dofBinary ::
  (DOFInner r a) =>
  (a -> a -> a) ->
  (a -> a -> (a, a)) ->
  (a -> a -> (a, a, a)) ->
  DOFJet s r a ->
  DOFJet s r a ->
  DOFJet s r a
dofBinary f fp fpp (DOFJet vx gx sx d) (DOFJet vy gy sy _) =
  let (fx, fy) = fp vx vy
      (fxx, fxy, fyy) = fpp vx vy
      gOut = (\a b -> fx * a + fy * b) <$> gx <*> gy
      sOut =
        fx * sx
          + fy * sy
          + fxx * dofDotD d gx gx
          + 2 * fxy * dofDotD d gx gy
          + fyy * dofDotD d gy gy
   in DOFJet (f vx vy) gOut sOut d

instance (DOFInner r a) => Num (DOFJet s r a) where
  fromInteger n = DOFJet (fromInteger n) (pure 0) 0 (pure 1)
  DOFJet vx gx sx d + DOFJet vy gy sy _ =
    DOFJet (vx + vy) ((+) <$> gx <*> gy) (sx + sy) d
  DOFJet vx gx sx d - DOFJet vy gy sy _ =
    DOFJet (vx - vy) ((-) <$> gx <*> gy) (sx - sy) d
  DOFJet vx gx sx d * DOFJet vy gy sy _ =
    DOFJet
      (vx * vy)
      ((\a b -> vy * a + vx * b) <$> gx <*> gy)
      (vy * sx + vx * sy + 2 * dofDotD d gx gy)
      d
  negate (DOFJet v g s d) = DOFJet (negate v) (fmap negate g) (negate s) d
  abs (DOFJet v g s d) =
    let sg = signum v
     in DOFJet (abs v) (fmap (sg *) g) (sg * s) d
  signum (DOFJet v _ _ d) = DOFJet (signum v) (pure 0) 0 d

instance (DOFInner r a, Fractional a) => Fractional (DOFJet s r a) where
  fromRational q = DOFJet (fromRational q) (pure 0) 0 (pure 1)
  (/) =
    dofBinary
      (/)
      (\x y -> (1 / y, negate x / (y * y)))
      (\x y -> (0, negate 1 / (y * y), (2 * x) / (y * y * y)))
  recip = dofUnary recip (\x -> negate (1 / (x * x))) (\x -> 2 / (x * x * x))

instance (DOFInner r a, Floating a) => Floating (DOFJet s r a) where
  pi = DOFJet pi (pure 0) 0 (pure 1)
  exp = dofUnary exp exp exp
  log = dofUnary log (1 /) (\x -> negate (1 / (x * x)))
  sqrt = dofUnary sqrt (\x -> 0.5 / sqrt x) (\x -> negate 0.25 / (x * sqrt x))
  (**) = dofBinary (**) (scalarBinOp1 "pow") (scalarBinOp2 "pow")
  sin = dofUnary sin cos (negate . sin)
  cos = dofUnary cos (negate . sin) (negate . cos)
  tan = dofUnary tan (\x -> let t = tan x in 1 + t * t) (\x -> let t = tan x in 2 * t * (1 + t * t))
  asin = dofUnary asin (\x -> 1 / sqrt (1 - x * x)) (\x -> let r = 1 / sqrt (1 - x * x) in x * r * r * r)
  acos = dofUnary acos (\x -> negate (1 / sqrt (1 - x * x))) (\x -> let r = 1 / sqrt (1 - x * x) in negate (x * r * r * r))
  atan = dofUnary atan (\x -> 1 / (1 + x * x)) (\x -> let d = 1 + x * x in negate (2 * x) / (d * d))
  sinh = dofUnary sinh cosh sinh
  cosh = dofUnary cosh sinh cosh
  tanh = dofUnary tanh (\x -> let t = tanh x in 1 - t * t) (\x -> let t = tanh x in negate 2 * t * (1 - t * t))
  asinh = dofUnary asinh (\x -> 1 / sqrt (1 + x * x)) (\x -> let r = 1 / sqrt (1 + x * x) in negate (x * r * r * r))
  acosh = dofUnary acosh (\x -> 1 / sqrt (x * x - 1)) (\x -> let r = 1 / sqrt (x * x - 1) in negate (x * r * r * r))
  atanh = dofUnary atanh (\x -> 1 / (1 - x * x)) (\x -> let d = 1 - x * x in (2 * x) / (d * d))

instance (DOFInner r a, ADScalar a) => ADScalar (DOFJet s r a) where
  adLGamma = dofUnary adLGamma adDigamma adTrigamma
  adDigamma = dofUnary adDigamma adTrigamma adTetragamma
  adTrigamma = dofUnary adTrigamma adTetragamma adPentagamma
  adTetragamma = dofUnary adTetragamma adPentagamma (const 0)
  adPentagamma = dofUnary adPentagamma (const 0) (const 0)
  adErf = dofUnary adErf (scalarUnOp1 "erf") (scalarUnOp2 "erf")
  adErfc = dofUnary adErfc (scalarUnOp1 "erfc") (scalarUnOp2 "erfc")
  adErfInv = dofUnary adErfInv (scalarUnOp1 "erfinv") (scalarUnOp2 "erfinv")
  adLog1p = dofUnary adLog1p (\x -> 1 / (1 + x)) (\x -> let d = 1 + x in negate (1 / (d * d)))
  adExpm1 = dofUnary adExpm1 exp exp
  adRsqrt = dofUnary adRsqrt (scalarUnOp1 "rsqrt") (scalarUnOp2 "rsqrt")

-- | Evaluate @(f(x), grad f(x), Laplacian f(x))@ on a polymorphic function via
-- 'DOFJet' with sparse basis input seeding.
laplacianDOFPoly ::
  forall i a.
  (DOFInner i a, Num a) =>
  (forall s. Tab i (DOFJet s i a) -> DOFJet s i a) ->
  Tab i a ->
  (a, Tab i a, a)
laplacianDOFPoly f xs =
  case sixStaticSize (six @i) of
    Just _ ->
      let diag1 = pure 1 :: Tab i a
          seeded = Tab (six @i) $ \ix ->
            let eIx = Tab (six @i) $ \k ->
                  case (ix, k) of
                    (RIxConst a _, RIxConst b _) -> if a == b then 1 else 0
                    _ -> 0
             in DOFJet (xs ! ix) eIx 0 diag1
          DOFJet v g s _ = f seeded
       in (v, g, s)
    Nothing ->
      error "laplacianDOFPoly: host polymorphic DOFJet requires static IxSet; use forwardLaplacian for staged Expr/IxDyn"

--------------------------------------------------------------------------------
-- 2. Staged Whole-Tensor IR DOF (`dofNode`)
--------------------------------------------------------------------------------

data DOFTripleNode (r :: IxKind) (i :: IxKind) a = DOFTripleNode
  { dtPrimal :: !(RawNode i a),
    dtGrad :: !(RawNode (IxProd r i) a),
    dtLap :: !(RawNode i a)
  }

data SomeDOFTriple (r :: IxKind) a where
  SomeDOFTriple :: !(SIx i) -> !(DOFTripleNode r i a) -> SomeDOFTriple r a

data DOFInputSeed (r :: IxKind) a where
  DOFInputSeed :: !(SIx i) -> !(RawNode (IxProd r i) a) -> !(RawNode i a) -> DOFInputSeed r a

data DOFEnv (r :: IxKind) a = DOFEnv
  { deDiagD :: !(Tab r (Expr a)),
    deInputSeeds :: !(Map.Map Text.Text (DOFInputSeed r a)),
    -- | Scalar variable DOF bindings: vid -> (gradExpr(rIx), lapExpr)
    deScalarSeeds :: !(IM.IntMap (IxExpr r -> RawExpr a, RawExpr a)),
    -- | Enclosing ELet gradient bindings (innermost-first) so `dofDotRaw` and
    -- nested reductions bind each let-gradient once in linear time.
    deLetGrads :: ![(Int, IxExpr r -> RawExpr a)],
    -- | STRef/MTab offsets for lockstep 3-channel TensorST DOF propagation:
    -- primal id -> gMTab id = id + stGOff, sRef/sMTab id = id + stSOff
    deSTGOff :: !Int,
    deSTSOff :: !Int
  }

data DOFState r a = DOFState
  { dsNextVar :: !Int,
    dsNodeCache :: !(Map.Map Digest (SomeDOFTriple r a)),
    dsMultiCache :: !(Map.Map Digest ([SomeRawNodeAny], [SomeRawNodeAny]))
  }

type DOFM r a = State (DOFState r a)

allocDOFVar :: DOFM r a Int
allocDOFVar = do
  v <- gets dsNextVar
  modify' (\st -> st {dsNextVar = v + 1})
  pure v

wrapLetGrads ::
  (TensorScalar a) =>
  [(Int, IxExpr r -> RawExpr a)] ->
  IxExpr r ->
  RawExpr a ->
  RawExpr a
wrapLetGrads revLets k body =
  foldl (\acc (gv, gRhs) -> mkLet gv (gRhs k) acc) body revLets

-- | Propagate DOF triples @(v, g :: r x sh, s :: sh)@ across an entire 'RawNode'
-- DAG, memoizing by Merkle 'Digest'.
dofNode ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab r (Expr a) ->
  Map.Map Text.Text (DOFInputSeed r a) ->
  RawNode i a ->
  DOFTripleNode r i a
dofNode diagD seeds root =
  let isAtomicDOF call = case cnacDOF call of Just _ -> True; Nothing -> False
      stopAtDOF attrs = case lookupPrimAttr customNodeADKey attrs of
        Just (CustomNodeADAttr call _) -> isAtomicDOF call
        Nothing -> False
      stopAtAnyCustom attrs = case lookupPrimAttr customNodeADKey attrs of
        Just _ -> True
        Nothing -> False
      cseForDOF :: (TensorScalar b) => RawNode k b -> RawNode k b
      cseForDOF = cseRawNodeStopAt stopAtDOF
      rootCSE = normalizeCustomADNodeWith isAtomicDOF cseForDOF (cseForDOF root)
      initEnv =
        DOFEnv
          { deDiagD = diagD,
            deInputSeeds = seeds,
            deScalarSeeds = IM.empty,
            deLetGrads = [],
            deSTGOff = 0,
            deSTSOff = 0
          }
      seedMaxVar =
        foldl
          (\acc (DOFInputSeed _ gIn sIn) -> maximum [acc, maxVarInRawNode gIn, maxVarInRawNode sIn])
          0
          (Map.elems seeds)
      initNextVar = max 200000 (1 + max (maxVarInRawNode rootCSE) seedMaxVar)
      initSt =
        DOFState
          { dsNextVar = initNextVar,
            dsNodeCache = Map.empty,
            dsMultiCache = Map.empty
          }
      DOFTripleNode pOut gOut sOut = evalState (dofNodeM initEnv rootCSE) initSt
   in DOFTripleNode pOut (cseRawNodeStopAt stopAtAnyCustom gOut) (cseRawNodeStopAt stopAtAnyCustom sOut)

dofNodeM ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  DOFEnv r a ->
  RawNode i a ->
  DOFM r a (DOFTripleNode r i a)
dofNodeM env0 node = do
  let dig = rawNodeDigest node
      sh = rawNodeShape node
  mCached <- gets (Map.lookup dig . dsNodeCache)
  case mCached of
    Just (SomeDOFTriple sh' tr)
      | Just Refl <- eqSIx sh sh' -> pure tr
    _ -> do
      tr <- computeDOFNode node
      modify' (\st -> st {dsNodeCache = Map.insert dig (SomeDOFTriple sh tr) (dsNodeCache st)})
      pure tr
  where
    -- A RawNode is an independent table scope: never leak an enclosing
    -- consumer's local ELet / TensorST bindings into a child RawNode!
    env = env0 {deScalarSeeds = IM.empty, deLetGrads = [], deSTGOff = 0, deSTSOff = 0}
    srSh = six @r
    diagD = deDiagD env

    computeDOFNode :: RawNode i a -> DOFM r a (DOFTripleNode r i a)
    computeDOFNode = \case
      n@(NInput _ nm sh) ->
        case Map.lookup nm (deInputSeeds env) of
          Just (DOFInputSeed sh' gIn sIn)
            | Just Refl <- eqSIx sh sh' -> pure (DOFTripleNode n gIn sIn)
          _ -> pure (DOFTripleNode n (zeroRawNode (SIxProd srSh sh)) (zeroRawNode sh))
      n@(NFor _ sh v body) -> do
        (_, gBodyFn, sBody) <- dofExprM env body
        pVar <- allocDOFVar
        let pSh = SIxProd srSh sh
            gBody = substIxVarExpr v (RIxSnd (RIxVar pVar pSh)) (gBodyFn (RIxFst (RIxVar pVar pSh)))
        pure (DOFTripleNode n (mkFor pSh pVar gBody) (mkFor sh v sBody))
      n@(NReindex _ morph inner) -> do
        DOFTripleNode _ gIn sIn <- dofNodeM env inner
        gOut <- case morph of
          MorphIso iso -> pure (mkReindex (MorphIso (IsoProd (IsoRefl srSh) iso)) gIn)
          MorphPrism pr -> pure (mkReindex (MorphPrism (PrismProd (PrismIso (IsoRefl srSh)) pr)) gIn)
          MorphAffine aff -> do
            pVar <- allocDOFVar
            dv <- allocDOFVar
            let srcSh = SIxProd srSh (rawNodeShape n)
                dstSh = rawNodeShape inner
                pIx = RIxVar pVar srcSh
            pure
              ( mkFor
                  srcSh
                  pVar
                  (mkGuardedAffine aff (RIxSnd pIx) dv (mkIndex gIn (RIxPair (RIxFst pIx) (RIxVar dv dstSh))))
              )
        pure (DOFTripleNode n gOut (mkReindex morph sIn))
      n@(NScatter _ cm si sj v dstIx valE) -> do
        (_, gValFn, sVal) <- dofExprM env valE
        let (gOut, sOut) = dofScatterIR cm si sj diagD v dstIx valE gValFn sVal n
        pure (DOFTripleNode n gOut sOut)
      n@(NRunAccum _ cm sh (AccumProgram stms)) -> do
        (gOut, sOut) <- dofRunAccumM env cm sh stms n
        pure (DOFTripleNode n gOut sOut)
      n@(NRunST _ sh (STProgram stms resId)) -> do
        let baseOff = 1 + maxSTId stms
            gOff = baseOff
            sOff = 2 * baseOff
            envST = env {deSTGOff = gOff, deSTSOff = sOff}
        stms' <- concat <$> mapM (dofSTStmtM envST) stms
        let gNode = mkRunST (SIxProd srSh sh) (STProgram stms' (resId + gOff))
            sNode = mkRunST sh (STProgram stms' (resId + sOff))
        pure (DOFTripleNode n gNode sNode)
      n@(NRunSTOut _ call idx) -> do
        let stms = smcStmts call
            sh = rawNodeShape n
            resId = stOutSpecsIds (smcOuts call) !! outIdxInt idx
            baseOff = 1 + maxSTId stms
            gOff = baseOff
            sOff = 2 * baseOff
            envST = env {deSTGOff = gOff, deSTSOff = sOff}
        stms' <- concat <$> mapM (dofSTStmtM envST) stms
        let gNode = mkRunST (SIxProd srSh sh) (STProgram stms' (resId + gOff))
            sNode = mkRunST sh (STProgram stms' (resId + sOff))
        pure (DOFTripleNode n gNode sNode)
      n@(NScan _ sh initE xs cVar xVar stepE) -> do
        (gOut, sOut) <- dofScanRecurrenceM env sh initE xs cVar xVar stepE
        pure (DOFTripleNode n gOut sOut)
      n@(NAssocScan _ mon sh xs)
        | msFastKind mon == MonoidFastCustom -> do
            (gOut, sOut) <- dofScanRecurrenceM env sh (msEmpty mon) xs (msLhsVar mon) (msRhsVar mon) (msCombine mon)
            pure (DOFTripleNode n gOut sOut)
        | otherwise -> do
            DOFTripleNode pXs gXs sXs <- dofNodeM env xs
            let (gOut, sOut) = dofAssocScanIR mon sh diagD pXs n gXs sXs
            pure (DOFTripleNode n gOut sOut)
      n@(NContract _ sr spec) -> do
        opDOFs <-
          mapM
            ( \(ContractOperand opN ls) -> do
                DOFTripleNode _ gN sN <- dofNodeM env opN
                pure (ContractOperand gN ls, ContractOperand sN ls)
            )
            (csOperands spec)
        let (gOut, sOut) = dofContractIR sr spec diagD n opDOFs
        pure (DOFTripleNode n gOut sOut)
      n@(NKernelPrim _ call idx) -> do
        let spec = kcSpec call
            cDig = kcDigest call
            outSh = rawNodeShape n
            k = outIdxInt idx
        case lookupPrimAttr kernelDOFRuleKey (kpAttrs spec) of
          Just dofRule -> do
            (gOuts, sOuts) <- evalMultiDOFCall env cDig dofRule (hNodeArgsToAnyDOF (kcArgs call))
            projectMultiDOF ("KernelPrimSpec " <> Text.unpack (kpName spec)) n outSh k gOuts sOuts
          Nothing ->
            error ("dofNode: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no ad_kernel_dof_rule in PrimAttrMap")
      n@(NIterate {}) ->
        if Set.disjoint (Set.fromList (collectInputNamesNode n)) (Map.keysSet (deInputSeeds env))
          then pure (DOFTripleNode n (zeroRawNode (SIxProd srSh (rawNodeShape n))) (zeroRawNode (rawNodeShape n)))
          else error "dofNode: direct forward-Laplacian AD through NIterate is not supported; differentiate inside the step function instead"
      n@(NAnnotate _ attrs _)
        | Just (AffineScanAttr shA (asN :: RawNode iA aA) bsN) <- lookupPrimAttr affineScanAttrKey attrs,
          Just Refl <- eqT @a @aA,
          Just Refl <- eqSIx (rawNodeShape n) shA -> do
            DOFTripleNode pA gA sA <- dofNodeM env asN
            DOFTripleNode pB gB sB <- dofNodeM env bsN
            let pY =
                  if rawNodeDigest pA == rawNodeDigest asN && rawNodeDigest pB == rawNodeDigest bsN
                    then n
                    else withIxSet shA $
                      let lvl = 1 + max (maxVarInNode pA) (maxVarInNode pB)
                       in tabToRawNode lvl (koggeStoneAffineScan (rawNodeToTab pA) (rawNodeToTab pB))
                (gY, sY) = dofAffineScanIR shA (deDiagD env) pA pY gA sA gB sB
            pure (DOFTripleNode pY gY sY)
      n@(NAnnotate _ attrs inner) ->
        case lookupPrimAttr customNodeADKey attrs of
          Just (CustomNodeADAttr call outIdx)
            | Just dofRule <- cnacDOF call -> do
                let cDig = cnacId call
                    outSh = rawNodeShape n
                (gOuts, sOuts) <- evalMultiDOFCall env cDig dofRule (cnacInputs call)
                projectMultiDOF ("CustomNodeADCall " <> Text.unpack (cnacName call)) n outSh outIdx gOuts sOuts
          _ -> do
            DOFTripleNode pIn gIn sIn <- dofNodeM env inner
            pure (DOFTripleNode (mkAnnotateNode attrs pIn) gIn sIn)

dofScanRecurrenceM ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  DOFEnv r a ->
  SIx i ->
  RawExpr a ->
  RawNode i a ->
  Int ->
  Int ->
  RawExpr a ->
  DOFM r a (RawNode (IxProd r i) a, RawNode i a)
dofScanRecurrenceM env sh initE xs cVar xVar stepE = do
  let srSh = six @r
  (_, gInitFn, sInit) <- dofExprM env initE
  DOFTripleNode pXs gXs sXs <- dofNodeM env xs
  ixVar <- allocDOFVar
  rVar <- allocDOFVar
  let cId = 0
      gCId = 1 -- MTab r a
      sCId = 2
      outGId = 3 -- MTab (r x sh) a
      outSId = 4 -- MTab sh a
      tmpVId = 5
      tmpGId = 6 -- MTab r a
      tmpSId = 7
      gCRead rIx = mkReadMTab gCId srSh rIx
      gXRead rIx = mkIndex gXs (RIxPair rIx (RIxVar ixVar sh))
      envStep =
        env
          { deScalarSeeds =
              IM.insert cVar (gCRead, mkReadRef @a sCId) $
                IM.insert xVar (gXRead, mkIndex sXs (RIxVar ixVar sh)) (deScalarSeeds env)
          }
  (_, gStepFn, sStep0) <- dofExprM envStep stepE
  let subStep = substScalarVarsInExpr (IM.fromList [(cVar, mkReadRef @a cId), (xVar, mkIndex pXs (RIxVar ixVar sh))])
      stepP = subStep stepE
      stepG rIx = subStep (gStepFn rIx)
      stepS = subStep sStep0
      initGNode = mkFor srSh rVar (gInitFn (RIxVar rVar srSh))
      stms =
        [ STNewRef cId initE,
          STNewMTab gCId srSh initGNode,
          STNewRef sCId sInit,
          STNewMTab outGId (SIxProd srSh sh) (zeroRawNode (SIxProd srSh sh) :: RawNode (IxProd r i) a),
          STNewMTab outSId sh (zeroRawNode sh :: RawNode i a),
          STNewMTab tmpGId srSh (zeroRawNode srSh :: RawNode r a),
          STFor
            sh
            ixVar
            [ STNewRef tmpVId stepP,
              STFor srSh rVar [STWriteMTab tmpGId srSh (RIxVar rVar srSh) (stepG (RIxVar rVar srSh))],
              STNewRef tmpSId stepS,
              STWriteRef cId (mkReadRef @a tmpVId),
              STFor
                srSh
                rVar
                [ STWriteMTab gCId srSh (RIxVar rVar srSh) (mkReadMTab tmpGId srSh (RIxVar rVar srSh) :: RawExpr a),
                  STWriteMTab outGId (SIxProd srSh sh) (RIxPair (RIxVar rVar srSh) (RIxVar ixVar sh)) (mkReadMTab tmpGId srSh (RIxVar rVar srSh) :: RawExpr a)
                ],
              STWriteRef sCId (mkReadRef @a tmpSId),
              STWriteMTab outSId sh (RIxVar ixVar sh) (mkReadRef @a tmpSId)
            ]
        ]
  pure (mkRunST (SIxProd srSh sh) (STProgram stms outGId), mkRunST sh (STProgram stms outSId))

hNodeArgsToAnyDOF :: HNodeArgs specs -> [SomeRawNodeAny]
hNodeArgsToAnyDOF HNNil = []
hNodeArgsToAnyDOF (HNCons n rest) = SomeRawNodeAny (rawNodeShape n) n : hNodeArgsToAnyDOF rest

evalMultiDOFCall ::
  forall r a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  DOFEnv r a ->
  Digest ->
  CustomKernelDOFRule ->
  [SomeRawNodeAny] ->
  DOFM r a ([SomeRawNodeAny], [SomeRawNodeAny])
evalMultiDOFCall env cDig dofRule inBoxes = do
  mCached <- gets (Map.lookup cDig . dsMultiCache)
  case mCached of
    Just res -> pure res
    Nothing -> do
      (pIns, gIns, sIns) <- collectInDOFs inBoxes
      let res = runCustomKernelDOF dofRule (deDiagD env) pIns gIns sIns
      modify' (\st -> st {dsMultiCache = Map.insert cDig res (dsMultiCache st)})
      pure res
  where
    srSh = six @r
    collectInDOFs [] = pure ([], [], [])
    collectInDOFs (SomeRawNodeAny sh (inN :: RawNode ish ib) : rest) = do
      (pR, gR, sR) <- collectInDOFs rest
      case eqT @a @ib of
        Just Refl -> do
          DOFTripleNode pN gN sN <- dofNodeM env inN
          pure
            ( SomeRawNodeAny sh pN : pR,
              SomeRawNodeAny (SIxProd srSh sh) gN : gR,
              SomeRawNodeAny sh sN : sR
            )
        Nothing ->
          pure
            ( SomeRawNodeAny sh inN : pR,
              SomeRawNodeAny (SIxProd srSh sh) (zeroRawNode (SIxProd srSh sh) :: RawNode (IxProd r ish) ib) : gR,
              SomeRawNodeAny sh (zeroRawNode sh :: RawNode ish ib) : sR
            )

projectMultiDOF ::
  forall r i a.
  (IxSet r, TensorScalar a) =>
  String ->
  RawNode i a ->
  SIx i ->
  Int ->
  [SomeRawNodeAny] ->
  [SomeRawNodeAny] ->
  DOFM r a (DOFTripleNode r i a)
projectMultiDOF label primalNode outSh k gOuts sOuts =
  case (drop k gOuts, drop k sOuts) of
    (SomeRawNodeAny gSh (gN :: RawNode gK gb) : _, SomeRawNodeAny sSh (sN :: RawNode sK sb) : _)
      | Just Refl <- eqT @a @gb,
        Just Refl <- eqT @a @sb,
        Just Refl <- eqSIx (SIxProd (six @r) outSh) gSh,
        Just Refl <- eqSIx outSh sSh ->
          pure (DOFTripleNode primalNode gN sN)
    _ ->
      error ("dofNode: " <> label <> " DOF rule output #" <> show k <> " shape/scalar mismatch")

dofRunAccumM ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  DOFEnv r a ->
  MonoidSpec a ->
  SIx i ->
  [AccumStmt i a] ->
  RawNode i a ->
  DOFM r a (RawNode (IxProd r i) a, RawNode i a)
dofRunAccumM env cm sh stms primalOut =
  withIxSet sh $
    withFloatAdd @a (pure (zeroRawNode (SIxProd (six @r) sh), zeroRawNode sh)) $ do
      let srSh = six @r
          outShG = SIxProd srSh sh
          diagD = deDiagD env
          outTab = rawNodeToTab primalOut
      rVar <- allocDOFVar
      gBody <- mapM (dofAccG rVar outTab) stms
      let gOut = mkRunAccum (addMonoidSpec @a) outShG (AccumProgram [AccumParFor srSh rVar gBody])
      sOut <-
        if commMonoidIsAdd cm
          then do
            sBody <- mapM dofAccSAdd stms
            pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram sBody))
          else
            if msFastKind cm == MonoidFastLogAddExp
              then do
                sBody <- mapM (dofAccSLSE diagD outTab) stms
                let wSumNode = mkRunAccum (addMonoidSpec @a) sh (AccumProgram sBody)
                    wSumTab = rawNodeToTab wSumNode
                    gOutTab = rawNodeToTab gOut
                    lvl = rVar + 2
                pure $
                  tabToRawNode lvl $
                    forIx @i $ \ix ->
                      (wSumTab ! ix) - sumIx @r (\k -> (diagD ! k) * (gOutTab ! IxPair k ix) * (gOutTab ! IxPair k ix))
              else do
                sBody <- mapM (dofAccSWeight outTab) stms
                pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram sBody))
      pure (gOut, sOut)
  where
    dofAccG :: Int -> Tab i (Expr a) -> AccumStmt i a -> DOFM r a (AccumStmt (IxProd r i) a)
    dofAccG rVar outTab = \case
      AccumWrite ix valE -> do
        (pV, gFn, _) <- dofExprM env valE
        let rIx = RIxVar rVar (six @r)
            gV = gFn rIx
            outE =
              if commMonoidIsAdd cm
                then gV
                else
                  let w = commMonoidElementWeight cm (rawExprToExpr pV) (outTab ! ix)
                   in mulRawExpr (unExpr w (1 + max rVar (maxVarInExpr pV))) gV
        pure (AccumWrite (RIxPair rIx ix) outE)
      AccumParFor jSh v body -> AccumParFor jSh v <$> mapM (dofAccG rVar outTab) body
      AccumWhen c body -> AccumWhen c <$> mapM (dofAccG rVar outTab) body

    dofAccSAdd :: AccumStmt i a -> DOFM r a (AccumStmt i a)
    dofAccSAdd = \case
      AccumWrite ix valE -> do
        (_, _, sV) <- dofExprM env valE
        pure (AccumWrite ix sV)
      AccumParFor jSh v body -> AccumParFor jSh v <$> mapM dofAccSAdd body
      AccumWhen c body -> AccumWhen c <$> mapM dofAccSAdd body

    dofAccSLSE :: Tab r (Expr a) -> Tab i (Expr a) -> AccumStmt i a -> DOFM r a (AccumStmt i a)
    dofAccSLSE diagD outTab = \case
      AccumWrite ix valE -> do
        (pV, gFn, sV) <- dofExprM env valE
        let lvl = 1 + maximum [maxVarInIx ix, maxVarInExpr pV, maxVarInExpr sV]
            contrib =
              unExpr
                ( let p = exp (rawExprToExpr pV - (outTab ! ix))
                      gn2 = sumIx @r (\k -> (diagD ! k) * rawExprToExpr (gFn k) * rawExprToExpr (gFn k))
                   in p * (rawExprToExpr sV + gn2)
                )
                lvl
        pure (AccumWrite ix contrib)
      AccumParFor jSh v body -> AccumParFor jSh v <$> mapM (dofAccSLSE diagD outTab) body
      AccumWhen c body -> AccumWhen c <$> mapM (dofAccSLSE diagD outTab) body

    dofAccSWeight :: Tab i (Expr a) -> AccumStmt i a -> DOFM r a (AccumStmt i a)
    dofAccSWeight outTab = \case
      AccumWrite ix valE -> do
        (pV, _, sV) <- dofExprM env valE
        let lvl = 1 + max (maxVarInExpr pV) (maxVarInExpr sV)
            w = commMonoidElementWeight cm (rawExprToExpr pV) (outTab ! ix)
        pure (AccumWrite ix (mulRawExpr (unExpr w lvl) sV))
      AccumParFor jSh v body -> AccumParFor jSh v <$> mapM (dofAccSWeight outTab) body
      AccumWhen c body -> AccumWhen c <$> mapM (dofAccSWeight outTab) body

dofSTStmtM ::
  forall r a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  DOFEnv r a ->
  STStmt ->
  DOFM r a [STStmt]
dofSTStmtM env = \case
  STNewRef rid (e :: RawExpr b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, gFn, sE) <- dofExprM env e
        rVar <- allocDOFVar
        let srSh = six @r
        pure
          [ STNewRef rid pE,
            STNewMTab (rid + deSTGOff env) srSh (zeroRawNode srSh :: RawNode r a),
            STFor srSh rVar [STWriteMTab (rid + deSTGOff env) srSh (RIxVar rVar srSh) (gFn (RIxVar rVar srSh))],
            STNewRef (rid + deSTSOff env) sE
          ]
      Nothing -> pure [STNewRef rid e]
  STWriteRef rid (e :: RawExpr b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, gFn, sE) <- dofExprM env e
        rVar <- allocDOFVar
        let srSh = six @r
        pure
          [ STWriteRef (rid + deSTSOff env) sE,
            STFor srSh rVar [STWriteMTab (rid + deSTGOff env) srSh (RIxVar rVar srSh) (gFn (RIxVar rVar srSh))],
            STWriteRef rid pE
          ]
      Nothing -> pure [STWriteRef rid e]
  STNewMTab tid sh (n :: RawNode j b) ->
    case eqT @a @b of
      Just Refl -> do
        DOFTripleNode pN gN sN <- dofNodeM env n
        pure
          [ STNewMTab tid sh pN,
            STNewMTab (tid + deSTGOff env) (SIxProd (six @r) sh) gN,
            STNewMTab (tid + deSTSOff env) sh sN
          ]
      Nothing -> pure [STNewMTab tid sh n]
  STWriteMTab tid sh ix (e :: RawExpr b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, gFn, sE) <- dofExprM env e
        rVar <- allocDOFVar
        let srSh = six @r
        pure
          [ STWriteMTab (tid + deSTSOff env) sh ix sE,
            STFor srSh rVar [STWriteMTab (tid + deSTGOff env) (SIxProd srSh sh) (RIxPair (RIxVar rVar srSh) ix) (gFn (RIxVar rVar srSh))],
            STWriteMTab tid sh ix pE
          ]
      Nothing -> pure [STWriteMTab tid sh ix e]
  STAtomicAddMTab tid sh ix (e :: RawExpr b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, gFn, sE) <- dofExprM env e
        rVar <- allocDOFVar
        let srSh = six @r
        pure
          [ STAtomicAddMTab (tid + deSTSOff env) sh ix sE,
            STFor srSh rVar [STAtomicAddMTab (tid + deSTGOff env) (SIxProd srSh sh) (RIxPair (RIxVar rVar srSh) ix) (gFn (RIxVar rVar srSh))],
            STAtomicAddMTab tid sh ix pE
          ]
      Nothing -> pure [STAtomicAddMTab tid sh ix e]
  STFor sh v body -> do
    body' <- concat <$> mapM (dofSTStmtM env) body
    pure [STFor sh v body']
  STWhile cond body -> do
    body' <- concat <$> mapM (dofSTStmtM env) body
    pure [STWhile cond body']
  STWhen cond body -> do
    body' <- concat <$> mapM (dofSTStmtM env) body
    pure [STWhen cond body']
  STParFor sh v body -> do
    body' <- concat <$> mapM (dofSTStmtM env) body
    pure [STParFor sh v body']
  STReduce (mon :: MonoidSpec b) sh v body rid ->
    if msFastKind mon == MonoidFastCustom
      then do
        let stepE =
              substScalarVarsInExpr
                (IM.fromList [(msLhsVar mon, mkReadRef @b rid), (msRhsVar mon, body)])
                (msCombine mon)
        concat <$> mapM (dofSTStmtM env) [STWriteRef rid (msEmpty mon), STFor sh v [STWriteRef rid stepE]]
      else dofSTStmtM env (STWriteRef rid (mkReduce mon sh v body))
  STContractUpdate {} ->
    error "Janus.Tensor.AD.Laplacian: direct DOF through STContractUpdate requires a custom AD boundary (callADPrim)"

-- | Scalar DOF propagation returning @(primal, rIx -> grad[rIx], laplacian)@.
dofExprM ::
  forall r a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  DOFEnv r a ->
  RawExpr a ->
  DOFM r a (RawExpr a, IxExpr r -> RawExpr a, RawExpr a)
dofExprM env = \case
  e@(ELit {}) -> pure (e, const zeroRawExpr, zeroRawExpr)
  e@(EScalarVar _ vid _) ->
    case IM.lookup vid (deScalarSeeds env) of
      Just (gFn, sE) -> pure (e, gFn, sE)
      Nothing -> pure (e, const zeroRawExpr, zeroRawExpr)
  e@(EOrd {}) -> pure (e, const zeroRawExpr, zeroRawExpr)
  e@(EShapeSize {}) -> pure (e, const zeroRawExpr, zeroRawExpr)
  e@(EUnOp _ op x) -> do
    (px, gx, sx) <- dofExprM env x
    lvl <- allocDOFVar
    let fp = unExpr (unOpDeriv1 op (rawExprToExpr px)) lvl
        fpp = unExpr (unOpDeriv2 op (rawExprToExpr px)) lvl
        g2 = dofDotRaw (deDiagD env) (deLetGrads env) lvl gx gx
        gOut rIx = mulRawExpr fp (gx rIx)
        sOut = addRawExpr (mulRawExpr fp sx) (mulRawExpr fpp g2)
    pure (e, gOut, sOut)
  ERealPart {} -> error "dofExprM: complex scalars are not supported in real Forward Laplacian (DOF)"
  EImagPart {} -> error "dofExprM: complex scalars are not supported in real Forward Laplacian (DOF)"
  EMkComplex {} -> error "dofExprM: complex scalars are not supported in real Forward Laplacian (DOF)"
  e@(EBinOp _ op x y) -> do
    (px, gx, sx) <- dofExprM env x
    (py, gy, sy) <- dofExprM env y
    case op of
      BAdd ->
        pure (e, \rIx -> addRawExpr (gx rIx) (gy rIx), addRawExpr sx sy)
      BSub ->
        pure (e, \rIx -> subRawExpr (gx rIx) (gy rIx), subRawExpr sx sy)
      BMul -> do
        lvl <- allocDOFVar
        let cross = dofDotRaw (deDiagD env) (deLetGrads env) lvl gx gy
            gOut rIx = addRawExpr (mulRawExpr py (gx rIx)) (mulRawExpr px (gy rIx))
            sOut = addRawExpr (addRawExpr (mulRawExpr py sx) (mulRawExpr px sy)) (mulRawExpr (mkLit 2) cross)
        pure (e, gOut, sOut)
      _ -> do
        lvl <- allocDOFVar
        let (fxE, fyE) = binOpDeriv1 op (rawExprToExpr px) (rawExprToExpr py)
            (fxxE, fxyE, fyyE) = binOpDeriv2 op (rawExprToExpr px) (rawExprToExpr py)
            fx = unExpr fxE lvl
            fy = unExpr fyE lvl
            fxx = unExpr fxxE lvl
            fxy = unExpr fxyE lvl
            fyy = unExpr fyyE lvl
            gxx = dofDotRaw (deDiagD env) (deLetGrads env) lvl gx gx
            gxy = dofDotRaw (deDiagD env) (deLetGrads env) lvl gx gy
            gyy = dofDotRaw (deDiagD env) (deLetGrads env) lvl gy gy
            gOut rIx = addRawExpr (mulRawExpr fx (gx rIx)) (mulRawExpr fy (gy rIx))
            sOut =
              foldl'
                addRawExpr
                zeroRawExpr
                [ mulRawExpr fx sx,
                  mulRawExpr fy sy,
                  mulRawExpr fxx gxx,
                  mulRawExpr (mulRawExpr (mkLit 2) fxy) gxy,
                  mulRawExpr fyy gyy
                ]
        pure (e, gOut, sOut)
  e@(ECmp {}) -> pure (e, const zeroRawExpr, zeroRawExpr)
  e@(ESelect _ c t f) -> do
    (_, gt, st) <- dofExprM env t
    (_, gf, sf) <- dofExprM env f
    pure (e, \rIx -> mkSelect c (gt rIx) (gf rIx), mkSelect c st sf)
  e@(EIf _ c t f) -> do
    (_, gt, st) <- dofExprM env t
    (_, gf, sf) <- dofExprM env f
    pure (e, \rIx -> mkIf c (gt rIx) (gf rIx), mkIf c st sf)
  e@(ELet _ v (rhs :: RawExpr b) body) ->
    case eqT @a @b of
      Just Refl -> do
        (_, gRhs, sRhs) <- dofExprM env rhs
        gv <- allocDOFVar
        sv <- allocDOFVar
        let gvExpr = mkScalarVar gv (Text.pack ("glet_" <> show v))
            svExpr = mkScalarVar sv (Text.pack ("slet_" <> show v))
            env' =
              env
                { deScalarSeeds = IM.insert v (const gvExpr, svExpr) (deScalarSeeds env),
                  deLetGrads = (gv, gRhs) : deLetGrads env
                }
        (_, gBody, sBody) <- dofExprM env' body
        pure (e, \rIx -> mkLet v rhs (mkLet gv (gRhs rIx) (gBody rIx)), mkLet v rhs (mkLet sv sRhs sBody))
      Nothing -> do
        (_, gBody, sBody) <- dofExprM env body
        pure (e, \rIx -> mkLet v rhs (gBody rIx), mkLet v rhs sBody)
  e@(ECast {}) -> pure (e, const zeroRawExpr, zeroRawExpr)
  e@(EIndex _ node ix) -> do
    DOFTripleNode _ gN sN <- dofNodeM env node
    pure (e, \rIx -> mkIndex gN (RIxPair rIx ix), mkIndex sN ix)
  e@(EReduce _ mon sh v body)
    | msFastKind mon == MonoidFastCustom -> do
        (_, gx, sx) <- dofExprM env (desugarCustomReduceExpr mon sh v body)
        pure (e, gx, sx)
    | otherwise -> do
        (pBody, gBodyFn, sBody) <- dofExprM env body
        lvl <- allocDOFVar
        let fv ix = rawExprToExpr (substIxVarExpr v ix pBody)
            fg rIx ix = rawExprToExpr (substIxVarExpr v ix (wrapLetGrads (deLetGrads env) rIx (gBodyFn rIx)))
            fs ix = rawExprToExpr (substIxVarExpr v ix sBody)
            (gTab, sExpr) = dofReduceIR mon sh (deDiagD env) fv fg fs (rawExprToExpr e)
        pure (e, \rIx -> unExpr (gTab ! rIx) lvl, unExpr sExpr lvl)
  e@(EScalarPrim _ spec args) ->
    case lookupPrimAttr scalarADRuleKey (spAttrs spec) of
      Just rule ->
        case csadDOF rule of
          Just dofRule -> do
            (ps, gs, ss) <- dofHExprArgsM env args
            lvl <- allocDOFVar
            _ <- allocDOFVar
            let (gTab, sE) = runCustomScalarDOF dofRule (deDiagD env) ps gs ss
            pure (e, \rIx -> unExpr (gTab ! rIx) lvl, unExpr sE lvl)
          Nothing ->
            error ("dofExprM: ScalarPrimSpec " <> Text.unpack (spName spec) <> " has no csadDOF rule")
      Nothing ->
        error ("dofExprM: ScalarPrimSpec " <> Text.unpack (spName spec) <> " has no ad_scalar_rule")
  e@(EAnnotate _ _ x) -> do
    (_, gx, sx) <- dofExprM env x
    pure (e, gx, sx)
  e@(EReadSTRef _ rid) ->
    if deSTSOff env > 0
      then
        pure
          ( e,
            \rIx -> mkReadMTab (rid + deSTGOff env) (six @r) rIx,
            mkReadRef (rid + deSTSOff env)
          )
      else pure (e, const zeroRawExpr, zeroRawExpr)
  e@(EReadMTab _ tid sh ix) ->
    if deSTSOff env > 0
      then
        pure
          ( e,
            \rIx -> mkReadMTab (tid + deSTGOff env) (SIxProd (six @r) sh) (RIxPair rIx ix),
            mkReadMTab (tid + deSTSOff env) sh ix
          )
      else pure (e, const zeroRawExpr, zeroRawExpr)
  e@(ERunSTScalar _ (STProgram stms resE)) -> do
    let baseOff = 1 + maxSTId stms
        gOff = baseOff
        sOff = 2 * baseOff
        envST = env {deSTGOff = gOff, deSTSOff = sOff}
    stms' <- concat <$> mapM (dofSTStmtM envST) stms
    (_, gResFn, sRes) <- dofExprM envST resE
    pure
      ( e,
        \rIx -> mkRunSTScalar (STProgram stms' (gResFn rIx)),
        mkRunSTScalar (STProgram stms' sRes)
      )
  e@(EGuardedAffine _ aff ix dv body) -> do
    (_, gBodyFn, sBody) <- dofExprM env body
    pure
      ( e,
        \rIx -> mkGuardedAffine aff ix dv (gBodyFn rIx),
        mkGuardedAffine aff ix dv sBody
      )

dofHExprArgsM ::
  forall r a ts.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  DOFEnv r a ->
  HExprArgs ts ->
  DOFM r a ([Expr a], [Tab r (Expr a)], [Expr a])
dofHExprArgsM _ HANil = pure ([], [], [])
dofHExprArgsM env (HACons (e :: RawExpr b) rest) = do
  (ps, gs, ss) <- dofHExprArgsM env rest
  case eqT @a @b of
    Just Refl -> do
      (pe, geFn, se) <- dofExprM env e
      pure (rawExprToExpr pe : ps, forIx @r (\rIx -> rawExprToExpr (wrapLetGrads (deLetGrads env) rIx (geFn rIx))) : gs, rawExprToExpr se : ss)
    Nothing -> pure (ps, gs, ss)

dofDotRaw ::
  forall r a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab r (Expr a) ->
  [(Int, IxExpr r -> RawExpr a)] ->
  Int ->
  (IxExpr r -> RawExpr a) ->
  (IxExpr r -> RawExpr a) ->
  RawExpr a
dofDotRaw diagD revLets lvl g1 g2 =
  withFloatAdd @a zeroRawExpr $
    let kVar = lvl
        kIx = RIxVar kVar (six @r)
        dK = unExpr (diagD ! kIx) (lvl + 1)
        term = wrapLetGrads revLets kIx (mulRawExpr (mulRawExpr dK (g1 kIx)) (g2 kIx))
     in if isZeroRawExpr term
          then zeroRawExpr
          else mkReduce (addMonoidSpec @a) (six @r) kVar term

withFloatAdd ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ((Floating a, Ord a, Show a) => r) ->
  r
withFloatAdd fb k =
  case eqT @a @Double of
    Just Refl -> k
    Nothing -> case eqT @a @Float of
      Just Refl -> k
      Nothing -> fb

--------------------------------------------------------------------------------
-- 3. Pure High-Level Forward Laplacian & General DOF Surface API
--------------------------------------------------------------------------------

data LeafInj (r :: IxKind) where
  LeafInj :: (IxSet sh) => !(SIx sh) -> !(IxExpr sh -> IxExpr r) -> LeafInj r

data CoprodPlan where
  CoprodPlan :: (IxSet r) => !(SIx r) -> ![LeafInj r] -> CoprodPlan

-- | Build a coproduct index set @r@ spanning a non-empty list of leaf shapes,
-- together with exact ordinal injections @IxExpr sh_k -> IxExpr r@ (works for
-- both static and dynamic 'IxDyn' shapes!).
buildCoprodPlan :: [SomeRawNodeAny] -> Maybe CoprodPlan
buildCoprodPlan [] = Nothing
buildCoprodPlan [SomeRawNodeAny sh _] =
  withIxSet sh $ Just (CoprodPlan sh [LeafInj sh id])
buildCoprodPlan (SomeRawNodeAny sh _ : rest) =
  withIxSet sh $ case buildCoprodPlan rest of
    Nothing -> Just (CoprodPlan sh [LeafInj sh id])
    Just (CoprodPlan rRest injsRest) ->
      Just
        ( CoprodPlan
            (SIxSum sh rRest)
            ( LeafInj sh (RIxInL rRest)
                : map (\(LeafInj s inj) -> LeafInj s (RIxInR sh . inj)) injsRest
            )
        )

-- | Single-pass Forward Laplacian (DOF with @L = I, D = 1@) returning
-- @(f(x), grad f(x), Laplacian f(x))@ for any scalar-valued function
-- @f :: x -> Expr a@ over structured 'ADArg's ('Tab', 'Expr', 'FTraversable'
-- HKD records @t ADVal@, tuples, 'V2'\/'V3'\/'V4', lists, 'Maybe').
-- Output is plain @Expr@ \/ @Tab@ IR, so it composes directly with 'grad'
-- (e.g., training PINNs or Neural Quantum States w.r.t. parameters @theta@!).
forwardLaplacian ::
  forall x a.
  (ADArg x, TensorScalar a, Floating a, Ord a, Show a) =>
  (x -> Expr a) ->
  x ->
  (Expr a, x, Expr a)
forwardLaplacian f x =
  let used = adCollectInputNames x
      (symX, namedX) = adMkSymbolic "__ad_dof" used x
      replMap = Map.fromList namedX
      rawOut = buildNode (materialize (forIx @IxUnit (\_ -> f symX)))
      matching =
        [ (nm, box)
          | (nm, box@(SomeRawNodeAny _ (_ :: RawNode sh b))) <- namedX,
            Just Refl <- [eqT @a @b]
        ]
   in case buildCoprodPlan (map snd matching) of
        Nothing -> (f x, adZeroLike x, 0)
        Just (CoprodPlan (_ :: SIx r) injs) ->
          let diag1 = forIx @r (const (1 :: Expr a))
              seedPairs =
                [ ( nm,
                    let lTab =
                          forIx @(IxProd r sh) $ \(IxPair rIx kIx) ->
                            select (ixOrd rIx .== ixOrd (inj kIx)) (1 :: Expr a) 0
                     in DOFInputSeed sh (buildNode (materialize lTab)) (zeroRawNode sh)
                  )
                  | ((nm, _), LeafInj (sh :: SIx sh) inj) <- zip matching injs
                ]
              DOFTripleNode p0 g0 s0 = dofNode diag1 (Map.fromList seedPairs) rawOut
              pTab = rawNodeToTab (substInputNodeHetero replMap p0)
              gTab = rawNodeToTab (substInputNodeHetero replMap g0)
              sTab = rawNodeToTab (substInputNodeHetero replMap s0)
              injMap = Map.fromList (zip (map fst matching) injs)
              gradBoxes =
                [ case Map.lookup nm injMap of
                    Just (LeafInj (sh :: SIx sh) inj) ->
                      let gLeaf :: Tab sh (Expr a)
                          gLeaf = forIx @sh (\kIx -> gTab ! IxPair (inj kIx) IxUnit)
                       in SomeRawNodeAny sh (buildNode (materialize gLeaf))
                    Nothing ->
                      case box of
                        SomeRawNodeAny sh (_ :: RawNode sh b) ->
                          SomeRawNodeAny sh (zeroRawNode sh :: RawNode sh b)
                  | (nm, box) <- namedX
                ]
              gradX = adRebuildFromNodes "forwardLaplacian(grad)" gradBoxes x
           in (pTab ! IxUnit, gradX, sTab ! IxUnit)

-- | Direct 'FTraversable'-constrained 'forwardLaplacian' on HKD records.
forwardLaplacianF ::
  forall t a.
  (FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  (t ADVal -> Expr a) ->
  t ADVal ->
  (Expr a, t ADVal, Expr a)
forwardLaplacianF = forwardLaplacian

-- | Single-pass Forward Laplacian for vector/tensor-valued functions
-- @f :: Tab i (Expr a) -> Tab j (Expr a)@, returning
-- @(f(x), J_f^T(x) :: i x j, Laplacian f(x) :: j)@.
forwardLaplacianTab ::
  forall i j a.
  (IxSet i, IxSet j, TensorScalar a, Floating a, Ord a, Show a) =>
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  (Tab j (Expr a), Tab (IxProd i j) (Expr a), Tab j (Expr a))
forwardLaplacianTab f x =
  let eyeL = forIx @(IxProd i i) (\(IxPair a b) -> select (ixOrd a .== ixOrd b) 1 0)
      diag1 = forIx @i (\_ -> 1)
   in forwardDOFTab eyeL diag1 f x

-- | Cached single-pass DOF result for one output leaf of 'forwardLaplacianTabF'
-- so @dofNode@ is evaluated once per leaf instead of three times.
data DOFLeafRes (r :: IxKind) a z where
  DOFLeafTabDiff ::
    (IxSet j) =>
    !(Tab j (Expr a)) ->
    !(Tab (IxProd r j) (Expr a)) ->
    !(Tab j (Expr a)) ->
    DOFLeafRes r a (Tab j (Expr a))
  DOFLeafTabConst ::
    (IxSet j, TensorScalar b, Floating b, Show b) =>
    !(Tab j (Expr b)) ->
    DOFLeafRes r a (Tab j (Expr b))
  DOFLeafExprDiff ::
    !(Expr a) ->
    !(Tab (IxProd r IxUnit) (Expr a)) ->
    !(Expr a) ->
    DOFLeafRes r a (Expr a)
  DOFLeafExprConst ::
    (TensorScalar b, Floating b, Show b) =>
    !(Expr b) ->
    DOFLeafRes r a (Expr b)

-- | Single-pass Forward Laplacian for structured HKD multi-output functions
-- @f :: t ADVal -> u ADVal@, returning @(f(x), Jacobian :: u (JacRow t), Laplacian :: u ADVal)@.
forwardLaplacianTabF ::
  forall t u a.
  (FTraversable t, FTraversable u, TensorScalar a, Floating a, Ord a, Show a) =>
  (t ADVal -> u ADVal) ->
  t ADVal ->
  (u ADVal, u (JacRow t), u ADVal)
forwardLaplacianTabF f x =
  let used = adCollectInputNames x
      (symX, namedX) = adMkSymbolic "__ad_doff" used x
      replMap = Map.fromList namedX
      inNms = map fst namedX
      ySym = f symX
      matching =
        [ (nm, box)
          | (nm, box@(SomeRawNodeAny _ (_ :: RawNode sh b))) <- namedX,
            Just Refl <- [eqT @a @b]
        ]
   in case buildCoprodPlan (map snd matching) of
        Nothing ->
          let yClosed = f x
              zeroRow :: ADVal z -> JacRow t z
              zeroRow (ADTab (_ :: Tab j (Expr b))) =
                JacRowTab (evalState (ftraverse zeroBlock x) ())
              zeroRow (ADExpr _) = JacRowExpr (adZeroLike x)
              zeroBlock :: forall j b z. (IxSet j, TensorScalar b, Floating b, Show b) => ADVal z -> State () (JacBlock j b z)
              zeroBlock (ADTab (_ :: Tab i (Expr s))) = pure (JacBlockTab (forIx @(IxProd j i) (const 0)))
              zeroBlock (ADExpr (_ :: Expr s)) = pure (JacBlockExpr (forIx @j (const 0)))
           in (yClosed, evalState (ftraverse (pure . zeroRow) yClosed) (), adZeroLike yClosed)
        Just (CoprodPlan (_ :: SIx r) injs) ->
          let diag1 = forIx @r (const (1 :: Expr a))
              seedPairs =
                [ ( nm,
                    let lTab =
                          forIx @(IxProd r sh) $ \(IxPair rIx kIx) ->
                            select (ixOrd rIx .== ixOrd (inj kIx)) (1 :: Expr a) 0
                     in DOFInputSeed sh (buildNode (materialize lTab)) (zeroRawNode sh)
                  )
                  | ((nm, _), LeafInj (sh :: SIx sh) inj) <- zip matching injs
                ]
              seedMap = Map.fromList seedPairs
              injMap = Map.fromList (zip (map fst matching) injs)
              -- Single-pass DOF evaluation per output leaf (avoids calling dofNode 3x per leaf!)
              dofResults = evalState (ftraverse (evalLeafDOF replMap seedMap diag1) ySym) ()
              pU = ffmap dofLeafP dofResults
              jU = ffmap (dofLeafJ inNms injMap) dofResults
              sU = ffmap dofLeafS dofResults
           in (pU, jU, sU)
  where
    evalLeafDOF ::
      forall r z.
      (IxSet r) =>
      Map.Map Text.Text SomeRawNodeAny ->
      Map.Map Text.Text (DOFInputSeed r a) ->
      Tab r (Expr a) ->
      ADVal z ->
      State () (DOFLeafRes r a z)
    evalLeafDOF replMap seedMap diag1 (ADTab (yTab :: Tab j (Expr b))) =
      case eqT @a @b of
        Just Refl ->
          let DOFTripleNode p0 g0 s0 = dofNode diag1 seedMap (buildNode (materialize yTab))
           in pure
                ( DOFLeafTabDiff
                    (rawNodeToTab (substInputNodeHetero replMap p0))
                    (rawNodeToTab (substInputNodeHetero replMap g0))
                    (rawNodeToTab (substInputNodeHetero replMap s0))
                )
        Nothing ->
          pure (DOFLeafTabConst (rawNodeToTab (substInputNodeHetero replMap (buildNode (materialize yTab)))))
    evalLeafDOF replMap seedMap diag1 (ADExpr (yExpr :: Expr b)) =
      case eqT @a @b of
        Just Refl ->
          let DOFTripleNode p0 g0 s0 = dofNode diag1 seedMap (buildNode (materialize (forIx @IxUnit (const yExpr))))
           in pure
                ( DOFLeafExprDiff
                    (rawNodeToTab (substInputNodeHetero replMap p0) ! IxUnit)
                    (rawNodeToTab (substInputNodeHetero replMap g0))
                    (rawNodeToTab (substInputNodeHetero replMap s0) ! IxUnit)
                )
        Nothing ->
          pure (DOFLeafExprConst (rawNodeToTab (substInputNodeHetero replMap (buildNode (materialize (forIx @IxUnit (const yExpr))))) ! IxUnit))

    dofLeafP :: forall r z. DOFLeafRes r a z -> ADVal z
    dofLeafP (DOFLeafTabDiff p _ _) = ADTab p
    dofLeafP (DOFLeafTabConst p) = ADTab p
    dofLeafP (DOFLeafExprDiff p _ _) = ADExpr p
    dofLeafP (DOFLeafExprConst p) = ADExpr p

    dofLeafS :: forall r z. DOFLeafRes r a z -> ADVal z
    dofLeafS (DOFLeafTabDiff _ _ s) = ADTab s
    dofLeafS (DOFLeafTabConst (_ :: Tab j (Expr b))) = ADTab (rawNodeToTab (zeroRawNode (six @j)))
    dofLeafS (DOFLeafExprDiff _ _ s) = ADExpr s
    dofLeafS (DOFLeafExprConst _) = ADExpr 0

    dofLeafJ ::
      forall r z.
      (IxSet r) =>
      [Text.Text] ->
      Map.Map Text.Text (LeafInj r) ->
      DOFLeafRes r a z ->
      JacRow t z
    dofLeafJ inNms injMap (DOFLeafTabDiff (_ :: Tab j (Expr a)) gTab _) =
      let mkBlk :: ADVal w -> State [Text.Text] (JacBlock j a w)
          mkBlk leaf = do
            nms <- get
            let (nm, rest) = case nms of (h : tl) -> (h, tl); [] -> error "forwardLaplacianTabF: name underflow"
            put rest
            case leaf of
              ADTab (_ :: Tab i (Expr s)) ->
                case Map.lookup nm injMap of
                  Just (LeafInj sh' inj)
                    | Just Refl <- eqSIx (six @i) sh' ->
                        pure (JacBlockTab (forIx @(IxProd j i) (\(IxPair jIx iIx) -> gTab ! IxPair (inj iIx) jIx)))
                  _ -> pure (JacBlockTab (forIx @(IxProd j i) (const 0)))
              ADExpr (_ :: Expr s) ->
                case Map.lookup nm injMap of
                  Just (LeafInj sh' inj)
                    | Just Refl <- eqSIx SIxUnit sh' ->
                        pure (JacBlockExpr (forIx @j (\jIx -> gTab ! IxPair (inj IxUnit) jIx)))
                  _ -> pure (JacBlockExpr (forIx @j (const 0)))
       in JacRowTab (evalState (ftraverse mkBlk x) inNms)
    dofLeafJ _ _ (DOFLeafTabConst (_ :: Tab j (Expr b))) =
      let mkZ :: ADVal w -> State () (JacBlock j b w)
          mkZ (ADTab (_ :: Tab i (Expr s))) = pure (JacBlockTab (forIx @(IxProd j i) (const 0)))
          mkZ (ADExpr (_ :: Expr s)) = pure (JacBlockExpr (forIx @j (const 0)))
       in JacRowTab (evalState (ftraverse mkZ x) ())
    dofLeafJ inNms injMap (DOFLeafExprDiff (_ :: Expr a) gTab _) =
      let mkElem :: ADVal w -> State [Text.Text] (ADVal w)
          mkElem leaf = do
            nms <- get
            let (nm, rest) = case nms of (h : tl) -> (h, tl); [] -> error "forwardLaplacianTabF: name underflow"
            put rest
            case leaf of
              ADTab (_ :: Tab i (Expr s)) ->
                case (eqT @a @s, Map.lookup nm injMap) of
                  (Just Refl, Just (LeafInj sh' inj))
                    | Just Refl <- eqSIx (six @i) sh' ->
                        pure (ADTab (forIx @i (\iIx -> gTab ! IxPair (inj iIx) IxUnit)))
                  _ -> pure (ADTab (rawNodeToTab (zeroRawNode (six @i))))
              ADExpr (_ :: Expr s) ->
                case (eqT @a @s, Map.lookup nm injMap) of
                  (Just Refl, Just (LeafInj sh' inj))
                    | Just Refl <- eqSIx SIxUnit sh' ->
                        pure (ADExpr (gTab ! IxPair (inj IxUnit) IxUnit))
                  _ -> pure (ADExpr 0)
       in JacRowExpr (evalState (ftraverse mkElem x) inNms)
    dofLeafJ _ _ (DOFLeafExprConst _) = JacRowExpr (adZeroLike x)

-- | Single-pass general second-order differential operator (DOF, arXiv:2402.09730)
-- computing @L[f](x) = sum_{a,b} (L^T D L)_{ab} d^2 f / (dx_a dx_b)@ given the
-- factorization @(L :: Tab ('IxProd r i) (Expr a), D :: Tab r (Expr a))@.
-- Returns @(f(x), L * grad f(x), L[f](x))@.
forwardDOF ::
  forall r i a.
  (IxSet r, IxSet i, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab (IxProd r i) (Expr a) ->
  Tab r (Expr a) ->
  (Tab i (Expr a) -> Expr a) ->
  Tab i (Expr a) ->
  (Expr a, Tab r (Expr a), Expr a)
forwardDOF lMat diagD f x =
  let (vTab, gTab, sTab) = forwardDOFTab lMat diagD (\t -> forIx @IxUnit (\_ -> f t)) x
   in (vTab ! IxUnit, forIx @r (\k -> gTab ! IxPair k IxUnit), sTab ! IxUnit)

-- | Build a 'DOFInputSeed' map from a structured @t (DOFGrad r)@ direction
-- factorization and ordered symbolic input names.
buildDOFSeedsF ::
  forall r t a.
  (IxSet r, FTraversable t, TensorScalar a) =>
  [Text.Text] ->
  t (DOFGrad r) ->
  ([Text.Text], Map.Map Text.Text (DOFInputSeed r a))
buildDOFSeedsF inNms lMats =
  let (_, (_, usedL, seedMap)) = runState (ftraverse addSeed lMats) (inNms, [], Map.empty)
   in (usedL, seedMap)
  where
    addSeed :: DOFGrad r z -> State ([Text.Text], [Text.Text], Map.Map Text.Text (DOFInputSeed r a)) (DOFGrad r z)
    addSeed leaf = do
      (nms, usedAcc, m) <- get
      let (nm, rest) = case nms of (h : tl) -> (h, tl); [] -> error "forwardDOFF: L matrix structure mismatch"
      case leaf of
        DOFGradTab (lTab :: Tab (IxProd r i) (Expr s)) -> do
          let lNode = buildNode (materialize lTab)
              uNames = collectInputNamesNode lNode
              m' = case eqT @s @a of
                Just Refl -> Map.insert nm (DOFInputSeed (six @i) lNode (zeroRawNode (six @i))) m
                Nothing -> m
          put (rest, uNames <> usedAcc, m')
          pure leaf
        DOFGradExpr (lTab :: Tab r (Expr s)) -> do
          let lProd = forIx @(IxProd r IxUnit) (\(IxPair rIx _) -> lTab ! rIx)
              lNode = buildNode (materialize lProd)
              uNames = collectInputNamesNode lNode
              m' = case eqT @s @a of
                Just Refl -> Map.insert nm (DOFInputSeed SIxUnit lNode (zeroRawNode SIxUnit)) m
                Nothing -> m
          put (rest, uNames <> usedAcc, m')
          pure leaf

-- | Single-pass general second-order differential operator (DOF) over an
-- 'FTraversable' HKD input record @t ADVal@ with per-field directional factors
-- @t (DOFGrad r)@.
forwardDOFF ::
  forall r t a.
  (IxSet r, FTraversable t, TensorScalar a, Floating a, Ord a, Show a) =>
  t (DOFGrad r) ->
  Tab r (Expr a) ->
  (t ADVal -> Expr a) ->
  t ADVal ->
  (Expr a, Tab r (Expr a), Expr a)
forwardDOFF lMats diagD f x =
  let lNames =
        let (_, lUsed, _) = snd (runState (ftraverse collectL lMats) ([], [], Map.empty))
         in lUsed
      used = adCollectInputNames x <> lNames
      (symX, namedX) = adMkSymbolic "__ad_doff" used x
      inNms = map fst namedX
      replMap = Map.fromList namedX
      (_, seedMap) = buildDOFSeedsF @r @t @a inNms lMats
      rawOut = buildNode (materialize (forIx @IxUnit (\_ -> f symX)))
      DOFTripleNode p0 g0 s0 = dofNode diagD seedMap rawOut
      pTab = rawNodeToTab (substInputNodeHetero replMap p0)
      gTab = rawNodeToTab (substInputNodeHetero replMap g0)
      sTab = rawNodeToTab (substInputNodeHetero replMap s0)
   in (pTab ! IxUnit, forIx @r (\k -> gTab ! IxPair k IxUnit), sTab ! IxUnit)
  where
    collectL :: DOFGrad r z -> State ([Text.Text], [Text.Text], Map.Map Text.Text (DOFInputSeed r a)) (DOFGrad r z)
    collectL leaf = do
      (a0, uAcc, m) <- get
      let ns = case leaf of
            DOFGradTab t -> collectInputNamesNode (buildNode (materialize t))
            DOFGradExpr t -> collectInputNamesNode (buildNode (materialize t))
      put (a0, ns <> uAcc, m)
      pure leaf

-- | General tensor-valued DOF returning @(f(x), L * J_f^T(x) :: r x j, L[f](x) :: j)@.
forwardDOFTab ::
  forall r i j a.
  (IxSet r, IxSet i, IxSet j, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab (IxProd r i) (Expr a) ->
  Tab r (Expr a) ->
  (Tab i (Expr a) -> Tab j (Expr a)) ->
  Tab i (Expr a) ->
  (Tab j (Expr a), Tab (IxProd r j) (Expr a), Tab j (Expr a))
forwardDOFTab lMat diagD f x =
  let xNode = buildNode (materialize x)
      lNode = buildNode (materialize lMat)
      used = collectInputNamesNode xNode <> collectInputNamesNode lNode
      nm = freshADInputName "__ad_dof" used
      rawOut = buildNode (materialize (f (inputTab @i @a nm)))
      seed = DOFInputSeed (six @i) lNode (zeroRawNode (six @i))
      DOFTripleNode p0 g0 s0 = dofNode diagD (Map.singleton nm seed) rawOut
      repl = Map.singleton nm (RawNodeDyn (six @i) xNode)
   in ( rawNodeToTab (substInputNode repl p0),
        rawNodeToTab (substInputNode repl g0),
        rawNodeToTab (substInputNode repl s0)
      )

-- | Multi-output structured HKD general second-order differential operator
-- returning @(f(x), L * J_f^T(x) :: u (DOFGrad r), L[f](x) :: u ADVal)@.
forwardDOFTabF ::
  forall r t u a.
  (IxSet r, FTraversable t, FTraversable u, TensorScalar a, Floating a, Ord a, Show a) =>
  t (DOFGrad r) ->
  Tab r (Expr a) ->
  (t ADVal -> u ADVal) ->
  t ADVal ->
  (u ADVal, u (DOFGrad r), u ADVal)
forwardDOFTabF lMats diagD f x =
  let used = adCollectInputNames x <> collectAllL lMats
      (symX, namedX) = adMkSymbolic "__ad_doftf" used x
      inNms = map fst namedX
      replMap = Map.fromList namedX
      (_, seedMap) = buildDOFSeedsF @r @t @a inNms lMats
      ySym = f symX
      pU = evalState (ftraverse (runP replMap seedMap) ySym) ()
      gU = evalState (ftraverse (runG replMap seedMap) ySym) ()
      sU = evalState (ftraverse (runS replMap seedMap) ySym) ()
   in (pU, gU, sU)
  where
    collectAllL :: t (DOFGrad r) -> [Text.Text]
    collectAllL lm =
      snd (runState (ftraverse goL lm) [])
      where
        goL :: forall z. DOFGrad r z -> State [Text.Text] (DOFGrad r z)
        goL leaf = do
          acc <- get
          let ns = case leaf of
                DOFGradTab t -> collectInputNamesNode (buildNode (materialize t))
                DOFGradExpr t -> collectInputNamesNode (buildNode (materialize t))
          put (ns <> acc)
          pure leaf

    runP ::
      forall z.
      Map.Map Text.Text SomeRawNodeAny ->
      Map.Map Text.Text (DOFInputSeed r a) ->
      ADVal z ->
      State () (ADVal z)
    runP replMap seedMap (ADTab (yTab :: Tab j (Expr b))) =
      case eqT @a @b of
        Just Refl ->
          let DOFTripleNode p0 _ _ = dofNode diagD seedMap (buildNode (materialize yTab))
           in pure (ADTab (rawNodeToTab (substInputNodeHetero replMap p0)))
        Nothing -> pure (ADTab (rawNodeToTab (substInputNodeHetero replMap (buildNode (materialize yTab)))))
    runP replMap seedMap (ADExpr (yExpr :: Expr b)) =
      case eqT @a @b of
        Just Refl ->
          let DOFTripleNode p0 _ _ = dofNode diagD seedMap (buildNode (materialize (forIx @IxUnit (const yExpr))))
           in pure (ADExpr (rawNodeToTab (substInputNodeHetero replMap p0) ! IxUnit))
        Nothing -> pure (ADExpr (rawNodeToTab (substInputNodeHetero replMap (buildNode (materialize (forIx @IxUnit (const yExpr))))) ! IxUnit))

    runG ::
      forall z.
      Map.Map Text.Text SomeRawNodeAny ->
      Map.Map Text.Text (DOFInputSeed r a) ->
      ADVal z ->
      State () (DOFGrad r z)
    runG replMap seedMap (ADTab (yTab :: Tab j (Expr b))) =
      case eqT @a @b of
        Just Refl ->
          let DOFTripleNode _ g0 _ = dofNode diagD seedMap (buildNode (materialize yTab))
           in pure (DOFGradTab (rawNodeToTab (substInputNodeHetero replMap g0)))
        Nothing -> pure (DOFGradTab (rawNodeToTab (zeroRawNode (SIxProd (six @r) (six @j)))))
    runG replMap seedMap (ADExpr (yExpr :: Expr b)) =
      case eqT @a @b of
        Just Refl ->
          let DOFTripleNode _ g0 _ = dofNode diagD seedMap (buildNode (materialize (forIx @IxUnit (const yExpr))))
              gTab = rawNodeToTab (substInputNodeHetero replMap g0)
           in pure (DOFGradExpr (forIx @r (\k -> gTab ! IxPair k IxUnit)))
        Nothing -> pure (DOFGradExpr (rawNodeToTab (zeroRawNode (six @r))))

    runS ::
      forall z.
      Map.Map Text.Text SomeRawNodeAny ->
      Map.Map Text.Text (DOFInputSeed r a) ->
      ADVal z ->
      State () (ADVal z)
    runS replMap seedMap (ADTab (yTab :: Tab j (Expr b))) =
      case eqT @a @b of
        Just Refl ->
          let DOFTripleNode _ _ s0 = dofNode diagD seedMap (buildNode (materialize yTab))
           in pure (ADTab (rawNodeToTab (substInputNodeHetero replMap s0)))
        Nothing -> pure (ADTab (rawNodeToTab (zeroRawNode (six @j))))
    runS replMap seedMap (ADExpr (yExpr :: Expr b)) =
      case eqT @a @b of
        Just Refl ->
          let DOFTripleNode _ _ s0 = dofNode diagD seedMap (buildNode (materialize (forIx @IxUnit (const yExpr))))
           in pure (ADExpr (rawNodeToTab (substInputNodeHetero replMap s0) ! IxUnit))
        Nothing -> pure (ADExpr 0)

--------------------------------------------------------------------------------
-- 4. Symmetric Matrix Decomposition `A = L^T D L` (Section 2.2 of arXiv:2402.09730)
--------------------------------------------------------------------------------

-- | Factor an @n x n@ symmetric coefficient matrix @A@ (row-major flat list of
-- length @n * n@) via cyclic Jacobi eigendecomposition @A = S^T Sigma S@ into
-- minimal-rank @(r, L, D)@ with @A = L^T D L@, pruning eigenvalues with
-- @|lambda_k| <= tol@, where @L@ is @r x n@ (row-major) and @D@ has length @r@
-- with entries in @{-1, +1}@.
decomposeSymOperator :: Int -> Double -> [Double] -> (Int, [Double], [Double])
decomposeSymOperator n tol mat0
  | n <= 0 = (0, [], [])
  | length mat0 /= n * n = error "decomposeSymOperator: expected n*n elements"
  | otherwise =
      let -- Symmetrize input matrix
          aInit =
            Map.fromList
              [ ((i, j), 0.5 * (mat0 !! (i * n + j) + mat0 !! (j * n + i)))
                | i <- [0 .. n - 1],
                  j <- [0 .. n - 1]
              ]
          vInit =
            Map.fromList
              [ ((i, j), if i == j then 1.0 else 0.0)
                | i <- [0 .. n - 1],
                  j <- [0 .. n - 1]
              ]
          (aFin, vFin) = jacobiSweeps (60 :: Int) aInit vInit
          eigs = [(aFin Map.! (k, k), [vFin Map.! (j, k) | j <- [0 .. n - 1]]) | k <- [0 .. n - 1]]
          kept = [(lam, vec) | (lam, vec) <- eigs, abs lam > tol]
          r = length kept
          lRows = concatMap (\(lam, vec) -> map (* sqrt (abs lam)) vec) kept
          dVals = [if lam >= 0 then 1.0 else (-1.0) | (lam, _) <- kept]
       in (r, lRows, dVals)
  where
    jacobiSweeps 0 a v = (a, v)
    jacobiSweeps iter a v =
      let offMax =
            maximum
              ( 0.0
                  : [ abs (a Map.! (p, q))
                      | p <- [0 .. n - 1],
                        q <- [p + 1 .. n - 1]
                    ]
              )
       in if offMax <= 1.0e-14
            then (a, v)
            else
              let (a', v') =
                    foldl'
                      (\(am, vm) (p, q) -> jacobiRotate p q am vm)
                      (a, v)
                      [(p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1]]
               in jacobiSweeps (iter - 1) a' v'

    jacobiRotate p q a v =
      let apq = a Map.! (p, q)
       in if abs apq <= 1.0e-15
            then (a, v)
            else
              let app = a Map.! (p, p)
                  aqq = a Map.! (q, q)
                  tau = (aqq - app) / (2.0 * apq)
                  t =
                    if tau >= 0
                      then 1.0 / (tau + sqrt (1.0 + tau * tau))
                      else (-1.0) / (negate tau + sqrt (1.0 + tau * tau))
                  c = 1.0 / sqrt (1.0 + t * t)
                  s = t * c
                  a1 =
                    foldl'
                      ( \m r ->
                          if r == p || r == q
                            then m
                            else
                              let arp = m Map.! (r, p)
                                  arq = m Map.! (r, q)
                                  nrp = c * arp - s * arq
                                  nrq = s * arp + c * arq
                               in Map.insert (r, p) nrp
                                    . Map.insert (p, r) nrp
                                    . Map.insert (r, q) nrq
                                    . Map.insert (q, r) nrq
                                    $ m
                      )
                      a
                      [0 .. n - 1]
                  a2 =
                    Map.insert (p, p) (app - t * apq)
                      . Map.insert (q, q) (aqq + t * apq)
                      . Map.insert (p, q) 0.0
                      . Map.insert (q, p) 0.0
                      $ a1
                  v1 =
                    foldl'
                      ( \m r ->
                          let vrp = m Map.! (r, p)
                              vrq = m Map.! (r, q)
                           in Map.insert (r, p) (c * vrp - s * vrq)
                                . Map.insert (r, q) (s * vrp + c * vrq)
                                $ m
                      )
                      v
                      [0 .. n - 1]
               in (a2, v1)
