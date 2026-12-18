{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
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
    bindIx2ExprInScope,
    bindIxExprInScope,
    collectLocalSTNames,
    customNodeADKey,
    enterSTScope,
    isZeroRawExpr,
    kernelDOFRuleKey,
    mulRawExpr,
    normalizeCustomADNodeWith,
    rawExprInScope,
    rawIxInScope,
    rawNodeInScope,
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
import Janus.Tensor.Compile.CSE (cseRawNodeStopAt)
import Janus.Tensor.Compile.DagWalk (maxBinderIdNode)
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
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder (..),
    NameMap,
    S (..),
    Scope,
    VarRole (..),
    binderExt,
    binderId,
    dExtRefl,
    dExtTrans,
    emptyScope,
    extendScope,
    nameId,
    nameOf,
    nmEmpty,
    nmInsert,
    nmLookup,
    nmMap,
    nmSink,
    scopeNext,
    sinkName,
    unsafeAdvanceScope,
    unsafeBinderAtId,
    unsafeCoerceBinderScope,
    unsafeFreshBinderIn,
    withDistinctExt,
    withFresh,
    withFresh2,
    withOpenedScope,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    AffineScanAttr (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest,
    Expr (..),
    HExprArgs (..),
    HNodeArgs (..),
    IxExpr (IxExprConst, IxExprInL, IxExprInR),
    KernelCall (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMultiCall (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    Tab (..),
    affineScanAttrKey,
    buildNode,
    ixExprFromVar,
    leviCivitaDimAttrKey,
    materialize,
    mkAnnotateNode,
    mkFor,
    mkGuardedAffine,
    mkIf,
    mkIndex,
    mkLet,
    mkLit,
    mkReadMTab,
    mkReadSTRef,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTScalar,
    mkScalarVar,
    mkSelect,
    rawNodeDigest,
    rawNodeShape,
    sinkAccumStmt,
    sinkClosedExpr,
    sinkClosedNode,
    sinkExpr,
    sinkIx,
    sinkNode,
    sinkSTStmt,
    stOutSpecsNames,
    tryCloseNode,
    unExpr,
  )
import Janus.Tensor.Index (IxIso (..), IxKind (..), IxMorph (..), IxPrism (..), IxSet (..), SIx (..), eqSIx, sixStaticSize)
import Janus.Tensor.Subst
  ( Sub,
    emptyVoidSub,
    extendSubBinderIx,
    extendSubBinderSc,
    extendSubSubstIx,
    extendSubSubstSc,
    idSub,
    sinkSub,
    substDualSc,
    substExpr,
    substSTProgramExpr,
    substSingleIx,
  )
import Janus.Tensor.Types (lookupPrimAttr)
import Unsafe.Coerce (unsafeCoerce)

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
        Just n -> sum [let ix = IxExprConst (RIxConst k sh) in tabIndex d ix * tabIndex u ix * tabIndex v ix | k <- [0 .. n - 1]]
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
                    (IxExprConst (RIxConst a _), IxExprConst (RIxConst b _)) -> if a == b then 1 else 0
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
  { dtPrimal :: !(RawNode VoidS i a),
    dtGrad :: !(RawNode VoidS (IxProd r i) a),
    dtLap :: !(RawNode VoidS i a)
  }

data DOFTripleScoped (n :: S) (r :: IxKind) (i :: IxKind) a
  = DOFTripleScoped !(RawNode n i a) !(RawNode n (IxProd r i) a) !(RawNode n i a)

data SomeDOFTriple (r :: IxKind) a where
  SomeDOFTriple :: !(SIx i) -> !(DOFTripleNode r i a) -> SomeDOFTriple r a

data DOFInputSeed (r :: IxKind) a where
  DOFInputSeed :: !(SIx i) -> !(RawNode VoidS (IxProd r i) a) -> !(RawNode VoidS i a) -> DOFInputSeed r a

newtype DOFGradFn (n :: S) (r :: IxKind) a = DOFGradFn
  { runDOFGradFn :: forall m. (Distinct m, DExt n m) => Scope m -> RawIx m r -> RawExpr m a
  }

sinkDOFGradFn :: forall n l r a. (DExt n l) => DOFGradFn n r a -> DOFGradFn l r a
sinkDOFGradFn (DOFGradFn f) = DOFGradFn $ \(scM :: Scope m) rIx ->
  case dExtTrans (Ext :: ExtEvidence n l) (Ext :: ExtEvidence l m) of
    Ext -> f scM rIx

data DOFEnv (n :: S) (r :: IxKind) a = DOFEnv
  { deDiagD :: !(Tab r (Expr a)),
    deInputSeeds :: !(Map.Map Text.Text (DOFInputSeed r a)),
    -- | Scalar variable DOF bindings: vid -> (gradFn, lapExpr)
    deScalarSeeds :: !(NameMap ScR n (DOFGradFn n r a, RawExpr n a)),
    -- | Enclosing ELet gradient bindings (innermost-first) so `dofDotRaw` and
    -- nested reductions bind each let-gradient once in linear time.
    deLetGrads :: ![(Name ScR n, DOFGradFn n r a)],
    -- | Companion MTab/TRef names for lockstep 3-channel TensorST DOF propagation
    deRefGMTab :: !(NameMap RefR n (Name MTabR n)),
    deRefSRef :: !(NameMap RefR n (Name RefR n)),
    deMTabGMTab :: !(NameMap MTabR n (Name MTabR n)),
    deMTabSMTab :: !(NameMap MTabR n (Name MTabR n))
  }

sinkDOFEnv :: (DExt n l) => DOFEnv n r a -> DOFEnv l r a
sinkDOFEnv env =
  DOFEnv
    { deDiagD = deDiagD env,
      deInputSeeds = deInputSeeds env,
      deScalarSeeds = nmMap (\(g, s) -> (sinkDOFGradFn g, sinkExpr s)) (nmSink (deScalarSeeds env)),
      deLetGrads = map (\(v, g) -> (sinkName v, sinkDOFGradFn g)) (deLetGrads env),
      deRefGMTab = nmMap sinkName (nmSink (deRefGMTab env)),
      deRefSRef = nmMap sinkName (nmSink (deRefSRef env)),
      deMTabGMTab = nmMap sinkName (nmSink (deMTabGMTab env)),
      deMTabSMTab = nmMap sinkName (nmSink (deMTabSMTab env))
    }

data DOFState r a = DOFState
  { dsNodeCache :: !(Map.Map Digest (SomeDOFTriple r a)),
    dsMultiCache :: !(Map.Map Digest ([SomeRawNodeAny], [SomeRawNodeAny]))
  }

type DOFM r a = State (DOFState r a)

allocFreshList :: forall rSrc rDst n s. [Name rSrc n] -> Scope s -> ([(Name rSrc n, Name rDst s)], Scope s)
allocFreshList [] sc = ([], sc)
allocFreshList (x : xs) sc =
  let (y, sc1) = unsafeFreshBinderIn sc
      (ys, sc2) = allocFreshList @rSrc @rDst xs sc1
   in ((x, y) : ys, sc2)

wrapLetGrads ::
  forall m r a.
  (Distinct m, TensorScalar a) =>
  Scope m ->
  [(Name ScR m, DOFGradFn m r a)] ->
  RawIx m r ->
  RawExpr m a ->
  RawExpr m a
wrapLetGrads sc0 revLets rIx0 body0 =
  case dExtRefl @m of
    Ext ->
      foldr
        ( \(gv, gRhs) acc ->
            unsafeBinderAtId @ScR @m (nameId gv) $ \bG ->
              mkLet bG (runDOFGradFn gRhs sc0 rIx0) (unsafeCoerce acc)
        )
        body0
        (reverse revLets)

-- | Propagate DOF triples @(v, g :: r x sh, s :: sh)@ across a closed
-- 'RawNode VoidS' DAG, memoizing by Merkle 'Digest'.
dofNode ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab r (Expr a) ->
  Map.Map Text.Text (DOFInputSeed r a) ->
  RawNode VoidS i a ->
  DOFTripleNode r i a
dofNode diagD seeds root =
  let isAtomicDOF call = case cnacDOF call of Just _ -> True; Nothing -> False
      stopAtDOF attrs = case lookupPrimAttr customNodeADKey attrs of
        Just (CustomNodeADAttr call _) -> isAtomicDOF call
        Nothing -> False
      stopAtAnyCustom attrs = case lookupPrimAttr customNodeADKey attrs of
        Just _ -> True
        Nothing -> False
      cseForDOF :: (TensorScalar b) => RawNode VoidS k b -> RawNode VoidS k b
      cseForDOF = cseRawNodeStopAt stopAtDOF
      rootCSE = normalizeCustomADNodeWith isAtomicDOF cseForDOF (cseForDOF root)
      initSt =
        DOFState
          { dsNodeCache = Map.empty,
            dsMultiCache = Map.empty
          }
      DOFTripleNode pOut gOut sOut = evalState (dofClosedNodeM diagD seeds rootCSE) initSt
   in DOFTripleNode pOut (cseRawNodeStopAt stopAtAnyCustom gOut) (cseRawNodeStopAt stopAtAnyCustom sOut)

dofClosedNodeM ::
  forall r i a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab r (Expr a) ->
  Map.Map Text.Text (DOFInputSeed r a) ->
  RawNode VoidS i a ->
  DOFM r a (DOFTripleNode r i a)
dofClosedNodeM diagD seeds node = do
  let dig = rawNodeDigest node
      sh = rawNodeShape node
  mCached <- gets (Map.lookup dig . dsNodeCache)
  case mCached of
    Just (SomeDOFTriple sh' tr)
      | Just Refl <- eqSIx sh sh' -> pure tr
    _ -> do
      let closedEnv =
            DOFEnv
              { deDiagD = diagD,
                deInputSeeds = seeds,
                deScalarSeeds = nmEmpty,
                deLetGrads = [],
                deRefGMTab = nmEmpty,
                deRefSRef = nmEmpty,
                deMTabGMTab = nmEmpty,
                deMTabSMTab = nmEmpty
              }
      let scInit = unsafeAdvanceScope emptyScope (1 + maxBinderIdNode node)
      DOFTripleScoped pN gN sN <- computeDOFNode scInit closedEnv node
      let tr = DOFTripleNode pN gN sN
      modify' (\st -> st {dsNodeCache = Map.insert dig (SomeDOFTriple sh tr) (dsNodeCache st)})
      pure tr

dofNodeM ::
  forall n r i a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  DOFEnv n r a ->
  RawNode n i a ->
  DOFM r a (DOFTripleScoped n r i a)
dofNodeM sc env node =
  case tryCloseNode node of
    Just closed -> do
      DOFTripleNode pC gC sC <- dofClosedNodeM (deDiagD env) (deInputSeeds env) closed
      pure (DOFTripleScoped (sinkClosedNode pC) (sinkClosedNode gC) (sinkClosedNode sC))
    Nothing ->
      computeDOFNode sc env node

computeDOFNode ::
  forall n r i a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  DOFEnv n r a ->
  RawNode n i a ->
  DOFM r a (DOFTripleScoped n r i a)
computeDOFNode sc env = \case
  n@(NInput _ nm sh) ->
    case Map.lookup nm (deInputSeeds env) of
      Just (DOFInputSeed sh' gIn sIn)
        | Just Refl <- eqSIx sh sh' -> pure (DOFTripleScoped n (sinkClosedNode gIn) (sinkClosedNode sIn))
      _ -> pure (DOFTripleScoped n (zeroRawNode (SIxProd srSh sh)) (zeroRawNode sh))
  n@(NFor _ sh b@(Binder _) body) ->
    withDistinctExt (binderExt b) $ do
      let sc1 = extendScope sc b
      (_, gBodyFn, sBody) <- dofExprM sc1 (sinkDOFEnv env) body
      let pSh = SIxProd srSh sh
          gNode =
            withFresh sc1 $ \bR sc1R ->
              let gBodyAtR = runDOFGradFn gBodyFn sc1R (RIxVar (nameOf bR) srSh)
               in withFresh sc $ \bP scP ->
                    let pIx = RIxVar (nameOf bP) pSh
                        s0 = sinkSub (idSub :: Sub n n)
                        s1 = extendSubSubstIx b (RIxSnd pIx) s0
                        s2 = extendSubSubstIx bR (RIxFst pIx) s1
                     in mkFor pSh bP (substExpr scP s2 gBodyAtR)
      pure (DOFTripleScoped n gNode (mkFor sh b sBody))
  n@(NReindex _ morph inner) -> do
    DOFTripleScoped _ gIn sIn <- dofNodeM sc env inner
    let gOut = case morph of
          MorphIso iso -> mkReindex (MorphIso (IsoProd (IsoRefl srSh) iso)) gIn
          MorphPrism pr -> mkReindex (MorphPrism (PrismProd (PrismIso (IsoRefl srSh)) pr)) gIn
          MorphAffine aff ->
            let srcSh = SIxProd srSh (rawNodeShape n)
                dstSh = rawNodeShape inner
             in withFresh sc $ \bP scP ->
                  withFresh scP $ \bDst _ ->
                    case dExtTrans (binderExt bP) (binderExt bDst) of
                      Ext ->
                        let pIx = RIxVar (nameOf bP) srcSh
                         in mkFor
                              srcSh
                              bP
                              (mkGuardedAffine aff (RIxSnd pIx) bDst (mkIndex (sinkNode gIn) (RIxPair (sinkIx (RIxFst pIx)) (RIxVar (nameOf bDst) dstSh))))
    pure (DOFTripleScoped n gOut (mkReindex morph sIn))
  n@(NScatter _ cm si sj b@(Binder _) dstIx valE) ->
    withDistinctExt (binderExt b) $ do
      let sc1 = extendScope sc b
      (_, gValFn, sVal) <- dofExprM sc1 (sinkDOFEnv env) valE
      let (gOut, sOut) = dofScatterIR sc cm si sj diagD b dstIx valE (runDOFGradFn gValFn) sVal n
      pure (DOFTripleScoped n gOut sOut)
  n@(NRunAccum _ cm sh (AccumProgram stms)) -> do
    (gOut, sOut) <- dofRunAccumM sc env cm sh stms n
    pure (DOFTripleScoped n gOut sOut)
  n@(NRunST _ sh (STProgram (stms :: [STStmt l]) resMTab)) ->
    enterSTScope sc (1 + maxSTId stms) $ \(scL :: Scope l) ->
      withOpenedScope scL $ \(sc0 :: Scope s) ->
        case dExtTrans (Ext :: ExtEvidence n l) (Ext :: ExtEvidence l s) of
          Ext -> do
            let (localRefs, localMTabs) = collectLocalSTNames stms
                (refGPairs, sc1) = allocFreshList @RefR @MTabR localRefs sc0
                (refSPairs, sc2) = allocFreshList @RefR @RefR localRefs sc1
                (mtabGPairs, sc3) = allocFreshList @MTabR @MTabR localMTabs sc2
                (mtabSPairs, sc4) = allocFreshList @MTabR @MTabR localMTabs sc3
                baseEnv = sinkDOFEnv env
                mtabGMap = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deMTabGMTab baseEnv) mtabGPairs
                mtabSMap = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deMTabSMTab baseEnv) mtabSPairs
                envST =
                  baseEnv
                    { deRefGMTab = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deRefGMTab baseEnv) refGPairs,
                      deRefSRef = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deRefSRef baseEnv) refSPairs,
                      deMTabGMTab = mtabGMap,
                      deMTabSMTab = mtabSMap
                    }
                stmsS = map sinkSTStmt stms
            stms' <- concat <$> mapM (dofSTStmtM sc4 envST) stmsS
            let resMTabS = sinkName resMTab
                gRes = maybe resMTabS id (nmLookup resMTabS mtabGMap)
                sRes = maybe resMTabS id (nmLookup resMTabS mtabSMap)
                gNode = mkRunST (SIxProd srSh sh) (STProgram stms' gRes)
                sNode = mkRunST sh (STProgram stms' sRes)
            pure (DOFTripleScoped n gNode sNode)
  n@(NRunSTOut _ (STMultiCall _ (stms :: [STStmt l]) outs) idx) ->
    let sh = rawNodeShape n
        resMTab = stOutSpecsNames outs !! outIdxInt idx
     in enterSTScope sc (1 + maxSTId stms) $ \(scL :: Scope l) ->
          withOpenedScope scL $ \(sc0 :: Scope s) ->
            case dExtTrans (Ext :: ExtEvidence n l) (Ext :: ExtEvidence l s) of
              Ext -> do
                let (localRefs, localMTabs) = collectLocalSTNames stms
                    (refGPairs, sc1) = allocFreshList @RefR @MTabR localRefs sc0
                    (refSPairs, sc2) = allocFreshList @RefR @RefR localRefs sc1
                    (mtabGPairs, sc3) = allocFreshList @MTabR @MTabR localMTabs sc2
                    (mtabSPairs, sc4) = allocFreshList @MTabR @MTabR localMTabs sc3
                    baseEnv = sinkDOFEnv env
                    mtabGMap = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deMTabGMTab baseEnv) mtabGPairs
                    mtabSMap = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deMTabSMTab baseEnv) mtabSPairs
                    envST =
                      baseEnv
                        { deRefGMTab = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deRefGMTab baseEnv) refGPairs,
                          deRefSRef = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deRefSRef baseEnv) refSPairs,
                          deMTabGMTab = mtabGMap,
                          deMTabSMTab = mtabSMap
                        }
                    stmsS = map sinkSTStmt stms
                stms' <- concat <$> mapM (dofSTStmtM sc4 envST) stmsS
                let resMTabS = sinkName resMTab
                    gRes = maybe resMTabS id (nmLookup resMTabS mtabGMap)
                    sRes = maybe resMTabS id (nmLookup resMTabS mtabSMap)
                    gNode = mkRunST (SIxProd srSh sh) (STProgram stms' gRes)
                    sNode = mkRunST sh (STProgram stms' sRes)
                pure (DOFTripleScoped n gNode sNode)
  n@(NScan _ sh initE xs bC@(Binder _) bX@(Binder _) stepE) -> do
    (gOut, sOut) <- dofScanRecurrenceM sc env sh initE xs bC bX stepE
    pure (DOFTripleScoped n gOut sOut)
  n@(NAssocScan _ mon sh xs)
    | msFastKind mon == MonoidFastCustom ->
        case mon of
          MonoidSpec {msEmpty = emptyE, msLhsBinder = bL, msRhsBinder = bR, msCombine = combE} ->
            withFresh2 sc $ \bC bX (sc2 :: Scope l2) ->
              let s =
                    extendSubSubstSc bR (mkScalarVar (nameOf bX) "mon_r" :: RawExpr l2 a) $
                      extendSubSubstSc bL (mkScalarVar (sinkName (nameOf bC)) "mon_l" :: RawExpr l2 a) emptyVoidSub
                  stepE = substExpr sc2 s combE
               in do
                    (gOut, sOut) <- dofScanRecurrenceM sc env sh (sinkClosedExpr emptyE) xs bC bX stepE
                    pure (DOFTripleScoped n gOut sOut)
    | otherwise -> do
        DOFTripleScoped pXs gXs sXs <- dofNodeM sc env xs
        let (gOut, sOut) = dofAssocScanIR sc mon sh diagD pXs n gXs sXs
        pure (DOFTripleScoped n gOut sOut)
  n@(NContract _ sr spec) -> do
    opDOFs <-
      mapM
        ( \(ContractOperand opN ls) -> do
            DOFTripleScoped _ gN sN <- dofNodeM sc env opN
            pure (ContractOperand gN ls, ContractOperand sN ls)
        )
        (csOperands spec)
    let (gOut, sOut) = dofContractIR sc sr spec diagD n opDOFs
    pure (DOFTripleScoped n gOut sOut)
  n@(NKernelPrim _ call idx) -> do
    let spec = kcSpec call
        cDig = kcDigest call
        outSh = rawNodeShape n
        k = outIdxInt idx
    case lookupPrimAttr kernelDOFRuleKey (kpAttrs spec) of
      Just dofRule -> do
        (gOuts, sOuts) <- evalMultiDOFCall (deDiagD env) (deInputSeeds env) cDig dofRule (hNodeArgsToAnyDOF (kcArgs call))
        DOFTripleNode _ gN sN <- projectMultiDOF ("KernelPrimSpec " <> Text.unpack (kpName spec)) outSh k gOuts sOuts
        pure (DOFTripleScoped n (sinkClosedNode gN) (sinkClosedNode sN))
      Nothing ->
        error ("dofNode: KernelPrimSpec " <> Text.unpack (kpName spec) <> " has no ad_kernel_dof_rule in PrimAttrMap")
  n@(NIterate {}) ->
    if Set.disjoint (Set.fromList (collectInputNamesNode n)) (Map.keysSet (deInputSeeds env))
      then pure (DOFTripleScoped n (zeroRawNode (SIxProd srSh (rawNodeShape n))) (zeroRawNode (rawNodeShape n)))
      else error "dofNode: direct forward-Laplacian AD through NIterate is not supported; differentiate inside the step function instead"
  n@(NAnnotate _ attrs _)
    | Just (AffineScanAttr shA (asN :: RawNode VoidS iA aA) bsN) <- lookupPrimAttr affineScanAttrKey attrs,
      Just Refl <- eqT @a @aA,
      Just Refl <- eqSIx (rawNodeShape n) shA -> do
        DOFTripleScoped pA gA sA <- dofNodeM sc env (sinkClosedNode asN)
        DOFTripleScoped pB gB sB <- dofNodeM sc env (sinkClosedNode bsN)
        let pY =
              if rawNodeDigest pA == rawNodeDigest asN && rawNodeDigest pB == rawNodeDigest bsN
                then n
                else withIxSet shA $
                  tabToRawNode sc (koggeStoneAffineScan (rawNodeInScope sc pA) (rawNodeInScope sc pB))
            (gY, sY) = dofAffineScanIR sc shA (deDiagD env) pA pY gA sA gB sB
        pure (DOFTripleScoped pY gY sY)
  n@(NAnnotate _ attrs inner) ->
    case lookupPrimAttr customNodeADKey attrs of
      Just (CustomNodeADAttr call outIdx)
        | Just dofRule <- cnacDOF call -> do
            let cDig = cnacId call
                outSh = rawNodeShape n
            (gOuts, sOuts) <- evalMultiDOFCall (deDiagD env) (deInputSeeds env) cDig dofRule (cnacInputs call)
            DOFTripleNode _ gN sN <- projectMultiDOF ("CustomNodeADCall " <> Text.unpack (cnacName call)) outSh outIdx gOuts sOuts
            pure (DOFTripleScoped n (sinkClosedNode gN) (sinkClosedNode sN))
      _ -> do
        DOFTripleScoped pIn gIn sIn <- dofNodeM sc env inner
        pure (DOFTripleScoped (mkAnnotateNode attrs pIn) gIn sIn)
  where
    srSh = six @r
    diagD = deDiagD env

dofScanRecurrenceM ::
  forall n l1 l2 r i a.
  (Distinct n, DExt n l1, DExt l1 l2, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  DOFEnv n r a ->
  SIx i ->
  RawExpr n a ->
  RawNode n i a ->
  NameBinder ScR n l1 ->
  NameBinder ScR l1 l2 ->
  RawExpr l2 a ->
  DOFM r a (RawNode n (IxProd r i) a, RawNode n i a)
dofScanRecurrenceM sc env sh initE xs bC bX stepE = do
  let srSh = six @r
  (_, gInitFn, sInit) <- dofExprM sc env initE
  DOFTripleScoped pXs gXs sXs <- dofNodeM sc env xs
  withOpenedScope sc $ \(sc0 :: Scope s0) ->
    let (cId, sc1) = unsafeFreshBinderIn sc0
        (gCId, sc2) = unsafeFreshBinderIn sc1
        (sCId, sc3) = unsafeFreshBinderIn sc2
        (outGId, sc4) = unsafeFreshBinderIn sc3
        (outSId, sc5) = unsafeFreshBinderIn sc4
        (tmpVId, sc6) = unsafeFreshBinderIn sc5
        (tmpGId, sc7) = unsafeFreshBinderIn sc6
        (tmpSId, sc8) = unsafeFreshBinderIn sc7
        initGNode =
          withFresh sc8 $ \bR0 scR0 ->
            case dExtTrans (Ext :: ExtEvidence n s0) (binderExt bR0) of
              Ext -> mkFor srSh bR0 (runDOFGradFn gInitFn scR0 (RIxVar (nameOf bR0) srSh))
     in withFresh sc8 $ \(bIx :: NameBinder IxR s0 lIx) scIx ->
          case dExtTrans (Ext :: ExtEvidence n s0) (binderExt bIx) of
            Ext ->
              withFresh2 scIx $ \bC' bX' scStep ->
                case dExtTrans (binderExt bC') (binderExt bX') of
                  Ext -> do
                    let subRename =
                          extendSubBinderSc bX bX' $
                            extendSubBinderSc bC bC' $
                              sinkSub (idSub :: Sub n n)
                        stepE' = substExpr scStep subRename stepE
                        gCIdIx = sinkName gCId :: Name MTabR lIx
                        outGIdIx = sinkName outGId :: Name MTabR lIx
                        tmpGIdIx = sinkName tmpGId :: Name MTabR lIx
                        gXsIx = sinkNode gXs :: RawNode lIx (IxProd r i) a
                        gCRead :: DOFGradFn lIx r a
                        gCRead = DOFGradFn $ \_ rIx -> mkReadMTab (sinkName gCIdIx) srSh rIx
                        gXRead :: DOFGradFn lIx r a
                        gXRead = DOFGradFn $ \_ rIx -> mkIndex (sinkNode gXsIx) (RIxPair rIx (sinkIx (RIxVar (nameOf bIx) sh)))
                        sCRead = mkReadSTRef @a (sinkName sCId) :: RawExpr lIx a
                        sXRead = mkIndex (sinkNode sXs) (RIxVar (nameOf bIx) sh) :: RawExpr lIx a
                        envIx = sinkDOFEnv env :: DOFEnv lIx r a
                        envStep0 = sinkDOFEnv envIx
                        envStep =
                          envStep0
                            { deScalarSeeds =
                                nmInsert (sinkName (nameOf bC')) (sinkDOFGradFn gCRead, sinkExpr sCRead) $
                                  nmInsert (nameOf bX') (sinkDOFGradFn gXRead, sinkExpr sXRead) (deScalarSeeds envStep0)
                            }
                    (_, gStepFn, sStep0) <- dofExprM scStep envStep stepE'
                    let cRead = mkReadSTRef @a (sinkName cId)
                        xRead = mkIndex (sinkNode pXs) (RIxVar (nameOf bIx) sh)
                        stepP = substDualSc scIx bC' bX' cRead xRead stepE'
                        stepS = substDualSc scIx bC' bX' cRead xRead sStep0
                        writeTmpG =
                          withFresh scIx $ \bR scIxR ->
                            withFresh2 scIxR $ \bC'' bX'' scSub ->
                              case dExtTrans (binderExt bC'') (binderExt bX'') of
                                Ext ->
                                  let rIx = RIxVar (nameOf bR) srSh
                                      gAtR =
                                        withFresh scStep $ \bR0 scStepR ->
                                          let gRaw0 = runDOFGradFn gStepFn scStepR (RIxVar (nameOf bR0) srSh)
                                              sRen =
                                                extendSubSubstIx bR0 (sinkIx rIx) $
                                                  extendSubBinderSc bX' bX'' $
                                                    extendSubBinderSc bC' bC'' $
                                                      sinkSub (idSub :: Sub lIx lIx)
                                           in substExpr scSub sRen gRaw0
                                      stepGR = substDualSc scIxR bC'' bX'' (sinkExpr cRead) (sinkExpr xRead) gAtR
                                   in STFor srSh bR [STWriteMTab (sinkName tmpGIdIx) srSh rIx stepGR]
                        copyG =
                          withFresh scIx $ \bR (_ :: Scope lR) ->
                            let rIx = RIxVar (nameOf bR) srSh
                                tmpGRead = mkReadMTab (sinkName tmpGIdIx) srSh rIx :: RawExpr lR a
                             in STFor
                                  srSh
                                  bR
                                  [ STWriteMTab (sinkName gCIdIx) srSh rIx tmpGRead,
                                    STWriteMTab (sinkName outGIdIx) (SIxProd srSh sh) (RIxPair rIx (sinkIx (RIxVar (nameOf bIx) sh))) tmpGRead
                                  ]
                        stms =
                          [ STNewRef cId (sinkExpr initE),
                            STNewMTab gCId srSh initGNode,
                            STNewRef sCId (sinkExpr sInit),
                            STNewMTab outGId (SIxProd srSh sh) (zeroRawNode (SIxProd srSh sh) :: RawNode s0 (IxProd r i) a),
                            STNewMTab outSId sh (zeroRawNode sh :: RawNode s0 i a),
                            STNewMTab tmpGId srSh (zeroRawNode srSh :: RawNode s0 r a),
                            STFor
                              sh
                              bIx
                              [ STNewRef (sinkName tmpVId) stepP,
                                writeTmpG,
                                STNewRef (sinkName tmpSId) stepS,
                                STWriteRef (sinkName cId) (mkReadRef @a (sinkName tmpVId)),
                                copyG,
                                STWriteRef (sinkName sCId) (mkReadRef @a (sinkName tmpSId)),
                                STWriteMTab (sinkName outSId) sh (RIxVar (nameOf bIx) sh) (mkReadRef @a (sinkName tmpSId))
                              ]
                          ]
                    pure (mkRunST (SIxProd srSh sh) (STProgram stms outGId), mkRunST sh (STProgram stms outSId))

hNodeArgsToAnyDOF :: HNodeArgs n specs -> [SomeRawNodeAny]
hNodeArgsToAnyDOF HNNil = []
hNodeArgsToAnyDOF (HNCons n rest) =
  case tryCloseNode n of
    Just closed -> SomeRawNodeAny (rawNodeShape closed) closed : hNodeArgsToAnyDOF rest
    Nothing -> error "dofNode: NKernelPrim arguments must be closed nodes"

evalMultiDOFCall ::
  forall r a.
  (IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Tab r (Expr a) ->
  Map.Map Text.Text (DOFInputSeed r a) ->
  Digest ->
  CustomKernelDOFRule ->
  [SomeRawNodeAny] ->
  DOFM r a ([SomeRawNodeAny], [SomeRawNodeAny])
evalMultiDOFCall diagD seeds cDig dofRule inBoxes = do
  mCached <- gets (Map.lookup cDig . dsMultiCache)
  case mCached of
    Just res -> pure res
    Nothing -> do
      (pIns, gIns, sIns) <- collectInDOFs inBoxes
      let res = runCustomKernelDOF dofRule diagD pIns gIns sIns
      modify' (\st -> st {dsMultiCache = Map.insert cDig res (dsMultiCache st)})
      pure res
  where
    srSh = six @r
    collectInDOFs [] = pure ([], [], [])
    collectInDOFs (SomeRawNodeAny sh (inN :: RawNode VoidS ish ib) : rest) = do
      (pR, gR, sR) <- collectInDOFs rest
      case eqT @a @ib of
        Just Refl -> do
          DOFTripleNode pN gN sN <- dofClosedNodeM diagD seeds inN
          pure
            ( SomeRawNodeAny sh pN : pR,
              SomeRawNodeAny (SIxProd srSh sh) gN : gR,
              SomeRawNodeAny sh sN : sR
            )
        Nothing ->
          pure
            ( SomeRawNodeAny sh inN : pR,
              SomeRawNodeAny (SIxProd srSh sh) (zeroRawNode (SIxProd srSh sh) :: RawNode VoidS (IxProd r ish) ib) : gR,
              SomeRawNodeAny sh (zeroRawNode sh :: RawNode VoidS ish ib) : sR
            )

projectMultiDOF ::
  forall r i a.
  (IxSet r, TensorScalar a) =>
  String ->
  SIx i ->
  Int ->
  [SomeRawNodeAny] ->
  [SomeRawNodeAny] ->
  DOFM r a (DOFTripleNode r i a)
projectMultiDOF label outSh k gOuts sOuts =
  case (drop k gOuts, drop k sOuts) of
    (SomeRawNodeAny gSh (gN :: RawNode VoidS gK gb) : _, SomeRawNodeAny sSh (sN :: RawNode VoidS sK sb) : _)
      | Just Refl <- eqT @a @gb,
        Just Refl <- eqT @a @sb,
        Just Refl <- eqSIx (SIxProd (six @r) outSh) gSh,
        Just Refl <- eqSIx outSh sSh ->
          pure (DOFTripleNode (zeroRawNode outSh) gN sN)
    _ ->
      error ("dofNode: " <> label <> " DOF rule output #" <> show k <> " shape/scalar mismatch")

dofRunAccumM ::
  forall n r i a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  DOFEnv n r a ->
  MonoidSpec a ->
  SIx i ->
  [AccumStmt n i a] ->
  RawNode n i a ->
  DOFM r a (RawNode n (IxProd r i) a, RawNode n i a)
dofRunAccumM sc env cm sh stms primalOut =
  withIxSet sh $
    withFloatAdd @a (pure (zeroRawNode (SIxProd (six @r) sh), zeroRawNode sh)) $ do
      let srSh = six @r
          outShG = SIxProd srSh sh
          diagD = deDiagD env
          outTab = rawNodeInScope sc primalOut
      gOut <- withFresh sc $ \bR scR -> do
        let rIx = RIxVar (nameOf bR) srSh
            stmsR = map sinkAccumStmt stms
        gBody <- mapM (dofAccG scR (sinkDOFEnv env) rIx outTab) stmsR
        pure (mkRunAccum (addMonoidSpec @a) outShG (AccumProgram [AccumParFor srSh bR gBody]))
      sOut <-
        if commMonoidIsAdd cm
          then do
            sBody <- mapM (dofAccSAdd sc env) stms
            pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram sBody))
          else
            if msFastKind cm == MonoidFastLogAddExp
              then do
                sBody <- mapM (dofAccSLSE sc env diagD outTab) stms
                let wSumNode = mkRunAccum (addMonoidSpec @a) sh (AccumProgram sBody)
                    wSumTab = rawNodeInScope sc wSumNode
                    gOutTab = rawNodeInScope sc gOut
                pure $
                  tabToRawNode sc $
                    forIx @i $ \ix ->
                      (wSumTab ! ix) - sumIx @r (\k -> (diagD ! k) * (gOutTab ! IxPair k ix) * (gOutTab ! IxPair k ix))
              else do
                sBody <- mapM (dofAccSWeight sc env outTab) stms
                pure (mkRunAccum (addMonoidSpec @a) sh (AccumProgram sBody))
      pure (gOut, sOut)
  where
    dofAccG ::
      forall m.
      (Distinct m) =>
      Scope m ->
      DOFEnv m r a ->
      RawIx m r ->
      Tab i (Expr a) ->
      AccumStmt m i a ->
      DOFM r a (AccumStmt m (IxProd r i) a)
    dofAccG scM envM rIx outTab = \case
      AccumWrite ix valE -> do
        (pV, gFn, _) <- dofExprM scM envM valE
        let gV = case dExtRefl @m of
              Ext -> runDOFGradFn gFn scM rIx
            outE =
              if commMonoidIsAdd cm
                then gV
                else
                  let w = commMonoidElementWeight cm (rawExprInScope scM pV) (outTab ! rawIxInScope scM ix)
                   in mulRawExpr (unExpr w scM) gV
        pure (AccumWrite (RIxPair rIx ix) outE)
      AccumParFor jSh b@(Binder _) body ->
        withDistinctExt (binderExt b) $
          AccumParFor jSh b <$> mapM (dofAccG (extendScope scM b) (sinkDOFEnv envM) (sinkIx rIx) outTab) body
      AccumWhen c body ->
        AccumWhen c <$> mapM (dofAccG scM envM rIx outTab) body

    dofAccSAdd ::
      forall m.
      (Distinct m) =>
      Scope m ->
      DOFEnv m r a ->
      AccumStmt m i a ->
      DOFM r a (AccumStmt m i a)
    dofAccSAdd scM envM = \case
      AccumWrite ix valE -> do
        (_, _, sV) <- dofExprM scM envM valE
        pure (AccumWrite ix sV)
      AccumParFor jSh b@(Binder _) body ->
        withDistinctExt (binderExt b) $
          AccumParFor jSh b <$> mapM (dofAccSAdd (extendScope scM b) (sinkDOFEnv envM)) body
      AccumWhen c body ->
        AccumWhen c <$> mapM (dofAccSAdd scM envM) body

    dofAccSLSE ::
      forall m.
      (Distinct m) =>
      Scope m ->
      DOFEnv m r a ->
      Tab r (Expr a) ->
      Tab i (Expr a) ->
      AccumStmt m i a ->
      DOFM r a (AccumStmt m i a)
    dofAccSLSE scM envM diagD outTab = \case
      AccumWrite ix valE -> do
        (pV, gFn, sV) <- dofExprM scM envM valE
        let gn2Raw = dofDotRaw scM diagD (deLetGrads envM) gFn gFn
            contrib =
              unExpr
                ( let p = exp (rawExprInScope scM pV - (outTab ! rawIxInScope scM ix))
                   in p * (rawExprInScope scM sV + rawExprInScope scM gn2Raw)
                )
                scM
        pure (AccumWrite ix contrib)
      AccumParFor jSh b@(Binder _) body ->
        withDistinctExt (binderExt b) $
          AccumParFor jSh b <$> mapM (dofAccSLSE (extendScope scM b) (sinkDOFEnv envM) diagD outTab) body
      AccumWhen c body ->
        AccumWhen c <$> mapM (dofAccSLSE scM envM diagD outTab) body

    dofAccSWeight ::
      forall m.
      (Distinct m) =>
      Scope m ->
      DOFEnv m r a ->
      Tab i (Expr a) ->
      AccumStmt m i a ->
      DOFM r a (AccumStmt m i a)
    dofAccSWeight scM envM outTab = \case
      AccumWrite ix valE -> do
        (pV, _, sV) <- dofExprM scM envM valE
        let w = commMonoidElementWeight cm (rawExprInScope scM pV) (outTab ! rawIxInScope scM ix)
        pure (AccumWrite ix (mulRawExpr (unExpr w scM) sV))
      AccumParFor jSh b@(Binder _) body ->
        withDistinctExt (binderExt b) $
          AccumParFor jSh b <$> mapM (dofAccSWeight (extendScope scM b) (sinkDOFEnv envM) outTab) body
      AccumWhen c body ->
        AccumWhen c <$> mapM (dofAccSWeight scM envM outTab) body

dofSTStmtM ::
  forall n r a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  DOFEnv n r a ->
  STStmt n ->
  DOFM r a [STStmt n]
dofSTStmtM sc env = \case
  STNewRef rid (e :: RawExpr n b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, gFn, sE) <- dofExprM sc env e
        let srSh = six @r
        pure $ case (nmLookup rid (deRefGMTab env), nmLookup rid (deRefSRef env)) of
          (Just gTid, Just sRid) ->
            let writeG =
                  withFresh sc $ \bR scR ->
                    let rIx = RIxVar (nameOf bR) srSh
                     in STFor srSh bR [STWriteMTab (sinkName gTid) srSh rIx (runDOFGradFn gFn scR rIx)]
             in [ STNewRef rid pE,
                  STNewMTab gTid srSh (zeroRawNode srSh :: RawNode n r a),
                  writeG,
                  STNewRef sRid sE
                ]
          _ -> [STNewRef rid pE]
      Nothing -> pure [STNewRef rid e]
  STWriteRef rid (e :: RawExpr n b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, gFn, sE) <- dofExprM sc env e
        let srSh = six @r
        pure $ case (nmLookup rid (deRefGMTab env), nmLookup rid (deRefSRef env)) of
          (Just gTid, Just sRid) ->
            let writeG =
                  withFresh sc $ \bR scR ->
                    let rIx = RIxVar (nameOf bR) srSh
                     in STFor srSh bR [STWriteMTab (sinkName gTid) srSh rIx (runDOFGradFn gFn scR rIx)]
             in [ STWriteRef sRid sE,
                  writeG,
                  STWriteRef rid pE
                ]
          _ -> [STWriteRef rid pE]
      Nothing -> pure [STWriteRef rid e]
  STNewMTab tid sh (n :: RawNode n j b) ->
    case eqT @a @b of
      Just Refl -> do
        DOFTripleScoped pN gN sN <- dofNodeM sc env n
        pure $ case (nmLookup tid (deMTabGMTab env), nmLookup tid (deMTabSMTab env)) of
          (Just gTid, Just sTid) ->
            [ STNewMTab tid sh pN,
              STNewMTab gTid (SIxProd (six @r) sh) gN,
              STNewMTab sTid sh sN
            ]
          _ -> [STNewMTab tid sh pN]
      Nothing -> pure [STNewMTab tid sh n]
  STWriteMTab tid sh ix (e :: RawExpr n b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, gFn, sE) <- dofExprM sc env e
        let srSh = six @r
        pure $ case (nmLookup tid (deMTabGMTab env), nmLookup tid (deMTabSMTab env)) of
          (Just gTid, Just sTid) ->
            let writeG =
                  withFresh sc $ \bR scR ->
                    let rIx = RIxVar (nameOf bR) srSh
                     in STFor srSh bR [STWriteMTab (sinkName gTid) (SIxProd srSh sh) (RIxPair rIx (sinkIx ix)) (runDOFGradFn gFn scR rIx)]
             in [ STWriteMTab sTid sh ix sE,
                  writeG,
                  STWriteMTab tid sh ix pE
                ]
          _ -> [STWriteMTab tid sh ix pE]
      Nothing -> pure [STWriteMTab tid sh ix e]
  STAtomicAddMTab tid sh ix (e :: RawExpr n b) ->
    case eqT @a @b of
      Just Refl -> do
        (pE, gFn, sE) <- dofExprM sc env e
        let srSh = six @r
        pure $ case (nmLookup tid (deMTabGMTab env), nmLookup tid (deMTabSMTab env)) of
          (Just gTid, Just sTid) ->
            let writeG =
                  withFresh sc $ \bR scR ->
                    let rIx = RIxVar (nameOf bR) srSh
                     in STFor srSh bR [STAtomicAddMTab (sinkName gTid) (SIxProd srSh sh) (RIxPair rIx (sinkIx ix)) (runDOFGradFn gFn scR rIx)]
             in [ STAtomicAddMTab sTid sh ix sE,
                  writeG,
                  STAtomicAddMTab tid sh ix pE
                ]
          _ -> [STAtomicAddMTab tid sh ix pE]
      Nothing -> pure [STAtomicAddMTab tid sh ix e]
  STFor sh b@(Binder _) body ->
    withDistinctExt (binderExt b) $ do
      body' <- concat <$> mapM (dofSTStmtM (extendScope sc b) (sinkDOFEnv env)) body
      pure [STFor sh b body']
  STWhile cond body -> do
    body' <- concat <$> mapM (dofSTStmtM sc env) body
    pure [STWhile cond body']
  STWhen cond body -> do
    body' <- concat <$> mapM (dofSTStmtM sc env) body
    pure [STWhen cond body']
  STParFor sh b@(Binder _) body ->
    withDistinctExt (binderExt b) $ do
      body' <- concat <$> mapM (dofSTStmtM (extendScope sc b) (sinkDOFEnv env)) body
      pure [STParFor sh b body']
  STReduce (mon :: MonoidSpec b) sh b@(Binder _) body rid ->
    if msFastKind mon == MonoidFastCustom
      then
        case mon of
          MonoidSpec {msEmpty = emptyE, msLhsBinder = bL, msRhsBinder = bR, msCombine = combE} ->
            withDistinctExt (binderExt b) $
              let sc1 = extendScope sc b
                  subMon =
                    extendSubSubstSc bR body $
                      extendSubSubstSc bL (mkReadSTRef @b (sinkName rid)) emptyVoidSub
                  stepE = substExpr sc1 subMon combE
               in concat <$> mapM (dofSTStmtM sc env) [STWriteRef rid (sinkClosedExpr emptyE), STFor sh b [STWriteRef (sinkName rid) stepE]]
      else dofSTStmtM sc env (STWriteRef rid (mkReduce mon sh b body))
  STContractUpdate {} ->
    error "Janus.Tensor.AD.Laplacian: direct DOF through STContractUpdate requires a custom AD boundary (callADPrim)"

-- | Scalar DOF propagation returning @(primal, DOFGradFn, laplacian)@.
dofExprM ::
  forall n r a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  DOFEnv n r a ->
  RawExpr n a ->
  DOFM r a (RawExpr n a, DOFGradFn n r a, RawExpr n a)
dofExprM sc env = \case
  e@(ELit {}) -> pure (e, DOFGradFn (\_ _ -> zeroRawExpr), zeroRawExpr)
  e@(EScalarVar _ vid _) ->
    case nmLookup vid (deScalarSeeds env) of
      Just (gFn, sE) -> pure (e, gFn, sE)
      Nothing -> pure (e, DOFGradFn (\_ _ -> zeroRawExpr), zeroRawExpr)
  e@(EOrd {}) -> pure (e, DOFGradFn (\_ _ -> zeroRawExpr), zeroRawExpr)
  e@(EShapeSize {}) -> pure (e, DOFGradFn (\_ _ -> zeroRawExpr), zeroRawExpr)
  e@(EUnOp _ op x) -> do
    (px, gx, sx) <- dofExprM sc env x
    let fp = unExpr (unOpDeriv1 op (rawExprInScope sc px)) sc
        fpp = unExpr (unOpDeriv2 op (rawExprInScope sc px)) sc
        g2 = dofDotRaw sc (deDiagD env) (deLetGrads env) gx gx
        gOut = DOFGradFn $ \scM rIx -> mulRawExpr (sinkExpr fp) (runDOFGradFn gx scM rIx)
        sOut = addRawExpr (mulRawExpr fp sx) (mulRawExpr fpp g2)
    pure (e, gOut, sOut)
  ERealPart {} -> error "dofExprM: complex scalars are not supported in real Forward Laplacian (DOF)"
  EImagPart {} -> error "dofExprM: complex scalars are not supported in real Forward Laplacian (DOF)"
  EMkComplex {} -> error "dofExprM: complex scalars are not supported in real Forward Laplacian (DOF)"
  e@(EBinOp _ op x y) -> do
    (px, gx, sx) <- dofExprM sc env x
    (py, gy, sy) <- dofExprM sc env y
    case op of
      BAdd ->
        pure (e, DOFGradFn (\scM rIx -> addRawExpr (runDOFGradFn gx scM rIx) (runDOFGradFn gy scM rIx)), addRawExpr sx sy)
      BSub ->
        pure (e, DOFGradFn (\scM rIx -> subRawExpr (runDOFGradFn gx scM rIx) (runDOFGradFn gy scM rIx)), subRawExpr sx sy)
      BMul ->
        let cross = dofDotRaw sc (deDiagD env) (deLetGrads env) gx gy
            gOut = DOFGradFn $ \scM rIx ->
              addRawExpr (mulRawExpr (sinkExpr py) (runDOFGradFn gx scM rIx)) (mulRawExpr (sinkExpr px) (runDOFGradFn gy scM rIx))
            sOut = addRawExpr (addRawExpr (mulRawExpr py sx) (mulRawExpr px sy)) (mulRawExpr (mkLit 2) cross)
         in pure (e, gOut, sOut)
      _ ->
        let (fxE, fyE) = binOpDeriv1 op (rawExprInScope sc px) (rawExprInScope sc py)
            (fxxE, fxyE, fyyE) = binOpDeriv2 op (rawExprInScope sc px) (rawExprInScope sc py)
            fx = unExpr fxE sc
            fy = unExpr fyE sc
            fxx = unExpr fxxE sc
            fxy = unExpr fxyE sc
            fyy = unExpr fyyE sc
            gxx = dofDotRaw sc (deDiagD env) (deLetGrads env) gx gx
            gxy = dofDotRaw sc (deDiagD env) (deLetGrads env) gx gy
            gyy = dofDotRaw sc (deDiagD env) (deLetGrads env) gy gy
            gOut = DOFGradFn $ \scM rIx ->
              addRawExpr (mulRawExpr (sinkExpr fx) (runDOFGradFn gx scM rIx)) (mulRawExpr (sinkExpr fy) (runDOFGradFn gy scM rIx))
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
         in pure (e, gOut, sOut)
  e@(ECmp {}) -> pure (e, DOFGradFn (\_ _ -> zeroRawExpr), zeroRawExpr)
  e@(ESelect _ c t f) -> do
    (_, gt, st) <- dofExprM sc env t
    (_, gf, sf) <- dofExprM sc env f
    pure (e, DOFGradFn (\scM rIx -> mkSelect (sinkExpr c) (runDOFGradFn gt scM rIx) (runDOFGradFn gf scM rIx)), mkSelect c st sf)
  e@(EIf _ c t f) -> do
    (_, gt, st) <- dofExprM sc env t
    (_, gf, sf) <- dofExprM sc env f
    pure (e, DOFGradFn (\scM rIx -> mkIf (sinkExpr c) (runDOFGradFn gt scM rIx) (runDOFGradFn gf scM rIx)), mkIf c st sf)
  e@(ELet _ (b@(Binder v) :: NameBinder ScR n l1) (rhs :: RawExpr n b) body) ->
    withDistinctExt (binderExt b) $
      let sc1 = extendScope sc b
       in case eqT @a @b of
            Just Refl -> do
              (_, gRhs, sRhs) <- dofExprM sc env rhs
              withFresh2 sc1 $ \(bG :: NameBinder ScR l1 l2) (bS :: NameBinder ScR l2 l3) sc3 ->
                case (dExtTrans (binderExt b) (binderExt bG), dExtTrans (binderExt bG) (binderExt bS)) of
                  (Ext, Ext) ->
                    case dExtTrans (Ext :: ExtEvidence n l2) (binderExt bS) of
                      Ext -> do
                        let gvName = sinkName (nameOf bG)
                            gvExpr = mkScalarVar gvName (Text.pack ("glet_" <> show (nameId v)))
                            svExpr = mkScalarVar (nameOf bS) (Text.pack ("slet_" <> show (nameId v)))
                            env3Base = sinkDOFEnv env
                            env3 =
                              env3Base
                                { deScalarSeeds =
                                    nmInsert
                                      (sinkName v)
                                      (DOFGradFn (\_ _ -> sinkExpr gvExpr), svExpr)
                                      (deScalarSeeds env3Base),
                                  deLetGrads = (gvName, sinkDOFGradFn gRhs) : deLetGrads env3Base
                                }
                        (_, gBody, sBody) <- dofExprM sc3 env3 (sinkExpr body)
                        -- O(1) sOut & gOut: bG and bS are globally fresh above maxBinderIdNode,
                        -- and bG is never free in sBody (every dofDotRaw binds bG locally),
                        -- preserving O(N) sharing on depth-30 plain Haskell let chains!
                        let sOut =
                              unsafeBinderAtId @ScR (binderId bS) $ \bS1 ->
                                mkLet b rhs (mkLet bS1 (sinkExpr sRhs) (unsafeCoerce sBody))
                            gOut = DOFGradFn $ \(scM :: Scope m) rIx ->
                              case dExtRefl @l3 of
                                Ext ->
                                  let scM' = unsafeAdvanceScope scM (scopeNext sc3)
                                      b' = unsafeCoerceBinderScope b :: NameBinder ScR m m
                                      bG' = unsafeCoerceBinderScope bG :: NameBinder ScR m m
                                      gRhsM = runDOFGradFn gRhs scM rIx
                                      gBodyM = runDOFGradFn gBody (unsafeCoerce scM' :: Scope l3) (unsafeCoerce rIx)
                                   in mkLet b' (sinkExpr rhs) (mkLet bG' gRhsM (unsafeCoerce gBodyM))
                        pure (e, gOut, sOut)
            Nothing -> do
              (_, gBody, sBody) <- dofExprM sc1 (sinkDOFEnv env) body
              let gOut = DOFGradFn $ \(scM :: Scope m) rIx ->
                    case dExtRefl @l1 of
                      Ext ->
                        let scM' = unsafeAdvanceScope scM (scopeNext sc1)
                            b' = unsafeCoerceBinderScope b :: NameBinder ScR m m
                            gBodyM = runDOFGradFn gBody (unsafeCoerce scM' :: Scope l1) (unsafeCoerce rIx)
                         in mkLet b' (sinkExpr rhs) (unsafeCoerce gBodyM)
              pure (e, gOut, mkLet b rhs sBody)
  e@(ECast {}) -> pure (e, DOFGradFn (\_ _ -> zeroRawExpr), zeroRawExpr)
  e@(EIndex _ node ix) -> do
    DOFTripleScoped _ gN sN <- dofNodeM sc env node
    pure (e, DOFGradFn (\_ rIx -> mkIndex (sinkNode gN) (RIxPair rIx (sinkIx ix))), mkIndex sN ix)
  e@(EReduce _ mon sh b@(Binder _) body)
    | msFastKind mon == MonoidFastCustom -> do
        (_, gx, sx) <- dofExprM sc env (desugarCustomReduceExpr sc mon sh b body)
        pure (e, gx, sx)
    | otherwise ->
        withDistinctExt (binderExt b) $ do
          let sc1 = extendScope sc b
              srSh = six @r
              env1 = sinkDOFEnv env
          (pBody, gBodyFn, sBody) <- dofExprM sc1 env1 body
          let fv = bindIxExprInScope sc b pBody
              fs = bindIxExprInScope sc b sBody
              fg rIx ix =
                withFresh sc1 $ \bR sc1R ->
                  let rRaw = RIxVar (nameOf bR) srSh
                      revLetsR = map (\(v, g) -> (sinkName v, sinkDOFGradFn g)) (deLetGrads env1)
                      gRaw = wrapLetGrads sc1R revLetsR rRaw (runDOFGradFn gBodyFn sc1R rRaw)
                   in bindIx2ExprInScope sc b bR gRaw ix rIx
              (gTab, sExpr) = dofReduceIR mon sh (deDiagD env) fv fg fs (rawExprInScope sc e)
              gOut = DOFGradFn $ \scM rIx -> unExpr (gTab ! rawIxInScope scM rIx) scM
          pure (e, gOut, unExpr sExpr sc)
  e@(EScalarPrim _ spec args)
    | Just _ <- lookupPrimAttr leviCivitaDimAttrKey (spAttrs spec) ->
        pure (e, DOFGradFn (\_ _ -> zeroRawExpr), zeroRawExpr)
    | otherwise ->
        case lookupPrimAttr scalarADRuleKey (spAttrs spec) of
      Just rule ->
        case csadDOF rule of
          Just dofRule -> do
            (ps, gs, ss) <- dofHExprArgsM sc env args
            let (gTab, sE) = runCustomScalarDOF dofRule (deDiagD env) ps gs ss
                gOut = DOFGradFn $ \scM rIx -> unExpr (gTab ! rawIxInScope scM rIx) scM
            pure (e, gOut, unExpr sE sc)
          Nothing ->
            error ("dofExprM: ScalarPrimSpec " <> Text.unpack (spName spec) <> " has no csadDOF rule")
      Nothing ->
        error ("dofExprM: ScalarPrimSpec " <> Text.unpack (spName spec) <> " has no ad_scalar_rule")
  e@(EAnnotate _ _ x) -> do
    (_, gx, sx) <- dofExprM sc env x
    pure (e, gx, sx)
  e@(EReadSTRef _ rid) ->
    case (nmLookup rid (deRefGMTab env), nmLookup rid (deRefSRef env)) of
      (Just gTid, Just sRid) ->
        pure
          ( e,
            DOFGradFn (\_ rIx -> mkReadMTab (sinkName gTid) (six @r) rIx),
            mkReadRef sRid
          )
      _ -> pure (e, DOFGradFn (\_ _ -> zeroRawExpr), zeroRawExpr)
  e@(EReadMTab _ tid sh ix) ->
    case (nmLookup tid (deMTabGMTab env), nmLookup tid (deMTabSMTab env)) of
      (Just gTid, Just sTid) ->
        pure
          ( e,
            DOFGradFn (\_ rIx -> mkReadMTab (sinkName gTid) (SIxProd (six @r) sh) (RIxPair rIx (sinkIx ix))),
            mkReadMTab sTid sh ix
          )
      _ -> pure (e, DOFGradFn (\_ _ -> zeroRawExpr), zeroRawExpr)
  e@(ERunSTScalar _ prog) ->
    withFresh sc $ \(bR :: NameBinder IxR n nR) scR ->
      let srSh = six @r
       in case substSTProgramExpr scR (sinkSub idSub) prog of
            STProgram (stms :: [STStmt l]) (RawExprS resE) ->
              enterSTScope scR (1 + maxSTId stms) $ \(scL :: Scope l) ->
                withOpenedScope scL $ \(sc0 :: Scope s) ->
                  case dExtTrans (Ext :: ExtEvidence nR l) (Ext :: ExtEvidence l s) of
                    Ext ->
                      case dExtTrans (binderExt bR) (Ext :: ExtEvidence nR s) of
                        Ext -> do
                          let (localRefs, localMTabs) = collectLocalSTNames stms
                              (refGPairs, sc1) = allocFreshList @RefR @MTabR localRefs sc0
                              (refSPairs, sc2) = allocFreshList @RefR @RefR localRefs sc1
                              (mtabGPairs, sc3) = allocFreshList @MTabR @MTabR localMTabs sc2
                              (mtabSPairs, sc4) = allocFreshList @MTabR @MTabR localMTabs sc3
                              baseEnv = sinkDOFEnv env
                              envST =
                                baseEnv
                                  { deRefGMTab = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deRefGMTab baseEnv) refGPairs,
                                    deRefSRef = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deRefSRef baseEnv) refSPairs,
                                    deMTabGMTab = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deMTabGMTab baseEnv) mtabGPairs,
                                    deMTabSMTab = foldl' (\acc (o, nw) -> nmInsert (sinkName o) nw acc) (deMTabSMTab baseEnv) mtabSPairs
                                  }
                              stmsS = map sinkSTStmt stms
                          stms' <- concat <$> mapM (dofSTStmtM sc4 envST) stmsS
                          (_, gResFn, sRes) <- dofExprM sc4 envST (sinkExpr resE)
                          let gProgR = case dExtRefl @s of
                                Ext -> mkRunSTScalar (STProgram stms' (RawExprS (runDOFGradFn gResFn sc4 (sinkIx (RIxVar (nameOf bR) srSh)))))
                              sProgR = mkRunSTScalar (STProgram stms' (RawExprS sRes))
                              gOut = DOFGradFn $ \scM rIx ->
                                substExpr scM (extendSubSubstIx bR rIx (sinkSub (idSub :: Sub n n))) gProgR
                              sOut = substSingleIx sc bR (RIxConst 0 srSh) sProgR
                          pure (e, gOut, sOut)
  e@(EGuardedAffine _ aff ix b@(Binder _) body) ->
    withDistinctExt (binderExt b) $ do
      let sc1 = extendScope sc b
          srSh = six @r
      (_, gBodyFn, sBody) <- dofExprM sc1 (sinkDOFEnv env) body
      let gOut = withFresh sc1 $ \bR sc1R ->
            let !gBodyAtR = runDOFGradFn gBodyFn sc1R (RIxVar (nameOf bR) srSh)
             in DOFGradFn $ \scM rIx ->
                  withFresh scM $ \b' scM1 ->
                    let s0 = sinkSub (idSub :: Sub n n)
                        s1 = extendSubBinderIx b b' s0
                        s2 = extendSubSubstIx bR (sinkIx rIx) s1
                     in mkGuardedAffine aff (sinkIx ix) b' (substExpr scM1 s2 gBodyAtR)
      pure (e, gOut, mkGuardedAffine aff ix b sBody)

dofHExprArgsM ::
  forall n r a ts.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  DOFEnv n r a ->
  HExprArgs n ts ->
  DOFM r a ([Expr a], [Tab r (Expr a)], [Expr a])
dofHExprArgsM _ _ HANil = pure ([], [], [])
dofHExprArgsM sc env (HACons (e :: RawExpr n b) rest) = do
  (ps, gs, ss) <- dofHExprArgsM sc env rest
  case eqT @a @b of
    Just Refl -> do
      (pe, geFn, se) <- dofExprM sc env e
      let srSh = six @r
          gTab =
            withFresh sc $ \bR scR ->
              let rRaw = RIxVar (nameOf bR) srSh
                  revLetsR = map (\(v, g) -> (sinkName v, sinkDOFGradFn g)) (deLetGrads env)
                  gRaw = wrapLetGrads scR revLetsR rRaw (runDOFGradFn geFn scR rRaw)
               in forIx @r (bindIxExprInScope sc bR gRaw)
      pure (rawExprInScope sc pe : ps, gTab : gs, rawExprInScope sc se : ss)
    Nothing -> pure (ps, gs, ss)

dofDotRaw ::
  forall n r a.
  (Distinct n, IxSet r, TensorScalar a, Floating a, Ord a, Show a) =>
  Scope n ->
  Tab r (Expr a) ->
  [(Name ScR n, DOFGradFn n r a)] ->
  DOFGradFn n r a ->
  DOFGradFn n r a ->
  RawExpr n a
dofDotRaw sc diagD revLets g1 g2 =
  withFloatAdd @a zeroRawExpr $
    withFresh sc $ \bK scK ->
      let srSh = six @r
          kIx = RIxVar (nameOf bK) srSh
          dK = unExpr (diagD ! ixExprFromVar (nameOf bK) srSh) scK
          revLetsK = map (\(v, g) -> (sinkName v, sinkDOFGradFn g)) revLets
          term =
            wrapLetGrads
              scK
              revLetsK
              kIx
              (mulRawExpr (mulRawExpr dK (runDOFGradFn g1 scK kIx)) (runDOFGradFn g2 scK kIx))
       in if isZeroRawExpr term
            then zeroRawExpr
            else mkReduce (addMonoidSpec @a) srSh bK term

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
            ( LeafInj sh (IxExprInL rRest)
                : map (\(LeafInj s inj) -> LeafInj s (IxExprInR sh . inj)) injsRest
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
          | (nm, box@(SomeRawNodeAny _ (_ :: RawNode VoidS sh b))) <- namedX,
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
                        SomeRawNodeAny sh (_ :: RawNode VoidS sh b) ->
                          SomeRawNodeAny sh (zeroRawNode sh :: RawNode VoidS sh b)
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
          | (nm, box@(SomeRawNodeAny _ (_ :: RawNode VoidS sh b))) <- namedX,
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
