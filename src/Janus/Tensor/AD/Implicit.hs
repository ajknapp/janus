{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | General Implicit Function Theorem ('implicitDiff') and Variational /
-- Envelope Theorem ('stationaryValue') automatic differentiation combinators
-- for @Janus.Tensor.AD@:
--
-- 1. **Implicit Differentiation ('ImplicitSpec', 'implicitDiffSpec',
--    'implicitDiff')**:
--    Given any equilibrium / residual equation @F(p, z*(p)) = 0@, an opaque
--    primal solver @p -> z*(p)@ (linear solve, Cholesky, LU, Newton loop in
--    'TensorST', fixed-point iteration — completely hidden from the AD tape),
--    and linear solvers for @(dF/dz) u = r@ and @(dF/dz)^H w = bar_z@,
--    automatically derives:
--      * Forward-mode **JVP** (exact real & Wirtinger complex),
--      * Reverse-mode **VJP** (exact real & Wirtinger complex),
--      * Arbitrary **higher-order AD** ('hvp', 'vhp', 'hvpRevOverRev', 'hessian'),
--      * Single-pass 2nd-order **Forward Laplacian / DOF**.
-- 2. **Variational / Envelope Theorem ('StationarySpec', 'stationaryValueSpec',
--    'stationaryValue')**:
--    Given any objective @q(p) = L(p, z*(p))@ evaluated at a stationary point
--    @grad_z L(p, z*(p)) = 0@ (minimization, maximization, or saddle-point —
--    strictly generalizing inverse quadratic forms @x^H A^{-1} x@, bilinear
--    forms @x^H A^{-1} y@, matrix quadratic forms @B^H A^{-1} B@, and general
--    nonlinear variational problems), automatically derives:
--      * **JVP & VJP** via the Envelope Theorem (differentiating @L(p, z*)@
--        w.r.t. @p@ holding @z*@ fixed — zero factorization AD / zero adjoint
--        solves when @z*@ is known),
--      * Arbitrary **higher-order AD** (differentiating through @z*(p)@),
--      * Single-pass 2nd-order **Forward Laplacian / DOF** including the exact
--        Schur-complement correction @sum_k D_k <g_{z,k}, (d_p grad_z L) g_{p,k}>@.
module Janus.Tensor.AD.Implicit
  ( -- * Implicit Function Theorem (`F(p, z*) = 0`)
    BatchLinSolver (..),
    ImplicitSpec (..),
    implicitDiffSpec,
    implicitDiff,
    implicitDiffF,
    implicitDiff1,
    implicitDiff2,

    -- * Variational / Envelope Theorem (`q(p) = L(p, z*(p))`, `grad_z L = 0`)
    StationaryDOFSpec (..),
    StationarySpec (..),
    stationaryValueSpec,
    stationaryValue,
    stationaryValueF,
    stationaryValueScalar,
    stationaryValueScalarF,
    stationaryValue1Scalar,
    stationaryValue2Scalar,
  )
where

import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.Forward
  ( adCollectInputNames,
    adSubstInputs,
    jvpMultiNodeHetero,
    substInputNodeHetero,
  )
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    adExtractGrads,
    adMkSymbolic,
    adNegate,
    adRebuildFromNodes,
    adToNodes,
    zipWithChecked,
  )
import Janus.Tensor.AD.Prim
  ( ADPrimSpec (..),
    HShapesIx (..),
    TypedDOFRule (..),
    callADPrim,
    customADF,
    dofH,
    dofHAt,
    jvpHAt,
    mkADPrimSpec,
    vjpHAt,
    withTypedDOF,
  )
import Janus.Tensor.AD.Reverse (vjp, vjpMultiNodeHeteroWith)
import Janus.Tensor.AD.Types (SomeRawNodeAny (..), defaultADConfig)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.DSL
  ( HNodesDSL (..),
    IxExpr (IxConst, IxPair, IxUnit),
    forIx,
    ixOrd,
    lit,
    select,
    sumIx,
    (!),
    (.==),
  )
import Janus.Tensor.IR (Expr, Tab)
import Janus.Tensor.Index (IxKind (..), IxSet (..), sixStaticSize)

--------------------------------------------------------------------------------
-- 1. General Implicit Function Theorem (`implicitDiff`)
--------------------------------------------------------------------------------

-- | Wrapper avoiding impredicative polymorphism inside 'Maybe' for vectorized
-- batched linear solves over an arbitrary DOF direction index set @r@.
newtype BatchLinSolver (inSpecs :: [(IxKind, K.Type)]) (zSh :: IxKind) (a :: K.Type) = BatchLinSolver
  { runBatchLinSolver ::
      forall r.
      (IxSet r) =>
      HNodesDSL inSpecs ->
      Tab zSh (Expr a) ->
      Tab (IxProd r zSh) (Expr a) ->
      Tab (IxProd r zSh) (Expr a)
  }

-- | Specification of an implicitly defined tensor @z*(p)@ satisfying
-- @F(p, z*(p)) = 0@.
data ImplicitSpec (inSpecs :: [(IxKind, K.Type)]) (zSh :: IxKind) (a :: K.Type) = ImplicitSpec
  { -- | Human-readable name used for IR digests and error messages.
    impName :: !Text.Text,
    -- | Differentiable residual @F(p, z) = 0@.
    impResidual :: !(HNodesDSL inSpecs -> Tab zSh (Expr a) -> Tab zSh (Expr a)),
    -- | Forward linear solver: given @(p, z*, rhs)@, solves @(dF/dz) u = rhs@.
    impLinSolve :: !(HNodesDSL inSpecs -> Tab zSh (Expr a) -> Tab zSh (Expr a) -> Tab zSh (Expr a)),
    -- | Adjoint linear solver: given @(p, z*, barZ)@, solves @(dF/dz)^H w = barZ@.
    impAdjSolve :: !(HNodesDSL inSpecs -> Tab zSh (Expr a) -> Tab zSh (Expr a) -> Tab zSh (Expr a)),
    -- | Optional vectorized batched forward solver over @r@ directions for
    -- 2nd-order Forward-Laplacian / DOF. When 'Nothing', falls back to static-@r@
    -- per-direction slicing of 'impLinSolve'.
    impBatchLinSolve :: !(Maybe (BatchLinSolver inSpecs zSh a))
  }

-- | Run a batched linear solve over @r@ directions, using 'impBatchLinSolve'
-- when supplied and falling back to static-@r@ slicing of 'impLinSolve'.
runImplicitBatchSolve ::
  forall inSpecs zSh r a.
  (IxSet r, IxSet zSh, TensorScalar a, Num a, Show a) =>
  ImplicitSpec inSpecs zSh a ->
  HNodesDSL inSpecs ->
  Tab zSh (Expr a) ->
  Tab (IxProd r zSh) (Expr a) ->
  Tab (IxProd r zSh) (Expr a)
runImplicitBatchSolve spec pIns zStar rhs =
  case impBatchLinSolve spec of
    Just (BatchLinSolver batchFn) -> batchFn pIns zStar rhs
    Nothing ->
      case sixStaticSize (six @r) of
        Just nr ->
          let slices =
                [ impLinSolve
                    spec
                    pIns
                    zStar
                    (forIx @zSh (\zi -> rhs ! IxPair (IxConst k) zi))
                  | k <- [0 .. nr - 1]
                ]
           in forIx @(IxProd r zSh) $ \(IxPair rIx zIx) ->
                let rOrd = ixOrd rIx
                 in foldr
                      (\(k, sl) acc -> select (rOrd .== lit (fromIntegral k)) (sl ! zIx) acc)
                      0
                      (zip [0 :: Int ..] slices)
        Nothing ->
          error
            ( "implicitDiffSpec(DOF): "
                <> Text.unpack (impName spec)
                <> " requires impBatchLinSolve for dynamic DOF direction index set"
            )

-- | Derive a complete 'ADPrimSpec' (JVP, VJP, higher-order AD, and 2nd-order
-- Forward-Laplacian / DOF) for an implicitly defined solution @z*(p)@ solving
-- @F(p, z*(p)) = 0@.
--
-- Can be attached to a fused C\/SIMD\/CUDA 'KernelPrimSpec' via
-- 'attachTypedKernelAD' OR wrapped around a pure-DSL solver via 'implicitDiff'.
implicitDiffSpec ::
  forall inSpecs zSh a.
  (HShapesIx inSpecs, IxSet zSh, TensorScalar a, Floating a, Show a) =>
  -- | Primal solver @p -> z*(p)@ (invoked lazily by DOF; JVP/VJP reuse primal output @z*@)
  (HNodesDSL inSpecs -> Tab zSh (Expr a)) ->
  ImplicitSpec inSpecs zSh a ->
  ADPrimSpec inSpecs '[ '(zSh, a)]
implicitDiffSpec primalSolve spec =
  withTypedDOF dofRule (mkADPrimSpec (impName spec) jvpRule vjpRule)
  where
    jvpRule ::
      HNodesDSL inSpecs ->
      HNodesDSL '[ '(zSh, a)] ->
      HNodesDSL inSpecs ->
      HNodesDSL '[ '(zSh, a)]
    jvpRule pIns (HTCons zStar HTNil) dIns =
      let (_, rTab) = jvpHAt (impResidual spec) pIns zStar dIns
          negR = forIx @zSh (\ix -> negate (rTab ! ix))
          dz = impLinSolve spec pIns zStar negR
       in HTCons dz HTNil

    vjpRule ::
      HNodesDSL inSpecs ->
      HNodesDSL '[ '(zSh, a)] ->
      HNodesDSL '[ '(zSh, a)] ->
      HNodesDSL inSpecs
    vjpRule pIns (HTCons zStar HTNil) (HTCons barZ HTNil) =
      let w = impAdjSolve spec pIns zStar barZ
          negW = forIx @zSh (\ix -> negate (w ! ix))
       in snd (vjpHAt (impResidual spec) pIns zStar negW)

    dofRule :: TypedDOFRule inSpecs '[ '(zSh, a)]
    dofRule = TypedDOFRule $ \(diagD :: Tab r (Expr b)) pIns gIns sIns ->
      case eqT @a @b of
        Just Refl ->
          let zStar = primalSolve pIns
              (_, gFp, _) = dofHAt diagD (impResidual spec) pIns zStar gIns sIns
              negGFp = forIx @(IxProd r zSh) (\ix -> negate (gFp ! ix))
              gZ = runImplicitBatchSolve spec pIns zStar negGFp
              zeroSZ = forIx @zSh (\_ -> 0)
              (_, _, sF0) =
                dofH
                  diagD
                  (\(HTCons z' p') -> impResidual spec p' z')
                  (HTCons zStar pIns)
                  (HTCons gZ gIns)
                  (HTCons zeroSZ sIns)
              negSF0 = forIx @zSh (\ix -> negate (sF0 ! ix))
              sZ = impLinSolve spec pIns zStar negSF0
           in (HTCons gZ HTNil, HTCons sZ HTNil)
        Nothing ->
          error ("implicitDiffSpec(DOF): " <> Text.unpack (impName spec) <> " scalar type mismatch (DOF requires real Float/Double)")

-- | Wrap any pure Tensor-DSL solver @p -> z*(p)@ (e.g. a 'TensorST' Newton,
-- CG, or fixed-point loop) as an atomic implicit-differentiation primitive.
-- Zero solver iterations are placed on the reverse-mode AD tape.
implicitDiff ::
  forall inSpecs zSh a.
  (HShapesIx inSpecs, IxSet zSh, TensorScalar a, Floating a, Show a) =>
  (HNodesDSL inSpecs -> Tab zSh (Expr a)) ->
  ImplicitSpec inSpecs zSh a ->
  HNodesDSL inSpecs ->
  Tab zSh (Expr a)
implicitDiff solveFn spec =
  callADPrim (implicitDiffSpec solveFn spec) solveFn

-- | 1-input convenience wrapper around 'implicitDiff'.
implicitDiff1 ::
  forall i zSh a b.
  (IxSet i, IxSet zSh, TensorScalar a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  -- | Primal solver @p -> z*(p)@
  (Tab i (Expr a) -> Tab zSh (Expr b)) ->
  -- | Differentiable residual @F(p, z) = 0@
  (Tab i (Expr a) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  -- | Forward linear solver @(dF/dz) u = rhs@
  (Tab i (Expr a) -> Tab zSh (Expr b) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  -- | Adjoint linear solver @(dF/dz)^H w = bar_z@
  (Tab i (Expr a) -> Tab zSh (Expr b) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  Tab i (Expr a) ->
  Tab zSh (Expr b)
implicitDiff1 nm solveFn resFn linFn adjFn p =
  implicitDiff
    (\(HTCons x HTNil) -> solveFn x)
    ( ImplicitSpec
        { impName = nm,
          impResidual = \(HTCons x HTNil) z -> resFn x z,
          impLinSolve = \(HTCons x HTNil) z r -> linFn x z r,
          impAdjSolve = \(HTCons x HTNil) z c -> adjFn x z c,
          impBatchLinSolve = Nothing
        }
    )
    (HTCons p HTNil)

-- | 2-input convenience wrapper around 'implicitDiff'.
implicitDiff2 ::
  forall i1 i2 zSh a1 a2 b.
  (IxSet i1, IxSet i2, IxSet zSh, TensorScalar a1, TensorScalar a2, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr b) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr b) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Tab zSh (Expr b)
implicitDiff2 nm solveFn resFn linFn adjFn p1 p2 =
  implicitDiff
    (\(HTCons x1 (HTCons x2 HTNil)) -> solveFn x1 x2)
    ( ImplicitSpec
        { impName = nm,
          impResidual = \(HTCons x1 (HTCons x2 HTNil)) z -> resFn x1 x2 z,
          impLinSolve = \(HTCons x1 (HTCons x2 HTNil)) z r -> linFn x1 x2 z r,
          impAdjSolve = \(HTCons x1 (HTCons x2 HTNil)) z c -> adjFn x1 x2 z c,
          impBatchLinSolve = Nothing
        }
    )
    (HTCons p1 (HTCons p2 HTNil))

--------------------------------------------------------------------------------
-- 2. General Variational / Envelope Theorem (`stationaryValue`)
--------------------------------------------------------------------------------

withRealAdd ::
  forall a r.
  (TensorScalar a) =>
  r ->
  ((Floating a, Ord a, Show a) => r) ->
  r
withRealAdd fb k =
  case (eqT @a @Float, eqT @a @Double) of
    (Just Refl, _) -> k
    (_, Just Refl) -> k
    _ -> fb

-- | Second-order Forward-Laplacian / DOF strategy for a 'StationarySpec'.
data StationaryDOFSpec (inSpecs :: [(IxKind, K.Type)]) (zSh :: IxKind) (zA :: K.Type) (outSh :: IxKind) (outB :: K.Type) where
  -- | Automatic Schur-complement DOF for any scalar real stationary objective
  -- @q(p) = L(p, z*(p))@ where @grad_z L(p, z*) = 0@.
  -- Computes:
  --
  -- * @g_q = (d_p L) g_p@
  -- * @w = (d_p grad_z L) g_p@
  -- * @g_z = (-H_{zz})^{-1} w@ via 'sdofBatchNegHessSolve'
  -- * @s_q = L_op[L(p, z*)]_{g_z=0, s_z=0} + sum_k D_k <g_{z,k}, w_k>@
  StationaryDOFScalar ::
    { -- | Optional explicit @grad_z L(p, z)@. When 'Nothing', derived
      -- automatically via reverse-mode 'vjp' of 'svObj' w.r.t. @z@.
      sdofGradZ :: !(Maybe (HNodesDSL inSpecs -> Tab zSh (Expr zA) -> Tab zSh (Expr zA))),
      -- | Batched solver for @(-H_{zz}) G_z = W@ over all @r@ DOF directions.
      sdofBatchNegHessSolve ::
        forall r.
        (IxSet r) =>
        HNodesDSL inSpecs ->
        Tab zSh (Expr zA) ->
        Tab (IxProd r zSh) (Expr zA) ->
        Tab (IxProd r zSh) (Expr zA)
    } ->
    StationaryDOFSpec inSpecs zSh zA IxUnit outB
  -- | Escape hatch for matrix/tensor-valued stationary objectives (e.g.
  -- @B^H A^{-1} B@) supplying a strongly-typed 'TypedDOFRule'.
  StationaryDOFCustom ::
    !(TypedDOFRule inSpecs '[ '(outSh, outB)]) ->
    StationaryDOFSpec inSpecs zSh zA outSh outB

-- | Specification of a stationary / variational value @q(p) = L(p, z*(p))@
-- where @dL/dz(p, z*(p)) = 0@.
data StationarySpec (inSpecs :: [(IxKind, K.Type)]) (zSh :: IxKind) (zA :: K.Type) (outSh :: IxKind) (outB :: K.Type) = StationarySpec
  { -- | Human-readable name used for IR digests and error messages.
    svName :: !Text.Text,
    -- | Variational objective @L(p, z)@ whose derivative w.r.t. @z@ vanishes at
    -- @z = z*(p)@.
    svObj :: !(HNodesDSL inSpecs -> Tab zSh (Expr zA) -> Tab outSh (Expr outB)),
    -- | Differentiable stationary-point solver @p -> z*(p)@. When attached to a
    -- fused primal 'KernelPrimSpec', invoked lazily ONLY when differentiated;
    -- because @z*(p)@ stays differentiable in the returned JVP\/VJP IR,
    -- higher-order AD ('hvp', 'vhp', 'hvpRevOverRev', 'hessian') works
    -- automatically!
    svSolve :: !(HNodesDSL inSpecs -> Tab zSh (Expr zA)),
    -- | Optional 2nd-order Forward-Laplacian / DOF specification.
    svDOF :: !(Maybe (StationaryDOFSpec inSpecs zSh zA outSh outB))
  }

-- | Derive a complete 'ADPrimSpec' (Envelope-Theorem JVP & VJP, higher-order
-- AD, and optional 2nd-order Forward-Laplacian / DOF) for a stationary
-- objective @q(p) = L(p, z*(p))@.
stationaryValueSpec ::
  forall inSpecs zSh zA outSh outB.
  ( HShapesIx inSpecs,
    IxSet zSh,
    TensorScalar zA,
    IxSet outSh,
    TensorScalar outB,
    Floating outB,
    Show outB
  ) =>
  StationarySpec inSpecs zSh zA outSh outB ->
  ADPrimSpec inSpecs '[ '(outSh, outB)]
stationaryValueSpec spec =
  case svDOF spec of
    Nothing -> baseSpec
    Just (StationaryDOFCustom customDOF) -> withTypedDOF customDOF baseSpec
    Just (StationaryDOFScalar mGradZ batchNegHess) ->
      withTypedDOF (mkScalarDOF mGradZ batchNegHess) baseSpec
  where
    baseSpec = mkADPrimSpec (svName spec) jvpRule vjpRule

    jvpRule ::
      HNodesDSL inSpecs ->
      HNodesDSL '[ '(outSh, outB)] ->
      HNodesDSL inSpecs ->
      HNodesDSL '[ '(outSh, outB)]
    jvpRule pIns _ dIns =
      let zStar = svSolve spec pIns
          (_, dOut) = jvpHAt (svObj spec) pIns zStar dIns
       in HTCons dOut HTNil

    vjpRule ::
      HNodesDSL inSpecs ->
      HNodesDSL '[ '(outSh, outB)] ->
      HNodesDSL '[ '(outSh, outB)] ->
      HNodesDSL inSpecs
    vjpRule pIns _ (HTCons barOut HTNil) =
      let zStar = svSolve spec pIns
       in snd (vjpHAt (svObj spec) pIns zStar barOut)

    mkScalarDOF ::
      (outSh ~ IxUnit) =>
      Maybe (HNodesDSL inSpecs -> Tab zSh (Expr zA) -> Tab zSh (Expr zA)) ->
      ( forall r.
        (IxSet r) =>
        HNodesDSL inSpecs ->
        Tab zSh (Expr zA) ->
        Tab (IxProd r zSh) (Expr zA) ->
        Tab (IxProd r zSh) (Expr zA)
      ) ->
      TypedDOFRule inSpecs '[ '(IxUnit, outB)]
    mkScalarDOF mGradZ batchNegHess = TypedDOFRule $ \(diagD :: Tab r (Expr b)) pIns gIns sIns ->
      case (eqT @zA @b, eqT @outB @b) of
        (Just Refl, Just Refl) ->
          withRealAdd @b
            (error ("stationaryValueSpec(DOF): " <> Text.unpack (svName spec) <> " requires real Float/Double"))
            ( let zStar = svSolve spec pIns
                  (_, gQ, sQ0) = dofHAt diagD (svObj spec) pIns zStar gIns sIns
                  gradZFn p' z' = case mGradZ of
                    Just gFn -> gFn p' z'
                    Nothing -> snd (vjp (\zt -> svObj spec p' zt) z' (forIx @IxUnit (\_ -> 1)))
                  (_, wTab, _) = dofHAt diagD gradZFn pIns zStar gIns sIns
                  gZ = batchNegHess pIns zStar wTab
                  corr =
                    sumIx @r $ \k ->
                      (diagD ! k) * sumIx @zSh (\zi -> (gZ ! IxPair k zi) * (wTab ! IxPair k zi))
                  sQ = forIx @IxUnit (\_ -> (sQ0 ! IxUnit) + corr)
               in (HTCons gQ HTNil, HTCons sQ HTNil)
            )
        _ ->
          error ("stationaryValueSpec(DOF): " <> Text.unpack (svName spec) <> " scalar type mismatch (DOF requires real Float/Double)")

-- | Evaluate a pure Tensor-DSL stationary objective @q(p) = L(p, z*(p))@ as an
-- atomic Envelope-Theorem AD primitive (excluding @svSolve@ from the AD tape).
stationaryValue ::
  forall inSpecs zSh zA outSh outB.
  ( HShapesIx inSpecs,
    IxSet zSh,
    TensorScalar zA,
    IxSet outSh,
    TensorScalar outB,
    Floating outB,
    Show outB
  ) =>
  StationarySpec inSpecs zSh zA outSh outB ->
  HNodesDSL inSpecs ->
  Tab outSh (Expr outB)
stationaryValue spec =
  callADPrim (stationaryValueSpec spec) (\pIns -> svObj spec pIns (svSolve spec pIns))

-- | Scalar-output ('IxUnit') wrapper around 'stationaryValue'.
stationaryValueScalar ::
  forall inSpecs zSh zA outB.
  ( HShapesIx inSpecs,
    IxSet zSh,
    TensorScalar zA,
    TensorScalar outB,
    Floating outB,
    Show outB
  ) =>
  StationarySpec inSpecs zSh zA IxUnit outB ->
  HNodesDSL inSpecs ->
  Expr outB
stationaryValueScalar spec inTabs = stationaryValue spec inTabs ! IxUnit

-- | 1-input scalar-output variational / Envelope-Theorem primitive.
stationaryValue1Scalar ::
  forall i zSh a zA outB.
  (IxSet i, IxSet zSh, TensorScalar a, TensorScalar zA, TensorScalar outB, Floating outB, Show outB) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab zSh (Expr zA) -> Expr outB) ->
  (Tab i (Expr a) -> Tab zSh (Expr zA)) ->
  Maybe (StationaryDOFSpec '[ '(i, a)] zSh zA IxUnit outB) ->
  Tab i (Expr a) ->
  Expr outB
stationaryValue1Scalar nm objFn solveFn mDof x =
  stationaryValueScalar
    ( StationarySpec
        { svName = nm,
          svObj = \(HTCons p HTNil) z -> forIx @IxUnit (\_ -> objFn p z),
          svSolve = \(HTCons p HTNil) -> solveFn p,
          svDOF = mDof
        }
    )
    (HTCons x HTNil)

-- | 2-input scalar-output variational / Envelope-Theorem primitive.
stationaryValue2Scalar ::
  forall i1 i2 zSh a1 a2 zA outB.
  (IxSet i1, IxSet i2, IxSet zSh, TensorScalar a1, TensorScalar a2, TensorScalar zA, TensorScalar outB, Floating outB, Show outB) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr zA) -> Expr outB) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr zA)) ->
  Maybe (StationaryDOFSpec '[ '(i1, a1), '(i2, a2)] zSh zA IxUnit outB) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Expr outB
stationaryValue2Scalar nm objFn solveFn mDof x1 x2 =
  stationaryValueScalar
    ( StationarySpec
        { svName = nm,
          svObj = \(HTCons p1 (HTCons p2 HTNil)) z -> forIx @IxUnit (\_ -> objFn p1 p2 z),
          svSolve = \(HTCons p1 (HTCons p2 HTNil)) -> solveFn p1 p2,
          svDOF = mDof
        }
    )
    (HTCons x1 (HTCons x2 HTNil))

--------------------------------------------------------------------------------
-- 3. Structured `ADArg` / `FTraversable` Implicit & Stationary Combinators
--------------------------------------------------------------------------------

jvpArgAt ::
  forall p z y.
  (ADArg p, ADArg z, ADArg y) =>
  (p -> z -> y) ->
  p ->
  z ->
  p ->
  (y, y)
jvpArgAt f p z dp =
  let dpBoxes = adToNodes dp
      used0 = adCollectInputNames p <> adCollectInputNames z <> adCollectInputNames dp
      (symP, namedP) = adMkSymbolic "__ad_imj_p" used0 p
      inNmsP = map fst namedP
      (symZ, namedZ) = adMkSymbolic "__ad_imj_z" (inNmsP <> used0) z
      tangMap = Map.fromList (zipWithChecked "jvpArgAt: parameter/tangent mismatch" inNmsP dpBoxes)
      replMap = Map.fromList (namedP <> namedZ)
      ySym = f symP symZ
      outPairs = jvpMultiNodeHetero tangMap (adToNodes ySym)
      pBoxes = map (\(SomeRawNodeAny sh n, _) -> SomeRawNodeAny sh (substInputNodeHetero replMap n)) outPairs
      dBoxes = map (\(_, SomeRawNodeAny sh n) -> SomeRawNodeAny sh (substInputNodeHetero replMap n)) outPairs
   in (adRebuildFromNodes "jvpArgAt(primal)" pBoxes ySym, adRebuildFromNodes "jvpArgAt(tangent)" dBoxes ySym)

vjpArgAt ::
  forall p z y.
  (ADArg p, ADArg z, ADArg y) =>
  (p -> z -> y) ->
  p ->
  z ->
  y ->
  (y, p)
vjpArgAt f p z barY =
  let used0 = adCollectInputNames p <> adCollectInputNames z <> adCollectInputNames barY
      (symP, namedP) = adMkSymbolic "__ad_imv_p" used0 p
      inNmsP = map fst namedP
      (symZ, namedZ) = adMkSymbolic "__ad_imv_z" (inNmsP <> used0) z
      replMap = Map.fromList (namedP <> namedZ)
      ySym = f symP symZ
      rootCots = zipWithChecked "vjpArgAt: output/cotangent mismatch" (adToNodes ySym) (adToNodes barY)
      (pOutBoxes0, grads0) = vjpMultiNodeHeteroWith defaultADConfig rootCots
      pOutBoxes = map (\(SomeRawNodeAny sh n) -> SomeRawNodeAny sh (substInputNodeHetero replMap n)) pOutBoxes0
      pOut = adRebuildFromNodes "vjpArgAt(primal)" pOutBoxes ySym
      barP0 = adExtractGrads grads0 inNmsP p
   in (pOut, adSubstInputs replMap barP0)

-- | Structured Implicit Function Theorem combinator over ANY 'ADArg' parameter
-- structure @p@ and solution structure @z@ solving @F(p, z*(p)) = 0@.
-- Excludes solver iterations from the reverse-mode AD tape while supporting
-- arbitrary-order differentiation ('grad', 'jvp', 'vjp', 'hvp', 'hessianF').
implicitDiffF ::
  forall p z.
  (ADArg p, ADArg z) =>
  Text.Text ->
  -- | Primal solver @p -> z*(p)@
  (p -> z) ->
  -- | Differentiable residual @F(p, z) = 0@
  (p -> z -> z) ->
  -- | Forward linear solver @(dF/dz) u = rhs@
  (p -> z -> z -> z) ->
  -- | Adjoint linear solver @(dF/dz)^H w = bar_z@
  (p -> z -> z -> z) ->
  p ->
  z
implicitDiffF nm solveFn resFn linSolve adjSolve =
  customADF
    nm
    solveFn
    (\p zStar dp -> linSolve p zStar (adNegate (snd (jvpArgAt resFn p zStar dp))))
    (\p zStar barZ -> snd (vjpArgAt resFn p zStar (adNegate (adjSolve p zStar barZ))))

-- | Structured Variational \/ Envelope Theorem combinator over ANY 'ADArg'
-- parameter structure @p@, stationary state @z@, and output @y@:
-- @q(p) = L(p, z*(p))@ where @grad_z L(p, z*(p)) = 0@.
stationaryValueF ::
  forall p z y.
  (ADArg p, ADArg z, ADArg y) =>
  Text.Text ->
  -- | Variational objective @L(p, z)@
  (p -> z -> y) ->
  -- | Differentiable stationary-point solver @p -> z*(p)@
  (p -> z) ->
  p ->
  y
stationaryValueF nm objFn solveFn =
  customADF
    nm
    (\p -> objFn p (solveFn p))
    (\p _ dp -> snd (jvpArgAt objFn p (solveFn p) dp))
    (\p _ barY -> snd (vjpArgAt objFn p (solveFn p) barY))

-- | Scalar-output convenience alias for 'stationaryValueF'.
stationaryValueScalarF ::
  forall p z a.
  (ADArg p, ADArg z, TensorScalar a, Floating a, Show a) =>
  Text.Text ->
  (p -> z -> Expr a) ->
  (p -> z) ->
  p ->
  Expr a
stationaryValueScalarF = stationaryValueF
