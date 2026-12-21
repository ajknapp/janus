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
-- for @Janus.Tensor.AD@ over plain 'ADArg' types ('Tab', 'Expr', '(:&:)',
-- tuples, or 'GHC.Generics.Generic' records — zero @HNodesDSL@\/@HTCons@\/@HTNil@):
--
-- 1. **Implicit Differentiation ('ImplicitSpec', 'implicitDiffSpec',
--    'implicitDiff')**:
--    Given any equilibrium / residual equation @F(p, z*(p)) = 0@, an opaque
--    primal solver @p -> z*(p)@, and linear solvers for @(dF/dz) u = r@ and
--    @(dF/dz)^H w = bar_z@, automatically derives forward JVP, reverse VJP,
--    arbitrary higher-order AD, and single-pass 2nd-order Forward Laplacian / DOF.
-- 2. **Variational / Envelope Theorem ('StationarySpec', 'stationaryValueSpec',
--    'stationaryValue')**:
--    Given any objective @q(p) = L(p, z*(p))@ evaluated at a stationary point
--    @grad_z L(p, z*(p)) = 0@, automatically derives Envelope-Theorem JVP & VJP,
--    arbitrary higher-order AD, and single-pass 2nd-order Forward Laplacian / DOF
--    with the exact Schur-complement correction.
module Janus.Tensor.AD.Implicit
  ( -- * Implicit Function Theorem (`F(p, z*) = 0`)
    BatchLinSolver (..),
    ImplicitSpec (..),
    implicitDiffSpec,
    implicitDiff,
    implicitDiff1,
    implicitDiff2,

    -- * Variational / Envelope Theorem (`q(p) = L(p, z*(p))`, `grad_z L = 0`)
    StationaryDOFSpec (..),
    StationarySpec (..),
    stationaryValueSpec,
    stationaryValue,
    stationaryValue1Scalar,
    stationaryValue2Scalar,
  )
where

import qualified Data.Kind as K
import qualified Data.Text as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Janus.Tensor.AD.HKD
  ( ADArg (..),
    paramNegate,
  )
import Janus.Tensor.AD.Prim
  ( ADDOFArg,
    ADPrimSpec (..),
    TypedDOFRule (..),
    callADPrim,
    dofAt,
    jvpAt,
    mkADPrimSpec,
    vjpAt,
    withTypedDOF,
  )
import Janus.Tensor.AD.Reverse (vjp)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.DSL
  ( IxExpr (IxConst, IxPair, IxUnit),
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

-- | Vectorized batched linear solver over an arbitrary DOF direction index set
-- @r@ for 2nd-order Forward-Laplacian \/ DOF propagation through 'implicitDiff'.
data BatchLinSolver (p :: K.Type) (z :: K.Type) where
  BatchLinSolver ::
    (ADDOFArg p, IxSet zSh, TensorScalar a, Floating a, Show a) =>
    ( forall r.
      (IxSet r) =>
      p ->
      Tab zSh (Expr a) ->
      Tab (IxProd r zSh) (Expr a) ->
      Tab (IxProd r zSh) (Expr a)
    ) ->
    BatchLinSolver p (Tab zSh (Expr a))

-- | Specification of an implicitly defined solution @z*(p)@ satisfying
-- @F(p, z*(p)) = 0@ over any plain 'ADArg' parameter @p@ and solution @z@.
data ImplicitSpec (p :: K.Type) (z :: K.Type) = ImplicitSpec
  { -- | Human-readable name used for IR digests and error messages.
    impName :: !Text.Text,
    -- | Differentiable residual @F(p, z) = 0@.
    impResidual :: !(p -> z -> z),
    -- | Forward linear solver: given @(p, z*, rhs)@, solves @(dF/dz) u = rhs@.
    impLinSolve :: !(p -> z -> z -> z),
    -- | Adjoint linear solver: given @(p, z*, barZ)@, solves @(dF/dz)^H w = barZ@.
    impAdjSolve :: !(p -> z -> z -> z),
    -- | Optional vectorized batched forward solver over @r@ directions for
    -- 2nd-order Forward-Laplacian \/ DOF. When 'Nothing' with 'implicitDiffSpec'
    -- / 'implicitDiff1' / 'implicitDiff2', falls back to static-@r@ slicing of
    -- 'impLinSolve'.
    impBatchLinSolve :: !(Maybe (BatchLinSolver p z))
  }

runImplicitBatchSolve ::
  forall p zSh r a.
  (IxSet r, IxSet zSh, TensorScalar a, Floating a, Show a) =>
  ImplicitSpec p (Tab zSh (Expr a)) ->
  p ->
  Tab zSh (Expr a) ->
  Tab (IxProd r zSh) (Expr a) ->
  Tab (IxProd r zSh) (Expr a)
runImplicitBatchSolve spec p zStar rhs =
  case impBatchLinSolve spec of
    Just (BatchLinSolver batchFn) -> batchFn p zStar rhs
    Nothing ->
      case sixStaticSize (six @r) of
        Just nr ->
          let slices =
                [ impLinSolve
                    spec
                    p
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

mkImplicitDOFRule ::
  forall p zSh a.
  (ADDOFArg p, IxSet zSh, TensorScalar a, Floating a, Show a) =>
  (p -> Tab zSh (Expr a)) ->
  ImplicitSpec p (Tab zSh (Expr a)) ->
  TypedDOFRule p (Tab zSh (Expr a))
mkImplicitDOFRule primalSolve spec =
  TypedDOFRule $ \(diagD :: Tab r (Expr b)) p gP sP ->
    case eqT @a @b of
      Just Refl ->
        let zStar = primalSolve p
            (_, gFp, _) = dofAt diagD (impResidual spec) p zStar gP sP
            negGFp = forIx @(IxProd r zSh) (\ix -> negate (gFp ! ix))
            gZ = runImplicitBatchSolve spec p zStar negGFp
            zeroSZ = forIx @zSh (\_ -> 0)
            (_, _, sF0) =
              dofAt
                diagD
                (\(z', p') () -> impResidual spec p' z')
                (zStar, p)
                ()
                (gZ, gP)
                (zeroSZ, sP)
            negSF0 = forIx @zSh (\ix -> negate (sF0 ! ix))
            sZ = impLinSolve spec p zStar negSF0
         in (gZ, sZ)
      Nothing ->
        error
          ( "implicitDiffSpec(DOF): "
              <> Text.unpack (impName spec)
              <> " scalar type mismatch (DOF requires real Float/Double)"
          )

-- | Derive a complete 'ADPrimSpec' (JVP, VJP, higher-order AD, and 2nd-order
-- Forward-Laplacian \/ DOF) for an implicitly defined tensor @z*(p)@ solving
-- @F(p, z*(p)) = 0@.
implicitDiffSpec ::
  forall p zSh a.
  (ADDOFArg p, IxSet zSh, TensorScalar a, Floating a, Show a) =>
  (p -> Tab zSh (Expr a)) ->
  ImplicitSpec p (Tab zSh (Expr a)) ->
  ADPrimSpec p (Tab zSh (Expr a))
implicitDiffSpec primalSolve spec =
  withTypedDOF (mkImplicitDOFRule primalSolve spec) (mkImplicitBaseSpec spec)

mkImplicitBaseSpec ::
  forall p z.
  (ADArg p, ADArg z) =>
  ImplicitSpec p z ->
  ADPrimSpec p z
mkImplicitBaseSpec spec =
  mkADPrimSpec
    (impName spec)
    (\p zStar dp -> impLinSolve spec p zStar (paramNegate (snd (jvpAt (impResidual spec) p zStar dp))))
    (\p zStar barZ -> snd (vjpAt (impResidual spec) p zStar (paramNegate (impAdjSolve spec p zStar barZ))))

-- | Wrap any pure Tensor-DSL solver @p -> z*(p)@ as an atomic
-- implicit-differentiation primitive over ANY plain 'ADArg' parameter @p@ and
-- solution @z@ ('Tab', 'Expr', '(:&:)', tuples, or 'GHC.Generics.Generic'
-- records). When 'impBatchLinSolve' is supplied, automatically attaches
-- single-pass 2nd-order Forward-Laplacian \/ DOF differentiation as well.
implicitDiff ::
  forall p z.
  (ADArg p, ADArg z) =>
  (p -> z) ->
  ImplicitSpec p z ->
  p ->
  z
implicitDiff solveFn spec =
  let baseSpec = mkImplicitBaseSpec spec
      fullSpec = case impBatchLinSolve spec of
        Just (BatchLinSolver _) -> withTypedDOF (mkImplicitDOFRule solveFn spec) baseSpec
        Nothing -> baseSpec
   in callADPrim fullSpec solveFn

-- | 1-input convenience wrapper around 'implicitDiffSpec' (always attaches
-- 2nd-order Forward-Laplacian \/ DOF via static-@r@ fallback).
implicitDiff1 ::
  forall i zSh a b.
  (IxSet i, IxSet zSh, TensorScalar a, Floating a, Show a, TensorScalar b, Floating b, Show b) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab zSh (Expr b)) ->
  (Tab i (Expr a) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  (Tab i (Expr a) -> Tab zSh (Expr b) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  (Tab i (Expr a) -> Tab zSh (Expr b) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  Tab i (Expr a) ->
  Tab zSh (Expr b)
implicitDiff1 nm solveFn resFn linFn adjFn =
  callADPrim
    ( implicitDiffSpec
        solveFn
        ImplicitSpec
          { impName = nm,
            impResidual = resFn,
            impLinSolve = linFn,
            impAdjSolve = adjFn,
            impBatchLinSolve = Nothing
          }
    )
    solveFn

-- | 2-input convenience wrapper around 'implicitDiffSpec' (always attaches
-- 2nd-order Forward-Laplacian \/ DOF via static-@r@ fallback).
implicitDiff2 ::
  forall i1 i2 zSh a1 a2 b.
  ( IxSet i1,
    IxSet i2,
    IxSet zSh,
    TensorScalar a1,
    Floating a1,
    Show a1,
    TensorScalar a2,
    Floating a2,
    Show a2,
    TensorScalar b,
    Floating b,
    Show b
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr b) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr b) -> Tab zSh (Expr b) -> Tab zSh (Expr b)) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Tab zSh (Expr b)
implicitDiff2 nm solveFn resFn linFn adjFn p1 p2 =
  callADPrim
    ( implicitDiffSpec
        (\(x1, x2) -> solveFn x1 x2)
        ImplicitSpec
          { impName = nm,
            impResidual = \(x1, x2) z -> resFn x1 x2 z,
            impLinSolve = \(x1, x2) z r -> linFn x1 x2 z r,
            impAdjSolve = \(x1, x2) z c -> adjFn x1 x2 z c,
            impBatchLinSolve = Nothing
          }
    )
    (\(x1, x2) -> solveFn x1 x2)
    (p1, p2)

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

-- | Second-order Forward-Laplacian \/ DOF strategy for a 'StationarySpec'.
data StationaryDOFSpec (p :: K.Type) (z :: K.Type) (y :: K.Type) where
  -- | Automatic Schur-complement DOF for any scalar real stationary objective
  -- @q(p) = L(p, z*(p))@ where @grad_z L(p, z*) = 0@.
  StationaryDOFScalar ::
    (ADDOFArg p, IxSet zSh, TensorScalar zA, Floating zA, Show zA, TensorScalar outB, Floating outB, Show outB) =>
    { sdofGradZ :: !(Maybe (p -> Tab zSh (Expr zA) -> Tab zSh (Expr zA))),
      sdofBatchNegHessSolve ::
        forall r.
        (IxSet r) =>
        p ->
        Tab zSh (Expr zA) ->
        Tab (IxProd r zSh) (Expr zA) ->
        Tab (IxProd r zSh) (Expr zA)
    } ->
    StationaryDOFSpec p (Tab zSh (Expr zA)) (Expr outB)
  -- | Escape hatch for tensor-valued stationary objectives supplying a
  -- strongly-typed 'TypedDOFRule'.
  StationaryDOFCustom ::
    (ADDOFArg p, ADDOFArg y) =>
    !(TypedDOFRule p y) ->
    StationaryDOFSpec p z y

-- | Specification of a stationary \/ variational value @q(p) = L(p, z*(p))@
-- where @dL/dz(p, z*(p)) = 0@ over any plain 'ADArg' types @p@, @z@, @y@.
data StationarySpec (p :: K.Type) (z :: K.Type) (y :: K.Type) = StationarySpec
  { svName :: !Text.Text,
    svObj :: !(p -> z -> y),
    svSolve :: !(p -> z),
    svDOF :: !(Maybe (StationaryDOFSpec p z y))
  }

-- | Derive a complete 'ADPrimSpec' (Envelope-Theorem JVP & VJP, higher-order
-- AD, and optional 2nd-order Forward-Laplacian \/ DOF) for a stationary
-- objective @q(p) = L(p, z*(p))@.
stationaryValueSpec ::
  forall p z y.
  (ADArg p, ADArg z, ADArg y) =>
  StationarySpec p z y ->
  ADPrimSpec p y
stationaryValueSpec spec =
  case svDOF spec of
    Nothing -> baseSpec
    Just (StationaryDOFCustom customDOF) -> withTypedDOF customDOF baseSpec
    Just (StationaryDOFScalar mGradZ batchNegHess) ->
      withTypedDOF (mkScalarDOF mGradZ batchNegHess) baseSpec
  where
    baseSpec =
      mkADPrimSpec
        (svName spec)
        (\p _ dp -> snd (jvpAt (svObj spec) p (svSolve spec p) dp))
        (\p _ barOut -> snd (vjpAt (svObj spec) p (svSolve spec p) barOut))

    mkScalarDOF ::
      forall zSh zA outB.
      (ADDOFArg p, IxSet zSh, TensorScalar zA, Floating zA, Show zA, TensorScalar outB, Floating outB, Show outB, z ~ Tab zSh (Expr zA), y ~ Expr outB) =>
      Maybe (p -> Tab zSh (Expr zA) -> Tab zSh (Expr zA)) ->
      ( forall r.
        (IxSet r) =>
        p ->
        Tab zSh (Expr zA) ->
        Tab (IxProd r zSh) (Expr zA) ->
        Tab (IxProd r zSh) (Expr zA)
      ) ->
      TypedDOFRule p (Expr outB)
    mkScalarDOF mGradZ batchNegHess = TypedDOFRule $ \(diagD :: Tab r (Expr b)) p gP sP ->
      case (eqT @zA @b, eqT @outB @b) of
        (Just Refl, Just Refl) ->
          withRealAdd @b
            (error ("stationaryValueSpec(DOF): " <> Text.unpack (svName spec) <> " requires real Float/Double"))
            ( let zStar = svSolve spec p
                  objTab p' z' = forIx @IxUnit (\_ -> svObj spec p' z')
                  (_, gQProd, sQ0) = dofAt diagD objTab p zStar gP sP
                  gradZFn p' z' = case mGradZ of
                    Just gFn -> gFn p' z'
                    Nothing -> snd (vjp (\zt -> svObj spec p' zt) z' 1)
                  (_, wTab, _) = dofAt diagD gradZFn p zStar gP sP
                  gZ = batchNegHess p zStar wTab
                  corr =
                    sumIx @r $ \k ->
                      (diagD ! k) * sumIx @zSh (\zi -> (gZ ! IxPair k zi) * (wTab ! IxPair k zi))
                  gQ = forIx @r (\k -> gQProd ! IxPair k IxUnit)
               in (gQ, (sQ0 ! IxUnit) + corr)
            )
        _ ->
          error ("stationaryValueSpec(DOF): " <> Text.unpack (svName spec) <> " scalar type mismatch (DOF requires real Float/Double)")

-- | Evaluate a pure Tensor-DSL stationary objective @q(p) = L(p, z*(p))@ as an
-- atomic Envelope-Theorem AD primitive over ANY plain 'ADArg' types @p@, @z@, @y@
-- (excluding @svSolve@ from the AD tape).
stationaryValue ::
  forall p z y.
  (ADArg p, ADArg z, ADArg y) =>
  StationarySpec p z y ->
  p ->
  y
stationaryValue spec =
  callADPrim (stationaryValueSpec spec) (\p -> svObj spec p (svSolve spec p))

-- | 1-input scalar-output variational \/ Envelope-Theorem primitive.
stationaryValue1Scalar ::
  forall i zSh a zA outB.
  (IxSet i, IxSet zSh, TensorScalar a, Floating a, Show a, TensorScalar zA, Floating zA, Show zA, TensorScalar outB, Floating outB, Show outB) =>
  Text.Text ->
  (Tab i (Expr a) -> Tab zSh (Expr zA) -> Expr outB) ->
  (Tab i (Expr a) -> Tab zSh (Expr zA)) ->
  Maybe (StationaryDOFSpec (Tab i (Expr a)) (Tab zSh (Expr zA)) (Expr outB)) ->
  Tab i (Expr a) ->
  Expr outB
stationaryValue1Scalar nm objFn solveFn mDof =
  stationaryValue
    StationarySpec
      { svName = nm,
        svObj = objFn,
        svSolve = solveFn,
        svDOF = mDof
      }

-- | 2-input scalar-output variational \/ Envelope-Theorem primitive.
stationaryValue2Scalar ::
  forall i1 i2 zSh a1 a2 zA outB.
  ( IxSet i1,
    IxSet i2,
    IxSet zSh,
    TensorScalar a1,
    Floating a1,
    Show a1,
    TensorScalar a2,
    Floating a2,
    Show a2,
    TensorScalar zA,
    Floating zA,
    Show zA,
    TensorScalar outB,
    Floating outB,
    Show outB
  ) =>
  Text.Text ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr zA) -> Expr outB) ->
  (Tab i1 (Expr a1) -> Tab i2 (Expr a2) -> Tab zSh (Expr zA)) ->
  Maybe (StationaryDOFSpec (Tab i1 (Expr a1), Tab i2 (Expr a2)) (Tab zSh (Expr zA)) (Expr outB)) ->
  Tab i1 (Expr a1) ->
  Tab i2 (Expr a2) ->
  Expr outB
stationaryValue2Scalar nm objFn solveFn mDof x1 x2 =
  stationaryValue
    StationarySpec
      { svName = nm,
        svObj = \(p1, p2) z -> objFn p1 p2 z,
        svSolve = \(p1, p2) -> solveFn p1 p2,
        svDOF = mDof
      }
    (x1, x2)
