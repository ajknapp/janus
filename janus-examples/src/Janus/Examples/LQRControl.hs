{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Finite-Horizon Discrete-Time Linear-Quadratic Regulator (LQR) &
-- Differentiable Optimal Control for a Cart-Pole Inverted Pendulum in
-- @Janus.Tensor@.
--
-- Stabilizes a 4D linearized cart-pole system @[x, x_dot, theta, theta_dot]@
-- with scalar control force @u@ over horizon @T = 256@ steps:
--
-- 1. __Parallel Backward Riccati Scan ('assocScan')__: implements the
--    Särkkä & García-Fernández (2020) associative LQR monoid ('LQRBackElem')
--    computing all optimal cost-to-go matrices @P_0 .. P_T@ in @O(log T)@
--    parallel depth (2-pass Argobots scan on CPU, multi-block Kogge-Stone on
--    CUDA), followed by parallel 'forIx' extraction of all feedback gains
--    @K_t = (R + B^T P_{t+1} B)^{-1} B^T P_{t+1} A@.
-- 2. __Parallel Forward Closed-Loop Rollout ('assocScan')__: composes the
--    stabilized closed-loop matrices @M_t = A - B K_t@ via an associative 4x4
--    matrix-product scan ('Mat4Elem') to materialize all states @x_t@,
--    controls @u_t = -K_t x_t@, and exact total rollout cost in @O(log T)@
--    depth — verifying exact Bellman optimality @|x_0^T P_0 x_0 - J_rollout| < 1e-10@
--    and full pendulum stabilization @||x_T|| < 0.05 ||x_0||@.
-- 3. __AD Control Sensitivity__: differentiates the optimal finite-horizon
--    Bellman value @V_0(LQRCostWeights) = x_0^T P_0 x_0@ w.r.t. the structured
--    'FTraversable' HKD record 'LQRCostWeights' via reverse-mode 'grad'
--    through 'choleskySolveMat', verified against central finite differences!
module Janus.Examples.LQRControl
  ( Horizon,
    StateDim,
    LQRCostWeights (..),
    lqrWeightsTemplate,
    LQRConfig (..),
    defaultLQRConfig,
    LQRResult (..),
    riccatiBackupPure,
    riccatiStepKernel,
    lqrParallelSolveKernel,
    diffLQRValue6,
    runLQRControl,
    runWith,
    run,
  )
where

import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import qualified Data.Kind as K
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Tensor
  ( Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    JanusStruct,
    MatrixTab,
    Tab,
    VectorTab,
    assocScan,
    choleskySolveMat,
    concatTab,
    dot,
    emptyDimEnv,
    forIx,
    forST_,
    freezeMTab,
    ixOrd,
    letTab,
    liveMTab,
    matmul,
    matvec,
    newMTab,
    newTRef,
    peekTRef,
    runTensorST,
    select,
    sumIx,
    tabFromList,
    transposeTab,
    writeMTab,
    writeTRef,
    (!),
    (.==),
    (:&:) (..),
  )
import Janus.Tensor.AD
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    adPackVec,
    adUnpackVec,
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    grad,
  )
import System.FilePath ((</>))
import Text.Printf (printf)

type Horizon = 256

type StateDim = 4

type StepIx = IxFin Horizon

type StIx = IxFin StateDim

type CtrlIx = IxFin 1

-- Context for Riccati loop: A [16] + B [4] + Q [16] + R [1] = 37
type RicCtx = IxFin 37

-- State for Riccati loop: P [4, 4]
type RicState = IxProd StIx StIx

-- Diag per backward step: K [1, 4] = 4 gains
type RicDiag = StIx

-- Output of parallel LQR solver: [Horizon, 5] trajectory (x, xdot, th, thdot, u)
-- concatenated with [6] summary (xT_0..xT_3, bellmanCost, rolloutCost).
type LQRParOut = IxSum (IxProd StepIx (IxFin 5)) (IxFin 6)

data LQRConfig = LQRConfig
  { lqrDt :: !Double,
    lqrQPos :: !Double,
    lqrQTheta :: !Double,
    lqrRCtrl :: !Double
  }
  deriving (Eq, Show)

defaultLQRConfig :: LQRConfig
defaultLQRConfig =
  LQRConfig
    { lqrDt = 0.05,
      lqrQPos = 6.0,
      lqrQTheta = 16.0,
      lqrRCtrl = 0.05
    }

data LQRResult = LQRResult
  { lrBellmanCost :: !Double,
    lrRolloutCost :: !Double,
    lrBellmanRolloutErr :: !Double,
    lrInitialNorm :: !Double,
    lrTerminalNorm :: !Double,
    lrAdGradErr :: !Double,
    lrTrajectory :: ![(Int, Double, Double, Double, Double, Double)] -- (t, x, xdot, theta, thetadot, u)
  }
  deriving (Eq, Show)

-- | Discrete-time linearized cart-pole matrices (Euler-discretized with dt = 0.05,
-- cart mass M = 1.0, pole mass m = 0.2, pole length l = 0.5, g = 9.81).
cartPoleMatrices :: Double -> (VS.Vector Double, VS.Vector Double)
cartPoleMatrices dt =
  let mCart = 1.0
      mPole = 0.2
      len = 0.5
      g = 9.81
      -- Continuous A_c:
      -- x' = v
      -- v' = -(m*g/M) * theta + (1/M) * u
      -- th' = w
      -- w' = ((M+m)*g / (M*l)) * theta - (1/(M*l)) * u
      a12 = -(mPole * g / mCart)
      a32 = (mCart + mPole) * g / (mCart * len)
      b1 = 1.0 / mCart
      b3 = -1.0 / (mCart * len)
      aMat =
        VS.fromList
          [ 1.0, dt, 0.0, 0.0,
            0.0, 1.0, dt * a12, 0.0,
            0.0, 0.0, 1.0, dt,
            0.0, 0.0, dt * a32, 1.0
          ]
      bMat = VS.fromList [0.0, dt * b1, 0.0, dt * b3]
   in (aMat, bMat)

-- | Pure 4x4 matrix tuple representation for branchless unrolled associative
-- scan monoids ('LQRBackElem' and 'Mat4Elem').
type Vec4 = (Expr Double, Expr Double, Expr Double, Expr Double)

type Mat4 = (Vec4, Vec4, Vec4, Vec4)

type Sym4 =
  ( Expr Double,
    Expr Double,
    Expr Double,
    Expr Double,
    Expr Double,
    Expr Double,
    Expr Double,
    Expr Double,
    Expr Double,
    Expr Double
  )

dot4 :: Vec4 -> Vec4 -> Expr Double
dot4 (a0, a1, a2, a3) (b0, b1, b2, b3) = a0 * b0 + a1 * b1 + a2 * b2 + a3 * b3

m4Transpose :: Mat4 -> Mat4
m4Transpose
  ( (a00, a01, a02, a03),
    (a10, a11, a12, a13),
    (a20, a21, a22, a23),
    (a30, a31, a32, a33)
    ) =
    ( (a00, a10, a20, a30),
      (a01, a11, a21, a31),
      (a02, a12, a22, a32),
      (a03, a13, a23, a33)
    )

m4Mul :: Mat4 -> Mat4 -> Mat4
m4Mul (r0, r1, r2, r3) b =
  let (c0, c1, c2, c3) = m4Transpose b
      row r = (dot4 r c0, dot4 r c1, dot4 r c2, dot4 r c3)
   in (row r0, row r1, row r2, row r3)

m4Add :: Mat4 -> Mat4 -> Mat4
m4Add (a0, a1, a2, a3) (b0, b1, b2, b3) =
  let addV (x0, x1, x2, x3) (y0, y1, y2, y3) = (x0 + y0, x1 + y1, x2 + y2, x3 + y3)
   in (addV a0 b0, addV a1 b1, addV a2 b2, addV a3 b3)

m4Vec :: Mat4 -> Vec4 -> Vec4
m4Vec (r0, r1, r2, r3) v = (dot4 r0 v, dot4 r1 v, dot4 r2 v, dot4 r3 v)

m4FromSym :: Sym4 -> Mat4
m4FromSym (s00, s01, s02, s03, s11, s12, s13, s22, s23, s33) =
  ( (s00, s01, s02, s03),
    (s01, s11, s12, s13),
    (s02, s12, s22, s23),
    (s03, s13, s23, s33)
  )

sym4FromMat4 :: Mat4 -> Sym4
sym4FromMat4
  ( (m00, m01, m02, m03),
    (m10, m11, m12, m13),
    (m20, m21, m22, m23),
    (m30, m31, m32, m33)
    ) =
    ( m00,
      0.5 * (m01 + m10),
      0.5 * (m02 + m20),
      0.5 * (m03 + m30),
      m11,
      0.5 * (m12 + m21),
      0.5 * (m13 + m31),
      m22,
      0.5 * (m23 + m32),
      m33
    )

sym4Add :: Sym4 -> Sym4 -> Sym4
sym4Add
  (a00, a01, a02, a03, a11, a12, a13, a22, a23, a33)
  (b00, b01, b02, b03, b11, b12, b13, b22, b23, b33) =
    ( a00 + b00,
      a01 + b01,
      a02 + b02,
      a03 + b03,
      a11 + b11,
      a12 + b12,
      a13 + b13,
      a22 + b22,
      a23 + b23,
      a33 + b33
    )

-- | Exact closed-form branchless 4x4 matrix inverse via 2x2 Laplace minors.
-- Used for @M = (I_4 + C_1 J_2)^{-1}@, where @C_1, J_2 >= 0 => det >= 1@.
m4Inv :: Mat4 -> Mat4
m4Inv
  ( (d00, d01, d02, d03),
    (d10, d11, d12, d13),
    (d20, d21, d22, d23),
    (d30, d31, d32, d33)
    ) =
    let s0 = d00 * d11 - d10 * d01
        s1 = d00 * d12 - d10 * d02
        s2 = d00 * d13 - d10 * d03
        s3 = d01 * d12 - d11 * d02
        s4 = d01 * d13 - d11 * d03
        s5 = d02 * d13 - d12 * d03
        c5 = d22 * d33 - d32 * d23
        c4 = d21 * d33 - d31 * d23
        c3 = d21 * d32 - d31 * d22
        c2 = d20 * d33 - d30 * d23
        c1 = d20 * d32 - d30 * d22
        c0 = d20 * d31 - d30 * d21
        invDet = 1.0 / (s0 * c5 - s1 * c4 + s2 * c3 + s3 * c2 - s4 * c1 + s5 * c0)
        r0 =
          ( (d11 * c5 - d12 * c4 + d13 * c3) * invDet,
            (-d01 * c5 + d02 * c4 - d03 * c3) * invDet,
            (d31 * s5 - d32 * s4 + d33 * s3) * invDet,
            (-d21 * s5 + d22 * s4 - d23 * s3) * invDet
          )
        r1 =
          ( (-d10 * c5 + d12 * c2 - d13 * c1) * invDet,
            (d00 * c5 - d02 * c2 + d03 * c1) * invDet,
            (-d30 * s5 + d32 * s2 - d33 * s1) * invDet,
            (d20 * s5 - d22 * s2 + d23 * s1) * invDet
          )
        r2 =
          ( (d10 * c4 - d11 * c2 + d13 * c0) * invDet,
            (-d00 * c4 + d01 * c2 - d03 * c0) * invDet,
            (d30 * s4 - d31 * s2 + d33 * s0) * invDet,
            (-d20 * s4 + d21 * s2 - d23 * s0) * invDet
          )
        r3 =
          ( (-d10 * c3 + d11 * c1 - d12 * c0) * invDet,
            (d00 * c3 - d01 * c1 + d02 * c0) * invDet,
            (-d30 * s3 + d31 * s1 - d32 * s0) * invDet,
            (d20 * s3 - d21 * s1 + d22 * s0) * invDet
          )
     in (r0, r1, r2, r3)

-- | Särkkä & García-Fernández (2020) backward associative LQR Riccati monoid
-- storing @(F in R^{4x4}, C in Sym_4, J in Sym_4)@ (36 doubles total).
-- Reversed order so a forward 'assocScan' over @[e_T, e_{T-1}, ..., e_1]@
-- yields @P_T, P_{T-1}, ..., P_1@ in @O(log T)@ parallel depth.
data LQRBackElem f = LQRBackElem
  { lqF00 :: !(f Double),
    lqF01 :: !(f Double),
    lqF02 :: !(f Double),
    lqF03 :: !(f Double),
    lqF10 :: !(f Double),
    lqF11 :: !(f Double),
    lqF12 :: !(f Double),
    lqF13 :: !(f Double),
    lqF20 :: !(f Double),
    lqF21 :: !(f Double),
    lqF22 :: !(f Double),
    lqF23 :: !(f Double),
    lqF30 :: !(f Double),
    lqF31 :: !(f Double),
    lqF32 :: !(f Double),
    lqF33 :: !(f Double),
    lqC00 :: !(f Double),
    lqC01 :: !(f Double),
    lqC02 :: !(f Double),
    lqC03 :: !(f Double),
    lqC11 :: !(f Double),
    lqC12 :: !(f Double),
    lqC13 :: !(f Double),
    lqC22 :: !(f Double),
    lqC23 :: !(f Double),
    lqC33 :: !(f Double),
    lqJ00 :: !(f Double),
    lqJ01 :: !(f Double),
    lqJ02 :: !(f Double),
    lqJ03 :: !(f Double),
    lqJ11 :: !(f Double),
    lqJ12 :: !(f Double),
    lqJ13 :: !(f Double),
    lqJ22 :: !(f Double),
    lqJ23 :: !(f Double),
    lqJ33 :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (LQRBackElem Identity)

instance JanusStruct LQRBackElem

lqrUnpack :: LQRBackElem Expr -> (Mat4, Sym4, Sym4)
lqrUnpack e =
  ( ( (lqF00 e, lqF01 e, lqF02 e, lqF03 e),
      (lqF10 e, lqF11 e, lqF12 e, lqF13 e),
      (lqF20 e, lqF21 e, lqF22 e, lqF23 e),
      (lqF30 e, lqF31 e, lqF32 e, lqF33 e)
    ),
    (lqC00 e, lqC01 e, lqC02 e, lqC03 e, lqC11 e, lqC12 e, lqC13 e, lqC22 e, lqC23 e, lqC33 e),
    (lqJ00 e, lqJ01 e, lqJ02 e, lqJ03 e, lqJ11 e, lqJ12 e, lqJ13 e, lqJ22 e, lqJ23 e, lqJ33 e)
  )

lqrPack :: Mat4 -> Sym4 -> Sym4 -> LQRBackElem Expr
lqrPack
  ((f00, f01, f02, f03), (f10, f11, f12, f13), (f20, f21, f22, f23), (f30, f31, f32, f33))
  (c00, c01, c02, c03, c11, c12, c13, c22, c23, c33)
  (j00, j01, j02, j03, j11, j12, j13, j22, j23, j33) =
    LQRBackElem
      f00
      f01
      f02
      f03
      f10
      f11
      f12
      f13
      f20
      f21
      f22
      f23
      f30
      f31
      f32
      f33
      c00
      c01
      c02
      c03
      c11
      c12
      c13
      c22
      c23
      c33
      j00
      j01
      j02
      j03
      j11
      j12
      j13
      j22
      j23
      j33

m4Eye :: Mat4
m4Eye =
  ( (1.0, 0.0, 0.0, 0.0),
    (0.0, 1.0, 0.0, 0.0),
    (0.0, 0.0, 1.0, 0.0),
    (0.0, 0.0, 0.0, 1.0)
  )

sym4Zero :: Sym4
sym4Zero = (0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0)

instance Semigroup (LQRBackElem Expr) where
  -- Reversed composition: l is later [t1, t2], r is earlier [t0, t1].
  eLater <> eEarlier =
    let (f1, c1Sym, j1Sym) = lqrUnpack eEarlier
        (f2, c2Sym, j2Sym) = lqrUnpack eLater
        c1 = m4FromSym c1Sym
        j2 = m4FromSym j2Sym
        -- M = (I_4 + C_1 J_2)^{-1}
        mMat = m4Inv (m4Add m4Eye (m4Mul c1 j2))
        -- F_12 = F_2 M F_1
        tMat = m4Mul f2 mMat
        f12 = m4Mul tMat f1
        -- C_12 = F_2 M C_1 F_2^T + C_2
        c12 = sym4Add (sym4FromMat4 (m4Mul (m4Mul tMat c1) (m4Transpose f2))) c2Sym
        -- J_12 = J_1 + F_1^T M^T J_2 F_1
        mtJ2 = m4Mul (m4Transpose mMat) j2
        j12 = sym4Add j1Sym (sym4FromMat4 (m4Mul (m4Transpose f1) (m4Mul mtJ2 f1)))
     in lqrPack f12 c12 j12

instance Monoid (LQRBackElem Expr) where
  mempty = lqrPack m4Eye sym4Zero sym4Zero

-- | 4x4 matrix product monoid for parallel closed-loop rollout:
-- @l <> r = r * l@, so scanning @[M_0, ..., M_{T-1}]@ produces
-- @cumM[t] = M_t M_{t-1} ... M_0@.
data Mat4Elem f = Mat4Elem
  { m400 :: !(f Double),
    m401 :: !(f Double),
    m402 :: !(f Double),
    m403 :: !(f Double),
    m410 :: !(f Double),
    m411 :: !(f Double),
    m412 :: !(f Double),
    m413 :: !(f Double),
    m420 :: !(f Double),
    m421 :: !(f Double),
    m422 :: !(f Double),
    m423 :: !(f Double),
    m430 :: !(f Double),
    m431 :: !(f Double),
    m432 :: !(f Double),
    m433 :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (Mat4Elem Identity)

instance JanusStruct Mat4Elem

mat4ElemToMat4 :: Mat4Elem Expr -> Mat4
mat4ElemToMat4 e =
  ( (m400 e, m401 e, m402 e, m403 e),
    (m410 e, m411 e, m412 e, m413 e),
    (m420 e, m421 e, m422 e, m423 e),
    (m430 e, m431 e, m432 e, m433 e)
  )

mat4ToElem :: Mat4 -> Mat4Elem Expr
mat4ToElem
  ( (a00, a01, a02, a03),
    (a10, a11, a12, a13),
    (a20, a21, a22, a23),
    (a30, a31, a32, a33)
    ) =
    Mat4Elem a00 a01 a02 a03 a10 a11 a12 a13 a20 a21 a22 a23 a30 a31 a32 a33

instance Semigroup (Mat4Elem Expr) where
  l <> r = mat4ToElem (m4Mul (mat4ElemToMat4 r) (mat4ElemToMat4 l))

instance Monoid (Mat4Elem Expr) where
  mempty = mat4ToElem m4Eye

-- | Fully parallel finite-horizon LQR solver & closed-loop rollout in one
-- compiled kernel:
--
-- 1. Backward Riccati 'assocScan' over @T = 256@ steps computes all @P_1..P_T@
--    and @P_0@ in @O(log T)@ depth.
-- 2. Parallel 'forIx' extracts all feedback gains @K_t@ and closed-loop
--    transition matrices @M_t = A - B K_t@.
-- 3. Forward 'assocScan' over @M_t@ computes all cumulative transitions,
--    states @x_t@, controls @u_t = -K_t x_t@, and exact Bellman vs rollout costs.
lqrParallelSolveKernel ::
  MatrixTab StateDim StateDim (Expr Double) ->
  MatrixTab StateDim 1 (Expr Double) ->
  MatrixTab StateDim StateDim (Expr Double) ->
  VectorTab 1 (Expr Double) ->
  VectorTab StateDim (Expr Double) ->
  Tab LQRParOut (Expr Double)
lqrParallelSolveKernel aMat bMat qMat rVec x0Tab =
  let a4 :: Mat4
      a4 =
        ( (aMat ! IxPair (IxConst 0) (IxConst 0), aMat ! IxPair (IxConst 0) (IxConst 1), aMat ! IxPair (IxConst 0) (IxConst 2), aMat ! IxPair (IxConst 0) (IxConst 3)),
          (aMat ! IxPair (IxConst 1) (IxConst 0), aMat ! IxPair (IxConst 1) (IxConst 1), aMat ! IxPair (IxConst 1) (IxConst 2), aMat ! IxPair (IxConst 1) (IxConst 3)),
          (aMat ! IxPair (IxConst 2) (IxConst 0), aMat ! IxPair (IxConst 2) (IxConst 1), aMat ! IxPair (IxConst 2) (IxConst 2), aMat ! IxPair (IxConst 2) (IxConst 3)),
          (aMat ! IxPair (IxConst 3) (IxConst 0), aMat ! IxPair (IxConst 3) (IxConst 1), aMat ! IxPair (IxConst 3) (IxConst 2), aMat ! IxPair (IxConst 3) (IxConst 3))
        )
      b0 = bMat ! IxPair (IxConst 0) (IxConst 0)
      b1 = bMat ! IxPair (IxConst 1) (IxConst 0)
      b2 = bMat ! IxPair (IxConst 2) (IxConst 0)
      b3 = bMat ! IxPair (IxConst 3) (IxConst 0)
      bVec = (b0, b1, b2, b3)
      rVal = rVec ! IxConst 0
      invR = 1.0 / rVal
      cStep :: Sym4
      cStep =
        ( b0 * b0 * invR,
          b0 * b1 * invR,
          b0 * b2 * invR,
          b0 * b3 * invR,
          b1 * b1 * invR,
          b1 * b2 * invR,
          b1 * b3 * invR,
          b2 * b2 * invR,
          b2 * b3 * invR,
          b3 * b3 * invR
        )
      qSym :: Sym4
      qSym =
        ( qMat ! IxPair (IxConst 0) (IxConst 0),
          qMat ! IxPair (IxConst 0) (IxConst 1),
          qMat ! IxPair (IxConst 0) (IxConst 2),
          qMat ! IxPair (IxConst 0) (IxConst 3),
          qMat ! IxPair (IxConst 1) (IxConst 1),
          qMat ! IxPair (IxConst 1) (IxConst 2),
          qMat ! IxPair (IxConst 1) (IxConst 3),
          qMat ! IxPair (IxConst 2) (IxConst 2),
          qMat ! IxPair (IxConst 2) (IxConst 3),
          qMat ! IxPair (IxConst 3) (IxConst 3)
        )
      q4 = m4FromSym qSym
      x0 = (x0Tab ! IxConst 0, x0Tab ! IxConst 1, x0Tab ! IxConst 2, x0Tab ! IxConst 3)
      m4Zero =
        ( (0.0, 0.0, 0.0, 0.0),
          (0.0, 0.0, 0.0, 0.0),
          (0.0, 0.0, 0.0, 0.0),
          (0.0, 0.0, 0.0, 0.0)
        )
      selectV4 cond (xA, xB, xC, xD) (yA, yB, yC, yD) =
        (select cond xA yA, select cond xB yB, select cond xC yC, select cond xD yD)
      selectM4 cond (r0, r1, r2, r3) (s0, s1, s2, s3) =
        (selectV4 cond r0 s0, selectV4 cond r1 s1, selectV4 cond r2 s2, selectV4 cond r3 s3)
      selectSym4 cond (a0, a1, a2, a3, a4', a5, a6, a7, a8, a9) (c0, c1, c2, c3, c4, c5, c6, c7, c8, c9) =
        ( select cond a0 c0,
          select cond a1 c1,
          select cond a2 c2,
          select cond a3 c3,
          select cond a4' c4,
          select cond a5 c5,
          select cond a6 c6,
          select cond a7 c7,
          select cond a8 c8,
          select cond a9 c9
        )
      stepElem = lqrPack a4 cStep qSym
      backElems =
        forIx @StepIx $ \s ->
          let isTerm = ixOrd s .== 0
           in lqrPack (selectM4 isTerm m4Zero a4) (selectSym4 isTerm sym4Zero cStep) qSym
      -- 1. Parallel backward Riccati scan: scanned[s] has J = P_{T - s}
      scanned = assocScan backElems
      -- P_0 = J(scanned[T-1] <> stepElem)
      (_, _, p0Sym) = lqrUnpack ((scanned ! IxConst 255) <> stepElem)
      p0Mat = m4FromSym p0Sym
      bellmanCost = dot4 x0 (m4Vec p0Mat x0)
      -- 2. Parallel gain extraction K_t = (R + B^T P_{t+1} B)^{-1} (P_{t+1} B)^T A
      aT = m4Transpose a4
      gainAtStep t =
        let (_, _, pNextSym) = lqrUnpack (scanned ! IxOrd (255 - ixOrd t))
            pNext = m4FromSym pNextSym
            pb = m4Vec pNext bVec
            sDen = rVal + dot4 bVec pb
            (k0, k1, k2, k3) = m4Vec aT pb
            invS = 1.0 / sDen
         in (k0 * invS, k1 * invS, k2 * invS, k3 * invS)
      gainsTab =
        forIx @(IxProd StepIx StIx) $ \(IxPair t j) ->
          let (k0, k1, k2, k3) = gainAtStep t
              jo = ixOrd j
           in select (jo .== 0) k0 (select (jo .== 1) k1 (select (jo .== 2) k2 k3))
      -- Closed-loop transition matrices M_t = A - B K_t
      clMats =
        forIx @StepIx $ \t ->
          let k0 = gainsTab ! IxPair t (IxConst 0)
              k1 = gainsTab ! IxPair t (IxConst 1)
              k2 = gainsTab ! IxPair t (IxConst 2)
              k3 = gainsTab ! IxPair t (IxConst 3)
              ((a00, a01, a02, a03), (a10, a11, a12, a13), (a20, a21, a22, a23), (a30, a31, a32, a33)) = a4
           in mat4ToElem
                ( (a00 - b0 * k0, a01 - b0 * k1, a02 - b0 * k2, a03 - b0 * k3),
                  (a10 - b1 * k0, a11 - b1 * k1, a12 - b1 * k2, a13 - b1 * k3),
                  (a20 - b2 * k0, a21 - b2 * k1, a22 - b2 * k2, a23 - b2 * k3),
                  (a30 - b3 * k0, a31 - b3 * k1, a32 - b3 * k2, a33 - b3 * k3)
                )
      -- 3. Parallel forward closed-loop rollout: cumM[t] = M_t ... M_0
      cumM = assocScan clMats
      stateAt t =
        let isZero = ixOrd t .== 0
            prevM = mat4ElemToMat4 (cumM ! IxOrd (select isZero 0 (ixOrd t - 1)))
            xProp = m4Vec prevM x0
         in selectV4 isZero x0 xProp
      trajTab =
        forIx @(IxProd StepIx (IxFin 5)) $ \(IxPair t c) ->
          let xt@(xA, xB, xC, xD) = stateAt t
              kt =
                ( gainsTab ! IxPair t (IxConst 0),
                  gainsTab ! IxPair t (IxConst 1),
                  gainsTab ! IxPair t (IxConst 2),
                  gainsTab ! IxPair t (IxConst 3)
                )
              ut = negate (dot4 kt xt)
              co = ixOrd c
           in select (co .== 0) xA (select (co .== 1) xB (select (co .== 2) xC (select (co .== 3) xD ut)))
      xTerm@(xT0, xT1, xT2, xT3) = m4Vec (mat4ElemToMat4 (cumM ! IxConst 255)) x0
      stageCosts =
        sumIx @StepIx $ \t ->
          let xt =
                ( trajTab ! IxPair t (IxConst 0),
                  trajTab ! IxPair t (IxConst 1),
                  trajTab ! IxPair t (IxConst 2),
                  trajTab ! IxPair t (IxConst 3)
                )
              ut = trajTab ! IxPair t (IxConst 4)
           in dot4 xt (m4Vec q4 xt) + rVal * ut * ut
      rolloutCost = stageCosts + dot4 xTerm (m4Vec q4 xTerm)
      summaryTab = tabFromList @(IxFin 6) [xT0, xT1, xT2, xT3, bellmanCost, rolloutCost]
   in concatTab trajTab summaryTab

-- | Pure single backward Riccati backup @(P_{t+1} -> (P_t, K_t))@ using
-- 'choleskySolveMat' for exact @(R + B^T P B)^{-1} B^T P A@.
riccatiBackupPure ::
  MatrixTab StateDim StateDim (Expr Double) ->
  MatrixTab StateDim 1 (Expr Double) ->
  MatrixTab StateDim StateDim (Expr Double) ->
  MatrixTab 1 1 (Expr Double) ->
  MatrixTab StateDim StateDim (Expr Double) ->
  (MatrixTab StateDim StateDim (Expr Double), MatrixTab 1 StateDim (Expr Double))
riccatiBackupPure aMat bMat qMat rMat pNext =
  let aT = transposeTab aMat
      bT = transposeTab bMat
      pa = matmul pNext aMat -- [4, 4]
      pb = matmul pNext bMat -- [4, 1]
      atpa = matmul aT pa -- [4, 4]
      btpb = matmul bT pb -- [1, 1]
      btpa = matmul bT pa -- [1, 4]
      sMat = forIx @(IxProd CtrlIx CtrlIx) (\ij -> (rMat ! ij) + (btpb ! ij))
      kMat = choleskySolveMat sMat btpa -- [1, 4]
      gainTerm = matmul (transposeTab btpa) kMat -- [4, 4]
      pCur =
        forIx @(IxProd StIx StIx) $ \(IxPair i j) ->
          (qMat ! IxPair i j) + (atpa ! IxPair i j) - (gainTerm ! IxPair i j)
      -- Symmetrize P_cur for machine-precision symmetry over 60 steps
      pSym =
        forIx @(IxProd StIx StIx) $ \(IxPair i j) ->
          0.5 * ((pCur ! IxPair i j) + (pCur ! IxPair j i))
   in (pSym, kMat)

-- | Step adapter for 'runIterateWithCtx' over @T = 60@ backward Riccati steps.
riccatiStepKernel ::
  Expr Int64 ->
  Tab RicCtx (Expr Double) ->
  Tab RicState (Expr Double) ->
  Tab (IxSum RicState RicDiag) (Expr Double)
riccatiStepKernel _ ctx pNext =
  let aMat = forIx @(IxProd StIx StIx) (\(IxPair (IxOrd r) (IxOrd c)) -> ctx ! IxOrd (4 * r + c))
      bMat = forIx @(IxProd StIx CtrlIx) (\(IxPair (IxOrd r) _) -> ctx ! IxOrd (16 + r))
      qMat = forIx @(IxProd StIx StIx) (\(IxPair (IxOrd r) (IxOrd c)) -> ctx ! IxOrd (20 + 4 * r + c))
      rMat = forIx @(IxProd CtrlIx CtrlIx) (\_ -> ctx ! IxConst 36)
      (pCur, kMat) = riccatiBackupPure aMat bMat qMat rMat pNext
      kVec = forIx @StIx (\j -> kMat ! IxPair (IxConst 0) j)
   in concatTab pCur kVec

-- | Structured HKD LQR cost weights @(q_pos, q_theta, r_ctrl)@.
data LQRCostWeights (f :: K.Type -> K.Type) = LQRCostWeights
  { lqrWPos :: !(f (Expr Double)),
    lqrWTheta :: !(f (Expr Double)),
    lqrWCtrl :: !(f (Expr Double))
  }
  deriving stock (Generic)

instance FFunctor LQRCostWeights where ffmap = ffmapDefault

instance FFoldable LQRCostWeights where ffoldMap = ffoldMapDefault

instance FTraversable LQRCostWeights where ftraverse = gftraverse

instance FZip LQRCostWeights where fzipWith = gfzipWith

lqrWeightsTemplate :: LQRCostWeights ADVal
lqrWeightsTemplate = LQRCostWeights (ADExpr 0.0) (ADExpr 0.0) (ADExpr 0.0)

-- | Differentiable 6-step finite-horizon LQR optimal value @x_0^T P_0(w) x_0@
-- w.r.t. structured 'LQRCostWeights' via a compiled 'runTensorST' + 'forST_'
-- Riccati loop (1 forward + 1 reverse loop, zero Haskell-level unrolling).
diffLQRValue6 ::
  MatrixTab StateDim StateDim (Expr Double) ->
  MatrixTab StateDim 1 (Expr Double) ->
  VectorTab StateDim (Expr Double) ->
  LQRCostWeights ADVal ->
  Expr Double
diffLQRValue6 aMat bMat x0 (LQRCostWeights (ADExpr qPos) (ADExpr qTh) (ADExpr rVal)) =
  let qMat =
        letTab $
          forIx @(IxProd StIx StIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
            select
              (r .== c)
              (select (r .== 0) qPos (select (r .== 2) qTh 0.5))
              0.0
      p0 :: MatrixTab StateDim StateDim (Expr Double)
      p0 = runTensorST $ do
        pM <- newMTab qMat
        paM <- newMTab (forIx @(IxProd StIx StIx) (\_ -> (0.0 :: Expr Double)))
        pbM <- newMTab (forIx @StIx (\_ -> (0.0 :: Expr Double)))
        btpaM <- newMTab (forIx @StIx (\_ -> (0.0 :: Expr Double)))
        pCurM <- newMTab (forIx @(IxProd StIx StIx) (\_ -> (0.0 :: Expr Double)))
        sRef <- newTRef (0.0 :: Expr Double)
        forST_ @(IxFin 6) $ \_ -> do
          forST_ @(IxProd StIx StIx) $ \(IxPair i j) ->
            writeMTab paM (IxPair i j) (sumIx @StIx (\k -> (liveMTab pM ! IxPair i k) * (aMat ! IxPair k j)))
          forST_ @StIx $ \i ->
            writeMTab pbM i (sumIx @StIx (\k -> (liveMTab pM ! IxPair i k) * (bMat ! IxPair k (IxConst 0))))
          writeTRef sRef (rVal + sumIx @StIx (\i -> (bMat ! IxPair i (IxConst 0)) * (liveMTab pbM ! i)))
          forST_ @StIx $ \j ->
            writeMTab btpaM j (sumIx @StIx (\i -> (bMat ! IxPair i (IxConst 0)) * (liveMTab paM ! IxPair i j)))
          forST_ @(IxProd StIx StIx) $ \(IxPair i j) -> do
            let atpaIJ = sumIx @StIx (\k -> (aMat ! IxPair k i) * (liveMTab paM ! IxPair k j))
                gainIJ = (liveMTab btpaM ! i) * (liveMTab btpaM ! j) / peekTRef sRef
            writeMTab pCurM (IxPair i j) ((qMat ! IxPair i j) + atpaIJ - gainIJ)
          forST_ @(IxProd StIx StIx) $ \(IxPair i j) ->
            writeMTab pM (IxPair i j) (0.5 * ((liveMTab pCurM ! IxPair i j) + (liveMTab pCurM ! IxPair j i)))
        freezeMTab pM
   in dot x0 (matvec p0 x0)

runLQRControl :: CommonOpts -> LQRConfig -> IO LQRResult
runLQRControl opts cfg = do
  bCfg <- mkCBuildConfig opts
  let (aMat, bMat) = cartPoleMatrices (lqrDt cfg)
      qDiag = [lqrQPos cfg, 0.5, lqrQTheta cfg, 0.5]
      qMat = VS.fromList [if r == c then qDiag !! r else 0.0 | r <- [0 .. 3], c <- [0 .. 3]]
      rVec = VS.singleton (lqrRCtrl cfg)
      x0 = VS.fromList [0.25, 0.0, 0.22, 0.0 :: Double]
      wVec = VS.fromList [lqrQPos cfg, lqrQTheta cfg, lqrRCtrl cfg]

  -- 1, 2 & 3. Parallel backward Riccati scan + forward closed-loop rollout +
  -- AD cost-weight sensitivity in ONE fused multi-output call.
  parOut :&: adGrad <-
    runTensorMultiWith
      opts
      bCfg
      emptyDimEnv
      ( \a b q r x (w :: VectorTab 3 (Expr Double)) ->
          lqrParallelSolveKernel a b q r x
            :&: adPackVec @3 (grad (diffLQRValue6 a b x) (adUnpackVec lqrWeightsTemplate w))
      )
      aMat
      bMat
      qMat
      rVec
      x0
      wVec

  let sumBase = 256 * 5
      xTerm = [parOut VS.! (sumBase + i) | i <- [0 .. 3]]
      bellmanCost = parOut VS.! (sumBase + 4)
      rolloutCost = parOut VS.! (sumBase + 5)
      traj =
        [ ( t,
            parOut VS.! (5 * t),
            parOut VS.! (5 * t + 1),
            parOut VS.! (5 * t + 2),
            parOut VS.! (5 * t + 3),
            parOut VS.! (5 * t + 4)
          )
          | t <- [0 .. 255]
        ]
          ++ [(256, xTerm !! 0, xTerm !! 1, xTerm !! 2, xTerm !! 3, 0.0)]
      bellmanErr = abs (bellmanCost - rolloutCost)
      initNorm = sqrt (VS.sum (VS.map (\v -> v * v) x0))
      termNorm = sqrt (sum [v * v | v <- xTerm])

  -- Verify AD sensitivity of 6-step Bellman value w.r.t. [qPos, qTheta, rCtrl] vs independent pure-Haskell FD
  let evalV6Pure :: VS.Vector Double -> Double
      evalV6Pure w =
        let qPos = w VS.! 0
            qTh = w VS.! 1
            rScalar = w VS.! 2
            qD = [qPos, 0.5, qTh, 0.5]
            q0 = [[if r == c then qD !! r else 0.0 | c <- [0 .. 3]] | r <- [0 .. 3]]
            aL = [[aMat VS.! (4 * r + c) | c <- [0 .. 3]] | r <- [0 .. 3]]
            bL = [bMat VS.! r | r <- [0 .. 3]]
            stepP :: [[Double]] -> [[Double]]
            stepP p =
              let pa = [[sum [p !! r !! k * aL !! k !! c | k <- [0 .. 3]] | c <- [0 .. 3]] | r <- [0 .. 3]]
                  pb = [sum [p !! r !! k * bL !! k | k <- [0 .. 3]] | r <- [0 .. 3]]
                  sVal = rScalar + sum (zipWith (*) bL pb)
                  kRow = [sum [bL !! r * pa !! r !! c | r <- [0 .. 3]] / sVal | c <- [0 .. 3]]
                  atpa = [[sum [aL !! k !! r * pa !! k !! c | k <- [0 .. 3]] | c <- [0 .. 3]] | r <- [0 .. 3]]
                  atpbk = [[(sum [aL !! k !! r * pb !! k | k <- [0 .. 3]]) * (kRow !! c) | c <- [0 .. 3]] | r <- [0 .. 3]]
               in [[(q0 !! r !! c) + (atpa !! r !! c) - (atpbk !! r !! c) | c <- [0 .. 3]] | r <- [0 .. 3]]
            p0Pure = foldl' (\p _ -> stepP p) q0 [1 :: Int .. 6]
            xL = VS.toList x0
         in sum [(xL !! r) * (p0Pure !! r !! c) * (xL !! c) | r <- [0 .. 3], c <- [0 .. 3]]
      eps = 1.0e-6
      fdVals =
        [ let fp = evalV6Pure (wVec VS.// [(k, wVec VS.! k + eps)])
              fm = evalV6Pure (wVec VS.// [(k, wVec VS.! k - eps)])
           in (fp - fm) / (2.0 * eps)
          | k <- [0 .. 2]
        ]
      fdGrad = VS.fromList fdVals
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)

  pure
    LQRResult
      { lrBellmanCost = bellmanCost,
        lrRolloutCost = rolloutCost,
        lrBellmanRolloutErr = bellmanErr,
        lrInitialNorm = initNorm,
        lrTerminalNorm = termNorm,
        lrAdGradErr = adErr,
        lrTrajectory = traj
      }

runWith :: CommonOpts -> LQRConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runLQRControl opts cfg
  writeCSV
    (outDir </> "lqr_trajectory.csv")
    ["step", "x", "x_dot", "theta", "theta_dot", "u"]
    [[fromIntegral t, x, xd, th, thd, u] | (t, x, xd, th, thd, u) <- lrTrajectory res]
  writeLineSVGWith
    (outDir </> "lqr_trajectory.svg")
    (defaultPlotConfig {plotTitle = "Finite-Horizon LQR Cart-Pole Stabilization", plotXLabel = "Time Step", plotYLabel = "State"})
    [ ("Cart Position x", "#1f77b4", [(fromIntegral t, x) | (t, x, _, _, _, _) <- lrTrajectory res]),
      ("Pole Angle theta", "#d62728", [(fromIntegral t, th) | (t, _, _, th, _, _) <- lrTrajectory res])
    ]
  putStrLn "=== Janus Example: Finite-Horizon Cart-Pole LQR Control (Riccati + choleskySolveMat + AD) ==="
  printf "bellman_value_x0TP0x0 = %.8f\n" (lrBellmanCost res)
  printf "rollout_total_cost = %.8f\n" (lrRolloutCost res)
  printf "bellman_vs_rollout_err = %.3e\n" (lrBellmanRolloutErr res)
  printf "initial_state_norm = %.6f\n" (lrInitialNorm res)
  printf "terminal_state_norm = %.6e\n" (lrTerminalNorm res)
  printf "ad_cost_weight_grad_rel_err = %.3e\n" (lrAdGradErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultLQRConfig
