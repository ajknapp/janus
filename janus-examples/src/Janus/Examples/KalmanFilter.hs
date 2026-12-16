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

-- | Multi-Dimensional Discrete-Time Linear-Gaussian Kalman Filter &
-- Differentiable Innovation Log-Likelihood in @Janus.Tensor@.
--
-- Tracks a 2D maneuvering target with 4D state @[px, py, vx, vy]@ from noisy
-- 2D radar position observations @[px, py]@ over @T = 256@ time steps:
--
-- 1. __Parallel-in-Time Associative Scan Kalman Filter ('assocScan')__:
--    implements the Särkkä & García-Fernández (2021) exact associative
--    filtering monoid ('Kalman2DElem') over the decoupled X @(px, vx)@ and Y
--    @(py, vy)@ radar axes in @O(log T)@ parallel depth (2-pass Argobots scan
--    on CPU at @T = 256@, multi-block Kogge-Stone scan on CUDA), followed by
--    parallel 'forIx' + 'sumIx' exact marginal innovation log-likelihood.
-- 2. __Exact Joseph-Form Kalman Step ('choleskySolveMat', 'matmul',
--    'logdetAndInvQuadForm')__: retained for 'kalmanStep' and exact AD
--    verification.
-- 3. __AD Through Kalman Innovation Log-Likelihood__: differentiates the
--    exact multi-step marginal innovation log-likelihood w.r.t. the structured
--    'FTraversable' HKD record 'KalmanNoiseParams' @(knpLogQStd, knpLogRStd)@
--    through 'choleskySolveMat' and 'logdetAndInvQuadForm', verified against
--    central finite differences.
module Janus.Examples.KalmanFilter
  ( NSteps,
    StateDim,
    ObsDim,
    KalmanNoiseParams (..),
    kalmanNoiseTemplate,
    KalmanConfig (..),
    defaultKalmanConfig,
    KalmanResult (..),
    kalmanStep,
    kalmanParallelFilter,
    kalmanNegLogLik4,
    runKalmanFilter,
    runWith,
    run,
  )
where

import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import qualified Data.Kind as K
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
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
    IxExpr (IxConst, IxOrd, IxPair, IxUnit),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    JanusStruct,
    MatrixTab,
    Tab,
    VectorTab,
    assocScan,
    choleskySolveMat,
    concatTab,
    emptyDimEnv,
    eyeTab,
    forIx,
    forST_,
    freezeMTab,
    ixOrd,
    letTab,
    lit,
    liveMTab,
    logdetAndInvQuadForm,
    matmul,
    matvec,
    modifyTRef,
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
    (.&&),
    (.<),
    (.==),
    (.||),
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
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NSteps = 256

type StateDim = 4

type ObsDim = 2

type StepIx = IxFin NSteps

type StIx = IxFin StateDim

type ObsIx = IxFin ObsDim

-- Packed Kalman state: 4 (mean) + 16 (4x4 covariance) + 1 (cumulative neg log-lik) = 21
type KFState = IxFin 21

-- Context: observations [256, 2] packed as 512 + 3 scalars (dt, q, r) = 515
type KFCtx = IxFin 515

-- Diagnostics per step: [px_hat, py_hat, vx_hat, vy_hat, step_nll]
type KFDiag = IxFin 5

-- Parallel scan output: [NSteps, 2] estimated positions + [1] total NLL
type KFParOut = IxSum (IxProd StepIx ObsIx) (IxFin 1)

data KalmanConfig = KalmanConfig
  { kfDt :: !Double,
    kfProcessStd :: !Double,
    kfObsStd :: !Double
  }
  deriving (Eq, Show)

defaultKalmanConfig :: KalmanConfig
defaultKalmanConfig =
  KalmanConfig
    { kfDt = 0.25,
      kfProcessStd = 0.12,
      kfObsStd = 0.55
    }

data KalmanResult = KalmanResult
  { krObsRMSE :: !Double,
    krFilteredRMSE :: !Double,
    krTotalNegLogLik :: !Double,
    krAdGrad :: !(VS.Vector Double),
    krAdGradErr :: !Double,
    krTruePos :: ![(Double, Double)],
    krObsPos :: ![(Double, Double)],
    krEstPos :: ![(Double, Double)]
  }
  deriving (Eq, Show)

generateRadarTrack :: Word64 -> KalmanConfig -> ([(Double, Double)], [(Double, Double)], VS.Vector Double)
generateRadarTrack seed cfg =
  let n = 256 :: Int
      dt = kfDt cfg
      q = kfProcessStd cfg
      r = kfObsStd cfg
      g0 = mkSMGen seed
      sampleN 0 g acc = (VS.fromList (reverse acc), g)
      sampleN k g acc =
        let (u1Raw, gA) = nextDouble g
            (u2, gB) = nextDouble gA
            u1 = max 1.0e-12 u1Raw
            z = sqrt (-2.0 * log u1) * cos (2.0 * pi * u2)
         in sampleN (k - 1) gB (z : acc)
      (procNoise, g1) = sampleN (2 * n) g0 []
      (obsNoise, _) = sampleN (2 * n) g1 []
      stepSim (px, py, vx, vy) k =
        let ax = -0.18 * sin (0.12 * fromIntegral k) + q * (procNoise VS.! (2 * k))
            ay = 0.16 * cos (0.10 * fromIntegral k) + q * (procNoise VS.! (2 * k + 1))
            vx' = vx + dt * ax
            vy' = vy + dt * ay
            px' = px + dt * vx + 0.5 * dt * dt * ax
            py' = py + dt * vy + 0.5 * dt * dt * ay
            ox = px' + r * (obsNoise VS.! (2 * k))
            oy = py' + r * (obsNoise VS.! (2 * k + 1))
         in ((px', py', vx', vy'), ((px', py'), (ox, oy)))
      runLoop _ k accT accO | k >= n = (reverse accT, reverse accO)
      runLoop curSt k accT accO =
        let (st', (tp, op)) = stepSim curSt k
         in runLoop st' (k + 1) (tp : accT) (op : accO)
      (truePts, obsPts) = runLoop (0.0, 0.0, 1.2, 0.6) 0 [] []
      obsFlat = VS.fromList (concatMap (\(x, y) -> [x, y]) obsPts)
   in (truePts, obsPts, obsFlat)

-- | Särkkä & García-Fernández (2021) associative filtering monoid for a 2D
-- constant-velocity axis @(p, v)@:
--
-- * Conditional transition @p(x_out | x_in, Y) = N(A x_in + b, C)@
-- * Likelihood information potential @p(Y | x_in) ∝ exp(-0.5 x_in^T J x_in + eta^T x_in)@
--
-- Symmetric 2x2 matrices @C@ and @J@ are stored in 3 fields each (14 doubles total).
data Kalman2DElem f = Kalman2DElem
  { kfA00 :: !(f Double),
    kfA01 :: !(f Double),
    kfA10 :: !(f Double),
    kfA11 :: !(f Double),
    kfB0 :: !(f Double),
    kfB1 :: !(f Double),
    kfC00 :: !(f Double),
    kfC01 :: !(f Double),
    kfC11 :: !(f Double),
    kfEta0 :: !(f Double),
    kfEta1 :: !(f Double),
    kfJ00 :: !(f Double),
    kfJ01 :: !(f Double),
    kfJ11 :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (Kalman2DElem Identity)

instance JanusStruct Kalman2DElem

instance Semigroup (Kalman2DElem Expr) where
  e1 <> e2 =
    let -- D = I_2 + C_1 J_2
        d00 = 1.0 + kfC00 e1 * kfJ00 e2 + kfC01 e1 * kfJ01 e2
        d01 = kfC00 e1 * kfJ01 e2 + kfC01 e1 * kfJ11 e2
        d10 = kfC01 e1 * kfJ00 e2 + kfC11 e1 * kfJ01 e2
        d11 = 1.0 + kfC01 e1 * kfJ01 e2 + kfC11 e1 * kfJ11 e2
        invDet = 1.0 / (d00 * d11 - d01 * d10)
        -- M = D^{-1}
        m00 = d11 * invDet
        m01 = negate d01 * invDet
        m10 = negate d10 * invDet
        m11 = d00 * invDet
        -- T = A_2 M
        t00 = kfA00 e2 * m00 + kfA01 e2 * m10
        t01 = kfA00 e2 * m01 + kfA01 e2 * m11
        t10 = kfA10 e2 * m00 + kfA11 e2 * m10
        t11 = kfA10 e2 * m01 + kfA11 e2 * m11
        -- A_12 = T A_1
        a00 = t00 * kfA00 e1 + t01 * kfA10 e1
        a01 = t00 * kfA01 e1 + t01 * kfA11 e1
        a10 = t10 * kfA00 e1 + t11 * kfA10 e1
        a11 = t10 * kfA01 e1 + t11 * kfA11 e1
        -- b_12 = T (b_1 + C_1 eta_2) + b_2
        u0 = kfB0 e1 + kfC00 e1 * kfEta0 e2 + kfC01 e1 * kfEta1 e2
        u1 = kfB1 e1 + kfC01 e1 * kfEta0 e2 + kfC11 e1 * kfEta1 e2
        b0 = t00 * u0 + t01 * u1 + kfB0 e2
        b1 = t10 * u0 + t11 * u1 + kfB1 e2
        -- C_12 = (T C_1) A_2^T + C_2 (explicitly symmetrized)
        w00 = t00 * kfC00 e1 + t01 * kfC01 e1
        w01 = t00 * kfC01 e1 + t01 * kfC11 e1
        w10 = t10 * kfC00 e1 + t11 * kfC01 e1
        w11 = t10 * kfC01 e1 + t11 * kfC11 e1
        c00 = w00 * kfA00 e2 + w01 * kfA01 e2 + kfC00 e2
        c01 =
          0.5
            * ( (w00 * kfA10 e2 + w01 * kfA11 e2)
                  + (w10 * kfA00 e2 + w11 * kfA01 e2)
              )
            + kfC01 e2
        c11 = w10 * kfA10 e2 + w11 * kfA11 e2 + kfC11 e2
        -- S = M^T J_2 (symmetric)
        s00 = m00 * kfJ00 e2 + m10 * kfJ01 e2
        s01 = 0.5 * ((m00 * kfJ01 e2 + m10 * kfJ11 e2) + (m01 * kfJ00 e2 + m11 * kfJ01 e2))
        s11 = m01 * kfJ01 e2 + m11 * kfJ11 e2
        -- P = S A_1, J_12 = J_1 + A_1^T P
        p00 = s00 * kfA00 e1 + s01 * kfA10 e1
        p01 = s00 * kfA01 e1 + s01 * kfA11 e1
        p10 = s01 * kfA00 e1 + s11 * kfA10 e1
        p11 = s01 * kfA01 e1 + s11 * kfA11 e1
        j00 = kfJ00 e1 + kfA00 e1 * p00 + kfA10 e1 * p10
        j01 =
          kfJ01 e1
            + 0.5
              * ( (kfA00 e1 * p01 + kfA10 e1 * p11)
                    + (kfA01 e1 * p00 + kfA11 e1 * p10)
                )
        j11 = kfJ11 e1 + kfA01 e1 * p01 + kfA11 e1 * p11
        -- eta_12 = eta_1 + A_1^T M^T (eta_2 - J_2 b_1)
        v0 = kfEta0 e2 - (kfJ00 e2 * kfB0 e1 + kfJ01 e2 * kfB1 e1)
        v1 = kfEta1 e2 - (kfJ01 e2 * kfB0 e1 + kfJ11 e2 * kfB1 e1)
        mv0 = m00 * v0 + m10 * v1
        mv1 = m01 * v0 + m11 * v1
        eta0 = kfEta0 e1 + kfA00 e1 * mv0 + kfA10 e1 * mv1
        eta1 = kfEta1 e1 + kfA01 e1 * mv0 + kfA11 e1 * mv1
     in Kalman2DElem a00 a01 a10 a11 b0 b1 c00 c01 c11 eta0 eta1 j00 j01 j11

instance Monoid (Kalman2DElem Expr) where
  mempty = Kalman2DElem 1.0 0.0 0.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0

-- | Parallel-in-time Kalman filter via 'assocScan' over both decoupled 2D
-- axes @(px, vx)@ and @(py, vy)@ followed by parallel innovation NLL.
-- Takes @params = [dt, qVar, rVar]@ and @obs :: [NSteps, 2]@ and returns
-- @concatTab estPos [totalNLL]@.
kalmanParallelFilter ::
  VectorTab 3 (Expr Double) ->
  MatrixTab NSteps ObsDim (Expr Double) ->
  Tab KFParOut (Expr Double)
kalmanParallelFilter params obs =
  let dt = params ! IxConst 0
      qVar = params ! IxConst 1
      rVar = params ! IxConst 2
      dt2 = dt * dt
      dt3 = 0.5 * dt2 * dt
      dt4 = 0.25 * dt2 * dt2
      q00 = qVar * dt4 + 1.0e-6
      q01 = qVar * dt3
      q11 = qVar * dt2 + 1.0e-6
      rD = rVar + 1.0e-6
      -- Conditional step parameters for t >= 1
      sQ = q00 + rD
      invSQ = 1.0 / sQ
      kQ0 = q00 * invSQ
      kQ1 = q01 * invSQ
      aStep00 = 1.0 - kQ0
      aStep01 = (1.0 - kQ0) * dt
      aStep10 = negate kQ1
      aStep11 = 1.0 - kQ1 * dt
      cStep00 = (1.0 - kQ0) * q00
      cStep01 = (1.0 - kQ0) * q01
      cStep11 = q11 - kQ1 * q01
      jStep00 = invSQ
      jStep01 = dt * invSQ
      jStep11 = dt2 * invSQ
      -- Prior prediction P_{0|-1} for P_0 = 2 * I_2
      pp0_00 = 2.0 + 2.0 * dt2 + q00
      pp0_01 = 2.0 * dt + q01
      pp0_11 = 2.0 + q11
      s0 = pp0_00 + rD
      k0_0 = pp0_00 / s0
      k0_1 = pp0_01 / s0
      c0_00 = (1.0 - k0_0) * pp0_00
      c0_01 = (1.0 - k0_0) * pp0_01
      c0_11 = pp0_11 - k0_1 * pp0_01
      mkAxisElems :: Expr Double -> Expr Double -> IxExpr ObsIx -> Tab StepIx (Kalman2DElem Expr)
      mkAxisElems pInit vInit obsCol =
        let mp0_0 = pInit + dt * vInit
            mp0_1 = vInit
         in forIx @StepIx $ \t ->
              let y = obs ! IxPair t obsCol
                  isFirst = ixOrd t .== 0
                  -- t = 0: absorbed prior + first update -> A = 0, b = m_{0|0}, C = P_{0|0}, eta = 0, J = 0
                  v0 = y - mp0_0
                  b0_0 = mp0_0 + k0_0 * v0
                  b0_1 = mp0_1 + k0_1 * v0
               in Kalman2DElem
                    (select isFirst 0.0 aStep00)
                    (select isFirst 0.0 aStep01)
                    (select isFirst 0.0 aStep10)
                    (select isFirst 0.0 aStep11)
                    (select isFirst b0_0 (kQ0 * y))
                    (select isFirst b0_1 (kQ1 * y))
                    (select isFirst c0_00 cStep00)
                    (select isFirst c0_01 cStep01)
                    (select isFirst c0_11 cStep11)
                    (select isFirst 0.0 (y * invSQ))
                    (select isFirst 0.0 (y * dt * invSQ))
                    (select isFirst 0.0 jStep00)
                    (select isFirst 0.0 jStep01)
                    (select isFirst 0.0 jStep11)
      filtX = assocScan (mkAxisElems 0.0 1.0 (IxConst 0))
      filtY = assocScan (mkAxisElems 0.0 0.5 (IxConst 1))
      axisStepNLL ::
        Expr Double ->
        Expr Double ->
        Tab StepIx (Kalman2DElem Expr) ->
        IxExpr ObsIx ->
        IxExpr StepIx ->
        Expr Double
      axisStepNLL pInit vInit filt obsCol t =
        let isFirst = ixOrd t .== 0
            prevIdx = IxOrd (select isFirst 0 (ixOrd t - 1))
            prevE = filt ! prevIdx
            mPrev0 = select isFirst pInit (kfB0 prevE)
            mPrev1 = select isFirst vInit (kfB1 prevE)
            pPrev00 = select isFirst 2.0 (kfC00 prevE)
            pPrev01 = select isFirst 0.0 (kfC01 prevE)
            pPrev11 = select isFirst 2.0 (kfC11 prevE)
            yPred = mPrev0 + dt * mPrev1
            pPred00 = pPrev00 + 2.0 * dt * pPrev01 + dt2 * pPrev11 + q00
            innov = (obs ! IxPair t obsCol) - yPred
            sVal = pPred00 + rD
         in 0.5 * (innov * innov / sVal + log sVal + lit (log (2.0 * pi)))
      totalNLL =
        sumIx @StepIx $ \t ->
          axisStepNLL 0.0 1.0 filtX (IxConst 0) t
            + axisStepNLL 0.0 0.5 filtY (IxConst 1) t
      estPos =
        forIx @(IxProd StepIx ObsIx) $ \(IxPair t c) ->
          select (ixOrd c .== 0) (kfB0 (filtX ! t)) (kfB0 (filtY ! t))
   in concatTab estPos (forIx @(IxFin 1) (\_ -> totalNLL))

-- | Constant-velocity transition matrix @F(dt)@ (4x4).
transitionMatrix :: Expr Double -> MatrixTab StateDim StateDim (Expr Double)
transitionMatrix dt =
  forIx @(IxProd StIx StIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
    select
      (r .== c)
      1.0
      (select ((r .== 0) .&& (c .== 2)) dt (select ((r .== 1) .&& (c .== 3)) dt 0.0))

-- | Measurement matrix @H@ extracting @[px, py]@ from @[px, py, vx, vy]@ (2x4).
obsMatrix :: MatrixTab ObsDim StateDim (Expr Double)
obsMatrix =
  forIx @(IxProd ObsIx StIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
    select (r .== c) 1.0 0.0

-- | Process noise covariance @Q(dt, qVar) = qVar * G G^T@ (4x4) with diagonal jitter.
processCov :: Expr Double -> Expr Double -> MatrixTab StateDim StateDim (Expr Double)
processCov dt qVar =
  let dt2 = dt * dt
      dt3 = 0.5 * dt2 * dt
      dt4 = 0.25 * dt2 * dt2
   in forIx @(IxProd StIx StIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
        select
          (r .== c)
          (select (r .< 2) (qVar * dt4 + 1.0e-6) (qVar * dt2 + 1.0e-6))
          ( select
              ( ((r .== 0) .&& (c .== 2))
                  .|| ((r .== 2) .&& (c .== 0))
                  .|| ((r .== 1) .&& (c .== 3))
                  .|| ((r .== 3) .&& (c .== 1))
              )
              (qVar * dt3)
              0.0
          )

-- | Pure single-step Kalman predict + Joseph-form update returning
-- @(xNext, pNext, stepNLL)@.
kalmanStepPure ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  VectorTab StateDim (Expr Double) ->
  MatrixTab StateDim StateDim (Expr Double) ->
  VectorTab ObsDim (Expr Double) ->
  (VectorTab StateDim (Expr Double), MatrixTab StateDim StateDim (Expr Double), Expr Double)
kalmanStepPure dt qVar rVar xPrev pPrev yObs =
  let fMat = transitionMatrix dt
      hMat = obsMatrix
      hT = transposeTab hMat
      qMat = processCov dt qVar
      rMat = forIx @(IxProd ObsIx ObsIx) (\(IxPair (IxOrd r) (IxOrd c)) -> select (r .== c) (rVar + 1.0e-6) 0.0)
      -- Predict
      xPred = matvec fMat xPrev
      pPred =
        let fp = matmul fMat pPrev
            fpft = matmul fp (transposeTab fMat)
         in forIx @(IxProd StIx StIx) (\ij -> (fpft ! ij) + (qMat ! ij))
      -- Innovation
      yPred = matvec hMat xPred
      innov = forIx @ObsIx (\i -> (yObs ! i) - (yPred ! i))
      phT = matmul pPred hT -- [4, 2]
      hpht = matmul hMat phT -- [2, 2]
      sMat = forIx @(IxProd ObsIx ObsIx) (\ij -> (hpht ! ij) + (rMat ! ij))
      -- Exact innovation negative log-likelihood via fused logdetAndInvQuadForm
      (ldS, quadS) = logdetAndInvQuadForm sMat innov
      stepNLL = 0.5 * (quadS + ldS + lit (2.0 * log (2.0 * pi)))
      -- Exact Kalman gain K = P H^T S^{-1} = (S^{-1} (H P))^T via choleskySolveMat
      kT = choleskySolveMat sMat (transposeTab phT) -- [2, 4]
      kMat = transposeTab kT -- [4, 2]
      kx = matvec kMat innov
      xUpd = forIx @StIx (\i -> (xPred ! i) + (kx ! i))
      -- Joseph-form symmetric covariance update: P = (I - KH) P (I - KH)^T + K R K^T
      kh = matmul kMat hMat
      eye4 = eyeTab @StIx @Double
      ikh = forIx @(IxProd StIx StIx) (\ij -> (eye4 ! ij) - (kh ! ij))
      term1 = matmul (matmul ikh pPred) (transposeTab ikh)
      term2 = matmul (matmul kMat rMat) kT
      pUpd = forIx @(IxProd StIx StIx) (\ij -> (term1 ! ij) + (term2 ! ij))
   in (xUpd, pUpd, stepNLL)

-- | Step adapter for 'runIterateWithCtx' over @T = 256@ observations.
kalmanStep ::
  Expr Int64 ->
  Tab KFCtx (Expr Double) ->
  Tab KFState (Expr Double) ->
  Tab (IxSum KFState KFDiag) (Expr Double)
kalmanStep t ctx st =
  let dt = ctx ! IxConst 512
      qVar = ctx ! IxConst 513
      rVar = ctx ! IxConst 514
      yObs =
        forIx @ObsIx $ \(IxOrd c) ->
          ctx ! IxOrd (2 * t + c)
      xPrev = forIx @StIx (\(IxOrd i) -> st ! IxOrd i)
      pPrev = forIx @(IxProd StIx StIx) (\(IxPair (IxOrd r) (IxOrd c)) -> st ! IxOrd (4 + 4 * r + c))
      cumNLL = st ! IxConst 20
      (xUpd, pUpd, stepNLL) = kalmanStepPure dt qVar rVar xPrev pPrev yObs
      nextSt =
        forIx @KFState $ \(IxOrd idx) ->
          select
            (idx .< 4)
            (xUpd ! IxOrd idx)
            ( select
                (idx .< 20)
                ( let pIdx = idx - 4
                      r = pIdx `quotExpr` 4
                      c = pIdx - 4 * r
                   in pUpd ! IxPair (IxOrd r) (IxOrd c)
                )
                (cumNLL + stepNLL)
            )
      diag =
        tabFromList @KFDiag
          [ xUpd ! IxConst 0,
            xUpd ! IxConst 1,
            xUpd ! IxConst 2,
            xUpd ! IxConst 3,
            stepNLL
          ]
   in concatTab nextSt diag
  where
    quotExpr a b = select (a .< b) 0 (select (a .< 2 * b) 1 (select (a .< 3 * b) 2 3))

-- | Structured HKD Kalman noise log-standard-deviations @(log q_std, log r_std)@.
data KalmanNoiseParams (f :: K.Type -> K.Type) = KalmanNoiseParams
  { knpLogQStd :: !(f (Expr Double)),
    knpLogRStd :: !(f (Expr Double))
  }
  deriving stock (Generic)

instance FFunctor KalmanNoiseParams where ffmap = ffmapDefault

instance FFoldable KalmanNoiseParams where ffoldMap = ffoldMapDefault

instance FTraversable KalmanNoiseParams where ftraverse = gftraverse

instance FZip KalmanNoiseParams where fzipWith = gfzipWith

kalmanNoiseTemplate :: KalmanNoiseParams ADVal
kalmanNoiseTemplate = KalmanNoiseParams (ADExpr 0.0) (ADExpr 0.0)

-- | Differentiable 4-step Kalman innovation negative log-likelihood w.r.t.
-- structured 'KalmanNoiseParams' via a compiled 'runTensorST' + 'forST_'
-- Joseph-form filter loop (1 forward + 1 reverse loop, zero unrolling).
kalmanNegLogLik4 ::
  Expr Double ->
  MatrixTab 4 ObsDim (Expr Double) ->
  KalmanNoiseParams ADVal ->
  Expr Double
kalmanNegLogLik4 dt obs4 (KalmanNoiseParams (ADExpr logQStd) (ADExpr logRStd)) =
  let qStd = exp logQStd
      rStd = exp logRStd
      qVar = qStd * qStd
      rVar = rStd * rStd
      fMat = letTab (transitionMatrix dt)
      qMat = letTab (processCov dt qVar)
      rD = rVar + 1.0e-6
      nllTab :: Tab IxUnit (Expr Double)
      nllTab = runTensorST $ do
        xM <- newMTab (forIx @StIx (\_ -> (0.0 :: Expr Double)))
        pM <- newMTab (forIx @(IxProd StIx StIx) (\(IxPair i j) -> select (ixOrd i .== ixOrd j) (2.0 :: Expr Double) 0.0))
        xPredM <- newMTab (forIx @StIx (\_ -> (0.0 :: Expr Double)))
        fpM <- newMTab (forIx @(IxProd StIx StIx) (\_ -> (0.0 :: Expr Double)))
        pPredM <- newMTab (forIx @(IxProd StIx StIx) (\_ -> (0.0 :: Expr Double)))
        kM <- newMTab (forIx @(IxProd StIx ObsIx) (\_ -> (0.0 :: Expr Double)))
        ikhM <- newMTab (forIx @(IxProd StIx StIx) (\_ -> (0.0 :: Expr Double)))
        tmpM <- newMTab (forIx @(IxProd StIx StIx) (\_ -> (0.0 :: Expr Double)))
        nllRef <- newTRef (0.0 :: Expr Double)
        v0Ref <- newTRef (0.0 :: Expr Double)
        v1Ref <- newTRef (0.0 :: Expr Double)
        inv00Ref <- newTRef (0.0 :: Expr Double)
        inv01Ref <- newTRef (0.0 :: Expr Double)
        inv11Ref <- newTRef (0.0 :: Expr Double)
        forST_ @(IxFin 4) $ \stepIx -> do
          forST_ @StIx $ \i ->
            writeMTab xPredM i (sumIx @StIx (\k -> (fMat ! IxPair i k) * (liveMTab xM ! k)))
          forST_ @(IxProd StIx StIx) $ \(IxPair i j) ->
            writeMTab fpM (IxPair i j) (sumIx @StIx (\k -> (fMat ! IxPair i k) * (liveMTab pM ! IxPair k j)))
          forST_ @(IxProd StIx StIx) $ \(IxPair i j) ->
            writeMTab pPredM (IxPair i j) (sumIx @StIx (\k -> (liveMTab fpM ! IxPair i k) * (fMat ! IxPair j k)) + (qMat ! IxPair i j))
          writeTRef v0Ref ((obs4 ! IxPair stepIx (IxConst 0)) - (liveMTab xPredM ! IxConst 0))
          writeTRef v1Ref ((obs4 ! IxPair stepIx (IxConst 1)) - (liveMTab xPredM ! IxConst 1))
          let s00 = (liveMTab pPredM ! IxPair (IxConst 0) (IxConst 0)) + rD
              s01 = liveMTab pPredM ! IxPair (IxConst 0) (IxConst 1)
              s11 = (liveMTab pPredM ! IxPair (IxConst 1) (IxConst 1)) + rD
              detS = s00 * s11 - s01 * s01
          writeTRef inv00Ref (s11 / detS)
          writeTRef inv01Ref (negate s01 / detS)
          writeTRef inv11Ref (s00 / detS)
          let v0 = peekTRef v0Ref
              v1 = peekTRef v1Ref
              i00 = peekTRef inv00Ref
              i01 = peekTRef inv01Ref
              i11 = peekTRef inv11Ref
              quadS = v0 * (i00 * v0 + i01 * v1) + v1 * (i01 * v0 + i11 * v1)
              stepNLL = 0.5 * (quadS + log detS + lit (2.0 * log (2.0 * pi)))
          modifyTRef nllRef (+ stepNLL)
          forST_ @StIx $ \r -> do
            let p0 = liveMTab pPredM ! IxPair r (IxConst 0)
                p1 = liveMTab pPredM ! IxPair r (IxConst 1)
            writeMTab kM (IxPair r (IxConst 0)) (p0 * i00 + p1 * i01)
            writeMTab kM (IxPair r (IxConst 1)) (p0 * i01 + p1 * i11)
            writeMTab xM r ((liveMTab xPredM ! r) + (liveMTab kM ! IxPair r (IxConst 0)) * v0 + (liveMTab kM ! IxPair r (IxConst 1)) * v1)
          forST_ @(IxProd StIx StIx) $ \(IxPair r c) -> do
            let eyeRC = select (ixOrd r .== ixOrd c) (1.0 :: Expr Double) 0.0
                khRC = select (ixOrd c .== 0) (liveMTab kM ! IxPair r (IxConst 0)) (select (ixOrd c .== 1) (liveMTab kM ! IxPair r (IxConst 1)) 0.0)
            writeMTab ikhM (IxPair r c) (eyeRC - khRC)
          forST_ @(IxProd StIx StIx) $ \(IxPair r c) ->
            writeMTab tmpM (IxPair r c) (sumIx @StIx (\k -> (liveMTab ikhM ! IxPair r k) * (liveMTab pPredM ! IxPair k c)))
          forST_ @(IxProd StIx StIx) $ \(IxPair r c) -> do
            let t1 = sumIx @StIx (\k -> (liveMTab tmpM ! IxPair r k) * (liveMTab ikhM ! IxPair c k))
                t2 = rD * ((liveMTab kM ! IxPair r (IxConst 0)) * (liveMTab kM ! IxPair c (IxConst 0)) + (liveMTab kM ! IxPair r (IxConst 1)) * (liveMTab kM ! IxPair c (IxConst 1)))
            writeMTab pM (IxPair r c) (t1 + t2)
        outM <- newMTab (forIx @IxUnit (\_ -> (0.0 :: Expr Double)))
        writeMTab outM IxUnit (peekTRef nllRef)
        freezeMTab outM
   in nllTab ! IxUnit

runKalmanFilter :: CommonOpts -> KalmanConfig -> IO KalmanResult
runKalmanFilter opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (truePts, obsPts, obsFlat) = generateRadarTrack seed cfg
      dt = kfDt cfg
      qVar = kfProcessStd cfg * kfProcessStd cfg
      rVar = kfObsStd cfg * kfObsStd cfg
      paramsVec = VS.fromList [dt, qVar, rVar]

  let obs4 = VS.slice 0 8 obsFlat
      theta = VS.fromList [log (kfProcessStd cfg), log (kfObsStd cfg)]

  -- Run parallel-in-time associative scan Kalman filter + NLL AND 4-step AD
  -- gradient in ONE fused multi-output compiled invocation.
  parOut :&: adGrad <-
    runTensorMultiWith
      opts
      bCfg
      emptyDimEnv
      ( \params obs (p :: VectorTab 2 (Expr Double)) ->
          let obs4Tab = forIx @(IxProd (IxFin 4) ObsIx) (\(IxPair (IxOrd r) c) -> obs ! IxPair (IxOrd r) c)
           in kalmanParallelFilter params obs
                :&: adPackVec @2 (grad (kalmanNegLogLik4 (lit dt) obs4Tab) (adUnpackVec kalmanNoiseTemplate p))
      )
      paramsVec
      obsFlat
      theta

  let estPts = [(parOut VS.! (2 * t), parOut VS.! (2 * t + 1)) | t <- [0 .. 255]]
      totalNLL = parOut VS.! 512
      rmseOf ps =
        sqrt $
          sum [(x1 - x2) ^ (2 :: Int) + (y1 - y2) ^ (2 :: Int) | ((x1, y1), (x2, y2)) <- zip truePts ps]
            / fromIntegral (length truePts)
      obsRMSE = rmseOf obsPts
      fltRMSE = rmseOf estPts

  -- Verify AD gradient of 4-step Kalman innovation log-likelihood vs independent pure-Haskell FD
  let evalNLL4Pure :: VS.Vector Double -> Double
      evalNLL4Pure th =
        let qStd = exp (th VS.! 0)
            rStd = exp (th VS.! 1)
            qV = qStd * qStd
            rV = rStd * rStd
            dt2 = dt * dt
            dt3 = 0.5 * dt2 * dt
            dt4 = 0.25 * dt2 * dt2
            fM =
              [ [1.0, 0.0, dt, 0.0],
                [0.0, 1.0, 0.0, dt],
                [0.0, 0.0, 1.0, 0.0],
                [0.0, 0.0, 0.0, 1.0]
              ]
            qM =
              [ [qV * dt4 + 1.0e-6, 0.0, qV * dt3, 0.0],
                [0.0, qV * dt4 + 1.0e-6, 0.0, qV * dt3],
                [qV * dt3, 0.0, qV * dt2 + 1.0e-6, 0.0],
                [0.0, qV * dt3, 0.0, qV * dt2 + 1.0e-6]
              ]
            rD = rV + 1.0e-6
            mm a b = [[sum [a !! r !! k * b !! k !! c | k <- [0 :: Int .. 3]] | c <- [0 :: Int .. 3]] | r <- [0 :: Int .. 3]]
            tr a = [[a !! r !! c | r <- [0 :: Int .. 3]] | c <- [0 :: Int .. 3]]
            go (4 :: Int) _ _ acc = acc
            go k xCur pCur acc =
              let xPred = [sum (zipWith (*) row xCur) | row <- fM]
                  fpft = mm (mm fM pCur) (tr fM)
                  pPred = zipWith (zipWith (+)) fpft qM
                  y0 = obs4 VS.! (2 * k)
                  y1 = obs4 VS.! (2 * k + 1)
                  v0 = y0 - (xPred !! 0)
                  v1 = y1 - (xPred !! 1)
                  s00 = (pPred !! 0 !! 0) + rD
                  s01 = pPred !! 0 !! 1
                  s11 = (pPred !! 1 !! 1) + rD
                  detS = s00 * s11 - s01 * s01
                  inv00 = s11 / detS
                  inv01 = negate s01 / detS
                  inv11 = s00 / detS
                  quadS = v0 * (inv00 * v0 + inv01 * v1) + v1 * (inv01 * v0 + inv11 * v1)
                  stepNLL = 0.5 * (quadS + log detS + 2.0 * log (2.0 * pi))
                  -- K = P H^T S^{-1}, where (P H^T)_{r,c} = pPred[r][c] for c in {0,1}
                  kM =
                    [ [ (pPred !! r !! 0) * inv00 + (pPred !! r !! 1) * inv01,
                        (pPred !! r !! 0) * inv01 + (pPred !! r !! 1) * inv11
                      ]
                      | r <- [0 .. 3]
                    ]
                  xNext = [xPred !! r + (kM !! r !! 0) * v0 + (kM !! r !! 1) * v1 | r <- [0 .. 3]]
                  ikh =
                    [ [ (if r == c then 1.0 else 0.0) - (if c < 2 then kM !! r !! c else 0.0)
                        | c <- [0 .. 3]
                      ]
                      | r <- [0 .. 3]
                    ]
                  t1 = mm (mm ikh pPred) (tr ikh)
                  t2 = [[rD * ((kM !! r !! 0) * (kM !! c !! 0) + (kM !! r !! 1) * (kM !! c !! 1)) | c <- [0 .. 3]] | r <- [0 .. 3]]
                  pNext = zipWith (zipWith (+)) t1 t2
               in go (k + 1) xNext pNext (acc + stepNLL)
            pInit = [[if r == c then 2.0 else 0.0 | c <- [0 :: Int .. 3]] | r <- [0 :: Int .. 3]]
         in go 0 [0.0, 0.0, 0.0, 0.0] pInit 0.0
      eps = 1.0e-6
      fdVals =
        [ let tp = theta VS.// [(k, theta VS.! k + eps)]
              tm = theta VS.// [(k, theta VS.! k - eps)]
           in (evalNLL4Pure tp - evalNLL4Pure tm) / (2.0 * eps)
          | k <- [0, 1]
        ]
      fdGrad = VS.fromList fdVals
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) adGrad fdGrad)

  pure
    KalmanResult
      { krObsRMSE = obsRMSE,
        krFilteredRMSE = fltRMSE,
        krTotalNegLogLik = totalNLL,
        krAdGrad = adGrad,
        krAdGradErr = adErr,
        krTruePos = truePts,
        krObsPos = obsPts,
        krEstPos = estPts
      }

runWith :: CommonOpts -> KalmanConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runKalmanFilter opts cfg
  writeCSV
    (outDir </> "kalman_trajectory.csv")
    ["step", "true_x", "true_y", "obs_x", "obs_y", "est_x", "est_y"]
    [ [fromIntegral t, tx, ty, ox, oy, ex, ey]
      | (t, ((tx, ty), (ox, oy), (ex, ey))) <- zip [0 :: Int ..] (zip3 (krTruePos res) (krObsPos res) (krEstPos res))
    ]
  writeLineSVGWith
    (outDir </> "kalman_trajectory.svg")
    (defaultPlotConfig {plotTitle = "2D Radar Tracking — 4D Joseph-Form Kalman Filter", plotXLabel = "x", plotYLabel = "y"})
    [ ("True Trajectory", "#2ca02c", krTruePos res),
      ("Filtered Estimate", "#1f77b4", krEstPos res),
      ("Noisy Radar Obs", "#ff7f0e", krObsPos res)
    ]
  putStrLn "=== Janus Example: 4D Linear-Gaussian Kalman Filter (choleskySolveMat + logdetAndInvQuadForm + AD) ==="
  printf "obs_rmse = %.6f\n" (krObsRMSE res)
  printf "filtered_rmse = %.6f\n" (krFilteredRMSE res)
  printf "rmse_ratio = %.4f\n" (krFilteredRMSE res / max 1.0e-12 (krObsRMSE res))
  printf "total_neg_loglik = %.6f\n" (krTotalNegLogLik res)
  printf "ad_grad_rel_err = %.3e\n" (krAdGradErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultKalmanConfig
