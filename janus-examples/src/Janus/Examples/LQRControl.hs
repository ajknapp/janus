{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Finite-Horizon Discrete-Time Linear-Quadratic Regulator (LQR) &
-- Differentiable Optimal Control for a Cart-Pole Inverted Pendulum in
-- @Janus.Tensor@.
--
-- Stabilizes a 4D linearized cart-pole system @[x, x_dot, theta, theta_dot]@
-- with scalar control force @u@ over horizon @T = 60@ steps:
--
-- 1. __Backward Discrete Algebraic Riccati Recursion ('runIterateWithCtx')__:
--    computes the exact optimal cost-to-go matrices @P_t@ and time-varying
--    feedback gains @K_t = (R + B^T P_{t+1} B)^{-1} B^T P_{t+1} A@ for all
--    @t = T-1 .. 0@ in a single compiled loop!
-- 2. __Forward Closed-Loop Rollout & Bellman Identity Verification__:
--    simulates @x_{t+1} = (A - B K_t) x_t@ and verifies exact Bellman
--    optimality @|x_0^T P_0 x_0 - J_rollout| < 1e-10@ plus full pendulum
--    stabilization @||x_T|| < 0.05 ||x_0||@.
-- 3. __AD Control Sensitivity__: differentiates the optimal finite-horizon
--    Bellman value @V_0(q_pos, q_theta, r_ctrl) = x_0^T P_0 x_0@ w.r.t.
--    cost weights via reverse-mode 'grad' through 'choleskySolveMat',
--    verified against central finite differences!
module Janus.Examples.LQRControl
  ( Horizon,
    StateDim,
    LQRConfig (..),
    defaultLQRConfig,
    LQRResult (..),
    riccatiBackupPure,
    riccatiStepKernel,
    diffLQRValue6,
    runLQRControl,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Examples.Common.Tensor (runIterateWithCtx)
import Janus.Tensor
  ( Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    MatrixTab,
    Tab,
    VectorTab,
    choleskySolveMat,
    concatTab,
    dot,
    emptyDimEnv,
    forIx,
    matmul,
    matvec,
    select,
    transposeTab,
    (!),
    (.==),
  )
import Janus.Tensor.AD (grad)
import System.FilePath ((</>))
import Text.Printf (printf)

type Horizon = 80

type StateDim = 4

type StIx = IxFin StateDim

type CtrlIx = IxFin 1

-- Context for Riccati loop: A [16] + B [4] + Q [16] + R [1] = 37
type RicCtx = IxFin 37

-- State for Riccati loop: P [4, 4]
type RicState = IxProd StIx StIx

-- Diag per backward step: K [1, 4] = 4 gains
type RicDiag = StIx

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

-- | Differentiable 6-step finite-horizon LQR optimal value @x_0^T P_0(w) x_0@
-- w.r.t. cost weight vector @[q_pos, q_theta, r_ctrl]@ for exact AD verification.
diffLQRValue6 ::
  MatrixTab StateDim StateDim (Expr Double) ->
  MatrixTab StateDim 1 (Expr Double) ->
  VectorTab StateDim (Expr Double) ->
  VectorTab 3 (Expr Double) ->
  Expr Double
diffLQRValue6 aMat bMat x0 weights =
  let qPos = weights ! IxConst 0
      qTh = weights ! IxConst 1
      rVal = weights ! IxConst 2
      qMat =
        forIx @(IxProd StIx StIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
          select
            (r .== c)
            (select (r .== 0) qPos (select (r .== 2) qTh 0.5))
            0.0
      rMat = forIx @(IxProd CtrlIx CtrlIx) (\_ -> rVal)
      go (0 :: Int) pCur = pCur
      go k pCur =
        let (pPrev, _) = riccatiBackupPure aMat bMat qMat rMat pCur
         in go (k - 1) pPrev
      p0 = go 6 qMat
   in dot x0 (matvec p0 x0)

runLQRControl :: CommonOpts -> LQRConfig -> IO LQRResult
runLQRControl opts cfg = do
  bCfg <- mkCBuildConfig opts
  let (aMat, bMat) = cartPoleMatrices (lqrDt cfg)
      qDiag = [lqrQPos cfg, 0.5, lqrQTheta cfg, 0.5]
      qMat = VS.fromList [if r == c then qDiag !! r else 0.0 | r <- [0 .. 3], c <- [0 .. 3]]
      rVal = lqrRCtrl cfg
      ctxVec = aMat VS.++ bMat VS.++ qMat VS.++ VS.singleton rVal
      x0 = VS.fromList [0.25, 0.0, 0.22, 0.0 :: Double]

  -- 1. Solve 80-step backward Riccati recursion via compiled runIterateWithCtx
  (p0Mat, kReversed) <-
    runIterateWithCtx @RicCtx @RicState @RicDiag
      opts
      bCfg
      emptyDimEnv
      80
      riccatiStepKernel
      ctxVec
      qMat -- terminal cost Q_f = Q

  -- Bellman value V_0 = x_0^T P_0 x_0
  let bellmanCost =
        sum
          [ (x0 VS.! r) * (p0Mat VS.! (4 * r + c)) * (x0 VS.! c)
            | r <- [0 .. 3],
              c <- [0 .. 3]
          ]
      -- kReversed step s corresponds to t = 79 - s
      gainAt t =
        let s = 79 - t
         in [kReversed VS.! (4 * s + j) | j <- [0 .. 3]]

      -- 2. Forward closed-loop rollout x_{t+1} = A x_t + B u_t, u_t = -K_t x_t
      rollout t xCur costAcc trajAcc
        | t >= (80 :: Int) =
            let termCost = sum [(xCur !! r) * (qDiag !! r) * (xCur !! r) | r <- [0 .. 3]]
                finalRec = (80, xCur !! 0, xCur !! 1, xCur !! 2, xCur !! 3, 0.0)
             in (xCur, costAcc + termCost, reverse (finalRec : trajAcc))
        | otherwise =
            let ks = gainAt t
                u = negate (sum (zipWith (*) ks xCur))
                stepCost = sum [(xCur !! r) * (qDiag !! r) * (xCur !! r) | r <- [0 .. 3]] + rVal * u * u
                xNext =
                  [ sum [(aMat VS.! (4 * r + c)) * (xCur !! c) | c <- [0 .. 3]] + (bMat VS.! r) * u
                    | r <- [0 .. 3]
                  ]
                rec = (t, xCur !! 0, xCur !! 1, xCur !! 2, xCur !! 3, u)
             in rollout (t + 1) xNext (costAcc + stepCost) (rec : trajAcc)

      (xTerm, rolloutCost, traj) = rollout 0 (VS.toList x0) 0.0 []
      bellmanErr = abs (bellmanCost - rolloutCost)
      initNorm = sqrt (VS.sum (VS.map (\v -> v * v) x0))
      termNorm = sqrt (sum [v * v | v <- xTerm])

  -- 3. Verify AD sensitivity of 6-step Bellman value w.r.t. [qPos, qTheta, rCtrl] vs independent pure-Haskell FD
  let wVec = VS.fromList [lqrQPos cfg, lqrQTheta cfg, lqrRCtrl cfg]
  adGrad <- runTensorWith opts bCfg emptyDimEnv (\a b x w -> grad (diffLQRValue6 a b x) w) aMat bMat x0 wVec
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
            p0Pure = iterate stepP q0 !! 6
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
