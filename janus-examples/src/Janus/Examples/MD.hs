{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : Janus.Examples.MD
-- Description : Classical 2D N-body Lennard-Jones Molecular Dynamics with AD forces and Velocity-Verlet.
--
-- Port of the Dex @md@ example simulating @N@ particles in a 2D periodic box
-- \([0, L)^2\) under a smooth shifted-force Lennard-Jones 12-6 potential.
-- Pairwise potential 'ljPotential', reverse-mode AD forces 'ljForces',
-- initializers, and 'verletStepTensor' are written purely functionally in
-- @Janus.Tensor@ using native 'floorT'\/'fmodT' periodic wrapping and stepped
-- via 'Common.Tensor.runIterateWithCtx'.
module Janus.Examples.MD
  ( MDConfig (..),
    defaultMDConfig,
    MDRecord (..),
    MDResult (..),
    Pos2D,
    MDState,
    StepOut,
    InitForceOut,
    floorE,
    wrapBoxE,
    minImageE,
    ljPotential,
    ljForces,
    initPositionsTensor,
    initVelocitiesTensor,
    initForceTensor,
    verletStepTensor,
    runMD,
    runWith,
    run,
  )
where

import Control.Monad (when)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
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
    writeScatterSVGWith,
  )
import Janus.Examples.Common.Tensor (maxE)
import Janus.Tensor
import Janus.Tensor.AD (grad, jvp)
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

-- | 2D particle coordinates\/velocities\/accelerations @(N, 2)@.
type Pos2D = IxProd (IxDyn "N") (IxFin 2)

-- | Packed Velocity-Verlet state @(r, v, a)@.
type MDState = IxProd (IxFin 3) Pos2D

-- | Output of 'verletStepTensor': @(rNext, vNext, aNext)@ plus @[U, K, px, py]@.
type StepOut = IxSum MDState (IxFin 4)

-- | Output of 'initForceTensor': initial acceleration @a0@ plus scalar @u0@.
type InitForceOut = IxSum Pos2D IxUnit

data MDConfig = MDConfig
  { mdParticles :: !Int,
    mdBoxLength :: !Double,
    mdCutoff :: !Double,
    mdEpsilon :: !Double,
    mdSigma :: !Double,
    mdDt :: !Double,
    mdSteps :: !Int,
    mdInitTemp :: !Double
  }
  deriving (Eq, Show)

defaultMDConfig :: MDConfig
defaultMDConfig =
  MDConfig
    { mdParticles = 16,
      mdBoxLength = 6.4,
      mdCutoff = 2.5,
      mdEpsilon = 1.0,
      mdSigma = 1.0,
      mdDt = 0.003,
      mdSteps = 160,
      mdInitTemp = 0.45
    }

data MDRecord = MDRecord
  { mrStep :: !Int,
    mrTime :: !Double,
    mrKinetic :: !Double,
    mrPotential :: !Double,
    mrTotal :: !Double,
    mrMomentumErr :: !Double
  }
  deriving (Eq, Show)

data MDResult = MDResult
  { mdrConfig :: !MDConfig,
    mdrSeed :: !Word64,
    mdrRecords :: ![MDRecord],
    mdrFinalPos :: !(VS.Vector Double),
    mdrFinalVel :: !(VS.Vector Double),
    mdrEnergyDrift :: !Double,
    mdrMaxMomentumErr :: !Double
  }
  deriving (Eq, Show)

validateConfig :: MDConfig -> IO ()
validateConfig cfg = do
  when (mdParticles cfg < 2) $
    ioError (userError ("md: --particles must be >= 2, got " ++ show (mdParticles cfg)))
  when (mdBoxLength cfg <= 0.0 || isNaN (mdBoxLength cfg) || isInfinite (mdBoxLength cfg)) $
    ioError (userError ("md: --box must be finite and > 0, got " ++ show (mdBoxLength cfg)))
  when (mdCutoff cfg <= 0.0 || isNaN (mdCutoff cfg) || isInfinite (mdCutoff cfg) || mdCutoff cfg >= 0.5 * mdBoxLength cfg) $
    ioError (userError ("md: cutoff must satisfy 0 < rc < 0.5 * box, got rc=" ++ show (mdCutoff cfg) ++ ", box=" ++ show (mdBoxLength cfg)))
  when (mdEpsilon cfg <= 0.0 || isNaN (mdEpsilon cfg) || isInfinite (mdEpsilon cfg)) $
    ioError (userError ("md: epsilon must be finite and > 0, got " ++ show (mdEpsilon cfg)))
  when (mdSigma cfg <= 0.0 || isNaN (mdSigma cfg) || isInfinite (mdSigma cfg)) $
    ioError (userError ("md: sigma must be finite and > 0, got " ++ show (mdSigma cfg)))
  when (mdDt cfg <= 0.0 || isNaN (mdDt cfg) || isInfinite (mdDt cfg)) $
    ioError (userError ("md: --dt must be finite and > 0, got " ++ show (mdDt cfg)))
  when (mdSteps cfg < 5) $
    ioError (userError ("md: --steps must be >= 5, got " ++ show (mdSteps cfg)))
  when (mdInitTemp cfg < 0.0 || isNaN (mdInitTemp cfg) || isInfinite (mdInitTemp cfg)) $
    ioError (userError ("md: --temp must be finite and >= 0, got " ++ show (mdInitTemp cfg)))

--------------------------------------------------------------------------------
-- Periodic Boundary Helpers (native floorT / fmodT)
--------------------------------------------------------------------------------

-- | Scalar @floor(y)@ via core 'floorT'.
floorE :: Expr Double -> Expr Double
floorE = floorT

-- | Modular wrapping of coordinate @x@ into the periodic box @[0, boxL)@.
wrapBoxE :: Expr Double -> Expr Double -> Expr Double
wrapBoxE boxL x =
  let r = fmodT x boxL
      w = select (r .< 0.0) (r + boxL) r
   in select (w .>= boxL .|| w .< 0.0) 0.0 w

-- | Differentiable periodic minimum-image convention mapping @d@ into @[-boxL\/2, boxL\/2]@.
minImageE :: Expr Double -> Expr Double -> Expr Double
minImageE boxL d =
  let r = fmodT d boxL
      halfL = 0.5 * boxL
   in select (r .> halfL) (r - boxL) (select (r .< negate halfL) (r + boxL) r)

--------------------------------------------------------------------------------
-- Pure Functional Lennard-Jones Potential, AD Forces, and Velocity-Verlet
--------------------------------------------------------------------------------

-- | Shifted-force Lennard-Jones 12-6 total potential energy \(U(\mathbf{R})\).
ljPotential ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab Pos2D (Expr Double) ->
  Expr Double
ljPotential boxL rc eps sigma pos =
  let rc2 = rc * rc
      invRc2 = (sigma * sigma) / rc2
      invRc6 = invRc2 * invRc2 * invRc2
      invRc12 = invRc6 * invRc6
      vAtRc = 4.0 * eps * (invRc12 - invRc6)
      dvDrAtRc = (-24.0 * eps / rc) * (2.0 * invRc12 - invRc6)
      diffCoord c =
        forIx @(IxProd (IxDyn "N") (IxDyn "N")) $ \(IxPair i j) ->
          minImageE boxL ((pos ! IxPair i c) - (pos ! IxPair j c))
      dxTab = diffCoord (IxConst 0)
      dyTab = diffCoord (IxConst 1)
      r2Tab = forIx (\ij -> let dx = dxTab ! ij; dy = dyTab ! ij in dx * dx + dy * dy)
      active ij@(IxPair (IxOrd i) (IxOrd j)) = i .< j .&& (r2Tab ! ij) .< rc2
      r2SafeTab = forIx (\ij -> select (active ij) (maxE 1.0e-12 (r2Tab ! ij)) rc2)
      vPairTab =
        forIx @(IxProd (IxDyn "N") (IxDyn "N")) $ \ij ->
          let r2Safe = r2SafeTab ! ij
              u2 = (sigma * sigma) / r2Safe
              u6 = u2 * u2 * u2
              r = sqrt r2Safe
              vPair = 4.0 * eps * (u6 * u6 - u6) - vAtRc - (r - rc) * dvDrAtRc
           in select (active ij) vPair 0.0
   in sumIx @(IxProd (IxDyn "N") (IxDyn "N")) (vPairTab !)

-- | Interatomic forces \(\mathbf{F}(\mathbf{R}) = -\nabla_{\mathbf{R}} U(\mathbf{R})\) via AD.
ljForces ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab Pos2D (Expr Double) ->
  Tab Pos2D (Expr Double)
ljForces boxL rc eps sigma = fmap negate . grad (ljPotential boxL rc eps sigma)

-- | Initialize @N@ particles on a jittered 2D square lattice in @[0, boxL)^2@.
initPositionsTensor :: Expr Word64 -> Expr Double -> Expr Int64 -> Tab Pos2D (Expr Double)
initPositionsTensor seed boxL cols =
  let k = randSplitKey seed (lit 0x11)
      spacing = boxL / castT cols
   in forIx @Pos2D $ \(IxPair (IxOrd i) (IxOrd d)) ->
        let gridCoord = select (d .== 0) (i `remT` cols) (i `quotT` cols)
            jitter = 0.08 * spacing * (randUniform01 k (castT (2 * i + d)) - 0.5)
         in wrapBoxE boxL ((castT gridCoord + 0.5) * spacing + jitter)

-- | Initialize zero-momentum 2D velocities from \(\mathcal{N}(0, T_0)\).
initVelocitiesTensor :: Expr Word64 -> Expr Double -> Expr Double -> Tab Pos2D (Expr Double)
initVelocitiesTensor seed temp invN =
  let k = randSplitKey seed (lit 0x22)
      sigmaV = sqrt (maxE 0.0 temp)
      rawV = forIx @Pos2D $ \(IxPair (IxOrd i) (IxOrd d)) ->
        let (zx, zy) = randNormalPair01 k (castT i)
         in sigmaV * select (d .== 0) zx zy
      meanVx = sumIx @(IxDyn "N") (\i -> rawV ! IxPair i (IxConst 0)) * invN
      meanVy = sumIx @(IxDyn "N") (\i -> rawV ! IxPair i (IxConst 1)) * invN
   in forIx @Pos2D (\ix@(IxPair _ (IxOrd d)) -> (rawV ! ix) - select (d .== 0) meanVx meanVy)

-- | Atomic-free deterministic pairwise forward-mode AD potential energy and
-- forces @(U, F = -grad U)@ over all ordered pairs @(i, j)@ via a single
-- batched radial 'jvp' on @r^2@, avoiding 'NScatter' atomic contention and
-- never differentiating through periodic wrapping.
ljEnergyAndForces ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab Pos2D (Expr Double) ->
  (Expr Double, Tab Pos2D (Expr Double))
ljEnergyAndForces boxL rc eps sigma pos =
  let rc2 = rc * rc
      sig2 = sigma * sigma
      invRc2 = sig2 / rc2
      invRc6 = invRc2 * invRc2 * invRc2
      invRc12 = invRc6 * invRc6
      vAtRc = 4.0 * eps * (invRc12 - invRc6)
      dvDrAtRc = (-24.0 * eps / rc) * (2.0 * invRc12 - invRc6)
      dxMat =
        forIx @(IxProd (IxDyn "N") (IxDyn "N")) $ \(IxPair i j) ->
          minImageE boxL ((pos ! IxPair i (IxConst 0)) - (pos ! IxPair j (IxConst 0)))
      dyMat =
        forIx @(IxProd (IxDyn "N") (IxDyn "N")) $ \(IxPair i j) ->
          minImageE boxL ((pos ! IxPair i (IxConst 1)) - (pos ! IxPair j (IxConst 1)))
      activeMat =
        forIx @(IxProd (IxDyn "N") (IxDyn "N")) $ \ij@(IxPair (IxOrd i) (IxOrd j)) ->
          let dx = dxMat ! ij
              dy = dyMat ! ij
           in select (i ./= j .&& (dx * dx + dy * dy) .< rc2) (1.0 :: Expr Double) 0.0
      r2SafeMat =
        forIx @(IxProd (IxDyn "N") (IxDyn "N")) $ \ij ->
          let dx = dxMat ! ij
              dy = dyMat ! ij
           in select ((activeMat ! ij) .> 0.5) (maxE 1.0e-12 (dx * dx + dy * dy)) rc2
      onesMat = forIx @(IxProd (IxDyn "N") (IxDyn "N")) (\_ -> (1.0 :: Expr Double))
      vRadBatch ::
        Tab (IxProd (IxDyn "N") (IxDyn "N")) (Expr Double) ->
        Tab (IxProd (IxDyn "N") (IxDyn "N")) (Expr Double)
      vRadBatch r2T =
        forIx @(IxProd (IxDyn "N") (IxDyn "N")) $ \ij ->
          let r2s = r2T ! ij
              u2 = sig2 / r2s
              u6 = u2 * u2 * u2
              r = sqrt r2s
           in 4.0 * eps * (u6 * u6 - u6) - vAtRc - (r - rc) * dvDrAtRc
      (vMatRaw, dvDr2Raw) = jvp vRadBatch r2SafeMat onesMat
      uTotal =
        0.5
          * sumIx @(IxProd (IxDyn "N") (IxDyn "N"))
            (\ij -> select ((activeMat ! ij) .> 0.5) (vMatRaw ! ij) 0.0)
      onesN = forIx @(IxDyn "N") (\_ -> (1.0 :: Expr Double))
      fPair =
        forIx @(IxProd Pos2D (IxDyn "N")) $ \(IxPair (IxPair i (IxOrd d)) j) ->
          let ij = IxPair i j
              act = (activeMat ! ij) .> 0.5
              dr = select (d .== 0) (dxMat ! ij) (dyMat ! ij)
           in select act (negate (2.0 * (dvDr2Raw ! ij) * dr)) 0.0
      forces = matvec fPair onesN
   in (uTotal, forces)

-- | Initial potential energy and AD forces in a single deterministic parallel pass.
initForceTensor ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab Pos2D (Expr Double) ->
  Tab InitForceOut (Expr Double)
initForceTensor boxL rc eps sigma pos =
  let (u0, a0) = ljEnergyAndForces boxL rc eps sigma pos
      u0Tab = letTab (forIx @IxUnit (\_ -> u0))
   in concatTab a0 u0Tab

-- | Single symplectic Velocity-Verlet step using atomic-free pairwise AD forces.
verletStepTensor ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab Pos2D (Expr Double) ->
  Tab Pos2D (Expr Double) ->
  Tab Pos2D (Expr Double) ->
  Tab StepOut (Expr Double)
verletStepTensor boxL rc eps sigma dt rCur vCur aCur =
  let rNext = forIx @Pos2D (\ix -> wrapBoxE boxL ((rCur ! ix) + dt * (vCur ! ix) + 0.5 * dt * dt * (aCur ! ix)))
      (uNext, aNext) = ljEnergyAndForces boxL rc eps sigma rNext
      vNext = forIx @Pos2D (\ix -> (vCur ! ix) + 0.5 * dt * ((aCur ! ix) + (aNext ! ix)))
      keNext = 0.5 * quadrance vNext
      pxNext = sumIx @(IxDyn "N") (\i -> vNext ! IxPair i (IxConst 0))
      pyNext = sumIx @(IxDyn "N") (\i -> vNext ! IxPair i (IxConst 1))
      stateTab = forIx @MDState $ \(IxPair ch p) ->
        tabFromList @(IxFin 3) [rNext ! p, vNext ! p, aNext ! p] ! ch
      diags = letTab (tabFromList @(IxFin 4) [uNext, keNext, pxNext, pyNext])
   in concatTab stateTab diags

--------------------------------------------------------------------------------
-- Host Runner & Output
--------------------------------------------------------------------------------

runMD :: CommonOpts -> MDConfig -> IO MDResult
runMD opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      n = mdParticles cfg
      nCoord = 2 * n
      nSteps = mdSteps cfg
      colsI = fromIntegral (ceiling (sqrt (fromIntegral n :: Double)) :: Int) :: Int64
      dEnv = bindDim "Steps" nSteps . bindDim "N" n $ emptyDimEnv
      boxL = mdBoxLength cfg
      rc = mdCutoff cfg
      eps = mdEpsilon cfg
      sigma = mdSigma cfg
      dt = mdDt cfg
      stepFn _t ctx st =
        let plane k = forIx @Pos2D (\ix -> st ! IxPair (IxConst k) ix)
         in verletStepTensor
              (ctx ! IxConst 0)
              (ctx ! IxConst 1)
              (ctx ! IxConst 2)
              (ctx ! IxConst 3)
              (ctx ! IxConst 4)
              (plane 0)
              (plane 1)
              (plane 2)
      ctxVec = VS.fromList [boxL, rc, eps, sigma, dt]

  initDiags :&: finalSt :&: stepDiags <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \s bL cI temp invN (ctx :: Tab (IxFin 5) (Expr Double)) ->
          let r0 = initPositionsTensor s bL cI
              v0 = initVelocitiesTensor s temp invN
              initF = initForceTensor (ctx ! IxConst 0) (ctx ! IxConst 1) (ctx ! IxConst 2) (ctx ! IxConst 3) r0
              a0 = forIx @Pos2D (\ix -> initF ! IxInL ix)
              u0 = initF ! IxInR IxUnit
              st0 =
                forIx @MDState $ \(IxPair ch p) ->
                  tabFromList @(IxFin 3) [r0 ! p, v0 ! p, a0 ! p] ! ch
              ke0 = 0.5 * quadrance v0
              px0 = sumIx @(IxDyn "N") (\i -> v0 ! IxPair i (IxConst 0))
              py0 = sumIx @(IxDyn "N") (\i -> v0 ! IxPair i (IxConst 1))
              initD = tabFromList @(IxFin 4) [u0, ke0, px0, py0]
              (finSt, sDiags) = iterateStepsWithCtx @(IxDyn "Steps") stepFn ctx st0
           in initD :&: finSt :&: sDiags
      )
      seed
      boxL
      colsI
      (mdInitTemp cfg)
      (1.0 / fromIntegral n)
      ctxVec

  let u0 = initDiags VS.! 0
      ke0 = initDiags VS.! 1
      px0 = initDiags VS.! 2
      py0 = initDiags VS.! 3
      posVec = VS.slice 0 nCoord finalSt
      velVec = VS.slice nCoord nCoord finalSt
      rec0 = MDRecord 0 0.0 ke0 u0 (ke0 + u0) (sqrt (px0 * px0 + py0 * py0))
      stepRecs =
        [ let off = 4 * k
              u = stepDiags VS.! off
              ke = stepDiags VS.! (off + 1)
              px = stepDiags VS.! (off + 2)
              py = stepDiags VS.! (off + 3)
           in MDRecord (k + 1) (fromIntegral (k + 1) * dt) ke u (ke + u) (sqrt (px * px + py * py))
          | k <- [0 .. nSteps - 1]
        ]
      records = rec0 : stepRecs
      e0 = mrTotal rec0
      maxDrift = maximum (0.0 : [abs (mrTotal r - e0) / max 1.0 (abs e0) | r <- records])
      maxMomErr = maximum (0.0 : [mrMomentumErr r | r <- records])
  pure
    MDResult
      { mdrConfig = cfg,
        mdrSeed = seed,
        mdrRecords = records,
        mdrFinalPos = posVec,
        mdrFinalVel = velVec,
        mdrEnergyDrift = maxDrift,
        mdrMaxMomentumErr = maxMomErr
      }

fmtFixed, fmtSci :: Int -> Double -> String
fmtFixed d x = showFFloat (Just d) (if x == 0.0 then 0.0 else x) ""
fmtSci d x = showEFloat (Just d) (if x == 0.0 then 0.0 else x) ""

runWith :: CommonOpts -> MDConfig -> IO ()
runWith opts cfg = do
  res <- runMD opts cfg
  outDir <- ensureOutputDir opts
  let recs = mdrRecords res
      n = mdParticles cfg
      posVec = mdrFinalPos res
      velVec = mdrFinalVel res
      energyRows = [[fromIntegral (mrStep r), mrTime r, mrKinetic r, mrPotential r, mrTotal r, mrMomentumErr r] | r <- recs]
      posRows = [[fromIntegral i, posVec VS.! (2 * i), posVec VS.! (2 * i + 1), velVec VS.! (2 * i), velVec VS.! (2 * i + 1)] | i <- [0 .. n - 1]]

  writeCSV (outDir </> "md_energy.csv") ["step", "time", "kinetic_energy", "potential_energy", "total_energy", "momentum_err"] energyRows
  writeCSV (outDir </> "md_positions.csv") ["particle", "x", "y", "vx", "vy"] posRows
  writeLineSVGWith
    (outDir </> "md_energy.svg")
    defaultPlotConfig {plotTitle = "Lennard-Jones 2D MD Energy Conservation (NVE)", plotXLabel = "time", plotYLabel = "energy"}
    [ ("Total E", "#1f77b4", [(mrTime r, mrTotal r) | r <- recs]),
      ("Kinetic K", "#ff7f0e", [(mrTime r, mrKinetic r) | r <- recs]),
      ("Potential U", "#2ca02c", [(mrTime r, mrPotential r) | r <- recs])
    ]
  writeScatterSVGWith
    (outDir </> "md_positions.svg")
    defaultPlotConfig {plotTitle = "Lennard-Jones 2D MD Final Particle Positions", plotXLabel = "x", plotYLabel = "y", plotPointRadius = 4.5}
    [(posVec VS.! (2 * i), posVec VS.! (2 * i + 1)) | i <- [0 .. n - 1]]

  let lastRec = last recs
  putStrLn "=== Janus 2D Molecular Dynamics (Lennard-Jones Velocity-Verlet) ==="
  putStrLn ("particles: " ++ show n)
  putStrLn ("steps: " ++ show (mdSteps cfg))
  putStrLn ("kinetic_energy: " ++ fmtFixed 8 (mrKinetic lastRec))
  putStrLn ("potential_energy: " ++ fmtFixed 8 (mrPotential lastRec))
  putStrLn ("total_energy: " ++ fmtFixed 8 (mrTotal lastRec))
  putStrLn ("energy_drift: " ++ fmtSci 6 (mdrEnergyDrift res))
  putStrLn ("momentum_err: " ++ fmtSci 6 (mdrMaxMomentumErr res))

run :: CommonOpts -> IO ()
run opts = runWith opts defaultMDConfig
