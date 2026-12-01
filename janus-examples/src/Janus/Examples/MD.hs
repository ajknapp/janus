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
-- @Janus.Tensor@ and stepped via 'Common.Tensor.runIterate'. Minimal
-- 'runTensorSTScalar' helpers implement exact modular floor\/range-reduction
-- because core @Janus.Tensor@ does not yet provide scalar @floor@\/@fmod@.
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
    ExampleBackend (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.PRNG (randNormalPair01, randSplitKey, randUniform01)
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
    writeScatterSVGWith,
  )
import Janus.Examples.Common.Tensor (maxE, readTRefLive, runIterateWithCtx, tabFromList)
import Janus.Tensor
import Janus.Tensor.AD (grad, valueAndGrad)
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

-- | 2D particle coordinates\/velocities\/accelerations @(N, 2)@.
type Pos2D = 'IxProd ('IxDyn "N") ('IxFin 2)

-- | Packed Velocity-Verlet state @(r, v, a)@.
type MDState = 'IxProd ('IxFin 3) Pos2D

-- | Output of 'verletStepTensor': @(rNext, vNext, aNext)@ plus @[U, K, px, py]@.
type StepOut = 'IxSum MDState ('IxFin 4)

-- | Output of 'initForceTensor': initial acceleration @a0@ plus scalar @u0@.
type InitForceOut = 'IxSum Pos2D 'IxUnit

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
-- Periodic Boundary Helpers (until core Janus adds scalar floor / fmod)
--------------------------------------------------------------------------------

-- | Shared O(log |y|) integer @floor(y)@ inside 'TensorST' for @|y| < 2^52@.
floorI64ST :: Expr Double -> TensorST s (Expr Int64)
floorI64ST y = do
  isNegRef <- newTRef (y .< 0.0)
  absYRef <- newTRef (select (y .< 0.0) (negate y) y)
  stepRef <- newTRef (1 :: Expr Int64)
  accRef <- newTRef (0 :: Expr Int64)
  iterRef <- newTRef (0 :: Expr Int64)
  let twoPow52 = 4.503599627370496e15 :: Expr Double
  whenST (readTRefLive absYRef .>= 1.0 .&& readTRefLive absYRef .< twoPow52) $ do
    whileST
      ( readTRefLive stepRef .<= 2305843009213693952
          .&& castT (2 * readTRefLive stepRef) .<= readTRefLive absYRef
          .&& readTRefLive iterRef .< 64
      )
      $ do
        writeTRef stepRef (2 * readTRefLive stepRef)
        modifyTRef iterRef (+ 1)
    whileST (readTRefLive stepRef .>= 1 .&& readTRefLive iterRef .< 128) $ do
      let cand = readTRefLive accRef + readTRefLive stepRef
      whenST (castT cand .<= readTRefLive absYRef) (writeTRef accRef cand)
      writeTRef stepRef (readTRefLive stepRef `quotT` 2)
      modifyTRef iterRef (+ 1)
  let n = readTRefLive accRef
      ay = readTRefLive absYRef
      negRes = select (castT n .== ay) (negate n) (negate (n + 1))
  pure (select (ay .< twoPow52) (select (readTRefLive isNegRef) negRes n) 0)

-- | Scalar @floor(y)@ in Janus for arbitrary finite 'Double'.
floorE :: Expr Double -> Expr Double
floorE y = select (abs y .< 4.503599627370496e15) (castT (runTensorSTScalar @Int64 (floorI64ST y))) y

-- | Exact 'Double'-precision binary range reduction computing @x mod boxL@ in @[0, boxL)@.
wrapBoxReduceST :: Expr Double -> Expr Double -> TensorST s (Expr Double)
wrapBoxReduceST boxL x = do
  xRef <- newTRef x
  bRef <- newTRef boxL
  let xv = readTRefLive xRef
      bv = readTRefLive bRef
  wRef <- newTRef xv
  whenST ((xv .< 0.0 .|| xv .>= bv) .&& (bv .> 0.0) .&& (bv - bv .== 0.0)) $ do
    whenST (xv - xv ./= 0.0) (writeTRef wRef (xv - xv))
    whenST (xv - xv .== 0.0) $ do
      remRef <- newTRef (select (xv .< 0.0) (negate xv) xv)
      bShiftRef <- newTRef bv
      shiftCntRef <- newTRef (0 :: Expr Int64)
      whileST (readTRefLive bShiftRef .<= readTRefLive remRef * 0.5 .&& readTRefLive shiftCntRef .< 2200) $ do
        writeTRef bShiftRef (readTRefLive bShiftRef * 2.0)
        modifyTRef shiftCntRef (+ 1)
      whileST (readTRefLive shiftCntRef .>= 0) $ do
        let curRem = readTRefLive remRef
            curShift = readTRefLive bShiftRef
        whenST (curRem .>= curShift) (writeTRef remRef (curRem - curShift))
        writeTRef bShiftRef (curShift * 0.5)
        modifyTRef shiftCntRef (subtract 1)
      let rFinal = readTRefLive remRef
          wNeg = select (rFinal .== 0.0) 0.0 (bv - rFinal)
      writeTRef wRef (select (xv .< 0.0) wNeg rFinal)
      whenST (readTRefLive wRef .>= bv) (writeTRef wRef (readTRefLive wRef - bv))
      whenST (readTRefLive wRef .< 0.0) (writeTRef wRef (readTRefLive wRef + bv))
      whenST (readTRefLive wRef .>= bv .|| readTRefLive wRef .< 0.0) (writeTRef wRef 0.0)
  readTRef wRef

-- | Modular wrapping of coordinate @x@ into the periodic box @[0, boxL)@.
wrapBoxE :: Expr Double -> Expr Double -> Expr Double
wrapBoxE boxL x = runTensorSTScalar @Double (wrapBoxReduceST boxL x)

minImageShiftI64 :: Expr Double -> Expr Double -> Expr Int64
minImageShiftI64 boxL d = runTensorSTScalar @Int64 $ do
  dRef <- newTRef d
  bRef <- newTRef boxL
  let dv = readTRefLive dRef
      bv = readTRefLive bRef
  k0 <- floorI64ST (dv / bv + 0.5)
  kRef <- newTRef k0
  let halfL = 0.5 * bv
  whenST (dv - bv * castT (readTRefLive kRef) .> halfL) (modifyTRef kRef (+ 1))
  whenST (dv - bv * castT (readTRefLive kRef) .< negate halfL) (modifyTRef kRef (subtract 1))
  readTRef kRef

minImageLargeScaledI64 :: Expr Double -> Expr Double -> Expr Int64
minImageLargeScaledI64 boxL d = runTensorSTScalar @Int64 $ do
  w <- wrapBoxReduceST boxL d
  wRef <- newTRef w
  bRef <- newTRef boxL
  outRef <- newTRef (0 :: Expr Int64)
  let wv = readTRefLive wRef
      bv = readTRefLive bRef
  whenST (bv .> 0.0 .&& (bv - bv .== 0.0) .&& (wv - wv .== 0.0)) $ do
    let centered = select (wv .> 0.5 * bv) (wv - bv) wv
        isNegC = centered .< 0.0
        absC = select isNegC (negate centered) centered
    remRef <- newTRef ((absC / bv) * 1152921504606846976.0)
    stepRef <- newTRef (576460752303423488 :: Expr Int64)
    accRef <- newTRef (0 :: Expr Int64)
    isNegRef <- newTRef isNegC
    whileST (readTRefLive stepRef .>= 1) $ do
      let st = readTRefLive stepRef
          rm = readTRefLive remRef
          stD = castT st :: Expr Double
      whenST (rm .>= stD) $ do
        writeTRef remRef (rm - stD)
        modifyTRef accRef (+ st)
      writeTRef stepRef (st `quotT` 2)
    let mag = readTRefLive accRef
    writeTRef outRef (select (readTRefLive isNegRef) (negate mag) mag)
  readTRef outRef

-- | Differentiable periodic minimum-image convention mapping @d@ into @[-boxL\/2, boxL\/2]@.
-- Returns piecewise-constant integer box shifts via 'castT' so AD skips taping.
minImageE :: Expr Double -> Expr Double -> Expr Double
minImageE boxL d =
  let halfL = 0.5 * boxL
      isFiniteArgs = (d - d .== 0.0) .&& (boxL - boxL .== 0.0) .&& (boxL .> 0.0)
      smallRes = d - boxL * castT (minImageShiftI64 boxL d)
      largeRes = boxL * (castT (minImageLargeScaledI64 boxL d) * (1.0 / 1152921504606846976.0))
      wrapped = select (abs (d / boxL + 0.5) .< 1.0e12) smallRes largeRes
      finiteRes = select (d .>= negate halfL .&& d .<= halfL) d wrapped
   in select isFiniteArgs finiteRes (d - d)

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
        letTab $ forIx @('IxProd ('IxDyn "N") ('IxDyn "N")) $ \ij ->
          minImageE boxL ((pos ! ixPair (ixFst ij) c) - (pos ! ixPair (ixSnd ij) c))
      dxTab = diffCoord (ixConst 0)
      dyTab = diffCoord (ixConst 1)
      r2Tab = letTab $ forIx (\ij -> let dx = dxTab ! ij; dy = dyTab ! ij in dx * dx + dy * dy)
      active ij = ixOrd (ixFst ij) .< ixOrd (ixSnd ij) .&& (r2Tab ! ij) .< rc2
      r2SafeTab = letTab $ forIx (\ij -> select (active ij) (maxE 1.0e-12 (r2Tab ! ij)) rc2)
      invR2Tab = letTab $ fmap ((sigma * sigma) /) r2SafeTab
      invR6Tab = letTab $ fmap (\u -> u * u * u) invR2Tab
      vPairTab =
        letTab $ forIx @('IxProd ('IxDyn "N") ('IxDyn "N")) $ \ij ->
          let u6 = invR6Tab ! ij
              r = sqrt (r2SafeTab ! ij)
              vPair = 4.0 * eps * (u6 * u6 - u6) - vAtRc - (r - rc) * dvDrAtRc
           in select (active ij) vPair 0.0
   in sumIx @('IxProd ('IxDyn "N") ('IxDyn "N")) (vPairTab !)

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
   in forIx @Pos2D $ \ix ->
        let i = ixOrd (ixFst ix)
            d = ixOrd (ixSnd ix)
            gridCoord = select (d .== 0) (i `remT` cols) (i `quotT` cols)
            jitter = 0.08 * spacing * (randUniform01 k (castT (2 * i + d)) - 0.5)
         in wrapBoxE boxL ((castT gridCoord + 0.5) * spacing + jitter)

-- | Initialize zero-momentum 2D velocities from \(\mathcal{N}(0, T_0)\).
initVelocitiesTensor :: Expr Word64 -> Expr Double -> Expr Double -> Tab Pos2D (Expr Double)
initVelocitiesTensor seed temp invN =
  let k = randSplitKey seed (lit 0x22)
      sigmaV = sqrt (maxE 0.0 temp)
      rawV = letTab $ forIx @Pos2D $ \ix ->
        let (zx, zy) = randNormalPair01 k (castT (ixOrd (ixFst ix)))
         in sigmaV * select (ixOrd (ixSnd ix) .== 0) zx zy
      meanVx = sumIx @('IxDyn "N") (\i -> rawV ! ixPair i (ixConst 0)) * invN
      meanVy = sumIx @('IxDyn "N") (\i -> rawV ! ixPair i (ixConst 1)) * invN
   in forIx @Pos2D (\ix -> (rawV ! ix) - select (ixOrd (ixSnd ix) .== 0) meanVx meanVy)

-- | Initial potential energy and AD forces in a single 'valueAndGrad' pass.
initForceTensor ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab Pos2D (Expr Double) ->
  Tab InitForceOut (Expr Double)
initForceTensor boxL rc eps sigma pos =
  let (u0, g0) = valueAndGrad (ljPotential boxL rc eps sigma) pos
      a0 = letTab (fmap negate g0)
   in forIx (\ix -> ixCase ix (a0 !) (const u0))

-- | Single symplectic Velocity-Verlet step using 'valueAndGrad' for forces.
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
  let rNext = letTab $ forIx @Pos2D (\ix -> wrapBoxE boxL ((rCur ! ix) + dt * (vCur ! ix) + 0.5 * dt * dt * (aCur ! ix)))
      (uNext, gNext) = valueAndGrad (ljPotential boxL rc eps sigma) rNext
      aNext = letTab (fmap negate gNext)
      vNext = letTab (vCur ^+^ (0.5 * dt) *^ (aCur ^+^ aNext))
      keNext = 0.5 * quadranceT vNext
      pxNext = sumIx @('IxDyn "N") (\i -> vNext ! ixPair i (ixConst 0))
      pyNext = sumIx @('IxDyn "N") (\i -> vNext ! ixPair i (ixConst 1))
      diags = tabFromList @('IxFin 4) [uNext, keNext, pxNext, pyNext]
   in forIx @StepOut $ \ix ->
        ixCase
          ix
          (\p -> tabFromList @('IxFin 3) [rNext ! ixSnd p, vNext ! ixSnd p, aNext ! ixSnd p] ! ixFst p)
          (diags !)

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
      dEnv = bindDim "N" n emptyDimEnv
      boxL = mdBoxLength cfg
      rc = mdCutoff cfg
      eps = mdEpsilon cfg
      sigma = mdSigma cfg
      dt = mdDt cfg

  r0 <- runTensorWith opts bCfg dEnv initPositionsTensor seed boxL colsI
  v0 <- runTensorWith opts bCfg dEnv initVelocitiesTensor seed (mdInitTemp cfg) (1.0 / fromIntegral n)
  let serialCfg = defaultCompileConfig {ccUseParallel = False}
  initF <- case optBackend opts of
    BackendC -> runTensorC bCfg serialCfg dEnv initForceTensor boxL rc eps sigma r0
    BackendIO -> runTensorIO serialCfg dEnv initForceTensor boxL rc eps sigma r0
    BackendCUDA -> runTensorWith opts bCfg dEnv initForceTensor boxL rc eps sigma r0

  let a0 = VS.slice 0 nCoord initF
      u0 = initF VS.! nCoord
      ke0 = 0.5 * VS.sum (VS.map (\v -> v * v) v0)
      px0 = sum [v0 VS.! (2 * i) | i <- [0 .. n - 1]]
      py0 = sum [v0 VS.! (2 * i + 1) | i <- [0 .. n - 1]]
      stepFn _t ctx st =
        let plane k = forIx @Pos2D (\ix -> st ! ixPair (ixConst k) ix)
         in verletStepTensor
              (ctx ! ixConst 0)
              (ctx ! ixConst 1)
              (ctx ! ixConst 2)
              (ctx ! ixConst 3)
              (ctx ! ixConst 4)
              (plane 0)
              (plane 1)
              (plane 2)
      ctxVec = VS.fromList [boxL, rc, eps, sigma, dt]

  (finalSt, stepDiags) <- runIterateWithCtx @('IxFin 5) @MDState @('IxFin 4) opts bCfg dEnv nSteps stepFn ctxVec (VS.concat [r0, v0, a0])

  let posVec = VS.slice 0 nCoord finalSt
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
