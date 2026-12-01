{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : Janus.Examples.FluidSim
-- Description : 2D Eulerian Stable Fluids simulation in Janus.Tensor.
--
-- Port of the Dex @fluidsim@ example implementing Jos Stam's Stable Fluids
-- solver on a staggered MAC grid. All spatial PDE operators ('macDivergence',
-- 'jacobiStep', 'projectUx', 'projectUy', 'advectMacUx', 'advectMacUy',
-- 'vanLeerFluxX', 'vanLeerFluxY', 'fvStep', 'vorticityField') are written as
-- pure functional @Tab Grid2D -> Tab Grid2D@ transformations, stepped across
-- timesteps via 'Common.Tensor.runIterate'. Minimal 'TensorST' is used only for
-- the dynamic-count Jacobi relaxation and adaptive-CFL dye substep loops.
module Janus.Examples.FluidSim
  ( FluidConfig (..),
    defaultFluidConfig,
    validateConfig,
    FluidResult (..),
    Grid2D,
    FluidState,
    floorClampedInt64,
    bilinearSample,
    macDivergence,
    jacobiStep,
    fluidStepTensor,
    fluidFinalizeTensor,
    runFluidSim,
    runWith,
    run,
  )
where

import Control.Monad (forM_, when)
import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts,
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.Tensor
  ( bitPowersUpTo,
    clampE,
    floorClampedDyn,
    liveMTab,
    maxE,
    minE,
    readTRefLive,
    runIterateWithCtx,
    shapeSize,
    shareTab,
    tabFromList,
  )
import Janus.Tensor
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

-- | 2D dynamic grid index set @(H, W)@.
type Grid2D = 'IxProd ('IxDyn "H") ('IxDyn "W")

-- | Packed 4-field Eulerian state @(ux, uy, dye, pressure)@.
type FluidState = 'IxProd ('IxFin 4) Grid2D

-- | Finalized visualization & divergence output: @(uxCenter, uyCenter, vorticity)@ + @postRmsDiv@.
type FluidFinalOut = 'IxSum ('IxProd ('IxFin 3) Grid2D) 'IxUnit

-- | Configuration parameters for the 2D Stable Fluids simulation.
data FluidConfig = FluidConfig
  { fcWidth :: !Int,
    fcHeight :: !Int,
    fcSteps :: !Int,
    fcInjectSteps :: !Int,
    fcJacobiIters :: !Int,
    fcDt :: !Double,
    fcForceMag :: !Double
  }
  deriving (Eq, Show)

defaultFluidConfig :: FluidConfig
defaultFluidConfig =
  FluidConfig
    { fcWidth = 64,
      fcHeight = 64,
      fcSteps = 60,
      fcInjectSteps = 15,
      fcJacobiIters = 80,
      fcDt = 0.20,
      fcForceMag = 2.0
    }

data FluidResult = FluidResult
  { frWidth :: !Int,
    frHeight :: !Int,
    frDye :: !(VS.Vector Double),
    frUx :: !(VS.Vector Double),
    frUy :: !(VS.Vector Double),
    frVorticity :: !(VS.Vector Double),
    frPreProjDiv :: !Double,
    frPostProjDiv :: !Double,
    frDyeMassPostInject :: !Double,
    frDyeMassFinal :: !Double,
    frMassRelDrift :: !Double
  }
  deriving (Eq, Show)

validateConfig :: FluidConfig -> IO ()
validateConfig cfg = do
  when (fcWidth cfg < 4 || fcHeight cfg < 4) $
    ioError (userError ("fluidsim: grid dimensions must be >= 4x4, got " ++ show (fcWidth cfg) ++ "x" ++ show (fcHeight cfg)))
  when (fcWidth cfg > 2048 || fcHeight cfg > 2048) $
    ioError (userError ("fluidsim: grid dimensions must be <= 2048x2048, got " ++ show (fcWidth cfg) ++ "x" ++ show (fcHeight cfg)))
  when (fcSteps cfg <= 0) $
    ioError (userError ("fluidsim: steps must be positive, got " ++ show (fcSteps cfg)))
  when (fcInjectSteps cfg < 0) $
    ioError (userError ("fluidsim: inject-steps must be >= 0, got " ++ show (fcInjectSteps cfg)))
  when (fcJacobiIters cfg <= 0) $
    ioError (userError ("fluidsim: jacobi-iters must be positive, got " ++ show (fcJacobiIters cfg)))
  when (isNaN (fcDt cfg) || isInfinite (fcDt cfg) || fcDt cfg <= 0.0) $
    ioError (userError ("fluidsim: dt must be finite and > 0, got " ++ show (fcDt cfg)))
  when (isNaN (fcForceMag cfg) || isInfinite (fcForceMag cfg) || fcForceMag cfg < 0.0) $
    ioError (userError ("fluidsim: force must be finite and >= 0, got " ++ show (fcForceMag cfg)))

--------------------------------------------------------------------------------
-- Pure Functional MAC-Grid Spatial Operators
--------------------------------------------------------------------------------

gridH, gridW :: Expr Int64
gridH = shapeSize @('IxDyn "H")
gridW = shapeSize @('IxDyn "W")

clampIx :: Expr Int64 -> Expr Int64 -> Expr Int64
clampIx hi i = select (i .< 0) 0 (select (i .>= hi) (hi - 1) i)

atGrid :: Tab Grid2D (Expr Double) -> Expr Int64 -> Expr Int64 -> Expr Double
atGrid tab r c = tab ! ixPair (ixFromOrd (clampIx gridH r)) (ixFromOrd (clampIx gridW c))

-- | Staggered MAC face velocity lookups (zero on outer solid walls).
macUxRight, macUxLeft, macUyDown, macUyUp :: Tab Grid2D (Expr Double) -> Expr Int64 -> Expr Int64 -> Expr Double
macUxRight u r c = select (c .< gridW - 1) (u ! ixPair (ixFromOrd r) (ixFromOrd c)) 0.0
macUxLeft u r c = select (c .> 0) (u ! ixPair (ixFromOrd r) (ixFromOrd (select (c .> 0) (c - 1) 0))) 0.0
macUyDown v r c = select (r .< gridH - 1) (v ! ixPair (ixFromOrd r) (ixFromOrd c)) 0.0
macUyUp v r c = select (r .> 0) (v ! ixPair (ixFromOrd (select (r .> 0) (r - 1) 0)) (ixFromOrd c)) 0.0

-- | Clamped integer @floor(x)@ for @[0, maxIdx]@ with @maxIdx <= 2048@.
floorClampedInt64 :: Expr Int64 -> Expr Double -> Expr Int64
floorClampedInt64 maxIdx = floorClampedDyn maxIdx 2048

-- | Generic O(1)-AST bilinear interpolation over a grid lookup function.
-- Uses a single flat 'runTensorSTScalar' so 'floor' and fractional weights
-- are shared in 'TRef's without AST duplication during C compilation.
bilinearWith ::
  Expr Int64 ->
  Expr Int64 ->
  (Expr Int64 -> Expr Int64 -> Expr Double) ->
  Expr Double ->
  Expr Double ->
  Expr Double
bilinearWith maxI maxJ sampleAt y0 x0 = runTensorSTScalar @Double $ do
  maxIRef <- newTRef maxI
  maxJRef <- newTRef maxJ
  yRef <- newTRef (clampE 0.0 (castT (readTRefLive maxIRef)) y0)
  xRef <- newTRef (clampE 0.0 (castT (readTRefLive maxJRef)) x0)
  i0Ref <- newTRef (0 :: Expr Int64)
  j0Ref <- newTRef (0 :: Expr Int64)
  forM_ (bitPowersUpTo 2048) $ \b -> do
    let candI = readTRefLive i0Ref + lit b
        candJ = readTRefLive j0Ref + lit b
    whenST (candI .<= readTRefLive maxIRef .&& castT candI .<= readTRefLive yRef) (writeTRef i0Ref candI)
    whenST (candJ .<= readTRefLive maxJRef .&& castT candJ .<= readTRefLive xRef) (writeTRef j0Ref candJ)
  let i0 = readTRefLive i0Ref
      j0 = readTRefLive j0Ref
  i1Ref <- newTRef (select (i0 + 1 .<= readTRefLive maxIRef) (i0 + 1) i0)
  j1Ref <- newTRef (select (j0 + 1 .<= readTRefLive maxJRef) (j0 + 1) j0)
  fyRef <- newTRef (readTRefLive yRef - castT i0)
  fxRef <- newTRef (readTRefLive xRef - castT j0)
  let i1 = readTRefLive i1Ref
      j1 = readTRefLive j1Ref
      fx = readTRefLive fxRef
      fy = readTRefLive fyRef
  v0Ref <- newTRef (sampleAt i0 j0 + fx * (sampleAt i0 j1 - sampleAt i0 j0))
  v1Ref <- newTRef (sampleAt i1 j0 + fx * (sampleAt i1 j1 - sampleAt i1 j0))
  pure (readTRefLive v0Ref + fy * (readTRefLive v1Ref - readTRefLive v0Ref))

-- | Pure bilinear interpolation of a 2D 'Grid2D' table at @(y, x)@.
bilinearSample ::
  Expr Int64 ->
  Expr Int64 ->
  Tab Grid2D (Expr Double) ->
  Expr Double ->
  Expr Double ->
  Expr Double
bilinearSample hE wE tab =
  bilinearWith (hE - 1) (wE - 1) (\r c -> tab ! ixPair (ixFromOrd r) (ixFromOrd c))

-- | Exact staggered MAC velocity divergence @du_x/dx + du_y/dy@.
macDivergence :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
macDivergence ux uy = forIx @Grid2D $ \p ->
  let r = ixOrd (ixFst p)
      c = ixOrd (ixSnd p)
   in (macUxRight ux r c - macUxLeft ux r c) + (macUyDown uy r c - macUyUp uy r c)

-- | Single Jacobi Poisson relaxation sweep: @p' = 0.25 * (sum_neighbors(p) - div)@.
jacobiStep :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
jacobiStep divT pTab = forIx @Grid2D $ \p ->
  let r = ixOrd (ixFst p)
      c = ixOrd (ixSnd p)
      nbrs = atGrid pTab (r + 1) c + atGrid pTab (r - 1) c + atGrid pTab r (c + 1) + atGrid pTab r (c - 1)
   in 0.25 * (nbrs - (divT ! p))

-- | Subtract MAC pressure gradient from staggered @(ux, uy)@ with zero wall normal flow.
projectUx, projectUy :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
projectUx pTab ux = forIx @Grid2D $ \p ->
  let r = ixOrd (ixFst p)
      c = ixOrd (ixSnd p)
   in select (c .< gridW - 1) ((ux ! p) - (atGrid pTab r (c + 1) - (pTab ! p))) 0.0
projectUy pTab uy = forIx @Grid2D $ \p ->
  let r = ixOrd (ixFst p)
      c = ixOrd (ixSnd p)
   in select (r .< gridH - 1) ((uy ! p) - (atGrid pTab (r + 1) c - (pTab ! p))) 0.0

-- | Iterative Jacobi Poisson solver (uses minimal 'TensorST' for dynamic @"JacobiPairs"@).
jacobiSolve :: Expr Bool -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
jacobiSolve active divT pInit = runTensorST $ do
  p0 <- newMTab pInit
  p1 <- newMTab (forIx @Grid2D (const 0.0))
  whenST active $
    forST_ @('IxDyn "JacobiPairs") $ \_ -> do
      let step src dst = forST_ @Grid2D (\p -> writeMTab dst p (jacobiStep divT (liveMTab src) ! p))
      step p0 p1
      step p1 p0
  freezeMTab p0

-- | Full MAC pressure projection returning @(uxProj, uyProj, pNext, preDiv)@.
projectVelocity ::
  Expr Bool ->
  Tab Grid2D (Expr Double) ->
  Tab Grid2D (Expr Double) ->
  Tab Grid2D (Expr Double) ->
  (Tab Grid2D (Expr Double), Tab Grid2D (Expr Double), Tab Grid2D (Expr Double), Tab Grid2D (Expr Double))
projectVelocity active ux uy p0 =
  let divT = shareTab (macDivergence ux uy)
      pNext = shareTab (jacobiSolve active divT p0)
      uxP = shareTab (forIx @Grid2D (\p -> select active (projectUx pNext ux ! p) (ux ! p)))
      uyP = shareTab (forIx @Grid2D (\p -> select active (projectUy pNext uy ! p) (uy ! p)))
   in (uxP, uyP, pNext, divT)

-- | Semi-Lagrangian backward MAC velocity advection.
advectMacUx, advectMacUy :: Expr Double -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
advectMacUx dt ux uy = forIx @Grid2D $ \p ->
  let r = ixOrd (ixFst p)
      c = ixOrd (ixSnd p)
      c1 = minE (gridW - 1) (c + 1)
      uyAtU = 0.25 * (macUyUp uy r c + macUyUp uy r c1 + macUyDown uy r c + macUyDown uy r c1)
      sampleUx ri js =
        let j = js - 1
         in select (j .>= 0 .&& j .< gridW - 1) (ux ! ixPair (ixFromOrd (clampIx gridH ri)) (ixFromOrd (clampIx (gridW - 1) j))) 0.0
      uAdv = bilinearWith (gridH - 1) gridW sampleUx (castT r - dt * uyAtU) (castT (c + 1) - dt * (ux ! p))
   in select (c .< gridW - 1) uAdv 0.0
advectMacUy dt ux uy = forIx @Grid2D $ \p ->
  let r = ixOrd (ixFst p)
      c = ixOrd (ixSnd p)
      r1 = minE (gridH - 1) (r + 1)
      uxAtV = 0.25 * (macUxLeft ux r c + macUxRight ux r c + macUxLeft ux r1 c + macUxRight ux r1 c)
      sampleUy is ci =
        let i = is - 1
         in select (i .>= 0 .&& i .< gridH - 1) (uy ! ixPair (ixFromOrd (clampIx (gridH - 1) i)) (ixFromOrd (clampIx gridW ci))) 0.0
      vAdv = bilinearWith gridH (gridW - 1) sampleUy (castT (r + 1) - dt * (uy ! p)) (castT c - dt * uxAtV)
   in select (r .< gridH - 1) vAdv 0.0

-- | Van Leer harmonic-mean TVD slope limiter and conservative finite-volume fluxes.
vanLeerSlope :: Expr Double -> Expr Double -> Expr Double
vanLeerSlope a b =
  let ab = a * b
      denom = a + b
      ok = ab .> 0.0 .&& abs denom .> 1.0e-30
   in select ok ((2.0 * ab) / select ok denom 1.0) 0.0

vanLeerFluxX, vanLeerFluxY :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
vanLeerFluxX ux dye = forIx @Grid2D $ \p ->
  let r = ixOrd (ixFst p)
      c = ixOrd (ixSnd p)
      dL2 = atGrid dye r (c - 1)
      dL1 = dye ! p
      dR1 = atGrid dye r (c + 1)
      dR2 = atGrid dye r (c + 2)
      uF = ux ! p
      dFace = select (uF .>= 0.0) (dL1 + 0.5 * vanLeerSlope (dL1 - dL2) (dR1 - dL1)) (dR1 - 0.5 * vanLeerSlope (dR1 - dL1) (dR2 - dR1))
   in select (c .< gridW - 1) (uF * dFace) 0.0
vanLeerFluxY uy dye = forIx @Grid2D $ \p ->
  let r = ixOrd (ixFst p)
      c = ixOrd (ixSnd p)
      dT2 = atGrid dye (r - 1) c
      dT1 = dye ! p
      dB1 = atGrid dye (r + 1) c
      dB2 = atGrid dye (r + 2) c
      vF = uy ! p
      dFace = select (vF .>= 0.0) (dT1 + 0.5 * vanLeerSlope (dT1 - dT2) (dB1 - dT1)) (dB1 - 0.5 * vanLeerSlope (dB1 - dT1) (dB2 - dB1))
   in select (r .< gridH - 1) (vF * dFace) 0.0

fvUpdate :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Expr Double -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
fvUpdate fx fy dtStep src = forIx @Grid2D $ \p ->
  let r = ixOrd (ixFst p)
      c = ixOrd (ixSnd p)
      divF = (macUxRight fx r c - macUxLeft fx r c) + (macUyDown fy r c - macUyUp fy r c)
   in (src ! p) - dtStep * divF

-- | Conservative finite-volume SSP-RK2 dye advection with adaptive CFL substepping.
advectDyeCFL :: Expr Double -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
advectDyeCFL dt ux uy dyeInit =
  let maxOut =
        maxIx @Grid2D $ \p ->
          let r = ixOrd (ixFst p)
              c = ixOrd (ixSnd p)
              pos z = maxE 0.0 z
           in pos (macUxRight ux r c) + pos (-macUxLeft ux r c) + pos (macUyDown uy r c) + pos (-macUyUp uy r c)
   in runTensorST $ do
        dye <- newMTab dyeInit
        dyeStage <- newMTab (forIx @Grid2D (const 0.0))
        dyeTmp <- newMTab (forIx @Grid2D (const 0.0))
        fxTab <- newMTab (forIx @Grid2D (const 0.0))
        fyTab <- newMTab (forIx @Grid2D (const 0.0))
        tRemRef <- newTRef dt
        subIterRef <- newTRef (0 :: Expr Int64)
        let writeGrid m tab = forST_ @Grid2D (\p -> writeMTab m p (tab ! p))
            fluxStep src dst stepSz = do
              writeGrid fxTab (vanLeerFluxX ux (liveMTab src))
              writeGrid fyTab (vanLeerFluxY uy (liveMTab src))
              writeGrid dst (fvUpdate (liveMTab fxTab) (liveMTab fyTab) stepSz (liveMTab src))
        whileST (readTRefLive tRemRef .> 1.0e-12 * dt .&& readTRefLive subIterRef .< 4096) $ do
          tRem <- readTRef tRemRef
          let dtStep = select (tRem * maxOut .<= 0.30) tRem (0.30 / select (maxOut .> 1.0e-12) maxOut 1.0)
          fluxStep dye dyeStage dtStep
          fluxStep dyeStage dyeTmp dtStep
          writeGrid dye (forIx (\p -> 0.5 * ((liveMTab dye ! p) + (liveMTab dyeTmp ! p))))
          writeTRef tRemRef (tRem - dtStep)
          modifyTRef subIterRef (+ 1)
        freezeMTab dye

--------------------------------------------------------------------------------
-- Jet Forcing, Single Timestep, and Finalization
--------------------------------------------------------------------------------

jetGaussians :: Expr Double -> Expr Double -> (Expr Double, Expr Double)
jetGaussians y x =
  let hF = castT gridH
      wF = castT gridW
      rad = 0.09 * minE hF wF
      invR2 = 1.0 / (rad * rad)
      g1 = exp (-((y - 0.44 * hF) * (y - 0.44 * hF) + (x - 0.22 * wF) * (x - 0.22 * wF)) * invR2)
      g2 = exp (-((y - 0.56 * hF) * (y - 0.56 * hF) + (x - 0.78 * wF) * (x - 0.78 * wF)) * invR2)
   in (g1, g2)

initStateTensor :: Expr Double -> Tab FluidState (Expr Double)
initStateTensor injectStepsD = forIx $ \ix ->
  let ch = ixOrd (ixFst ix)
      p = ixSnd ix
      (g1, g2) = jetGaussians (castT (ixOrd (ixFst p))) (castT (ixOrd (ixSnd p)))
      dye0 = select (injectStepsD .<= 0.0) (g1 + g2) 0.0
   in select (ch .== 2) dye0 0.0

-- | Single Eulerian Stable Fluids timestep returning @(nextState, [preRmsDiv, dyeMass])@.
fluidStepTensor ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab FluidState (Expr Double) ->
  Tab ('IxSum FluidState ('IxFin 2)) (Expr Double)
fluidStepTensor dt forceMag injectStepsD stepIdx st =
  let plane k = forIx @Grid2D (\p -> st ! ixPair (ixConst k) p)
      ux0 = plane 0
      uy0 = plane 1
      dye0 = plane 2
      p0 = plane 3
      isInj = castT stepIdx .< injectStepsD
      fScale = forceMag * (castT gridW / 64.0)

      -- 1. Optional opposing jet forcing & dye injection + projection.
      uxForced = shareTab $ forIx @Grid2D $ \p ->
        let (g1, g2) = jetGaussians (castT (ixOrd (ixFst p))) (castT (ixOrd (ixSnd p)) + 0.5)
            uNew = (ux0 ! p) + fScale * (g1 - g2)
         in select isInj (select (ixOrd (ixSnd p) .< gridW - 1) uNew 0.0) (ux0 ! p)
      uyForced = shareTab $ forIx @Grid2D $ \p ->
        let (g1, g2) = jetGaussians (castT (ixOrd (ixFst p)) + 0.5) (castT (ixOrd (ixSnd p)))
            vNew = (uy0 ! p) + 0.20 * fScale * (g1 - g2)
         in select isInj (select (ixOrd (ixFst p) .< gridH - 1) vNew 0.0) (uy0 ! p)
      dye1 = shareTab $ forIx @Grid2D $ \p ->
        let (g1, g2) = jetGaussians (castT (ixOrd (ixFst p))) (castT (ixOrd (ixSnd p)))
         in select isInj ((dye0 ! p) + 0.14 * (g1 + g2)) (dye0 ! p)
      (ux1, uy1, p1, _) = projectVelocity isInj uxForced uyForced p0

      -- 2. Semi-Lagrangian velocity advection & 3. Pressure projection.
      uxAdv = shareTab (advectMacUx dt ux1 uy1)
      uyAdv = shareTab (advectMacUy dt ux1 uy1)
      (ux2, uy2, p2, preDiv) = projectVelocity trueT uxAdv uyAdv p1

      -- 4. Conservative Van Leer TVD + SSP-RK2 dye advection.
      dye2 = shareTab (advectDyeCFL dt ux2 uy2 dye1)

      nCells = castT (gridH * gridW)
      preRmsDiv = sqrt (sumIx @Grid2D (\p -> let d = preDiv ! p in d * d) / nCells)
      dyeMass = sumIx @Grid2D (\p -> dye2 ! p)
      nextSt = forIx @FluidState $ \ix ->
        tabFromList @('IxFin 4) [ux2 ! ixSnd ix, uy2 ! ixSnd ix, dye2 ! ixSnd ix, p2 ! ixSnd ix] ! ixFst ix
      diags = tabFromList @('IxFin 2) [preRmsDiv, dyeMass]
   in forIx (\ix -> ixCase ix (nextSt !) (diags !))

-- | Compute cell-centered velocities, vorticity, and post-projection RMS divergence.
fluidFinalizeTensor :: Tab FluidState (Expr Double) -> Tab FluidFinalOut (Expr Double)
fluidFinalizeTensor st =
  let ux = forIx @Grid2D (\p -> st ! ixPair (ixConst 0) p)
      uy = forIx @Grid2D (\p -> st ! ixPair (ixConst 1) p)
      uxC = shareTab $ forIx @Grid2D (\p -> 0.5 * (macUxRight ux (ixOrd (ixFst p)) (ixOrd (ixSnd p)) + macUxLeft ux (ixOrd (ixFst p)) (ixOrd (ixSnd p))))
      uyC = shareTab $ forIx @Grid2D (\p -> 0.5 * (macUyDown uy (ixOrd (ixFst p)) (ixOrd (ixSnd p)) + macUyUp uy (ixOrd (ixFst p)) (ixOrd (ixSnd p))))
      vort = shareTab $ forIx @Grid2D $ \p ->
        let r = ixOrd (ixFst p)
            c = ixOrd (ixSnd p)
         in 0.5 * (atGrid uyC r (c + 1) - atGrid uyC r (c - 1)) - 0.5 * (atGrid uxC (r + 1) c - atGrid uxC (r - 1) c)
      postDiv = macDivergence ux uy
      postRms = sqrt (sumIx @Grid2D (\p -> let d = postDiv ! p in d * d) / castT (gridH * gridW))
   in forIx $ \ix ->
        ixCase
          ix
          (\cp -> tabFromList @('IxFin 3) [uxC ! ixSnd cp, uyC ! ixSnd cp, vort ! ixSnd cp] ! ixFst cp)
          (const postRms)

--------------------------------------------------------------------------------
-- Host Runner & Output
--------------------------------------------------------------------------------

runFluidSim :: CommonOpts -> FluidConfig -> IO FluidResult
runFluidSim opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let h = fcHeight cfg
      w = fcWidth cfg
      n = h * w
      jacobiPairs = max 1 ((fcJacobiIters cfg + 1) `div` 2)
      dEnv = bindDim "H" h . bindDim "W" w . bindDim "JacobiPairs" jacobiPairs $ emptyDimEnv
      injD = fromIntegral (fcInjectSteps cfg) :: Double

  initSt <- runTensorWith opts bCfg dEnv initStateTensor injD
  (finalSt, diags) <-
    runIterateWithCtx @('IxFin 3) @FluidState @('IxFin 2)
      opts
      bCfg
      dEnv
      (fcSteps cfg)
      (\t ctx st -> fluidStepTensor (ctx ! ixConst 0) (ctx ! ixConst 1) (ctx ! ixConst 2) t st)
      (VS.fromList [fcDt cfg, fcForceMag cfg, injD])
      initSt
  finOut <- runTensorWith opts bCfg dEnv fluidFinalizeTensor finalSt

  let dyeVec = VS.slice (2 * n) n finalSt
      uxVec = VS.slice 0 n finOut
      uyVec = VS.slice n n finOut
      vortVec = VS.slice (2 * n) n finOut
      postDiv = finOut VS.! (3 * n)
      lastStep = fcSteps cfg - 1
      preDiv = diags VS.! (2 * lastStep)
      massFinal = diags VS.! (2 * lastStep + 1)
      massPost =
        if fcInjectSteps cfg <= 0
          then VS.sum (VS.slice (2 * n) n initSt)
          else diags VS.! (2 * min (fcInjectSteps cfg - 1) lastStep + 1)
      relDrift = if massPost > 1.0e-12 then abs (massFinal - massPost) / massPost else 0.0
  pure
    FluidResult
      { frWidth = w,
        frHeight = h,
        frDye = dyeVec,
        frUx = uxVec,
        frUy = uyVec,
        frVorticity = vortVec,
        frPreProjDiv = preDiv,
        frPostProjDiv = postDiv,
        frDyeMassPostInject = massPost,
        frDyeMassFinal = massFinal,
        frMassRelDrift = relDrift
      }

normalizeNonNeg :: VS.Vector Double -> VS.Vector Double
normalizeNonNeg v =
  let mx = if VS.null v then 1.0 else VS.maximum v
      sc = if mx > 1.0e-12 then 1.0 / mx else 1.0
   in VS.map (max 0.0 . min 1.0 . (* sc)) v

normalizeSigned :: VS.Vector Double -> VS.Vector Double
normalizeSigned v =
  let mx = if VS.null v then 1.0 else VS.maximum (VS.map abs v)
      sc = if mx > 1.0e-12 then 0.5 / mx else 0.0
   in VS.map (\x -> max 0.0 (min 1.0 (0.5 + x * sc))) v

fmtFixed, fmtSci :: Int -> Double -> String
fmtFixed n x = showFFloat (Just n) (if x == 0.0 then 0.0 else x) ""
fmtSci n x = showEFloat (Just n) (if x == 0.0 then 0.0 else x) ""

runWith :: CommonOpts -> FluidConfig -> IO ()
runWith opts cfg = do
  res <- runFluidSim opts cfg
  outDir <- ensureOutputDir opts
  let w = frWidth res
      h = frHeight res
  writePNGViridis (outDir </> "fluidsim_dye.png") w h (normalizeNonNeg (frDye res))
  writePNGViridis (outDir </> "fluidsim_vorticity.png") w h (normalizeSigned (frVorticity res))
  putStrLn "=== Janus 2D Eulerian Fluid Simulation (Stable Fluids) ==="
  putStrLn ("grid: " ++ show w ++ "x" ++ show h)
  putStrLn ("steps: " ++ show (fcSteps cfg))
  putStrLn ("jacobi_iters: " ++ show (2 * max 1 ((fcJacobiIters cfg + 1) `div` 2)))
  putStrLn ("pre_projection_div: " ++ fmtSci 6 (frPreProjDiv res))
  putStrLn ("divergence: " ++ fmtSci 6 (frPostProjDiv res))
  putStrLn ("dye_mass_post_inject: " ++ fmtFixed 6 (frDyeMassPostInject res))
  putStrLn ("conservation_rel_drift: " ++ fmtSci 6 (frMassRelDrift res))
  putStrLn ("dye_mass: " ++ fmtFixed 6 (frDyeMassFinal res))

run :: CommonOpts -> IO ()
run opts = runWith opts defaultFluidConfig
