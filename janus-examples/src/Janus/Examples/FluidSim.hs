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
-- 'vanLeerFaceX', 'vanLeerFaceY', 'fvStep', 'vorticityField') and iterative
-- inner solvers ('jacobiSolve', 'advectDyeCFL' via 'whileTabWith') are written
-- purely functionally as @Tab Grid2D -> Tab Grid2D@ transformations, stepped
-- across timesteps via 'Common.Tensor.runIterateWithCtx'.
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

import Control.Monad (when)
import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts,
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.Tensor
  ( clampE,
    maxE,
    minE,
  )
import Janus.Tensor
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

-- | 2D dynamic grid index set @(H, W)@.
type Grid2D = IxProd (IxDyn "H") (IxDyn "W")

-- | Packed 4-field Eulerian state @(ux, uy, dye, pressure)@.
type FluidState = IxProd (IxFin 4) Grid2D

-- | Finalized visualization & divergence output: @(uxCenter, uyCenter, vorticity)@ + @postRmsDiv@.
type FluidFinalOut = IxSum (IxProd (IxFin 3) Grid2D) IxUnit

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
gridH = shapeSize @(IxDyn "H")
gridW = shapeSize @(IxDyn "W")

clampIx :: Expr Int64 -> Expr Int64 -> Expr Int64
clampIx hi i = select (i .< 0) 0 (select (i .>= hi) (hi - 1) i)

atGrid :: Tab Grid2D (Expr Double) -> Expr Int64 -> Expr Int64 -> Expr Double
atGrid tab r c = tab ! IxPair (IxOrd (clampIx gridH r)) (IxOrd (clampIx gridW c))

-- | Staggered MAC face velocity lookups (zero on outer solid walls).
macUxRight, macUxLeft, macUyDown, macUyUp :: Tab Grid2D (Expr Double) -> Expr Int64 -> Expr Int64 -> Expr Double
macUxRight u r c = select (c .< gridW - 1) (u ! IxPair (IxOrd r) (IxOrd c)) 0.0
macUxLeft u r c = select (c .> 0) (u ! IxPair (IxOrd r) (IxOrd (select (c .> 0) (c - 1) 0))) 0.0
macUyDown v r c = select (r .< gridH - 1) (v ! IxPair (IxOrd r) (IxOrd c)) 0.0
macUyUp v r c = select (r .> 0) (v ! IxPair (IxOrd (select (r .> 0) (r - 1) 0)) (IxOrd c)) 0.0

-- | Clamped integer @floor(x)@ for @[0, maxIdx]@ using native 'floorT' and 'castT'.
floorClampedInt64 :: Expr Int64 -> Expr Double -> Expr Int64
floorClampedInt64 maxIdx x = castT (floorT (clampE 0.0 (castT maxIdx) x))

-- | Pure bilinear interpolation over a grid lookup function using native
-- 'floorT' and 'castT' (shared automatically via IR scalar CSE).
bilinearWith ::
  Expr Int64 ->
  Expr Int64 ->
  (Expr Int64 -> Expr Int64 -> Expr Double) ->
  Expr Double ->
  Expr Double ->
  Expr Double
bilinearWith maxI maxJ sampleAt y0 x0 =
  let y = clampE 0.0 (castT maxI) y0
      x = clampE 0.0 (castT maxJ) x0
      i0 = castT (floorT y) :: Expr Int64
      j0 = castT (floorT x) :: Expr Int64
      i1 = minE maxI (i0 + 1)
      j1 = minE maxJ (j0 + 1)
      fy = y - castT i0
      fx = x - castT j0
      v0 = sampleAt i0 j0 + fx * (sampleAt i0 j1 - sampleAt i0 j0)
      v1 = sampleAt i1 j0 + fx * (sampleAt i1 j1 - sampleAt i1 j0)
   in v0 + fy * (v1 - v0)

-- | Pure bilinear interpolation of a 2D 'Grid2D' table at @(y, x)@.
bilinearSample ::
  Expr Int64 ->
  Expr Int64 ->
  Tab Grid2D (Expr Double) ->
  Expr Double ->
  Expr Double ->
  Expr Double
bilinearSample hE wE tab =
  bilinearWith (hE - 1) (wE - 1) (\r c -> tab ! IxPair (IxOrd r) (IxOrd c))

-- | Exact staggered MAC velocity divergence @du_x/dx + du_y/dy@.
macDivergence :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
macDivergence ux uy = forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
  (macUxRight ux r c - macUxLeft ux r c) + (macUyDown uy r c - macUyUp uy r c)

-- | Single Jacobi Poisson relaxation sweep: @p' = 0.25 * (sum_neighbors(p) - div)@.
jacobiStep :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
jacobiStep divT pTab = forIx @Grid2D $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
  let nbrs = atGrid pTab (r + 1) c + atGrid pTab (r - 1) c + atGrid pTab r (c + 1) + atGrid pTab r (c - 1)
   in 0.25 * (nbrs - (divT ! p))

-- | Subtract MAC pressure gradient from staggered @(ux, uy)@ with zero wall normal flow.
projectUx, projectUy :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
projectUx pTab ux = forIx @Grid2D $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
  select (c .< gridW - 1) ((ux ! p) - (atGrid pTab r (c + 1) - (pTab ! p))) 0.0
projectUy pTab uy = forIx @Grid2D $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
  select (r .< gridH - 1) ((uy ! p) - (atGrid pTab (r + 1) c - (pTab ! p))) 0.0

-- | Purely functional iterative Jacobi Poisson solver via 'whileTabWith'
-- (parallel across @Grid2D@ on C and CUDA; performs zero iterations when
-- @active@ is 'False').
jacobiSolve :: Expr Bool -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
jacobiSolve active divT pInit =
  let nIters = 2 * shapeSize @(IxDyn "JacobiPairs")
   in whileTabWith @Double
        (0 :: Expr Int64, pInit)
        (\(it, _) -> active .&& it .< nIters)
        (\(it, p) -> (it + 1, jacobiStep divT p))
        snd

-- | Full MAC pressure projection returning @(uxProj, uyProj, pNext, preDiv)@.
projectVelocity ::
  Expr Bool ->
  Tab Grid2D (Expr Double) ->
  Tab Grid2D (Expr Double) ->
  Tab Grid2D (Expr Double) ->
  (Tab Grid2D (Expr Double), Tab Grid2D (Expr Double), Tab Grid2D (Expr Double), Tab Grid2D (Expr Double))
projectVelocity active ux uy p0 =
  let divT = macDivergence ux uy
      pNext = jacobiSolve active divT p0
      uxP = forIx @Grid2D (\p -> select active (projectUx pNext ux ! p) (ux ! p))
      uyP = forIx @Grid2D (\p -> select active (projectUy pNext uy ! p) (uy ! p))
   in (uxP, uyP, pNext, divT)

-- | Semi-Lagrangian backward MAC velocity advection.
advectMacUx, advectMacUy :: Expr Double -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
advectMacUx dt ux uy = forIx @Grid2D $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
  let c1 = minE (gridW - 1) (c + 1)
      uyAtU = 0.25 * (macUyUp uy r c + macUyUp uy r c1 + macUyDown uy r c + macUyDown uy r c1)
      sampleUx ri js =
        let j = js - 1
         in select (j .>= 0 .&& j .< gridW - 1) (ux ! IxPair (IxOrd (clampIx gridH ri)) (IxOrd (clampIx (gridW - 1) j))) 0.0
      uAdv = bilinearWith (gridH - 1) gridW sampleUx (castT r - dt * uyAtU) (castT (c + 1) - dt * (ux ! p))
   in select (c .< gridW - 1) uAdv 0.0
advectMacUy dt ux uy = forIx @Grid2D $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
  let r1 = minE (gridH - 1) (r + 1)
      uxAtV = 0.25 * (macUxLeft ux r c + macUxRight ux r c + macUxLeft ux r1 c + macUxRight ux r1 c)
      sampleUy is ci =
        let i = is - 1
         in select (i .>= 0 .&& i .< gridH - 1) (uy ! IxPair (IxOrd (clampIx (gridH - 1) i)) (IxOrd (clampIx gridW ci))) 0.0
      vAdv = bilinearWith gridH (gridW - 1) sampleUy (castT (r + 1) - dt * (uy ! p)) (castT c - dt * uxAtV)
   in select (r .< gridH - 1) vAdv 0.0

-- | Van Leer harmonic-mean TVD slope limiter and conservative finite-volume fluxes.
vanLeerSlope :: Expr Double -> Expr Double -> Expr Double
vanLeerSlope a b =
  let ab = a * b
      denom = a + b
      ok = ab .> 0.0 .&& abs denom .> 1.0e-30
   in select ok ((2.0 * ab) / select ok denom 1.0) 0.0

vanLeerFaceX :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Expr Int64 -> Expr Int64 -> Expr Double
vanLeerFaceX ux dye r c =
  let cSafe = clampIx gridW c
      dL2 = atGrid dye r (cSafe - 1)
      dL1 = atGrid dye r cSafe
      dR1 = atGrid dye r (cSafe + 1)
      dR2 = atGrid dye r (cSafe + 2)
      uF = ux ! IxPair (IxOrd r) (IxOrd cSafe)
      dFace = select (uF .>= 0.0) (dL1 + 0.5 * vanLeerSlope (dL1 - dL2) (dR1 - dL1)) (dR1 - 0.5 * vanLeerSlope (dR1 - dL1) (dR2 - dR1))
   in select (c .>= 0 .&& c .< gridW - 1) (uF * dFace) 0.0

vanLeerFaceY :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Expr Int64 -> Expr Int64 -> Expr Double
vanLeerFaceY uy dye r c =
  let rSafe = clampIx gridH r
      dT2 = atGrid dye (rSafe - 1) c
      dT1 = atGrid dye rSafe c
      dB1 = atGrid dye (rSafe + 1) c
      dB2 = atGrid dye (rSafe + 2) c
      vF = uy ! IxPair (IxOrd rSafe) (IxOrd c)
      dFace = select (vF .>= 0.0) (dT1 + 0.5 * vanLeerSlope (dT1 - dT2) (dB1 - dT1)) (dB1 - 0.5 * vanLeerSlope (dB1 - dT1) (dB2 - dB1))
   in select (r .>= 0 .&& r .< gridH - 1) (vF * dFace) 0.0

fvStep :: Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Expr Double -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
fvStep ux uy dtStep src =
  let fluxX = letTab $ forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) -> vanLeerFaceX ux src r c
      fluxY = letTab $ forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) -> vanLeerFaceY uy src r c
   in forIx @Grid2D $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
        let fxR = fluxX ! p
            fxL = select (c .> 0) (fluxX ! IxPair (IxOrd r) (IxOrd (c - 1))) 0.0
            fyD = fluxY ! p
            fyU = select (r .> 0) (fluxY ! IxPair (IxOrd (r - 1)) (IxOrd c)) 0.0
            divF = (fxR - fxL) + (fyD - fyU)
         in (src ! p) - dtStep * divF

-- | Purely functional conservative finite-volume SSP-RK2 dye advection with
-- adaptive CFL substepping via 2-phase 'whileTabWith' (parallel across @Grid2D@
-- on C and CUDA).
advectDyeCFL :: Expr Double -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double) -> Tab Grid2D (Expr Double)
advectDyeCFL dt ux uy dyeInit =
  let outflow =
        forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
          let pos z = maxE 0.0 z
           in pos (macUxRight ux r c) + pos (-macUxLeft ux r c) + pos (macUyDown uy r c) + pos (-macUyUp uy r c)
      maxOutTab = letTab $ contractWith @TropicalMaxSR $ sumOver $ \r c -> ind outflow r c
      maxOut = maxOutTab ! IxUnit
      initSt = ((dt, 0 :: Expr Int64, 0 :: Expr Int64, dt), (dyeInit, forIx @Grid2D (const 0.0)))
      cond ((tRem, subIter, phase, _), _) =
        (phase .== 1) .|| (tRem .> 1.0e-12 * dt .&& subIter .< 4096)
      step ((tRem, subIter, phase, dtCur), (dye, dyeStage)) =
        let dtStep = select (tRem * maxOut .<= 0.30) tRem (0.30 / select (maxOut .> 1.0e-12) maxOut 1.0)
            isP0 = phase .== 0
            activeDt = select isP0 dtStep dtCur
            activeSrc = letTab $ forIx @Grid2D (\p -> select isP0 (dye ! p) (dyeStage ! p))
            fvOut = fvStep ux uy activeDt activeSrc
            dyeNext = forIx @Grid2D (\p -> ifT isP0 (dye ! p) (0.5 * ((dye ! p) + (fvOut ! p))))
            dyeStageNext = forIx @Grid2D (\p -> ifT isP0 (fvOut ! p) (dyeStage ! p))
            tRemNext = select isP0 tRem (tRem - dtCur)
            subIterNext = select isP0 subIter (subIter + 1)
            phaseNext = select isP0 1 0
            dtCurNext = select isP0 dtStep dtCur
         in ((tRemNext, subIterNext, phaseNext, dtCurNext), (dyeNext, dyeStageNext))
   in whileTabWith @Double initSt cond step (fst . snd)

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
initStateTensor injectStepsD = forIx $ \(IxTriple (IxOrd ch) (IxOrd r) (IxOrd c)) ->
  let (g1, g2) = jetGaussians (castT r) (castT c)
      dye0 = select (injectStepsD .<= 0.0) (g1 + g2) 0.0
   in select (ch .== 2) dye0 0.0

-- | Single Eulerian Stable Fluids timestep returning @(nextState, [preRmsDiv, dyeMass])@.
fluidStepTensor ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab FluidState (Expr Double) ->
  Tab (IxSum FluidState (IxFin 2)) (Expr Double)
fluidStepTensor dt forceMag injectStepsD stepIdx st =
  let plane k = forIx @Grid2D (\p -> st ! IxPair (IxConst k) p)
      ux0 = plane 0
      uy0 = plane 1
      dye0 = plane 2
      p0 = plane 3
      isInj = castT stepIdx .< injectStepsD
      fScale = forceMag * (castT gridW / 64.0)

      -- 1. Optional opposing jet forcing & dye injection + projection.
      uxForced = forIx @Grid2D $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
        let (g1, g2) = jetGaussians (castT r) (castT c + 0.5)
            uNew = (ux0 ! p) + fScale * (g1 - g2)
         in select isInj (select (c .< gridW - 1) uNew 0.0) (ux0 ! p)
      uyForced = forIx @Grid2D $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
        let (g1, g2) = jetGaussians (castT r + 0.5) (castT c)
            vNew = (uy0 ! p) + 0.20 * fScale * (g1 - g2)
         in select isInj (select (r .< gridH - 1) vNew 0.0) (uy0 ! p)
      dye1 = forIx @Grid2D $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
        let (g1, g2) = jetGaussians (castT r) (castT c)
         in select isInj ((dye0 ! p) + 0.14 * (g1 + g2)) (dye0 ! p)
      (ux1, uy1, p1, _) = projectVelocity isInj uxForced uyForced p0

      -- 2. Semi-Lagrangian velocity advection & 3. Pressure projection.
      uxAdv = advectMacUx dt ux1 uy1
      uyAdv = advectMacUy dt ux1 uy1
      (ux2, uy2, p2, preDiv) = projectVelocity trueT uxAdv uyAdv p1

      -- 4. Conservative Van Leer TVD + SSP-RK2 dye advection.
      dye2 = advectDyeCFL dt ux2 uy2 dye1

      nCells = castT (gridH * gridW)
      preRmsDiv = sqrt (sumIx @Grid2D (\p -> let d = preDiv ! p in d * d) / nCells)
      dyeMass = sumIx @Grid2D (\p -> dye2 ! p)
      nextSt = forIx @FluidState $ \(IxPair ch p) ->
        tabFromList @(IxFin 4) [ux2 ! p, uy2 ! p, dye2 ! p, p2 ! p] ! ch
      diags = letTab (tabFromList @(IxFin 2) [preRmsDiv, dyeMass])
   in concatTab nextSt diags

-- | Compute cell-centered velocities, vorticity, and post-projection RMS divergence.
fluidFinalizeTensor :: Tab FluidState (Expr Double) -> Tab FluidFinalOut (Expr Double)
fluidFinalizeTensor st =
  let ux = forIx @Grid2D (\p -> st ! IxPair (IxConst 0) p)
      uy = forIx @Grid2D (\p -> st ! IxPair (IxConst 1) p)
      uxC = forIx @Grid2D (\(IxPair (IxOrd r) (IxOrd c)) -> 0.5 * (macUxRight ux r c + macUxLeft ux r c))
      uyC = forIx @Grid2D (\(IxPair (IxOrd r) (IxOrd c)) -> 0.5 * (macUyDown uy r c + macUyUp uy r c))
      vort = forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
        0.5 * (atGrid uyC r (c + 1) - atGrid uyC r (c - 1)) - 0.5 * (atGrid uxC (r + 1) c - atGrid uxC (r - 1) c)
      postDiv = macDivergence ux uy
      postRms = sqrt (sumIx @Grid2D (\p -> let d = postDiv ! p in d * d) / castT (gridH * gridW))
      fields = forIx @(IxProd (IxFin 3) Grid2D) $ \(IxPair ch p) ->
        tabFromList @(IxFin 3) [uxC ! p, uyC ! p, vort ! p] ! ch
      postRmsTab = letTab (forIx @IxUnit (\_ -> postRms))
   in concatTab fields postRmsTab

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
      dEnv = bindDim "Steps" (fcSteps cfg) . bindDim "H" h . bindDim "W" w . bindDim "JacobiPairs" jacobiPairs $ emptyDimEnv
      injD = fromIntegral (fcInjectSteps cfg) :: Double

  initMassVec :&: finalSt :&: diags :&: finOut <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \(ctx :: Tab (IxFin 3) (Expr Double)) ->
          let initSt = initStateTensor (ctx ! IxConst 2)
              dye0 = forIx @Grid2D (\p -> initSt ! IxPair (IxConst 2) p)
              initMass = contract $ sumOver $ \r c -> ind dye0 r c
              (finSt, ds) =
                iterateStepsWithCtx @(IxDyn "Steps")
                  (\t c st -> fluidStepTensor (c ! IxConst 0) (c ! IxConst 1) (c ! IxConst 2) t st)
                  ctx
                  initSt
              fOut = fluidFinalizeTensor finSt
           in initMass :&: finSt :&: ds :&: fOut
      )
      (VS.fromList [fcDt cfg, fcForceMag cfg, injD])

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
          then initMassVec VS.! 0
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
