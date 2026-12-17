{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

module ScaleBench.PDEAndPhysics
  ( pdeAndPhysicsBenches,
  )
where

import Control.Monad (forM_)
import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import Janus.Constraints (ExpJanus, withJanusType)
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Let (ExpLet (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor
import Janus.Tensor.AD (grad, hvp, valueAndGrad)
import Janus.Tensor.AD.Reverse (gradRev)
import Linear.V3 (cross)
import ScaleBench.Common
import Text.Printf (printf)

--------------------------------------------------------------------------------
-- 1. FluidSim (2D Eulerian Stable Fluids — MAC Stencils + Jacobi + Advection)
--------------------------------------------------------------------------------

type Grid2D = IxProd (IxDyn "H") (IxDyn "W")

type FluidState = IxProd (IxFin 4) Grid2D

fluidSimKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Int ->
  Double ->
  Double ->
  Tab (IxFin 4) (Expr a)
fluidSimKernel h w _nSteps jacobiIters dtD forceD =
  let hE = shapeSize @(IxDyn "H")
      wE = shapeSize @(IxDyn "W")
      dt = litF @a dtD
      forceMag = litF @a forceD
      clampIx hi i = select (i .< 0) 0 (select (i .>= hi) (hi - 1) i)
      atGrid tab r c = tab ! IxPair (IxOrd (clampIx hE r)) (IxOrd (clampIx wE c))
      macUxRight u r c = select (c .< wE - 1) (u ! IxPair (IxOrd r) (IxOrd c)) 0
      macUxLeft u r c = select (c .> 0) (u ! IxPair (IxOrd r) (IxOrd (select (c .> 0) (c - 1) 0))) 0
      macUyDown v r c = select (r .< hE - 1) (v ! IxPair (IxOrd r) (IxOrd c)) 0
      macUyUp v r c = select (r .> 0) (v ! IxPair (IxOrd (select (r .> 0) (r - 1) 0)) (IxOrd c)) 0
      bilinearWith maxI maxJ sampleAt y0 x0 =
        let y = clampE 0 (i64ToF maxI) y0
            x = clampE 0 (i64ToF maxJ) x0
            i0 = fToI64 (floorT y)
            j0 = fToI64 (floorT x)
            i1 = minE maxI (i0 + 1)
            j1 = minE maxJ (j0 + 1)
            fy = y - i64ToF i0
            fx = x - i64ToF j0
            v0 = sampleAt i0 j0 + fx * (sampleAt i0 j1 - sampleAt i0 j0)
            v1 = sampleAt i1 j0 + fx * (sampleAt i1 j1 - sampleAt i1 j0)
         in v0 + fy * (v1 - v0)
      bilinearSample tab = bilinearWith (hE - 1) (wE - 1) (\r c -> tab ! IxPair (IxOrd r) (IxOrd c))
      macDiv ux uy = forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
        (macUxRight ux r c - macUxLeft ux r c) + (macUyDown uy r c - macUyUp uy r c)
      jacobiStep divF p = forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
        let pL = atGrid p r (c - 1)
            pR = atGrid p r (c + 1)
            pU = atGrid p (r - 1) c
            pD = atGrid p (r + 1) c
         in litF 0.25 * (pL + pR + pU + pD - (divF ! IxPair (IxOrd r) (IxOrd c)))
      projectUx ux p = forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
        select (c .< wE - 1) ((ux ! IxPair (IxOrd r) (IxOrd c)) - (atGrid p r (c + 1) - atGrid p r c)) 0
      projectUy uy p = forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
        select (r .< hE - 1) ((uy ! IxPair (IxOrd r) (IxOrd c)) - (atGrid p (r + 1) c - atGrid p r c)) 0
      advectField ux uy field = forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
        let uC = litF 0.5 * (macUxLeft ux r c + macUxRight ux r c)
            vC = litF 0.5 * (macUyUp uy r c + macUyDown uy r c)
            srcY = i64ToF r - dt * vC
            srcX = i64ToF c - dt * uC
         in bilinearSample field srcY srcX
      pack4 ux uy dye p = forIx @FluidState $ \(IxPair (IxOrd ch) ij) ->
        select (ch .== 0) (ux ! ij) (select (ch .== 1) (uy ! ij) (select (ch .== 2) (dye ! ij) (p ! ij)))
      unpack4 st =
        ( forIx @Grid2D (\ij -> st ! IxPair (IxConst 0) ij),
          forIx @Grid2D (\ij -> st ! IxPair (IxConst 1) ij),
          forIx @Grid2D (\ij -> st ! IxPair (IxConst 2) ij),
          forIx @Grid2D (\ij -> st ! IxPair (IxConst 3) ij)
        )
      initSt = forIx @FluidState $ \(IxPair (IxOrd ch) (IxPair (IxOrd r) (IxOrd c))) ->
        let fy = i64ToF r / i64ToF hE - litF 0.5
            fx = i64ToF c / i64ToF wE - litF 0.5
            blob = exp (litF (-40.0) * (fx * fx + fy * fy))
         in select (ch .== 2) blob 0
      stepFn t st =
        let (ux0, uy0, dye0, p0) = unpack4 st
            injecting = t .< lit 15
            uxF = forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
              let fy = i64ToF r / i64ToF hE - litF 0.5
                  fx = i64ToF c / i64ToF wE - litF 0.25
                  jet = exp (litF (-80.0) * (fx * fx + fy * fy))
               in (ux0 ! IxPair (IxOrd r) (IxOrd c)) + select injecting (dt * forceMag * jet) 0
            dyeF = forIx @Grid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
              let fy = i64ToF r / i64ToF hE - litF 0.5
                  fx = i64ToF c / i64ToF wE - litF 0.25
                  jet = exp (litF (-80.0) * (fx * fx + fy * fy))
               in (dye0 ! IxPair (IxOrd r) (IxOrd c)) + select injecting (litF 0.5 * jet) 0
            uxAdv = letTab (advectField uxF uy0 uxF)
            uyAdv = letTab (advectField uxF uy0 uy0)
            dyeAdv = letTab (advectField uxF uy0 dyeF)
            divF = letTab (macDiv uxAdv uyAdv)
            pSol =
              whileTabWith
                @a
                (0 :: Expr Int64, p0)
                (\(k, _) -> k .< lit (fromIntegral jacobiIters))
                (\(k, p) -> (k + 1, jacobiStep divF p))
                snd
            uxProj = projectUx uxAdv pSol
            uyProj = projectUy uyAdv pSol
         in concatTab (pack4 uxProj uyProj dyeAdv pSol) (forIx @IxUnit (const 0))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @FluidState @IxUnit stepFn initSt
      (uxEnd, uyEnd, dyeEnd, pEnd) = unpack4 finalSt
      divEnd = macDiv uxEnd uyEnd
      rmsDiv = sqrt (sumIx @Grid2D (\ij -> let d = divEnd ! ij in d * d) / litF (fromIntegral (h * w)))
      dyeMass = sumIx @Grid2D (\ij -> dyeEnd ! ij)
      ke = litF 0.5 * sumIx @Grid2D (\ij -> let u = uxEnd ! ij; v = uyEnd ! ij in u * u + v * v)
      pNorm = sqrt (sumIx @Grid2D (\ij -> let p = pEnd ! ij in p * p) / litF (fromIntegral (h * w)))
   in tabFromList @(IxFin 4) [rmsDiv, dyeMass, ke, pNorm]

fluidSimBench :: BenchSpec
fluidSimBench =
  let h = 512
      w = 512
      steps = 360
      jacobi = 80
      cells = fromIntegral (h * w) :: Double
      -- Per step: 3 bilinear advections (~45 FLOP/cell, 5 reads+1 write) + 80 Jacobi (6 FLOP/cell, 2 reads+1 write) + div/proj
      estFlops = fromIntegral steps * cells * (3 * 45 + fromIntegral jacobi * 6 + 30)
      bytesPerElF64 = 8.0
      bytesPerElF32 = 4.0
      estMemOps = fromIntegral steps * cells * (3 * 5 + fromIntegral jacobi * 3 + 10)
      dEnv = bindDim "H" h (bindDim "W" w (bindDim "Steps" steps emptyDimEnv))
      chk v =
        printf "rmsDiv=%.3e mass=%.3f KE=%.3f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "fluidsim",
          bsGroup = "pde-physics",
          bsDomain = "CFD / 2D Stable Fluids",
          bsFeatures = "IxDyn, MAC stencils, bilinear gather, whileTabWith, iterateSteps",
          bsScaleDesc = printf "%dx%d, %d steps, %d Jacobi" h w steps jacobi,
          bsEstFlops = estFlops,
          bsEstBytesF64 = estMemOps * bytesPerElF64,
          bsEstBytesF32 = estMemOps * bytesPerElF32,
          bsRegime = "Memory-BW",
          bsRunF64 = \env -> runTabBench "fluidsim" env dEnv emptyHostInputs (fluidSimKernel @Double h w steps jacobi 0.2 2.0) chk,
          bsRunF32 = \env -> runTabBench "fluidsim" env dEnv emptyHostInputs (fluidSimKernel @Float h w steps jacobi 0.2 2.0) chk
        }

--------------------------------------------------------------------------------
-- 2. Schrodinger (2D Split-Step TDSE via Radix-2 Cooley-Tukey 2D FFT)
--------------------------------------------------------------------------------

type SqGrid2D = IxProd (IxDyn "N") (IxDyn "N")

bitRevCoreS :: forall e. (ExpJanus e) => e Int64 -> e Int64 -> e Int64
bitRevCoreS logN x0 =
  withJanusType @Int64 @e $
    foldl'
      ( \acc k ->
          let kE = fromIntegral k :: e Int64
           in ifThenElse
                (kE `lt` logN)
                (let_ ((x0 `rshift` kE) `iand` 1) (\bit -> acc `ior` (bit `lshift` (logN - 1 - kE))))
                acc
      )
      0
      [0 :: Int .. 15]

bitRevPrimS :: ScalarPrimSpec '[Int64, Int64] Int64
bitRevPrimS = mkScalarPrim "bench_fft_bitrev" $ \(HECons logN (HECons x0 HENil)) -> bitRevCoreS logN x0

bitRevI64S :: Expr Int64 -> Expr Int64 -> Expr Int64
bitRevI64S logN x = callScalarPrim bitRevPrimS (HDCons logN (HDCons x HDNil))

schrodingerKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Double ->
  Double ->
  Double ->
  Tab (IxFin 4) (Expr a)
schrodingerKernel gridN logN domainLenD dtD barrierHD =
  let nE = shapeSize @(IxDyn "N")
      domainLen = litF @a domainLenD
      dt = litF @a dtD
      barrierH = litF @a barrierHD
      twoPi = litF @a (2.0 * pi)
      invN2 = litF @a (1.0 / fromIntegral (gridN * gridN))
      coordOf i = litF (-0.5) * domainLen + i64ToF (ixOrd i) * (domainLen / i64ToF nE)
      revTab = letTab (forIx @(IxDyn "N") (\i -> bitRevI64S (lit (fromIntegral logN)) (ixOrd i)))
      twFwd = letTab (forIx @(IxDyn "N") (\m -> let th = twoPi * i64ToF (ixOrd m) / i64ToF nE in mkComplexT (cos th) (negate (sin th))))
      twInv = letTab (forIx @(IxDyn "N") (\m -> let th = twoPi * i64ToF (ixOrd m) / i64ToF nE in mkComplexT (cos th) (sin th)))
      fft1dRows twTab z0 =
        let perm = letTab (forIx @SqGrid2D (\(IxPair r c) -> z0 ! IxPair r (IxOrd (revTab ! c))))
            butterfly cur s =
              let half = lit (2 ^ s :: Int64)
                  step = lit (2 ^ (s + 1) :: Int64)
                  stride = nE `quotT` step
               in letTab $
                    forIx @SqGrid2D $ \(IxPair r (IxOrd c)) ->
                      let pos = c `remT` step
                          isUp = pos .< half
                          j = select isUp pos (pos - half)
                          base = (c `quotT` step) * step + j
                          u0 = cur ! IxPair r (IxOrd base)
                          u1 = cur ! IxPair r (IxOrd (base + half))
                          w = twTab ! IxOrd (j * stride)
                          t = w * u1
                       in select isUp (u0 + t) (u0 - t)
         in foldl' butterfly perm [0 .. logN - 1]
      fft2d = transposeTab . fft1dRows twFwd . transposeTab . fft1dRows twFwd
      ifft2d z = fmap (* mkComplexT invN2 0) (transposeTab . fft1dRows twInv . transposeTab . fft1dRows twInv $ z)
      vTab = forIx @SqGrid2D $ \(IxPair r c) ->
        let x = coordOf c
            y = coordOf r
         in select (abs x .< litF 0.35) (select (abs y .>= litF 0.9 .&& abs y .<= litF 2.2) 0 barrierH) 0
      potHalf = letTab (forIx @SqGrid2D (\p -> let aV = litF 0.5 * dt * (vTab ! p) in mkComplexT (cos aV) (negate (sin aV))))
      freqK kIdx =
        let halfN = nE `quotT` 2
         in (twoPi / domainLen) * i64ToF (select (kIdx .< halfN) kIdx (kIdx - nE))
      kinFull = letTab $ forIx @SqGrid2D $ \(IxPair (IxOrd r) (IxOrd c)) ->
        let ky = freqK r
            kx = freqK c
            ang = litF 0.5 * (kx * kx + ky * ky) * dt
         in mkComplexT (cos ang) (negate (sin ang))
      rawPsi = forIx @SqGrid2D $ \(IxPair r c) ->
        let x = coordOf c
            y = coordOf r
            env = exp (negate ((x + litF 2.6) * (x + litF 2.6) + y * y) / litF (2.0 * 1.1 * 1.1))
            ph = litF 4.6 * x
         in mkComplexT (env * cos ph) (env * sin ph)
      norm0 = sqrt (sumIx @SqGrid2D (\p -> magSqT (rawPsi ! p)))
      psi0 = forIx @SqGrid2D (\p -> (rawPsi ! p) * mkComplexT (1 / norm0) 0)
      packC z = forIx @(IxProd (IxFin 2) SqGrid2D) $ \(IxPair (IxOrd ch) p) ->
        select (ch .== 0) (realPartT (z ! p)) (imagPartT (z ! p))
      unpackC tab = forIx @SqGrid2D $ \p ->
        mkComplexT (tab ! IxPair (IxConst 0) p) (tab ! IxPair (IxConst 1) p)
      stepFn _ st =
        let psi = unpackC st
            psi1 = forIx @SqGrid2D (\p -> (potHalf ! p) * (psi ! p))
            psiK = fft2d psi1
            psiK' = forIx @SqGrid2D (\p -> (kinFull ! p) * (psiK ! p))
            psi2 = ifft2d psiK'
            psiN = forIx @SqGrid2D (\p -> (potHalf ! p) * (psi2 ! p))
         in concatTab (packC psiN) (forIx @IxUnit (const 0))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @(IxProd (IxFin 2) SqGrid2D) @IxUnit stepFn (packC psi0)
      psiEnd = unpackC finalSt
      normEnd = sumIx @SqGrid2D (\p -> magSqT (psiEnd ! p))
      transMass = sumIx @SqGrid2D (\p@(IxPair _ c) -> select (coordOf c .> litF 0.35) (magSqT (psiEnd ! p)) 0)
      peakDens = getMaxT (foldMapIx @SqGrid2D (\p -> MaxT (magSqT (psiEnd ! p))))
   in tabFromList @(IxFin 4) [litF 1.0, normEnd, transMass, peakDens]

schrodingerBench :: BenchSpec
schrodingerBench =
  let gridN = 1024
      logN = 10
      steps = 180
      n2 = fromIntegral (gridN * gridN) :: Double
      -- 2x 2D FFT per step (fwd + inv) = 4 * logN butterfly passes (10 FLOPs/pt) + 4 transposes
      estFlops = fromIntegral steps * n2 * (4.0 * fromIntegral logN * 10.0 + 30.0)
      -- Each butterfly pass reads & writes complex grid (2*sizeof(a) * 2 = 4*sizeof(a) bytes/pt), plus 4 transposes + 3 cmuls
      memPasses = fromIntegral steps * (4.0 * fromIntegral logN + 8.0) * 4.0 * n2
      dEnv = bindDim "N" gridN (bindDim "Steps" steps emptyDimEnv)
      chk v =
        printf "norm=%.6f trans=%.4f peak=%.4e" (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "schrodinger",
          bsGroup = "pde-physics",
          bsDomain = "Quantum Spectral PDE (2D FFT)",
          bsFeatures = "Complex a, 2D radix-2 FFT, transposeTab, ScalarPrimSpec, iterateSteps",
          bsScaleDesc = printf "%dx%d grid, %d Strang steps" gridN gridN steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memPasses * 8.0,
          bsEstBytesF32 = memPasses * 4.0,
          bsRegime = "Memory-BW",
          bsRunF64 = \env -> runTabBench "schrodinger" env dEnv emptyHostInputs (schrodingerKernel @Double gridN logN 16.0 0.09 22.0) chk,
          bsRunF32 = \env -> runTabBench "schrodinger" env dEnv emptyHostInputs (schrodingerKernel @Float gridN logN 16.0 0.09 22.0) chk
        }

--------------------------------------------------------------------------------
-- 3. ConjugateGradientPDE (Matrix-Free 2D Screened Poisson CG Solver)
--------------------------------------------------------------------------------

type CGGrid = IxProd (IxDyn "H") (IxDyn "W")

type CGState = IxSum (IxProd (IxFin 3) CGGrid) IxUnit

cgPDEKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Double ->
  Tab (IxFin 4) (Expr a)
cgPDEKernel n _iters kappaD =
  let nE = shapeSize @(IxDyn "H")
      kappa = litF @a kappaD
      invH2 = litF @a (fromIntegral ((n + 1) * (n + 1)))
      k2 = kappa * kappa
      coeff = litF @a (2.0 * pi * pi + kappaD * kappaD)
      exactTab = forIx @CGGrid $ \(IxPair (IxOrd r) (IxOrd c)) ->
        let x = i64ToF (c + 1) / litF (fromIntegral (n + 1))
            y = i64ToF (r + 1) / litF (fromIntegral (n + 1))
         in sin (litF pi * x) * sin (litF pi * y)
      rhs = letTab (fmap (coeff *) exactTab)
      applyA u = forIx @CGGrid $ \(IxPair (IxOrd r) (IxOrd c)) ->
        let center = u ! IxPair (IxOrd r) (IxOrd c)
            up = select (r .> 0) (u ! IxPair (IxOrd (r - 1)) (IxOrd c)) 0
            down = select (r .< nE - 1) (u ! IxPair (IxOrd (r + 1)) (IxOrd c)) 0
            left = select (c .> 0) (u ! IxPair (IxOrd r) (IxOrd (c - 1))) 0
            right = select (c .< nE - 1) (u ! IxPair (IxOrd r) (IxOrd (c + 1))) 0
         in (litF 4.0 * center - up - down - left - right) * invH2 + k2 * center
      rs0 = dot rhs rhs
      initGrid = forIx @(IxProd (IxFin 3) CGGrid) $ \(IxPair (IxOrd ch) ij) ->
        select (ch .== 0) 0 (rhs ! ij)
      initSt = concatTab initGrid (forIx @IxUnit (const rs0))
      stepFn _ st =
        let x = forIx @CGGrid (\ij -> st ! IxInL (IxPair (IxConst 0) ij))
            r = forIx @CGGrid (\ij -> st ! IxInL (IxPair (IxConst 1) ij))
            p = forIx @CGGrid (\ij -> st ! IxInL (IxPair (IxConst 2) ij))
            rsOld = st ! IxInR IxUnit
            ap = letTab (applyA p)
            pApTab = letTab (forIx @IxUnit (\_ -> dot p ap))
            pAp = pApTab ! IxUnit
            active = rsOld .> epsClamp * epsClamp
            alpha = select active (rsOld / select (pAp .> epsClamp * epsClamp) pAp 1) 0
            x' = forIx @CGGrid (\ij -> (x ! ij) + alpha * (p ! ij))
            r' = letTab (forIx @CGGrid (\ij -> (r ! ij) - alpha * (ap ! ij)))
            rsNewTab = letTab (forIx @IxUnit (\_ -> dot r' r'))
            rsNew = rsNewTab ! IxUnit
            beta = select active (rsNew / select (rsOld .> epsClamp * epsClamp) rsOld 1) 0
            p' = forIx @CGGrid (\ij -> (r' ! ij) + beta * (p ! ij))
            nextGrid = forIx @(IxProd (IxFin 3) CGGrid) $ \(IxPair (IxOrd ch) ij) ->
              select (ch .== 0) (x' ! ij) (select (ch .== 1) (r' ! ij) (p' ! ij))
            nextSt = concatTab nextGrid (forIx @IxUnit (const rsNew))
         in concatTab nextSt (forIx @IxUnit (const (sqrt rsNew)))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @CGState @IxUnit stepFn initSt
      sol = forIx @CGGrid (\ij -> finalSt ! IxInL (IxPair (IxConst 0) ij))
      finalRes = sqrt (finalSt ! IxInR IxUnit)
      solNorm = sqrt (dot sol sol)
      l2Err = sqrt (sumIx @CGGrid (\ij -> let d = (sol ! ij) - (exactTab ! ij) in d * d) / litF (fromIntegral (n * n)))
   in tabFromList @(IxFin 4) [sqrt rs0, finalRes, solNorm, l2Err]

cgPDEBench :: BenchSpec
cgPDEBench =
  let n = 1024
      iters = 900
      n2 = fromIntegral (n * n) :: Double
      -- Per CG iter: 5-pt stencil (8 FLOPs) + 2 dots (4 FLOPs) + 3 axpys (6 FLOPs) = 18 FLOPs/pt
      estFlops = fromIntegral iters * n2 * 18.0
      -- Memory traffic per CG iter: stencil(2) + dot(2) + x,r,p updates(7) + dot(1) ~ 12 elem accesses
      memElems = fromIntegral iters * n2 * 12.0
      dEnv = bindDim "H" n (bindDim "W" n (bindDim "Steps" iters emptyDimEnv))
      chk v =
        printf "res0=%.2e resEnd=%.2e l2Err=%.3e" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "conjugate-gradient-pde",
          bsGroup = "pde-physics",
          bsDomain = "Matrix-Free Iterative PDE Solver",
          bsFeatures = "5-pt Dirichlet stencil, dot reductions, iterateSteps, IxDyn",
          bsScaleDesc = printf "%dx%d grid, %d CG iters" n n iters,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Memory-BW",
          bsRunF64 = \env -> runTabBench "conjugate-gradient-pde" env dEnv emptyHostInputs (cgPDEKernel @Double n iters 2.0) chk,
          bsRunF32 = \env -> runTabBench "conjugate-gradient-pde" env dEnv emptyHostInputs (cgPDEKernel @Float n iters 2.0) chk
        }

--------------------------------------------------------------------------------
-- 4. HeatInverse (1D Backward-Euler Propagator + Tikhonov AD + HVP)
--------------------------------------------------------------------------------

type HeatNodeIx = IxDyn "N"

type HeatMatIx = IxProd HeatNodeIx HeatNodeIx

type HeatState = IxProd (IxFin 3) HeatNodeIx

heatInverseKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Double ->
  Double ->
  Double ->
  Double ->
  Tab (IxFin 4) (Expr a)
heatInverseKernel nNodes _nSteps alphaD dtD regD lrD =
  let nE = shapeSize @HeatNodeIx
      hInv2 = litF @a (fromIntegral ((nNodes + 1) * (nNodes + 1)))
      c = litF @a (alphaD * dtD) * hInv2
      reg = litF @a regD
      mMat = forIx @HeatMatIx $ \(IxPair (IxOrd r) (IxOrd col)) ->
        let diff = r - col
         in select (r .== col) (1 + litF 2.0 * c) (select (diff .== 1) (negate c) (select (diff .== (-1)) (negate c) 0))
      -- G16 = ((I + alpha*dt*L)^{-1})^{16} via choleskySolveMat + 4 matmul squarings
      g1 = choleskySolveMat mMat (eyeTab @HeatNodeIx @a)
      g2 = matmul g1 g1
      g4 = matmul g2 g2
      g8 = matmul g4 g4
      g16 = letTab (matmul g8 g8)
      trueInit = letTab $ forIx @HeatNodeIx $ \(IxOrd i) ->
        let x = i64ToF (i + 1) / i64ToF (nE + 1)
            p1 = exp (litF (-90.0) * (x - litF 0.30) * (x - litF 0.30))
            p2 = litF 0.75 * exp (litF (-110.0) * (x - litF 0.72) * (x - litF 0.72))
         in p1 + p2
      yObs = letTab $ forIx @HeatNodeIx $ \i ->
        (matvec g16 trueInit ! i) + litF 0.004 * randNormal01T (lit 101) (castT (ixOrd i))
      lossFn u0 =
        let uT = matvec g16 u0
            dataLoss = litF 0.5 * sumIx @HeatNodeIx (\i -> let d = (uT ! i) - (yObs ! i) in d * d)
            gradSq = sumIx @HeatNodeIx $ \(IxOrd k) ->
              let nextK = select (k .< nE - 1) (k + 1) k
                  d = select (k .< nE - 1) ((u0 ! IxOrd nextK) - (u0 ! IxOrd k)) 0
               in d * d
            bcSq = (u0 ! IxOrd 0) * (u0 ! IxOrd 0) + (u0 ! IxOrd (nE - 1)) * (u0 ! IxOrd (nE - 1))
         in dataLoss + litF 0.5 * reg * (gradSq + bcSq)
      initSt = forIx @HeatState $ \(IxPair (IxOrd ch) i) ->
        select (ch .== 0) (yObs ! i) 0
      stepFn t st =
        let u0 = forIx @HeatNodeIx (\i -> st ! IxPair (IxConst 0) i)
            m = forIx @HeatNodeIx (\i -> st ! IxPair (IxConst 1) i)
            v = forIx @HeatNodeIx (\i -> st ! IxPair (IxConst 2) i)
            (lv, g) = valueAndGrad lossFn u0
            (u1, m1, v1) = adAdamUpdateT @a lrD 0.9 0.999 1.0e-8 t u0 m v g
            nextSt = forIx @HeatState $ \(IxPair (IxOrd ch) i) ->
              select (ch .== 0) (u1 ! i) (select (ch .== 1) (m1 ! i) (v1 ! i))
         in concatTab nextSt (forIx @IxUnit (const lv))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @HeatState @IxUnit stepFn initSt
      uRec = forIx @HeatNodeIx (\i -> finalSt ! IxPair (IxConst 0) i)
      lossInit = lossFn yObs
      lossFinal = lossFn uRec
      -- 2nd-order HVP curvature check
      hv = hvp lossFn uRec trueInit
      hvpNorm = sqrt (dot hv hv)
      rmse = sqrt (sumIx @HeatNodeIx (\i -> let d = (uRec ! i) - (trueInit ! i) in d * d) / i64ToF nE)
   in tabFromList @(IxFin 4) [lossInit, lossFinal, hvpNorm, rmse]

heatInverseBench :: BenchSpec
heatInverseBench =
  let nNodes = 2048
      steps = 120
      nD = fromIntegral nNodes :: Double
      -- choleskySolveMat: (1/3 + 2)*N^3; 4x matmul: 4 * 2*N^3; 80 Adam steps * 2 matvecs (4*N^2)
      estFlops = (2.33 + 8.0) * nD * nD * nD + fromIntegral steps * 4.0 * nD * nD
      memElems = 20.0 * nD * nD + fromIntegral steps * 4.0 * nD * nD
      dEnv = bindDim "N" nNodes (bindDim "Steps" steps emptyDimEnv)
      chk v =
        printf "loss=%.3e->%.3e hvp=%.3e rmse=%.4f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "heat-inverse",
          bsGroup = "pde-physics",
          bsDomain = "Inverse PDE (Tikhonov AD + HVP)",
          bsFeatures = "choleskySolveMat, matmul squaring, valueAndGrad, hvp, iterateSteps",
          bsScaleDesc = printf "N=%d nodes, 16-step G^16, %d Adam steps + HVP" nNodes steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "heat-inverse" env dEnv emptyHostInputs (heatInverseKernel @Double nNodes steps 0.08 0.0025 2.0e-3 0.06) chk,
          bsRunF32 = \env -> runTabBench "heat-inverse" env dEnv emptyHostInputs (heatInverseKernel @Float nNodes steps 0.08 0.0025 2.0e-3 0.06) chk
        }

--------------------------------------------------------------------------------
-- 5. MD (2D Lennard-Jones N-Body Molecular Dynamics with AD Forces)
--------------------------------------------------------------------------------

type Pos2D = IxProd (IxDyn "N") (IxFin 2)

type MDState = IxProd (IxFin 3) Pos2D

mdKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Double ->
  Double ->
  Double ->
  Tab (IxFin 4) (Expr a)
mdKernel nPart _nSteps boxLD rcD dtD =
  let nE = shapeSize @(IxDyn "N")
      boxL = litF @a boxLD
      halfL = litF @a (0.5 * boxLD)
      rc = litF @a rcD
      rc2 = rc * rc
      dt = litF @a dtD
      halfDt = litF @a (0.5 * dtD)
      -- Shifted-force LJ 12-6 constants (eps=1, sigma=1)
      invRc2 = 1 / rc2
      invRc6 = invRc2 * invRc2 * invRc2
      uRc = litF 4.0 * (invRc6 * invRc6 - invRc6)
      dUdrRc = litF (-24.0) * (litF 2.0 * invRc6 * invRc6 - invRc6) / rc
      wrapBox x =
        let r = fmodT x boxL
            w = select (r .< 0) (r + boxL) r
         in select (w .>= boxL .|| w .< 0) 0 w
      minImage d =
        let r = fmodT d boxL
            r1 = select (r .> halfL) (r - boxL) r
         in select (r1 .< negate halfL) (r1 + boxL) r1
      ljPotential rTab =
        litF 0.5
          * sumIx @(IxProd (IxDyn "N") (IxDyn "N"))
            ( \(IxPair i j) ->
                let dx = minImage ((rTab ! IxPair i (IxConst 0)) - (rTab ! IxPair j (IxConst 0)))
                    dy = minImage ((rTab ! IxPair i (IxConst 1)) - (rTab ! IxPair j (IxConst 1)))
                    r2 = dx * dx + dy * dy
                    inCut = (ixOrd i ./= ixOrd j) .&& (r2 .< rc2)
                    safeR2 = select inCut (maxE (litF 0.25) r2) 1
                    sr2 = 1 / safeR2
                    sr6 = sr2 * sr2 * sr2
                    rDist = sqrt safeR2
                    uPair = litF 4.0 * (sr6 * sr6 - sr6) - uRc - (rDist - rc) * dUdrRc
                 in select inCut uPair 0
            )
      ljForces rTab = fmap negate (grad ljPotential rTab)
      side = max 1 (ceiling (sqrt (fromIntegral nPart :: Double)) :: Int)
      spacing = boxLD / fromIntegral side
      initR = letTab $ forIx @Pos2D $ \(IxPair (IxOrd i) (IxOrd d)) ->
        let row = quotT i (lit (fromIntegral side))
            col = remT i (lit (fromIntegral side))
         in select (d .== 0) ((i64ToF col + litF 0.5) * litF spacing) ((i64ToF row + litF 0.5) * litF spacing)
      rawV = forIx @Pos2D $ \(IxPair (IxOrd i) (IxOrd d)) ->
        litF 0.5 * randNormal01T (lit 555) (castT (2 * i + d))
      meanVx = sumIx @(IxDyn "N") (\i -> rawV ! IxPair i (IxConst 0)) / i64ToF nE
      meanVy = sumIx @(IxDyn "N") (\i -> rawV ! IxPair i (IxConst 1)) / i64ToF nE
      initV = letTab $ forIx @Pos2D $ \(IxPair i (IxOrd d)) ->
        (rawV ! IxPair i (IxOrd d)) - select (d .== 0) meanVx meanVy
      initA = letTab (ljForces initR)
      pack3 r v a = forIx @MDState $ \(IxPair (IxOrd ch) p) ->
        select (ch .== 0) (r ! p) (select (ch .== 1) (v ! p) (a ! p))
      initSt = pack3 initR initV initA
      stepFn _ st =
        let r0 = forIx @Pos2D (\p -> st ! IxPair (IxConst 0) p)
            v0 = forIx @Pos2D (\p -> st ! IxPair (IxConst 1) p)
            a0 = forIx @Pos2D (\p -> st ! IxPair (IxConst 2) p)
            vHalf = forIx @Pos2D (\p -> (v0 ! p) + halfDt * (a0 ! p))
            r1 = letTab (forIx @Pos2D (\p -> wrapBox ((r0 ! p) + dt * (vHalf ! p))))
            a1 = letTab (ljForces r1)
            v1 = forIx @Pos2D (\p -> (vHalf ! p) + halfDt * (a1 ! p))
         in concatTab (pack3 r1 v1 a1) (forIx @IxUnit (const 0))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @MDState @IxUnit stepFn initSt
      rEnd = forIx @Pos2D (\p -> finalSt ! IxPair (IxConst 0) p)
      vEnd = forIx @Pos2D (\p -> finalSt ! IxPair (IxConst 1) p)
      uEnd = ljPotential rEnd
      kEnd = litF 0.5 * sumIx @Pos2D (\p -> let v = vEnd ! p in v * v)
      px = sumIx @(IxDyn "N") (\i -> vEnd ! IxPair i (IxConst 0))
      py = sumIx @(IxDyn "N") (\i -> vEnd ! IxPair i (IxConst 1))
   in tabFromList @(IxFin 4) [uEnd, kEnd, uEnd + kEnd, sqrt (px * px + py * py)]

mdBench :: BenchSpec
mdBench =
  let nPart = 2048
      steps = 65
      boxL = 1.6 * sqrt (fromIntegral nPart :: Double)
      nD = fromIntegral nPart :: Double
      -- Pairwise AD force evaluation: ~60 FLOPs per (i, j) pair (fwd + rev AD of LJ)
      estFlops = fromIntegral steps * nD * nD * 60.0
      memElems = fromIntegral steps * nD * 12.0
      dEnv = bindDim "N" nPart (bindDim "Steps" steps emptyDimEnv)
      chk v =
        printf "U=%.2f K=%.2f E=%.2f |p|=%.2e" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "md",
          bsGroup = "pde-physics",
          bsDomain = "Molecular Dynamics (N-Body AD Forces)",
          bsFeatures = "O(N^2) pairwise LJ + reverse-mode AD grad, fmodT/floorT, iterateSteps",
          bsScaleDesc = printf "N=%d particles, %d Velocity-Verlet steps" nPart steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "md" env dEnv emptyHostInputs (mdKernel @Double nPart steps boxL 2.5 0.003) chk,
          bsRunF32 = \env -> runTabBench "md" env dEnv emptyHostInputs (mdKernel @Float nPart steps boxL 2.5 0.003) chk
        }

--------------------------------------------------------------------------------
-- 6. Raytrace (Multi-Bounce Monte Carlo SDF Cornell Box Raytracer)
--------------------------------------------------------------------------------

data RayRGB a f = RayRGB
  { rgbR :: !(f a),
    rgbG :: !(f a),
    rgbB :: !(f a)
  }
  deriving stock (Generic)

deriving stock instance (Eq a) => Eq (RayRGB a Identity)

instance (TensorScalar a) => JanusStruct (RayRGB a)

instance (TensorScalar a, Num a, Show a) => Semigroup (RayRGB a Expr) where
  RayRGB r1 g1 b1 <> RayRGB r2 g2 b2 = RayRGB (r1 + r2) (g1 + g2) (b1 + b2)

instance (TensorScalar a, Num a, Show a) => Monoid (RayRGB a Expr) where
  mempty = RayRGB 0 0 0

data MarchSt a f = MarchSt
  { msT :: !(f a),
    msObjId :: !(f Int64),
    msStep :: !(f Int64),
    msDone :: !(f Bool)
  }
  deriving stock (Generic)

deriving stock instance (Eq a) => Eq (MarchSt a Identity)

instance (TensorScalar a) => JanusStruct (MarchSt a)

data BounceSt a f = BounceSt
  { bsOx :: !(f a),
    bsOy :: !(f a),
    bsOz :: !(f a),
    bsDx :: !(f a),
    bsDy :: !(f a),
    bsDz :: !(f a),
    bsTr :: !(f a),
    bsTg :: !(f a),
    bsTb :: !(f a),
    bsAr :: !(f a),
    bsAg :: !(f a),
    bsAb :: !(f a),
    bsAlive :: !(f Bool)
  }
  deriving stock (Generic)

deriving stock instance (Eq a) => Eq (BounceSt a Identity)

instance (TensorScalar a) => JanusStruct (BounceSt a)

raytraceKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Tab (IxFin 4) (Expr a)
raytraceKernel h w samples _maxBounces maxSteps =
  let hE = shapeSize @(IxDyn "H")
      wE = shapeSize @(IxDyn "W")
      v3Dot (V3 x1 y1 z1) (V3 x2 y2 z2) = x1 * x2 + y1 * y2 + z1 * z2
      v3Norm v = sqrt (maxE (epsClamp * epsClamp) (v3Dot v v))
      v3Normalize v = let inv = 1 / v3Norm v in fmap (* inv) v
      -- Cornell box SDF: 5 walls + 2 spheres (one matte, one mirror) + box
      sdScene p@(V3 x y z) =
        let dFloor = y + litF 1.0
            dCeil = litF 1.0 - y
            dBack = litF 2.0 - z
            dLeft = x + litF 1.0
            dRight = litF 1.0 - x
            s1 = p - V3 (litF (-0.38)) (litF (-0.62)) (litF 1.25)
            dS1 = v3Norm s1 - litF 0.38
            s2 = p - V3 (litF 0.42) (litF (-0.68)) (litF 0.85)
            dS2 = v3Norm s2 - litF 0.32
            pick (dA, idA) (dB, idB) = (minE dA dB, select (dB .< dA) idB idA)
         in foldl'
              pick
              (dFloor, 0 :: Expr Int64)
              [ (dCeil, 1),
                (dBack, 2),
                (dLeft, 3),
                (dRight, 4),
                (dS1, 5),
                (dS2, 6)
              ]
      -- Pure scalar reverse-mode AD surface normal via gradRev (matching Raytrace.hs:
      -- avoids allocating a Tab node inside foldScalarIx!)
      sdObjectRev :: (Floating s) => Int -> V3 s -> s
      sdObjectRev oid (V3 x y z) = case oid of
        0 -> y + 1.0
        1 -> 1.0 - y
        2 -> 2.0 - z
        3 -> x + 1.0
        4 -> 1.0 - x
        5 -> let dx = x + 0.38; dy = y + 0.62; dz = z - 1.25 in sqrt (dx * dx + dy * dy + dz * dz + 1.0e-12) - 0.38
        _ -> let dx = x - 0.42; dy = y + 0.68; dz = z - 0.85 in sqrt (dx * dx + dy * dy + dz * dz + 1.0e-12) - 0.32
      calcNormal oid p =
        let n0 = gradRev (sdObjectRev 0) p
            n1 = gradRev (sdObjectRev 1) p
            n2 = gradRev (sdObjectRev 2) p
            n3 = gradRev (sdObjectRev 3) p
            n4 = gradRev (sdObjectRev 4) p
            n5 = gradRev (sdObjectRev 5) p
            n6 = gradRev (sdObjectRev 6) p
            sel c (V3 x1 y1 z1) (V3 x2 y2 z2) = V3 (select c x1 x2) (select c y1 y2) (select c z1 z2)
            rawN =
              sel (oid .== 0) n0 $
                sel (oid .== 1) n1 $
                  sel (oid .== 2) n2 $
                    sel (oid .== 3) n3 $
                      sel (oid .== 4) n4 $
                        sel (oid .== 5) n5 n6
         in v3Normalize rawN
      albedoOf oid =
        let isL = oid .== 3
            isR = oid .== 4
            isS1 = oid .== 5
            isS2 = oid .== 6
            r = select isL (litF 0.78) (select isR (litF 0.14) (select isS1 (litF 0.85) (select isS2 (litF 0.92) (litF 0.75))))
            g = select isL (litF 0.14) (select isR (litF 0.68) (select isS1 (litF 0.85) (select isS2 (litF 0.92) (litF 0.75))))
            b = select isL (litF 0.14) (select isR (litF 0.18) (select isS1 (litF 0.85) (select isS2 (litF 0.95) (litF 0.75))))
         in (r, g, b)
      marchRay orig dir tMax =
        let initM = packStructE (MarchSt (litF @a 0.002) (-1 :: Expr Int64) (0 :: Expr Int64) falseT)
            condM stE = let st = unpackStructE stE in bnot (msDone st) .&& (msStep st .< lit (fromIntegral maxSteps))
            bodyM stE =
              let st = unpackStructE stE
                  t = msT st
                  p = orig + fmap (* t) dir
                  (d, oid) = sdScene p
                  hit = d .< litF 1.0e-3
                  miss = (t + d) .> tMax
               in packStructE $
                    MarchSt
                      (select hit t (t + d))
                      (select hit oid (-1))
                      (msStep st + 1)
                      (hit .|| miss)
         in unpackStructE (whileScalar initM condM bodyM id)
      lightPos = V3 (litF 0.0) (litF 0.92) (litF 1.1)
      lightEmit = litF @a 3.2
      traceSample baseKey r c sIdx =
        let k0 = randSplitKey baseKey (castT ((r * wE + c) * lit (fromIntegral samples) + sIdx))
            jx = randUniform01T k0 (lit 0) - litF 0.5
            jy = randUniform01T k0 (lit 1) - litF 0.5
            u = (litF 2.0 * (i64ToF c + litF 0.5 + jx) / i64ToF wE - litF 1.0) * litF 0.85
            v = (litF 1.0 - litF 2.0 * (i64ToF r + litF 0.5 + jy) / i64ToF hE) * litF 0.85
            dir0 = v3Normalize (V3 u v (litF 1.4))
            selectV3 cond (V3 x1 y1 z1) (V3 x2 y2 z2) = V3 (select cond x1 x2) (select cond y1 y2) (select cond z1 z2)
            initB =
              let V3 dx0 dy0 dz0 = dir0
               in packStructE (BounceSt 0 0 (litF (-1.6)) dx0 dy0 dz0 1 1 1 0 0 0 trueT)
            bounceStep bIdx stE =
              let st = unpackStructE stE
                  orig = V3 (bsOx st) (bsOy st) (bsOz st)
                  dir = V3 (bsDx st) (bsDy st) (bsDz st)
                  throughput = V3 (bsTr st) (bsTg st) (bsTb st)
                  accum = V3 (bsAr st) (bsAg st) (bsAb st)
                  alive = bsAlive st
                  hitSt = marchRay orig dir (litF 8.0)
                  didHit = alive .&& (msObjId hitSt .>= 0)
                  pHit = orig + fmap (* msT hitSt) dir
                  nrm = calcNormal (msObjId hitSt) pHit
                  (ar, ag, ab) = albedoOf (msObjId hitSt)
                  albedoV = V3 ar ag ab
                  isMirror = msObjId hitSt .== 6
                  -- NEE direct light shadow ray
                  toL = lightPos - pHit
                  distL = v3Norm toL
                  dirL = fmap (/ distL) toL
                  ndotl = maxE 0 (v3Dot nrm dirL)
                  shad = marchRay (pHit + fmap (* litF 0.004) nrm) dirL (distL - litF 0.02)
                  vis = select (msObjId shad .< 0) (litF 1.0) 0
                  direct = select (didHit .&& bnot isMirror) (vis * lightEmit * ndotl / (distL * distL + litF 0.25)) 0
                  V3 accR' accG' accB' = accum + liftA2 (*) throughput (fmap (* direct) albedoV)
                  -- Next bounce direction (mirror reflection or cosine-weighted diffuse)
                  kb = randSplitKey k0 (castT (bIdx + 10))
                  u1 = randUniform01T kb (lit 0)
                  u2 = randUniform01T kb (lit 1)
                  phi = litF (2.0 * pi) * u1
                  rDisk = sqrt u2
                  zLoc = sqrt (maxE 0 (1 - u2))
                  V3 _ ny _ = nrm
                  upRef = selectV3 (abs ny .< litF 0.9) (V3 0 1 0) (V3 1 0 0)
                  t1 = v3Normalize (cross upRef nrm)
                  t2 = cross nrm t1
                  diffDir = v3Normalize (fmap (* (rDisk * cos phi)) t1 + fmap (* (rDisk * sin phi)) t2 + fmap (* zLoc) nrm)
                  reflDir = dir - fmap (* (litF 2.0 * v3Dot dir nrm)) nrm
                  V3 ndx ndy ndz = selectV3 isMirror reflDir diffDir
                  V3 nox noy noz = pHit + fmap (* litF 0.004) nrm
                  V3 ntr ntg ntb = liftA2 (*) throughput albedoV
               in packStructE (BounceSt nox noy noz ndx ndy ndz ntr ntg ntb accR' accG' accB' didHit)
         in foldScalarIx @(IxDyn "Bounces") initB (\bIdx st -> bounceStep (ixOrd bIdx) st) (\stE -> let st = unpackStructE stE in toStorageExpr (RayRGB (bsAr st) (bsAg st) (bsAb st)))
      img = forIx @(IxProd Grid2D (IxDyn "Samples")) $ \(IxPair (IxPair (IxOrd r) (IxOrd c)) (IxOrd sIdx)) ->
        traceSample (lit 42) r c sIdx
      invTot = litF @a (1.0 / fromIntegral (h * w * samples))
      meanR = sumIx @(IxProd Grid2D (IxDyn "Samples")) (\p -> rgbR (fromStorageExpr @(RayRGB a Expr) (img ! p))) * invTot
      meanG = sumIx @(IxProd Grid2D (IxDyn "Samples")) (\p -> rgbG (fromStorageExpr @(RayRGB a Expr) (img ! p))) * invTot
      meanB = sumIx @(IxProd Grid2D (IxDyn "Samples")) (\p -> rgbB (fromStorageExpr @(RayRGB a Expr) (img ! p))) * invTot
      maxLum = getMaxT (foldMapIx @(IxProd Grid2D (IxDyn "Samples")) (\p -> let c = fromStorageExpr @(RayRGB a Expr) (img ! p) in MaxT (litF 0.3 * rgbR c + litF 0.6 * rgbG c + litF 0.1 * rgbB c)))
   in tabFromList @(IxFin 4) [meanR, meanG, meanB, maxLum]

raytraceBench :: BenchSpec
raytraceBench =
  let h = 256
      w = 256
      samples = 16
      bounces = 4
      maxSteps = 64
      -- Avg ~30 march steps * 2 rays (primary + shadow) * 4 bounces * ~45 FLOPs/SDF eval
      estFlops = fromIntegral (h * w * samples * bounces) * 2.0 * 30.0 * 45.0
      memElems = fromIntegral (h * w) * 6.0
      dEnv =
        bindDim "H" h $
          bindDim "W" w $
            bindDim "Samples" samples $
              bindDim "Bounces" bounces emptyDimEnv
      chk v =
        printf "meanRGB=(%.4f,%.4f,%.4f) maxLum=%.4f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "raytrace",
          bsGroup = "pde-physics",
          bsDomain = "Computer Graphics (SDF Path Tracer)",
          bsFeatures = "Divergent whileScalar, foldScalarIx, gradRev normals, HKD JanusStruct, PRNG",
          bsScaleDesc = printf "%dx%d, %d spp, %d bounces, %d march steps" h w samples bounces maxSteps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Divergent",
          bsRunF64 = \env -> runTabBench "raytrace" env dEnv emptyHostInputs (raytraceKernel @Double h w samples bounces maxSteps) chk,
          bsRunF32 = \env -> runTabBench "raytrace" env dEnv emptyHostInputs (raytraceKernel @Float h w samples bounces maxSteps) chk
        }

--------------------------------------------------------------------------------
-- 7. ODEIntegrator (Adaptive Dormand-Prince RK5(4) over Coupled Oscillator Lattice)
--------------------------------------------------------------------------------

type ODEStateIx = IxDyn "D"

odeIntegratorKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Double ->
  Tab (IxFin 4) (Expr a)
odeIntegratorKernel dimD maxSteps tEndD =
  let dE = shapeSize @ODEStateIx
      nOsc = dE `quotT` 2
      -- Coupled nonlinear Duffing-harmonic oscillator chain:
      --   q_i' = p_i
      --   p_i' = -w_i^2 q_i - 0.15 q_i^3 + 0.08 * (q_{i-1} - 2 q_i + q_{i+1})
      dyn y _t = forIx @ODEStateIx $ \(IxOrd idx) ->
        let isQ = idx .< nOsc
            i = select isQ idx (idx - nOsc)
            qI = y ! IxOrd i
            pI = y ! IxOrd (i + nOsc)
            qL = y ! IxOrd (select (i .> 0) (i - 1) (nOsc - 1))
            qR = y ! IxOrd (select (i .< nOsc - 1) (i + 1) 0)
            omega2 = litF 1.0 + litF 0.5 * (i64ToF i / i64ToF nOsc)
            accel = negate (omega2 * qI) - litF 0.15 * qI * qI * qI + litF 0.08 * (qL - litF 2.0 * qI + qR)
         in select isQ pI accel
      z0 = forIx @ODEStateIx $ \(IxOrd idx) ->
        let isQ = idx .< nOsc
            i = select isQ idx (idx - nOsc)
            ph = litF (2.0 * pi) * i64ToF i / i64ToF nOsc
         in select isQ (sin ph) (litF 0.5 * cos ph)
      tFinal = litF @a tEndD
      atol = litF @a (if dtypeBytes (Proxy @a) == 4 then 1.0e-4 else 1.0e-7)
      rtol = litF @a (if dtypeBytes (Proxy @a) == 4 then 1.0e-4 else 1.0e-6)
      resTab = runTensorST @(IxSum ODEStateIx IxUnit) @a $ do
        let zerosD = forIx @ODEStateIx (const 0)
        yCur <- newMTab z0
        fCur <- newMTab (dyn z0 (0 :: Expr a))
        yNext <- newMTab z0
        fNext <- newMTab zerosD
        yTmp <- newMTab z0
        k1 <- newMTab zerosD
        k2 <- newMTab zerosD
        k3 <- newMTab zerosD
        k4 <- newMTab zerosD
        k5 <- newMTab zerosD
        tRef <- newTRef (0 :: Expr a)
        dtRef <- newTRef (litF @a 0.05)
        stepRef <- newTRef (0 :: Expr Int64)
        errSumRef <- newTRef (0 :: Expr a)
        let writeD :: forall s. MTab s ODEStateIx a -> Tab ODEStateIx (Expr a) -> TensorST s ()
            writeD m tab = parForST_ @ODEStateIx (\i -> writeMTab m i (tab ! i))
            linComb dt wks = forIx @ODEStateIx $ \i ->
              foldl' (\acc (w, kTab) -> acc + litF w * (liveMTab kTab ! i)) 0 wks * dt
            tableau =
              [ (k1, 1.0 / 5.0, [(1.0 / 5.0, fCur)]),
                (k2, 3.0 / 10.0, [(3.0 / 40.0, fCur), (9.0 / 40.0, k1)]),
                (k3, 4.0 / 5.0, [(44.0 / 45.0, fCur), (-56.0 / 15.0, k1), (32.0 / 9.0, k2)]),
                (k4, 8.0 / 9.0, [(19372.0 / 6561.0, fCur), (-25360.0 / 2187.0, k1), (64448.0 / 6561.0, k2), (-212.0 / 729.0, k3)]),
                (k5, 1.0, [(9017.0 / 3168.0, fCur), (-355.0 / 33.0, k1), (46732.0 / 5247.0, k2), (49.0 / 176.0, k3), (-5103.0 / 18656.0, k4)])
              ]
            solW = [(35.0 / 384.0, fCur), (500.0 / 1113.0, k2), (125.0 / 192.0, k3), (-2187.0 / 6784.0, k4), (11.0 / 84.0, k5)]
            errW = [(71.0 / 57600.0, fCur), (-71.0 / 16695.0, k2), (71.0 / 1920.0, k3), (-17253.0 / 339200.0, k4), (22.0 / 525.0, k5), (-1.0 / 40.0, fNext)]
        whileSTM (pure (peekTRef tRef .< tFinal .&& peekTRef stepRef .< lit (fromIntegral maxSteps))) $ do
          modifyTRef stepRef (+ 1)
          tCur <- readTRef tRef
          dt0 <- readTRef dtRef
          let hitEnd = tCur + dt0 .>= tFinal
              dt = select hitEnd (tFinal - tCur) dt0
              tNext = select hitEnd tFinal (tCur + dt)
          forM_ tableau $ \(kTarget, cStage, weights) -> do
            writeD yTmp (liftA2 (+) (liveMTab yCur) (linComb dt weights))
            writeD kTarget (dyn (liveMTab yTmp) (if cStage == 1.0 then tNext else tCur + litF cStage * dt))
          writeD yNext (liftA2 (+) (liveMTab yCur) (linComb dt solW))
          writeD fNext (dyn (liveMTab yNext) tNext)
          let errTab = linComb dt errW
          sumST errSumRef $ \i ->
            let tol = atol + rtol * maxE (abs (liveMTab yCur ! i)) (abs (liveMTab yNext ! i))
                r = (errTab ! i) / tol
             in r * r
          errSum <- readTRef errSumRef
          let errRatio = sqrt (errSum / i64ToF dE)
              safeErr = maxE epsClamp errRatio
              rawFac = select (errRatio .<= epsClamp) (litF 5.0) (litF 0.9 * (safeErr ** litF (-0.2)))
              fac = clampE (litF 0.2) (litF 5.0) rawFac
          whenST (errRatio .<= 1) $ do
            writeD yCur (liveMTab yNext)
            writeD fCur (liveMTab fNext)
            writeTRef tRef tNext
          writeTRef dtRef (dt * fac)
        outBuf <- newMTab (forIx @(IxSum ODEStateIx IxUnit) (const 0))
        parForST_ @ODEStateIx (\i -> writeMTab outBuf (IxInL i) (liveMTab yCur ! i))
        nSt <- readTRef stepRef
        writeMTab outBuf (IxInR IxUnit) (i64ToF nSt)
        pure outBuf
      yFinal = forIx @ODEStateIx (\i -> resTab ! IxInL i)
      stepsTaken = resTab ! IxInR IxUnit
      energyOf y =
        sumIx @ODEStateIx $ \(IxOrd idx) ->
          let isQ = idx .< nOsc
              i = select isQ idx (idx - nOsc)
              qI = y ! IxOrd i
              pI = y ! IxOrd (i + nOsc)
              omega2 = litF 1.0 + litF 0.5 * (i64ToF i / i64ToF nOsc)
           in select isQ (litF 0.5 * omega2 * qI * qI + litF 0.0375 * qI * qI * qI * qI) (litF 0.5 * pI * pI)
      e0 = energyOf z0
      eEnd = energyOf yFinal
      rmsY = sqrt (dot yFinal yFinal / litF (fromIntegral dimD))
   in tabFromList @(IxFin 4) [e0, eEnd, rmsY, stepsTaken]

odeIntegratorBench :: BenchSpec
odeIntegratorBench =
  let dimD = 262144 -- 131,072 coupled nonlinear oscillators
      maxSteps = 16000
      tEnd = 600.0
      estSteps = 3200.0 :: Double
      estFlops = estSteps * fromIntegral dimD * 6.0 * 25.0
      memElems = estSteps * fromIntegral dimD * 40.0
      dEnv = bindDim "D" dimD emptyDimEnv
      chk v =
        printf "E0=%.2f EEnd=%.2f rms=%.4f steps=%.0f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "ode-integrator",
          bsGroup = "pde-physics",
          bsDomain = "Adaptive ODE Integration (RK54)",
          bsFeatures = "TensorST whileSTM, parForST_, sumST, adaptive step rejection",
          bsScaleDesc = printf "D=%d coupled Duffing oscillators, t=[0,%.0f]" dimD tEnd,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Memory-BW",
          bsRunF64 = \env -> runTabBench "ode-integrator" env dEnv emptyHostInputs (odeIntegratorKernel @Double dimD maxSteps tEnd) chk,
          bsRunF32 = \env -> runTabBench "ode-integrator" env dEnv emptyHostInputs (odeIntegratorKernel @Float dimD maxSteps tEnd) chk
        }

--------------------------------------------------------------------------------
-- Exported Group 1 List
--------------------------------------------------------------------------------

pdeAndPhysicsBenches :: [BenchSpec]
pdeAndPhysicsBenches =
  [ fluidSimBench,
    schrodingerBench,
    cgPDEBench,
    heatInverseBench,
    mdBench,
    raytraceBench,
    odeIntegratorBench
  ]
