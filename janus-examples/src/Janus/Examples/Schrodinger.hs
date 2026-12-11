{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      : Janus.Examples.Schrodinger
-- Description : 2D Time-Dependent Schrodinger Equation via purely functional split-step 2D FFT in Janus.Tensor.
--
-- Port of the Dex @schrodinger@ example solving
-- \(i\,\partial_t \psi = (-\tfrac{1}{2}\nabla^2 + V(x, y))\psi\)
-- via a purely functional Cooley-Tukey radix-2 2D FFT ('fft2dJanus',
-- 'ifft2dJanus') built from 'forIx', 'transposeTab', and 'foldl''
-- over radix-2 stages, iterated across time steps via 'Common.Tensor.runIterate'.
module Janus.Examples.Schrodinger
  ( SchrodingerConfig (..),
    defaultSchrodingerConfig,
    SchrodingerResult (..),
    Grid2D,
    ComplexGrid2D,
    lshift1Prim,
    bitRevPrim,
    lshift1,
    bitRevI64,
    fft2dJanus,
    ifft2dJanus,
    strangStepTensor,
    runSchrodinger,
    runWith,
    run,
  )
where

import Control.Monad (when)
import Data.Complex (Complex)
import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
import Janus.Constraints (ExpJanus, withJanusType)
import Janus.Examples.Common.CLI
  ( CommonOpts,
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.Plot (writeCSV)
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Let (ExpLet (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

-- | 2D square dynamic spatial\/spectral grid @(N, N)@.
type Grid2D = IxProd (IxDyn "N") (IxDyn "N")

-- | Stacked complex 2D grid @(2, N, N)@ storing @(Re, Im)@ planes.
type ComplexGrid2D = IxProd (IxFin 2) Grid2D

-- | Pair of real and imaginary @Grid2D@ tables.
type Complex2D = (Tab Grid2D (Expr Double), Tab Grid2D (Expr Double))

data SchrodingerConfig = SchrodingerConfig
  { scGridSize :: !Int,
    scDomainLen :: !Double,
    scDt :: !Double,
    scSteps :: !Int,
    scBarrierHeight :: !Double
  }
  deriving (Eq, Show)

defaultSchrodingerConfig :: SchrodingerConfig
defaultSchrodingerConfig =
  SchrodingerConfig
    { scGridSize = 64,
      scDomainLen = 16.0,
      scDt = 0.09,
      scSteps = 10,
      scBarrierHeight = 22.0
    }

data SchrodingerResult = SchrodingerResult
  { srGridSize :: !Int,
    srInitDensity :: !(VS.Vector Double),
    srFinalDensity :: !(VS.Vector Double),
    srPotential :: !(VS.Vector Double),
    srNorms :: !(VS.Vector Double),
    srNormInit :: !Double,
    srNormFinal :: !Double,
    srNormDrift :: !Double,
    srTransmissionFrac :: !Double,
    srPeakDensity :: !Double
  }
  deriving (Eq, Show)

isPowerOfTwo :: Int -> Bool
isPowerOfTwo n = n >= 4 && n <= 65536 && go n
  where
    go 1 = True
    go k = even k && go (k `div` 2)

ilog2 :: Int -> Int
ilog2 n = if n <= 1 then 0 else 1 + ilog2 (n `div` 2)

validateConfig :: SchrodingerConfig -> IO ()
validateConfig cfg = do
  when (not (isPowerOfTwo (scGridSize cfg))) $
    ioError (userError ("schrodinger: --grid must be a power of 2 in [4, 65536], got " ++ show (scGridSize cfg)))
  when (scDomainLen cfg <= 0.0 || isNaN (scDomainLen cfg) || isInfinite (scDomainLen cfg)) $
    ioError (userError ("schrodinger: --domain must be finite and > 0, got " ++ show (scDomainLen cfg)))
  when (scDt cfg <= 0.0 || isNaN (scDt cfg) || isInfinite (scDt cfg)) $
    ioError (userError ("schrodinger: --dt must be finite and > 0, got " ++ show (scDt cfg)))
  when (scSteps cfg < 1) $
    ioError (userError ("schrodinger: --steps must be >= 1, got " ++ show (scSteps cfg)))
  when (scBarrierHeight cfg < 0.0 || isNaN (scBarrierHeight cfg) || isInfinite (scBarrierHeight cfg)) $
    ioError (userError ("schrodinger: --barrier must be finite and >= 0, got " ++ show (scBarrierHeight cfg)))

--------------------------------------------------------------------------------
-- Bitwise Scalar Primitives & Pure Functional 2D Radix-2 FFT
--------------------------------------------------------------------------------

lshift1Core :: forall e. (ExpJanus e) => e Int64 -> e Int64
lshift1Core s =
  withJanusType @Int64 @e $
    ifThenElse (s `lt` 0) 0 (ifThenElse (s `lt` 62) (1 `lshift` s) 0)

lshift1Prim :: ScalarPrimSpec '[Int64] Int64
lshift1Prim = mkScalarPrim "fft_lshift1" $ \(HECons s HENil) -> lshift1Core s

bitRevCore :: forall e. (ExpJanus e) => e Int64 -> e Int64 -> e Int64
bitRevCore logN x0 =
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

bitRevPrim :: ScalarPrimSpec '[Int64, Int64] Int64
bitRevPrim = mkScalarPrim "fft_bitrev" $ \(HECons logN (HECons x0 HENil)) -> bitRevCore logN x0

lshift1 :: Expr Int64 -> Expr Int64
lshift1 s = callScalarPrim lshift1Prim (HDCons s HDNil)

bitRevI64 :: Expr Int64 -> Expr Int64 -> Expr Int64
bitRevI64 logN x = callScalarPrim bitRevPrim (HDCons logN (HDCons x HDNil))

packComplex :: Complex2D -> Tab ComplexGrid2D (Expr Double)
packComplex (re, im) = forIx (\(IxPair (IxOrd ch) p) -> select (ch .== 0) (re ! p) (im ! p))

unpackComplex :: Tab ComplexGrid2D (Expr Double) -> Complex2D
unpackComplex z = (forIx (\p -> z ! IxPair (IxConst 0) p), forIx (\p -> z ! IxPair (IxConst 1) p))

cmul :: Complex2D -> Complex2D -> Complex2D
cmul (ar, ai) (br, bi) =
  ( forIx (\p -> (ar ! p) * (br ! p) - (ai ! p) * (bi ! p)),
    forIx (\p -> (ar ! p) * (bi ! p) + (ai ! p) * (br ! p))
  )

-- | Pure functional 1D radix-2 Cooley-Tukey FFT along rows via 'foldl'' over stages.
fft1dRows :: Int -> Expr Double -> Complex2D -> Complex2D
fft1dRows logN signVal (re0, im0) =
  let nE = shapeSize @(IxDyn "N")
      twoPi = 2.0 * lit pi
      revTab = forIx @(IxDyn "N") (\i -> bitRevI64 (lit (fromIntegral logN)) (ixOrd i))
      twCos = forIx @(IxDyn "N") (\m -> cos (twoPi * castT (ixOrd m) / castT nE))
      twSin = forIx @(IxDyn "N") (\m -> signVal * sin (twoPi * castT (ixOrd m) / castT nE))
      -- Bit-reversal is an involution, so gather is exact.
      perm t = forIx @Grid2D (\(IxPair r c) -> t ! IxPair r (IxOrd (revTab ! c)))
      butterfly (re, im) s =
        let half = lit (2 ^ s :: Int64)
            step = lit (2 ^ (s + 1) :: Int64)
            stride = nE `quotT` step
            evalPair (IxPair r (IxOrd c)) f =
              let pos = c `remT` step
                  isUp = pos .< half
                  j = select isUp pos (pos - half)
                  base = (c `quotT` step) * step + j
                  ix0 = IxPair r (IxOrd base)
                  ix1 = IxPair r (IxOrd (base + half))
                  mIx = IxOrd (j * stride)
                  wr = twCos ! mIx
                  wi = twSin ! mIx
                  u0r = re ! ix0
                  u0i = im ! ix0
                  u1r = re ! ix1
                  u1i = im ! ix1
               in f isUp u0r u0i (wr * u1r - wi * u1i) (wr * u1i + wi * u1r)
         in ( forIx @Grid2D (\p -> evalPair p (\isUp u0r _ tr _ -> select isUp (u0r + tr) (u0r - tr))),
              forIx @Grid2D (\p -> evalPair p (\isUp _ u0i _ ti -> select isUp (u0i + ti) (u0i - ti)))
            )
   in foldl' butterfly (perm re0, perm im0) [0 .. logN - 1]

transposeComplex :: Complex2D -> Complex2D
transposeComplex (re, im) = (transposeTab re, transposeTab im)

-- | Pure functional 2D forward complex FFT: rows, transpose, rows, transpose.
fft2dJanus :: Int -> Complex2D -> Complex2D
fft2dJanus logN = transposeComplex . fft1dRows logN (-1.0) . transposeComplex . fft1dRows logN (-1.0)

-- | Pure functional 2D inverse complex FFT with @1 / N^2@ normalization.
ifft2dJanus :: Int -> Complex2D -> Complex2D
ifft2dJanus logN z =
  let nE = shapeSize @(IxDyn "N")
      invN2 = 1.0 / castT (nE * nE)
      (re, im) = transposeComplex . fft1dRows logN 1.0 . transposeComplex . fft1dRows logN 1.0 $ z
   in (forIx (\p -> (re ! p) * invN2), forIx (\p -> (im ! p) * invN2))

--------------------------------------------------------------------------------
-- TDSE Potential, Initial Wavepacket, and Strang-Split Propagation
--------------------------------------------------------------------------------

coordOf :: Expr Double -> IxExpr (IxDyn "N") -> Expr Double
coordOf domainLen i = (-0.5) * domainLen + castT (ixOrd i) * (domainLen / castT (shapeSize @(IxDyn "N")))

potentialField :: Expr Double -> Expr Double -> Tab Grid2D (Expr Double)
potentialField domainLen barrierH = forIx @Grid2D $ \(IxPair r c) ->
  let x = coordOf domainLen c
      y = coordOf domainLen r
   in select (abs x .< 0.35) (select (abs y .>= 0.9 .&& abs y .<= 2.2) 0.0 barrierH) 0.0

initWavepacketTensor :: Expr Double -> Tab ComplexGrid2D (Expr Double)
initWavepacketTensor domainLen =
  let rawRe = forIx @Grid2D $ \(IxPair r c) ->
        let x = coordOf domainLen c
            y = coordOf domainLen r
         in exp (-((x + 2.6) * (x + 2.6) + y * y) / (2.0 * 1.1 * 1.1)) * cos (4.6 * x)
      rawIm = forIx @Grid2D $ \(IxPair r c) ->
        let x = coordOf domainLen c
            y = coordOf domainLen r
         in exp (-((x + 2.6) * (x + 2.6) + y * y) / (2.0 * 1.1 * 1.1)) * sin (4.6 * x)
      invNormTab =
        letTab
          ( forIx @IxUnit
              (\_ -> 1.0 / sqrt (sumIx @Grid2D (\p -> (rawRe ! p) * (rawRe ! p) + (rawIm ! p) * (rawIm ! p))))
          )
      invNorm = invNormTab ! IxUnit
   in packComplex (fmap (* invNorm) rawRe, fmap (* invNorm) rawIm)

-- | Single symplectic Strang-split TDSE timestep returning @(psiNext, norm)@.
strangStepTensor ::
  Int ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab ComplexGrid2D (Expr Double) ->
  Tab (IxSum ComplexGrid2D IxUnit) (Expr Double)
strangStepTensor logN domainLen dt barrierH _t psiTab =
  let nE = shapeSize @(IxDyn "N")
      vTab = potentialField domainLen barrierH
      potHalf =
        ( forIx @Grid2D (\p -> cos (0.5 * dt * (vTab ! p))),
          forIx @Grid2D (\p -> negate (sin (0.5 * dt * (vTab ! p))))
        )
      freqK kIdx =
        let halfN = nE `quotT` 2
         in (2.0 * lit pi / domainLen) * castT (select (kIdx .< halfN) kIdx (kIdx - nE))
      k2HalfDt (IxPair (IxOrd r) (IxOrd c)) =
        let ky = freqK r
            kx = freqK c
         in 0.5 * (kx * kx + ky * ky) * dt
      kinFull =
        ( forIx @Grid2D (cos . k2HalfDt),
          forIx @Grid2D (negate . sin . k2HalfDt)
        )
      psi1 = cmul potHalf (unpackComplex psiTab)
      psi2 = ifft2dJanus logN (cmul kinFull (fft2dJanus logN psi1))
      psiNext@(reN, imN) = cmul potHalf psi2
      normNext = sumIx @Grid2D (\p -> (reN ! p) * (reN ! p) + (imN ! p) * (imN ! p))
      normTab = letTab (forIx @IxUnit (\_ -> normNext))
      packed = packComplex psiNext
   in concatTab packed normTab

--------------------------------------------------------------------------------
-- Host Runner & Output
--------------------------------------------------------------------------------

-- | Precomputed time-invariant Strang-split context:
-- @[potHalfRe, potHalfIm, kinFullRe, kinFullIm]@ across @Grid2D@.
type StrangCtx = IxProd (IxFin 4) Grid2D

-- | Native @Complex Double@ 1D radix-2 Cooley-Tukey FFT along rows: each
-- butterfly stage runs a SINGLE @forIx \@Grid2D@ over @Complex Double@
-- (halving butterfly passes vs separate real/imag tables).
fft1dRowsC ::
  Int ->
  Tab (IxDyn "N") (Expr Int64) ->
  Tab (IxDyn "N") (Expr (Complex Double)) ->
  Tab Grid2D (Expr (Complex Double)) ->
  Tab Grid2D (Expr (Complex Double))
fft1dRowsC logN revTab twTab z0 =
  let nE = shapeSize @(IxDyn "N")
      perm = letTab (forIx @Grid2D (\(IxPair r c) -> z0 ! IxPair r (IxOrd (revTab ! c))))
      butterfly cur s =
        let half = lit (2 ^ s :: Int64)
            step = lit (2 ^ (s + 1) :: Int64)
            stride = nE `quotT` step
         in letTab $
              forIx @Grid2D $ \(IxPair r (IxOrd c)) ->
                let pos = c `remT` step
                    isUp = pos .< half
                    j = select isUp pos (pos - half)
                    base = (c `quotT` step) * step + j
                    u0 = cur ! IxPair r (IxOrd base)
                    u1 = cur ! IxPair r (IxOrd (base + half))
                    t = (twTab ! IxOrd (j * stride)) * u1
                 in select isUp (u0 + t) (u0 - t)
   in foldl' butterfly perm [0 .. logN - 1]

-- | Precompute @[potHalfRe, potHalfIm, kinFullRe, kinFullIm]@ once before the
-- time-stepping loop (eliminating 16,384 trig evaluations per step).
precomputeStrangCtx :: Expr Double -> Expr Double -> Expr Double -> Tab StrangCtx (Expr Double)
precomputeStrangCtx domainLen dt barrierH =
  let nE = shapeSize @(IxDyn "N")
      vTab = potentialField domainLen barrierH
      freqK kIdx =
        let halfN = nE `quotT` 2
         in (2.0 * lit pi / domainLen) * castT (select (kIdx .< halfN) kIdx (kIdx - nE))
      k2HalfDt (IxPair (IxOrd r) (IxOrd c)) =
        let ky = freqK r
            kx = freqK c
         in 0.5 * (kx * kx + ky * ky) * dt
   in forIx @StrangCtx $ \(IxPair (IxOrd ch) p) ->
        let vPhase = 0.5 * dt * (vTab ! p)
            kPhase = k2HalfDt p
         in select
              (ch .== 0)
              (cos vPhase)
              (select (ch .== 1) (negate (sin vPhase)) (select (ch .== 2) (cos kPhase) (negate (sin kPhase))))

-- | Fast Strang-split step using precomputed propagators in @StrangCtx@ and
-- single-pass native @Complex Double@ radix-2 FFT butterflies.
strangStepWithCtx ::
  Int ->
  Expr Int64 ->
  Tab StrangCtx (Expr Double) ->
  Tab ComplexGrid2D (Expr Double) ->
  Tab (IxSum ComplexGrid2D IxUnit) (Expr Double)
strangStepWithCtx logN _ ctx psiTab =
  let nE = shapeSize @(IxDyn "N")
      invN2 = mkComplexT (1.0 / castT (nE * nE)) 0.0
      twoPi = 2.0 * lit pi
      revTab = forIx @(IxDyn "N") (\i -> bitRevI64 (lit (fromIntegral logN)) (ixOrd i))
      twFwd = forIx @(IxDyn "N") $ \m ->
        let ang = twoPi * castT (ixOrd m) / castT nE
         in mkComplexT (cos ang) (negate (sin ang))
      twInv = fmap conjT twFwd
      potHalf = forIx @Grid2D (\p -> mkComplexT (ctx ! IxPair (IxConst 0) p) (ctx ! IxPair (IxConst 1) p))
      kinFull = forIx @Grid2D (\p -> mkComplexT (ctx ! IxPair (IxConst 2) p) (ctx ! IxPair (IxConst 3) p))
      psiC = forIx @Grid2D (\p -> mkComplexT (psiTab ! IxPair (IxConst 0) p) (psiTab ! IxPair (IxConst 1) p))
      fft2 z =
        let t1 = letTab (transposeTab (fft1dRowsC logN revTab twFwd z))
            t2 = fft1dRowsC logN revTab twFwd t1
         in letTab (transposeTab t2)
      ifft2 z =
        let t1 = letTab (transposeTab (fft1dRowsC logN revTab twInv z))
            t2 = fft1dRowsC logN revTab twInv t1
         in letTab (fmap (* invN2) (transposeTab t2))
      psi1 = letTab (forIx @Grid2D (\p -> (potHalf ! p) * (psiC ! p)))
      psiK = fft2 psi1
      psiKStepped = letTab (forIx @Grid2D (\p -> (kinFull ! p) * (psiK ! p)))
      psi2 = ifft2 psiKStepped
      psiNext = letTab (forIx @Grid2D (\p -> (potHalf ! p) * (psi2 ! p)))
      normNext = sumIx @Grid2D (\p -> magSqT (psiNext ! p))
      normTab = letTab (forIx @IxUnit (\_ -> normNext))
      packed =
        forIx @ComplexGrid2D $ \(IxPair (IxOrd ch) p) ->
          select (ch .== 0) (realPartT (psiNext ! p)) (imagPartT (psiNext ! p))
   in concatTab packed normTab

-- | Parallel post-processing kernel computing initial & final probability
-- densities plus @[n0, transSum, peakDensity]@ in ONE launch.
analyzeWaveKernel ::
  Expr Double ->
  Tab ComplexGrid2D (Expr Double) ->
  Tab ComplexGrid2D (Expr Double) ->
  Tab (IxSum (IxProd (IxFin 2) Grid2D) (IxFin 3)) (Expr Double)
analyzeWaveKernel domainLen psi0 psiFin =
  let densOf psi =
        forIx @Grid2D $ \p ->
          let r = psi ! IxPair (IxConst 0) p
              i = psi ! IxPair (IxConst 1) p
           in r * r + i * i
      d0 = densOf psi0
      dFin = densOf psiFin
      n0 = sumIx @Grid2D (d0 !)
      transSum =
        sumIx @Grid2D $ \p@(IxPair _ c) ->
          select (coordOf domainLen c .> 0.35) (dFin ! p) 0.0
      peakD = maxIx @Grid2D (dFin !)
      densBoth =
        forIx @(IxProd (IxFin 2) Grid2D) $ \(IxPair (IxOrd ch) p) ->
          select (ch .== 0) (d0 ! p) (dFin ! p)
      statsTab = letTab (tabFromList @(IxFin 3) [n0, transSum, peakD])
   in concatTab densBoth statsTab

runSchrodinger :: CommonOpts -> SchrodingerConfig -> IO SchrodingerResult
runSchrodinger opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let n = scGridSize cfg
      logN = ilog2 n
      nCells = n * n
      dEnv = bindDim "Steps" (scSteps cfg) . bindDim "N" n $ emptyDimEnv

  potVec :&: stepNorms :&: anOut <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \domLen dt bH ->
          let psi0 = initWavepacketTensor domLen
              pot = potentialField domLen bH
              ctx = precomputeStrangCtx domLen dt bH
              (psiFin, sNorms) =
                iterateStepsWithCtx @(IxDyn "Steps")
                  (strangStepWithCtx logN)
                  ctx
                  psi0
              aOut = analyzeWaveKernel domLen psi0 psiFin
           in pot :&: sNorms :&: aOut
      )
      (scDomainLen cfg)
      (scDt cfg)
      (scBarrierHeight cfg)
  let initDens = VS.slice 0 nCells anOut
      finalDens = VS.slice nCells nCells anOut
      n0 = anOut VS.! (2 * nCells)
      transSum = anOut VS.! (2 * nCells + 1)
      peakD = anOut VS.! (2 * nCells + 2)
      normsVec = VS.cons n0 stepNorms
      nFin = normsVec VS.! scSteps cfg
      drift = abs (nFin - n0) / max 1.0 (abs n0)
  pure
    SchrodingerResult
      { srGridSize = n,
        srInitDensity = initDens,
        srFinalDensity = finalDens,
        srPotential = potVec,
        srNorms = normsVec,
        srNormInit = n0,
        srNormFinal = nFin,
        srNormDrift = drift,
        srTransmissionFrac = if nFin > 0.0 then transSum / nFin else 0.0,
        srPeakDensity = peakD
      }

normalizeField :: VS.Vector Double -> VS.Vector Double
normalizeField v =
  let mx = if VS.null v then 1.0 else VS.maximum v
      sc = if mx > 1.0e-15 then 1.0 / mx else 1.0
   in VS.map (max 0.0 . min 1.0 . (* sc)) v

fmtFixed, fmtSci :: Int -> Double -> String
fmtFixed d x = showFFloat (Just d) (if x == 0.0 then 0.0 else x) ""
fmtSci d x = showEFloat (Just d) (if x == 0.0 then 0.0 else x) ""

runWith :: CommonOpts -> SchrodingerConfig -> IO ()
runWith opts cfg = do
  res <- runSchrodinger opts cfg
  outDir <- ensureOutputDir opts
  let n = srGridSize res
      n0 = srNormInit res
      dt = scDt cfg
      normRows =
        [ [fromIntegral k, fromIntegral k * dt, max 0.0 nv, abs (nv - n0) / max 1.0 (abs n0)]
          | (k, nv) <- zip [0 :: Int ..] (VS.toList (srNorms res))
        ]
  writePNGViridis (outDir </> "schrodinger_density.png") n n (normalizeField (srFinalDensity res))
  writePNGViridis (outDir </> "schrodinger_initial.png") n n (normalizeField (srInitDensity res))
  writePNGViridis (outDir </> "schrodinger_potential.png") n n (normalizeField (srPotential res))
  writeCSV (outDir </> "schrodinger_norm.csv") ["step", "time", "norm", "norm_drift"] normRows
  putStrLn "=== Janus 2D Time-Dependent Schrodinger Equation (Split-Step 2D FFT) ==="
  putStrLn ("grid_size: " ++ show n)
  putStrLn ("steps: " ++ show (scSteps cfg))
  putStrLn ("norm_init: " ++ fmtFixed 10 (srNormInit res))
  putStrLn ("norm_final: " ++ fmtFixed 10 (srNormFinal res))
  putStrLn ("norm_drift: " ++ fmtSci 6 (srNormDrift res))
  putStrLn ("transmission_frac: " ++ fmtFixed 6 (srTransmissionFrac res))
  putStrLn ("peak_density: " ++ fmtSci 6 (srPeakDensity res))

run :: CommonOpts -> IO ()
run opts = runWith opts defaultSchrodingerConfig
