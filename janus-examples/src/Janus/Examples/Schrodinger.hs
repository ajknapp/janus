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
-- 'ifft2dJanus') built from 'forIx', 'letTab', 'transposeTab', and 'foldl''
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
import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
import Janus.Constraints (ExpJanus, withJanusType)
import Janus.Examples.Common.CLI
  ( CommonOpts,
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.Plot (writeCSV)
import Janus.Examples.Common.Tensor (runIterate, shapeSize, shareTab)
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Let (ExpLet (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

-- | 2D square dynamic spatial\/spectral grid @(N, N)@.
type Grid2D = 'IxProd ('IxDyn "N") ('IxDyn "N")

-- | Stacked complex 2D grid @(2, N, N)@ storing @(Re, Im)@ planes.
type ComplexGrid2D = 'IxProd ('IxFin 2) Grid2D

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
packComplex (re, im) = forIx (\ix -> select (ixOrd (ixFst ix) .== 0) (re ! ixSnd ix) (im ! ixSnd ix))

unpackComplex :: Tab ComplexGrid2D (Expr Double) -> Complex2D
unpackComplex z = (forIx (\p -> z ! ixPair (ixConst 0) p), forIx (\p -> z ! ixPair (ixConst 1) p))

cmul :: Complex2D -> Complex2D -> Complex2D
cmul (ar, ai) (br, bi) =
  ( shareTab $ forIx (\p -> (ar ! p) * (br ! p) - (ai ! p) * (bi ! p)),
    shareTab $ forIx (\p -> (ar ! p) * (bi ! p) + (ai ! p) * (br ! p))
  )

-- | Pure functional 1D radix-2 Cooley-Tukey FFT along rows via 'foldl'' over stages.
fft1dRows :: Int -> Expr Double -> Complex2D -> Complex2D
fft1dRows logN signVal (re0, im0) =
  let nE = shapeSize @('IxDyn "N")
      twoPi = 2.0 * lit pi
      revTab = shareTab $ forIx @('IxDyn "N") (\i -> bitRevI64 (lit (fromIntegral logN)) (ixOrd i))
      twCos = shareTab $ forIx @('IxDyn "N") (\m -> cos (twoPi * castT (ixOrd m) / castT nE))
      twSin = shareTab $ forIx @('IxDyn "N") (\m -> signVal * sin (twoPi * castT (ixOrd m) / castT nE))
      -- Bit-reversal is an involution, so gather is exact.
      perm t = shareTab $ forIx @Grid2D (\p -> t ! ixPair (ixFst p) (ixFromOrd (revTab ! ixSnd p)))
      butterfly (re, im) s =
        let half = lit (2 ^ s :: Int64)
            step = lit (2 ^ (s + 1) :: Int64)
            stride = nE `quotT` step
            evalPair p f =
              let r = ixFst p
                  c = ixOrd (ixSnd p)
                  pos = c `remT` step
                  isUp = pos .< half
                  j = select isUp pos (pos - half)
                  base = (c `quotT` step) * step + j
                  ix0 = ixPair r (ixFromOrd base)
                  ix1 = ixPair r (ixFromOrd (base + half))
                  mIx = ixFromOrd (j * stride)
                  wr = twCos ! mIx
                  wi = twSin ! mIx
                  u0r = re ! ix0
                  u0i = im ! ix0
                  u1r = re ! ix1
                  u1i = im ! ix1
               in f isUp u0r u0i (wr * u1r - wi * u1i) (wr * u1i + wi * u1r)
         in ( shareTab $ forIx @Grid2D (\p -> evalPair p (\isUp u0r _ tr _ -> select isUp (u0r + tr) (u0r - tr))),
              shareTab $ forIx @Grid2D (\p -> evalPair p (\isUp _ u0i _ ti -> select isUp (u0i + ti) (u0i - ti)))
            )
   in foldl' butterfly (perm re0, perm im0) [0 .. logN - 1]

transposeComplex :: Complex2D -> Complex2D
transposeComplex (re, im) = (shareTab (transposeTab re), shareTab (transposeTab im))

-- | Pure functional 2D forward complex FFT: rows, transpose, rows, transpose.
fft2dJanus :: Int -> Complex2D -> Complex2D
fft2dJanus logN = transposeComplex . fft1dRows logN (-1.0) . transposeComplex . fft1dRows logN (-1.0)

-- | Pure functional 2D inverse complex FFT with @1 / N^2@ normalization.
ifft2dJanus :: Int -> Complex2D -> Complex2D
ifft2dJanus logN z =
  let nE = shapeSize @('IxDyn "N")
      invN2 = 1.0 / castT (nE * nE)
      (re, im) = transposeComplex . fft1dRows logN 1.0 . transposeComplex . fft1dRows logN 1.0 $ z
   in (shareTab (fmap (* invN2) re), shareTab (fmap (* invN2) im))

--------------------------------------------------------------------------------
-- TDSE Potential, Initial Wavepacket, and Strang-Split Propagation
--------------------------------------------------------------------------------

coordOf :: Expr Double -> IxExpr ('IxDyn "N") -> Expr Double
coordOf domainLen i = (-0.5) * domainLen + castT (ixOrd i) * (domainLen / castT (shapeSize @('IxDyn "N")))

potentialField :: Expr Double -> Expr Double -> Tab Grid2D (Expr Double)
potentialField domainLen barrierH = forIx @Grid2D $ \p ->
  let x = coordOf domainLen (ixSnd p)
      y = coordOf domainLen (ixFst p)
   in select (abs x .< 0.35) (select (abs y .>= 0.9 .&& abs y .<= 2.2) 0.0 barrierH) 0.0

initWavepacketTensor :: Expr Double -> Tab ComplexGrid2D (Expr Double)
initWavepacketTensor domainLen =
  let rawRe = shareTab $ forIx @Grid2D $ \p ->
        let x = coordOf domainLen (ixSnd p)
            y = coordOf domainLen (ixFst p)
         in exp (-((x + 2.6) * (x + 2.6) + y * y) / (2.0 * 1.1 * 1.1)) * cos (4.6 * x)
      rawIm = shareTab $ forIx @Grid2D $ \p ->
        let x = coordOf domainLen (ixSnd p)
            y = coordOf domainLen (ixFst p)
         in exp (-((x + 2.6) * (x + 2.6) + y * y) / (2.0 * 1.1 * 1.1)) * sin (4.6 * x)
      invNorm = 1.0 / sqrt (sumIx @Grid2D (\p -> (rawRe ! p) * (rawRe ! p) + (rawIm ! p) * (rawIm ! p)))
   in packComplex (fmap (* invNorm) rawRe, fmap (* invNorm) rawIm)

-- | Single symplectic Strang-split TDSE timestep returning @(psiNext, norm)@.
strangStepTensor ::
  Int ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab ComplexGrid2D (Expr Double) ->
  Tab ('IxSum ComplexGrid2D 'IxUnit) (Expr Double)
strangStepTensor logN domainLen dt barrierH _t psiTab =
  let nE = shapeSize @('IxDyn "N")
      vTab = shareTab (potentialField domainLen barrierH)
      potHalf =
        ( shareTab $ fmap (\v -> cos (0.5 * dt * v)) vTab,
          shareTab $ fmap (\v -> negate (sin (0.5 * dt * v))) vTab
        )
      freqK kIdx =
        let halfN = nE `quotT` 2
         in (2.0 * lit pi / domainLen) * castT (select (kIdx .< halfN) kIdx (kIdx - nE))
      k2HalfDt p =
        let ky = freqK (ixOrd (ixFst p))
            kx = freqK (ixOrd (ixSnd p))
         in 0.5 * (kx * kx + ky * ky) * dt
      kinFull =
        ( shareTab $ forIx @Grid2D (cos . k2HalfDt),
          shareTab $ forIx @Grid2D (negate . sin . k2HalfDt)
        )
      psi1 = cmul potHalf (unpackComplex psiTab)
      psi2 = ifft2dJanus logN (cmul kinFull (fft2dJanus logN psi1))
      psiNext@(reN, imN) = cmul potHalf psi2
      normNext = sumIx @Grid2D (\p -> (reN ! p) * (reN ! p) + (imN ! p) * (imN ! p))
      packed = packComplex psiNext
   in forIx (\ix -> ixCase ix (packed !) (const normNext))

--------------------------------------------------------------------------------
-- Host Runner & Output
--------------------------------------------------------------------------------

densityOf :: Int -> VS.Vector Double -> VS.Vector Double
densityOf nCells psi = VS.generate nCells (\k -> let r = psi VS.! k; i = psi VS.! (nCells + k) in r * r + i * i)

runSchrodinger :: CommonOpts -> SchrodingerConfig -> IO SchrodingerResult
runSchrodinger opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let n = scGridSize cfg
      logN = ilog2 n
      nCells = n * n
      dEnv = bindDim "N" n emptyDimEnv

  psi0 <- runTensorWith opts bCfg dEnv initWavepacketTensor (scDomainLen cfg)
  potVec <- runTensorWith opts bCfg dEnv potentialField (scDomainLen cfg) (scBarrierHeight cfg)
  (psiFin, stepNorms) <-
    runIterate @ComplexGrid2D @'IxUnit
      opts
      bCfg
      dEnv
      (scSteps cfg)
      (strangStepTensor logN (lit (scDomainLen cfg)) (lit (scDt cfg)) (lit (scBarrierHeight cfg)))
      psi0

  let initDens = densityOf nCells psi0
      finalDens = densityOf nCells psiFin
      n0 = VS.sum initDens
      normsVec = VS.cons n0 stepNorms
      nFin = normsVec VS.! scSteps cfg
      drift = abs (nFin - n0) / max 1.0 (abs n0)
      dx = scDomainLen cfg / fromIntegral n
      transSum =
        VS.ifoldl'
          (\acc idx d -> if (-0.5) * scDomainLen cfg + fromIntegral (idx `mod` n) * dx > 0.35 then acc + d else acc)
          0.0
          finalDens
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
        srPeakDensity = if VS.null finalDens then 0.0 else VS.maximum finalDens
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
