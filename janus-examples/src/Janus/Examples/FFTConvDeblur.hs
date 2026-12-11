{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | 2D Complex Fourier Image Filtering, Wiener Deconvolution & Differentiable
-- Total-Variation (TV) Image Deblurring in @Janus.Tensor@.
--
-- Showcases native @Complex Double@ tensor algebra ('mkComplexT', 'conjT',
-- 'realPartT', 'magSqT'), BLIS complex 'matmul' for 2D separable DFT/IDFT,
-- and reverse-mode 'valueAndGrad' inside compiled 'runIterateWithCtx':
--
-- 1. __2D Complex Separable DFT & IDFT (@32 x 32@)__: computes
--    @F(X) = W X W^T@ and @F^{-1}(Y) = (1/N^2) W* Y W^H@ using native
--    @Complex Double@ 'matmul', verifying Parseval's identity
--    @sum |X|^2 == (1/N^2) sum |F(X)|^2@ and roundtrip error $< 10^{-11}$.
-- 2. __Closed-Form Complex Wiener Deconvolution__: blurs a @32 x 32@ geometric
--    phantom with a periodic 2D Gaussian PSF + additive noise and restores it
--    in frequency space via @H* / (|H|^2 + lambda_W)@.
-- 3. __AD-Optimized Total-Variation (TV) Regularized Deblurring__: minimizes
--    @0.5 ||K * u - y||^2 + beta * sum sqrt((dx u)^2 + (dy u)^2 + eps)@ via
--    compiled Adam ('runIterateWithCtx'), achieving strong PSNR recovery over
--    the blurred noisy observation!
module Janus.Examples.FFTConvDeblur
  ( ImgN,
    DeblurConfig (..),
    defaultDeblurConfig,
    DeblurResult (..),
    dft2D,
    idft2D,
    wienerDeblurKernel,
    tvDeblurLoss,
    runFFTConvDeblur,
    runWith,
    run,
  )
where

import Data.Complex (Complex)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Image (writePNGGray)
import Janus.Examples.Common.PRNG (randNormal01, randSplitKey)
import Janus.Examples.Common.Plot (writeCSV)
import Janus.Examples.Common.Tensor (clampE, runIterateWithCtx)
import Janus.Tensor
  ( Expr,
    IxExpr (IxConst, IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    MatrixTab,
    Tab,
    castT,
    concatTab,
    conjT,
    emptyDimEnv,
    forIx,
    ixOrd,
    lit,
    magSqT,
    matmul,
    mkComplexT,
    norm,
    realPartT,
    remT,
    select,
    sumIx,
    tabFromList,
    (!),
    (.==),
  )
import Janus.Tensor.AD (valueAndGrad)
import System.FilePath ((</>))
import Text.Printf (printf)

type ImgN = 32

type ImgIx = IxProd (IxFin ImgN) (IxFin ImgN)

-- TV Adam state: [3, 32, 32]
type TVState = IxProd (IxFin 3) ImgIx

-- TV Context: [2, 32, 32] = (yObs, precomputed circulant blur matrix cMat)
type TVCtx = IxProd (IxFin 2) ImgIx

type TVDiag = IxFin 2

data DeblurConfig = DeblurConfig
  { dbPsfSigma :: !Double,
    dbNoiseStd :: !Double,
    dbWienerReg :: !Double,
    dbTVWeight :: !Double,
    dbTVSteps :: !Int,
    dbTVLR :: !Double
  }
  deriving (Eq, Show)

defaultDeblurConfig :: DeblurConfig
defaultDeblurConfig =
  DeblurConfig
    { dbPsfSigma = 1.6,
      dbNoiseStd = 0.025,
      dbWienerReg = 0.015,
      dbTVWeight = 0.004,
      dbTVSteps = 45,
      dbTVLR = 0.05
    }

data DeblurResult = DeblurResult
  { dbrRoundtripErr :: !Double,
    dbrParsevalRelErr :: !Double,
    dbrBlurredPSNR :: !Double,
    dbrWienerPSNR :: !Double,
    dbrTVPSNR :: !Double,
    dbrCleanImg :: !(VS.Vector Double),
    dbrBlurredImg :: !(VS.Vector Double),
    dbrWienerImg :: !(VS.Vector Double),
    dbrTVImg :: !(VS.Vector Double),
    dbrTVTrace :: ![(Int, Double, Double)]
  }
  deriving (Eq, Show)

-- | @32 x 32@ complex DFT twiddle matrix @W[k, n] = exp(-2 pi i k n / 32)@.
dftMatrix :: MatrixTab ImgN ImgN (Expr (Complex Double))
dftMatrix =
  forIx @ImgIx $ \(IxPair (IxOrd k) (IxOrd n)) ->
    let angle = lit (-2.0 * pi / 32.0) * castT k * castT n
     in mkComplexT (cos angle) (sin angle)

idftMatrix :: MatrixTab ImgN ImgN (Expr (Complex Double))
idftMatrix = fmap conjT dftMatrix

-- | 2D complex forward DFT: @W * X * W@ (since @W@ is symmetric!).
dft2D :: MatrixTab ImgN ImgN (Expr (Complex Double)) -> MatrixTab ImgN ImgN (Expr (Complex Double))
dft2D x = matmul (matmul dftMatrix x) dftMatrix

-- | 2D complex inverse DFT: @(1 / 32^2) * W* * Y * W*@.
idft2D :: MatrixTab ImgN ImgN (Expr (Complex Double)) -> MatrixTab ImgN ImgN (Expr (Complex Double))
idft2D y =
  let invN2 = mkComplexT (lit (1.0 / (32.0 * 32.0))) 0.0
   in fmap (* invN2) (matmul (matmul idftMatrix y) idftMatrix)

-- | Periodic 2D Gaussian PSF normalized to unit sum (centered at (0, 0)).
gaussianPSFClean :: Expr Double -> MatrixTab ImgN ImgN (Expr Double)
gaussianPSFClean sigma =
  let inv2Sig2 = 1.0 / (2.0 * sigma * sigma)
      raw =
        forIx @ImgIx $ \(IxPair (IxOrd r) (IxOrd c)) ->
          let rf = castT r :: Expr Double
              cf = castT c :: Expr Double
              -- Periodic chord distance using sin(pi * k / N) or exact half-period shift
              -- Exact periodic distance: min(k, 32-k) via abs(k - 16) -> 16 - abs(k - 16)!
              dr = 16.0 - abs (rf - 16.0)
              dc = 16.0 - abs (cf - 16.0)
           in exp (-(dr * dr + dc * dc) * inv2Sig2)
      total = sumIx @ImgIx (raw !)
   in fmap (/ total) raw

-- | Precomputed @32 x 32@ circulant 1D Gaussian blur matrix @C[i, j] = k1D[(i - j) mod 32]@.
blurCirculantMatrix :: Expr Double -> MatrixTab ImgN ImgN (Expr Double)
blurCirculantMatrix sigma =
  let inv2Sig2 = 1.0 / (2.0 * sigma * sigma)
      kRaw =
        forIx @(IxFin ImgN) $ \(IxOrd i) ->
          let d = 16.0 - abs (castT i - 16.0)
           in exp (-(d * d) * inv2Sig2)
      kSum = sumIx @(IxFin ImgN) (kRaw !)
      k1D = fmap (/ kSum) kRaw
   in forIx @ImgIx $ \(IxPair (IxOrd r) (IxOrd c)) ->
        let idx = remT (r - c + 32) 32
         in k1D ! IxOrd idx

-- | Closed-form complex Fourier Wiener deconvolution:
-- @U_hat = (conj(H_hat) / (|H_hat|^2 + reg)) * Y_hat@.
wienerDeblurKernel ::
  Expr Double ->
  Expr Double ->
  MatrixTab ImgN ImgN (Expr Double) ->
  MatrixTab ImgN ImgN (Expr Double)
wienerDeblurKernel sigma reg yObs =
  let hHat = dft2D (fmap (`mkComplexT` 0.0) (gaussianPSFClean sigma))
      yHat = dft2D (fmap (`mkComplexT` 0.0) yObs)
      uHat =
        forIx @ImgIx $ \ij ->
          let h = hHat ! ij
              denom = magSqT h + reg
              invDen = mkComplexT (1.0 / denom) 0.0
           in conjT h * invDen * (yHat ! ij)
   in fmap (clampE 0.0 1.0 . realPartT) (idft2D uHat)

-- | Smooth isotropic Total-Variation regularized deconvolution objective with
-- precomputed circulant blur matrix @cMat@.
tvDeblurLossWithC ::
  Expr Double ->
  MatrixTab ImgN ImgN (Expr Double) ->
  MatrixTab ImgN ImgN (Expr Double) ->
  MatrixTab ImgN ImgN (Expr Double) ->
  Expr Double
tvDeblurLossWithC tvWeight cMat yObs u =
  let ku = matmul (matmul cMat u) cMat
      dataTerm =
        0.5
          * sumIx @ImgIx (\ij -> let d = (ku ! ij) - (yObs ! ij) in d * d)
          / 1024.0
      tvTerm =
        tvWeight
          * sumIx @ImgIx
            ( \(IxPair (IxOrd r) (IxOrd c)) ->
                let cur = u ! IxPair (IxOrd r) (IxOrd c)
                    dx = (u ! IxPair (IxOrd r) (IxOrd (remT (c + 1) 32))) - cur
                    dy = (u ! IxPair (IxOrd (remT (r + 1) 32)) (IxOrd c)) - cur
                 in sqrt (dx * dx + dy * dy + 1.0e-4)
            )
          / 1024.0
   in dataTerm + tvTerm

-- | Smooth isotropic Total-Variation regularized deconvolution objective:
-- @0.5 / N^2 ||K * u - y||^2 + tvWeight / N^2 * sum sqrt((dx u)^2 + (dy u)^2 + 1e-4)@.
tvDeblurLoss ::
  Expr Double ->
  Expr Double ->
  MatrixTab ImgN ImgN (Expr Double) ->
  MatrixTab ImgN ImgN (Expr Double) ->
  Expr Double
tvDeblurLoss sigma tvWeight = tvDeblurLossWithC tvWeight (blurCirculantMatrix sigma)

tvAdamStep ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab TVCtx (Expr Double) ->
  Tab TVState (Expr Double) ->
  Tab (IxSum TVState TVDiag) (Expr Double)
tvAdamStep tvWeight lr t ctx st =
  let yObs = forIx @ImgIx (\ij -> ctx ! IxPair (IxConst 0) ij)
      cMat = forIx @ImgIx (\ij -> ctx ! IxPair (IxConst 1) ij)
      u = forIx @ImgIx (\ij -> st ! IxPair (IxConst 0) ij)
      m = forIx @ImgIx (\ij -> st ! IxPair (IxConst 1) ij)
      v = forIx @ImgIx (\ij -> st ! IxPair (IxConst 2) ij)
      (lossVal, g) = valueAndGrad (tvDeblurLossWithC tvWeight cMat yObs) u
      tF = castT (t + 1) :: Expr Double
      (b1, b2) = (0.9 :: Expr Double, 0.999 :: Expr Double)
      invBc1 = 1.0 / (1.0 - b1 ** tF)
      invBc2 = 1.0 / (1.0 - b2 ** tF)
      newM = forIx @ImgIx (\ij -> b1 * (m ! ij) + (1.0 - b1) * (g ! ij))
      newV = forIx @ImgIx (\ij -> b2 * (v ! ij) + (1.0 - b2) * (g ! ij) * (g ! ij))
      newU =
        forIx @ImgIx $ \ij ->
          clampE 0.0 1.0 ((u ! ij) - lr * ((newM ! ij) * invBc1) / (sqrt ((newV ! ij) * invBc2) + 1.0e-8))
      nextSt =
        forIx @TVState $ \(IxPair (IxOrd k) ij) ->
          select (k .== 0) (newU ! ij) (select (k .== 1) (newM ! ij) (newV ! ij))
      diag = tabFromList @TVDiag [lossVal, norm g]
   in concatTab nextSt diag

-- | Synthetic 32x32 geometric phantom (bright disc, crisp square, and dark cavity).
generatePhantom :: VS.Vector Double
generatePhantom =
  VS.generate (32 * 32) $ \idx ->
    let r = idx `div` 32
        c = idx `mod` 32
        inBox = r >= 5 && r <= 15 && c >= 5 && c <= 15
        dDisc = (r - 21) * (r - 21) + (c - 21) * (c - 21)
        dHole = (r - 21) * (r - 21) + (c - 21) * (c - 21)
        inBar = r >= 22 && r <= 26 && c >= 5 && c <= 14
     in if inBox
          then 0.90
          else
            if dHole <= 9
              then 0.15
              else
                if dDisc <= 49
                  then 0.80
                  else if inBar then 0.65 else 0.08

psnrOf :: VS.Vector Double -> VS.Vector Double -> Double
psnrOf clean est =
  let mse = VS.sum (VS.zipWith (\a b -> (a - b) * (a - b)) clean est) / fromIntegral (VS.length clean)
   in 10.0 * logBase 10 (1.0 / max 1.0e-15 mse)

runFFTConvDeblur :: CommonOpts -> DeblurConfig -> IO DeblurResult
runFFTConvDeblur opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      clean = generatePhantom
      sigma = dbPsfSigma cfg

  -- 1. Verify 2D complex DFT/IDFT roundtrip & Parseval's theorem
  rtAndParseval <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      ( \img ->
          let cImg = fmap (`mkComplexT` 0.0) img
              fImg = dft2D cImg
              recImg = fmap realPartT (idft2D fImg)
              rtErrSq = sumIx @ImgIx (\ij -> let d = (recImg ! ij) - (img ! ij) in d * d)
              eSpace = sumIx @ImgIx (\ij -> let v = img ! ij in v * v)
              eFreq = sumIx @ImgIx (\ij -> magSqT (fImg ! ij)) / 1024.0
           in tabFromList @(IxFin 3) [sqrt (rtErrSq / 1024.0), eSpace, eFreq]
      )
      clean
  let rtErr = rtAndParseval VS.! 0
      eSpace = rtAndParseval VS.! 1
      eFreq = rtAndParseval VS.! 2
      parsevalRelErr = abs (eSpace - eFreq) / max 1.0 (abs eSpace)

  -- 2. Blur phantom in Fourier space + parallel in-kernel seeded Gaussian noise + precompute cMat in ONE launch
  blurAndCMat <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      ( \img seedE ->
          let hHat = dft2D (fmap (`mkComplexT` 0.0) (gaussianPSFClean (lit sigma)))
              xHat = dft2D (fmap (`mkComplexT` 0.0) img)
              blurredClean = fmap realPartT (idft2D (forIx @ImgIx (\ij -> (hHat ! ij) * (xHat ! ij))))
              nKey = randSplitKey seedE (lit 77)
              noisy =
                forIx @ImgIx $ \ij ->
                  clampE 0.0 1.0 ((blurredClean ! ij) + lit (dbNoiseStd cfg) * randNormal01 nKey (castT (ixOrd ij)))
              cMat = blurCirculantMatrix (lit sigma)
           in forIx @TVCtx (\(IxPair (IxOrd ch) ij) -> select (ch .== 0) (noisy ! ij) (cMat ! ij))
      )
      clean
      (seed :: Word64)
  let blurred = VS.slice 0 1024 blurAndCMat

  -- 3. Closed-form complex Fourier Wiener deconvolution
  wienerImg <- runTensorWith opts bCfg emptyDimEnv (wienerDeblurKernel (lit sigma) (lit (dbWienerReg cfg))) blurred

  -- 4. AD-optimized Total-Variation (TV) regularized deconvolution via runIterateWithCtx (reusing precomputed cMat!)
  let st0 = blurred VS.++ VS.replicate (2 * 1024) 0.0
  (finalSt, diags) <-
    runIterateWithCtx @TVCtx @TVState @TVDiag
      opts
      bCfg
      emptyDimEnv
      (dbTVSteps cfg)
      (tvAdamStep (lit (dbTVWeight cfg)) (lit (dbTVLR cfg)))
      blurAndCMat
      st0

  let tvImg = VS.slice 0 1024 finalSt
      trace = [(s, diags VS.! (2 * s), diags VS.! (2 * s + 1)) | s <- [0 .. dbTVSteps cfg - 1]]

  pure
    DeblurResult
      { dbrRoundtripErr = rtErr,
        dbrParsevalRelErr = parsevalRelErr,
        dbrBlurredPSNR = psnrOf clean blurred,
        dbrWienerPSNR = psnrOf clean wienerImg,
        dbrTVPSNR = psnrOf clean tvImg,
        dbrCleanImg = clean,
        dbrBlurredImg = blurred,
        dbrWienerImg = wienerImg,
        dbrTVImg = tvImg,
        dbrTVTrace = trace
      }

runWith :: CommonOpts -> DeblurConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runFFTConvDeblur opts cfg
  writePNGGray (outDir </> "deblur_clean.png") 32 32 (dbrCleanImg res)
  writePNGGray (outDir </> "deblur_blurred.png") 32 32 (dbrBlurredImg res)
  writePNGGray (outDir </> "deblur_wiener.png") 32 32 (dbrWienerImg res)
  writePNGGray (outDir </> "deblur_tv.png") 32 32 (dbrTVImg res)
  writeCSV
    (outDir </> "deblur_metrics.csv")
    ["iter", "tv_loss", "grad_norm"]
    [[fromIntegral i, l, g] | (i, l, g) <- dbrTVTrace res]
  putStrLn "=== Janus Example: 2D Complex Fourier Wiener & AD Total-Variation Deblurring ==="
  printf "dft_idft_roundtrip_rmse = %.3e\n" (dbrRoundtripErr res)
  printf "parseval_rel_err = %.3e\n" (dbrParsevalRelErr res)
  printf "blurred_psnr_db = %.3f\n" (dbrBlurredPSNR res)
  printf "wiener_psnr_db = %.3f\n" (dbrWienerPSNR res)
  printf "tv_ad_psnr_db = %.3f\n" (dbrTVPSNR res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultDeblurConfig
