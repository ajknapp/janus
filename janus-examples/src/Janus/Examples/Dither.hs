{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Threshold, random-noise, and 4x4 Bayer ordered dithering in @Janus.Tensor@
-- (ported from Dex @dither.dx@).
module Janus.Examples.Dither
  ( DitherConfig (..),
    defaultDitherConfig,
    DitherOutputs (..),
    bayerMatrix,
    gradientImage,
    ditherThreshold,
    ditherNoise,
    ditherOrdered,
    renderDithers,
    runWith,
    run,
  )
where

import Control.Monad (when)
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
import Janus.Examples.Common.PRNG (randUniform01)
import Janus.Examples.Common.Tensor (tabFromList)
import Janus.Tensor
  ( Expr,
    IxKind (..),
    Tab,
    bindDim,
    castT,
    emptyDimEnv,
    forIx,
    ixFromOrd,
    ixFst,
    ixOrd,
    ixPair,
    ixSnd,
    letTab,
    lit,
    remT,
    select,
    (!),
    (.>),
  )
import System.FilePath ((</>))

-- | Configuration parameters for the Dither example.
data DitherConfig = DitherConfig
  { dcWidth :: !Int,
    dcHeight :: !Int
  }
  deriving (Eq, Show)

-- | Default Dex-matching dimensions (@300x100@).
defaultDitherConfig :: DitherConfig
defaultDitherConfig = DitherConfig {dcWidth = 300, dcHeight = 100}

-- | Four @[H, W]@ row-major pixel buffers produced by 'renderDithers'.
data DitherOutputs = DitherOutputs
  { doGradient :: !(VS.Vector Double),
    doThreshold :: !(VS.Vector Double),
    doNoise :: !(VS.Vector Double),
    doOrdered :: !(VS.Vector Double)
  }
  deriving (Eq, Show)

validateConfig :: DitherConfig -> IO ()
validateConfig cfg =
  when (dcWidth cfg <= 0 || dcHeight cfg <= 0) $
    ioError (userError ("dither: width and height must be positive, got " ++ show (dcWidth cfg) ++ "x" ++ show (dcHeight cfg)))

-- | Normalized @4x4@ Bayer ordered-dither threshold matrix.
bayerMatrix :: Tab ('IxProd ('IxFin 4) ('IxFin 4)) (Expr Double)
bayerMatrix =
  letTab $
    tabFromList $
      map (\v -> lit (v / 17.0)) [1, 9, 3, 11, 13, 5, 15, 7, 4, 12, 2, 10, 16, 8, 14, 6]

-- | Diagonal gradient @img[i, j] = (i + j) / (H + W)@.
gradientImage :: Expr Double -> Expr Double -> Tab ('IxProd ('IxDyn "H") ('IxDyn "W")) (Expr Double)
gradientImage hF wF = forIx $ \p ->
  (castT (ixOrd (ixFst p)) + castT (ixOrd (ixSnd p))) / (hF + wF)

-- | Fixed @0.5@ threshold dithering via 'fmap' on 'Tab'.
ditherThreshold ::
  Tab ('IxProd ('IxDyn "H") ('IxDyn "W")) (Expr Double) ->
  Tab ('IxProd ('IxDyn "H") ('IxDyn "W")) (Expr Double)
ditherThreshold = fmap (\x -> select (x .> 0.5) 1.0 0.0)

-- | Random-noise dithering via counter-based stateless PRNG 'randUniform01'.
ditherNoise ::
  Expr Word64 ->
  Tab ('IxProd ('IxDyn "H") ('IxDyn "W")) (Expr Double) ->
  Tab ('IxProd ('IxDyn "H") ('IxDyn "W")) (Expr Double)
ditherNoise key img = forIx $ \p ->
  select ((img ! p) .> randUniform01 key (castT (ixOrd p))) 1.0 0.0

-- | Ordered @4x4@ Bayer dithering: @img[i, j] > bayer[i mod 4, j mod 4]@.
ditherOrdered ::
  Tab ('IxProd ('IxDyn "H") ('IxDyn "W")) (Expr Double) ->
  Tab ('IxProd ('IxDyn "H") ('IxDyn "W")) (Expr Double)
ditherOrdered img =
  let bMat = letTab bayerMatrix
   in forIx $ \p ->
        let r = ixFromOrd (remT (ixOrd (ixFst p)) 4)
            c = ixFromOrd (remT (ixOrd (ixSnd p)) 4)
         in select ((img ! p) .> (bMat ! ixPair r c)) 1.0 0.0

-- | Compute all four dither images on the selected backend.
renderDithers :: CommonOpts -> DitherConfig -> IO DitherOutputs
renderDithers opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 1234 (optSeed opts)
      dEnv = bindDim "H" (dcHeight cfg) . bindDim "W" (dcWidth cfg) $ emptyDimEnv
      (hF, wF) = (fromIntegral (dcHeight cfg), fromIntegral (dcWidth cfg))
  grad <- runTensorWith opts bCfg dEnv gradientImage hF wF
  thresh <- runTensorWith opts bCfg dEnv ditherThreshold grad
  noise <- runTensorWith opts bCfg dEnv ditherNoise seed grad
  ordered <- runTensorWith opts bCfg dEnv ditherOrdered grad
  pure (DitherOutputs grad thresh noise ordered)

-- | Run the Dither example and write the four grayscale PNG images.
runWith :: CommonOpts -> DitherConfig -> IO ()
runWith opts cfg = do
  outputs <- renderDithers opts cfg
  outDir <- ensureOutputDir opts
  let (w, h) = (dcWidth cfg, dcHeight cfg)
      seed = fromMaybe 1234 (optSeed opts)
  writePNGGray (outDir </> "gradient.png") w h (doGradient outputs)
  writePNGGray (outDir </> "dither_threshold.png") w h (doThreshold outputs)
  writePNGGray (outDir </> "dither_noise.png") w h (doNoise outputs)
  writePNGGray (outDir </> "dither_ordered.png") w h (doOrdered outputs)
  putStrLn $ "dither: wrote 4 " ++ show w ++ "x" ++ show h ++ " PNGs (seed=" ++ show seed ++ ")"

-- | Entry point for the Dither example using 'defaultDitherConfig'.
run :: CommonOpts -> IO ()
run opts = runWith opts defaultDitherConfig
