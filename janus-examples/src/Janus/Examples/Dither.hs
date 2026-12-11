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
    renderAllDithersTensor,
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
import Janus.Tensor
  ( Dim (..),
    Expr,
    IxExpr (IxOrd, IxPair),
    MatrixTab,
    TensorTab,
    bindDim,
    castT,
    emptyDimEnv,
    forIx,
    ixOrd,
    lit,
    randUniform01,
    remT,
    select,
    tabFromList,
    (!),
    (.==),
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
bayerMatrix :: MatrixTab 4 4 (Expr Double)
bayerMatrix =
  tabFromList $
    map (\v -> lit (v / 17.0)) [1, 9, 3, 11, 13, 5, 15, 7, 4, 12, 2, 10, 16, 8, 14, 6]

-- | Diagonal gradient @img[i, j] = (i + j) / (H + W)@.
gradientImage :: Expr Double -> Expr Double -> TensorTab '[Dyn "H", Dyn "W"] (Expr Double)
gradientImage hF wF = forIx $ \(IxPair (IxOrd r) (IxOrd c)) ->
  (castT r + castT c) / (hF + wF)

-- | Fixed @0.5@ threshold dithering via 'fmap' on 'Tab'.
ditherThreshold ::
  TensorTab '[Dyn "H", Dyn "W"] (Expr Double) ->
  TensorTab '[Dyn "H", Dyn "W"] (Expr Double)
ditherThreshold = fmap (\x -> select (x .> 0.5) 1.0 0.0)

-- | Random-noise dithering via counter-based stateless PRNG 'randUniform01'.
ditherNoise ::
  Expr Word64 ->
  TensorTab '[Dyn "H", Dyn "W"] (Expr Double) ->
  TensorTab '[Dyn "H", Dyn "W"] (Expr Double)
ditherNoise key img = forIx $ \p ->
  select ((img ! p) .> randUniform01 key (castT (ixOrd p))) 1.0 0.0

-- | Ordered @4x4@ Bayer dithering: @img[i, j] > bayer[i mod 4, j mod 4]@.
ditherOrdered ::
  TensorTab '[Dyn "H", Dyn "W"] (Expr Double) ->
  TensorTab '[Dyn "H", Dyn "W"] (Expr Double)
ditherOrdered img =
  forIx $ \p@(IxPair (IxOrd r) (IxOrd c)) ->
    select ((img ! p) .> (bayerMatrix ! IxPair (IxOrd (remT r 4)) (IxOrd (remT c 4)))) 1.0 0.0

-- | Fused single-launch @[4, H, W]@ kernel computing gradient, threshold,
-- random-noise, and Bayer ordered dithering concurrently across @4 * H * W@
-- elements without intermediate host round-trips.
renderAllDithersTensor ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  TensorTab '[Sta 4, Dyn "H", Dyn "W"] (Expr Double)
renderAllDithersTensor key hF wF =
  forIx $ \(IxPair (IxOrd ch) p@(IxPair (IxOrd r) (IxOrd c))) ->
    let g = (castT r + castT c) / (hF + wF)
        thresh = select (g .> 0.5) 1.0 0.0
        noise = select (g .> randUniform01 key (castT (ixOrd p))) 1.0 0.0
        ordered = select (g .> (bayerMatrix ! IxPair (IxOrd (remT r 4)) (IxOrd (remT c 4)))) 1.0 0.0
     in select (ch .== 0) g (select (ch .== 1) thresh (select (ch .== 2) noise ordered))

-- | Compute all four dither images in a single parallel kernel launch on the selected backend.
renderDithers :: CommonOpts -> DitherConfig -> IO DitherOutputs
renderDithers opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 1234 (optSeed opts)
      (h, w) = (dcHeight cfg, dcWidth cfg)
      nPix = h * w
      dEnv = bindDim "H" h . bindDim "W" w $ emptyDimEnv
      (hF, wF) = (fromIntegral h, fromIntegral w)
  allBuf <- runTensorWith opts bCfg dEnv renderAllDithersTensor seed hF wF
  pure
    DitherOutputs
      { doGradient = VS.slice 0 nPix allBuf,
        doThreshold = VS.slice nPix nPix allBuf,
        doNoise = VS.slice (2 * nPix) nPix allBuf,
        doOrdered = VS.slice (3 * nPix) nPix allBuf
      }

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
