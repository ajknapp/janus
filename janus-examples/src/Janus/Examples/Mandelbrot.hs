{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Mandelbrot set escape-time fractal in @Janus.Tensor@ (ported from Dex
-- @mandelbrot.dx@).
--
-- Maps a 2D pixel grid over @[-2.0, 1.0) x [-1.0, 1.0)@ in the complex plane
-- via parallel 'forIx' and iterates @z_{n+1} = z_n^2 + c@ until @|z|^2 >= 4@
-- or @max_iter@ steps complete.
module Janus.Examples.Mandelbrot
  ( MandelbrotConfig (..),
    defaultMandelbrotConfig,
    mandelbrotTensor,
    renderMandelbrot,
    runWith,
    run,
  )
where

import Control.Monad (when)
import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts,
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Image (writePNGGray)
import Janus.Examples.Common.Tensor (readTRefLive)
import Janus.Tensor
  ( Expr,
    IxKind (..),
    Tab,
    bindDim,
    castT,
    emptyDimEnv,
    forIx,
    ixFst,
    ixOrd,
    ixSnd,
    newTRef,
    readTRef,
    runTensorSTScalar,
    whenST,
    whileST,
    writeTRef,
    (.&&),
    (.<),
  )
import System.FilePath ((</>))

-- | Configuration parameters for rendering the Mandelbrot set.
data MandelbrotConfig = MandelbrotConfig
  { mcWidth :: !Int,
    mcHeight :: !Int,
    mcMaxIter :: !Int
  }
  deriving (Eq, Show)

-- | Default Dex-matching configuration (@300x200@, @max_iter = 1000@).
defaultMandelbrotConfig :: MandelbrotConfig
defaultMandelbrotConfig = MandelbrotConfig {mcWidth = 300, mcHeight = 200, mcMaxIter = 1000}

validateConfig :: MandelbrotConfig -> IO ()
validateConfig cfg = do
  when (mcWidth cfg <= 0 || mcHeight cfg <= 0) $
    ioError (userError ("mandelbrot: width and height must be positive, got " ++ show (mcWidth cfg) ++ "x" ++ show (mcHeight cfg)))
  when (mcMaxIter cfg <= 0) $
    ioError (userError ("mandelbrot: max-iter must be positive, got " ++ show (mcMaxIter cfg)))

-- | Normalized escape-time intensity @1 - escape_iter / max_iter@ on @[H, W]@.
--
-- Note: Dex expresses the escape loop as a pure @fold@ over @Fin max_iter@
-- carrying a @Complex@ record; because @Janus.Tensor@ lacks tuple-state
-- @foldIx@ and monadic @whileSTM@, we use a minimal 3-ref 'whileST' escape
-- loop inside parallel 'forIx'.
mandelbrotTensor ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Tab ('IxProd ('IxDyn "H") ('IxDyn "W")) (Expr Double)
mandelbrotTensor hF wF maxIterF = forIx $ \p ->
  let cr = -2.0 + castT (ixOrd (ixSnd p)) * (3.0 / wF)
      ci = -1.0 + castT (ixOrd (ixFst p)) * (2.0 / hF)
   in runTensorSTScalar $ do
        zrR <- newTRef (0.0 :: Expr Double)
        ziR <- newTRef (0.0 :: Expr Double)
        cntR <- newTRef (0.0 :: Expr Double)
        let zr = readTRefLive zrR
            zi = readTRefLive ziR
            cnt = readTRefLive cntR
        whileST (cnt .< maxIterF .&& (zr * zr + zi * zi) .< 4.0) $ do
          zrCur <- readTRef zrR
          ziCur <- readTRef ziR
          let zr' = zrCur * zrCur - ziCur * ziCur + cr
              zi' = 2.0 * zrCur * ziCur + ci
          writeTRef zrR zr'
          writeTRef ziR zi'
          whenST ((zr' * zr' + zi' * zi') .< 4.0) $
            writeTRef cntR (cnt + 1.0)
        cntFin <- readTRef cntR
        pure (1.0 - cntFin / maxIterF)

-- | Evaluate 'mandelbrotTensor' on the backend selected by 'CommonOpts'.
renderMandelbrot :: CommonOpts -> MandelbrotConfig -> IO (VS.Vector Double)
renderMandelbrot opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let dEnv =
        bindDim "H" (mcHeight cfg)
          . bindDim "W" (mcWidth cfg)
          . bindDim "MaxIter" (mcMaxIter cfg)
          $ emptyDimEnv
  runTensorWith
    opts
    bCfg
    dEnv
    mandelbrotTensor
    (fromIntegral (mcHeight cfg))
    (fromIntegral (mcWidth cfg))
    (fromIntegral (mcMaxIter cfg))

-- | Run the Mandelbrot example and write @mandelbrot.png@.
runWith :: CommonOpts -> MandelbrotConfig -> IO ()
runWith opts cfg = do
  pixels <- renderMandelbrot opts cfg
  outDir <- ensureOutputDir opts
  writePNGGray (outDir </> "mandelbrot.png") (mcWidth cfg) (mcHeight cfg) pixels
  putStrLn $
    "mandelbrot: rendered "
      ++ show (mcWidth cfg)
      ++ "x"
      ++ show (mcHeight cfg)
      ++ " (max_iter="
      ++ show (mcMaxIter cfg)
      ++ ")"

-- | Entry point for the Mandelbrot example using 'defaultMandelbrotConfig'.
run :: CommonOpts -> IO ()
run opts = runWith opts defaultMandelbrotConfig
