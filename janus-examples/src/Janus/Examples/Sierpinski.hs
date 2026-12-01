{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Sierpinski triangle via Chaos Game IFS in @Janus.Tensor@ (ported from Dex
-- @sierpinski.dx@).
--
-- Purely functional implementation via 'scanIx': at each step @t@, a random
-- vertex of the equilateral triangle @(0, 0)@, @(1, 0)@, @(0.5, sqrt 0.75)@ is
-- drawn with 'randIndex' and the state transitions via @p_{t+1} = 0.5*(p_t + v)@.
module Janus.Examples.Sierpinski
  ( SierpinskiConfig (..),
    defaultSierpinskiConfig,
    sierpinskiPoints,
    runSierpinski,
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
import Janus.Examples.Common.PRNG (randIndex)
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeScatterSVGWith,
  )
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
    letTab,
    lit,
    scanIx,
    select,
    (!),
    (.==),
  )
import System.FilePath ((</>))

-- | Configuration parameters for the Sierpinski Chaos Game example.
newtype SierpinskiConfig = SierpinskiConfig
  { scSteps :: Int
  }
  deriving (Eq, Show)

-- | Default Dex-matching configuration (@3000@ Chaos Game steps).
defaultSierpinskiConfig :: SierpinskiConfig
defaultSierpinskiConfig = SierpinskiConfig {scSteps = 3000}

validateConfig :: SierpinskiConfig -> IO ()
validateConfig cfg =
  when (scSteps cfg <= 0) $
    ioError (userError ("sierpinski: steps must be positive, got " ++ show (scSteps cfg)))

-- | Purely functional Chaos Game trajectory @[N, 2]@ via 'scanIx'.
sierpinskiPoints ::
  Expr Word64 ->
  Tab ('IxProd ('IxDyn "N") ('IxFin 2)) (Expr Double)
sierpinskiPoints seed =
  let choices = letTab $ forIx @('IxDyn "N") $ \t -> randIndex seed (castT (ixOrd t)) (lit 3)
      vx = forIx @('IxDyn "N") $ \t ->
        let idx = choices ! t
         in select (idx .== 0) 0.0 (select (idx .== 1) 1.0 0.5)
      vy = forIx @('IxDyn "N") $ \t ->
        select ((choices ! t) .== 2) (lit (sqrt 0.75)) 0.0
      xs = letTab $ scanIx 0.0 vx (\p v -> 0.5 * (p + v))
      ys = letTab $ scanIx 0.0 vy (\p v -> 0.5 * (p + v))
   in forIx $ \p -> select (ixOrd (ixSnd p) .== 0) (xs ! ixFst p) (ys ! ixFst p)

-- | Execute 'sierpinskiPoints' on the backend selected by 'CommonOpts'.
runSierpinski :: CommonOpts -> SierpinskiConfig -> IO (VS.Vector Double)
runSierpinski opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      dEnv = bindDim "N" (scSteps cfg) emptyDimEnv
  runTensorWith opts bCfg dEnv sierpinskiPoints seed

-- | Run the Sierpinski example, writing @sierpinski_points.csv@ and @sierpinski.svg@.
runWith :: CommonOpts -> SierpinskiConfig -> IO ()
runWith opts cfg = do
  ptsVec <- runSierpinski opts cfg
  outDir <- ensureOutputDir opts
  let n = scSteps cfg
      seed = fromMaybe 42 (optSeed opts)
      pairs = [(ptsVec VS.! (2 * i), ptsVec VS.! (2 * i + 1)) | i <- [0 .. n - 1]]
      plotCfg =
        defaultPlotConfig
          { plotTitle = "Sierpinski Triangle (Chaos Game)",
            plotXLabel = "x",
            plotYLabel = "y",
            plotWidth = 640,
            plotHeight = 560,
            plotPointRadius = 1.5
          }
  writeCSV (outDir </> "sierpinski_points.csv") ["x", "y"] [[x, y] | (x, y) <- pairs]
  writeScatterSVGWith (outDir </> "sierpinski.svg") plotCfg pairs
  putStrLn $ "sierpinski: steps=" ++ show n ++ ", seed=" ++ show seed

-- | Entry point for the Sierpinski example using 'defaultSierpinskiConfig'.
run :: CommonOpts -> IO ()
run opts = runWith opts defaultSierpinskiConfig
