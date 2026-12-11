{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Sierpinski triangle via Chaos Game IFS in @Janus.Tensor@ (ported from Dex
-- @sierpinski.dx@).
--
-- Purely functional parallel implementation via 'assocScan': at each step @t@,
-- a random vertex of the equilateral triangle @(0, 0)@, @(1, 0)@, @(0.5, sqrt 0.75)@
-- is drawn with 'randIndex' and the linear affine recurrence
-- @p_{t+1} = 0.5 * p_t + 0.5 * v_t@ is solved in @O(log N)@ parallel depth
-- using an HKD 'JanusStruct' 2D affine monoid.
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
import Data.Functor.Identity (Identity)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.Generics (Generic)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeScatterSVGWith,
  )
import Janus.Tensor
  ( Dim (..),
    Expr,
    IxDyn,
    IxExpr (IxOrd, IxPair),
    JanusStruct,
    TensorTab,
    assocScan,
    bindDim,
    castT,
    emptyDimEnv,
    forIx,
    ixOrd,
    lit,
    randIndex,
    select,
    (!),
    (.==),
  )
import System.FilePath ((</>))

-- | Non-commutative 2D isotropic affine map @(x, y) -> (a*x + bx, a*y + by)@,
-- forming an associative 'Monoid' for parallel Chaos Game prefix scanning.
data Affine2D f = Affine2D
  { affA :: !(f Double),
    affBx :: !(f Double),
    affBy :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (Affine2D Identity)

deriving stock instance Show (Affine2D Identity)

instance JanusStruct Affine2D

instance Semigroup (Affine2D Expr) where
  l <> r =
    Affine2D
      { affA = affA r * affA l,
        affBx = affA r * affBx l + affBx r,
        affBy = affA r * affBy l + affBy r
      }

instance Monoid (Affine2D Expr) where
  mempty = Affine2D {affA = 1.0, affBx = 0.0, affBy = 0.0}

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

-- | Purely functional parallel Chaos Game trajectory @[N, 2]@ via 'assocScan'
-- over the 'Affine2D' monoid (single-pass O(N) 2-pass Argobots scan on CPU;
-- parallel Kogge-Stone on CUDA).
sierpinskiPoints ::
  Expr Word64 ->
  TensorTab '[Dyn "N", Sta 2] (Expr Double)
sierpinskiPoints seed =
  let steps = forIx @(IxDyn "N") $ \t ->
        let idx = randIndex seed (castT (ixOrd t)) (lit 3)
            vx = select (idx .== 0) 0.0 (select (idx .== 1) 1.0 0.5)
            vy = select (idx .== 2) (lit (sqrt 0.75)) 0.0
         in Affine2D {affA = 0.5, affBx = 0.5 * vx, affBy = 0.5 * vy}
      scanned = assocScan steps
   in forIx $ \(IxPair i (IxOrd c)) ->
        let st = scanned ! i
         in select (c .== 0) (affBx st) (affBy st)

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
