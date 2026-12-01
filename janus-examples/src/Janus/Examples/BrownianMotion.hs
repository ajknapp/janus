{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Order-independent 1D Brownian bridge and 2D Brownian sheet in @Janus.Tensor@
-- (ported from Dex @brownian_motion.dx@).
--
-- Expresses both the 1D Brownian bridge and the 2D Faber-Schauder interior
-- pillow via a single higher-order 'dyadicBridge' combinator—matching Dex's
-- compositional construction where a 2D sheet is a bridge of 1D bridges.
module Janus.Examples.BrownianMotion
  ( BrownianConfig (..),
    defaultBrownianConfig,
    dyadicBridge,
    sampleBridge1D,
    brownianMotion1D,
    brownianPillow2DAt,
    sampleSheet2DAt,
    brownianSheet2D,
    normalize01,
    runBrownianMotion,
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
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.PRNG (randNormal01, randSplitKey)
import Janus.Examples.Common.Plot (writeCSV, writeLineSVG)
import Janus.Examples.Common.Tensor (linspace)
import Janus.Tensor
  ( Expr,
    IxKind (..),
    IxSet,
    Tab,
    bindDim,
    emptyDimEnv,
    forIx,
    forST_,
    ixFst,
    ixSnd,
    letTab,
    lit,
    newTRef,
    readTRef,
    runTensorSTScalar,
    select,
    whenST,
    writeTRef,
    (!),
    (.>),
  )
import System.FilePath ((</>))
import Text.Printf (printf)

-- | Configuration parameters for 1D Brownian bridge and 2D Brownian sheet.
data BrownianConfig = BrownianConfig
  { bcPoints1D :: !Int,
    bcLevels1D :: !Int,
    bcGridSize2D :: !Int,
    bcLevels2D :: !Int
  }
  deriving (Eq, Show)

-- | Default configuration (@1000@ 1D points, @10@ 1D levels, @100x100@ 2D grid, @7@ 2D levels).
defaultBrownianConfig :: BrownianConfig
defaultBrownianConfig =
  BrownianConfig {bcPoints1D = 1000, bcLevels1D = 10, bcGridSize2D = 100, bcLevels2D = 7}

validateConfig :: BrownianConfig -> IO ()
validateConfig cfg = do
  when (bcPoints1D cfg < 1) $ ioError (userError ("brownian_motion: points-1d must be >= 1, got " ++ show (bcPoints1D cfg)))
  when (bcLevels1D cfg < 1) $ ioError (userError ("brownian_motion: levels-1d must be >= 1, got " ++ show (bcLevels1D cfg)))
  when (bcGridSize2D cfg < 1) $ ioError (userError ("brownian_motion: grid-2d must be >= 1, got " ++ show (bcGridSize2D cfg)))
  when (bcLevels2D cfg < 1) $ ioError (userError ("brownian_motion: levels-2d must be >= 1, got " ++ show (bcLevels2D cfg)))

-- | Higher-order dyadic midpoint displacement (Faber-Schauder expansion) over
-- @lvlIx@ levels: @sum_l sigma_l * hat_l(t) * sampleLeaf(k_l)@.
--
-- Note: Dex writes this as a pure @fold@ over a tuple state @(t, key, sigma, acc)@.
-- Because @Janus.Tensor@ lacks tuple-state @foldIx@, we thread the 4 scalars via
-- 'runTensorSTScalar' + 'forST_' (zero @mkReadRef@ hacks).
dyadicBridge ::
  forall lvlIx.
  (IxSet lvlIx) =>
  (Expr Word64 -> Expr Double) ->
  Expr Word64 ->
  Expr Double ->
  Expr Double
dyadicBridge sampleLeaf seed t0 = runTensorSTScalar $ do
  tR <- newTRef t0
  keyR <- newTRef seed
  sigmaR <- newTRef (1.0 :: Expr Double)
  accR <- newTRef (0.0 :: Expr Double)
  forST_ @lvlIx $ \_ -> do
    t <- readTRef tR
    key <- readTRef keyR
    sigma <- readTRef sigmaR
    acc <- readTRef accR
    let t' = abs (t - 0.5)
        w = 0.5 - t'
    whenST (w .> 0.0) $
      writeTRef accR (acc + sigma * w * sampleLeaf (randSplitKey key (lit 0)))
    writeTRef keyR (select (t .> 0.5) (randSplitKey key (lit 1)) (randSplitKey key (lit 2)))
    writeTRef tR (t' * 2.0)
    writeTRef sigmaR (sigma / lit (sqrt 2.0))
  readTRef accR

-- | 1D Brownian bridge @B(t)@ at arbitrary @t in [0, 1]@.
sampleBridge1D :: forall lvlIx. (IxSet lvlIx) => Expr Word64 -> Expr Double -> Expr Double
sampleBridge1D = dyadicBridge @lvlIx (`randNormal01` lit 0)

-- | Tabulate the 1D virtual Brownian bridge over inclusive @linspace 0 1@.
brownianMotion1D :: Expr Word64 -> Expr Double -> Tab ('IxDyn "N1D") (Expr Double)
brownianMotion1D seed _ =
  let k1D = randSplitKey seed (lit 0x3144424d)
   in fmap (sampleBridge1D @('IxDyn "L1D") k1D) (linspace @('IxDyn "N1D") 0.0 1.0)

-- | 2D Faber-Schauder interior pillow obtained by composing 'dyadicBridge'
-- with 'sampleBridge1D' (a bridge of 1D bridges).
brownianPillow2DAt ::
  forall lvlIx.
  (IxSet lvlIx) =>
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Double
brownianPillow2DAt seed s0 t0 = dyadicBridge @lvlIx (\k -> sampleBridge1D @lvlIx k t0) seed s0

-- | Order-independent pointwise evaluation of the 2D Brownian sheet @W(s, t)@.
sampleSheet2DAt :: Expr Word64 -> Expr Double -> Expr Double -> Expr Double
sampleSheet2DAt seed s t =
  let k2D = randSplitKey seed (lit 0x3244424d)
      zCorner = randNormal01 (randSplitKey k2D (lit 0x434f524e)) (lit 0)
      bx = sampleBridge1D @('IxDyn "L2D") (randSplitKey k2D (lit 0x45444758)) s
      by = sampleBridge1D @('IxDyn "L2D") (randSplitKey k2D (lit 0x45444759)) t
      pillow = brownianPillow2DAt @('IxDyn "L2D") (randSplitKey k2D (lit 0x50494c4c)) s t
   in s * t * zCorner + t * bx + s * by + pillow

-- | Tabulate the 2D Brownian sheet @W(s, t)@ over @[H, W]@, sharing edge 1D
-- bridges via 'letTab'.
brownianSheet2D ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Tab ('IxProd ('IxDyn "H") ('IxDyn "W")) (Expr Double)
brownianSheet2D seed _ _ =
  let k2D = randSplitKey seed (lit 0x3244424d)
      zCorner = randNormal01 (randSplitKey k2D (lit 0x434f524e)) (lit 0)
      sGrid = linspace @('IxDyn "W") 0.0 1.0
      tGrid = linspace @('IxDyn "H") 0.0 1.0
      bxTab = letTab $ fmap (sampleBridge1D @('IxDyn "L2D") (randSplitKey k2D (lit 0x45444758))) sGrid
      byTab = letTab $ fmap (sampleBridge1D @('IxDyn "L2D") (randSplitKey k2D (lit 0x45444759))) tGrid
      kPillow = randSplitKey k2D (lit 0x50494c4c)
   in forIx $ \p ->
        let (i, j) = (ixFst p, ixSnd p)
            (s, t) = (sGrid ! j, tGrid ! i)
         in s * t * zCorner + t * (bxTab ! j) + s * (byTab ! i) + brownianPillow2DAt @('IxDyn "L2D") kPillow s t

-- | Min-max normalize a vector into @[0, 1]@ for PNG colormap rendering.
normalize01 :: VS.Vector Double -> VS.Vector Double
normalize01 vec
  | VS.null vec = vec
  | otherwise =
      let vMin = VS.minimum vec
          spanV = VS.maximum vec - vMin
       in if isNaN spanV || isInfinite spanV || spanV <= 1.0e-15
            then VS.replicate (VS.length vec) 0.5
            else VS.map (\v -> (v - vMin) / spanV) vec

-- | Execute both 1D Brownian bridge and 2D Brownian sheet kernels.
runBrownianMotion :: CommonOpts -> BrownianConfig -> IO (VS.Vector Double, VS.Vector Double)
runBrownianMotion opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      (n1, l1, g2, l2) = (bcPoints1D cfg, bcLevels1D cfg, bcGridSize2D cfg, bcLevels2D cfg)
      dEnv1D = bindDim "N1D" n1 . bindDim "L1D" l1 $ emptyDimEnv
      dEnv2D = bindDim "H" g2 . bindDim "W" g2 . bindDim "L2D" l2 $ emptyDimEnv
  path1D <- runTensorWith opts bCfg dEnv1D brownianMotion1D seed (fromIntegral n1)
  sheet2D <- runTensorWith opts bCfg dEnv2D brownianSheet2D seed (fromIntegral g2) (fromIntegral g2)
  pure (path1D, sheet2D)

-- | Run the Brownian Motion example and write CSV, SVG, and Viridis PNG outputs.
runWith :: CommonOpts -> BrownianConfig -> IO ()
runWith opts cfg = do
  (path1D, sheet2D) <- runBrownianMotion opts cfg
  outDir <- ensureOutputDir opts
  let seed = fromMaybe 42 (optSeed opts)
      (n1, g2) = (bcPoints1D cfg, bcGridSize2D cfg)
      ts = [if n1 > 1 then fromIntegral i / fromIntegral (n1 - 1) else 0.0 | i <- [0 .. n1 - 1]]
      pts1D = zip ts (VS.toList path1D)
  writeCSV (outDir </> "brownian_1d.csv") ["t", "B(t)"] [[t, y] | (t, y) <- pts1D]
  writeLineSVG (outDir </> "brownian_1d.svg") "1D Virtual Brownian Motion (Bridge)" [("B(t)", pts1D)]
  writePNGViridis (outDir </> "brownian_2d.png") g2 g2 (normalize01 sheet2D)
  let bounds v = if VS.null v then (0.0, 0.0) else (VS.minimum v, VS.maximum v)
      (min1D, max1D) = bounds path1D
      (min2D, max2D) = bounds sheet2D
  putStrLn $ "points_1d: " ++ show n1
  putStrLn $ "levels_1d: " ++ show (bcLevels1D cfg)
  putStrLn $ "grid_2d: " ++ show g2
  putStrLn $ "levels_2d: " ++ show (bcLevels2D cfg)
  putStrLn $ printf "min_1d: %.6f" min1D
  putStrLn $ printf "max_1d: %.6f" max1D
  putStrLn $ printf "min_2d: %.6f" min2D
  putStrLn $ printf "max_2d: %.6f" max2D
  putStrLn $ "seed: " ++ show seed

-- | Entry point for the Brownian Motion example using 'defaultBrownianConfig'.
run :: CommonOpts -> IO ()
run opts = runWith opts defaultBrownianConfig
