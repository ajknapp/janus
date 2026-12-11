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
    brownianSheet2DSeparable,
    normalize01,
    runBrownianMotion,
    runWith,
    run,
  )
where

import Control.Monad (when)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.Plot (writeCSV, writeLineSVG)
import Janus.Tensor
  ( Dim (..),
    Expr,
    IxDyn,
    IxExpr (IxOrd, IxPair),
    IxProd,
    IxSet,
    Tab,
    TensorTab,
    bindDim,
    emptyDimEnv,
    foldScalarIx,
    forIx,
    ifT,
    linspaceTab,
    lit,
    quotT,
    randNormal01,
    randSplitKey,
    remT,
    select,
    shapeSize,
    whileScalar,
    (!),
    (.<=),
    (.==),
    (.>),
    (:&:) (..),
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
dyadicBridge ::
  forall lvlIx.
  (IxSet lvlIx) =>
  (Expr Word64 -> Expr Double) ->
  Expr Word64 ->
  Expr Double ->
  Expr Double
dyadicBridge sampleLeaf seed t0 =
  foldScalarIx @lvlIx @Double
    (t0, seed, 1.0 :: Expr Double, 0.0 :: Expr Double)
    ( \_ (t, key, sigma, acc) ->
        let t' = abs (t - 0.5)
            w = 0.5 - t'
            acc' = acc + ifT (w .> 0.0) (sigma * w * sampleLeaf (randSplitKey key (lit 0))) 0.0
            key' = select (t .> 0.5) (randSplitKey key (lit 1)) (randSplitKey key (lit 2))
         in (t' * 2.0, key', sigma / lit (sqrt 2.0), acc')
    )
    (\(_, _, _, acc) -> acc)

-- | 1D Brownian bridge @B(t)@ at arbitrary @t in [0, 1]@.
sampleBridge1D :: forall lvlIx. (IxSet lvlIx) => Expr Word64 -> Expr Double -> Expr Double
sampleBridge1D = dyadicBridge @lvlIx (`randNormal01` lit 0)

-- | Tabulate the 1D virtual Brownian bridge over inclusive @linspaceTab 0 1@.
brownianMotion1D :: Expr Word64 -> Expr Double -> Tab (IxDyn "N1D") (Expr Double)
brownianMotion1D seed _ =
  let k1D = randSplitKey seed (lit 0x3144424d)
   in fmap (sampleBridge1D @(IxDyn "L1D") k1D) (linspaceTab @(IxDyn "N1D") 0.0 1.0)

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
      bx = sampleBridge1D @(IxDyn "L2D") (randSplitKey k2D (lit 0x45444758)) s
      by = sampleBridge1D @(IxDyn "L2D") (randSplitKey k2D (lit 0x45444759)) t
      pillow = brownianPillow2DAt @(IxDyn "L2D") (randSplitKey k2D (lit 0x50494c4c)) s t
   in s * t * zCorner + t * bx + s * by + pillow

-- | Tabulate the 2D Brownian sheet @W(s, t)@ over @[H, W]@, automatically
-- sharing the 1D edge bridges via 'forIx'.
brownianSheet2D ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  TensorTab '[Dyn "H", Dyn "W"] (Expr Double)
brownianSheet2D seed _ _ =
  let k2D = randSplitKey seed (lit 0x3244424d)
      zCorner = randNormal01 (randSplitKey k2D (lit 0x434f524e)) (lit 0)
      sGrid = linspaceTab @(IxDyn "W") 0.0 1.0
      tGrid = linspaceTab @(IxDyn "H") 0.0 1.0
      bxTab = forIx @(IxDyn "W") (sampleBridge1D @(IxDyn "L2D") (randSplitKey k2D (lit 0x45444758)) . (sGrid !))
      byTab = forIx @(IxDyn "H") (sampleBridge1D @(IxDyn "L2D") (randSplitKey k2D (lit 0x45444759)) . (tGrid !))
      kPillow = randSplitKey k2D (lit 0x50494c4c)
   in forIx $ \(IxPair i j) ->
        let (s, t) = (sGrid ! j, tGrid ! i)
         in s * t * zCorner + t * (bxTab ! j) + s * (byTab ! i) + brownianPillow2DAt @(IxDyn "L2D") kPillow s t

-- | Separable 2-stage parallel Faber-Schauder evaluation of the 2D Brownian
-- sheet @W(s, t)@ over @[H, W]@ for @Nodes = 2^L2D - 1@ heap nodes.
--
-- Precomputes all @Nodes x H@ 1D vertical bridges in parallel and combines the
-- @L2D@ active nodes per column @(i, j)@, producing bit-for-bit identical
-- values to 'brownianSheet2D' with ~5x-30x fewer PRNG evaluations and no
-- nested 'foldScalarIx'.
brownianSheet2DSeparable ::
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  TensorTab '[Dyn "H", Dyn "W"] (Expr Double)
brownianSheet2DSeparable seed _ _ =
  let k2D = randSplitKey seed (lit 0x3244424d)
      zCorner = randNormal01 (randSplitKey k2D (lit 0x434f524e)) (lit 0)
      sGrid = linspaceTab @(IxDyn "W") 0.0 1.0
      tGrid = linspaceTab @(IxDyn "H") 0.0 1.0
      bxTab = forIx @(IxDyn "W") (sampleBridge1D @(IxDyn "L2D") (randSplitKey k2D (lit 0x45444758)) . (sGrid !))
      byTab = forIx @(IxDyn "H") (sampleBridge1D @(IxDyn "L2D") (randSplitKey k2D (lit 0x45444759)) . (tGrid !))
      kPillow = randSplitKey k2D (lit 0x50494c4c)
      nNodes = shapeSize @(IxDyn "Nodes")
      -- Stage 1: exact heap-node leaf keys for u in [0 .. 2^L2D - 2] (1-based h = u + 1)
      nodeKeys =
        forIx @(IxDyn "Nodes") $ \(IxOrd u) ->
          let h = u + 1
              topBit =
                whileScalar @Int64
                  (1 :: Expr Int64)
                  (\b -> (b * 2) .<= h)
                  (* 2)
                  id
              nodeKey =
                whileScalar @Word64
                  (topBit `quotT` 2, kPillow)
                  (\(b, _) -> b .> 0)
                  ( \(b, k) ->
                      let isRight = ((h `quotT` b) `remT` 2) .== 1
                          k' = select isRight (randSplitKey k (lit 1)) (randSplitKey k (lit 2))
                       in (b `quotT` 2, k')
                  )
                  snd
           in randSplitKey nodeKey (lit 0)
      -- Stage 2: parallel [Nodes, H] 1D bridge evaluation
      bridgeMat =
        forIx @(IxProd (IxDyn "Nodes") (IxDyn "H")) $ \(IxPair u i) ->
          sampleBridge1D @(IxDyn "L2D") (nodeKeys ! u) (tGrid ! i)
      -- Stage 3: parallel [H, W] L2D-term weighted sum along the s-axis path
      pillowAt i s0 =
        foldScalarIx @(IxDyn "L2D") @Double
          (s0, 1 :: Expr Int64, 1.0 :: Expr Double, 0.0 :: Expr Double)
          ( \_ (s, h, sigma, acc) ->
              let s' = abs (s - 0.5)
                  w = 0.5 - s'
                  uIdx = IxOrd (select (h .<= nNodes) (h - 1) 0)
                  acc' = acc + ifT (w .> 0.0) (sigma * w * (bridgeMat ! IxPair uIdx i)) 0.0
                  h' = select (s .> 0.5) (2 * h + 1) (2 * h)
               in (s' * 2.0, h', sigma / lit (sqrt 2.0), acc')
          )
          (\(_, _, _, acc) -> acc)
   in forIx $ \(IxPair i j) ->
        let (s, t) = (sGrid ! j, tGrid ! i)
         in s * t * zCorner + t * (bxTab ! j) + s * (byTab ! i) + pillowAt i s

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
      dEnvBase =
        bindDim "N1D" n1
          . bindDim "L1D" l1
          . bindDim "H" g2
          . bindDim "W" g2
          . bindDim "L2D" l2
          $ emptyDimEnv
  path1D :&: sheet2D <-
    if l2 <= 10
      then
        let nNodes = (2 ^ l2 :: Int) - 1
            dEnvSep = bindDim "Nodes" nNodes dEnvBase
         in runTensorMultiWith
              opts
              bCfg
              dEnvSep
              (\s n1E g2E -> brownianMotion1D s n1E :&: brownianSheet2DSeparable s g2E g2E)
              seed
              (fromIntegral n1)
              (fromIntegral g2)
      else
        runTensorMultiWith
          opts
          bCfg
          dEnvBase
          (\s n1E g2E -> brownianMotion1D s n1E :&: brownianSheet2D s g2E g2E)
          seed
          (fromIntegral n1)
          (fromIntegral g2)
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
