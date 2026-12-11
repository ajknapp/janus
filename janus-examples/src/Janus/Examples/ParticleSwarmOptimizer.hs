{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Particle Swarm Optimization (PSO) in purely functional @Janus.Tensor@
-- (ported from Dex @particle-swarm-optimizer.dx@).
--
-- Expresses swarm initialization and synchronous velocity/position/best
-- updates purely functionally via 'forIx' and 'minIx' (zero 'TensorST'),
-- iterated across @150@ steps via 'Common.Tensor.runIterate'.
module Janus.Examples.ParticleSwarmOptimizer
  ( NParticles,
    NDims,
    NSteps,
    PSOObjective (..),
    parsePSOObjective,
    renderPSOObjective,
    PSOConfig (..),
    defaultPSOConfig,
    PSOStep (..),
    PSOResult (..),
    rosenbrock2D,
    sphere2D,
    evalObjective2D,
    psoInitState,
    psoStepTensor,
    psoGlobalBest,
    runPSOWith,
    runPSO,
    run,
  )
where

import Data.Char (toLower)
import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.Generics (Generic)
import GHC.TypeNats (natVal)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Examples.Common.Tensor (clampE)
import Janus.Tensor
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

type NParticles = 48
type NDims = 2
type NSteps = 150

-- | Packed swarm state per particle: @[x0, x1, v0, v1, pb0, pb1, pbVal]@.
type PSOState = IxProd (IxFin NParticles) (IxFin 7)

data PSOObjective = ObjRosenbrock | ObjSphere
  deriving (Eq, Ord, Show, Read, Bounded, Enum)

parsePSOObjective :: String -> Either String PSOObjective
parsePSOObjective s =
  case map toLower s of
    "rosenbrock" -> Right ObjRosenbrock
    "sphere" -> Right ObjSphere
    _ -> Left ("Invalid objective '" ++ s ++ "'. Expected: rosenbrock or sphere.")

renderPSOObjective :: PSOObjective -> String
renderPSOObjective ObjRosenbrock = "rosenbrock"
renderPSOObjective ObjSphere = "sphere"

data PSOConfig = PSOConfig
  { psoObjective :: !PSOObjective,
    psoInertia :: !Double,
    psoCognitive :: !Double,
    psoSocial :: !Double,
    psoBoundLow :: !Double,
    psoBoundHigh :: !Double,
    psoVelMax :: !Double
  }
  deriving (Eq, Show)

defaultPSOConfig :: PSOConfig
defaultPSOConfig =
  PSOConfig
    { psoObjective = ObjRosenbrock,
      psoInertia = 0.7298,
      psoCognitive = 1.49618,
      psoSocial = 1.49618,
      psoBoundLow = -3.0,
      psoBoundHigh = 3.0,
      psoVelMax = 3.0
    }

data PSOStep = PSOStep
  { psIter :: !Int,
    psBestX0 :: !Double,
    psBestX1 :: !Double,
    psBestVal :: !Double
  }
  deriving (Eq, Show)

data PSOResult = PSOResult
  { prSeed :: !Word64,
    prObjective :: !PSOObjective,
    prNumParticles :: !Int,
    prIterations :: !Int,
    prInitialBest :: !Double,
    prFinalBest :: !Double,
    prBestPos :: !(Double, Double),
    prTrace :: ![PSOStep]
  }
  deriving (Eq, Show)

rosenbrock2D :: Expr Double -> Expr Double -> Expr Double
rosenbrock2D x y = let a = 1.0 - x; b = y - x * x in a * a + 100.0 * b * b

sphere2D :: Expr Double -> Expr Double -> Expr Double
sphere2D x y = x * x + y * y

evalObjective2D :: PSOObjective -> Expr Double -> Expr Double -> Expr Double
evalObjective2D ObjRosenbrock = rosenbrock2D
evalObjective2D ObjSphere = sphere2D

-- | Deterministic lowest-index argmin monoid for parallel 'reduceST' global-best
-- selection inside 'TensorST' (identical tie-breaking to 'argminIx').
data BestParticle f = BestParticle
  { bpVal :: !(f Double),
    bpIdx :: !(f Int64),
    bpX0 :: !(f Double),
    bpX1 :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (BestParticle Identity)

deriving stock instance Show (BestParticle Identity)

instance JanusStruct BestParticle

instance Semigroup (BestParticle Expr) where
  l <> r =
    let takeL = (bpVal l .< bpVal r) .|| ((bpVal l .== bpVal r) .&& (bpIdx l .<= bpIdx r))
     in BestParticle
          { bpVal = select takeL (bpVal l) (bpVal r),
            bpIdx = select takeL (bpIdx l) (bpIdx r),
            bpX0 = select takeL (bpX0 l) (bpX0 r),
            bpX1 = select takeL (bpX1 l) (bpX1 r)
          }

instance Monoid (BestParticle Expr) where
  mempty =
    BestParticle
      { bpVal = lit (1.0 / 0.0),
        bpIdx = lit maxBound,
        bpX0 = 0.0,
        bpX1 = 0.0
      }

-- | Extract @[gbest_x0, gbest_x1, gbest_val]@ purely functionally using
-- core 'argminIx' (deterministic lowest-index tie-breaking).
psoGlobalBest :: MatrixTab NParticles 7 (Expr Double) -> VectorTab 3 (Expr Double)
psoGlobalBest st =
  let bestIx = IxOrd (argminIx @(IxFin NParticles) (\i -> st ! IxPair i (IxConst 6)))
   in tabFromList [st ! IxPair bestIx (IxConst 4), st ! IxPair bestIx (IxConst 5), st ! IxPair bestIx (IxConst 6)]

-- | Initialize all @NParticles@ positions, velocities, and personal bests once
-- per particle via 'parForST_' (eliminates 7x redundant PRNG/objective work).
psoInitState :: PSOObjective -> Expr Word64 -> Expr Double -> Expr Double -> MatrixTab NParticles 7 (Expr Double)
psoInitState obj seed lo hi = runTensorST $ do
  stM <- newMTab (forIx @PSOState (const 0.0))
  parForST_ @(IxFin NParticles) $ \i@(IxOrd iOrd) -> do
    let k = randSplitKey seed (castT iOrd + lit 1)
        x0 = lo + (hi - lo) * randUniform01 k (lit 0)
        v0 = -0.5 + randUniform01 k (lit 1)
        x1 = lo + (hi - lo) * randUniform01 k (lit 2)
        v1 = -0.5 + randUniform01 k (lit 3)
        fx = evalObjective2D obj x0 x1
    writeMTab stM (IxPair i (IxConst 0)) x0
    writeMTab stM (IxPair i (IxConst 1)) x1
    writeMTab stM (IxPair i (IxConst 2)) v0
    writeMTab stM (IxPair i (IxConst 3)) v1
    writeMTab stM (IxPair i (IxConst 4)) x0
    writeMTab stM (IxPair i (IxConst 5)) x1
    writeMTab stM (IxPair i (IxConst 6)) fx
  freezeMTab stM

-- | Synchronous PSO update step returning @concatTab nextState nextGlobalBest@,
-- computing each particle's PRNG and objective once via 'parForST_'.
psoStepTensor ::
  PSOObjective ->
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  MatrixTab NParticles 7 (Expr Double) ->
  Tab (IxSum PSOState (IxFin 3)) (Expr Double)
psoStepTensor obj seed w c1 c2 lo hi vMax t st =
  let gCur = psoGlobalBest st
      gb0 = gCur ! IxConst 0
      gb1 = gCur ! IxConst 1
      stepKey = randSplitKey seed (castT (t + 1))
      nextSt = runTensorST $ do
        outM <- newMTab (forIx @PSOState (const 0.0))
        parForST_ @(IxFin NParticles) $ \i@(IxOrd iOrd) -> do
          let k = randSplitKey stepKey (castT iOrd + lit 1)
              x0 = st ! IxPair i (IxConst 0)
              x1 = st ! IxPair i (IxConst 1)
              v0 = st ! IxPair i (IxConst 2)
              v1 = st ! IxPair i (IxConst 3)
              pb0 = st ! IxPair i (IxConst 4)
              pb1 = st ! IxPair i (IxConst 5)
              pbv = st ! IxPair i (IxConst 6)
              upd d x v pb gb =
                let r1 = randUniform01 k (lit (2 * d))
                    r2 = randUniform01 k (lit (2 * d + 1))
                    v' = clampE (-vMax) vMax (w * v + c1 * r1 * (pb - x) + c2 * r2 * (gb - x))
                 in (clampE lo hi (x + v'), v')
              (nx0, nv0) = upd 0 x0 v0 pb0 gb0
              (nx1, nv1) = upd 1 x1 v1 pb1 gb1
              fx = evalObjective2D obj nx0 nx1
              better = fx .< pbv
          writeMTab outM (IxPair i (IxConst 0)) nx0
          writeMTab outM (IxPair i (IxConst 1)) nx1
          writeMTab outM (IxPair i (IxConst 2)) nv0
          writeMTab outM (IxPair i (IxConst 3)) nv1
          writeMTab outM (IxPair i (IxConst 4)) (select better nx0 pb0)
          writeMTab outM (IxPair i (IxConst 5)) (select better nx1 pb1)
          writeMTab outM (IxPair i (IxConst 6)) (select better fx pbv)
        freezeMTab outM
      gNext = psoGlobalBest nextSt
   in concatTab nextSt gNext

-- | Single-kernel full PSO execution (init + @NSteps@ iterations) using
-- 'parForST_' and parallel 'reduceST' with zero CUDA host round-trips and zero
-- redundant global-best rescans.
psoRunKernel ::
  PSOObjective ->
  Expr Word64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  MatrixTab 151 3 (Expr Double)
psoRunKernel obj seed w c1 c2 lo hi vMax = runTensorST $ do
  stM <- newMTab (forIx @PSOState (const 0.0))
  traceM <- newMTab (forIx @(IxProd (IxFin 151) (IxFin 3)) (const 0.0))
  bestRef <- newTRef (toStorageExpr (mempty :: BestParticle Expr))

  let recordBest rowIx = do
        reduceST bestRef $ \i@(IxOrd iOrd) ->
          BestParticle
            { bpVal = liveMTab stM ! IxPair i (IxConst 6),
              bpIdx = iOrd,
              bpX0 = liveMTab stM ! IxPair i (IxConst 4),
              bpX1 = liveMTab stM ! IxPair i (IxConst 5)
            }
        bp <- fromStorageExpr <$> readTRef bestRef
        writeMTab traceM (IxPair rowIx (IxConst 0)) (bpX0 bp)
        writeMTab traceM (IxPair rowIx (IxConst 1)) (bpX1 bp)
        writeMTab traceM (IxPair rowIx (IxConst 2)) (bpVal bp)

  -- Step 0: initialize swarm in parallel once per particle
  parForST_ @(IxFin NParticles) $ \i@(IxOrd iOrd) -> do
    let k = randSplitKey seed (castT iOrd + lit 1)
        x0 = lo + (hi - lo) * randUniform01 k (lit 0)
        v0 = -0.5 + randUniform01 k (lit 1)
        x1 = lo + (hi - lo) * randUniform01 k (lit 2)
        v1 = -0.5 + randUniform01 k (lit 3)
        fx = evalObjective2D obj x0 x1
    writeMTab stM (IxPair i (IxConst 0)) x0
    writeMTab stM (IxPair i (IxConst 1)) x1
    writeMTab stM (IxPair i (IxConst 2)) v0
    writeMTab stM (IxPair i (IxConst 3)) v1
    writeMTab stM (IxPair i (IxConst 4)) x0
    writeMTab stM (IxPair i (IxConst 5)) x1
    writeMTab stM (IxPair i (IxConst 6)) fx
  recordBest (IxConst 0)

  -- Steps 1..NSteps: synchronous parallel particle update + parallel reduceST
  forST_ @(IxFin NSteps) $ \(IxOrd tOrd) -> do
    bpCur <- fromStorageExpr <$> readTRef bestRef
    let gb0 = bpX0 bpCur
        gb1 = bpX1 bpCur
        stepKey = randSplitKey seed (castT (tOrd + 1))
    parForST_ @(IxFin NParticles) $ \i@(IxOrd iOrd) -> do
      let stLive = liveMTab stM
          k = randSplitKey stepKey (castT iOrd + lit 1)
          x0 = stLive ! IxPair i (IxConst 0)
          x1 = stLive ! IxPair i (IxConst 1)
          v0 = stLive ! IxPair i (IxConst 2)
          v1 = stLive ! IxPair i (IxConst 3)
          pb0 = stLive ! IxPair i (IxConst 4)
          pb1 = stLive ! IxPair i (IxConst 5)
          pbv = stLive ! IxPair i (IxConst 6)
          upd d x v pb gb =
            let r1 = randUniform01 k (lit (2 * d))
                r2 = randUniform01 k (lit (2 * d + 1))
                v' = clampE (-vMax) vMax (w * v + c1 * r1 * (pb - x) + c2 * r2 * (gb - x))
             in (clampE lo hi (x + v'), v')
          (nx0, nv0) = upd 0 x0 v0 pb0 gb0
          (nx1, nv1) = upd 1 x1 v1 pb1 gb1
          fx = evalObjective2D obj nx0 nx1
          better = fx .< pbv
      writeMTab stM (IxPair i (IxConst 0)) nx0
      writeMTab stM (IxPair i (IxConst 1)) nx1
      writeMTab stM (IxPair i (IxConst 2)) nv0
      writeMTab stM (IxPair i (IxConst 3)) nv1
      writeMTab stM (IxPair i (IxConst 4)) (select better nx0 pb0)
      writeMTab stM (IxPair i (IxConst 5)) (select better nx1 pb1)
      writeMTab stM (IxPair i (IxConst 6)) (select better fx pbv)
    recordBest (IxOrd (tOrd + 1))

  freezeMTab traceM

runPSOWith :: CommonOpts -> PSOConfig -> IO PSOResult
runPSOWith opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      nParticles = fromIntegral (natVal (Proxy @NParticles)) :: Int
      nSteps = fromIntegral (natVal (Proxy @NSteps)) :: Int
  traceVec <-
    runTensorWith opts bCfg emptyDimEnv (psoRunKernel (psoObjective cfg))
      seed
      (psoInertia cfg)
      (psoCognitive cfg)
      (psoSocial cfg)
      (psoBoundLow cfg)
      (psoBoundHigh cfg)
      (psoVelMax cfg)
  let step0 = PSOStep 0 (traceVec VS.! 0) (traceVec VS.! 1) (traceVec VS.! 2)
      steps =
        step0
          : [ PSOStep t (traceVec VS.! (3 * t)) (traceVec VS.! (3 * t + 1)) (traceVec VS.! (3 * t + 2))
              | t <- [1 .. nSteps]
            ]
      lastStep = PSOStep nSteps (traceVec VS.! (3 * nSteps)) (traceVec VS.! (3 * nSteps + 1)) (traceVec VS.! (3 * nSteps + 2))
  pure
    PSOResult
      { prSeed = seed,
        prObjective = psoObjective cfg,
        prNumParticles = nParticles,
        prIterations = nSteps,
        prInitialBest = psBestVal step0,
        prFinalBest = psBestVal lastStep,
        prBestPos = (psBestX0 lastStep, psBestX1 lastStep),
        prTrace = steps
      }

runPSO :: CommonOpts -> PSOConfig -> IO PSOResult
runPSO opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runPSOWith opts cfg
  let plotCfg =
        defaultPlotConfig
          { plotTitle = "Particle Swarm Optimization (" ++ renderPSOObjective (prObjective res) ++ ")",
            plotXLabel = "Iteration",
            plotYLabel = "Best Objective f(g*)",
            plotWidth = 720,
            plotHeight = 420
          }
      (gx0, gx1) = prBestPos res
  writeCSV
    (outDir </> "pso_convergence.csv")
    ["iter", "gbest_x0", "gbest_x1", "gbest_val"]
    [[fromIntegral (psIter s), psBestX0 s, psBestX1 s, psBestVal s] | s <- prTrace res]
  writeLineSVGWith
    (outDir </> "pso_convergence.svg")
    plotCfg
    [("f(g*)", "#1f77b4", [(fromIntegral (psIter s), psBestVal s) | s <- prTrace res])]
  putStrLn ("seed = " ++ show (prSeed res))
  putStrLn ("objective = " ++ renderPSOObjective (prObjective res))
  putStrLn ("n_particles = " ++ show (prNumParticles res))
  putStrLn ("iterations = " ++ show (prIterations res))
  putStrLn ("initial_best = " ++ fmtVal (prInitialBest res))
  putStrLn ("final_best = " ++ fmtVal (prFinalBest res))
  putStrLn ("g* = [" ++ fmtCoord gx0 ++ ", " ++ fmtCoord gx1 ++ "]")
  putStrLn ("f(g*) = " ++ fmtVal (prFinalBest res))
  pure res
  where
    fmtCoord v = showFFloat (Just 6) (if abs v < 0.5e-6 then 0.0 else v) ""
    fmtVal v
      | v == 0.0 = "0.0"
      | abs v < 1.0e-4 || abs v >= 1.0e6 = showEFloat (Just 6) v ""
      | otherwise = showFFloat (Just 6) v ""

run :: CommonOpts -> IO ()
run opts = runPSO opts defaultPSOConfig >> pure ()
