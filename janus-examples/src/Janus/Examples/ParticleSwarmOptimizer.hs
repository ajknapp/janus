{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Particle Swarm Optimization (PSO) in purely functional @Janus.Tensor@
-- (ported from Dex @particle-swarm-optimizer.dx@).
--
-- Expresses swarm initialization and synchronous velocity/position/best
-- updates purely functionally via 'forIx', 'letTab', and 'minIx' (zero
-- 'TensorST'), iterated across @150@ steps via 'Common.Tensor.runIterate'.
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
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.TypeNats (natVal)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.PRNG (randSplitKey, randUniform01)
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Examples.Common.Tensor (clampE, runIterate, tabFromList)
import Janus.Tensor
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

type NParticles = 48
type NDims = 2
type NSteps = 150

-- | Packed swarm state per particle: @[x0, x1, v0, v1, pb0, pb1, pbVal]@.
type PSOState = 'IxProd ('IxFin NParticles) ('IxFin 7)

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

-- | Extract @[gbest_x0, gbest_x1, gbest_val]@ purely functionally using
-- 'minIx' with deterministic lowest-index tie-breaking.
psoGlobalBest :: Tab PSOState (Expr Double) -> Tab ('IxFin 3) (Expr Double)
psoGlobalBest st =
  let gVal = minIx @('IxFin NParticles) (\i -> st ! ixPair i (ixConst 6))
      nP = lit (fromIntegral (natVal (Proxy @NParticles)) :: Int64)
      bestOrd = minIx @('IxFin NParticles) (\i -> select ((st ! ixPair i (ixConst 6)) .<= gVal) (ixOrd i) nP)
      bestIx = ixFromOrd @('IxFin NParticles) bestOrd
   in tabFromList [st ! ixPair bestIx (ixConst 4), st ! ixPair bestIx (ixConst 5), gVal]

-- | Initialize all @NParticles@ positions, velocities, and personal bests.
psoInitState :: PSOObjective -> Expr Word64 -> Expr Double -> Expr Double -> Tab PSOState (Expr Double)
psoInitState obj seed lo hi =
  forIx $ \p ->
    let i = ixFst p
        k = randSplitKey seed (castT (ixOrd i) + lit 1)
        x0 = lo + (hi - lo) * randUniform01 k (lit 0)
        v0 = -0.5 + randUniform01 k (lit 1)
        x1 = lo + (hi - lo) * randUniform01 k (lit 2)
        v1 = -0.5 + randUniform01 k (lit 3)
        fx = evalObjective2D obj x0 x1
     in tabFromList @('IxFin 7) [x0, x1, v0, v1, x0, x1, fx] ! ixSnd p

-- | Purely functional synchronous PSO update step returning
-- @concatTab nextState nextGlobalBest@.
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
  Tab PSOState (Expr Double) ->
  Tab ('IxSum PSOState ('IxFin 3)) (Expr Double)
psoStepTensor obj seed w c1 c2 lo hi vMax t st =
  let gCur = letTab (psoGlobalBest st)
      gb0 = gCur ! ixConst 0
      gb1 = gCur ! ixConst 1
      stepKey = randSplitKey seed (castT (t + 1))
      nextSt = letTab $ forIx @PSOState $ \p ->
        let i = ixFst p
            k = randSplitKey stepKey (castT (ixOrd i) + lit 1)
            x0 = st ! ixPair i (ixConst 0)
            x1 = st ! ixPair i (ixConst 1)
            v0 = st ! ixPair i (ixConst 2)
            v1 = st ! ixPair i (ixConst 3)
            pb0 = st ! ixPair i (ixConst 4)
            pb1 = st ! ixPair i (ixConst 5)
            pbv = st ! ixPair i (ixConst 6)
            upd d x v pb gb =
              let r1 = randUniform01 k (lit (2 * d))
                  r2 = randUniform01 k (lit (2 * d + 1))
                  v' = clampE (-vMax) vMax (w * v + c1 * r1 * (pb - x) + c2 * r2 * (gb - x))
               in (clampE lo hi (x + v'), v')
            (nx0, nv0) = upd 0 x0 v0 pb0 gb0
            (nx1, nv1) = upd 1 x1 v1 pb1 gb1
            fx = evalObjective2D obj nx0 nx1
            better = fx .< pbv
         in tabFromList @('IxFin 7)
              [ nx0,
                nx1,
                nv0,
                nv1,
                select better nx0 pb0,
                select better nx1 pb1,
                select better fx pbv
              ]
              ! ixSnd p
      gNext = letTab (psoGlobalBest nextSt)
   in concatTab nextSt gNext

runPSOWith :: CommonOpts -> PSOConfig -> IO PSOResult
runPSOWith opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      nParticles = fromIntegral (natVal (Proxy @NParticles)) :: Int
      nSteps = fromIntegral (natVal (Proxy @NSteps)) :: Int
  st0 <-
    runTensorWith opts bCfg emptyDimEnv (psoInitState (psoObjective cfg)) seed (psoBoundLow cfg) (psoBoundHigh cfg)
  g0 <- runTensorWith opts bCfg emptyDimEnv psoGlobalBest st0
  let stepFn =
        psoStepTensor
          (psoObjective cfg)
          (lit seed)
          (lit (psoInertia cfg))
          (lit (psoCognitive cfg))
          (lit (psoSocial cfg))
          (lit (psoBoundLow cfg))
          (lit (psoBoundHigh cfg))
          (lit (psoVelMax cfg))
  (_, diags) <- runIterate @PSOState @('IxFin 3) opts bCfg emptyDimEnv nSteps stepFn st0
  let step0 = PSOStep 0 (g0 VS.! 0) (g0 VS.! 1) (g0 VS.! 2)
      steps =
        step0
          : [ PSOStep (t + 1) (diags VS.! (3 * t)) (diags VS.! (3 * t + 1)) (diags VS.! (3 * t + 2))
              | t <- [0 .. nSteps - 1]
            ]
      lastStep = last steps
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
