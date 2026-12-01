module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.FluidSim
  ( FluidConfig (..),
    defaultFluidConfig,
    runWith,
  )
import Options.Applicative

fluidConfigParser :: Parser FluidConfig
fluidConfigParser =
  FluidConfig
    <$> option
      auto
      ( long "width"
          <> metavar "INT"
          <> value (fcWidth defaultFluidConfig)
          <> showDefault
          <> help "Grid width"
      )
    <*> option
      auto
      ( long "height"
          <> metavar "INT"
          <> value (fcHeight defaultFluidConfig)
          <> showDefault
          <> help "Grid height"
      )
    <*> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (fcSteps defaultFluidConfig)
          <> showDefault
          <> help "Total simulation timesteps"
      )
    <*> option
      auto
      ( long "inject-steps"
          <> metavar "INT"
          <> value (fcInjectSteps defaultFluidConfig)
          <> showDefault
          <> help "Initial timesteps with active jet/dye injection"
      )
    <*> option
      auto
      ( long "jacobi-iters"
          <> metavar "INT"
          <> value (fcJacobiIters defaultFluidConfig)
          <> showDefault
          <> help "Jacobi Poisson relaxation iterations per timestep"
      )
    <*> option
      auto
      ( long "dt"
          <> metavar "DOUBLE"
          <> value (fcDt defaultFluidConfig)
          <> showDefault
          <> help "Simulation timestep size (> 0, finite)"
      )
    <*> option
      auto
      ( long "force"
          <> metavar "DOUBLE"
          <> value (fcForceMag defaultFluidConfig)
          <> showDefault
          <> help "Opposing jet forcing magnitude (>= 0, finite)"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "fluidsim" fluidConfigParser
  runWith opts cfg
