-- | CLI entrypoint for the @janus-example-particle-filter@ executable.
module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.ParticleFilter
  ( PFOpts (..),
    defaultPFOpts,
    runWithOpts,
  )
import Options.Applicative
  ( Parser,
    auto,
    help,
    long,
    metavar,
    option,
    showDefault,
    value,
  )

pfOptsParser :: Parser PFOpts
pfOptsParser =
  PFOpts
    <$> option
      auto
      ( long "particles"
          <> metavar "INT"
          <> value (pfParticles defaultPFOpts)
          <> showDefault
          <> help "Number of particles in the ensemble"
      )
    <*> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (pfSteps defaultPFOpts)
          <> showDefault
          <> help "Number of discrete time steps to simulate and filter"
      )
    <*> option
      auto
      ( long "process-noise"
          <> metavar "DOUBLE"
          <> value (pfProcessNoise defaultPFOpts)
          <> showDefault
          <> help "Standard deviation of state transition noise"
      )
    <*> option
      auto
      ( long "obs-noise"
          <> metavar "DOUBLE"
          <> value (pfObsNoise defaultPFOpts)
          <> showDefault
          <> help "Standard deviation of observation noise"
      )

main :: IO ()
main = do
  (opts, pOpts) <- parseCommonOpts "particle-filter" pfOptsParser
  _ <- runWithOpts opts pOpts
  pure ()
