module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.ParticleSwarmOptimizer
  ( PSOConfig (..),
    PSOObjective (..),
    defaultPSOConfig,
    parsePSOObjective,
    renderPSOObjective,
    runPSO,
  )
import Options.Applicative
  ( Parser,
    eitherReader,
    help,
    long,
    metavar,
    option,
    showDefaultWith,
    value,
  )

psoConfigParser :: Parser PSOConfig
psoConfigParser =
  (\obj -> defaultPSOConfig {psoObjective = obj})
    <$> option
      (eitherReader parsePSOObjective)
      ( long "objective"
          <> metavar "rosenbrock|sphere"
          <> value ObjRosenbrock
          <> showDefaultWith renderPSOObjective
          <> help "Benchmark 2D objective function (rosenbrock or sphere)"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "particle-swarm-optimizer" psoConfigParser
  _ <- runPSO opts cfg
  pure ()
