module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.GraphPaths
  ( GraphPathsConfig (..),
    defaultGraphPathsConfig,
    runWith,
  )
import Options.Applicative
  ( Parser,
    auto,
    help,
    long,
    metavar,
    option,
    short,
    showDefault,
    value,
  )

graphPathsConfigParser :: Parser GraphPathsConfig
graphPathsConfigParser =
  GraphPathsConfig
    <$> option
      auto
      ( long "vertices"
          <> short 'v'
          <> metavar "INT"
          <> value (gpVertices defaultGraphPathsConfig)
          <> showDefault
          <> help "Number of directed graph vertices"
      )
    <*> option
      auto
      ( long "edge-prob"
          <> metavar "DOUBLE"
          <> value (gpEdgeProb defaultGraphPathsConfig)
          <> showDefault
          <> help "Intra-cluster directed edge probability in [0, 1]"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "graph-paths" graphPathsConfigParser
  runWith opts cfg
