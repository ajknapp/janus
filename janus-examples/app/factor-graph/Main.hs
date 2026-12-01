module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.FactorGraph
  ( FactorGraphConfig (..),
    defaultFactorGraphConfig,
    runWith,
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

factorGraphConfigParser :: Parser FactorGraphConfig
factorGraphConfigParser =
  FactorGraphConfig
    <$> option
      auto
      ( long "coupling"
          <> metavar "DOUBLE"
          <> value (fgCoupling defaultFactorGraphConfig)
          <> showDefault
          <> help "Strength of pairwise chain log-potentials"
      )
    <*> option
      auto
      ( long "ternary-strength"
          <> metavar "DOUBLE"
          <> value (fgTernaryStrength defaultFactorGraphConfig)
          <> showDefault
          <> help "Strength of the 3-way ternary clique log-potential"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "factor-graph" factorGraphConfigParser
  runWith opts cfg
