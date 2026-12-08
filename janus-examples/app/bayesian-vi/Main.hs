module Main (main) where

import Janus.Examples.BayesianVI (VIConfig (..), defaultVIConfig, runWith)
import Janus.Examples.Common.CLI (parseCommonOpts)
import Options.Applicative

viConfigParser :: Parser VIConfig
viConfigParser =
  VIConfig
    <$> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (viSteps defaultVIConfig)
          <> showDefault
          <> help "Number of ADVI Adam ELBO maximization steps"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (viLearningRate defaultVIConfig)
          <> showDefault
          <> help "Adam learning rate"
      )
    <*> option
      auto
      ( long "prior-alpha"
          <> metavar "DOUBLE"
          <> value (viPriorAlpha defaultVIConfig)
          <> showDefault
          <> help "Gamma prior shape alpha_0"
      )
    <*> option
      auto
      ( long "prior-beta"
          <> metavar "DOUBLE"
          <> value (viPriorBeta defaultVIConfig)
          <> showDefault
          <> help "Gamma prior rate beta_0"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "bayesian-vi" viConfigParser
  runWith opts cfg
