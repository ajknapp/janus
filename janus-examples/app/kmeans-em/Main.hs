module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.KMeansEM (GMMConfig (..), defaultGMMConfig, runWith)
import Options.Applicative

gmmConfigParser :: Parser GMMConfig
gmmConfigParser =
  GMMConfig
    <$> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (gmmSteps defaultGMMConfig)
          <> showDefault
          <> help "Number of full-covariance EM iterations"
      )
    <*> option
      auto
      ( long "reg"
          <> metavar "DOUBLE"
          <> value (gmmReg defaultGMMConfig)
          <> showDefault
          <> help "Diagonal covariance regularization epsilon"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "kmeans-em" gmmConfigParser
  runWith opts cfg
