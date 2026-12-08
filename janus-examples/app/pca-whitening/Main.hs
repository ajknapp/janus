module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.PCAWhitening (PCAConfig (..), defaultPCAConfig, runWith)
import Options.Applicative

pcaConfigParser :: Parser PCAConfig
pcaConfigParser =
  PCAConfig
    <$> option
      auto
      ( long "samples"
          <> metavar "INT"
          <> value (pcaSamples defaultPCAConfig)
          <> showDefault
          <> help "Dynamic sample count N (IxDyn \"N\")"
      )
    <*> option
      auto
      ( long "dim"
          <> metavar "INT"
          <> value (pcaDim defaultPCAConfig)
          <> showDefault
          <> help "Dynamic feature dimension D (IxDyn \"D\")"
      )
    <*> option
      auto
      ( long "outliers"
          <> metavar "INT"
          <> value (pcaOutliers defaultPCAConfig)
          <> showDefault
          <> help "Number of injected structural outliers"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "pca-whitening" pcaConfigParser
  runWith opts cfg
