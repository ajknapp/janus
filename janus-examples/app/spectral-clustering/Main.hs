module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.SpectralClustering (SpectralConfig (..), defaultSpectralConfig, runWith)
import Options.Applicative

spectralConfigParser :: Parser SpectralConfig
spectralConfigParser =
  SpectralConfig
    <$> option
      auto
      ( long "sigma"
          <> metavar "DOUBLE"
          <> value (scSigma defaultSpectralConfig)
          <> showDefault
          <> help "Gaussian affinity kernel bandwidth sigma"
      )
    <*> option
      auto
      ( long "inner-radius"
          <> metavar "DOUBLE"
          <> value (scInnerRadius defaultSpectralConfig)
          <> showDefault
          <> help "Inner ring radius"
      )
    <*> option
      auto
      ( long "outer-radius"
          <> metavar "DOUBLE"
          <> value (scOuterRadius defaultSpectralConfig)
          <> showDefault
          <> help "Outer ring radius"
      )
    <*> option
      auto
      ( long "noise"
          <> metavar "DOUBLE"
          <> value (scNoise defaultSpectralConfig)
          <> showDefault
          <> help "Radial point cloud noise standard deviation"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "spectral-clustering" spectralConfigParser
  runWith opts cfg
