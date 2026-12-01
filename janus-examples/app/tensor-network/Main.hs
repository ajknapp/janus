module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.TensorNetwork
  ( TensorNetworkConfig (..),
    defaultTensorNetworkConfig,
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

tensorNetworkConfigParser :: Parser TensorNetworkConfig
tensorNetworkConfigParser =
  TensorNetworkConfig
    <$> option
      auto
      ( long "coupling"
          <> metavar "DOUBLE"
          <> value (tnCouplingJ defaultTensorNetworkConfig)
          <> showDefault
          <> help "Spin-spin ferromagnetic coupling J"
      )
    <*> option
      auto
      ( long "field"
          <> metavar "DOUBLE"
          <> value (tnFieldH defaultTensorNetworkConfig)
          <> showDefault
          <> help "External magnetic field strength h"
      )
    <*> option
      auto
      ( long "num-temps"
          <> metavar "INT"
          <> value (tnNumTemps defaultTensorNetworkConfig)
          <> showDefault
          <> help "Number of inverse temperatures beta in the Potts chain sweep"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "tensor-network" tensorNetworkConfigParser
  runWith opts cfg
