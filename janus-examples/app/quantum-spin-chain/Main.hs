module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.QuantumSpinChain (SpinChainConfig (..), defaultSpinChainConfig, runWith)
import Options.Applicative

spinChainConfigParser :: Parser SpinChainConfig
spinChainConfigParser =
  SpinChainConfig
    <$> option
      auto
      ( long "jxy"
          <> metavar "DOUBLE"
          <> value (sccJxy defaultSpinChainConfig)
          <> showDefault
          <> help "In-plane XX+YY exchange coupling J_xy"
      )
    <*> option
      auto
      ( long "jz"
          <> metavar "DOUBLE"
          <> value (sccJz defaultSpinChainConfig)
          <> showDefault
          <> help "Ising ZZ anisotropy coupling J_z"
      )
    <*> option
      auto
      ( long "dm"
          <> metavar "DOUBLE"
          <> value (sccDM defaultSpinChainConfig)
          <> showDefault
          <> help "Chiral Dzyaloshinskii-Moriya coupling D"
      )
    <*> option
      auto
      ( long "field"
          <> metavar "DOUBLE"
          <> value (sccField defaultSpinChainConfig)
          <> showDefault
          <> help "Longitudinal magnetic field h"
      )
    <*> option
      auto
      ( long "sweep-points"
          <> metavar "INT"
          <> value (sccSweepPoints defaultSpinChainConfig)
          <> showDefault
          <> help "Number of J_z values in the spectrum sweep"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "quantum-spin-chain" spinChainConfigParser
  runWith opts cfg
