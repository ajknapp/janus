module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.OptimalTransport (OTConfig (..), defaultOTConfig, runWith)
import Options.Applicative

otConfigParser :: Parser OTConfig
otConfigParser =
  OTConfig
    <$> option
      auto
      ( long "epsilon"
          <> metavar "DOUBLE"
          <> value (otEpsilon defaultOTConfig)
          <> showDefault
          <> help "Entropic regularization parameter epsilon"
      )
    <*> option
      auto
      ( long "sinkhorn-iters"
          <> metavar "INT"
          <> value (otSinkhornIters defaultOTConfig)
          <> showDefault
          <> help "Number of log-domain Sinkhorn scaling iterations"
      )
    <*> option
      auto
      ( long "flow-steps"
          <> metavar "INT"
          <> value (otFlowSteps defaultOTConfig)
          <> showDefault
          <> help "Number of Sinkhorn divergence gradient flow steps"
      )
    <*> option
      auto
      ( long "flow-step-size"
          <> metavar "DOUBLE"
          <> value (otFlowStepSize defaultOTConfig)
          <> showDefault
          <> help "Gradient flow step size"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "optimal-transport" otConfigParser
  runWith opts cfg
