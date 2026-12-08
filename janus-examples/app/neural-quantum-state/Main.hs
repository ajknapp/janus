module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.NeuralQuantumState (NQSConfig (..), defaultNQSConfig, runWith)
import Options.Applicative

nqsConfigParser :: Parser NQSConfig
nqsConfigParser =
  NQSConfig
    <$> option
      auto
      ( long "anharmonic"
          <> metavar "DOUBLE"
          <> value (nqsAnharmonic defaultNQSConfig)
          <> showDefault
          <> help "Quartic anharmonic coupling lambda in V(x,y) = 0.5(x^2+y^2) + lambda(x^4+y^4)"
      )
    <*> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (nqsSteps defaultNQSConfig)
          <> showDefault
          <> help "Number of variational Adam training steps"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (nqsLearningRate defaultNQSConfig)
          <> showDefault
          <> help "Adam learning rate"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "neural-quantum-state" nqsConfigParser
  runWith opts cfg
