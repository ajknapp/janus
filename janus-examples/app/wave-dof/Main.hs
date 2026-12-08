module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.WaveDOF (WaveDOFConfig (..), defaultWaveDOFConfig, runWith)
import Options.Applicative

waveDOFConfigParser :: Parser WaveDOFConfig
waveDOFConfigParser =
  WaveDOFConfig
    <$> option
      auto
      ( long "wave-speed"
          <> metavar "DOUBLE"
          <> value (wdWaveSpeed defaultWaveDOFConfig)
          <> showDefault
          <> help "Wave propagation speed c"
      )
    <*> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (wdSteps defaultWaveDOFConfig)
          <> showDefault
          <> help "Number of Adam training steps"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (wdLearningRate defaultWaveDOFConfig)
          <> showDefault
          <> help "Adam learning rate"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "wave-dof" waveDOFConfigParser
  runWith opts cfg
