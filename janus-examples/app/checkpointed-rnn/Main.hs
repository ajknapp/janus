module Main (main) where

import Janus.Examples.CheckpointedRNN (CheckpointedRNNConfig (..), defaultCheckpointedRNNConfig, runWith)
import Janus.Examples.Common.CLI (parseCommonOpts)
import Options.Applicative

checkpointedRNNConfigParser :: Parser CheckpointedRNNConfig
checkpointedRNNConfigParser =
  CheckpointedRNNConfig
    <$> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (crnnSteps defaultCheckpointedRNNConfig)
          <> showDefault
          <> help "Number of checkpointed BPTT Adam steps"
      )
    <*> option
      auto
      ( long "lr"
          <> metavar "DOUBLE"
          <> value (crnnLearningRate defaultCheckpointedRNNConfig)
          <> showDefault
          <> help "Adam learning rate"
      )
    <*> option
      auto
      ( long "segment-stride"
          <> metavar "INT"
          <> value (crnnSegmentStride defaultCheckpointedRNNConfig)
          <> showDefault
          <> help "O(sqrt T) checkpointScanIx segment stride"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "checkpointed-rnn" checkpointedRNNConfigParser
  runWith opts cfg
