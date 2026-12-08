module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.ElasticTruss (TrussConfig (..), defaultTrussConfig, runWith)
import Options.Applicative

trussConfigParser :: Parser TrussConfig
trussConfigParser =
  TrussConfig
    <$> option
      auto
      ( long "young"
          <> metavar "DOUBLE"
          <> value (tcYoungModulus defaultTrussConfig)
          <> showDefault
          <> help "Young's modulus E"
      )
    <*> option
      auto
      ( long "volume"
          <> metavar "DOUBLE"
          <> value (tcTotalVolume defaultTrussConfig)
          <> showDefault
          <> help "Total structural material volume budget"
      )
    <*> option
      auto
      ( long "min-area"
          <> metavar "DOUBLE"
          <> value (tcMinArea defaultTrussConfig)
          <> showDefault
          <> help "Minimum bar cross-sectional area"
      )
    <*> option
      auto
      ( long "steps"
          <> metavar "INT"
          <> value (tcSteps defaultTrussConfig)
          <> showDefault
          <> help "Number of Optimality Criteria sizing iterations"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "elastic-truss" trussConfigParser
  runWith opts cfg
