-- | CLI entry point for @janus-example-mcts@.
module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.MCTS (MCTSConfig (..), defaultMCTSConfig)
import qualified Janus.Examples.MCTS as Example
import Options.Applicative
  ( Parser,
    auto,
    eitherReader,
    help,
    long,
    metavar,
    option,
    showDefault,
    value,
  )

parseExploration :: String -> Either String Double
parseExploration s =
  case reads s of
    [(x, "")]
      | isNaN x || isInfinite x ->
          Left ("Invalid exploration constant '" ++ s ++ "': must be a finite number.")
      | otherwise -> Right x
    _ -> Left ("Cannot parse exploration constant '" ++ s ++ "': expected a finite Double.")

mctsOptsParser :: Parser MCTSConfig
mctsOptsParser =
  MCTSConfig
    <$> option
      auto
      ( long "simulations"
          <> metavar "INT"
          <> value (mctsSimulations defaultMCTSConfig)
          <> showDefault
          <> help "Number of MCTS simulations per search (>= 1)"
      )
    <*> option
      (eitherReader parseExploration)
      ( long "exploration"
          <> metavar "DOUBLE"
          <> value (mctsExploration defaultMCTSConfig)
          <> showDefault
          <> help "UCT exploration constant C (finite; negative values clamp to 0)"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "mcts" mctsOptsParser
  Example.runWith opts cfg
