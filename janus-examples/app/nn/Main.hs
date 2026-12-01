module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.NN
  ( NNConfig (..),
    defaultNNConfig,
    runNN,
  )
import Options.Applicative
  ( Parser,
    eitherReader,
    help,
    long,
    metavar,
    option,
    showDefault,
    value,
  )
import Text.Read (readEither)

parseFiniteDouble :: String -> (Double -> Bool) -> String -> String -> Either String Double
parseFiniteDouble flagName predOk desc raw =
  case readEither raw of
    Left _ ->
      Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected a finite floating-point number.")
    Right v
      | isNaN v || isInfinite v || not (predOk v) ->
          Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected a finite number " ++ desc ++ ".")
      | otherwise -> Right (if v == 0.0 then 0.0 else v)

parseLRDouble :: String -> String -> Either String Double
parseLRDouble flagName =
  parseFiniteDouble flagName (\v -> v > 0.0 && v <= 10.0) "in (0.0, 10.0]"

parseWeightDecayDouble :: String -> String -> Either String Double
parseWeightDecayDouble flagName =
  parseFiniteDouble flagName (\v -> v >= 0.0 && v <= 10.0) "in [0.0, 10.0]"

parseBoundedSteps :: String -> String -> Either String Int
parseBoundedSteps flagName raw =
  case readEither raw of
    Left _ ->
      Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected an integer in [1, 100000].")
    Right n
      | n < 1 || n > 100000 ->
          Left ("Invalid " ++ flagName ++ " '" ++ raw ++ "': expected an integer in [1, 100000].")
      | otherwise -> Right n

nnConfigParser :: Parser NNConfig
nnConfigParser =
  NNConfig
    <$> option
      (eitherReader (parseLRDouble "lr"))
      ( long "lr"
          <> long "step-size"
          <> metavar "FLOAT"
          <> value (nnLearningRate defaultNNConfig)
          <> showDefault
          <> help "Adam learning rate in (0.0, 10.0]"
      )
    <*> option
      (eitherReader (parseBoundedSteps "steps"))
      ( long "steps"
          <> long "epochs"
          <> metavar "INT"
          <> value (nnSteps defaultNNConfig)
          <> showDefault
          <> help "Number of Adam optimization steps in [1, 100000]"
      )
    <*> option
      (eitherReader (parseWeightDecayDouble "weight-decay"))
      ( long "weight-decay"
          <> long "l2"
          <> metavar "FLOAT"
          <> value (nnWeightDecay defaultNNConfig)
          <> showDefault
          <> help "L2 weight decay regularization in [0.0, 10.0]"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "nn" nnConfigParser
  _ <- runNN opts cfg
  pure ()
