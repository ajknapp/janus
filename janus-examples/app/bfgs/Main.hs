module Main (main) where

import Janus.Examples.BFGS
  ( BFGSConfig (..),
    defaultBFGSConfig,
    runBFGS,
  )
import Janus.Examples.Common.CLI (parseCommonOpts)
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

parseGtolDouble :: String -> String -> Either String Double
parseGtolDouble flagName =
  parseFiniteDouble flagName (\v -> v > 0.0 && v <= 1.0) "in (0.0, 1.0]"

parseL2Double :: String -> String -> Either String Double
parseL2Double flagName =
  parseFiniteDouble flagName (\v -> v >= 0.0 && v <= 10.0) "in [0.0, 10.0]"

parseBoundedInt :: String -> Int -> Int -> String -> Either String Int
parseBoundedInt flagName lo hi raw =
  case readEither raw of
    Left _ ->
      Left
        ( "Invalid "
            ++ flagName
            ++ " '"
            ++ raw
            ++ "': expected an integer in ["
            ++ show lo
            ++ ", "
            ++ show hi
            ++ "]."
        )
    Right n
      | n < lo || n > hi ->
          Left
            ( "Invalid "
                ++ flagName
                ++ " '"
                ++ raw
                ++ "': expected an integer in ["
                ++ show lo
                ++ ", "
                ++ show hi
                ++ "]."
            )
      | otherwise -> Right n

bfgsConfigParser :: Parser BFGSConfig
bfgsConfigParser =
  BFGSConfig
    <$> option
      (eitherReader (parseGtolDouble "gtol"))
      ( long "gtol"
          <> metavar "FLOAT"
          <> value (bfgsGtol defaultBFGSConfig)
          <> showDefault
          <> help "Gradient L2-norm stopping tolerance in (0.0, 1.0]"
      )
    <*> option
      (eitherReader (parseBoundedInt "max-iters" 1 100))
      ( long "max-iters"
          <> metavar "INT"
          <> value (bfgsMaxIters defaultBFGSConfig)
          <> showDefault
          <> help "Maximum BFGS outer iterations in [1, 100]"
      )
    <*> option
      (eitherReader (parseBoundedInt "max-ls" 1 100))
      ( long "max-ls"
          <> metavar "INT"
          <> value (bfgsMaxLineSearch defaultBFGSConfig)
          <> showDefault
          <> help "Maximum backtracking line search steps in [1, 100]"
      )
    <*> option
      (eitherReader (parseL2Double "l2"))
      ( long "l2"
          <> long "l2-reg"
          <> metavar "FLOAT"
          <> value (bfgsL2Reg defaultBFGSConfig)
          <> showDefault
          <> help "L2 regularization strength for multiclass_logreg in [0.0, 10.0]"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "bfgs" bfgsConfigParser
  _ <- runBFGS opts cfg
  pure ()
