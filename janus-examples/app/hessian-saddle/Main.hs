module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.HessianSaddle (HessianSaddleConfig (..), defaultHessianSaddleConfig, runWith)
import Options.Applicative

hessianSaddleConfigParser :: Parser HessianSaddleConfig
hessianSaddleConfigParser =
  HessianSaddleConfig
    <$> option
      auto
      ( long "max-iters"
          <> metavar "INT"
          <> value (hscMaxIters defaultHessianSaddleConfig)
          <> showDefault
          <> help "Maximum eigenvector-following iterations"
      )
    <*> option
      auto
      ( long "step-cap"
          <> metavar "DOUBLE"
          <> value (hscStepCap defaultHessianSaddleConfig)
          <> showDefault
          <> help "Trust-region step cap in 2D configuration space"
      )

main :: IO ()
main = do
  (opts, cfg) <- parseCommonOpts "hessian-saddle" hessianSaddleConfigParser
  runWith opts cfg
