-- | CLI entrypoint for the @janus-example-mcmc@ executable.
module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import Janus.Examples.MCMC
  ( MCMCOpts (..),
    defaultMCMCOpts,
    runWithOpts,
  )
import Options.Applicative
  ( Parser,
    auto,
    help,
    long,
    metavar,
    option,
    showDefault,
    value,
  )

mcmcOptsParser :: Parser MCMCOpts
mcmcOptsParser =
  MCMCOpts
    <$> option
      auto
      ( long "samples"
          <> metavar "INT"
          <> value (mcmcSamples defaultMCMCOpts)
          <> showDefault
          <> help "Number of post-burn-in samples per chain"
      )
    <*> option
      auto
      ( long "burn-in"
          <> metavar "INT"
          <> value (mcmcBurnIn defaultMCMCOpts)
          <> showDefault
          <> help "Number of burn-in steps before recording samples"
      )
    <*> option
      auto
      ( long "nsteps"
          <> metavar "INT"
          <> value (mcmcHmcSteps defaultMCMCOpts)
          <> showDefault
          <> help "Number of leapfrog steps per HMC proposal"
      )
    <*> option
      auto
      ( long "dt"
          <> metavar "DOUBLE"
          <> value (mcmcHmcDt defaultMCMCOpts)
          <> showDefault
          <> help "Leapfrog step size for HMC"
      )
    <*> option
      auto
      ( long "mh-scale"
          <> metavar "DOUBLE"
          <> value (mcmcMhScale defaultMCMCOpts)
          <> showDefault
          <> help "Proposal standard deviation for Random-Walk MH"
      )

main :: IO ()
main = do
  (opts, mOpts) <- parseCommonOpts "mcmc" mcmcOptsParser
  _ <- runWithOpts opts mOpts
  pure ()
