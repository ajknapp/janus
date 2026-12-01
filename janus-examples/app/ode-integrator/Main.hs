-- | Executable entry point for the @ode-integrator@ example.
module Main (main) where

import Janus.Examples.Common.CLI (parseCommonOpts)
import qualified Janus.Examples.ODEIntegrator as Example

main :: IO ()
main = do
  (opts, ()) <- parseCommonOpts "ode-integrator" (pure ())
  Example.run opts
