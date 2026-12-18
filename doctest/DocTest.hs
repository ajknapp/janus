module Main (main) where

import System.Environment (getArgs)
import Test.DocTest (mainFromCabal)

tutorialModules :: [String]
tutorialModules =
  [ "Janus.Tutorial",
    "Janus.Tutorial.Core",
    "Janus.Tutorial.Backends",
    "Janus.Tutorial.Control",
    "Janus.Tutorial.SIMD",
    "Janus.Tutorial.Data",
    "Janus.Tutorial.Tensor"
  ]

main :: IO ()
main = do
  extraArgs <- getArgs
  let args =
        if null extraArgs
          then tutorialModules
          else extraArgs
  mainFromCabal "janus" args
