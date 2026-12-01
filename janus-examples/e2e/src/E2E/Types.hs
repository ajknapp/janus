module E2E.Types
  ( Tier(..)
  , tierNum
  , CheckStatus(..)
  , isPass
  , LoadedFile(..)
  , LoadedArtifacts(..)
  , emptyArtifacts
  , RunResult(..)
  , TestEnv(..)
  , mkTestEnv
  , TestCheck(..)
  , ExampleMeta(..)
  , allExamples
  , allSlugs
  , checkMatchesFilter
  , assertBool
  , assertAll
  ) where

import Control.Concurrent.MVar (MVar, newMVar)
import qualified Data.ByteString as BS
import Data.List (intercalate)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import System.Exit (ExitCode(..))

data Tier
  = Tier1
  | Tier2
  | Tier3
  | Tier4
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

tierNum :: Tier -> Int
tierNum Tier1 = 1
tierNum Tier2 = 2
tierNum Tier3 = 3
tierNum Tier4 = 4

data CheckStatus
  = Pass
  | Fail String
  deriving (Eq, Show)

isPass :: CheckStatus -> Bool
isPass Pass = True
isPass (Fail _) = False

data LoadedFile = LoadedFile
  { lfName :: !FilePath
  , lfRelPath :: !FilePath
  , lfBytes :: !BS.ByteString
  } deriving (Eq, Show)

data LoadedArtifacts = LoadedArtifacts
  { laPngs :: ![LoadedFile]
  , laPpms :: ![LoadedFile]
  , laSvgs :: ![LoadedFile]
  , laCsvs :: ![LoadedFile]
  , laOthers :: ![LoadedFile]
  } deriving (Eq, Show)

emptyArtifacts :: LoadedArtifacts
emptyArtifacts = LoadedArtifacts [] [] [] [] []

data RunResult = RunResult
  { rrExitCode :: !ExitCode
  , rrStdout :: !Text
  , rrStderr :: !Text
  , rrTimedOut :: !Bool
  } deriving (Eq, Show)

data TestEnv = TestEnv
  { envRepoRoot :: !FilePath
  , envBinDir :: !(Maybe FilePath)
  , envTimeoutSecs :: !Int
  , envSelfExe :: !FilePath
  , envCommandOverride :: !(Maybe (String -> (FilePath, [String])))
  , envRunCache :: !(MVar (Map (String, [String]) (Either String (RunResult, LoadedArtifacts))))
  }

mkTestEnv
  :: FilePath
  -> Maybe FilePath
  -> Int
  -> FilePath
  -> Maybe (String -> (FilePath, [String]))
  -> IO TestEnv
mkTestEnv root binDir timeoutSecs selfExe cmdOverride = do
  cacheVar <- newMVar Map.empty
  pure
    TestEnv
      { envRepoRoot = root
      , envBinDir = binDir
      , envTimeoutSecs = timeoutSecs
      , envSelfExe = selfExe
      , envCommandOverride = cmdOverride
      , envRunCache = cacheVar
      }

data TestCheck = TestCheck
  { tcId :: !String
  , tcTier :: !Tier
  , tcFeature :: !String
  , tcDescription :: !String
  , tcRun :: TestEnv -> IO CheckStatus
  }

data ExampleMeta = ExampleMeta
  { exIndex :: !Int
  , exSlug :: !String
  , exModule :: !String
  , exMilestone :: !String
  } deriving (Eq, Show)

allExamples :: [ExampleMeta]
allExamples =
  [ ExampleMeta 1  "mandelbrot"               "Mandelbrot"             "M2"
  , ExampleMeta 2  "pi"                       "Pi"                     "M2"
  , ExampleMeta 3  "sierpinski"               "Sierpinski"             "M2"
  , ExampleMeta 4  "rejection-sampler"        "RejectionSampler"       "M2"
  , ExampleMeta 5  "brownian_motion"          "BrownianMotion"         "M2"
  , ExampleMeta 6  "dither"                   "Dither"                 "M2"
  , ExampleMeta 7  "regression"               "Regression"             "M3"
  , ExampleMeta 8  "particle-swarm-optimizer" "ParticleSwarmOptimizer" "M3"
  , ExampleMeta 9  "sgd"                      "SGD"                    "M3"
  , ExampleMeta 10 "nn"                       "NN"                     "M3"
  , ExampleMeta 11 "manifold-gradients"       "ManifoldGradients"      "M3"
  , ExampleMeta 12 "bfgs"                     "BFGS"                   "M3"
  , ExampleMeta 13 "mcmc"                     "MCMC"                   "M4"
  , ExampleMeta 14 "ctc"                      "CTC"                    "M4"
  , ExampleMeta 15 "particle-filter"          "ParticleFilter"         "M4"
  , ExampleMeta 16 "mcts"                     "MCTS"                   "M4"
  , ExampleMeta 17 "levenshtein-distance"     "LevenshteinDistance"    "M4"
  , ExampleMeta 18 "ode-integrator"           "ODEIntegrator"          "M5"
  , ExampleMeta 19 "raytrace"                 "Raytrace"               "M5"
  , ExampleMeta 20 "fluidsim"                 "Fluidsim"               "M5"
  , ExampleMeta 21 "quaternions"              "Quaternions"            "M5"
  , ExampleMeta 22 "schrodinger"              "Schrodinger"            "M5"
  , ExampleMeta 23 "md"                       "MD"                     "M5"
  ]

allSlugs :: [String]
allSlugs = map exSlug allExamples

checkMatchesFilter :: [String] -> TestCheck -> Bool
checkMatchesFilter [] _ = True
checkMatchesFilter filters chk =
  any (\f -> f == tcFeature chk || f == tcId chk || f `elem` words (tcFeature chk)) filters

assertBool :: String -> Bool -> CheckStatus
assertBool _ True = Pass
assertBool msg False = Fail msg

assertAll :: [CheckStatus] -> CheckStatus
assertAll xs =
  case [msg | Fail msg <- xs] of
    [] -> Pass
    errs -> Fail (intercalate "; " errs)
