{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Pure, deterministic monadic MILP builder and HiGHS solver frontend for
-- @Janus.Tensor@'s ILP graph optimizer.
module Janus.Tensor.Compile.ILP.Solver
  ( VarId (..),
    MILPProblem (..),
    MILPBuilder,
    runMILPBuilder,
    runMILPBuilderWith,
    addBinaryVar,
    addIntVar,
    addContVar,
    setVarHint,
    addObjCoeff,
    setObjOffset,
    addRowLe,
    addRowGe,
    addRowEq,
    addRowBounds,
    SolverConfig (..),
    defaultSolverConfig,
    MILPSolution (..),
    solveMILPIO,
    solveMILP,
    solveMILPTopKIO,
    solveMILPTopK,
    varValue,
    varBool,
    varInt,
  )
where

import Control.Monad.State.Strict (State, gets, modify', runState)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector.Storable as VS
import Janus.CBits.HiGHS
  ( HighsOptions (..),
    HighsRawProblem (..),
    HighsRawSolution (..),
    HighsSense (..),
    HighsSolveStatus (..),
    solveHighsMip,
    solveHighsMipTopK,
  )
import System.IO.Unsafe (unsafePerformIO)

newtype VarId = VarId {unVarId :: Int}
  deriving stock (Eq, Ord, Show)

data VarSpec = VarSpec
  { vsLower :: !Double,
    vsUpper :: !Double,
    vsIsInt :: !Bool
  }
  deriving stock (Eq, Show)

data RowSpec = RowSpec
  { rsTerms :: ![(Int, Double)],
    rsLower :: !Double,
    rsUpper :: !Double
  }
  deriving stock (Eq, Show)

data BuildState = BuildState
  { bsNextVar :: !Int,
    bsRevVars :: ![VarSpec],
    bsObjCoeffs :: !(IM.IntMap Double),
    bsObjOffset :: !Double,
    bsRevRows :: ![RowSpec],
    bsHints :: !(IM.IntMap Double)
  }

newtype MILPBuilder a = MILPBuilder {unMILPBuilder :: State BuildState a}
  deriving newtype (Functor, Applicative, Monad)

data MILPProblem = MILPProblem
  { mpSense :: !HighsSense,
    mpRaw :: !HighsRawProblem
  }
  deriving stock (Eq, Show)

posInf :: Double
posInf = 1.0e30

negInf :: Double
negInf = -1.0e30

addVarRaw :: Double -> Double -> Bool -> Double -> MILPBuilder VarId
addVarRaw lo hi isInt objC = MILPBuilder $ do
  vid <- gets bsNextVar
  let spec = VarSpec lo hi isInt
  modify' $ \st ->
    st
      { bsNextVar = vid + 1,
        bsRevVars = spec : bsRevVars st,
        bsObjCoeffs =
          if objC == 0.0
            then bsObjCoeffs st
            else IM.insertWith (+) vid objC (bsObjCoeffs st)
      }
  pure (VarId vid)

addBinaryVar :: Double -> MILPBuilder VarId
addBinaryVar = addVarRaw 0.0 1.0 True

addIntVar :: Double -> Double -> Double -> MILPBuilder VarId
addIntVar lo hi = addVarRaw lo hi True

addContVar :: Double -> Double -> Double -> MILPBuilder VarId
addContVar lo hi = addVarRaw lo hi False

-- | Supply an optional primal warm-start hint for a variable (passed to HiGHS
-- via @Highs_setSparseSolution@).
setVarHint :: VarId -> Double -> MILPBuilder ()
setVarHint (VarId vid) val = MILPBuilder $
  modify' (\st -> st {bsHints = IM.insert vid val (bsHints st)})

addObjCoeff :: VarId -> Double -> MILPBuilder ()
addObjCoeff (VarId vid) c
  | c == 0.0 = pure ()
  | otherwise = MILPBuilder $
      modify' (\st -> st {bsObjCoeffs = IM.insertWith (+) vid c (bsObjCoeffs st)})

setObjOffset :: Double -> MILPBuilder ()
setObjOffset off = MILPBuilder $
  modify' (\st -> st {bsObjOffset = off})

-- | Combine duplicate column indices in a linear row and drop exact zeros.
normalizeTerms :: [(VarId, Double)] -> [(Int, Double)]
normalizeTerms terms =
  filter (\(_, v) -> v /= 0.0) $
    IM.toAscList $
      foldl (\m (VarId k, v) -> IM.insertWith (+) k v m) IM.empty terms

addRowBounds :: Double -> [(VarId, Double)] -> Double -> MILPBuilder ()
addRowBounds lo terms hi = MILPBuilder $ do
  let norm = normalizeTerms terms
  modify' (\st -> st {bsRevRows = RowSpec norm lo hi : bsRevRows st})

-- | Add linear inequality @sum (c_i * x_i) <= rhs@.
addRowLe :: [(VarId, Double)] -> Double -> MILPBuilder ()
addRowLe terms rhs = addRowBounds negInf terms rhs

-- | Add linear inequality @sum (c_i * x_i) >= rhs@.
addRowGe :: [(VarId, Double)] -> Double -> MILPBuilder ()
addRowGe terms rhs = addRowBounds rhs terms posInf

-- | Add linear equality @sum (c_i * x_i) == rhs@.
addRowEq :: [(VarId, Double)] -> Double -> MILPBuilder ()
addRowEq terms rhs = addRowBounds rhs terms rhs

-- | Compile a 'MILPBuilder' into both its returned variable handle map and a
-- CSR 'MILPProblem' ready for HiGHS.
runMILPBuilderWith :: HighsSense -> MILPBuilder a -> (a, MILPProblem)
runMILPBuilderWith sense builder =
  let initSt =
        BuildState
          { bsNextVar = 0,
            bsRevVars = [],
            bsObjCoeffs = IM.empty,
            bsObjOffset = 0.0,
            bsRevRows = [],
            bsHints = IM.empty
          }
      (res, fin) = runState (unMILPBuilder builder) initSt
      nCol = bsNextVar fin
      vars = reverse (bsRevVars fin)
      rows = reverse (bsRevRows fin)
      nRow = length rows
      colCost = VS.generate nCol (\i -> IM.findWithDefault 0.0 i (bsObjCoeffs fin))
      colLo = VS.fromList (map vsLower vars)
      colHi = VS.fromList (map vsUpper vars)
      colInt = VS.fromList [if vsIsInt v then (1 :: Int32) else 0 | v <- vars]
      rowLo = VS.fromList (map rsLower rows)
      rowHi = VS.fromList (map rsUpper rows)
      rowLengths = map (length . rsTerms) rows
      starts = if null rowLengths then [] else init (scanl (+) 0 rowLengths)
      aStart = VS.fromList (map fromIntegral starts)
      flatTerms = concatMap rsTerms rows
      aIdx = VS.fromList [fromIntegral c | (c, _) <- flatTerms]
      aVal = VS.fromList [v | (_, v) <- flatTerms]
      hintPairs = IM.toAscList (bsHints fin)
      initIdx = VS.fromList [fromIntegral c | (c, _) <- hintPairs]
      initVal = VS.fromList [v | (_, v) <- hintPairs]
      prob =
        MILPProblem
          { mpSense = sense,
            mpRaw =
              HighsRawProblem
                { hrpNumCol = nCol,
                  hrpNumRow = nRow,
                  hrpSense = sense,
                  hrpOffset = bsObjOffset fin,
                  hrpColCost = colCost,
                  hrpColLower = colLo,
                  hrpColUpper = colHi,
                  hrpRowLower = rowLo,
                  hrpRowUpper = rowHi,
                  hrpRowStart = aStart,
                  hrpColIndex = aIdx,
                  hrpNzValue = aVal,
                  hrpIntegrality = colInt,
                  hrpInitSolIndex = initIdx,
                  hrpInitSolValue = initVal
                }
          }
   in (res, prob)

-- | Compile a 'MILPBuilder' into a CSR 'MILPProblem' ready for HiGHS.
runMILPBuilder :: HighsSense -> MILPBuilder a -> MILPProblem
runMILPBuilder sense = snd . runMILPBuilderWith sense

data SolverConfig = SolverConfig
  { scTimeLimitMs :: !Int,
    scMipRelGap :: !Double,
    scMaxMipNodes :: !(Maybe Int),
    scMaxSimplexIters :: !(Maybe Int),
    scThreads :: !Int,
    scQuiet :: !Bool
  }
  deriving stock (Eq, Ord, Show)

defaultSolverConfig :: SolverConfig
defaultSolverConfig =
  SolverConfig
    { scTimeLimitMs = 5000,
      scMipRelGap = 1.0e-3,
      scMaxMipNodes = Just 2000,
      scMaxSimplexIters = Just 100000,
      scThreads = 1,
      scQuiet = True
    }

data MILPSolution = MILPSolution
  { msStatus :: !HighsSolveStatus,
    msObjective :: !Double,
    msMipGap :: !Double,
    msSolveTimeMs :: !Double,
    msMipNodes :: !Int64,
    msNumCols :: !Int,
    msNumRows :: !Int,
    msValues :: !(VS.Vector Double)
  }
  deriving stock (Show)

-- | Deterministic mathematical solution equality (ignoring wall-clock 'msSolveTimeMs').
instance Eq MILPSolution where
  a == b =
    msStatus a == msStatus b
      && msObjective a == msObjective b
      && msNumCols a == msNumCols b
      && msNumRows a == msNumRows b
      && msValues a == msValues b

toMILPSolution :: HighsRawProblem -> HighsRawSolution -> MILPSolution
toMILPSolution rawProb rawSol =
  MILPSolution
    { msStatus = hrsStatus rawSol,
      msObjective = hrsObjective rawSol,
      msMipGap = hrsMipGap rawSol,
      msSolveTimeMs = hrsSolveTimeMs rawSol,
      msMipNodes = hrsMipNodes rawSol,
      msNumCols = hrpNumCol rawProb,
      msNumRows = hrpNumRow rawProb,
      msValues = hrsColValues rawSol
    }

toHighsOptions :: SolverConfig -> HighsOptions
toHighsOptions cfg =
  HighsOptions
    { hoTimeLimitSec = if scTimeLimitMs cfg <= 0 then 0.0 else fromIntegral (scTimeLimitMs cfg) / 1000.0,
      hoMipRelGap = scMipRelGap cfg,
      hoMaxMipNodes = scMaxMipNodes cfg,
      hoMaxSimplexIters = scMaxSimplexIters cfg,
      hoThreads = max 1 (scThreads cfg),
      hoQuiet = scQuiet cfg
    }

solveMILPIO :: SolverConfig -> MILPProblem -> IO (Either String MILPSolution)
solveMILPIO cfg prob = do
  let rawProb = mpRaw prob
  rawSol <- solveHighsMip (toHighsOptions cfg) rawProb
  case hrsStatus rawSol of
    HighsOptimal -> pure (Right (toMILPSolution rawProb rawSol))
    HighsWorkLimitFeasible -> pure (Right (toMILPSolution rawProb rawSol))
    HighsTimeLimitFeasible -> pure (Right (toMILPSolution rawProb rawSol))
    HighsInfeasible -> pure (Left "HiGHS: MILP model is infeasible")
    HighsUnbounded -> pure (Left "HiGHS: MILP model is unbounded")
    HighsWorkLimitNoSolution -> pure (Left "HiGHS: work/node limit reached without a feasible solution")
    HighsTimeLimitNoSolution -> pure (Left "HiGHS: time limit reached without a feasible solution")
    HighsError code -> pure (Left ("HiGHS: solver error code " <> show code))

-- | Pure deterministic MILP solver entry point (safe because HiGHS is invoked
-- with fixed @random_seed = 0@, single-threaded by default, and no shared
-- mutable global state).
solveMILP :: SolverConfig -> MILPProblem -> Either String MILPSolution
solveMILP cfg prob = unsafePerformIO (solveMILPIO cfg prob)
{-# NOINLINE solveMILP #-}

-- | Incrementally solve for up to @maxK@ distinct solutions over binary
-- variables @cutVars@ using @Highs_addRow@ on a single HiGHS model instance.
solveMILPTopKIO :: SolverConfig -> Int -> [VarId] -> MILPProblem -> IO [MILPSolution]
solveMILPTopKIO cfg maxK cutVars prob = do
  let rawProb = mpRaw prob
      cutVec = VS.fromList [fromIntegral (unVarId v) | v <- cutVars]
  rawSols <- solveHighsMipTopK (toHighsOptions cfg) maxK cutVec rawProb
  pure (map (toMILPSolution rawProb) rawSols)

solveMILPTopK :: SolverConfig -> Int -> [VarId] -> MILPProblem -> [MILPSolution]
solveMILPTopK cfg maxK cutVars prob = unsafePerformIO (solveMILPTopKIO cfg maxK cutVars prob)
{-# NOINLINE solveMILPTopK #-}

varValue :: MILPSolution -> VarId -> Double
varValue sol (VarId i) = msValues sol VS.! i

varBool :: MILPSolution -> VarId -> Bool
varBool sol vid = varValue sol vid >= 0.5

varInt :: MILPSolution -> VarId -> Int
varInt sol vid = round (varValue sol vid)
