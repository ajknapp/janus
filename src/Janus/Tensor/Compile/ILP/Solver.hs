{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Pure, deterministic, rank-2 phantom-branded monadic MILP builder and HiGHS
-- solver frontend for @Janus.Tensor@'s ILP graph optimizer.
--
-- Uses Oleg Kiselyov's /Lightweight Static Guarantees/ (ST-style rank-2 phantom
-- brand @s@) so 'VarId s' handles created inside a 'MILPBuilder s' can ONLY
-- add constraints to that same model and ONLY query the matching
-- 'MILPSolution s' — eliminating cross-model variable indexing bugs at compile
-- time with zero runtime overhead.
--
-- Also supports exact cutting-plane / lazy-cut separation
-- ('solveMILPWithLazyCuts') for global partition transitivity, and defaults to
-- strictly deterministic termination ('scTimeLimitMs = 0', bounded solely by
-- @scMaxMipNodes@, @scMaxSimplexIters@, single-threaded execution, and seed 0).
module Janus.Tensor.Compile.ILP.Solver
  ( -- * Branded MILP Handles & Builder
    VarId,
    unVarId,
    MILPProblem (..),
    MILPBuilder,
    Cut (..),
    cutLe,
    cutGe,
    cutEq,
    cutBounds,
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
    addCut,

    -- * Deterministic Solver Configuration & Rank-2 Runners
    SolverConfig (..),
    defaultSolverConfig,
    MILPSolution (..),
    withSolvedMILP,
    withSolvedMILPIO,
    withSolvedMILPTopK,
    withSolvedMILPTopKIO,
    solveMILPWithLazyCuts,
    solveMILPWithLazyCutsIO,
    solveMILPIO,
    solveMILP,
    solveMILPTopKIO,
    solveMILPTopK,

    -- * Brand-Safe Solution Queries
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

-- | Opaque column handle branded by phantom model tag @s@.
newtype VarId s = UnsafeVarId {unVarId :: Int}
  deriving stock (Eq, Ord, Show)

type role VarId nominal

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

-- | A branded linear cut generated during lazy cutting-plane separation
-- (e.g., violated triangle transitivity cuts @s_uw <= s_uv + s_vw@).
data Cut s = Cut
  { cutTerms :: ![(VarId s, Double)],
    cutLower :: !Double,
    cutUpper :: !Double
  }
  deriving stock (Eq, Show)

cutBounds :: Double -> [(VarId s, Double)] -> Double -> Cut s
cutBounds lo terms hi = Cut terms lo hi

cutLe :: [(VarId s, Double)] -> Double -> Cut s
cutLe terms rhs = Cut terms negInf rhs

cutGe :: [(VarId s, Double)] -> Double -> Cut s
cutGe terms rhs = Cut terms rhs posInf

cutEq :: [(VarId s, Double)] -> Double -> Cut s
cutEq terms rhs = Cut terms rhs rhs

data BuildState s = BuildState
  { bsNextVar :: !Int,
    bsRevVars :: ![VarSpec],
    bsObjCoeffs :: !(IM.IntMap Double),
    bsObjOffset :: !Double,
    bsRevRows :: ![RowSpec],
    bsHints :: !(IM.IntMap Double)
  }

newtype MILPBuilder s a = MILPBuilder {unMILPBuilder :: State (BuildState s) a}
  deriving newtype (Functor, Applicative, Monad)

data MILPProblem s = MILPProblem
  { mpSense :: !HighsSense,
    mpRaw :: !HighsRawProblem
  }
  deriving stock (Eq, Show)

type role MILPProblem nominal

posInf :: Double
posInf = 1.0e30

negInf :: Double
negInf = -1.0e30

addVarRaw :: Double -> Double -> Bool -> Double -> MILPBuilder s (VarId s)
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
  pure (UnsafeVarId vid)

addBinaryVar :: Double -> MILPBuilder s (VarId s)
addBinaryVar = addVarRaw 0.0 1.0 True

addIntVar :: Double -> Double -> Double -> MILPBuilder s (VarId s)
addIntVar lo hi = addVarRaw lo hi True

addContVar :: Double -> Double -> Double -> MILPBuilder s (VarId s)
addContVar lo hi = addVarRaw lo hi False

-- | Supply an optional primal warm-start hint for a variable (passed to HiGHS
-- via @Highs_setSparseSolution@).
setVarHint :: VarId s -> Double -> MILPBuilder s ()
setVarHint (UnsafeVarId vid) val = MILPBuilder $
  modify' (\st -> st {bsHints = IM.insert vid val (bsHints st)})

addObjCoeff :: VarId s -> Double -> MILPBuilder s ()
addObjCoeff (UnsafeVarId vid) c
  | c == 0.0 = pure ()
  | otherwise = MILPBuilder $
      modify' (\st -> st {bsObjCoeffs = IM.insertWith (+) vid c (bsObjCoeffs st)})

setObjOffset :: Double -> MILPBuilder s ()
setObjOffset off = MILPBuilder $
  modify' (\st -> st {bsObjOffset = off})

-- | Combine duplicate column indices in a linear row and drop exact zeros.
normalizeTerms :: [(VarId s, Double)] -> [(Int, Double)]
normalizeTerms terms =
  filter (\(_, v) -> v /= 0.0) $
    IM.toAscList $
      foldl' (\m (UnsafeVarId k, v) -> IM.insertWith (+) k v m) IM.empty terms

addRowBounds :: Double -> [(VarId s, Double)] -> Double -> MILPBuilder s ()
addRowBounds lo terms hi = MILPBuilder $ do
  let norm = normalizeTerms terms
  modify' (\st -> st {bsRevRows = RowSpec norm lo hi : bsRevRows st})

-- | Add linear inequality @sum (c_i * x_i) <= rhs@.
addRowLe :: [(VarId s, Double)] -> Double -> MILPBuilder s ()
addRowLe terms rhs = addRowBounds negInf terms rhs

-- | Add linear inequality @sum (c_i * x_i) >= rhs@.
addRowGe :: [(VarId s, Double)] -> Double -> MILPBuilder s ()
addRowGe terms rhs = addRowBounds rhs terms posInf

-- | Add linear equality @sum (c_i * x_i) == rhs@.
addRowEq :: [(VarId s, Double)] -> Double -> MILPBuilder s ()
addRowEq terms rhs = addRowBounds rhs terms rhs

addCut :: Cut s -> MILPBuilder s ()
addCut (Cut terms lo hi) = addRowBounds lo terms hi

finalizeState :: HighsSense -> BuildState s -> MILPProblem s
finalizeState sense fin =
  let nCol = bsNextVar fin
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
   in MILPProblem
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

emptyBuildState :: BuildState s
emptyBuildState =
  BuildState
    { bsNextVar = 0,
      bsRevVars = [],
      bsObjCoeffs = IM.empty,
      bsObjOffset = 0.0,
      bsRevRows = [],
      bsHints = IM.empty
    }

-- | Compile a 'MILPBuilder' into both its returned handle structure and a CSR
-- 'MILPProblem' branded by the same phantom @s@.
runMILPBuilderWith :: HighsSense -> MILPBuilder s a -> (a, MILPProblem s)
runMILPBuilderWith sense builder =
  let (res, fin) = runState (unMILPBuilder builder) emptyBuildState
   in (res, finalizeState sense fin)

-- | Compile a 'MILPBuilder' into a CSR 'MILPProblem' ready for HiGHS.
runMILPBuilder :: HighsSense -> MILPBuilder s a -> MILPProblem s
runMILPBuilder sense = snd . runMILPBuilderWith sense

data SolverConfig = SolverConfig
  { -- | Wall-clock time limit (ms). @0@ disables wall-clock cutoffs so solver
    -- termination depends strictly on deterministic node\/iteration limits.
    scTimeLimitMs :: !Int,
    scMipRelGap :: !Double,
    scMaxMipNodes :: !(Maybe Int),
    scMaxSimplexIters :: !(Maybe Int),
    scThreads :: !Int,
    scQuiet :: !Bool
  }
  deriving stock (Eq, Ord, Show)

-- | Strictly deterministic default HiGHS configuration (@scTimeLimitMs = 0@,
-- single-threaded, deterministic node & simplex iteration budgets).
defaultSolverConfig :: SolverConfig
defaultSolverConfig =
  SolverConfig
    { scTimeLimitMs = 0,
      scMipRelGap = 1.0e-3,
      scMaxMipNodes = Just 2000,
      scMaxSimplexIters = Just 100000,
      scThreads = 1,
      scQuiet = True
    }

data MILPSolution s = MILPSolution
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

type role MILPSolution nominal

-- | Deterministic mathematical solution equality (ignoring wall-clock 'msSolveTimeMs').
instance Eq (MILPSolution s) where
  a == b =
    msStatus a == msStatus b
      && msObjective a == msObjective b
      && msNumCols a == msNumCols b
      && msNumRows a == msNumRows b
      && msValues a == msValues b

toMILPSolution :: HighsRawProblem -> HighsRawSolution -> MILPSolution s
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

solveMILPIO :: SolverConfig -> MILPProblem s -> IO (Either String (MILPSolution s))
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
-- with fixed @random_seed = 0@, single-threaded by default, deterministic work
-- caps, and no shared mutable global state).
solveMILP :: SolverConfig -> MILPProblem s -> Either String (MILPSolution s)
solveMILP cfg prob = unsafePerformIO (solveMILPIO cfg prob)
{-# NOINLINE solveMILP #-}

-- | Rank-2 scoped MILP builder + solver: 'VarId s' handles cannot escape and
-- can only query the 'MILPSolution s' produced by this solve.
withSolvedMILPIO ::
  HighsSense ->
  SolverConfig ->
  (forall s. MILPBuilder s (h s)) ->
  (forall s. h s -> MILPSolution s -> r) ->
  IO (Either String r)
withSolvedMILPIO sense cfg build decode =
  let (handles, prob) = runMILPBuilderWith sense build
   in fmap (decode handles) <$> solveMILPIO cfg prob

withSolvedMILP ::
  HighsSense ->
  SolverConfig ->
  (forall s. MILPBuilder s (h s)) ->
  (forall s. h s -> MILPSolution s -> r) ->
  Either String r
withSolvedMILP sense cfg build decode = unsafePerformIO (withSolvedMILPIO sense cfg build decode)
{-# NOINLINE withSolvedMILP #-}

-- | Exact cutting-plane / lazy-cut separation loop (used e.g. for exact
-- partition transitivity cuts @s_uw <= s_uv + s_vw@ on large domain groups).
-- Repeatedly solves the MILP, invokes @separate handles sol@ to find any
-- violated inequalities, adds ONLY the violated cuts, and re-solves up to
-- @maxRounds@ times until zero violations remain.
solveMILPWithLazyCutsIO ::
  HighsSense ->
  SolverConfig ->
  Int ->
  (forall s. MILPBuilder s (h s)) ->
  (forall s. h s -> MILPSolution s -> [Cut s]) ->
  (forall s. h s -> MILPSolution s -> r) ->
  IO (Either String r)
solveMILPWithLazyCutsIO sense cfg maxRounds build separate decode =
  let (handles, st0) = runState (unMILPBuilder build) emptyBuildState
      go !roundIdx !accTimeMs !st = do
        let prob = finalizeState sense st
        eSol <- solveMILPIO cfg prob
        case eSol of
          Left err -> pure (Left err)
          Right sol ->
            let !totTimeMs = accTimeMs + msSolveTimeMs sol
                solAcc = sol {msSolveTimeMs = totTimeMs}
             in if roundIdx >= maxRounds
                  then pure (Right (decode handles solAcc))
                  else case separate handles solAcc of
                    [] -> pure (Right (decode handles solAcc))
                    cuts ->
                      let (_, st') = runState (unMILPBuilder (mapM_ addCut cuts)) st
                       in go (roundIdx + 1) totTimeMs st'
   in go 0 0.0 st0

solveMILPWithLazyCuts ::
  HighsSense ->
  SolverConfig ->
  Int ->
  (forall s. MILPBuilder s (h s)) ->
  (forall s. h s -> MILPSolution s -> [Cut s]) ->
  (forall s. h s -> MILPSolution s -> r) ->
  Either String r
solveMILPWithLazyCuts sense cfg maxRounds build separate decode =
  unsafePerformIO (solveMILPWithLazyCutsIO sense cfg maxRounds build separate decode)
{-# NOINLINE solveMILPWithLazyCuts #-}

-- | Incrementally solve for up to @maxK@ distinct solutions over binary
-- variables @cutVars@ using @Highs_addRow@ on a single HiGHS model instance.
solveMILPTopKIO :: SolverConfig -> Int -> [VarId s] -> MILPProblem s -> IO [MILPSolution s]
solveMILPTopKIO cfg maxK cutVars prob = do
  let rawProb = mpRaw prob
      cutVec = VS.fromList [fromIntegral (unVarId v) | v <- cutVars]
  rawSols <- solveHighsMipTopK (toHighsOptions cfg) maxK cutVec rawProb
  pure (map (toMILPSolution rawProb) rawSols)

solveMILPTopK :: SolverConfig -> Int -> [VarId s] -> MILPProblem s -> [MILPSolution s]
solveMILPTopK cfg maxK cutVars prob = unsafePerformIO (solveMILPTopKIO cfg maxK cutVars prob)
{-# NOINLINE solveMILPTopK #-}

withSolvedMILPTopKIO ::
  HighsSense ->
  SolverConfig ->
  Int ->
  (forall s. MILPBuilder s (h s, [VarId s])) ->
  (forall s. h s -> MILPSolution s -> r) ->
  IO [r]
withSolvedMILPTopKIO sense cfg maxK build decode = do
  let ((handles, cutVars), prob) = runMILPBuilderWith sense build
  sols <- solveMILPTopKIO cfg maxK cutVars prob
  pure (map (decode handles) sols)

withSolvedMILPTopK ::
  HighsSense ->
  SolverConfig ->
  Int ->
  (forall s. MILPBuilder s (h s, [VarId s])) ->
  (forall s. h s -> MILPSolution s -> r) ->
  [r]
withSolvedMILPTopK sense cfg maxK build decode =
  unsafePerformIO (withSolvedMILPTopKIO sense cfg maxK build decode)
{-# NOINLINE withSolvedMILPTopK #-}

varValue :: MILPSolution s -> VarId s -> Double
varValue sol (UnsafeVarId i) = msValues sol VS.! i
{-# INLINE varValue #-}

varBool :: MILPSolution s -> VarId s -> Bool
varBool sol vid = varValue sol vid >= 0.5
{-# INLINE varBool #-}

varInt :: MILPSolution s -> VarId s -> Int
varInt sol vid = round (varValue sol vid)
{-# INLINE varInt #-}
