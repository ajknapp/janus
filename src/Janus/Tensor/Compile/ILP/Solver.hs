{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Pure, deterministic, rank-2 phantom-branded monadic MILP builder,
-- kind-typed variable handles, affine linear expression DSL, and HiGHS solver
-- frontend for @Janus.Tensor@'s ILP graph optimizer.
--
-- Static guarantees:
--
-- 1. Kiselyov rank-2 phantom model branding @s@ prevents variables from one
--    model from entering another model's constraints or querying another
--    model's solution.
-- 2. Kind-typed handles ('BinVar s', 'IntVar s', 'ContVar s') statically
--    restrict binary combinators ('addOneHot', 'addBilinearPairing',
--    'addImplies', 'addMutex', 'withSolvedMILPTopKBin') to binary variables.
-- 3. Finite-coefficient validation rejects @NaN@ / @Infinity@ before FFI.
-- 4. 'solveMILPWithLazyCutsIO' verifies zero remaining violated cuts even on
--    the final round, never returning an infeasible solution silently.
module Janus.Tensor.Compile.ILP.Solver
  ( -- * Branded & Kind-Typed MILP Handles
    VarKind (..),
    TypedVar,
    BinVar,
    IntVar,
    ContVar,
    VarId,
    unVarId,
    IsVar (..),
    toVarId,

    -- * Affine Linear Expression Algebra & Combinators
    LinExpr (..),
    linZero,
    linConst,
    linTerm,
    linVar,
    linSum,
    (.+.),
    (.-.),
    (*.),
    (.<=.),
    (.>=.),
    (.==.),
    addLinLe,
    addLinGe,
    addLinEq,
    addLinBounds,
    addOneHot,
    addBilinearPairing,
    addImplies,
    addMutex,
    addEpigraphMax,

    -- * MILP Builder & Cuts
    MILPProblem (..),
    MILPBuilder,
    Cut (..),
    cutLe,
    cutGe,
    runMILPBuilderWith,
    addBinaryVar,
    addIntVar,
    addContVar,
    addBinVar,
    addIntVarT,
    addContVarT,
    setVarHint,
    setBinHint,
    setTypedHint,
    addObjCoeff,
    addRowLe,
    addRowGe,
    addRowEq,
    addRowBounds,
    addCut,
    posInf,
    negInf,

    -- * Deterministic Solver Configuration & Rank-2 Runners
    SolverConfig (..),
    defaultSolverConfig,
    MILPSolution (..),
    withSolvedMILP,
    withSolvedMILPIO,
    withSolvedMILPTopK,
    withSolvedMILPTopKIO,
    withSolvedMILPTopKBin,
    withSolvedMILPTopKBinIO,
    solveMILPWithLazyCuts,
    solveMILPWithLazyCutsIO,
    solveMILPIO,
    solveMILP,
    solveMILPTopKIO,
    solveMILPTopK,

    -- * Brand-Safe Solution Queries
    varValue,
    varBool,
    varValueT,
    varBoolT,
    varIntT,
  )
where

import Control.Monad.State.Strict (State, gets, modify', runState)
import Data.Int (Int32)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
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

--------------------------------------------------------------------------------
-- 1. Branded & Kind-Typed Variable Handles
--------------------------------------------------------------------------------

-- | Domain kind of an MILP decision variable.
data VarKind = VBin | VInt | VCont
  deriving stock (Eq, Ord, Show)

-- | Opaque column handle branded by phantom model tag @s@.
newtype VarId s = UnsafeVarId {unVarId :: Int}
  deriving stock (Eq, Ord, Show)

type role VarId nominal

-- | Kind-typed column handle branded by variable kind @k@ and model tag @s@.
newtype TypedVar (k :: VarKind) s = UnsafeTypedVar {unTypedVar :: Int}
  deriving stock (Eq, Ord, Show)

type role TypedVar nominal nominal

type BinVar s = TypedVar 'VBin s

type IntVar s = TypedVar 'VInt s

type ContVar s = TypedVar 'VCont s

-- | Erase the 'VarKind' phantom tag when interoperating with untyped APIs.
toVarId :: TypedVar k s -> VarId s
toVarId (UnsafeTypedVar i) = UnsafeVarId i
{-# INLINE toVarId #-}

-- | Polymorphic projection from either 'VarId' or 'TypedVar k' to 'VarId'.
class IsVar v where
  varIdOf :: v s -> VarId s

instance IsVar VarId where
  varIdOf = id
  {-# INLINE varIdOf #-}

instance IsVar (TypedVar k) where
  varIdOf = toVarId
  {-# INLINE varIdOf #-}

--------------------------------------------------------------------------------
-- 2. Affine Linear Expression Algebra (`LinExpr s`)
--------------------------------------------------------------------------------

-- | Affine linear expression @sum_i (c_i * x_i) + leConst@ branded by model
-- tag @s@. Forms a vector space over @Double@ extended by constant offsets,
-- automatically combining duplicate columns and dropping exact zeros.
data LinExpr s = LinExpr
  { leTerms :: !(IM.IntMap Double),
    leConst :: !Double
  }
  deriving stock (Eq, Show)

type role LinExpr nominal

linZero :: LinExpr s
linZero = LinExpr IM.empty 0.0
{-# INLINE linZero #-}

linConst :: Double -> LinExpr s
linConst c = LinExpr IM.empty c
{-# INLINE linConst #-}

linTerm :: (IsVar v) => Double -> v s -> LinExpr s
linTerm c v
  | c == 0.0 = linZero
  | otherwise = LinExpr (IM.singleton (unVarId (varIdOf v)) c) 0.0
{-# INLINE linTerm #-}

linVar :: (IsVar v) => v s -> LinExpr s
linVar = linTerm 1.0
{-# INLINE linVar #-}

(.+.) :: LinExpr s -> LinExpr s -> LinExpr s
LinExpr t1 c1 .+. LinExpr t2 c2 =
  LinExpr (IM.filter (/= 0.0) (IM.unionWith (+) t1 t2)) (c1 + c2)
{-# INLINE (.+.) #-}

(.-.) :: LinExpr s -> LinExpr s -> LinExpr s
e1 .-. e2 = e1 .+. ((-1.0) *. e2)
{-# INLINE (.-.) #-}

(*.) :: Double -> LinExpr s -> LinExpr s
s *. LinExpr ts c
  | s == 0.0 = linZero
  | s == 1.0 = LinExpr ts c
  | otherwise = LinExpr (IM.map (* s) ts) (s * c)
{-# INLINE (*.) #-}

infixl 6 .+., .-.

infixl 7 *.

linSum :: [LinExpr s] -> LinExpr s
linSum = foldl' (.+.) linZero

--------------------------------------------------------------------------------
-- 3. MILP Builder & Algebraic Constraint Combinators
--------------------------------------------------------------------------------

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

cutLe :: [(VarId s, Double)] -> Double -> Cut s
cutLe terms rhs = Cut terms negInf rhs

cutGe :: [(VarId s, Double)] -> Double -> Cut s
cutGe terms rhs = Cut terms rhs posInf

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
  { mpRaw :: !HighsRawProblem
  }
  deriving stock (Eq, Show)

type role MILPProblem nominal

posInf :: Double
posInf = 1.0e30

negInf :: Double
negInf = -1.0e30

addVarRaw :: Double -> Double -> Bool -> Double -> MILPBuilder s Int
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
  pure vid

addBinaryVar :: Double -> MILPBuilder s (VarId s)
addBinaryVar objC = UnsafeVarId <$> addVarRaw 0.0 1.0 True objC

addIntVar :: Double -> Double -> Double -> MILPBuilder s (VarId s)
addIntVar lo hi objC = UnsafeVarId <$> addVarRaw lo hi True objC

addContVar :: Double -> Double -> Double -> MILPBuilder s (VarId s)
addContVar lo hi objC = UnsafeVarId <$> addVarRaw lo hi False objC

addBinVar :: Double -> MILPBuilder s (BinVar s)
addBinVar objC = UnsafeTypedVar <$> addVarRaw 0.0 1.0 True objC

addIntVarT :: Double -> Double -> Double -> MILPBuilder s (IntVar s)
addIntVarT lo hi objC = UnsafeTypedVar <$> addVarRaw lo hi True objC

addContVarT :: Double -> Double -> Double -> MILPBuilder s (ContVar s)
addContVarT lo hi objC = UnsafeTypedVar <$> addVarRaw lo hi False objC

-- | Supply an optional primal warm-start hint for a variable (passed to HiGHS
-- via @Highs_setSparseSolution@).
setVarHint :: VarId s -> Double -> MILPBuilder s ()
setVarHint (UnsafeVarId vid) val = MILPBuilder $
  modify' (\st -> st {bsHints = IM.insert vid val (bsHints st)})

setBinHint :: BinVar s -> Bool -> MILPBuilder s ()
setBinHint v b = setVarHint (toVarId v) (if b then 1.0 else 0.0)

setTypedHint :: TypedVar k s -> Double -> MILPBuilder s ()
setTypedHint v = setVarHint (toVarId v)

addObjCoeff :: (IsVar v) => v s -> Double -> MILPBuilder s ()
addObjCoeff v c
  | c == 0.0 = pure ()
  | otherwise =
      let UnsafeVarId vid = varIdOf v
       in MILPBuilder $
            modify' (\st -> st {bsObjCoeffs = IM.insertWith (+) vid c (bsObjCoeffs st)})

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

-- | Add affine linear bounds @lo <= expr <= hi@.
addLinBounds :: Double -> LinExpr s -> Double -> MILPBuilder s ()
addLinBounds lo (LinExpr ts c) hi = MILPBuilder $ do
  let norm = filter (\(_, v) -> v /= 0.0) (IM.toAscList ts)
      lo' = if lo <= negInf then negInf else lo - c
      hi' = if hi >= posInf then posInf else hi - c
  modify' (\st -> st {bsRevRows = RowSpec norm lo' hi' : bsRevRows st})

addLinLe :: LinExpr s -> Double -> MILPBuilder s ()
addLinLe expr rhs = addLinBounds negInf expr rhs

addLinGe :: LinExpr s -> Double -> MILPBuilder s ()
addLinGe expr rhs = addLinBounds rhs expr posInf

addLinEq :: LinExpr s -> Double -> MILPBuilder s ()
addLinEq expr rhs = addLinBounds rhs expr rhs

(.<=.) :: LinExpr s -> LinExpr s -> MILPBuilder s ()
e1 .<=. e2 = addLinLe (e1 .-. e2) 0.0

(.>=.) :: LinExpr s -> LinExpr s -> MILPBuilder s ()
e1 .>=. e2 = addLinGe (e1 .-. e2) 0.0

(.==.) :: LinExpr s -> LinExpr s -> MILPBuilder s ()
e1 .==. e2 = addLinEq (e1 .-. e2) 0.0

infix 4 .<=., .>=., .==.

-- | Enforce exact one-hot selection @sum xs == 1@.
addOneHot :: [BinVar s] -> MILPBuilder s ()
addOneHot xs = addLinEq (linSum (map linVar xs)) 1.0

-- | Exact McCormick linearization of binary product @z == x * y@:
-- @z <= x@, @z <= y@, @z >= x + y - 1@.
addBilinearPairing :: BinVar s -> BinVar s -> BinVar s -> MILPBuilder s ()
addBilinearPairing x y z = do
  linVar z .<=. linVar x
  linVar z .<=. linVar y
  linVar z .>=. (linVar x .+. linVar y .-. linConst 1.0)

-- | Logical implication @a => b@ (@a <= b@).
addImplies :: BinVar s -> BinVar s -> MILPBuilder s ()
addImplies a b = linVar a .<=. linVar b

-- | Mutual exclusion @not (a && b)@ (@a + b <= 1@).
addMutex :: BinVar s -> BinVar s -> MILPBuilder s ()
addMutex a b = addLinLe (linVar a .+. linVar b) 1.0

-- | Epigraph lower bound @t >= e_i@ for every @e_i@ in @exprs@.
addEpigraphMax :: (IsVar v) => v s -> [LinExpr s] -> MILPBuilder s ()
addEpigraphMax t = mapM_ (\e -> linVar t .>=. e)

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
        { mpRaw =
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

-- | Validate that every floating-point coefficient, bound, and warm-start
-- value in a 'HighsRawProblem' is finite (neither @NaN@ nor @Infinity@)
-- before crossing the FFI boundary.
validateFiniteProblem :: HighsRawProblem -> Either String ()
validateFiniteProblem p
  | notFinite (hrpOffset p) = Left "HiGHS: non-finite objective offset"
  | VS.any notFinite (hrpColCost p) = Left "HiGHS: non-finite objective coefficient"
  | VS.any notFinite (hrpColLower p) = Left "HiGHS: non-finite column lower bound"
  | VS.any notFinite (hrpColUpper p) = Left "HiGHS: non-finite column upper bound"
  | VS.any notFinite (hrpRowLower p) = Left "HiGHS: non-finite row lower bound"
  | VS.any notFinite (hrpRowUpper p) = Left "HiGHS: non-finite row upper bound"
  | VS.any notFinite (hrpNzValue p) = Left "HiGHS: non-finite constraint matrix coefficient"
  | VS.any notFinite (hrpInitSolValue p) = Left "HiGHS: non-finite warm-start hint value"
  | otherwise = Right ()
  where
    notFinite x = isNaN x || isInfinite x

-- | Compile a 'MILPBuilder' into both its returned handle structure and a CSR
-- 'MILPProblem' branded by the same phantom @s@.
runMILPBuilderWith :: HighsSense -> MILPBuilder s a -> (a, MILPProblem s)
runMILPBuilderWith sense builder =
  let (res, fin) = runState (unMILPBuilder builder) emptyBuildState
   in (res, finalizeState sense fin)

--------------------------------------------------------------------------------
-- 4. Deterministic Solver Configuration & Rank-2 Runners
--------------------------------------------------------------------------------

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
  case validateFiniteProblem rawProb of
    Left err -> pure (Left err)
    Right () -> do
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

-- | Rank-2 scoped MILP builder + solver: 'VarId s' / 'TypedVar k s' handles
-- cannot escape and can only query the 'MILPSolution s' produced by this solve.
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
-- @maxRounds@ times. If violations still remain at @roundIdx >= maxRounds@,
-- fails cleanly with @Left@ instead of returning an infeasible solution.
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
             in case separate handles solAcc of
                  [] -> pure (Right (decode handles solAcc))
                  cuts
                    | roundIdx >= maxRounds ->
                        pure
                          ( Left
                              ( "HiGHS: lazy-cut round limit ("
                                  <> show maxRounds
                                  <> ") exceeded with "
                                  <> show (length cuts)
                                  <> " violated constraints"
                              )
                          )
                    | otherwise ->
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
-- Deduplicates @cutVars@ and filters to verified binary @[0, 1]@ integer
-- columns so duplicate CSR columns or non-binary cuts can never corrupt HiGHS.
solveMILPTopKIO :: SolverConfig -> Int -> [VarId s] -> MILPProblem s -> IO [MILPSolution s]
solveMILPTopKIO cfg maxK cutVars prob = do
  let rawProb = mpRaw prob
  case validateFiniteProblem rawProb of
    Left _ -> pure []
    Right () -> do
      let nCol = hrpNumCol rawProb
          isBinCol i =
            i >= 0
              && i < nCol
              && hrpIntegrality rawProb VS.! i == 1
              && hrpColLower rawProb VS.! i >= 0.0
              && hrpColUpper rawProb VS.! i <= 1.0
          uniqBinCuts =
            [ fromIntegral i
              | i <- IS.toAscList (IS.fromList (map unVarId cutVars)),
                isBinCol i
            ]
          cutVec = VS.fromList uniqBinCuts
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

-- | Type-safe Top-K runner statically restricting no-good cut variables to
-- 'BinVar s'.
withSolvedMILPTopKBinIO ::
  HighsSense ->
  SolverConfig ->
  Int ->
  (forall s. MILPBuilder s (h s, [BinVar s])) ->
  (forall s. h s -> MILPSolution s -> r) ->
  IO [r]
withSolvedMILPTopKBinIO sense cfg maxK build decode =
  withSolvedMILPTopKIO sense cfg maxK (fmap (\(h, vs) -> (h, map toVarId vs)) build) decode

withSolvedMILPTopKBin ::
  HighsSense ->
  SolverConfig ->
  Int ->
  (forall s. MILPBuilder s (h s, [BinVar s])) ->
  (forall s. h s -> MILPSolution s -> r) ->
  [r]
withSolvedMILPTopKBin sense cfg maxK build decode =
  unsafePerformIO (withSolvedMILPTopKBinIO sense cfg maxK build decode)
{-# NOINLINE withSolvedMILPTopKBin #-}

--------------------------------------------------------------------------------
-- 5. Brand-Safe Solution Queries
--------------------------------------------------------------------------------

varValue :: MILPSolution s -> VarId s -> Double
varValue sol (UnsafeVarId i) = msValues sol VS.! i
{-# INLINE varValue #-}

varBool :: MILPSolution s -> VarId s -> Bool
varBool sol vid = varValue sol vid >= 0.5
{-# INLINE varBool #-}

varValueT :: MILPSolution s -> TypedVar k s -> Double
varValueT sol v = varValue sol (toVarId v)
{-# INLINE varValueT #-}

varBoolT :: MILPSolution s -> BinVar s -> Bool
varBoolT sol v = varBool sol (toVarId v)
{-# INLINE varBoolT #-}

varIntT :: MILPSolution s -> IntVar s -> Int
varIntT sol v = round (varValue sol (toVarId v))
{-# INLINE varIntT #-}
