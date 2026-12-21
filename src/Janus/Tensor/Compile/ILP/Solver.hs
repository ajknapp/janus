{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Unified, rank-2 phantom-branded, kind-typed monadic MILP DSL and HiGHS
-- solver frontend for @Janus.Tensor@'s ILP graph optimizer.
--
-- Static guarantees:
--
-- 1. Kiselyov rank-2 phantom model branding @s@ prevents variables from one
--    model from entering another model's constraints or querying another
--    model's solution.
-- 2. Kind-typed handles ('BinVar s', 'IntVar s', 'ContVar s') statically
--    restrict binary combinators ('addOneHot', 'addBilinearPairing',
--    'addImplies', 'addMutex', 'withSolvedMILPTopK') to binary variables.
-- 3. 'BinChoice s' and 'OneHot s a' represent fixed constants without
--    allocating dummy HiGHS columns.
-- 4. Finite-coefficient validation rejects @NaN@ \/ @Infinity@ before FFI.
-- 5. 'solveMILPWithLazyCutsIO' verifies zero remaining violated cuts even on
--    the final round, never returning an infeasible solution silently.
module Janus.Tensor.Compile.ILP.Solver
  ( -- * Branded, Kind-Typed Variable Handles & Fixed-Free Choices
    VarKind (..),
    TypedVar,
    unTypedVar,
    BinVar,
    IntVar,
    ContVar,
    BinChoice (..),
    binChoiceExpr,
    binChoiceVal,
    binChoiceVar,
    addBinChoiceCost,
    setBinChoiceHint,
    OneHot (..),
    addOneHot,
    addOneHotHinted,
    addOneHotConstr,
    pickOneHot,
    oneHotBinVars,
    oneHotPairs,
    oneHotExpr,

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
    evalLinExpr,
    (.<=.),
    (.>=.),
    (.==.),
    addLinLe,
    addLinGe,
    addLinEq,
    addLinBounds,
    addBilinearPairing,
    addPartitionBilinear,
    addSOS1Bilinear,
    addImplies,
    addMutex,
    addEpigraphMax,
    addRankEqWhen,

    -- * MILP Builder & Cuts
    MILPProblem (..),
    MILPBuilder,
    Cut (..),
    cutLe,
    cutGe,
    runMILPBuilderWith,
    addBinVar,
    addIntVar,
    addContVar,
    setHint,
    setBinHint,
    addObjCoeff,
    addObjOffset,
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
    solveMILPWithLazyCuts,
    solveMILPWithLazyCutsIO,
    solveMILPIO,
    solveMILP,
    solveMILPTopKIO,
    solveMILPTopK,

    -- * Brand-Safe Solution Queries
    varVal,
    varBool,
    varInt,
  )
where

import Control.Monad (forM_)
import Control.Monad.State.Strict (State, gets, modify', runState)
import Data.Int (Int32)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Maybe (mapMaybe)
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

-- | Kind-typed column handle branded by variable kind @k@ and model tag @s@.
newtype TypedVar (k :: VarKind) s = UnsafeTypedVar {unTypedVar :: Int}
  deriving stock (Eq, Ord, Show)

type role TypedVar nominal nominal

type BinVar s = TypedVar 'VBin s

type IntVar s = TypedVar 'VInt s

type ContVar s = TypedVar 'VCont s

-- | Either a statically fixed boolean or a free binary decision variable
-- (eliminates allocating dummy fixed @[0,0]@ / @[1,1]@ columns in HiGHS).
data BinChoice s
  = BinFixed !Bool
  | BinFree !(BinVar s)
  deriving stock (Eq, Ord, Show)

type role BinChoice nominal

binChoiceExpr :: BinChoice s -> LinExpr s
binChoiceExpr (BinFixed False) = linZero
binChoiceExpr (BinFixed True) = linConst 1.0
binChoiceExpr (BinFree v) = linVar v
{-# INLINE binChoiceExpr #-}

binChoiceVal :: MILPSolution s -> BinChoice s -> Bool
binChoiceVal _ (BinFixed b) = b
binChoiceVal sol (BinFree v) = varBool sol v
{-# INLINE binChoiceVal #-}

binChoiceVar :: BinChoice s -> Maybe (BinVar s)
binChoiceVar (BinFixed _) = Nothing
binChoiceVar (BinFree v) = Just v
{-# INLINE binChoiceVar #-}

addBinChoiceCost :: BinChoice s -> Double -> MILPBuilder s ()
addBinChoiceCost (BinFixed False) _ = pure ()
addBinChoiceCost (BinFixed True) c = addObjOffset c
addBinChoiceCost (BinFree v) c = addObjCoeff v c

setBinChoiceHint :: BinChoice s -> Bool -> MILPBuilder s ()
setBinChoiceHint (BinFixed _) _ = pure ()
setBinChoiceHint (BinFree v) b = setBinHint v b

-- | Typed one-hot discrete choice family (allocates zero HiGHS columns for a
-- singleton candidate).
data OneHot s a
  = OneHotFixed !a
  | OneHotVars ![(a, BinVar s)]
  deriving stock (Eq, Show)

type role OneHot nominal representational

addOneHotHinted :: Int -> [a] -> MILPBuilder s (OneHot s a)
addOneHotHinted _ [] = error "Solver.addOneHotHinted: empty candidate list"
addOneHotHinted _ [single] = pure (OneHotFixed single)
addOneHotHinted hintIdx cands = do
  pairs <-
    sequence
      [ do
          v <- addBinVar 0.0
          setBinHint v (idx == hintIdx)
          pure (c, v)
        | (idx, c) <- zip [0 ..] cands
      ]
  addOneHotConstr (map snd pairs)
  pure (OneHotVars pairs)

addOneHot :: [a] -> MILPBuilder s (OneHot s a)
addOneHot = addOneHotHinted 0

-- | Enforce exact one-hot selection @sum xs == 1@.
addOneHotConstr :: [BinVar s] -> MILPBuilder s ()
addOneHotConstr xs = addLinEq (linSum (map linVar xs)) 1.0

pickOneHot :: MILPSolution s -> OneHot s a -> a
pickOneHot _ (OneHotFixed a) = a
pickOneHot sol (OneHotVars pairs) =
  case [a | (a, v) <- pairs, varBool sol v] of
    (a : _) -> a
    [] -> case pairs of
      ((a, _) : _) -> a
      [] -> error "Solver.pickOneHot: empty OneHotVars"

oneHotBinVars :: OneHot s a -> [BinVar s]
oneHotBinVars (OneHotFixed _) = []
oneHotBinVars (OneHotVars ps) = map snd ps

oneHotPairs :: OneHot s a -> [(a, LinExpr s)]
oneHotPairs (OneHotFixed a) = [(a, linConst 1.0)]
oneHotPairs (OneHotVars ps) = [(a, linVar v) | (a, v) <- ps]

oneHotExpr :: (a -> Double) -> OneHot s a -> LinExpr s
oneHotExpr f (OneHotFixed a) = linConst (f a)
oneHotExpr f (OneHotVars ps) = linSum [linTerm (f a) v | (a, v) <- ps]

--------------------------------------------------------------------------------
-- 2. Affine Linear Expression Algebra (`LinExpr s`)
--------------------------------------------------------------------------------

-- | Affine linear expression @sum_i (c_i * x_i) + leConst@ branded by model
-- tag @s@. Automatically combines duplicate columns and drops exact zeros.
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

linTerm :: Double -> TypedVar k s -> LinExpr s
linTerm c (UnsafeTypedVar vid)
  | c == 0.0 = linZero
  | otherwise = LinExpr (IM.singleton vid c) 0.0
{-# INLINE linTerm #-}

linVar :: TypedVar k s -> LinExpr s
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

evalLinExpr :: MILPSolution s -> LinExpr s -> Double
evalLinExpr sol (LinExpr ts c) =
  IM.foldlWithKey' (\acc vid w -> acc + w * (msValues sol VS.! vid)) c ts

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

-- | A branded linear cut generated during lazy cutting-plane separation.
data Cut s = Cut
  { cutExpr :: !(LinExpr s),
    cutLower :: !Double,
    cutUpper :: !Double
  }
  deriving stock (Eq, Show)

cutLe :: LinExpr s -> Double -> Cut s
cutLe e rhs = Cut e negInf rhs

cutGe :: LinExpr s -> Double -> Cut s
cutGe e rhs = Cut e rhs posInf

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

newtype MILPProblem s = MILPProblem
  { mpRaw :: HighsRawProblem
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

addBinVar :: Double -> MILPBuilder s (BinVar s)
addBinVar objC = UnsafeTypedVar <$> addVarRaw 0.0 1.0 True objC

addIntVar :: Double -> Double -> Double -> MILPBuilder s (IntVar s)
addIntVar lo hi objC = UnsafeTypedVar <$> addVarRaw lo hi True objC

addContVar :: Double -> Double -> Double -> MILPBuilder s (ContVar s)
addContVar lo hi objC = UnsafeTypedVar <$> addVarRaw lo hi False objC

setHint :: TypedVar k s -> Double -> MILPBuilder s ()
setHint (UnsafeTypedVar vid) val = MILPBuilder $
  modify' (\st -> st {bsHints = IM.insert vid val (bsHints st)})

setBinHint :: BinVar s -> Bool -> MILPBuilder s ()
setBinHint v b = setHint v (if b then 1.0 else 0.0)

addObjCoeff :: TypedVar k s -> Double -> MILPBuilder s ()
addObjCoeff (UnsafeTypedVar vid) c
  | c == 0.0 = pure ()
  | otherwise = MILPBuilder $
      modify' (\st -> st {bsObjCoeffs = IM.insertWith (+) vid c (bsObjCoeffs st)})

addObjOffset :: Double -> MILPBuilder s ()
addObjOffset c
  | c == 0.0 = pure ()
  | otherwise = MILPBuilder $
      modify' (\st -> st {bsObjOffset = bsObjOffset st + c})

-- | Add affine linear bounds @lo <= expr <= hi@ (omitting vacuous constant
-- tautologies when all variables are statically fixed via 'BinChoice'/'OneHot').
addLinBounds :: Double -> LinExpr s -> Double -> MILPBuilder s ()
addLinBounds lo (LinExpr ts c) hi = MILPBuilder $ do
  let norm = filter (\(_, v) -> v /= 0.0) (IM.toAscList ts)
      lo' = if lo <= negInf then negInf else lo - c
      hi' = if hi >= posInf then posInf else hi - c
      isVacuous = null norm && lo' <= 1.0e-9 && hi' >= -1.0e-9
  if isVacuous
    then pure ()
    else modify' (\st -> st {bsRevRows = RowSpec norm lo' hi' : bsRevRows st})

addLinLe :: LinExpr s -> Double -> MILPBuilder s ()
addLinLe expr rhs = addLinBounds negInf expr rhs

addLinGe :: LinExpr s -> Double -> MILPBuilder s ()
addLinGe expr rhs = addLinBounds rhs expr posInf

addLinEq :: LinExpr s -> Double -> MILPBuilder s ()
addLinEq expr rhs = addLinBounds rhs expr rhs

addCut :: Cut s -> MILPBuilder s ()
addCut (Cut expr lo hi) = addLinBounds lo expr hi

(.<=.) :: LinExpr s -> LinExpr s -> MILPBuilder s ()
e1 .<=. e2 = addLinLe (e1 .-. e2) 0.0

(.>=.) :: LinExpr s -> LinExpr s -> MILPBuilder s ()
e1 .>=. e2 = addLinGe (e1 .-. e2) 0.0

(.==.) :: LinExpr s -> LinExpr s -> MILPBuilder s ()
e1 .==. e2 = addLinEq (e1 .-. e2) 0.0

infix 4 .<=., .>=., .==.

-- | Exact McCormick linearization of binary product @z == x * y@:
-- @z <= x@, @z <= y@, @z >= x + y - 1@.
addBilinearPairing :: BinVar s -> BinVar s -> BinVar s -> MILPBuilder s ()
addBilinearPairing x y z = do
  linVar z .<=. linVar x
  linVar z .<=. linVar y
  linVar z .>=. (linVar x .+. linVar y .-. linConst 1.0)

-- | Exact continuous linearization of the outer product @w_{i,j} = x_i * y_j@
-- between two partitions of unity (@sum x_i == 1@, @sum y_j == 1@):
-- introduces zero extra binary variables (and zero continuous variables when
-- either family is a singleton).
addPartitionBilinear ::
  [(a, LinExpr s)] ->
  [(b, LinExpr s)] ->
  MILPBuilder s [((a, b), LinExpr s)]
addPartitionBilinear [(a, _)] ys = pure [((a, b), ey) | (b, ey) <- ys]
addPartitionBilinear xs [(b, _)] = pure [((a, b), ex) | (a, ex) <- xs]
addPartitionBilinear xs ys = do
  rows <-
    sequence
      [ sequence
          [ do
              w <- addContVar 0.0 1.0 0.0
              pure ((a, b), linVar w)
            | (b, _) <- ys
          ]
        | (a, _) <- xs
      ]
  forM_ (zip xs rows) $ \((_, ex), row) ->
    linSum (map snd row) .==. ex
  forM_ (zip ys (transposeList rows)) $ \((_, ey), col) ->
    linSum (map snd col) .==. ey
  pure (concat rows)
  where
    transposeList [] = []
    transposeList ([] : _) = []
    transposeList mat = mapMaybe safeHead mat : transposeList (map (drop 1) mat)
    safeHead [] = Nothing
    safeHead (h : _) = Just h

addSOS1Bilinear :: OneHot s a -> OneHot s b -> MILPBuilder s [((a, b), LinExpr s)]
addSOS1Bilinear xs ys = addPartitionBilinear (oneHotPairs xs) (oneHotPairs ys)

-- | Logical implication @a => b@ (@a <= b@).
addImplies :: BinVar s -> BinVar s -> MILPBuilder s ()
addImplies a b = linVar a .<=. linVar b

-- | Mutual exclusion @not (a && b)@ (@a + b <= 1@).
addMutex :: BinVar s -> BinVar s -> MILPBuilder s ()
addMutex a b = addLinLe (linVar a .+. linVar b) 1.0

-- | Epigraph lower bound @t >= e_i@ for every @e_i@ in @exprs@.
addEpigraphMax :: TypedVar k s -> [LinExpr s] -> MILPBuilder s ()
addEpigraphMax t = mapM_ (\e -> linVar t .>=. e)

-- | Gated rank equality: when @flag == 1@, enforces @piA == piB@ using tight
-- big-M bounds @mBA >= piB - piA@ and @mAB >= piA - piB@.
addRankEqWhen :: ContVar s -> ContVar s -> LinExpr s -> Double -> Double -> MILPBuilder s ()
addRankEqWhen piA piB flag mBA mAB = do
  addLinLe (linVar piB .-. linVar piA .+. (mBA *. flag)) mBA
  addLinLe (linVar piA .-. linVar piB .+. (mAB *. flag)) mAB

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

runMILPBuilderWith :: HighsSense -> MILPBuilder s a -> (a, MILPProblem s)
runMILPBuilderWith sense builder =
  let (res, fin) = runState (unMILPBuilder builder) emptyBuildState
   in (res, finalizeState sense fin)

--------------------------------------------------------------------------------
-- 4. Deterministic Solver Configuration & Rank-2 Runners
--------------------------------------------------------------------------------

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
      let opts = toHighsOptions cfg
      rawSol0 <- solveHighsMip opts rawProb
      -- Guard against HiGHS MIP-start presolve/postsolve discrepancy where the
      -- solver reports the reduced-space optimal objective while returning the
      -- unreduced warm-start primal vector.
      rawSol <-
        if not (VS.null (hrpInitSolIndex rawProb))
          && hrsStatus rawSol0 `elem` [HighsOptimal, HighsWorkLimitFeasible, HighsTimeLimitFeasible]
          && VS.length (hrsColValues rawSol0) == VS.length (hrpColCost rawProb)
          then
            let primalObj =
                  hrpOffset rawProb
                    + VS.sum (VS.zipWith (*) (hrpColCost rawProb) (hrsColValues rawSol0))
                claimedObj = hrsObjective rawSol0
             in if abs (primalObj - claimedObj) > 1.0e-3 * (1.0 + abs claimedObj)
                  then
                    solveHighsMip
                      opts
                      rawProb {hrpInitSolIndex = VS.empty, hrpInitSolValue = VS.empty}
                  else pure rawSol0
          else pure rawSol0
      case hrsStatus rawSol of
        HighsOptimal -> pure (Right (toMILPSolution rawProb rawSol))
        HighsWorkLimitFeasible -> pure (Right (toMILPSolution rawProb rawSol))
        HighsTimeLimitFeasible -> pure (Right (toMILPSolution rawProb rawSol))
        HighsInfeasible -> pure (Left "HiGHS: MILP model is infeasible")
        HighsUnbounded -> pure (Left "HiGHS: MILP model is unbounded")
        HighsWorkLimitNoSolution -> pure (Left "HiGHS: work/node limit reached without a feasible solution")
        HighsTimeLimitNoSolution -> pure (Left "HiGHS: time limit reached without a feasible solution")
        HighsError code -> pure (Left ("HiGHS: solver error code " <> show code))

solveMILP :: SolverConfig -> MILPProblem s -> Either String (MILPSolution s)
solveMILP cfg prob = unsafePerformIO (solveMILPIO cfg prob)
{-# NOINLINE solveMILP #-}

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
solveMILPTopKIO :: SolverConfig -> Int -> [BinVar s] -> MILPProblem s -> IO [MILPSolution s]
solveMILPTopKIO cfg maxK cutVars prob = do
  let rawProb = mpRaw prob
  case validateFiniteProblem rawProb of
    Left _ -> pure []
    Right () -> do
      let uniqCutIdx = VS.fromList [fromIntegral i | i <- IS.toAscList (IS.fromList (map unTypedVar cutVars))]
      rawSols <- solveHighsMipTopK (toHighsOptions cfg) maxK uniqCutIdx rawProb
      pure (map (toMILPSolution rawProb) rawSols)

solveMILPTopK :: SolverConfig -> Int -> [BinVar s] -> MILPProblem s -> [MILPSolution s]
solveMILPTopK cfg maxK cutVars prob = unsafePerformIO (solveMILPTopKIO cfg maxK cutVars prob)
{-# NOINLINE solveMILPTopK #-}

withSolvedMILPTopKIO ::
  HighsSense ->
  SolverConfig ->
  Int ->
  (forall s. MILPBuilder s (h s, [BinVar s])) ->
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
  (forall s. MILPBuilder s (h s, [BinVar s])) ->
  (forall s. h s -> MILPSolution s -> r) ->
  [r]
withSolvedMILPTopK sense cfg maxK build decode =
  unsafePerformIO (withSolvedMILPTopKIO sense cfg maxK build decode)
{-# NOINLINE withSolvedMILPTopK #-}

--------------------------------------------------------------------------------
-- 5. Brand-Safe Solution Queries
--------------------------------------------------------------------------------

varVal :: MILPSolution s -> TypedVar k s -> Double
varVal sol (UnsafeTypedVar i) = msValues sol VS.! i
{-# INLINE varVal #-}

varBool :: MILPSolution s -> BinVar s -> Bool
varBool sol v = varVal sol v >= 0.5
{-# INLINE varBool #-}

varInt :: MILPSolution s -> IntVar s -> Int
varInt sol v = round (varVal sol v)
{-# INLINE varInt #-}
