{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | 2D Finite-Element Truss Structural Analysis & Minimum-Compliance Sizing
-- Optimization in @Janus.Tensor@.
--
-- Showcases parallel commutative-monoid matrix assembly ('AccumM' /
-- 'parForAccum'), exact SPD linear solving ('choleskySolve'), and reverse-mode
-- adjoint compliance sensitivity through 'choleskySolve':
--
-- * Classic 10-bar planar cantilever bridge truss (6 nodes: 2 wall-pinned
--   supports + 4 free nodes = @8@ free displacement DOFs).
-- * Global stiffness matrix @K(a) = sum_{e=0}^9 (E * a_e / L_e) * b_e b_e^T@
--   assembled in parallel over all bars via 'runAccumAdd' + 'parForAccum'.
-- * Static equilibrium @K(a) u = f@ solved via 'choleskySolve'.
-- * Compliance @c(a) = f^T u(a)@ differentiated via reverse-mode 'grad'
--   (automatically recovering the analytical strain-energy sensitivity
--   @dc/da_e = -(E / L_e) (b_e^T u)^2@!).
-- * Volume-constrained Optimality Criteria / projected gradient sizing
--   optimizes bar cross-sectional areas @a_e@ to minimize tip deflection and
--   compliance while preserving exact total material volume @sum_e a_e L_e = V@.
module Janus.Examples.ElasticTruss
  ( NBars,
    NFreeDofs,
    TrussConfig (..),
    defaultTrussConfig,
    TrussResult (..),
    assembleStiffness,
    trussCompliance,
    trussSolveAndResidual,
    runElasticTruss,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Examples.Common.Tensor (maxE, runIterateWithCtx)
import Janus.Tensor
  ( Expr,
    IxExpr (IxOrd, IxPair),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    MatrixTab,
    Sum (..),
    Tab,
    VectorTab,
    accumWrite,
    choleskySolve,
    concatTab,
    dot,
    emptyDimEnv,
    forIx,
    forST_,
    ixOrd,
    lit,
    matvec,
    newTRef,
    parForAccum,
    quotT,
    readTRef,
    remT,
    reshapeTab,
    runAccumAdd,
    runTensorSTScalar,
    select,
    sliceTab,
    sumIx,
    tabFromList,
    writeTRef,
    (!),
    (.==),
    (.>),
  )
import Janus.Tensor.AD (valueAndGrad)
import System.FilePath ((</>))
import Text.Printf (printf)

type NBars = 10

type NFreeDofs = 8

type BarIx = IxFin NBars

type DofIx = IxFin NFreeDofs

data TrussConfig = TrussConfig
  { tcYoungModulus :: !Double,
    tcTotalVolume :: !Double,
    tcMinArea :: !Double,
    tcSteps :: !Int
  }
  deriving (Eq, Show)

defaultTrussConfig :: TrussConfig
defaultTrussConfig =
  TrussConfig
    { tcYoungModulus = 100.0,
      tcTotalVolume = 12.0,
      tcMinArea = 0.08,
      tcSteps = 30
    }

data TrussResult = TrussResult
  { trInitialCompliance :: !Double,
    trFinalCompliance :: !Double,
    trEquilibriumResidual :: !Double,
    trVolumeErr :: !Double,
    trAdGradErr :: !Double,
    trFinalAreas :: !(VS.Vector Double),
    trFinalDisplacements :: !(VS.Vector Double),
    trComplianceTrace :: ![(Int, Double)]
  }
  deriving (Eq, Show)

-- | Classic 10-bar cantilever truss geometry:
-- Nodes:
--   0: (0, 1) fixed wall top
--   1: (0, 0) fixed wall bottom
--   2: (1, 1) free DOFs (0, 1)
--   3: (1, 0) free DOFs (2, 3)
--   4: (2, 1) free DOFs (4, 5)
--   5: (2, 0) free DOFs (6, 7)
-- Downward point loads at bottom nodes 3 (DOF 3) and 5 (DOF 7).
trussGeometry :: ([(Double, Double)], [(Int, Int)], VS.Vector Double, VS.Vector Double, VS.Vector Double)
trussGeometry =
  let nodes = [(0.0, 1.0), (0.0, 0.0), (1.0, 1.0), (1.0, 0.0), (2.0, 1.0), (2.0, 0.0)]
      bars =
        [ (0, 2), -- 0: top left chord
          (2, 4), -- 1: top right chord
          (1, 3), -- 2: bottom left chord
          (3, 5), -- 3: bottom right chord
          (2, 3), -- 4: middle vertical
          (4, 5), -- 5: tip vertical
          (0, 3), -- 6: left diagonal \
          (1, 2), -- 7: left diagonal /
          (2, 5), -- 8: right diagonal \
          (3, 4)  -- 9: right diagonal /
        ]
      dofOf nodeIdx
        | nodeIdx < 2 = (-1, -1)
        | otherwise = (2 * (nodeIdx - 2), 2 * (nodeIdx - 2) + 1)
      -- Element strain-displacement vectors B[e, d] (10 x 8) and bar lengths L[e] (10)
      barInfo =
        [ let (x1, y1) = nodes !! n1
              (x2, y2) = nodes !! n2
              dx = x2 - x1
              dy = y2 - y1
              len = sqrt (dx * dx + dy * dy)
              cx = dx / len
              cy = dy / len
              (u1, v1) = dofOf n1
              (u2, v2) = dofOf n2
              bRow =
                [ if d == u1
                    then -cx
                    else
                      if d == v1
                        then -cy
                        else
                          if d == u2
                            then cx
                            else if d == v2 then cy else 0.0
                  | d <- [0 .. 7]
                ]
           in (len, bRow)
          | (n1, n2) <- bars
        ]
      lengths = VS.fromList (map fst barInfo)
      bMat = VS.fromList (concatMap snd barInfo)
      -- Downward forces at node 3 (DOF 3: -0.5) and tip node 5 (DOF 7: -1.0)
      forces = VS.fromList [0.0, 0.0, 0.0, -0.5, 0.0, 0.0, 0.0, -1.0]
   in (nodes, bars, lengths, bMat, forces)

-- | Assemble global 8x8 SPD stiffness matrix @K(a) = sum_e (E * a_e / L_e) b_e b_e^T@
-- using parallel 'AccumM' ('parForAccum') over all 10 bars.
assembleStiffness ::
  Expr Double ->
  MatrixTab NBars NFreeDofs (Expr Double) ->
  VectorTab NBars (Expr Double) ->
  VectorTab NBars (Expr Double) ->
  MatrixTab NFreeDofs NFreeDofs (Expr Double)
assembleStiffness youngMod bMat lengths areas =
  let kAsm =
        runAccumAdd $ \acc ->
          parForAccum @(IxProd BarIx (IxProd DofIx DofIx)) $ \(IxPair e (IxPair i j)) -> do
            let coeff = youngMod * (areas ! e) / (lengths ! e)
                bi = bMat ! IxPair e i
                bj = bMat ! IxPair e j
            accumWrite acc (IxPair i j) (Sum (coeff * bi * bj))
   in forIx @(IxProd DofIx DofIx) $ \(IxPair i j) ->
        (kAsm ! IxPair i j) + select (ixOrd i .== ixOrd j) 1.0e-9 0.0

-- | Structural compliance @c(a) = f^T u(a)@ where @K(a) u = f@ via 'choleskySolve'.
trussCompliance ::
  Expr Double ->
  MatrixTab NBars NFreeDofs (Expr Double) ->
  VectorTab NBars (Expr Double) ->
  VectorTab NFreeDofs (Expr Double) ->
  VectorTab NBars (Expr Double) ->
  Expr Double
trussCompliance youngMod bMat lengths forces areas =
  let kMat = assembleStiffness youngMod bMat lengths areas
      u = choleskySolve kMat forces
   in dot forces u

-- | Solve equilibrium @K(a) u = f@ and return @[u (8), ||K u - f||_2 (1)]@.
trussSolveAndResidual ::
  Expr Double ->
  MatrixTab NBars NFreeDofs (Expr Double) ->
  VectorTab NBars (Expr Double) ->
  VectorTab NFreeDofs (Expr Double) ->
  VectorTab NBars (Expr Double) ->
  Tab (IxSum DofIx (IxFin 1)) (Expr Double)
trussSolveAndResidual youngMod bMat lengths forces areas =
  let kMat = assembleStiffness youngMod bMat lengths areas
      u = choleskySolve kMat forces
      ku = matvec kMat u
      resSq =
        let diff = forIx @DofIx (\i -> (ku ! i) - (forces ! i))
         in dot diff diff
   in concatTab u (forIx @(IxFin 1) (\_ -> sqrt resSq))

-- | Packed immutable truss context: B [10, 8] (80) + lengths [10] + forces [8] = 98
type TrussCtx = IxFin 98

-- | Compiled Optimality Criteria (OC) sizing step using 'valueAndGrad' (halving
-- Cholesky solves!) and in-kernel 'runTensorSTScalar' 80-step bisection on
-- @log lambda@ so all sizing iterations execute in ONE compiled 'runIterateWithCtx' loop.
trussOCStep ::
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab TrussCtx (Expr Double) ->
  VectorTab NBars (Expr Double) ->
  Tab (IxSum BarIx (IxFin 1)) (Expr Double)
trussOCStep youngMod targetVol aMin _ ctx curAreas =
  let bMat = reshapeTab @(IxProd BarIx DofIx) (sliceTab @(IxFin 80) 0 ctx)
      lengths = sliceTab @BarIx 80 ctx
      forces = sliceTab @DofIx 90 ctx
      (compVal, grads) = valueAndGrad (trussCompliance youngMod bMat lengths forces) curAreas
      rawWeights =
        forIx @BarIx $ \e ->
          (curAreas ! e) * sqrt (maxE 1.0e-12 (negate (grads ! e)) / (lengths ! e))
      logLamStar = runTensorSTScalar @Double $ do
        loR <- newTRef (-35.0 :: Expr Double)
        hiR <- newTRef (35.0 :: Expr Double)
        forST_ @(IxFin 80) $ \_ -> do
          lo <- readTRef loR
          hi <- readTRef hiR
          let mid = 0.5 * (lo + hi)
              invSqrt = exp (-0.5 * mid)
              vol = sumIx @BarIx (\e -> maxE aMin ((rawWeights ! e) * invSqrt) * (lengths ! e))
              tooHigh = vol .> targetVol
          writeTRef loR (select tooHigh mid lo)
          writeTRef hiR (select tooHigh hi mid)
        lo <- readTRef loR
        hi <- readTRef hiR
        pure (0.5 * (lo + hi))
      invSqrtStar = exp (-0.5 * logLamStar)
      nextAreas = forIx @BarIx (\e -> maxE aMin ((rawWeights ! e) * invSqrtStar))
   in concatTab nextAreas (tabFromList @(IxFin 1) [compVal])

-- | Compiled single-loop FD step evaluating all 20 perturbations (+eps/-eps per bar)
-- without 20 host-side rebuild/dispatch cycles.
trussFDStep ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab TrussCtx (Expr Double) ->
  VectorTab NBars (Expr Double) ->
  Tab (IxSum BarIx (IxFin 1)) (Expr Double)
trussFDStep youngMod eps t ctx areas0 =
  let bMat = reshapeTab @(IxProd BarIx DofIx) (sliceTab @(IxFin 80) 0 ctx)
      lengths = sliceTab @BarIx 80 ctx
      forces = sliceTab @DofIx 90 ctx
      barIdx = quotT t 2
      delta = select (remT t 2 .== 0) eps (negate eps)
      pertAreas = forIx @BarIx (\e -> (areas0 ! e) + select (ixOrd e .== barIdx) delta 0.0)
      cVal = trussCompliance youngMod bMat lengths forces pertAreas
   in concatTab areas0 (tabFromList @(IxFin 1) [cVal])

runElasticTruss :: CommonOpts -> TrussConfig -> IO TrussResult
runElasticTruss opts cfg = do
  bCfg <- mkCBuildConfig opts
  let (_, _, lengths, bMat, forces) = trussGeometry
      young = tcYoungModulus cfg
      targetVol = tcTotalVolume cfg
      aMin = tcMinArea cfg
      totalLen = VS.sum lengths
      areas0 = VS.replicate 10 (targetVol / totalLen)
      ctxVec = bMat VS.++ lengths VS.++ forces

  -- Single valueAndGrad pass for initial compliance and AD gradient
  vg0 <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      (\b l f a -> let (c, g) = valueAndGrad (trussCompliance (lit young) b l f) a in concatTab (forIx @IxUnit (const c)) g)
      bMat
      lengths
      forces
      areas0
  let c0 = vg0 VS.! 0
      g0 = VS.slice 1 10 vg0

  -- Verify AD compliance gradient against compiled 20-step central finite differences
  let eps = 1.0e-6
  (_, fdComps) <-
    runIterateWithCtx @TrussCtx @BarIx @(IxFin 1)
      opts
      bCfg
      emptyDimEnv
      20
      (trussFDStep (lit young) (lit eps))
      ctxVec
      areas0
  let fdGrad = VS.generate 10 (\k -> ((fdComps VS.! (2 * k)) - (fdComps VS.! (2 * k + 1))) / (2.0 * eps))
      adErr = VS.maximum (VS.zipWith (\a b -> abs (a - b) / max 1.0 (abs b)) g0 fdGrad)

  -- Run all OC sizing steps inside ONE compiled runIterateWithCtx loop (halved Cholesky solves!)
  (finalAreas, ocComps) <-
    runIterateWithCtx @TrussCtx @BarIx @(IxFin 1)
      opts
      bCfg
      emptyDimEnv
      (tcSteps cfg)
      (trussOCStep (lit young) (lit targetVol) (lit aMin))
      ctxVec
      areas0

  -- Solve final equilibrium + residual + final compliance in ONE launch
  solOut <-
    runTensorWith
      opts
      bCfg
      emptyDimEnv
      ( \b l f a ->
          let sr = trussSolveAndResidual (lit young) b l f a
              u = forIx @DofIx (\i -> sr ! IxOrd (ixOrd i))
              resN = sr ! IxOrd 8
              cFin = dot f u
           in concatTab (concatTab u (tabFromList @(IxFin 1) [resN])) (tabFromList @(IxFin 1) [cFin])
      )
      bMat
      lengths
      forces
      finalAreas
  let finalU = VS.slice 0 8 solOut
      eqRes = solOut VS.! 8
      finalC = solOut VS.! 9
      trace = [(k, ocComps VS.! k) | k <- [0 .. tcSteps cfg - 1]] ++ [(tcSteps cfg, finalC)]
      actualVol = VS.sum (VS.zipWith (*) finalAreas lengths)
      volErr = abs (actualVol - targetVol)

  pure
    TrussResult
      { trInitialCompliance = c0,
        trFinalCompliance = finalC,
        trEquilibriumResidual = eqRes,
        trVolumeErr = volErr,
        trAdGradErr = adErr,
        trFinalAreas = finalAreas,
        trFinalDisplacements = finalU,
        trComplianceTrace = trace
      }

runWith :: CommonOpts -> TrussConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runElasticTruss opts cfg
  let (_, _, lengths, _, _) = trussGeometry
  writeCSV
    (outDir </> "truss_optimization.csv")
    ["iter", "compliance"]
    [[fromIntegral i, c] | (i, c) <- trComplianceTrace res]
  writeCSV
    (outDir </> "truss_bars.csv")
    ["bar", "length", "area", "volume"]
    [ let l = lengths VS.! i
          a = trFinalAreas res VS.! i
       in [fromIntegral i, l, a, a * l]
      | i <- [0 .. 9]
    ]
  writeLineSVGWith
    (outDir </> "truss_geometry.svg")
    (defaultPlotConfig {plotTitle = "10-Bar Truss Minimum-Compliance Sizing Convergence", plotXLabel = "Iteration", plotYLabel = "Compliance (f^T u)"})
    [("Compliance", "#1f77b4", [(fromIntegral i, c) | (i, c) <- trComplianceTrace res])]
  putStrLn "=== Janus Example: 2D Elastic Truss FEM & Adjoint Sizing (AccumM + choleskySolve + AD) ==="
  printf "initial_compliance = %.6f\n" (trInitialCompliance res)
  printf "final_compliance = %.6f\n" (trFinalCompliance res)
  printf "compliance_reduction_pct = %.2f\n" (100.0 * (1.0 - trFinalCompliance res / max 1.0e-12 (trInitialCompliance res)))
  printf "equilibrium_residual = %.3e\n" (trEquilibriumResidual res)
  printf "volume_constraint_err = %.3e\n" (trVolumeErr res)
  printf "ad_sensitivity_rel_err = %.3e\n" (trAdGradErr res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultTrussConfig
