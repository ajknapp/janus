{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Adaptive Dormand–Prince RK5(4) (@dopri5@) ODE integrator implemented in
-- @Janus.Tensor@, ported from Dex's @examples/ode-integrator.dx@.
--
-- Pure index-first helpers handle Hermite dense interpolation
-- ('fit4thOrderPoly'), RMS error norms ('sumIx'), and dynamics, while minimal
-- 'TensorST' drives the variable-count adaptive step loop.
module Janus.Examples.ODEIntegrator
  ( run,
    odeintDopri5,
    odeintDopri5WithSteps,
    fit4thOrderPoly,
    linspaceTab,
    expDynamics,
    harmonicDynamics,
    solveExpE,
    solveHarmonic,
    harmonicEnergies,
  )
where

import Control.Monad (forM_)
import Data.Int (Int64)
import qualified Data.Vector.Storable as VS
import Janus.Examples.Common.CLI
  ( CommonOpts,
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeCSV, writeLineSVGWith)
import Janus.Examples.Common.Tensor
  ( clampE,
    linspace,
    liveMTab,
    maxE,
    readTRefLive,
    shapeSize,
    tabFromList,
  )
import Janus.Tensor
import Numeric (showEFloat, showFFloat)
import System.FilePath ((</>))

-- | Evenly spaced 1D Janus table over @[start, stop]@.
linspaceTab :: forall n. (IxSet n) => Expr Double -> Expr Double -> Tab n (Expr Double)
linspaceTab = linspace @n

-- | 4th-order Hermite\/midpoint dense polynomial interpolant on @[tCur, tCur + dt]@.
fit4thOrderPoly ::
  (IxSet d) =>
  Tab d (Expr Double) ->
  Tab d (Expr Double) ->
  Tab d (Expr Double) ->
  Tab d (Expr Double) ->
  Tab d (Expr Double) ->
  Expr Double ->
  Expr Double ->
  Tab d (Expr Double)
fit4thOrderPoly z0 z1 zMid dz0 dz1 dt theta = forIx $ \i ->
  let z0v = z0 ! i
      z1v = z1 ! i
      zMv = zMid ! i
      dz0v = dz0 ! i
      dz1v = dz1 ! i
      a = -2.0 * dt * dz0v + 2.0 * dt * dz1v - 8.0 * z0v - 8.0 * z1v + 16.0 * zMv
      b = 5.0 * dt * dz0v - 3.0 * dt * dz1v + 18.0 * z0v + 14.0 * z1v - 32.0 * zMv
      c = -4.0 * dt * dz0v + dt * dz1v - 11.0 * z0v - 5.0 * z1v + 16.0 * zMv
   in (((a * theta + b) * theta + c) * theta + dt * dz0v) * theta + z0v

-- | Adaptive Dormand–Prince RK5(4) solver returning trajectory @(n x d)@ plus
-- total adaptive step count in the trailing 'IxUnit' element.
odeintDopri5WithSteps ::
  forall d n.
  (IxSet d, IxSet n) =>
  Double ->
  Double ->
  Int ->
  (Tab d (Expr Double) -> Expr Double -> Tab d (Expr Double)) ->
  Tab d (Expr Double) ->
  Expr Double ->
  Tab n (Expr Double) ->
  Tab ('IxSum ('IxProd n d) 'IxUnit) (Expr Double)
odeintDopri5WithSteps atol rtol maxSteps dyn z0 t0 ts = runTensorST $ do
  let nEvalE = shapeSize @n
      dSizeE = shapeSize @d
      lastEvalIdx = select (nEvalE .> 0) (nEvalE - 1) 0
      tFinal = ts ! ixFromOrd lastEvalIdx
      spanT = tFinal - t0
      initDt = select (spanT .> 0.0) (select (spanT * 0.05 .< 0.1) (spanT * 0.05) 0.1) 0.0
      zerosD = forIx @d (const 0.0)

  outTab <- newMTab (forIx @('IxSum ('IxProd n d) 'IxUnit) (const 0.0))
  yCur <- newMTab z0
  fCur <- newMTab (dyn z0 t0)
  yNext <- newMTab z0
  fNext <- newMTab zerosD
  yMid <- newMTab z0
  yTmp <- newMTab z0
  k1 <- newMTab zerosD
  k2 <- newMTab zerosD
  k3 <- newMTab zerosD
  k4 <- newMTab zerosD
  k5 <- newMTab zerosD

  tRef <- newTRef t0
  dtRef <- newTRef initDt
  idxRef <- newTRef (0 :: Expr Int64)
  stepRef <- newTRef (0 :: Expr Int64)

  let safeEvalIdx = select (readTRefLive idxRef .< nEvalE) (readTRefLive idxRef) lastEvalIdx
      writeD m tab = forST_ @d (\i -> writeMTab m i (tab ! i))
      linComb dt wks = forIx @d $ \i ->
        foldl' (\acc (w, kTab) -> acc + lit w * (liveMTab kTab ! i)) 0.0 wks * dt
      tableau =
        [ (k1, 1.0 / 5.0, [(1.0 / 5.0, fCur)]),
          (k2, 3.0 / 10.0, [(3.0 / 40.0, fCur), (9.0 / 40.0, k1)]),
          (k3, 4.0 / 5.0, [(44.0 / 45.0, fCur), (-56.0 / 15.0, k1), (32.0 / 9.0, k2)]),
          (k4, 8.0 / 9.0, [(19372.0 / 6561.0, fCur), (-25360.0 / 2187.0, k1), (64448.0 / 6561.0, k2), (-212.0 / 729.0, k3)]),
          (k5, 1.0, [(9017.0 / 3168.0, fCur), (-355.0 / 33.0, k1), (46732.0 / 5247.0, k2), (49.0 / 176.0, k3), (-5103.0 / 18656.0, k4)])
        ]
      solWeights = [(35.0 / 384.0, fCur), (500.0 / 1113.0, k2), (125.0 / 192.0, k3), (-2187.0 / 6784.0, k4), (11.0 / 84.0, k5)]
      errWeights = [(71.0 / 57600.0, fCur), (-71.0 / 16695.0, k2), (71.0 / 1920.0, k3), (-17253.0 / 339200.0, k4), (22.0 / 525.0, k5), (-1.0 / 40.0, fNext)]
      midWeights =
        [ (6025192743.0 / 60171106304.0, fCur),
          (51252292925.0 / 130801643196.0, k2),
          (-2691868925.0 / 90256659456.0, k3),
          (187940372067.0 / 3189068634112.0, k4),
          (-1776094331.0 / 39487288512.0, k5),
          (11237099.0 / 470086768.0, fNext)
        ]

  -- Record any initial evaluation times matching t0.
  whileST (readTRefLive idxRef .< nEvalE .&& (ts ! ixFromOrd safeEvalIdx) .<= readTRefLive tRef) $ do
    curIdx <- readTRef idxRef
    forST_ @d (\i -> writeMTab outTab (ixInLE (ixPair (ixFromOrd curIdx) i)) (liveMTab yCur ! i))
    writeTRef idxRef (curIdx + 1)

  -- Dormand-Prince RK5(4) adaptive integration loop.
  whileST (readTRefLive idxRef .< nEvalE .&& readTRefLive stepRef .< lit (fromIntegral maxSteps)) $ do
    modifyTRef stepRef (+ 1)
    tCur <- readTRef tRef
    dt0 <- readTRef dtRef
    let hitEnd = tCur + dt0 .>= tFinal
        dt = select hitEnd (tFinal - tCur) dt0
        tNext = select hitEnd tFinal (tCur + dt)

    -- 5 intermediate Butcher stages via forM_
    forM_ tableau $ \(kTarget, cStage, weights) -> do
      writeD yTmp (liveMTab yCur ^+^ linComb dt weights)
      writeD kTarget (dyn (liveMTab yTmp) (if cStage == 1.0 then tNext else tCur + lit cStage * dt))

    -- 5th-order candidate yNext and FSAL derivative fNext
    writeD yNext (liveMTab yCur ^+^ linComb dt solWeights)
    writeD fNext (dyn (liveMTab yNext) tNext)

    -- Functional RMS normalized error estimate
    let errTab = linComb dt errWeights
        errSum = sumIx @d $ \i ->
          let tol = lit atol + lit rtol * maxE (abs (liveMTab yCur ! i)) (abs (liveMTab yNext ! i))
              r = (errTab ! i) / tol
           in r * r
        errRatio = sqrt (errSum / castT dSizeE)
        safeErr = select (errRatio .<= 1.0e-16) 1.0e-16 errRatio
        rawFactor = select (errRatio .<= 1.0e-16) 5.0 (0.9 * (safeErr ** (-0.2)))

    whenST (errRatio .<= 1.0) $ do
      writeD yMid (liveMTab yCur ^+^ linComb dt midWeights)
      whileST (readTRefLive idxRef .< nEvalE .&& (ts ! ixFromOrd safeEvalIdx) .<= tNext) $ do
        curIdx <- readTRef idxRef
        let theta = select (dt .> 1.0e-15) (clampE 0.0 1.0 (((ts ! ixFromOrd curIdx) - tCur) / dt)) 1.0
            interp = fit4thOrderPoly (liveMTab yCur) (liveMTab yNext) (liveMTab yMid) (liveMTab fCur) (liveMTab fNext) dt theta
        forST_ @d (\i -> writeMTab outTab (ixInLE (ixPair (ixFromOrd curIdx) i)) (interp ! i))
        writeTRef idxRef (curIdx + 1)
      writeD yCur (liveMTab yNext)
      writeD fCur (liveMTab fNext)
      writeTRef tRef tNext

    writeTRef dtRef (dt * select (errRatio .<= 1.0) (clampE 0.2 5.0 rawFactor) (clampE 0.2 0.9 rawFactor))

  finSteps <- readTRef stepRef
  writeMTab outTab (ixInRE (ixConst @'IxUnit 0)) (castT finSteps)
  freezeMTab outTab

odeintDopri5 ::
  forall d n.
  (IxSet d, IxSet n) =>
  Double ->
  Double ->
  Int ->
  (Tab d (Expr Double) -> Expr Double -> Tab d (Expr Double)) ->
  Tab d (Expr Double) ->
  Expr Double ->
  Tab n (Expr Double) ->
  Tab ('IxProd n d) (Expr Double)
odeintDopri5 atol rtol maxSteps dyn z0 t0 ts =
  let res = odeintDopri5WithSteps atol rtol maxSteps dyn z0 t0 ts
   in forIx @('IxProd n d) (\ix -> res ! ixInLE ix)

expDynamics :: Tab ('IxFin 1) (Expr Double) -> Expr Double -> Tab ('IxFin 1) (Expr Double)
expDynamics z _t = z

harmonicDynamics :: Tab ('IxFin 2) (Expr Double) -> Expr Double -> Tab ('IxFin 2) (Expr Double)
harmonicDynamics z _t =
  let V2 y v = tabToV2 z
   in v2ToTab (V2 v (-y))

solveExpE :: Tab ('IxSum ('IxProd ('IxFin 1) ('IxFin 1)) 'IxUnit) (Expr Double)
solveExpE = odeintDopri5WithSteps 1.0e-8 1.0e-6 10000 expDynamics (tabFromList [1.0]) 0.0 (tabFromList [1.0])

solveHarmonic :: Tab ('IxSum ('IxProd ('IxFin 101) ('IxFin 2)) 'IxUnit) (Expr Double)
solveHarmonic =
  odeintDopri5WithSteps 1.0e-8 1.0e-6 10000 harmonicDynamics (v2ToTab (V2 1.0 0.0)) 0.0 (linspace @('IxFin 101) 0.0 (4.0 * lit pi))

harmonicEnergies :: forall n. (IxSet n) => Tab ('IxProd n ('IxFin 2)) (Expr Double) -> Tab n (Expr Double)
harmonicEnergies traj = forIx @n $ \k ->
  let y = traj ! ixPair k (ixConst 0)
      v = traj ! ixPair k (ixConst 1)
   in 0.5 * (y * y + v * v)

fmtFixed, fmtSci :: Int -> Double -> String
fmtFixed n x = showFFloat (Just n) (if x == 0.0 then 0.0 else x) ""
fmtSci n x = showEFloat (Just n) (if x == 0.0 then 0.0 else x) ""

run :: CommonOpts -> IO ()
run opts = do
  outDir <- ensureOutputDir opts
  bCfg <- mkCBuildConfig opts
  expVec <- runTensorWith opts bCfg emptyDimEnv solveExpE
  harmVec <- runTensorWith opts bCfg emptyDimEnv solveHarmonic

  let approxE = expVec VS.! 0
      expSteps = round (expVec VS.! 1) :: Int
      exactE = exp 1.0
      expErr = abs (approxE - exactE)
      nOsc = 101 :: Int
      oscSteps = round (harmVec VS.! (nOsc * 2)) :: Int
      tsHost = [4.0 * pi * fromIntegral k / fromIntegral (nOsc - 1) | k <- [0 .. nOsc - 1]]
      ysHost = [harmVec VS.! (2 * k) | k <- [0 .. nOsc - 1]]
      vsHost = [harmVec VS.! (2 * k + 1) | k <- [0 .. nOsc - 1]]
      energies = zipWith (\y v -> 0.5 * (y * y + v * v)) ysHost vsHost
      e0 = case energies of (e : _) -> e; [] -> 0.5
      maxEnergyDrift = maximum [abs (e - e0) | e <- energies]

  writeCSV (outDir </> "ode_exponential.csv") ["t", "z", "exact", "abs_err"] [[1.0, approxE, exactE, expErr]]
  writeCSV (outDir </> "ode_harmonic.csv") ["t", "y", "v", "energy"] (zipWith4 (\t y v e -> [t, y, v, e]) tsHost ysHost vsHost energies)
  writeLineSVGWith
    (outDir </> "ode_harmonic.svg")
    defaultPlotConfig {plotTitle = "Dormand-Prince RK5(4) Harmonic Oscillator (0..4pi)", plotXLabel = "t", plotYLabel = "state"}
    [("y(t)", "#1f77b4", zip tsHost ysHost), ("v(t)", "#ff7f0e", zip tsHost vsHost)]

  putStrLn "=== Janus ODE Integrator (Dormand-Prince RK5(4)) ==="
  putStrLn ("approx_e: " ++ fmtFixed 12 approxE)
  putStrLn ("exact_e: " ++ fmtFixed 12 exactE)
  putStrLn ("exp_abs_err: " ++ fmtSci 6 expErr)
  putStrLn ("exp_steps: " ++ show expSteps)
  putStrLn ("steps: " ++ show oscSteps)
  putStrLn ("energy_drift: " ++ fmtSci 6 maxEnergyDrift)
  putStrLn ("oscillator_amplitude: " ++ fmtFixed 8 (maximum (map abs ysHost)))
  putStrLn ("harmonic_final_y: " ++ fmtFixed 8 (last ysHost))
  putStrLn ("harmonic_final_v: " ++ fmtFixed 8 (last vsHost))
  putStrLn ("harmonic_final_err: " ++ fmtSci 6 (abs (last ysHost - 1.0)))
  where
    zipWith4 f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4 f as bs cs ds
    zipWith4 _ _ _ _ _ = []
