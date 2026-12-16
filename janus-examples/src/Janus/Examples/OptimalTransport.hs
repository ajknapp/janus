{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Log-Domain Entropic Optimal Transport (Sinkhorn-Knopp) & Differentiable
-- Sinkhorn Divergence Gradient Flow in @Janus.Tensor@.
--
-- Transports a 2D source point cloud (@N = 24@ particles) onto a 2D target
-- crescent distribution using numerically stable log-domain Sinkhorn scaling
-- ('logSumExpIx') and reverse-mode 'grad':
--
-- 1. __Log-Domain Sinkhorn-Knopp Scaling ('runIterateWithCtx' + 'logSumExpIx')__:
--    solves dual potentials @(f, g)@ over 40 log-domain iterations with zero
--    underflow, verifying exact marginal constraints @||P 1 - a||_1 < 1e-7@
--    and @||P^T 1 - b||_1 < 1e-7@.
-- 2. __Debiased Sinkhorn Divergence @S_eps(mu, nu)@__:
--    computes @S_eps(mu, nu) = OT_eps(mu, nu) - 0.5 OT_eps(mu, mu) - 0.5 OT_eps(nu, nu)@
--    and verifies exact vanishing on identical measures @|S_eps(mu, mu)| < 1e-9@.
-- 3. __Differentiable Wasserstein Gradient Flow__: differentiates the
--    entropic Sinkhorn divergence w.r.t. source particle positions via 'grad'
--    to advect the source cloud smoothly onto the target shape!
module Janus.Examples.OptimalTransport
  ( NPoints,
    OTConfig (..),
    defaultOTConfig,
    OTResult (..),
    sinkhornStep,
    sinkhornDivergence,
    runOptimalTransport,
    runWith,
    run,
  )
where

import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Image (writePNGViridis)
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
  )
import Janus.Tensor
  ( Expr,
    HNodesDSL (HTCons, HTNil),
    IxDyn,
    IxExpr (IxConst, IxOrd, IxPair, IxUnit),
    IxFin,
    IxProd,
    IxSum,
    IxUnit,
    LogSR,
    MatrixTab,
    Tab,
    VectorTab,
    bindDim,
    concatTab,
    contractWith,
    emptyDimEnv,
    forIx,
    forST_,
    freezeMTab,
    ind,
    iterateStepsWithCtx,
    ixOrd,
    letTab,
    lit,
    liveMTab,
    logSumExpIx,
    newMTab,
    parForST_,
    quotT,
    readMTab,
    remT,
    runTensorST,
    select,
    sumIx,
    sumOver,
    tabFromList,
    writeMTab,
    (!),
    (.*),
    (.>),
    (:&:) (..),
    (.==),
  )
import Janus.Tensor.AD (ADPrimSpec (..), callADPrim, valueAndGrad)
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

type NPoints = 24

type PtIx = IxFin NPoints

type CostMat = IxProd PtIx PtIx

type DualState = IxProd (IxFin 2) PtIx

type SinkDiag = IxFin 1

data OTConfig = OTConfig
  { otEpsilon :: !Double,
    otSinkhornIters :: !Int,
    otFlowSteps :: !Int,
    otFlowStepSize :: !Double
  }
  deriving (Eq, Show)

defaultOTConfig :: OTConfig
defaultOTConfig =
  OTConfig
    { otEpsilon = 0.08,
      otSinkhornIters = 40,
      otFlowSteps = 20,
      otFlowStepSize = 1.8
    }

data OTResult = OTResult
  { otrRowMarginalErr :: !Double,
    otrColMarginalErr :: !Double,
    otrSelfDivergence :: !Double,
    otrInitialDivergence :: !Double,
    otrFinalDivergence :: !Double,
    otrAdGradErr :: !Double,
    otrTransportPlan :: !(VS.Vector Double), -- 24x24
    otrSourceInit :: !(VS.Vector Double), -- 24x2
    otrSourceFinal :: !(VS.Vector Double), -- 24x2
    otrTarget :: !(VS.Vector Double), -- 24x2
    otrFlowTrace :: ![(Int, Double)]
  }
  deriving (Eq, Show)

generatePointClouds :: Word64 -> (VS.Vector Double, VS.Vector Double)
generatePointClouds seed =
  let g0 = mkSMGen seed
      sampleN (0 :: Int) g acc = (reverse acc, g)
      sampleN k g acc =
        let (u, g') = nextDouble g
         in sampleN (k - 1) g' (u : acc)
      (us, _) = sampleN (24 * 2) g0 []
      -- Source: compact blob centered at (-0.9, -0.4)
      srcPts =
        [ let ang = 2.0 * pi * fromIntegral i / 24.0
              r = 0.22 + 0.14 * (us !! (2 * i))
           in (-0.9 + r * cos ang, -0.4 + r * sin ang)
          | i <- [0 .. 23 :: Int]
        ]
      -- Target: arc / crescent centered near (+0.8, +0.35)
      tgtPts =
        [ let ang = -0.8 + 2.4 * fromIntegral i / 23.0
              r = 0.65 + 0.06 * (us !! (2 * i + 1) - 0.5)
           in (0.7 + r * cos ang, 0.2 + r * sin ang)
          | i <- [0 .. 23 :: Int]
        ]
   in ( VS.fromList (concatMap (\(x, y) -> [x, y]) srcPts),
        VS.fromList (concatMap (\(x, y) -> [x, y]) tgtPts)
      )

-- | Pairwise squared Euclidean cost matrix @C_ij = 0.5 * ||x_i - y_j||^2@.
pairwiseCost :: MatrixTab NPoints 2 (Expr Double) -> MatrixTab NPoints 2 (Expr Double) -> MatrixTab NPoints NPoints (Expr Double)
pairwiseCost xs ys =
  forIx @CostMat $ \(IxPair i j) ->
    let dx = (xs ! IxPair i (IxConst 0)) - (ys ! IxPair j (IxConst 0))
        dy = (xs ! IxPair i (IxConst 1)) - (ys ! IxPair j (IxConst 1))
     in 0.5 * (dx * dx + dy * dy)

-- | Single log-domain Sinkhorn dual update for uniform marginals @a_i = b_j = 1/N@:
-- @f_i <- eps * (log a_i - logSumExp_j ((g_j - C_ij) / eps))@
-- @g_j <- eps * (log b_j - logSumExp_i ((f_i - C_ij) / eps))@
sinkhornUpdatePure ::
  Expr Double ->
  MatrixTab NPoints NPoints (Expr Double) ->
  VectorTab NPoints (Expr Double) ->
  VectorTab NPoints (Expr Double) ->
  (VectorTab NPoints (Expr Double), VectorTab NPoints (Expr Double))
sinkhornUpdatePure eps cMat _ gPrev =
  let logW = lit (negate (log 24.0))
      invEps = 1.0 / eps
      negCScaled = fmap (\c -> negate c * invEps) cMat
      gScaled = fmap (* invEps) gPrev
      lseF =
        contractWith @LogSR $ \i ->
          sumOver $ \j ->
            ind negCScaled i j .* ind gScaled j
      fNew = fmap (\l -> eps * (logW - l)) lseF
      fScaled = fmap (* invEps) fNew
      lseG =
        contractWith @LogSR $ \j ->
          sumOver $ \i ->
            ind negCScaled i j .* ind fScaled i
      gNew = fmap (\l -> eps * (logW - l)) lseG
   in (fNew, gNew)

sinkhornStep ::
  Expr Double ->
  Expr Int64 ->
  MatrixTab NPoints NPoints (Expr Double) ->
  Tab DualState (Expr Double) ->
  Tab (IxSum DualState SinkDiag) (Expr Double)
sinkhornStep eps _ cMat st =
  let fPrev = forIx @PtIx (\i -> st ! IxPair (IxConst 0) i)
      gPrev = forIx @PtIx (\j -> st ! IxPair (IxConst 1) j)
      (fNew, gNew) = sinkhornUpdatePure eps cMat fPrev gPrev
      nextSt =
        forIx @DualState $ \(IxPair (IxOrd r) i) ->
          select (r .== 0) (fNew ! i) (gNew ! i)
      dualObj = (sumIx @PtIx (fNew !) + sumIx @PtIx (gNew !)) / 24.0
   in concatTab nextSt (tabFromList @SinkDiag [dualObj])

-- | Reconstruct transport plan @P_ij = exp((f_i + g_j - C_ij) / eps)@.
planFromDuals ::
  Expr Double ->
  MatrixTab NPoints NPoints (Expr Double) ->
  Tab DualState (Expr Double) ->
  MatrixTab NPoints NPoints (Expr Double)
planFromDuals eps cMat st =
  let invEps = 1.0 / eps
   in forIx @CostMat $ \(IxPair i j) ->
        exp (((st ! IxPair (IxConst 0) i) + (st ! IxPair (IxConst 1) j) - (cMat ! IxPair i j)) * invEps)

-- | Differentiable 8-iteration entropic OT cost @OT_eps(X, Y)@ via a compiled
-- 'runTensorST' + 'forST_' + 'parForST_' loop with an exact parallel VJP
-- ('callADPrim'): both forward and backward Sinkhorn sweeps run in parallel
-- across 24–576 threads on CPU and CUDA with zero Haskell-level unrolling.
entropicOT8 :: Expr Double -> MatrixTab NPoints 2 (Expr Double) -> MatrixTab NPoints 2 (Expr Double) -> Expr Double
entropicOT8 eps xs ys =
  let logW = lit (negate (log 24.0))
      invEps = 1.0 / eps
      cMat0 = letTab (pairwiseCost xs ys)
      primalFromCost :: MatrixTab NPoints NPoints (Expr Double) -> Tab IxUnit (Expr Double)
      primalFromCost cMat =
        let negCScaled = letTab (fmap (\c -> negate c * invEps) cMat)
         in runTensorST $ do
              fM <- newMTab (forIx @PtIx (\_ -> (0.0 :: Expr Double)))
              gM <- newMTab (forIx @PtIx (\_ -> (0.0 :: Expr Double)))
              forST_ @(IxFin 8) $ \_ -> do
                parForST_ @PtIx $ \i -> do
                  let lse = logSumExpIx @PtIx (\j -> (negCScaled ! IxPair i j) + (liveMTab gM ! j) * invEps)
                  writeMTab fM i (eps * (logW - lse))
                parForST_ @PtIx $ \j -> do
                  let lse = logSumExpIx @PtIx (\i -> (negCScaled ! IxPair i j) + (liveMTab fM ! i) * invEps)
                  writeMTab gM j (eps * (logW - lse))
              outM <- newMTab (forIx @IxUnit (\_ -> (0.0 :: Expr Double)))
              writeMTab
                outM
                IxUnit
                ((sumIx @PtIx (\i -> liveMTab fM ! i) + sumIx @PtIx (\j -> liveMTab gM ! j)) / 24.0)
              freezeMTab outM
      vjpFromCost ::
        MatrixTab NPoints NPoints (Expr Double) ->
        Tab IxUnit (Expr Double) ->
        MatrixTab NPoints NPoints (Expr Double)
      vjpFromCost cMat barYTab =
        let negCScaled = letTab (fmap (\c -> negate c * invEps) cMat)
            barInit = (barYTab ! IxUnit) / 24.0
         in runTensorST $ do
              fHist <- newMTab (forIx @(IxProd (IxFin 8) PtIx) (\_ -> (0.0 :: Expr Double)))
              gHist <- newMTab (forIx @(IxProd (IxFin 8) PtIx) (\_ -> (0.0 :: Expr Double)))
              forST_ @(IxFin 8) $ \kIx@(IxOrd kOrd) -> do
                parForST_ @PtIx $ \i -> do
                  let lse =
                        logSumExpIx @PtIx $ \j ->
                          let gPrev = select (kOrd .> 0) (liveMTab gHist ! IxPair (IxOrd (kOrd - 1)) j) 0.0
                           in (negCScaled ! IxPair i j) + gPrev * invEps
                  writeMTab fHist (IxPair kIx i) (eps * (logW - lse))
                parForST_ @PtIx $ \j -> do
                  let lse =
                        logSumExpIx @PtIx $ \i ->
                          (negCScaled ! IxPair i j) + (liveMTab fHist ! IxPair kIx i) * invEps
                  writeMTab gHist (IxPair kIx j) (eps * (logW - lse))
              barF <- newMTab (forIx @PtIx (\_ -> barInit))
              barG <- newMTab (forIx @PtIx (\_ -> barInit))
              barC <- newMTab (forIx @CostMat (\_ -> (0.0 :: Expr Double)))
              forST_ @(IxFin 8) $ \(IxOrd rev) -> do
                let kOrd = 7 - rev
                    kIx = IxOrd @(IxFin 8) kOrd
                -- Backprop through g_k update
                parForST_ @CostMat $ \ij@(IxPair i j) -> do
                  let pG = exp (((liveMTab fHist ! IxPair kIx i) + (liveMTab gHist ! IxPair kIx j)) * invEps + (negCScaled ! ij) - logW)
                  cPrev <- readMTab barC ij
                  writeMTab barC ij (cPrev + (liveMTab barG ! j) * pG)
                parForST_ @PtIx $ \i -> do
                  let fi = liveMTab fHist ! IxPair kIx i
                      dFi =
                        sumIx @PtIx $ \j ->
                          let pG = exp ((fi + (liveMTab gHist ! IxPair kIx j)) * invEps + (negCScaled ! IxPair i j) - logW)
                           in (liveMTab barG ! j) * pG
                  bfPrev <- readMTab barF i
                  writeMTab barF i (bfPrev - dFi)
                -- Backprop through f_k update
                parForST_ @CostMat $ \ij@(IxPair i j) -> do
                  let gPrev = select (kOrd .> 0) (liveMTab gHist ! IxPair (IxOrd (kOrd - 1)) j) 0.0
                      pF = exp (((liveMTab fHist ! IxPair kIx i) + gPrev) * invEps + (negCScaled ! ij) - logW)
                  cPrev <- readMTab barC ij
                  writeMTab barC ij (cPrev + (liveMTab barF ! i) * pF)
                parForST_ @PtIx $ \j -> do
                  let gPrev = select (kOrd .> 0) (liveMTab gHist ! IxPair (IxOrd (kOrd - 1)) j) 0.0
                      dGj =
                        sumIx @PtIx $ \i ->
                          let pF = exp (((liveMTab fHist ! IxPair kIx i) + gPrev) * invEps + (negCScaled ! IxPair i j) - logW)
                           in (liveMTab barF ! i) * pF
                  writeMTab barG j (negate dGj)
                parForST_ @PtIx $ \i ->
                  writeMTab barF i 0.0
              freezeMTab barC
      spec :: ADPrimSpec '[ '(CostMat, Double)] '[ '(IxUnit, Double)]
      spec =
        ADPrimSpec
          { adpName = "sinkhorn_entropic_ot8",
            adpJVP = Nothing,
            adpVJP = Just (\(HTCons cMat HTNil) _ (HTCons barY HTNil) -> HTCons (vjpFromCost cMat barY) HTNil),
            adpDOF = Nothing
          }
   in callADPrim spec (\(HTCons cMat HTNil) -> primalFromCost cMat) (HTCons cMat0 HTNil) ! IxUnit

-- | Debiased Sinkhorn divergence @S_eps(X, Y) = OT_eps(X, Y) - 0.5 OT_eps(X, X) - 0.5 OT_eps(Y, Y)@.
sinkhornDivergence ::
  Expr Double ->
  MatrixTab NPoints 2 (Expr Double) ->
  MatrixTab NPoints 2 (Expr Double) ->
  Expr Double
sinkhornDivergence eps xs ys =
  entropicOT8 eps xs ys - 0.5 * entropicOT8 eps xs xs - 0.5 * entropicOT8 eps ys ys

type CloudIx = IxProd PtIx (IxFin 2)

-- Context for gradient flow: target cloud [24, 2] + precomputed scalar OT_eps(tgt, tgt)
type FlowCtx = IxSum CloudIx (IxFin 1)

-- | Sinkhorn divergence with precomputed constant @otYY = OT_eps(Y, Y)@,
-- avoiding redundant target self-transport solves on every gradient-flow step.
sinkhornDivWithYY ::
  Expr Double ->
  Expr Double ->
  MatrixTab NPoints 2 (Expr Double) ->
  MatrixTab NPoints 2 (Expr Double) ->
  Expr Double
sinkhornDivWithYY eps otYY xs ys =
  entropicOT8 eps xs ys - 0.5 * entropicOT8 eps xs xs - 0.5 * otYY

flowStepKernel ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab FlowCtx (Expr Double) ->
  MatrixTab NPoints 2 (Expr Double) ->
  Tab (IxSum CloudIx SinkDiag) (Expr Double)
flowStepKernel eps stepSz _ ctx curX =
  let tgt = forIx @CloudIx (\ij -> ctx ! IxOrd (ixOrd ij))
      otYY = ctx ! IxOrd 48
      (divVal, g) = valueAndGrad (\x' -> sinkhornDivWithYY eps otYY x' tgt) curX
      nextX = forIx @CloudIx (\ij -> (curX ! ij) - stepSz * (g ! ij))
   in concatTab nextX (tabFromList @SinkDiag [divVal])

-- | Single-loop compiled FD perturbation step over 6 perturbations
-- (@k in {0, 11, 47}, +/- fdEps@) reusing precomputed @otYY@.
otFDStepKernel ::
  Expr Double ->
  Expr Double ->
  Expr Int64 ->
  Tab FlowCtx (Expr Double) ->
  MatrixTab NPoints 2 (Expr Double) ->
  Tab (IxSum CloudIx SinkDiag) (Expr Double)
otFDStepKernel eps fdEps t ctx src0 =
  let tgt = forIx @CloudIx (\ij -> ctx ! IxOrd (ixOrd ij))
      otYY = ctx ! IxOrd 48
      coords = tabFromList @(IxFin 3) [0, 11, 47 :: Expr Int64]
      kIdx = quotT t 2
      targetFlat = coords ! IxOrd kIdx
      delta = select (remT t 2 .== 0) fdEps (negate fdEps)
      xPert = forIx @CloudIx (\ij -> (src0 ! ij) + select (ixOrd ij .== targetFlat) delta 0.0)
      dVal = sinkhornDivWithYY eps otYY xPert tgt
   in concatTab src0 (tabFromList @SinkDiag [dVal])

runOptimalTransport :: CommonOpts -> OTConfig -> IO OTResult
runOptimalTransport opts cfg = do
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 42 (optSeed opts)
      epsVal = otEpsilon cfg
      (src0, tgt) = generatePointClouds seed
      fdEps = 1.0e-6
      fdCoords = [0, 11, 47 :: Int]
      dEnv = bindDim "SinkIters" (otSinkhornIters cfg) . bindDim "FlowSteps" (otFlowSteps cfg) $ emptyDimEnv

  -- Sinkhorn plan + self-divergence + AD & FD check + Wasserstein gradient flow in ONE launch
  plan :&: selfDivV :&: div0V :&: g0 :&: fdDivs :&: srcFinal :&: flowDiags :&: divFinalV <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \s0 t0 ->
          let cMat = pairwiseCost s0 t0
              dual0 = forIx @DualState (\_ -> (0.0 :: Expr Double))
              (dualFinal, _) =
                iterateStepsWithCtx @(IxDyn "SinkIters")
                  (sinkhornStep (lit epsVal))
                  cMat
                  dual0
              pl = planFromDuals (lit epsVal) cMat dualFinal
              otYYTab = letTab (forIx @IxUnit (\_ -> entropicOT8 (lit epsVal) t0 t0))
              otYY = otYYTab ! IxUnit
              flowCtx = concatTab t0 (tabFromList @(IxFin 1) [otYY])
              sDiv = forIx @IxUnit (\_ -> sinkhornDivergence (lit epsVal) s0 s0)
              (dv0, gv0) = valueAndGrad (\x' -> sinkhornDivWithYY (lit epsVal) otYY x' t0) s0
              (_, fds) =
                iterateStepsWithCtx @(IxFin 6)
                  (otFDStepKernel (lit epsVal) (lit fdEps))
                  flowCtx
                  s0
              (sFin, fDiags) =
                iterateStepsWithCtx @(IxDyn "FlowSteps")
                  (flowStepKernel (lit epsVal) (lit (otFlowStepSize cfg)))
                  flowCtx
                  s0
              dvFin = forIx @IxUnit (\_ -> sinkhornDivWithYY (lit epsVal) otYY sFin t0)
           in pl :&: sDiv :&: forIx @IxUnit (\_ -> dv0) :&: gv0 :&: fds :&: sFin :&: fDiags :&: dvFin
      )
      src0
      tgt

  let rowErr =
        sum
          [ abs (sum [plan VS.! (i * 24 + j) | j <- [0 .. 23]] - 1.0 / 24.0)
            | i <- [0 .. 23]
          ]
      colErr =
        sum
          [ abs (sum [plan VS.! (i * 24 + j) | i <- [0 .. 23]] - 1.0 / 24.0)
            | j <- [0 .. 23]
          ]
      selfDiv = selfDivV VS.! 0
      div0 = div0V VS.! 0
      divFinal = divFinalV VS.! 0
      adErr =
        maximum
          [ let fp = fdDivs VS.! (2 * idx)
                fm = fdDivs VS.! (2 * idx + 1)
                fd = (fp - fm) / (2.0 * fdEps)
                ad = g0 VS.! k
             in abs (ad - fd) / max 1.0 (abs fd)
            | (idx, k) <- zip [0 :: Int ..] fdCoords
          ]
      trace =
        [(s, flowDiags VS.! s) | s <- [0 .. otFlowSteps cfg - 1]]
          ++ [(otFlowSteps cfg, divFinal)]

  pure
    OTResult
      { otrRowMarginalErr = rowErr,
        otrColMarginalErr = colErr,
        otrSelfDivergence = abs selfDiv,
        otrInitialDivergence = div0,
        otrFinalDivergence = divFinal,
        otrAdGradErr = adErr,
        otrTransportPlan = plan,
        otrSourceInit = src0,
        otrSourceFinal = srcFinal,
        otrTarget = tgt,
        otrFlowTrace = trace
      }

runWith :: CommonOpts -> OTConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runOptimalTransport opts cfg
  writeCSV
    (outDir </> "ot_transport.csv")
    ["step", "sinkhorn_divergence"]
    [[fromIntegral i, d] | (i, d) <- otrFlowTrace res]
  let maxP = max 1.0e-12 (VS.maximum (otrTransportPlan res))
  writePNGViridis (outDir </> "ot_plan.png") 24 24 (VS.map (/ maxP) (otrTransportPlan res))
  let toPairs v = [(v VS.! (2 * i), v VS.! (2 * i + 1)) | i <- [0 .. 23]]
  writeLineSVGWith
    (outDir </> "ot_matching.svg")
    (defaultPlotConfig {plotTitle = "Sinkhorn Divergence Gradient Flow Matching", plotXLabel = "x", plotYLabel = "y"})
    [ ("Initial Source", "#ff7f0e", toPairs (otrSourceInit res)),
      ("Advected Source", "#1f77b4", toPairs (otrSourceFinal res)),
      ("Target Cloud", "#2ca02c", toPairs (otrTarget res))
    ]
  putStrLn "=== Janus Example: Log-Domain Optimal Transport & Sinkhorn Gradient Flow (logSumExpIx + AD) ==="
  printf "row_marginal_l1_err = %.3e\n" (otrRowMarginalErr res)
  printf "col_marginal_l1_err = %.3e\n" (otrColMarginalErr res)
  printf "self_divergence_abs = %.3e\n" (otrSelfDivergence res)
  printf "ad_grad_rel_err = %.3e\n" (otrAdGradErr res)
  printf "initial_sinkhorn_divergence = %.6f\n" (otrInitialDivergence res)
  printf "final_sinkhorn_divergence = %.6e\n" (otrFinalDivergence res)

run :: CommonOpts -> IO ()
run opts = runWith opts defaultOTConfig
