{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

-- | Markov Chain Monte Carlo (Random-Walk Metropolis-Hastings and Reverse-Mode
-- AD Hamiltonian Monte Carlo) in purely functional @Janus.Tensor@ (ported from
-- Dex @mcmc.dx@).
--
-- Targets \(\mathcal{N}([1.5, 2.5], \mathrm{diag}(1.0, 0.05))\) using pure
-- functional 'mhStepTensor' and 'hmcStepTensor' (with 'Janus.Tensor.AD.grad'
-- and @Linear.Additive@), iterated via 'Common.Tensor.runIterate'.
module Janus.Examples.MCMC
  ( MCMCOpts (..),
    defaultMCMCOpts,
    ChainStats (..),
    MCMCResult (..),
    logProb,
    initStateTensor,
    mhStepTensor,
    hmcStepTensor,
    meanTensor,
    covTensor,
    runChain,
    runWithOpts,
    run,
  )
where

import Control.Monad (forM_)
import Data.Functor.Identity (Identity)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.Generics (Generic)
import GHC.TypeLits (SomeNat (..), someNatVal)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    writeCSV,
    writeLineSVGWith,
    writeScatterSVGWith,
    writeStringCSV,
  )
import Janus.Examples.Common.Tensor (maxE)
import Janus.Tensor
import Janus.Tensor.AD (grad)
import Numeric (showFFloat)
import System.FilePath ((</>))

data MCMCOpts = MCMCOpts
  { mcmcSamples :: !Int,
    mcmcBurnIn :: !Int,
    mcmcHmcSteps :: !Int,
    mcmcHmcDt :: !Double,
    mcmcMhScale :: !Double
  }
  deriving (Eq, Show)

defaultMCMCOpts :: MCMCOpts
defaultMCMCOpts =
  MCMCOpts {mcmcSamples = 10000, mcmcBurnIn = 1000, mcmcHmcSteps = 10, mcmcHmcDt = 0.1, mcmcMhScale = 0.3}

data ChainStats = ChainStats
  { csMean :: !(Double, Double),
    csCov :: !((Double, Double), (Double, Double)),
    csAcceptRate :: !Double,
    csSamples :: !(VS.Vector Double)
  }
  deriving (Eq, Show)

data MCMCResult = MCMCResult
  { mrHmc :: !ChainStats,
    mrMh :: !ChainStats,
    mrSeed :: !Word64,
    mrOpts :: !MCMCOpts
  }
  deriving (Eq, Show)

-- | Unnormalized log-density of \(\mathcal{N}([1.5, 2.5], \mathrm{diag}(1.0, 0.05))\).
logProb :: VectorTab 2 (Expr Double) -> Expr Double
logProb x =
  let mu = tabFromList @(IxFin 2) [1.5, 2.5]
      prec = tabFromList @(IxFin 2) [1.0, 20.0]
   in (-0.5) * sumIx @(IxFin 2) (\i -> let d = (x ! i) - (mu ! i) in d * d * (prec ! i))

-- | Draw initial 2D state \(x_0 \sim \mathcal{N}(0, I_2)\).
initStateTensor :: Expr Word64 -> VectorTab 2 (Expr Double)
initStateTensor seed =
  let (x0, x1) = randNormalPair01 (randSplitKey seed (lit 1)) (lit 0)
   in v2ToTab (V2 x0 x1)

-- | Packed 3-double transition output @[x0, x1, accept]@ avoiding redundant
-- recomputation of the accept predicate across output coordinates.
data StepOut f = StepOut
  { soX0 :: !(f Double),
    soX1 :: !(f Double),
    soAcc :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (StepOut Identity)

instance JanusStruct StepOut

unpackStepOutTab :: Expr (TensorStorage (StepOut Expr)) -> VectorTab 3 (Expr Double)
unpackStepOutTab packed =
  forIx @(IxFin 3) $ \(IxOrd i) ->
    letExpr packed $ \p ->
      let o = fromStorageExpr p
       in select (i .== 0) (soX0 o) (select (i .== 1) (soX1 o) (soAcc o))

mhStepOut ::
  Expr Word64 ->
  Expr Int64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr (TensorStorage (StepOut Expr))
mhStepOut seed stepIdx scale q0 q1 =
  runTensorSTScalar $ do
    let k = randSplitKey seed (castT stepIdx)
        (z0, z1) = randNormalPair01 k (lit 0)
        uSafe = maxE 1.0e-300 (randUniform01 k (lit 1))
    qp0 <- newTRef (q0 + scale * z0)
    qp1 <- newTRef (q1 + scale * z1)
    let lpProp = logProb (v2ToTab (V2 (peekTRef qp0) (peekTRef qp1)))
        lpCur = logProb (v2ToTab (V2 q0 q1))
    accRef <- newTRef (log uSafe .<= (lpProp - lpCur))
    let a = peekTRef accRef
    pure $
      toStorageExpr $
        StepOut
          { soX0 = select a (peekTRef qp0) q0,
            soX1 = select a (peekTRef qp1) q1,
            soAcc = select a 1.0 0.0
          }

-- | Single Random-Walk Metropolis-Hastings transition returning @[x0, x1, accept]@.
mhStepTensor ::
  Expr Word64 ->
  Expr Int64 ->
  Expr Double ->
  VectorTab 2 (Expr Double) ->
  VectorTab 3 (Expr Double)
mhStepTensor seed stepIdx scale qCur =
  unpackStepOutTab (mhStepOut seed stepIdx scale (qCur ! IxConst 0) (qCur ! IxConst 1))

hmcStepOut ::
  Int ->
  Expr Word64 ->
  Expr Int64 ->
  Expr Double ->
  Expr Double ->
  Expr Double ->
  Expr (TensorStorage (StepOut Expr))
hmcStepOut nsteps seed stepIdx dt q0x q0y =
  let n = max 1 nsteps
      gradLP qx qy =
        let g = grad logProb (v2ToTab (V2 qx qy))
         in (g ! IxConst 0, g ! IxConst 1)
      hamiltonian2 qx qy px py =
        negate (logProb (v2ToTab (V2 qx qy))) + 0.5 * (px * px + py * py)
   in runTensorSTScalar $ do
        let k = randSplitKey seed (castT stepIdx)
            (p0xVal, p0yVal) = randNormalPair01 k (lit 0)
            uSafeVal = maxE 1.0e-300 (randUniform01 k (lit 1))
        p0xRef <- newTRef p0xVal
        p0yRef <- newTRef p0yVal
        uSafeRef <- newTRef uSafeVal
        let (g0x, g0y) = gradLP q0x q0y
        pxRef <- newTRef (peekTRef p0xRef + 0.5 * dt * g0x)
        pyRef <- newTRef (peekTRef p0yRef + 0.5 * dt * g0y)
        qxRef <- newTRef (q0x + dt * peekTRef pxRef)
        qyRef <- newTRef (q0y + dt * peekTRef pyRef)
        case someNatVal (fromIntegral (n - 1)) of
          Just (SomeNat (_ :: Proxy m)) ->
            forST_ @(IxFin m) $ \_ -> do
              curQx <- readTRef qxRef
              curQy <- readTRef qyRef
              let (gx, gy) = gradLP curQx curQy
              modifyTRef pxRef (\px -> px + dt * gx)
              modifyTRef pyRef (\py -> py + dt * gy)
              modifyTRef qxRef (\qx -> qx + dt * peekTRef pxRef)
              modifyTRef qyRef (\qy -> qy + dt * peekTRef pyRef)
          Nothing -> pure ()
        endQx <- readTRef qxRef
        endQy <- readTRef qyRef
        let (gLx, gLy) = gradLP endQx endQy
        modifyTRef pxRef (\px -> px + 0.5 * dt * gLx)
        modifyTRef pyRef (\py -> py + 0.5 * dt * gLy)
        let h0 = hamiltonian2 q0x q0y (peekTRef p0xRef) (peekTRef p0yRef)
            hL = hamiltonian2 endQx endQy (peekTRef pxRef) (peekTRef pyRef)
        accRef <- newTRef (log (peekTRef uSafeRef) .<= (h0 - hL))
        let a = peekTRef accRef
        pure $
          toStorageExpr $
            StepOut
              { soX0 = select a endQx q0x,
                soX1 = select a endQy q0y,
                soAcc = select a 1.0 0.0
              }

-- | Single HMC transition with @nsteps@ symplectic leapfrog steps using
-- reverse-mode AD ('grad' @logProb@), returning @[x0, x1, accept]@.
hmcStepTensor ::
  Int ->
  Expr Word64 ->
  Expr Int64 ->
  Expr Double ->
  VectorTab 2 (Expr Double) ->
  VectorTab 3 (Expr Double)
hmcStepTensor nsteps seed stepIdx dt q0 =
  unpackStepOutTab (hmcStepOut nsteps seed stepIdx dt (q0 ! IxConst 0) (q0 ! IxConst 1))

-- | Empirical mean vector of @N x 2@ chain samples.
meanTensor :: Expr Double -> TensorTab '[Dyn "N", Sta 2] (Expr Double) -> VectorTab 2 (Expr Double)
meanTensor invN xs = fmap (* invN) (contract $ \d -> sumOver $ \i -> ind xs i d)

-- | Empirical sample covariance matrix of @N x 2@ chain samples.
covTensor ::
  Expr Double ->
  TensorTab '[Dyn "N", Sta 2] (Expr Double) ->
  VectorTab 2 (Expr Double) ->
  MatrixTab 2 2 (Expr Double)
covTensor invNm1 xs mu =
  let centered = forIx (\(IxPair i a) -> (xs ! IxPair i a) - (mu ! a))
      gram = contract $ \a b -> sumOver $ \i -> ind centered i a .* ind centered i b
   in fmap (* invNm1) gram

-- | Sufficient-statistics monoid for single-pass parallel 'foldMapIx'
-- computation of empirical mean, covariance, and acceptance rate over @N@ draws.
data McmcStats f = McmcStats
  { msSumX :: !(f Double),
    msSumY :: !(f Double),
    msSumXX :: !(f Double),
    msSumXY :: !(f Double),
    msSumYY :: !(f Double),
    msSumAcc :: !(f Double)
  }
  deriving stock (Generic)

deriving stock instance Eq (McmcStats Identity)

instance JanusStruct McmcStats

instance Semigroup (McmcStats Expr) where
  a <> b =
    McmcStats
      (msSumX a + msSumX b)
      (msSumY a + msSumY b)
      (msSumXX a + msSumXX b)
      (msSumXY a + msSumXY b)
      (msSumYY a + msSumYY b)
      (msSumAcc a + msSumAcc b)

instance Monoid (McmcStats Expr) where
  mempty = McmcStats 0.0 0.0 0.0 0.0 0.0 0.0

-- | Fused single-pass parallel reduction of mean, covariance, and acceptance
-- rate over @[N, 3]@ chain diagnostics @[x0, x1, accept]@ via 'foldMapIx'.
chainSummaryKernel ::
  Expr Double ->
  Expr Double ->
  TensorTab '[Dyn "N", Sta 3] (Expr Double) ->
  VectorTab 7 (Expr Double)
chainSummaryKernel invN invNm1 diags =
  let st =
        foldMapIx @(IxDyn "N")
          ( \i ->
              let x = diags ! IxPair i (IxConst 0)
                  y = diags ! IxPair i (IxConst 1)
                  a = diags ! IxPair i (IxConst 2)
               in McmcStats x y (x * x) (x * y) (y * y) a
          )
      nF = castT (shapeSize @(IxDyn "N")) :: Expr Double
      mx = msSumX st * invN
      my = msSumY st * invN
      c00 = (msSumXX st - nF * mx * mx) * invNm1
      c01 = (msSumXY st - nF * mx * my) * invNm1
      c11 = (msSumYY st - nF * my * my) * invNm1
      accRate = msSumAcc st * invN
   in tabFromList [mx, my, c00, c01, c01, c11, accRate]

-- | Register-resident Markov chain subgraph using scalar 'TRef's inside
-- 'runTensorST' + 'forST_', eliminating per-step barriers and scratchpad
-- ping-pong while preserving exact single-chain transition semantics.
chainGraphST ::
  Int ->
  Int ->
  Double ->
  (Expr Word64 -> Expr Int64 -> Expr Double -> Expr Double -> Expr Double -> Expr (TensorStorage (StepOut Expr))) ->
  Expr Word64 ->
  (Tab (IxProd (IxDyn "N") (IxFin 2)) (Expr Double), VectorTab 7 (Expr Double))
chainGraphST burnIn nSamples param stepOutFn s =
  let q0 = initStateTensor s
      allDiags :: Tab (IxProd (IxDyn "Total") (IxFin 3)) (Expr Double)
      allDiags = runTensorST $ do
        q0Ref <- newTRef (q0 ! IxConst 0)
        q1Ref <- newTRef (q0 ! IxConst 1)
        diagsM <- newMTab (forIx @(IxProd (IxDyn "Total") (IxFin 3)) (\_ -> (0.0 :: Expr Double)))
        forST_ @(IxDyn "Total") $ \tIx -> do
          cur0 <- readTRef q0Ref
          cur1 <- readTRef q1Ref
          outRef <- newTRef (stepOutFn s (ixOrd tIx) (lit param) cur0 cur1)
          let out = fromStorageExpr (peekTRef outRef)
              nx0 = soX0 out
              nx1 = soX1 out
              nacc = soAcc out
          writeTRef q0Ref nx0
          writeTRef q1Ref nx1
          writeMTab diagsM (IxPair tIx (IxConst 0)) nx0
          writeMTab diagsM (IxPair tIx (IxConst 1)) nx1
          writeMTab diagsM (IxPair tIx (IxConst 2)) nacc
        freezeMTab diagsM
      burnInE = lit (fromIntegral burnIn :: Int64)
      postSlice =
        forIx @(IxProd (IxDyn "N") (IxFin 3)) $ \(IxPair (IxOrd i) c) ->
          allDiags ! IxPair (IxOrd (i + burnInE)) c
      samplesTab =
        forIx @(IxProd (IxDyn "N") (IxFin 2)) $ \(IxPair i c) ->
          postSlice ! IxPair i (IxOrd (ixOrd c))
      invN = lit (1.0 / fromIntegral (max 1 nSamples))
      invNm1 = lit (1.0 / fromIntegral (max 1 (nSamples - 1)))
      summaryTab = chainSummaryKernel invN invNm1 postSlice
   in (samplesTab, summaryTab)

-- | Purely functional burn-in + sampling + summary subgraph for an arbitrary
-- 'stepFn' passed to 'runChain'.
chainGraph ::
  Int ->
  Int ->
  Double ->
  (Expr Word64 -> Expr Int64 -> Expr Double -> VectorTab 2 (Expr Double) -> VectorTab 3 (Expr Double)) ->
  Expr Word64 ->
  (Tab (IxProd (IxDyn "N") (IxFin 2)) (Expr Double), VectorTab 7 (Expr Double))
chainGraph burnIn nSamples param stepFn s =
  let q0 = initStateTensor s
      allDiags :: Tab (IxProd (IxDyn "Total") (IxFin 3)) (Expr Double)
      allDiags = runTensorST $ do
        q0Ref <- newTRef (q0 ! IxConst 0)
        q1Ref <- newTRef (q0 ! IxConst 1)
        diagsM <- newMTab (forIx @(IxProd (IxDyn "Total") (IxFin 3)) (\_ -> (0.0 :: Expr Double)))
        forST_ @(IxDyn "Total") $ \tIx -> do
          cur0 <- readTRef q0Ref
          cur1 <- readTRef q1Ref
          let res = stepFn s (ixOrd tIx) (lit param) (v2ToTab (V2 cur0 cur1))
          nx0 <- newTRef (res ! IxConst 0)
          nx1 <- newTRef (res ! IxConst 1)
          nacc <- newTRef (res ! IxConst 2)
          writeTRef q0Ref (peekTRef nx0)
          writeTRef q1Ref (peekTRef nx1)
          writeMTab diagsM (IxPair tIx (IxConst 0)) (peekTRef nx0)
          writeMTab diagsM (IxPair tIx (IxConst 1)) (peekTRef nx1)
          writeMTab diagsM (IxPair tIx (IxConst 2)) (peekTRef nacc)
        freezeMTab diagsM
      burnInE = lit (fromIntegral burnIn :: Int64)
      postSlice =
        forIx @(IxProd (IxDyn "N") (IxFin 3)) $ \(IxPair (IxOrd i) c) ->
          allDiags ! IxPair (IxOrd (i + burnInE)) c
      samplesTab =
        forIx @(IxProd (IxDyn "N") (IxFin 2)) $ \(IxPair i c) ->
          postSlice ! IxPair i (IxOrd (ixOrd c))
      invN = lit (1.0 / fromIntegral (max 1 nSamples))
      invNm1 = lit (1.0 / fromIntegral (max 1 (nSamples - 1)))
      summaryTab = chainSummaryKernel invN invNm1 postSlice
   in (samplesTab, summaryTab)

mkChainStats :: VS.Vector Double -> VS.Vector Double -> ChainStats
mkChainStats samplesVec summaryVec =
  ChainStats
    { csMean = (summaryVec VS.! 0, summaryVec VS.! 1),
      csCov = ((summaryVec VS.! 2, summaryVec VS.! 3), (summaryVec VS.! 4, summaryVec VS.! 5)),
      csAcceptRate = summaryVec VS.! 6,
      csSamples = samplesVec
    }

-- | Execute a burn-in + sampling Markov chain via 'iterateStepsWithCtx' and
-- compute empirical moments & acceptance rate in ONE compiled launch.
runChain ::
  CommonOpts ->
  CBuildConfig ->
  Word64 ->
  Int ->
  Int ->
  Double ->
  (Expr Word64 -> Expr Int64 -> Expr Double -> VectorTab 2 (Expr Double) -> VectorTab 3 (Expr Double)) ->
  IO ChainStats
runChain opts bCfg seed burnIn nSamples param stepFn = do
  let dEnv = bindDim "Total" (burnIn + nSamples) . bindDim "N" nSamples $ emptyDimEnv
  samplesVec :&: summaryVec <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      (\s -> let (samps, summ) = chainGraph burnIn nSamples param stepFn s in samps :&: summ)
      seed
  pure (mkChainStats samplesVec summaryVec)

validateMCMCOpts :: MCMCOpts -> IO ()
validateMCMCOpts mOpts
  | mcmcSamples mOpts < 2 = ioError (userError "--samples must be >= 2")
  | mcmcBurnIn mOpts < 0 = ioError (userError "--burn-in must be >= 0")
  | mcmcHmcSteps mOpts < 1 = ioError (userError "--nsteps must be >= 1")
  | mcmcHmcDt mOpts <= 0.0 || isNaN (mcmcHmcDt mOpts) || isInfinite (mcmcHmcDt mOpts) =
      ioError (userError "--dt must be finite and > 0")
  | mcmcMhScale mOpts <= 0.0 || isNaN (mcmcMhScale mOpts) || isInfinite (mcmcMhScale mOpts) =
      ioError (userError "--mh-scale must be finite and > 0")
  | otherwise = pure ()

subsamplePoints :: Int -> VS.Vector Double -> [(Double, Double)]
subsamplePoints maxPts vec =
  let total = VS.length vec `div` 2
      stride = max 1 ((total + maxPts - 1) `div` maxPts)
   in [(vec VS.! (2 * i), vec VS.! (2 * i + 1)) | i <- [0, stride .. total - 1]]

samplesToRows :: VS.Vector Double -> [[Double]]
samplesToRows vec =
  [[fromIntegral i, vec VS.! (2 * i), vec VS.! (2 * i + 1)] | i <- [0 .. VS.length vec `div` 2 - 1]]

fmtF :: Int -> Double -> String
fmtF d x = showFFloat (Just d) x ""

runWithOpts :: CommonOpts -> MCMCOpts -> IO MCMCResult
runWithOpts opts mOpts = do
  validateMCMCOpts mOpts
  outDir <- ensureOutputDir opts
  bCfg <- mkCBuildConfig opts
  let seed = fromMaybe 1 (optSeed opts)
      mhSeed = seed + 1000003
      (nSamples, burnIn, nSteps, dt, mhScale) =
        (mcmcSamples mOpts, mcmcBurnIn mOpts, mcmcHmcSteps mOpts, mcmcHmcDt mOpts, mcmcMhScale mOpts)
  let dEnv = bindDim "Total" (burnIn + nSamples) . bindDim "N" nSamples $ emptyDimEnv
  hmcSamples :&: hmcSummary :&: mhSamples :&: mhSummary <-
    runTensorMultiWith
      opts
      bCfg
      dEnv
      ( \sH sM ->
          let (hs, hSum) = chainGraphST burnIn nSamples dt (hmcStepOut nSteps) sH
              (ms, mSum) = chainGraphST burnIn nSamples mhScale mhStepOut sM
           in hs :&: hSum :&: ms :&: mSum
      )
      seed
      mhSeed
  let hmcStats = mkChainStats hmcSamples hmcSummary
      mhStats = mkChainStats mhSamples mhSummary
  writeCSV (outDir </> "hmc_samples.csv") ["step", "x0", "x1"] (samplesToRows (csSamples hmcStats))
  writeCSV (outDir </> "mh_samples.csv") ["step", "x0", "x1"] (samplesToRows (csSamples mhStats))
  let momentRow label st =
        let (m0, m1) = csMean st
            ((c00, c01), (c10, c11)) = csCov st
         in label : map (fmtF 8) [m0, m1, c00, c01, c10, c11, csAcceptRate st]
  writeStringCSV
    (outDir </> "moments.csv")
    ["method", "mean_x0", "mean_x1", "cov_00", "cov_01", "cov_10", "cov_11", "accept_rate"]
    [momentRow "hmc" hmcStats, momentRow "mh" mhStats]
  let scatterCfg title = defaultPlotConfig {plotTitle = title, plotXLabel = "x0", plotYLabel = "x1", plotPointRadius = 1.8}
  writeScatterSVGWith (outDir </> "hmc_samples.svg") (scatterCfg "HMC Posterior Samples") (subsamplePoints 2000 (csSamples hmcStats))
  writeScatterSVGWith (outDir </> "mh_samples.svg") (scatterCfg "Random-Walk MH Posterior Samples") (subsamplePoints 2000 (csSamples mhStats))
  let nTrace = min 500 nSamples
      tracePts st = [(fromIntegral i, csSamples st VS.! (2 * i)) | i <- [0 .. nTrace - 1]]
      traceCfg = defaultPlotConfig {plotTitle = "MCMC Trace (x0)", plotXLabel = "sample", plotYLabel = "x0"}
  writeLineSVGWith (outDir </> "mcmc_trace.svg") traceCfg [("HMC x0", "#1f77b4", tracePts hmcStats), ("MH x0", "#ff7f0e", tracePts mhStats)]
  let (hm0, hm1) = csMean hmcStats
      ((hc00, hc01), (hc10, hc11)) = csCov hmcStats
      (mm0, mm1) = csMean mhStats
      ((mc00, mc01), (mc10, mc11)) = csCov mhStats
  putStrLn "HMC empirical summary:"
  putStrLn $ "mu = [" ++ fmtF 6 hm0 ++ ", " ++ fmtF 6 hm1 ++ "]"
  putStrLn "Cov = ["
  putStrLn $ "  [" ++ fmtF 6 hc00 ++ ", " ++ fmtF 6 hc01 ++ "],"
  putStrLn $ "  [" ++ fmtF 6 hc10 ++ ", " ++ fmtF 6 hc11 ++ "]"
  putStrLn "]"
  putStrLn $ "accept = " ++ fmtF 6 (csAcceptRate hmcStats)
  putStrLn ""
  putStrLn "Random-Walk MH empirical summary:"
  putStrLn $ "mh_mu = (" ++ fmtF 6 mm0 ++ ", " ++ fmtF 6 mm1 ++ ")"
  putStrLn $ "mh_cov = (" ++ fmtF 6 mc00 ++ ", " ++ fmtF 6 mc01 ++ "; " ++ fmtF 6 mc10 ++ ", " ++ fmtF 6 mc11 ++ ")"
  putStrLn $ "mh_accept = " ++ fmtF 6 (csAcceptRate mhStats)
  putStrLn ""
  putStrLn "target_mean = (1.5, 2.5), target_var = (1.0, 0.05)"
  putStrLn $ "seed = " ++ show seed
  putStrLn $ "samples = " ++ show nSamples ++ ", burn_in = " ++ show burnIn ++ ", nsteps = " ++ show nSteps ++ ", dt = " ++ show dt ++ ", mh_scale = " ++ show mhScale
  forM_ ["hmc_samples.csv", "mh_samples.csv", "moments.csv", "hmc_samples.svg", "mh_samples.svg", "mcmc_trace.svg"] $
    \f -> putStrLn ("wrote " ++ f)
  pure (MCMCResult hmcStats mhStats seed mOpts)

run :: CommonOpts -> IO ()
run opts = runWithOpts opts defaultMCMCOpts >> pure ()
