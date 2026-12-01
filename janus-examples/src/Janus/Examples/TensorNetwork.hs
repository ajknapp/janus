{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Optimal N-ary Einstein Tensor Networks & Statistical-Mechanics Transfer
-- Matrices in @Janus.Tensor@.
--
-- Showcases 'StandardSR' (both @Double@ and @Float@), 'LogSR', and
-- 'TropicalMaxSR' across multi-operand tensor networks:
--
-- 1. __Optimal 4-Way Rectangular Chain (@StandardSR@ on @Double@ & @Float@)__:
--    contracts @(32x4) * (4x64) * (64x4) * (4x32)@ via @contract4@, prints the
--    optimal DP contraction tree ('planContraction') vs. naive left-to-right
--    FLOP count, verifies parity against explicit pairwise @matmulT@, and
--    checks reverse-mode AD through @NContract \@StandardSR@ against finite
--    differences.
-- 2. __4-Operand 3D Tucker Reconstruction (@buildContract \@StandardSR@)__:
--    contracts a core tensor @G[4,5,6]@ with three factor matrices @U[8,4]@,
--    @V[7,5]@, @W[6,6]@ in a single Einstein hypergraph and verifies AD
--    gradients w.r.t. the core tensor.
-- 3. __1D Potts Spin-Chain Transfer Matrix (@StandardSR@, @LogSR@,
--    @TropicalMaxSR@)__: contracts the /same/ 5-operand open spin-chain tensor
--    network across inverse temperatures @beta@ to compute exact partition
--    function @Z(beta)@, free energy @F(beta) = -(1/beta) log Z(beta)@, and
--    exact ground-state energy @E_0@.
module Janus.Examples.TensorNetwork
  ( TensorNetworkConfig (..),
    defaultTensorNetworkConfig,
    IsingPoint (..),
    TensorNetworkResult (..),
    chainContract4,
    chainContract4Manual,
    chainLossGradA,
    tuckerReconstruct,
    tuckerLossGradCore,
    contractSpinChain,
    runTensorNetwork,
    runWith,
    run,
  )
where

import Control.Monad (forM, when)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeLineSVGWith, writeStringCSV)
import Janus.Tensor
  ( AxisShape (..),
    Expr,
    IxKind (..),
    LogSR,
    MatrixTab,
    PlanConfig (..),
    PlanMetrics (..),
    RawNode (..),
    ScalarTab,
    StandardSR,
    Tensor3Tab,
    TensorSemiring,
    TropicalMaxSR,
    VectorTab,
    buildContract,
    buildTensorFn,
    contract4,
    defaultPlanConfig,
    emptyDimEnv,
    evalTreeMetrics,
    flopCostModel,
    freshAxis,
    fromContractSpec,
    matmulT,
    planContraction,
    sumIx,
    treePretty,
    useOperand,
    (!),
  )
import Janus.Tensor.AD (grad)
import System.FilePath ((</>))
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

data TensorNetworkConfig = TensorNetworkConfig
  { tnCouplingJ :: !Double,
    tnFieldH :: !Double,
    tnNumTemps :: !Int
  }
  deriving (Eq, Show)

defaultTensorNetworkConfig :: TensorNetworkConfig
defaultTensorNetworkConfig =
  TensorNetworkConfig
    { tnCouplingJ = 1.0,
      tnFieldH = 0.35,
      tnNumTemps = 8
    }

data IsingPoint = IsingPoint
  { ipBeta :: !Double,
    ipLogZLogSR :: !Double,
    ipLogZStandardSR :: !Double,
    ipFreeEnergy :: !Double,
    ipGroundEnergy :: !Double
  }
  deriving (Eq, Show)

data TensorNetworkResult = TensorNetworkResult
  { tnrChainTreePretty :: !String,
    tnrChainOptFlops :: !Double,
    tnrChainNaiveFlops :: !Double,
    tnrChainF64Err :: !Double,
    tnrChainF32Err :: !Float,
    tnrChainAdErr :: !Double,
    tnrTuckerTreePretty :: !String,
    tnrTuckerOptFlops :: !Double,
    tnrTuckerAdErr :: !Double,
    tnrIsingSweep :: ![IsingPoint],
    tnrMaxIsingStdErr :: !Double
  }
  deriving (Eq, Show)

-- | 4-way rectangular matrix chain @(32x4) * (4x64) * (64x4) * (4x32)@ using
-- optimal N-ary @StandardSR@ contraction.
chainContract4 ::
  forall a.
  (TensorSemiring StandardSR a) =>
  MatrixTab 32 4 (Expr a) ->
  MatrixTab 4 64 (Expr a) ->
  MatrixTab 64 4 (Expr a) ->
  MatrixTab 4 32 (Expr a) ->
  MatrixTab 32 32 (Expr a)
chainContract4 = contract4 (Proxy @StandardSR)

-- | Explicit left-to-right binary @matmulT@ baseline for parity verification.
chainContract4Manual ::
  MatrixTab 32 4 (Expr Double) ->
  MatrixTab 4 64 (Expr Double) ->
  MatrixTab 64 4 (Expr Double) ->
  MatrixTab 4 32 (Expr Double) ->
  MatrixTab 32 32 (Expr Double)
chainContract4Manual a b c d = ((a `matmulT` b) `matmulT` c) `matmulT` d

-- | Reverse-mode AD gradient of @0.5 * ||A*B*C*D||_F^2@ w.r.t. @A@ through
-- @NContract \@StandardSR@.
chainLossGradA ::
  MatrixTab 32 4 (Expr Double) ->
  MatrixTab 4 64 (Expr Double) ->
  MatrixTab 64 4 (Expr Double) ->
  MatrixTab 4 32 (Expr Double) ->
  MatrixTab 32 4 (Expr Double)
chainLossGradA a b c d =
  grad
    ( \a' ->
        let out = chainContract4 a' b c d
         in 0.5 * sumIx (\ix -> let v = out ! ix in v * v)
    )
    a

-- | 4-operand 3D Tucker tensor reconstruction:
-- @T[a,b,c] = sum_{i,j,k} G[i,j,k] * U[a,i] * V[b,j] * W[c,k]@.
tuckerReconstruct ::
  Tensor3Tab 4 5 6 (Expr Double) ->
  MatrixTab 8 4 (Expr Double) ->
  MatrixTab 7 5 (Expr Double) ->
  MatrixTab 6 6 (Expr Double) ->
  Tensor3Tab 8 7 6 (Expr Double)
tuckerReconstruct core u v w =
  buildContract (Proxy @StandardSR) $ do
    i <- freshAxis @('IxFin 4)
    j <- freshAxis @('IxFin 5)
    k <- freshAxis @('IxFin 6)
    a <- freshAxis @('IxFin 8)
    b <- freshAxis @('IxFin 7)
    c <- freshAxis @('IxFin 6)
    useOperand core (AxisProd (Axis1 i) (AxisProd (Axis1 j) (Axis1 k)))
    useOperand u (AxisProd (Axis1 a) (Axis1 i))
    useOperand v (AxisProd (Axis1 b) (Axis1 j))
    useOperand w (AxisProd (Axis1 c) (Axis1 k))
    pure (AxisProd (Axis1 a) (AxisProd (Axis1 b) (Axis1 c)))

-- | Reverse-mode AD gradient of @0.5 * ||T||_F^2@ w.r.t. the Tucker core @G@.
tuckerLossGradCore ::
  Tensor3Tab 4 5 6 (Expr Double) ->
  MatrixTab 8 4 (Expr Double) ->
  MatrixTab 7 5 (Expr Double) ->
  MatrixTab 6 6 (Expr Double) ->
  Tensor3Tab 4 5 6 (Expr Double)
tuckerLossGradCore core u v w =
  grad
    ( \g ->
        let t = tuckerReconstruct g u v w
         in 0.5 * sumIx (\ix -> let x = t ! ix in x * x)
    )
    core

-- | Polymorphic 4-site open 1D Potts/Ising spin-chain transfer-matrix tensor
-- network (@q = 4@ states per site):
--
-- * @Proxy \@LogSR@         -> exact @log Z(beta)@
-- * @Proxy \@StandardSR@    -> exact @Z(beta)@ (given @exp@ transfer matrices)
-- * @Proxy \@TropicalMaxSR@ -> exact @-beta * E_0 = max_s (-beta * E(s))@
contractSpinChain ::
  forall sr.
  (TensorSemiring sr Double) =>
  Proxy sr ->
  VectorTab 4 (Expr Double) ->
  MatrixTab 4 4 (Expr Double) ->
  MatrixTab 4 4 (Expr Double) ->
  MatrixTab 4 4 (Expr Double) ->
  VectorTab 4 (Expr Double) ->
  ScalarTab (Expr Double)
contractSpinChain pSR bLeft t01 t12 t23 bRight =
  buildContract pSR $ do
    s0 <- freshAxis @('IxFin 4)
    s1 <- freshAxis @('IxFin 4)
    s2 <- freshAxis @('IxFin 4)
    s3 <- freshAxis @('IxFin 4)
    useOperand bLeft (Axis1 s0)
    useOperand t01 (AxisProd (Axis1 s0) (Axis1 s1))
    useOperand t12 (AxisProd (Axis1 s1) (Axis1 s2))
    useOperand t23 (AxisProd (Axis1 s2) (Axis1 s3))
    useOperand bRight (Axis1 s3)
    pure AxisUnit

sampleVec :: Word64 -> Int -> (VS.Vector Double, Word64)
sampleVec seed n =
  let g0 = mkSMGen seed
      go 0 cur acc = (VS.fromList (reverse acc), fst (nextDouble cur))
      go k cur acc =
        let (u, cur') = nextDouble cur
         in go (k - 1) cur' (((2.0 * u - 1.0) * 0.4) : acc)
      (v, uFinal) = go n g0 []
   in (v, seed * 6364136223846793005 + floor (uFinal * 1.0e9) + 1)

validateConfig :: TensorNetworkConfig -> IO ()
validateConfig cfg = do
  when (isNaN (tnCouplingJ cfg) || isInfinite (tnCouplingJ cfg)) $
    ioError (userError "tensor-network: --coupling must be finite")
  when (isNaN (tnFieldH cfg) || isInfinite (tnFieldH cfg)) $
    ioError (userError "tensor-network: --field must be finite")
  when (tnNumTemps cfg < 2) $
    ioError (userError ("tensor-network: --num-temps must be >= 2, got " ++ show (tnNumTemps cfg)))

-- | Run all tensor-network contractions, planner diagnostics, AD checks, and
-- temperature sweeps.
runTensorNetwork :: CommonOpts -> TensorNetworkConfig -> IO TensorNetworkResult
runTensorNetwork opts cfg = do
  validateConfig cfg
  bCfg <- mkCBuildConfig opts
  let seed0 = fromMaybe 42 (optSeed opts)
      (aVec, s1) = sampleVec seed0 (32 * 4)
      (bVec, s2) = sampleVec s1 (4 * 64)
      (cVec, s3) = sampleVec s2 (64 * 4)
      (dVec, s4) = sampleVec s3 (4 * 32)
      (gVec, s5) = sampleVec s4 (4 * 5 * 6)
      (uVec, s6) = sampleVec s5 (8 * 4)
      (vVec, s7) = sampleVec s6 (7 * 5)
      (wVec, _) = sampleVec s7 (6 * 6)

      -- Inspect optimal FLOP contraction plans for the 4-way chain and Tucker network
      flopPlanCfg = defaultPlanConfig {pcCostModel = flopCostModel}
      (chainTreeStr, chainOptFlops) =
        case buildTensorFn (chainContract4 @Double) of
          NContract _ _ spec ->
            let hg = fromContractSpec emptyDimEnv spec
                tree = planContraction flopPlanCfg hg
                mets = evalTreeMetrics flopCostModel hg tree
             in (treePretty tree, pmFlops mets)
          _ -> ("(not NContract)", 0.0)
      -- Naive left-to-right (((32x4)*(4x64))*(64x4))*(4x32): 2*M*N*K FLOPs per GEMM
      chainNaiveFlops = 2.0 * (32 * 64 * 4 + 32 * 4 * 64 + 32 * 32 * 4)

      (tuckerTreeStr, tuckerOptFlops) =
        case buildTensorFn tuckerReconstruct of
          NContract _ _ spec ->
            let hg = fromContractSpec emptyDimEnv spec
                tree = planContraction flopPlanCfg hg
                mets = evalTreeMetrics flopCostModel hg tree
             in (treePretty tree, pmFlops mets)
          _ -> ("(not NContract)", 0.0)

  -- 1) 4-way chain in Double & Float + parity vs manual binary matmulT
  outOpt64 <- runTensorWith opts bCfg emptyDimEnv (chainContract4 @Double) aVec bVec cVec dVec
  outMan64 <- runTensorWith opts bCfg emptyDimEnv chainContract4Manual aVec bVec cVec dVec
  let chainF64Err = VS.maximum (VS.zipWith (\x y -> abs (x - y)) outOpt64 outMan64)

  let aF32 = VS.map realToFrac aVec :: VS.Vector Float
      bF32 = VS.map realToFrac bVec :: VS.Vector Float
      cF32 = VS.map realToFrac cVec :: VS.Vector Float
      dF32 = VS.map realToFrac dVec :: VS.Vector Float
  outOpt32 <- runTensorWith opts bCfg emptyDimEnv (chainContract4 @Float) aF32 bF32 cF32 dF32
  let chainF32Err = VS.maximum (VS.zipWith (\x y -> abs (x - realToFrac y)) outOpt32 outOpt64)

  -- Reverse-mode AD check on chainContract4 (spot-checking 16 coordinates via central FD)
  gradA <- runTensorWith opts bCfg emptyDimEnv chainLossGradA aVec bVec cVec dVec
  let chainLossFn a' =
        let out = chainContract4 a'
         in \b' c' d' ->
              let r = out b' c' d'
               in 0.5 * sumIx (\ix -> let x = r ! ix in x * x)
      eps = 1.0e-6 :: Double
  chainFdErrs <- forM [0, 7, 15, 23, 31, 45, 63, 79, 95, 111, 127] $ \idx -> do
    let aPlus = aVec VS.// [(idx, aVec VS.! idx + eps)]
        aMinus = aVec VS.// [(idx, aVec VS.! idx - eps)]
    lPlus <- runTensorWith opts bCfg emptyDimEnv chainLossFn aPlus bVec cVec dVec
    lMinus <- runTensorWith opts bCfg emptyDimEnv chainLossFn aMinus bVec cVec dVec
    let fd = (lPlus - lMinus) / (2.0 * eps)
    pure (abs (fd - (gradA VS.! idx)))
  let chainAdErr = maximum chainFdErrs

  -- 2) 3D Tucker reconstruction + reverse-mode AD check w.r.t. core tensor G
  gradG <- runTensorWith opts bCfg emptyDimEnv tuckerLossGradCore gVec uVec vVec wVec
  let tuckerLossFn g' u' v' w' =
        let t = tuckerReconstruct g' u' v' w'
         in 0.5 * sumIx (\ix -> let x = t ! ix in x * x)
  tuckerFdErrs <- forM [0, 11, 25, 42, 59, 77, 93, 119] $ \idx -> do
    let gPlus = gVec VS.// [(idx, gVec VS.! idx + eps)]
        gMinus = gVec VS.// [(idx, gVec VS.! idx - eps)]
    lPlus <- runTensorWith opts bCfg emptyDimEnv tuckerLossFn gPlus uVec vVec wVec
    lMinus <- runTensorWith opts bCfg emptyDimEnv tuckerLossFn gMinus uVec vVec wVec
    let fd = (lPlus - lMinus) / (2.0 * eps)
    pure (abs (fd - (gradG VS.! idx)))
  let tuckerAdErr = maximum tuckerFdErrs

  -- 3) 1D 4-state Potts/Ising spin chain across StandardSR, LogSR, and TropicalMaxSR
  let nT = tnNumTemps cfg
      betas = [0.2 + 1.8 * fromIntegral k / fromIntegral (nT - 1) | k <- [0 .. nT - 1]]
      magOf :: Int -> Double
      magOf s = fromIntegral s - 1.5 -- spins in {-1.5, -0.5, +0.5, +1.5}
      jCoup = tnCouplingJ cfg
      hFld = tnFieldH cfg
      stdSpinFn bl t01 t12 t23 br =
        contractSpinChain (Proxy @StandardSR) (fmap exp bl) (fmap exp t01) (fmap exp t12) (fmap exp t23) (fmap exp br)

  sweep <- forM betas $ \beta -> do
    let bVecS = VS.fromList [beta * 0.5 * hFld * magOf s | s <- [0 .. 3]]
        tMat =
          VS.fromList
            [ beta * (jCoup * (if sA == sB then 1.0 else 0.0) + 0.5 * hFld * (magOf sA + magOf sB))
              | sA <- [0 .. 3],
                sB <- [0 .. 3]
            ]
    lzVec <- runTensorWith opts bCfg emptyDimEnv (contractSpinChain (Proxy @LogSR)) bVecS tMat tMat tMat bVecS
    zStdVec <- runTensorWith opts bCfg emptyDimEnv stdSpinFn bVecS tMat tMat tMat bVecS
    mapVec <- runTensorWith opts bCfg emptyDimEnv (contractSpinChain (Proxy @TropicalMaxSR)) bVecS tMat tMat tMat bVecS
    let lz = lzVec VS.! 0
        lzStd = log (zStdVec VS.! 0)
        freeE = negate lz / beta
        groundE = negate (mapVec VS.! 0) / beta
    pure
      IsingPoint
        { ipBeta = beta,
          ipLogZLogSR = lz,
          ipLogZStandardSR = lzStd,
          ipFreeEnergy = freeE,
          ipGroundEnergy = groundE
        }

  let maxIsingStdErr = maximum [abs (ipLogZLogSR p - ipLogZStandardSR p) | p <- sweep]

  pure
    TensorNetworkResult
      { tnrChainTreePretty = chainTreeStr,
        tnrChainOptFlops = chainOptFlops,
        tnrChainNaiveFlops = chainNaiveFlops,
        tnrChainF64Err = chainF64Err,
        tnrChainF32Err = chainF32Err,
        tnrChainAdErr = chainAdErr,
        tnrTuckerTreePretty = tuckerTreeStr,
        tnrTuckerOptFlops = tuckerOptFlops,
        tnrTuckerAdErr = tuckerAdErr,
        tnrIsingSweep = sweep,
        tnrMaxIsingStdErr = maxIsingStdErr
      }

runWith :: CommonOpts -> TensorNetworkConfig -> IO ()
runWith opts cfg = do
  outDir <- ensureOutputDir opts
  res <- runTensorNetwork opts cfg

  let csvPath = outDir </> "ising_sweep.csv"
      svgPath = outDir </> "free_energy.svg"
      csvHeader = ["beta", "log_z_logsr", "log_z_standardsr", "free_energy", "ground_state_energy"]
      csvRows =
        [ [ printf "%.4f" (ipBeta p),
            printf "%.12f" (ipLogZLogSR p),
            printf "%.12f" (ipLogZStandardSR p),
            printf "%.12f" (ipFreeEnergy p),
            printf "%.12f" (ipGroundEnergy p)
          ]
          | p <- tnrIsingSweep res
        ]
  writeStringCSV csvPath csvHeader csvRows

  let feSeries = [(ipBeta p, ipFreeEnergy p) | p <- tnrIsingSweep res]
      e0Series = [(ipBeta p, ipGroundEnergy p) | p <- tnrIsingSweep res]
      plotCfg =
        defaultPlotConfig
          { plotTitle = "1D 4-State Potts Chain: Free Energy F(beta) vs Ground State E_0",
            plotXLabel = "Inverse Temperature beta",
            plotYLabel = "Energy"
          }
  writeLineSVGWith
    svgPath
    plotCfg
    [ ("Free Energy F(beta) [LogSR]", "#1f77b4", feSeries),
      ("Ground State E_0 [TropicalMaxSR]", "#d62728", e0Series)
    ]

  putStrLn "=== Optimal N-ary Tensor Networks & Semiring Transfer Matrices ==="
  putStrLn $ "4-way Chain (32x4)*(4x64)*(64x4)*(4x32) optimal tree: " ++ tnrChainTreePretty res
  putStrLn $
    printf
      "  Optimal FLOPs: %.0f vs Naive L->R FLOPs: %.0f (%.2fx fewer FLOPs)"
      (tnrChainOptFlops res)
      (tnrChainNaiveFlops res)
      (tnrChainNaiveFlops res / max 1.0 (tnrChainOptFlops res))
  putStrLn $ printf "  StandardSR Double parity err: %.3e | Float parity err: %.3e" (tnrChainF64Err res) (tnrChainF32Err res)
  putStrLn $ printf "  Reverse-mode AD vs FD max err (chain A): %.3e" (tnrChainAdErr res)
  putStrLn $ "3D Tucker G[4,5,6] x U[8,4] x V[7,5] x W[6,6] optimal tree: " ++ tnrTuckerTreePretty res
  putStrLn $ printf "  Optimal FLOPs: %.0f | Reverse-mode AD vs FD max err (core G): %.3e" (tnrTuckerOptFlops res) (tnrTuckerAdErr res)
  putStrLn $ printf "1D Potts Spin Chain (StandardSR vs LogSR max |d log Z|): %.3e" (tnrMaxIsingStdErr res)
  mapM_
    ( \p ->
        putStrLn $
          printf
            "  beta=%.2f | logZ=%.6f | F(beta)=%.6f <= E_0=%.6f"
            (ipBeta p)
            (ipLogZLogSR p)
            (ipFreeEnergy p)
            (ipGroundEnergy p)
    )
    (tnrIsingSweep res)
  putStrLn $ "Wrote: " ++ csvPath
  putStrLn $ "Wrote: " ++ svgPath

run :: CommonOpts -> IO ()
run opts = runWith opts defaultTensorNetworkConfig
