{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Optimal N-ary Einstein Tensor Networks & Statistical-Mechanics Transfer
-- Matrices in @Janus.Tensor@.
--
-- Showcases 'StandardSR' (both @Double@ and @Float@), 'LogSR', and
-- 'TropicalMaxSR' across multi-operand tensor networks with joint
-- 'FTraversable' HKD factor differentiation ('ChainFactors', 'TuckerFactors'):
--
-- 1. __Optimal 4-Way Rectangular Chain (@StandardSR@ on @Double@ & @Float@)__:
--    contracts @(32x4) * (4x64) * (64x4) * (4x32)@ via @contract4@, prints the
--    optimal DP contraction tree ('planContraction') vs. naive left-to-right
--    FLOP count, verifies parity against explicit pairwise @matmul@, and
--    computes joint reverse-mode AD gradients over all 4 factors via
--    'ChainFactors' checked against finite differences.
-- 2. __4-Operand 3D Tucker Reconstruction (@contract@)__:
--    contracts a core tensor @G[4,5,6]@ with three factor matrices @U[8,4]@,
--    @V[7,5]@, @W[6,6]@ in a single Einstein hypergraph and computes joint AD
--    gradients w.r.t. 'TuckerFactors' in one reverse pass.
-- 3. __1D Potts Spin-Chain Transfer Matrix (@StandardSR@, @LogSR@,
--    @TropicalMaxSR@)__: contracts the /same/ 5-operand open spin-chain tensor
--    network across inverse temperatures @beta@ to compute exact partition
--    function @Z(beta)@, free energy @F(beta) = -(1/beta) log Z(beta)@, and
--    exact ground-state energy @E_0@.
module Janus.Examples.TensorNetwork
  ( ChainFactors (..),
    TuckerFactors (..),
    TensorNetworkConfig (..),
    defaultTensorNetworkConfig,
    IsingPoint (..),
    TensorNetworkResult (..),
    chainContract4,
    chainContract4Manual,
    chainLossGradFactors,
    chainLossGradA,
    tuckerReconstruct,
    tuckerLossGradFactors,
    tuckerLossGradCore,
    contractSpinChain,
    runTensorNetwork,
    runWith,
    run,
  )
where

import Control.Monad (when)
import Data.Int (Int64)
import qualified Data.Kind as K
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Storable as VS
import Data.Word (Word64)
import GHC.Generics (Generic)
import Janus.Examples.Common.CLI
  ( CommonOpts (..),
    ensureOutputDir,
    mkCBuildConfig,
    runTensorMultiWith,
  )
import Janus.Examples.Common.Plot (PlotConfig (..), defaultPlotConfig, writeLineSVGWith, writeStringCSV)
import Janus.Tensor
  ( Expr,
    IxDyn,
    IxExpr (IxOrd, IxPair),
    IxFin,
    IxProd,
    LogSR,
    MatrixTab,
    PlanConfig (..),
    PlanMetrics (..),
    RawNode (..),
    StandardSR,
    Tab,
    Tensor3Tab,
    TensorSemiring,
    TropicalMaxSR,
    VectorTab,
    bindDim,
    buildTensorFn,
    castT,
    contract,
    contract3,
    contract4,
    contractScalar,
    contractScalarWith,
    contractWith,
    defaultPlanConfig,
    emptyDimEnv,
    evalTreeMetrics,
    flopCostModel,
    forIx,
    fromContractSpec,
    ind,
    ixOrd,
    lit,
    matmul,
    planContraction,
    select,
    sumOver,
    tabFromList,
    treePretty,
    (!),
    (.*),
    (.<),
    (.==),
    (:&:) (..),
  )
import Janus.Tensor.AD
  ( ADVal (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    grad,
    unAD,
  )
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
chainContract4 = contract4 @StandardSR

-- | Explicit left-to-right binary @matmul@ baseline for parity verification.
chainContract4Manual ::
  MatrixTab 32 4 (Expr Double) ->
  MatrixTab 4 64 (Expr Double) ->
  MatrixTab 64 4 (Expr Double) ->
  MatrixTab 4 32 (Expr Double) ->
  MatrixTab 32 32 (Expr Double)
chainContract4Manual a b c d = ((a `matmul` b) `matmul` c) `matmul` d

-- | Structured HKD container holding all 4 rectangular matrix-chain factors
-- for joint single-pass reverse-mode AD.
data ChainFactors (f :: K.Type -> K.Type) = ChainFactors
  { cfA :: !(f (MatrixTab 32 4 (Expr Double))),
    cfB :: !(f (MatrixTab 4 64 (Expr Double))),
    cfC :: !(f (MatrixTab 64 4 (Expr Double))),
    cfD :: !(f (MatrixTab 4 32 (Expr Double)))
  }
  deriving stock (Generic)

instance FFunctor ChainFactors where ffmap = ffmapDefault

instance FFoldable ChainFactors where ffoldMap = ffoldMapDefault

instance FTraversable ChainFactors where ftraverse = gftraverse

instance FZip ChainFactors where fzipWith = gfzipWith

-- | Structured HKD container holding the 3D Tucker core and all 3 factor
-- matrices for joint single-pass reverse-mode AD.
data TuckerFactors (f :: K.Type -> K.Type) = TuckerFactors
  { tfCore :: !(f (Tensor3Tab 4 5 6 (Expr Double))),
    tfU :: !(f (MatrixTab 8 4 (Expr Double))),
    tfV :: !(f (MatrixTab 7 5 (Expr Double))),
    tfW :: !(f (MatrixTab 6 6 (Expr Double)))
  }
  deriving stock (Generic)

instance FFunctor TuckerFactors where ffmap = ffmapDefault

instance FFoldable TuckerFactors where ffoldMap = ffoldMapDefault

instance FTraversable TuckerFactors where ftraverse = gftraverse

instance FZip TuckerFactors where fzipWith = gfzipWith

-- | Joint reverse-mode AD gradients of @0.5 * ||A*B*C*D||_F^2@ w.r.t. all 4
-- 'ChainFactors' in ONE reverse pass through @NContract \@StandardSR@.
chainLossGradFactors :: ChainFactors ADVal -> ChainFactors ADVal
chainLossGradFactors =
  grad $ \(ChainFactors (ADTab a) (ADTab b) (ADTab c) (ADTab d)) ->
    let out = chainContract4 a b c d
     in 0.5 * contractScalar (sumOver $ \i j -> ind out i j .* ind out i j)

-- | Reverse-mode AD gradient of @0.5 * ||A*B*C*D||_F^2@ w.r.t. @A@ extracted
-- from joint 'ChainFactors' differentiation.
chainLossGradA ::
  MatrixTab 32 4 (Expr Double) ->
  MatrixTab 4 64 (Expr Double) ->
  MatrixTab 64 4 (Expr Double) ->
  MatrixTab 4 32 (Expr Double) ->
  MatrixTab 32 4 (Expr Double)
chainLossGradA a b c d =
  unAD (cfA (chainLossGradFactors (ChainFactors (ADTab a) (ADTab b) (ADTab c) (ADTab d))))

-- | 4-operand 3D Tucker tensor reconstruction:
-- @T[a,b,c] = sum_{i,j,k} G[i,j,k] * U[a,i] * V[b,j] * W[c,k]@.
tuckerReconstruct ::
  Tensor3Tab 4 5 6 (Expr Double) ->
  MatrixTab 8 4 (Expr Double) ->
  MatrixTab 7 5 (Expr Double) ->
  MatrixTab 6 6 (Expr Double) ->
  Tensor3Tab 8 7 6 (Expr Double)
tuckerReconstruct core u v w =
  contract $ \a b c ->
    sumOver $ \i j k ->
      ind core i j k .* ind u a i .* ind v b j .* ind w c k

-- | Joint reverse-mode AD gradients of @0.5 * ||T||_F^2@ w.r.t. the Tucker
-- core @G@ and all 3 factor matrices @(U, V, W)@ in ONE reverse pass.
tuckerLossGradFactors :: TuckerFactors ADVal -> TuckerFactors ADVal
tuckerLossGradFactors =
  grad $ \(TuckerFactors (ADTab g) (ADTab u) (ADTab v) (ADTab w)) ->
    let t = tuckerReconstruct g u v w
     in 0.5 * contractScalar (sumOver $ \a b c -> ind t a b c .* ind t a b c)

-- | Reverse-mode AD gradient of @0.5 * ||T||_F^2@ w.r.t. the Tucker core @G@
-- extracted from joint 'TuckerFactors' differentiation.
tuckerLossGradCore ::
  Tensor3Tab 4 5 6 (Expr Double) ->
  MatrixTab 8 4 (Expr Double) ->
  MatrixTab 7 5 (Expr Double) ->
  MatrixTab 6 6 (Expr Double) ->
  Tensor3Tab 4 5 6 (Expr Double)
tuckerLossGradCore core u v w =
  unAD (tfCore (tuckerLossGradFactors (TuckerFactors (ADTab core) (ADTab u) (ADTab v) (ADTab w))))

-- | Polymorphic 4-site open 1D Potts/Ising spin-chain transfer-matrix tensor
-- network (@q = 4@ states per site):
--
-- * @\@LogSR@         -> exact @log Z(beta)@
-- * @\@StandardSR@    -> exact @Z(beta)@ (given @exp@ transfer matrices)
-- * @\@TropicalMaxSR@ -> exact @-beta * E_0 = max_s (-beta * E(s))@
contractSpinChain ::
  forall sr.
  (TensorSemiring sr Double) =>
  VectorTab 4 (Expr Double) ->
  MatrixTab 4 4 (Expr Double) ->
  MatrixTab 4 4 (Expr Double) ->
  MatrixTab 4 4 (Expr Double) ->
  VectorTab 4 (Expr Double) ->
  Expr Double
contractSpinChain bLeft t01 t12 t23 bRight =
  contractScalarWith @sr $
    sumOver $ \s0 s1 s2 s3 ->
      ind bLeft s0 .* ind t01 s0 s1 .* ind t12 s1 s2 .* ind t23 s2 s3 .* ind bRight s3

-- | Batched 1D 4-state Potts spin-chain sweep across dynamic @IxDyn "T"@
-- inverse temperatures in ONE kernel launch, computing @[logZ_LogSR,
-- Z_StandardSR, mapScore_TropicalMaxSR]@ concurrently for every temperature.
pottsSweepBatchKernel ::
  Expr Double ->
  Expr Double ->
  Tab (IxDyn "T") (Expr Double) ->
  Tab (IxProd (IxDyn "T") (IxFin 3)) (Expr Double)
pottsSweepBatchKernel jCoup hFld betas =
  let bVecs :: Tab (IxProd (IxDyn "T") (IxFin 4)) (Expr Double)
      bVecs = forIx $ \(IxPair t (IxOrd s)) ->
        let mag = castT s - 1.5
         in (betas ! t) * 0.5 * hFld * mag
      tMats :: Tab (IxProd (IxDyn "T") (IxProd (IxFin 4) (IxFin 4))) (Expr Double)
      tMats = forIx $ \(IxPair t (IxPair (IxOrd sA) (IxOrd sB))) ->
        let magA = castT sA - 1.5
            magB = castT sB - 1.5
            same = select (sA .== sB) 1.0 0.0
         in (betas ! t) * (jCoup * same + 0.5 * hFld * (magA + magB))
      contractBatch ::
        forall sr.
        (TensorSemiring sr Double) =>
        Tab (IxProd (IxDyn "T") (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxDyn "T") (IxProd (IxFin 4) (IxFin 4))) (Expr Double) ->
        Tab (IxDyn "T") (Expr Double)
      contractBatch bv tm =
        contractWith @sr $ \t ->
          sumOver $ \s0 s1 s2 s3 ->
            ind bv t s0 .* ind tm t s0 s1 .* ind tm t s1 s2 .* ind tm t s2 s3 .* ind bv t s3
      lzLog = contractBatch @LogSR bVecs tMats
      zStd = contractBatch @StandardSR (fmap exp bVecs) (fmap exp tMats)
      mapTrop = contractBatch @TropicalMaxSR bVecs tMats
   in forIx $ \(IxPair t (IxOrd col)) ->
        select (col .== 0) (lzLog ! t) (select (col .== 1) (zStd ! t) (mapTrop ! t))

-- | Batched central finite-difference verification for 11 coordinates of @A@
-- in @chainContract4@ (22 perturbations evaluated in ONE batched contraction).
chainFDBatchKernel ::
  Expr Double ->
  MatrixTab 32 4 (Expr Double) ->
  MatrixTab 4 64 (Expr Double) ->
  MatrixTab 64 4 (Expr Double) ->
  MatrixTab 4 32 (Expr Double) ->
  VectorTab 11 (Expr Double)
chainFDBatchKernel eps aMat bMat cMat dMat =
  let coords = tabFromList @(IxFin 11) [0, 7, 15, 23, 31, 45, 63, 79, 95, 111, 127 :: Expr Int64]
      bcd :: MatrixTab 4 32 (Expr Double)
      bcd = contract3 @StandardSR bMat cMat dMat
      aBatch :: Tensor3Tab 22 32 4 (Expr Double)
      aBatch = forIx $ \(IxPair (IxOrd p) (IxPair r c)) ->
        let k = select (p .< 11) p (p - 11)
            delta = select (p .< 11) eps (negate eps)
            flatIdx = ixOrd r * 4 + ixOrd c
            target = coords ! IxOrd k
         in (aMat ! IxPair r c) + select (flatIdx .== target) delta 0.0
      outBatch :: Tensor3Tab 22 32 32 (Expr Double)
      outBatch =
        contract $ \p i j ->
          sumOver $ \k -> ind aBatch p i k .* ind bcd k j
      losses =
        fmap (0.5 *) $
          contract $ \p ->
            sumOver $ \i j -> ind outBatch p i j .* ind outBatch p i j
   in forIx @(IxFin 11) $ \(IxOrd k) ->
        ((losses ! IxOrd k) - (losses ! IxOrd (k + 11))) / (2.0 * eps)

-- | Batched central finite-difference verification for 8 coordinates of the
-- Tucker core @G@ (16 perturbations evaluated in ONE batched contraction).
tuckerFDBatchKernel ::
  Expr Double ->
  Tensor3Tab 4 5 6 (Expr Double) ->
  MatrixTab 8 4 (Expr Double) ->
  MatrixTab 7 5 (Expr Double) ->
  MatrixTab 6 6 (Expr Double) ->
  VectorTab 8 (Expr Double)
tuckerFDBatchKernel eps core uMat vMat wMat =
  let coords = tabFromList @(IxFin 8) [0, 11, 25, 42, 59, 77, 93, 119 :: Expr Int64]
      gBatch :: Tab (IxProd (IxFin 16) (IxProd (IxFin 4) (IxProd (IxFin 5) (IxFin 6)))) (Expr Double)
      gBatch = forIx $ \(IxPair (IxOrd p) ijk@(IxPair i (IxPair j k))) ->
        let ci = select (p .< 8) p (p - 8)
            delta = select (p .< 8) eps (negate eps)
            flatIdx = (ixOrd i * 5 + ixOrd j) * 6 + ixOrd k
            target = coords ! IxOrd ci
         in (core ! ijk) + select (flatIdx .== target) delta 0.0
      tBatch :: Tab (IxProd (IxFin 16) (IxProd (IxFin 8) (IxProd (IxFin 7) (IxFin 6)))) (Expr Double)
      tBatch =
        contract $ \p a b c ->
          sumOver $ \i j k -> ind gBatch p i j k .* ind uMat a i .* ind vMat b j .* ind wMat c k
      losses =
        fmap (0.5 *) $
          contract $ \p ->
            sumOver $ \a b c -> ind tBatch p a b c .* ind tBatch p a b c
   in forIx @(IxFin 8) $ \(IxOrd k) ->
        ((losses ! IxOrd k) - (losses ! IxOrd (k + 8))) / (2.0 * eps)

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

  let aF32 = VS.map realToFrac aVec :: VS.Vector Float
      bF32 = VS.map realToFrac bVec :: VS.Vector Float
      cF32 = VS.map realToFrac cVec :: VS.Vector Float
      dF32 = VS.map realToFrac dVec :: VS.Vector Float
      eps = 1.0e-6 :: Double
      chainCoords = [0, 7, 15, 23, 31, 45, 63, 79, 95, 111, 127 :: Int]
      tuckerCoords = [0, 11, 25, 42, 59, 77, 93, 119 :: Int]
      nT = tnNumTemps cfg
      betas = [0.2 + 1.8 * fromIntegral k / fromIntegral (nT - 1) | k <- [0 .. nT - 1]]
      betasVec = VS.fromList betas
      dEnvT = bindDim "T" nT emptyDimEnv

  -- Execute all 4-way chain (Double + Float + AD + FD), Tucker AD + FD, and
  -- batched Potts spin-chain contractions in ONE fused multi-output call.
  outOpt64 :&: outMan64 :&: outOpt32 :&: gradA :&: chainFdVec :&: gradG :&: tuckerFdVec :&: sweepMat <-
    runTensorMultiWith
      opts
      bCfg
      dEnvT
      ( \a b c d a32 b32 c32 d32 g u v w bs ->
          chainContract4 @Double a b c d
            :&: chainContract4Manual a b c d
            :&: chainContract4 @Float a32 b32 c32 d32
            :&: chainLossGradA a b c d
            :&: chainFDBatchKernel (lit eps) a b c d
            :&: tuckerLossGradCore g u v w
            :&: tuckerFDBatchKernel (lit eps) g u v w
            :&: pottsSweepBatchKernel (lit (tnCouplingJ cfg)) (lit (tnFieldH cfg)) bs
      )
      aVec
      bVec
      cVec
      dVec
      aF32
      bF32
      cF32
      dF32
      gVec
      uVec
      vVec
      wVec
      betasVec

  let chainF64Err = VS.maximum (VS.zipWith (\x y -> abs (x - y)) outOpt64 outMan64)
      chainF32Err = VS.maximum (VS.zipWith (\x y -> abs (x - realToFrac y)) outOpt32 outOpt64)
      chainAdErr = maximum [abs ((chainFdVec VS.! k) - (gradA VS.! idx)) | (k, idx) <- zip [0 :: Int ..] chainCoords]
      tuckerAdErr = maximum [abs ((tuckerFdVec VS.! k) - (gradG VS.! idx)) | (k, idx) <- zip [0 :: Int ..] tuckerCoords]
      sweep =
        [ let beta = betasVec VS.! k
              lz = sweepMat VS.! (3 * k)
              zStd = sweepMat VS.! (3 * k + 1)
              mapVal = sweepMat VS.! (3 * k + 2)
           in IsingPoint
                { ipBeta = beta,
                  ipLogZLogSR = lz,
                  ipLogZStandardSR = log zStd,
                  ipFreeEnergy = negate lz / beta,
                  ipGroundEnergy = negate mapVal / beta
                }
          | k <- [0 .. nT - 1]
        ]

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
