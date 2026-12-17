{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

module ScaleBench.LinalgAndOpt
  ( linalgAndOptBenches,
  )
where

import Data.Bits (shiftL, testBit, xor)
import Data.Functor.Identity (Identity)
import qualified Data.Kind as K
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import Janus.Tensor
import Janus.Tensor.DSL (inputTab)
import Janus.Tensor.AD
  ( ADVal (..),
    BatchLinSolver (..),
    FFoldable (..),
    FFunctor (..),
    FTraversable (..),
    FZip (..),
    ImplicitSpec (..),
    StationaryDOFSpec (..),
    adPackTab,
    adUnpackTab,
    ffmapDefault,
    ffoldMapDefault,
    gftraverse,
    gfzipWith,
    grad,
    hvp,
    implicitDiff,
    laplacian,
    stationaryValue1Scalar,
    valueAndGrad,
  )
import ScaleBench.Common
import Text.Printf (printf)

--------------------------------------------------------------------------------
-- 8. GaussianProcess (Exact RBF GP + Cholesky MLL HKD AD + Posterior)
--------------------------------------------------------------------------------

data GPParams a (f :: K.Type -> K.Type) = GPParams
  { gpLogLen :: !(f (Expr a)),
    gpLogSigF :: !(f (Expr a)),
    gpLogSigN :: !(f (Expr a))
  }
  deriving stock (Generic)

instance FFunctor (GPParams a) where ffmap = ffmapDefault

instance FFoldable (GPParams a) where ffoldMap = ffoldMapDefault

instance FTraversable (GPParams a) where ftraverse = gftraverse

instance FZip (GPParams a) where fzipWith = gfzipWith

gpTemplate :: (BenchFloat a) => GPParams a ADVal
gpTemplate = GPParams (ADExpr 0) (ADExpr 0) (ADExpr 0)

type GPTrainIx = IxDyn "NTrain"

type GPTestIx = IxDyn "NTest"

type GPState = IxProd (IxFin 3) (IxFin 3)

gaussianProcessKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Double ->
  Tab (IxFin 4) (Expr a)
gaussianProcessKernel nTrain nTest _nSteps lrD =
  let xTrain = letTab $ forIx @GPTrainIx $ \(IxOrd i) ->
        litF (-3.0) + litF 6.0 * i64ToF i / litF (fromIntegral (max 1 (nTrain - 1)))
      yTrain = letTab $ forIx @GPTrainIx $ \(IxOrd i) ->
        let x = xTrain ! IxOrd i
         in sin (litF 1.6 * x) + litF 0.35 * cos (litF 3.1 * x) + litF 0.12 * randNormal01T (lit 77) (castT i)
      xTest = letTab $ forIx @GPTestIx $ \(IxOrd i) ->
        litF (-3.2) + litF 6.4 * i64ToF i / litF (fromIntegral (max 1 (nTest - 1)))
      rbfMat x1 x2 sf2 inv2l2 = forIx $ \(IxPair i j) ->
        let d = (x1 ! i) - (x2 ! j)
         in sf2 * exp (negate (d * d) * inv2l2)
      negMLL (GPParams (ADExpr logL) (ADExpr logSf) (ADExpr logSn)) =
        let ell = exp logL
            sf2 = exp (litF 2.0 * logSf)
            sn2 = exp (litF 2.0 * logSn) + litF 1.0e-4
            inv2l2 = litF 0.5 / (ell * ell)
            kMat = forIx @(IxProd GPTrainIx GPTrainIx) $ \(IxPair i j) ->
              let d = (xTrain ! i) - (xTrain ! j)
                  base = sf2 * exp (negate (d * d) * inv2l2)
               in base + select (ixOrd i .== ixOrd j) sn2 0
            (logDet, quad) = logdetAndInvQuadForm kMat yTrain
         in litF 0.5 * (quad + logDet + litF (fromIntegral nTrain * log (2.0 * pi)))
      initP = tabFromList @(IxFin 3) [litF (log 0.8), litF (log 0.9), litF (log 0.25)]
      initSt = forIx @GPState $ \(IxPair (IxOrd ch) j) -> select (ch .== 0) (initP ! j) 0
      stepFn t st =
        let p = adUnpackTab @(IxFin 3) @a gpTemplate (forIx @(IxFin 3) (\j -> st ! IxPair (IxConst 0) j))
            m = adUnpackTab @(IxFin 3) @a gpTemplate (forIx @(IxFin 3) (\j -> st ! IxPair (IxConst 1) j))
            v = adUnpackTab @(IxFin 3) @a gpTemplate (forIx @(IxFin 3) (\j -> st ! IxPair (IxConst 2) j))
            (lv, g) = valueAndGrad negMLL p
            (p1, m1, v1) = adAdamUpdateT @a lrD 0.9 0.999 1.0e-8 t p m v g
            pV = adPackTab @(IxFin 3) @a p1
            mV = adPackTab @(IxFin 3) @a m1
            vV = adPackTab @(IxFin 3) @a v1
            nextSt = forIx @GPState $ \(IxPair (IxOrd ch) j) ->
              select (ch .== 0) (pV ! j) (select (ch .== 1) (mV ! j) (vV ! j))
         in concatTab nextSt (forIx @IxUnit (const lv))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @GPState @IxUnit stepFn initSt
      optP = adUnpackTab @(IxFin 3) @a gpTemplate (forIx @(IxFin 3) (\j -> finalSt ! IxPair (IxConst 0) j))
      GPParams (ADExpr logLF) (ADExpr logSfF) (ADExpr logSnF) = optP
      ellF = exp logLF
      sf2F = exp (litF 2.0 * logSfF)
      sn2F = exp (litF 2.0 * logSnF) + litF 1.0e-4
      inv2l2F = litF 0.5 / (ellF * ellF)
      kOpt = forIx @(IxProd GPTrainIx GPTrainIx) $ \(IxPair i j) ->
        let d = (xTrain ! i) - (xTrain ! j)
         in sf2F * exp (negate (d * d) * inv2l2F) + select (ixOrd i .== ixOrd j) sn2F 0
      lMat = cholesky kOpt
      alpha1 = solveTriangularVec LowerTri NoTrans NonUnitDiag lMat yTrain
      alpha = solveTriangularVec LowerTri ConjTrans NonUnitDiag lMat alpha1
      kStar = rbfMat xTrain xTest sf2F inv2l2F
      muStar = vecmat alpha kStar
      vMat = solveTriangularLeft LowerTri NoTrans NonUnitDiag lMat kStar
      varMean = sumIx @GPTestIx (\j -> maxE 0 (sf2F - sumIx @GPTrainIx (\i -> let vv = vMat ! IxPair i j in vv * vv))) / litF (fromIntegral nTest)
      muRms = sqrt (dot muStar muStar / litF (fromIntegral nTest))
      nllInit = negMLL (adUnpackTab @(IxFin 3) @a gpTemplate initP)
      nllFinal = negMLL optP
   in tabFromList @(IxFin 4) [nllInit, nllFinal, muRms, varMean]

gaussianProcessBench :: BenchSpec
gaussianProcessBench =
  let nTrain = 1408
      nTest = 1408
      steps = 35
      nD = fromIntegral nTrain :: Double
      -- Per Adam step: Cholesky (N^3/3) + rev-mode Cholesky AD (~2*N^3) + kernel exp (~10*N^2)
      estFlops = fromIntegral steps * (2.33 * nD * nD * nD + 12.0 * nD * nD) + 1.33 * nD * nD * nD
      memElems = fromIntegral steps * 10.0 * nD * nD
      dEnv = bindDim "NTrain" nTrain (bindDim "NTest" nTest (bindDim "Steps" steps emptyDimEnv))
      chk v =
        printf "NLL=%.2f->%.2f muRms=%.4f varMean=%.4f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "gaussian-process",
          bsGroup = "linalg-opt",
          bsDomain = "Probabilistic ML (Exact GP + Cholesky AD)",
          bsFeatures = "cholesky, solveTriangularLeft, logdetAndInvQuadForm, HKD valueAndGrad, iterateSteps",
          bsScaleDesc = printf "NTrain=%d, NTest=%d, %d Adam MLL steps" nTrain nTest steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "gaussian-process" env dEnv emptyHostInputs (gaussianProcessKernel @Double nTrain nTest steps 0.08) chk,
          bsRunF32 = \env -> runTabBench "gaussian-process" env dEnv emptyHostInputs (gaussianProcessKernel @Float nTrain nTest steps 0.08) chk
        }

--------------------------------------------------------------------------------
-- 9. QuantumSpinChain (Complex Hermitian eigh/eigvalsh + Wirtinger AD)
--------------------------------------------------------------------------------

data SpinChainParams a (f :: K.Type -> K.Type) = SpinChainParams
  { scpJxy :: !(f (Expr a)),
    scpJz :: !(f (Expr a)),
    scpDM :: !(f (Expr a)),
    scpField :: !(f (Expr a))
  }
  deriving stock (Generic)

instance FFunctor (SpinChainParams a) where ffmap = ffmapDefault

instance FFoldable (SpinChainParams a) where ffoldMap = ffoldMapDefault

instance FTraversable (SpinChainParams a) where ftraverse = gftraverse

instance FZip (SpinChainParams a) where fzipWith = gfzipWith

type HilbIx = IxDyn "Hilb"

type HilbMat = IxProd HilbIx HilbIx

buildSpinChainBasis :: forall a. (BenchFloat a) => Int -> (VS.Vector a, VS.Vector a, VS.Vector a, VS.Vector a)
buildSpinChainBasis nSites =
  let dim = 1 `shiftL` nSites
      entry r c =
        let (hz, hf) =
              if r == c
                then
                  let sz i = if testBit r i then 0.5 else -0.5 :: Double
                      zz = sum [sz i * sz ((i + 1) `mod` nSites) | i <- [0 .. nSites - 1]]
                      mag = sum [sz i | i <- [0 .. nSites - 1]]
                   in (zz, mag)
                else (0.0, 0.0)
            (hxy, hdmIm) =
              foldr
                ( \i (accXY, accDM) ->
                    let j = (i + 1) `mod` nSites
                        bi = testBit r i
                        bj = testBit r j
                        flipped = r `xor` (1 `shiftL` i) `xor` (1 `shiftL` j)
                     in if bi /= bj && flipped == c
                          then (accXY + 0.5, accDM + if bi && not bj then 0.5 else -0.5)
                          else (accXY, accDM)
                )
                (0.0, 0.0)
                [0 .. nSites - 1]
         in (fromD @a hxy, fromD @a hz, fromD @a hdmIm, fromD @a hf)
      gen f = VS.generate (dim * dim) (\idx -> let (r, c) = idx `quotRem` dim in f (entry r c))
   in (gen (\(a, _, _, _) -> a), gen (\(_, b, _, _) -> b), gen (\(_, _, c, _) -> c), gen (\(_, _, _, d) -> d))

quantumSpinChainKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Tab (IxFin 4) (Expr a)
quantumSpinChainKernel nSweep =
  let hXY = inputTab @HilbMat @a "hXY"
      hZ = inputTab @HilbMat @a "hZ"
      hDM = inputTab @HilbMat @a "hDM"
      hF = inputTab @HilbMat @a "hF"
      buildH (SpinChainParams (ADExpr jxy) (ADExpr jz) (ADExpr dm) (ADExpr hf)) =
        forIx @HilbMat $ \ij ->
          mkComplexT (jxy * (hXY ! ij) + jz * (hZ ! ij) - hf * (hF ! ij)) (dm * (hDM ! ij))
      p0 = SpinChainParams (ADExpr (litF 1.0)) (ADExpr (litF 0.75)) (ADExpr (litF 0.45)) (ADExpr (litF 0.35))
      hMat = buildH p0
      (w, q) = eigh hMat
      hq = matmul hMat q
      eigRes = sqrt (sumIx @HilbMat (\ij@(IxPair _ c) -> magSqT ((hq ! ij) - (q ! ij) * mkComplexT (w ! c) 0)))
      -- Wirtinger AD through complex Hermitian eigvalsh
      gParams = grad (\p -> eigvalsh (buildH p) ! IxOrd 0) p0
      gNorm = adNormT @a gParams
      -- Sweep Jz via iterateSteps
      stepFn t _st =
        let jzT = litF (-1.0) + litF 2.5 * i64ToF t / litF (fromIntegral (max 1 (nSweep - 1)))
            evals = eigvalsh (buildH (SpinChainParams (ADExpr (litF 1.0)) (ADExpr jzT) (ADExpr (litF 0.45)) (ADExpr (litF 0.35))))
            e0 = evals ! IxOrd 0
            gap = (evals ! IxOrd 1) - e0
         in concatTab (tabFromList @(IxFin 2) [e0, gap]) (forIx @IxUnit (const e0))
      (sweepEnd, _) = iterateSteps @(IxDyn "Sweep") @(IxFin 2) @IxUnit stepFn (tabFromList @(IxFin 2) [0, 0])
   in tabFromList @(IxFin 4) [w ! IxOrd 0, eigRes, gNorm, sweepEnd ! IxConst 1]

quantumSpinChainBench :: BenchSpec
quantumSpinChainBench =
  let nSites = 9 -- dim = 512
      dim = 1 `shiftL` nSites
      nSweep = 30
      dD = fromIntegral dim :: Double
      -- Complex Hermitian eigh ~ 36 * N^3 real FLOPs (Householder + QR + backtransform); eigvalsh ~ 16 * N^3; Wirtinger AD calls eigh; plus complex matmul 8*N^3
      estFlops = (2.0 * 36.0 + 8.0 + fromIntegral nSweep * 16.0) * dD * dD * dD
      memElems = (fromIntegral nSweep + 4.0) * 8.0 * dD * dD
      dEnv = bindDim "Hilb" dim (bindDim "Sweep" nSweep emptyDimEnv)
      mkInputs :: forall a. (BenchFloat a) => HostInputMap
      mkInputs =
        let (vxy, vz, vdm, vf) = buildSpinChainBasis @a nSites
         in bindHostInput @HilbMat "hXY" vxy $
              bindHostInput @HilbMat "hZ" vz $
                bindHostInput @HilbMat "hDM" vdm $
                  bindHostInput @HilbMat "hF" vf emptyHostInputs
      chk v =
        printf "E0=%.4f eigRes=%.2e |g|=%.4f gapEnd=%.4f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "quantum-spin-chain",
          bsGroup = "linalg-opt",
          bsDomain = "Quantum Many-Body (Complex eigh + Wirtinger AD)",
          bsFeatures = "Complex a, complex Hermitian eigh/eigvalsh, Wirtinger AD, complex matmul",
          bsScaleDesc = printf "L=%d spins (dim=%d), eigh + Wirtinger AD + %d-pt Jz sweep" nSites dim nSweep,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "quantum-spin-chain" env dEnv (mkInputs @Double) (quantumSpinChainKernel @Double nSweep) chk,
          bsRunF32 = \env -> runTabBench "quantum-spin-chain" env dEnv (mkInputs @Float) (quantumSpinChainKernel @Float nSweep) chk
        }

--------------------------------------------------------------------------------
-- 10. BilevelRidge (Envelope Theorem, Schur-Complement DOF & Implicit AD)
--------------------------------------------------------------------------------

type BRTrIx = IxDyn "NTr"

type BRValIx = IxDyn "NVal"

type BRFeatIx = IxDyn "NF"

type BRState = IxProd (IxFin 3) BRFeatIx

bilevelRidgeKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Int ->
  Double ->
  Tab (IxFin 4) (Expr a)
bilevelRidgeKernel nTr nVal nFeat _nSteps lrD =
  let invTr = litF @a (1.0 / fromIntegral nTr)
      invVal = litF @a (1.0 / fromIntegral nVal)
      xTr = letTab $ forIx @(IxProd BRTrIx BRFeatIx) $ \(IxPair (IxOrd i) (IxOrd j)) ->
        randNormal01T (lit 301) (castT (i * lit (fromIntegral nFeat) + j))
      xVal = letTab $ forIx @(IxProd BRValIx BRFeatIx) $ \(IxPair (IxOrd i) (IxOrd j)) ->
        randNormal01T (lit 302) (castT (i * lit (fromIntegral nFeat) + j))
      wTrue = letTab $ forIx @BRFeatIx $ \(IxOrd j) ->
        select (j .< lit (fromIntegral (nFeat `div` 4))) (litF 1.2 * sin (i64ToF (j + 1))) 0
      yTr = letTab $ forIx @BRTrIx $ \(IxOrd i) ->
        (matvec xTr wTrue ! IxOrd i) + litF 0.35 * randNormal01T (lit 303) (castT i)
      yVal = letTab $ forIx @BRValIx $ \(IxOrd i) ->
        (matvec xVal wTrue ! IxOrd i) + litF 0.35 * randNormal01T (lit 304) (castT i)
      innerObj rho w =
        let predTr = matvec xTr w
            dataLoss = sumIx @BRTrIx (\i -> let r = (predTr ! i) - (yTr ! i) in log (cosh (clampE (litF (-15.0)) (litF 15.0) r))) * invTr
            regLoss = litF 0.5 * sumIx @BRFeatIx (\j -> exp (rho ! j) * (w ! j) * (w ! j))
         in dataLoss + regLoss
      innerGradW rho w =
        let predTr = matvec xTr w
            th = forIx @BRTrIx (\i -> tanh ((predTr ! i) - (yTr ! i)))
            xtTh = vecmat th xTr
         in forIx @BRFeatIx (\j -> (xtTh ! j) * invTr + exp (rho ! j) * (w ! j))
      innerHessW rho w =
        let predTr = matvec xTr w
            sech2 = forIx @BRTrIx (\i -> let t = tanh ((predTr ! i) - (yTr ! i)) in 1 - t * t)
            wxTr = forIx @(IxProd BRTrIx BRFeatIx) (\(IxPair i b) -> (sech2 ! i) * (xTr ! IxPair i b))
            xtwx = matmul (transposeTab xTr) wxTr
         in forIx @(IxProd BRFeatIx BRFeatIx) $ \ab@(IxPair a b) ->
              (xtwx ! ab) * invTr + select (ixOrd a .== ixOrd b) (exp (rho ! a) + litF 1.0e-3) 0
      innerNewton rho =
        let xtx = matmul (transposeTab xTr) xTr
            h0 = forIx @(IxProd BRFeatIx BRFeatIx) $ \ab@(IxPair a b) ->
              (xtx ! ab) * invTr + select (ixOrd a .== ixOrd b) (exp (rho ! a) + litF 1.0e-3) 0
            rhs0 = fmap (* invTr) (vecmat yTr xTr)
            w0 = choleskySolve h0 rhs0
         in fst $
              iterateStepsWithHNodes @(IxFin 4)
                ( \_ (HTCons xC (HTCons yC (HTCons rC HTNil))) wCur ->
                    let pC = matvec xC wCur
                        th = forIx @BRTrIx (\i -> tanh ((pC ! i) - (yC ! i)))
                        g = forIx @BRFeatIx (\j -> (vecmat th xC ! j) * invTr + exp (rC ! j) * (wCur ! j))
                        s2 = forIx @BRTrIx (\i -> let t = tanh ((pC ! i) - (yC ! i)) in 1 - t * t)
                        wx = forIx @(IxProd BRTrIx BRFeatIx) (\(IxPair i b) -> (s2 ! i) * (xC ! IxPair i b))
                        xtwx = matmul (transposeTab xC) wx
                        h = forIx @(IxProd BRFeatIx BRFeatIx) (\ab@(IxPair a b) -> (xtwx ! ab) * invTr + select (ixOrd a .== ixOrd b) (exp (rC ! a) + litF 1.0e-3) 0)
                        d = choleskySolve h g
                        wNext = forIx @BRFeatIx (\j -> (wCur ! j) - (d ! j))
                     in concatTab wNext (forIx @IxUnit (const 0))
                )
                (HTCons xTr (HTCons yTr (HTCons rho HTNil)))
                w0
      innerSolveImp rho0 =
        implicitDiff
          (\(HTCons rho HTNil) -> innerNewton rho)
          ImplicitSpec
            { impName = "bench_bilevel_wstar",
              impResidual = \(HTCons rho HTNil) w -> innerGradW rho w,
              impLinSolve = \(HTCons rho HTNil) w rhs -> choleskySolve (innerHessW rho w) rhs,
              impAdjSolve = \(HTCons rho HTNil) w barW -> choleskySolve (innerHessW rho w) barW,
              impBatchLinSolve =
                Just $
                  BatchLinSolver $ \(HTCons rho HTNil) w rhsBatch ->
                    transposeTab (choleskySolveMat (innerHessW rho w) (transposeTab rhsBatch))
            }
          (HTCons rho0 HTNil)
      valMSE rho =
        let wStar = innerSolveImp rho
            predVal = matvec xVal wStar
         in litF 0.5 * sumIx @BRValIx (\i -> let d = (predVal ! i) - (yVal ! i) in d * d) * invVal
      -- Envelope theorem + Schur-complement 2nd-order probe
      statEnergy =
        let dofSpec :: StationaryDOFSpec '[ '(BRFeatIx, a)] BRFeatIx a IxUnit a
            dofSpec =
              StationaryDOFScalar
                { sdofGradZ = Just (\(HTCons rho HTNil) w -> innerGradW rho w),
                  sdofBatchNegHessSolve = \(HTCons rho HTNil) w rhsBatch ->
                    transposeTab (choleskySolveMat (innerHessW rho w) (transposeTab (fmap negate rhsBatch)))
                }
         in stationaryValue1Scalar "bench_bilevel_energy" innerObj innerSolveImp (Just dofSpec)
      rhoInit = forIx @BRFeatIx (const (litF @a (-1.0)))
      initSt = forIx @BRState $ \(IxPair (IxOrd ch) j) -> select (ch .== 0) (rhoInit ! j) 0
      stepFn t st =
        let rho = forIx @BRFeatIx (\j -> st ! IxPair (IxConst 0) j)
            m = forIx @BRFeatIx (\j -> st ! IxPair (IxConst 1) j)
            v = forIx @BRFeatIx (\j -> st ! IxPair (IxConst 2) j)
            (lv, g) = valueAndGrad valMSE rho
            (rho1, m1, v1) = adAdamUpdateT @a lrD 0.9 0.999 1.0e-8 t rho m v g
            rhoC = forIx @BRFeatIx (\j -> clampE (litF (-5.0)) (litF 5.0) (rho1 ! j))
            nextSt = forIx @BRState $ \(IxPair (IxOrd ch) j) ->
              select (ch .== 0) (rhoC ! j) (select (ch .== 1) (m1 ! j) (v1 ! j))
         in concatTab nextSt (forIx @IxUnit (const lv))
      (finalSt, _) = iterateSteps @(IxDyn "Steps") @BRState @IxUnit stepFn initSt
      rhoOpt = forIx @BRFeatIx (\j -> finalSt ! IxPair (IxConst 0) j)
      mse0 = valMSE rhoInit
      mseEnd = valMSE rhoOpt
      lapVal = laplacian statEnergy rhoOpt
      hvpV = hvp statEnergy rhoOpt (forIx @BRFeatIx (const 1))
   in tabFromList @(IxFin 4) [mse0, mseEnd, lapVal, sqrt (dot hvpV hvpV)]

bilevelRidgeBench :: BenchSpec
bilevelRidgeBench =
  let nTr = 4096
      nVal = 4096
      nFeat = 256
      steps = 60
      nD = fromIntegral nTr :: Double
      fD = fromIntegral nFeat :: Double
      -- Per outer step: 5x (X^T W X: 2*N*F^2 + Cholesky F^3/3) + implicit adjoint solve
      estFlops = fromIntegral steps * (6.0 * (2.0 * nD * fD * fD + 0.33 * fD * fD * fD)) + 2.0 * fD * fD * fD
      memElems = fromIntegral steps * 12.0 * (nD * fD + fD * fD)
      dEnv = bindDim "NTr" nTr (bindDim "NVal" nVal (bindDim "NF" nFeat (bindDim "Steps" steps emptyDimEnv)))
      chk v =
        printf "valMSE=%.4f->%.4f lap=%.3e |hvp|=%.3e" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "bilevel-ridge",
          bsGroup = "linalg-opt",
          bsDomain = "Bilevel Opt (Implicit & Envelope AD)",
          bsFeatures = "implicitDiff, stationaryValue1Scalar, laplacian, hvp, choleskySolveMat",
          bsScaleDesc = printf "NTr=%d, NVal=%d, NFeat=%d, %d hypergrad steps" nTr nVal nFeat steps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "bilevel-ridge" env dEnv emptyHostInputs (bilevelRidgeKernel @Double nTr nVal nFeat steps 0.2) chk,
          bsRunF32 = \env -> runTabBench "bilevel-ridge" env dEnv emptyHostInputs (bilevelRidgeKernel @Float nTr nVal nFeat steps 0.2) chk
        }

--------------------------------------------------------------------------------
-- 11. Regression (RBF Kernel Ridge + Fourier Basis Ridge via LU solveLinear)
--------------------------------------------------------------------------------

type RegTrIx = IxDyn "NTr"

type RegEvIx = IxDyn "NEv"

type RegBasIx = IxDyn "NBas"

regressionKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Tab (IxFin 4) (Expr a)
regressionKernel _nTr nEv _nBas =
  let trueF x = x + sin (litF 20.0 * x)
      xsTr = letTab $ forIx @RegTrIx (\i -> randUniform01T (lit 11) (castT (ixOrd i)))
      ysTr = letTab $ forIx @RegTrIx (\i -> trueF (xsTr ! i) + litF 0.1 * randNormal01T (lit 12) (castT (ixOrd i)))
      xsEv = letTab $ forIx @RegEvIx (\(IxOrd i) -> i64ToF i / litF (fromIntegral (max 1 (nEv - 1))))
      ysEv = letTab (fmap trueF xsEv)
      ell = litF @a 0.08
      inv2l2 = litF @a 0.5 / (ell * ell)
      rbfGram = forIx @(IxProd RegTrIx RegTrIx) $ \(IxPair i j) ->
        let d = (xsTr ! i) - (xsTr ! j)
         in exp (negate (d * d) * inv2l2) + select (ixOrd i .== ixOrd j) (litF 1.0e-3) 0
      alpha = solveLinear rbfGram ysTr
      kEv = forIx @(IxProd RegEvIx RegTrIx) $ \(IxPair i j) ->
        let d = (xsEv ! i) - (xsTr ! j)
         in exp (negate (d * d) * inv2l2)
      predRbf = matvec kEv alpha
      rbfRmse = sqrt (sumIx @RegEvIx (\i -> let d = (predRbf ! i) - (ysEv ! i) in d * d) / litF (fromIntegral nEv))
      -- Fourier basis ridge: (Phi^T Phi + lambda I) w = Phi^T y
      mkPhi xs = forIx $ \(IxPair i (IxOrd j)) ->
        let x = xs ! i
            ang = litF pi * i64ToF (quotT j 2) * x
            trigF = select (remT j 2 .== 0) (sin ang) (cos ang)
         in select (j .== 0) 1 (select (j .== 1) x trigF)
      phiTr :: Tab (IxProd RegTrIx RegBasIx) (Expr a)
      phiTr = letTab (mkPhi xsTr)
      phiT = transposeTab phiTr
      gramB = liftA2 (+) (matmul phiT phiTr) (fmap (litF 1.0e-2 *) (eyeTab @RegBasIx @a))
      wBas = solveLinear gramB (matvec phiT ysTr)
      phiEv :: Tab (IxProd RegEvIx RegBasIx) (Expr a)
      phiEv = mkPhi xsEv
      predBas = matvec phiEv wBas
      basRmse = sqrt (sumIx @RegEvIx (\i -> let d = (predBas ! i) - (ysEv ! i) in d * d) / litF (fromIntegral nEv))
   in tabFromList @(IxFin 4) [rbfRmse, basRmse, sqrt (dot alpha alpha), sqrt (dot wBas wBas)]

regressionBench :: BenchSpec
regressionBench =
  let nTr = 6144
      nEv = 4096
      nBas = 512
      nD = fromIntegral nTr :: Double
      eD = fromIntegral nEv :: Double
      bD = fromIntegral nBas :: Double
      -- LU solveLinear (2/3 * N^3) + RBF exp (10*N^2) + Phi^T Phi (2*N*B^2) + basis LU (2/3*B^3)
      estFlops = 0.67 * nD * nD * nD + 10.0 * nD * (nD + eD) + 2.0 * nD * bD * bD + 0.67 * bD * bD * bD
      memElems = 4.0 * nD * nD + 2.0 * eD * nD + 4.0 * nD * bD
      dEnv = bindDim "NTr" nTr (bindDim "NEv" nEv (bindDim "NBas" nBas emptyDimEnv))
      chk v =
        printf "rbfRMSE=%.4f basRMSE=%.4f |a|=%.2f |w|=%.2f" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2)) (toD (v VS.! 3))
   in BenchSpec
        { bsName = "regression",
          bsGroup = "linalg-opt",
          bsDomain = "Kernel & Basis Ridge Regression",
          bsFeatures = "solveLinear (LU partial pivoting), RBF Gram exp, matmul, transposeTab, PRNG",
          bsScaleDesc = printf "NTr=%d, NEv=%d, NBas=%d" nTr nEv nBas,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "regression" env dEnv emptyHostInputs (regressionKernel @Double nTr nEv nBas) chk,
          bsRunF32 = \env -> runTabBench "regression" env dEnv emptyHostInputs (regressionKernel @Float nTr nEv nBas) chk
        }

--------------------------------------------------------------------------------
-- 12. KalmanFilter (Parallel Associative Scan Kalman Filter + Innovation AD)
--------------------------------------------------------------------------------

data Kalman2DElem a f = Kalman2DElem
  { kfA00 :: !(f a),
    kfA01 :: !(f a),
    kfA10 :: !(f a),
    kfA11 :: !(f a),
    kfB0 :: !(f a),
    kfB1 :: !(f a),
    kfC00 :: !(f a),
    kfC01 :: !(f a),
    kfC11 :: !(f a),
    kfEta0 :: !(f a),
    kfEta1 :: !(f a),
    kfJ00 :: !(f a),
    kfJ01 :: !(f a),
    kfJ11 :: !(f a)
  }
  deriving stock (Generic)

deriving stock instance (Eq a) => Eq (Kalman2DElem a Identity)

instance (TensorScalar a) => JanusStruct (Kalman2DElem a)

instance (BenchFloat a) => Semigroup (Kalman2DElem a Expr) where
  e1 <> e2 =
    let d00 = 1 + kfC00 e1 * kfJ00 e2 + kfC01 e1 * kfJ01 e2
        d01 = kfC00 e1 * kfJ01 e2 + kfC01 e1 * kfJ11 e2
        d10 = kfC01 e1 * kfJ00 e2 + kfC11 e1 * kfJ01 e2
        d11 = 1 + kfC01 e1 * kfJ01 e2 + kfC11 e1 * kfJ11 e2
        invDet = 1 / (d00 * d11 - d01 * d10)
        m00 = d11 * invDet
        m01 = negate d01 * invDet
        m10 = negate d10 * invDet
        m11 = d00 * invDet
        t00 = kfA00 e2 * m00 + kfA01 e2 * m10
        t01 = kfA00 e2 * m01 + kfA01 e2 * m11
        t10 = kfA10 e2 * m00 + kfA11 e2 * m10
        t11 = kfA10 e2 * m01 + kfA11 e2 * m11
        a00 = t00 * kfA00 e1 + t01 * kfA10 e1
        a01 = t00 * kfA01 e1 + t01 * kfA11 e1
        a10 = t10 * kfA00 e1 + t11 * kfA10 e1
        a11 = t10 * kfA01 e1 + t11 * kfA11 e1
        u0 = kfB0 e1 + kfC00 e1 * kfEta0 e2 + kfC01 e1 * kfEta1 e2
        u1 = kfB1 e1 + kfC01 e1 * kfEta0 e2 + kfC11 e1 * kfEta1 e2
        b0 = t00 * u0 + t01 * u1 + kfB0 e2
        b1 = t10 * u0 + t11 * u1 + kfB1 e2
        w00 = t00 * kfC00 e1 + t01 * kfC01 e1
        w01 = t00 * kfC01 e1 + t01 * kfC11 e1
        w10 = t10 * kfC00 e1 + t11 * kfC01 e1
        w11 = t10 * kfC01 e1 + t11 * kfC11 e1
        c00 = w00 * kfA00 e2 + w01 * kfA01 e2 + kfC00 e2
        c01 = litF 0.5 * ((w00 * kfA10 e2 + w01 * kfA11 e2) + (w10 * kfA00 e2 + w11 * kfA01 e2)) + kfC01 e2
        c11 = w10 * kfA10 e2 + w11 * kfA11 e2 + kfC11 e2
        s00 = m00 * kfJ00 e2 + m10 * kfJ01 e2
        s01 = litF 0.5 * ((m00 * kfJ01 e2 + m10 * kfJ11 e2) + (m01 * kfJ00 e2 + m11 * kfJ01 e2))
        s11 = m01 * kfJ01 e2 + m11 * kfJ11 e2
        p00 = s00 * kfA00 e1 + s01 * kfA10 e1
        p01 = s00 * kfA01 e1 + s01 * kfA11 e1
        p10 = s01 * kfA00 e1 + s11 * kfA10 e1
        p11 = s01 * kfA01 e1 + s11 * kfA11 e1
        j00 = kfJ00 e1 + kfA00 e1 * p00 + kfA10 e1 * p10
        j01 = kfJ01 e1 + litF 0.5 * ((kfA00 e1 * p01 + kfA10 e1 * p11) + (kfA01 e1 * p00 + kfA11 e1 * p10))
        j11 = kfJ11 e1 + kfA01 e1 * p01 + kfA11 e1 * p11
        v0 = kfEta0 e2 - (kfJ00 e2 * kfB0 e1 + kfJ01 e2 * kfB1 e1)
        v1 = kfEta1 e2 - (kfJ01 e2 * kfB0 e1 + kfJ11 e2 * kfB1 e1)
        mv0 = m00 * v0 + m10 * v1
        mv1 = m01 * v0 + m11 * v1
        eta0 = kfEta0 e1 + kfA00 e1 * mv0 + kfA10 e1 * mv1
        eta1 = kfEta1 e1 + kfA01 e1 * mv0 + kfA11 e1 * mv1
     in Kalman2DElem a00 a01 a10 a11 b0 b1 c00 c01 c11 eta0 eta1 j00 j01 j11

instance (BenchFloat a) => Monoid (Kalman2DElem a Expr) where
  mempty = Kalman2DElem 1 0 0 1 0 0 0 0 0 0 0 0 0 0

type KFTIx = IxDyn "T"

kalmanFilterKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Tab (IxFin 4) (Expr a)
kalmanFilterKernel nT =
  let dt = litF @a 0.25
      dt2 = dt * dt
      dt3 = litF 0.5 * dt2 * dt
      dt4 = litF 0.25 * dt2 * dt2
      -- Long 1D noisy radar track generated in-kernel (top-level 1D scans avoid nested forIx index-var bug)
      obsX = letTab $ forIx @KFTIx $ \(IxOrd t) ->
        litF 10.0 * sin (litF 0.01 * i64ToF t) + litF 0.55 * randNormal01T (lit 401) (castT t)
      obsY = letTab $ forIx @KFTIx $ \(IxOrd t) ->
        litF 10.0 * cos (litF 0.008 * i64ToF t) + litF 0.55 * randNormal01T (lit 402) (castT t)
      -- 1. Primal parallel associative-scan Kalman filter across T steps (2 axes)
      qVar0 = litF @a (0.12 * 0.12)
      rVar0 = litF @a (0.55 * 0.55)
      runParallelFilter qVar rVar obsTab =
        let q00 = qVar * dt4
            q01 = qVar * dt3
            q11 = qVar * dt2
            invR = 1 / rVar
            mkElem y =
              let s = q00 + rVar
                  k0 = q00 / s
                  k1 = q01 / s
                  a00 = 1 - k0
                  a01 = dt * (1 - k0)
                  a10 = negate k1
                  a11 = 1 - k1 * dt
                  b0 = k0 * y
                  b1 = k1 * y
                  c00 = (1 - k0) * q00
                  c01 = (1 - k0) * q01
                  c11 = q11 - k1 * q01
                  eta0 = invR * y
                  eta1 = invR * dt * y
                  j00 = invR
                  j01 = invR * dt
                  j11 = invR * dt2
               in Kalman2DElem a00 a01 a10 a11 b0 b1 c00 c01 c11 eta0 eta1 j00 j01 j11
            scanned = assocScan (forIx @KFTIx (\t -> mkElem (obsTab ! t)))
         in sumIx @KFTIx $ \(IxOrd t) ->
              let prev = scanned ! IxOrd (select (t .> 0) (t - 1) 0)
                  predPos = select (t .> 0) (kfB0 prev + dt * kfB1 prev) 0
                  predVar = select (t .> 0) (kfC00 prev + litF 2.0 * dt * kfC01 prev + dt2 * kfC11 prev + q00 + rVar) (q00 + rVar)
                  innov = (obsTab ! IxOrd t) - predPos
               in litF 0.5 * (log (maxE epsClamp predVar) + innov * innov / maxE epsClamp predVar)
      p0 = tabFromList @(IxFin 2) [litF (log (0.12 * 0.12)), litF (log (0.55 * 0.55))]
      -- Repeat across nSweeps tracks via iterateSteps so runtime hits ~10s without exceeding 4 GiB GPU VRAM
      sweepStep sIdx st =
        let sh = litF 0.01 * i64ToF sIdx
            obsXs = forIx @KFTIx (\t -> (obsX ! t) + sh)
            obsYs = forIx @KFTIx (\t -> (obsY ! t) - sh)
            nllS = (runParallelFilter qVar0 rVar0 obsXs + runParallelFilter qVar0 rVar0 obsYs) / litF (fromIntegral nT)
            diffNLLS pVec =
              let qVar = exp (pVec ! IxConst 0)
                  rVar = exp (pVec ! IxConst 1)
                  q00 = qVar * dt4
                  gain = q00 / (q00 + rVar)
                  aCoef = 1 - gain
                  runAxis oT =
                    let aSeq = forIx @KFTIx (const aCoef)
                        bSeq = forIx @KFTIx (\t -> gain * (oT ! t))
                        est = koggeStoneAffineScan aSeq bSeq
                     in sumIx @KFTIx $ \(IxOrd t) ->
                          let predP = select (t .> 0) (est ! IxOrd (select (t .> 0) (t - 1) 0)) 0
                              innov = (oT ! IxOrd t) - predP
                              sVar = q00 + rVar
                           in litF 0.5 * (log (maxE epsClamp sVar) + innov * innov / maxE epsClamp sVar)
               in (runAxis obsXs + runAxis obsYs) / litF (fromIntegral nT)
            (_, gP) = valueAndGrad diffNLLS p0
            nextAcc = tabFromList @(IxFin 4) [nllS, gP ! IxConst 0, gP ! IxConst 1, (st ! IxConst 3) + sqrt (dot gP gP)]
         in concatTab nextAcc (forIx @IxUnit (const nllS))
      (endSt, _) = iterateSteps @(IxDyn "Sweeps") @(IxFin 4) @IxUnit sweepStep (tabFromList @(IxFin 4) [0, 0, 0, 0])
   in endSt

kalmanFilterBench :: BenchSpec
kalmanFilterBench =
  let nT = 524288
      nSweeps = 32
      totalPts = fromIntegral nT * fromIntegral nSweeps :: Double
      estFlops = 2.0 * totalPts * (240.0 + 720.0)
      memElems = 2.0 * totalPts * (14.0 * 4.0 + 2.0 * 38.0)
      dEnv = bindDim "T" nT (bindDim "Sweeps" nSweeps emptyDimEnv)
      chk v =
        printf "NLL=%.4f g=(%.3e,%.3e)" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "kalman-filter",
          bsGroup = "linalg-opt",
          bsDomain = "State Estimation (Parallel Assoc-Scan KF + AD)",
          bsFeatures = "14-field JanusStruct Monoid assocScan + koggeStoneAffineScan AD",
          bsScaleDesc = printf "T=%d steps x %d tracks, 2 axes (assocScan + affine-scan AD)" nT nSweeps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Memory-BW",
          bsRunF64 = \env -> runTabBench "kalman-filter" env dEnv emptyHostInputs (kalmanFilterKernel @Double nT) chk,
          bsRunF32 = \env -> runTabBench "kalman-filter" env dEnv emptyHostInputs (kalmanFilterKernel @Float nT) chk
        }

--------------------------------------------------------------------------------
-- 13. LQRControl (Finite-Horizon Dense Riccati Recursion + Cost-Weight AD)
--------------------------------------------------------------------------------

type LQRStIx = IxDyn "NX"

type LQRCtIx = IxDyn "NU"

type LQRPMat = IxProd LQRStIx LQRStIx

lqrControlKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Tab (IxFin 4) (Expr a)
lqrControlKernel nx nu _horizon =
  let dt = litF @a 0.05
      -- Stable coupled chain dynamics A (NX x NX) and actuation B (NX x NU)
      aMat = letTab $ forIx @LQRPMat $ \(IxPair (IxOrd r) (IxOrd c)) ->
        let diff = r - c
         in select (r .== c) (litF 0.96) (select (diff .== 1) (litF 0.04 * dt) (select (diff .== (-1)) (litF (-0.04) * dt) 0))
      aT = letTab (transposeTab aMat)
      bMat = letTab $ forIx @(IxProd LQRStIx LQRCtIx) $ \(IxPair (IxOrd r) (IxOrd c)) ->
        let stride = lit (fromIntegral (max 1 (nx `div` max 1 nu)))
         in select ((r `quotT` stride) .== c) (litF 0.25 * dt) (litF 0.02 * dt * sin (i64ToF (r + c + 1)))
      bT = letTab (transposeTab bMat)
      x0 = letTab $ forIx @LQRStIx (\(IxOrd i) -> litF 0.5 * cos (litF 0.3 * i64ToF i))
      riccatiOne qMat rMat pMat =
        let pA = matmul pMat aMat
            pB = matmul pMat bMat
            sMat = liftA2 (+) rMat (matmul bT pB)
            btPa = matmul bT pA
            kGain = choleskySolveMat sMat btPa
            atPa = matmul aT pA
            atPbK = matmul (transposeTab btPa) kGain
         in forIx @LQRPMat (\ij -> (qMat ! ij) + (atPa ! ij) - (atPbK ! ij))
      -- 1. Long-horizon primal Riccati recursion via iterateSteps
      qMat0 = forIx @LQRPMat (\(IxPair i j) -> select (ixOrd i .== ixOrd j) (litF 4.0 * (1 + litF 0.1 * i64ToF (ixOrd i))) 0)
      rMat0 = forIx @(IxProd LQRCtIx LQRCtIx) (\(IxPair i j) -> select (ixOrd i .== ixOrd j) (litF 0.2) 0)
      (p0Long, _) =
        iterateSteps @(IxDyn "Horizon") @LQRPMat @IxUnit
          (\_ pMat -> concatTab (riccatiOne qMat0 rMat0 pMat) (forIx @IxUnit (const 0)))
          qMat0
      costLong = dot x0 (matvec p0Long x0)
      -- 2. Differentiable finite-step Riccati cost-weight AD (6 unrolled steps)
      diffBellman wVec =
        let qScale = exp (wVec ! IxConst 0)
            rScale = exp (wVec ! IxConst 1)
            qM = forIx @LQRPMat (\(IxPair i j) -> select (ixOrd i .== ixOrd j) (qScale * (1 + litF 0.1 * i64ToF (ixOrd i))) 0)
            rM = forIx @(IxProd LQRCtIx LQRCtIx) (\(IxPair i j) -> select (ixOrd i .== ixOrd j) rScale 0)
            pFinal = foldl (\p _ -> letTab (riccatiOne qM rM p)) qM [1 :: Int .. 2]
         in dot x0 (matvec pFinal x0)
      w0 = tabFromList @(IxFin 2) [litF (log 4.0), litF (log 0.2)]
      (_, gW) = valueAndGrad diffBellman w0
   in tabFromList @(IxFin 4) [costLong, gW ! IxConst 0, gW ! IxConst 1, sqrt (dot gW gW)]

lqrControlBench :: BenchSpec
lqrControlBench =
  let nx = 256
      nu = 64
      horizon = 4000
      nxD = fromIntegral nx :: Double
      nuD = fromIntegral nu :: Double
      stepFlops = 4.0 * nxD * nxD * nxD + 6.0 * nxD * nxD * nuD + 4.0 * nxD * nuD * nuD + 0.33 * nuD * nuD * nuD
      estFlops = (fromIntegral horizon + 6.0) * stepFlops
      memElems = (fromIntegral horizon + 6.0) * (12.0 * nxD * nxD + 8.0 * nxD * nuD)
      dEnv = bindDim "NX" nx (bindDim "NU" nu (bindDim "Horizon" horizon emptyDimEnv))
      chk v =
        printf "bellmanCost=%.4f g=(%.4f,%.4f)" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "lqr-control",
          bsGroup = "linalg-opt",
          bsDomain = "Optimal Control (Dense Riccati + Cost AD)",
          bsFeatures = "choleskySolveMat, matmul, iterateSteps, finite-step Riccati AD",
          bsScaleDesc = printf "NX=%d, NU=%d, Horizon=%d + 2-step AD" nx nu horizon,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "lqr-control" env dEnv emptyHostInputs (lqrControlKernel @Double nx nu horizon) chk,
          bsRunF32 = \env -> runTabBench "lqr-control" env dEnv emptyHostInputs (lqrControlKernel @Float nx nu horizon) chk
        }

--------------------------------------------------------------------------------
-- 14. OptimalTransport (Log-Domain Sinkhorn-Knopp + Differentiable OT Flow)
--------------------------------------------------------------------------------

type OTPtIx = IxDyn "N"

type OTCostMat = IxProd OTPtIx OTPtIx

type OTPts = IxProd OTPtIx (IxFin 2)

optimalTransportKernel ::
  forall a.
  (BenchFloat a) =>
  Int ->
  Int ->
  Int ->
  Double ->
  Double ->
  Tab (IxFin 4) (Expr a)
optimalTransportKernel nPts _sinkIters _flowSteps epsD stepSizeD =
  let eps = litF @a epsD
      invEps = litF @a (1.0 / epsD)
      logWeight = litF @a (negate (log (fromIntegral nPts)))
      src0 = letTab $ forIx @OTPts $ \(IxPair (IxOrd i) (IxOrd d)) ->
        litF 0.35 * randNormal01T (lit 601) (castT (2 * i + d)) - select (d .== 0) (litF 0.6) 0
      tgt = letTab $ forIx @OTPts $ \(IxPair (IxOrd i) (IxOrd d)) ->
        let th = litF pi * i64ToF i / litF (fromIntegral (max 1 (nPts - 1)))
            r = litF 0.9 + litF 0.1 * randNormal01T (lit 602) (castT i)
         in select (d .== 0) (litF 0.6 + r * cos th) (r * sin th)
      costMat ptsA ptsB = forIx @OTCostMat $ \(IxPair i j) ->
        let dx = (ptsA ! IxPair i (IxConst 0)) - (ptsB ! IxPair j (IxConst 0))
            dy = (ptsA ! IxPair i (IxConst 1)) - (ptsB ! IxPair j (IxConst 1))
         in dx * dx + dy * dy
      -- Log-domain Sinkhorn inside TensorST (matching OptimalTransport.hs)
      sinkhornPotentials cMat =
        let res = runTensorST @(IxProd (IxFin 2) OTPtIx) @a $ do
              fBuf <- newMTab (forIx @OTPtIx (const 0))
              gBuf <- newMTab (forIx @OTPtIx (const 0))
              outBuf <- newMTab (forIx @(IxProd (IxFin 2) OTPtIx) (const 0))
              forST_ @(IxDyn "SinkIters") $ \_ -> do
                let gCur = liveMTab gBuf
                    fNew = forIx @OTPtIx $ \i ->
                      eps * (logWeight - logSumExpIx @OTPtIx (\j -> ((gCur ! j) - (cMat ! IxPair i j)) * invEps))
                parForST_ @OTPtIx (\i -> writeMTab fBuf i (fNew ! i))
                let fCur = liveMTab fBuf
                    gNew = forIx @OTPtIx $ \j ->
                      eps * (logWeight - logSumExpIx @OTPtIx (\i -> ((fCur ! i) - (cMat ! IxPair i j)) * invEps))
                parForST_ @OTPtIx (\j -> writeMTab gBuf j (gNew ! j))
              parForST_ @OTPtIx $ \i -> do
                writeMTab outBuf (IxPair (IxConst 0) i) (liveMTab fBuf ! i)
                writeMTab outBuf (IxPair (IxConst 1) i) (liveMTab gBuf ! i)
              pure outBuf
         in (forIx @OTPtIx (\i -> res ! IxPair (IxConst 0) i), forIx @OTPtIx (\j -> res ! IxPair (IxConst 1) j))
      -- Differentiable Sinkhorn objective via LogSR contraction + fixed-point envelope
      sinkhornLoss src =
        let cMat = letTab (costMat src tgt)
            (fStar, gStar) = sinkhornPotentials cMat
            pMat = forIx @OTCostMat $ \(IxPair i j) ->
              exp (((fStar ! i) + (gStar ! j) - (cMat ! IxPair i j)) * invEps)
            primal = sumIx @OTCostMat (\ij -> (pMat ! ij) * (cMat ! ij))
         in primal
      stepFn _ curSrc =
        let (lossV, gSrc) = valueAndGrad sinkhornLoss curSrc
            nextSrc = forIx @OTPts (\ij -> (curSrc ! ij) - litF stepSizeD * (gSrc ! ij))
         in concatTab nextSrc (forIx @IxUnit (const lossV))
      (srcEnd, _) = iterateSteps @(IxDyn "FlowSteps") @OTPts @IxUnit stepFn src0
      loss0 = sinkhornLoss src0
      lossEnd = sinkhornLoss srcEnd
      cEnd = costMat srcEnd tgt
      (fE, gE) = sinkhornPotentials cEnd
      rowErr = sumIx @OTPtIx (\i -> abs (sumIx @OTPtIx (\j -> exp (((fE ! i) + (gE ! j) - (cEnd ! IxPair i j)) * invEps)) - litF (1.0 / fromIntegral nPts)))
   in tabFromList @(IxFin 4) [loss0, lossEnd, rowErr, sqrt (dot srcEnd srcEnd)]

optimalTransportBench :: BenchSpec
optimalTransportBench =
  let nPts = 512
      sinkIters = 40
      flowSteps = 20
      nD = fromIntegral nPts :: Double
      -- Per flow step: 40 Sinkhorn iters * 2 logSumExp passes * (exp + add + max ~ 12 FLOPs/pair)
      estFlops = fromIntegral flowSteps * fromIntegral sinkIters * 2.0 * nD * nD * 14.0
      memElems = fromIntegral flowSteps * fromIntegral sinkIters * 2.0 * nD * nD
      dEnv = bindDim "N" nPts (bindDim "SinkIters" sinkIters (bindDim "FlowSteps" flowSteps emptyDimEnv))
      chk v =
        printf "OT=%.4f->%.4f margErr=%.2e" (toD (v VS.! 0)) (toD (v VS.! 1)) (toD (v VS.! 2))
   in BenchSpec
        { bsName = "optimal-transport",
          bsGroup = "linalg-opt",
          bsDomain = "Optimal Transport (Log-Domain Sinkhorn + AD)",
          bsFeatures = "TensorST forST_/parForST_, logSumExpIx, valueAndGrad, iterateSteps",
          bsScaleDesc = printf "N=%d pts, %d Sinkhorn iters, %d flow steps" nPts sinkIters flowSteps,
          bsEstFlops = estFlops,
          bsEstBytesF64 = memElems * 8.0,
          bsEstBytesF32 = memElems * 4.0,
          bsRegime = "Compute",
          bsRunF64 = \env -> runTabBench "optimal-transport" env dEnv emptyHostInputs (optimalTransportKernel @Double nPts sinkIters flowSteps 0.08 1.5) chk,
          bsRunF32 = \env -> runTabBench "optimal-transport" env dEnv emptyHostInputs (optimalTransportKernel @Float nPts sinkIters flowSteps 0.08 1.5) chk
        }

--------------------------------------------------------------------------------
-- Exported Group 2 List
--------------------------------------------------------------------------------

linalgAndOptBenches :: [BenchSpec]
linalgAndOptBenches =
  [ gaussianProcessBench,
    quantumSpinChainBench,
    bilevelRidgeBench,
    regressionBench,
    kalmanFilterBench,
    lqrControlBench,
    optimalTransportBench
  ]
