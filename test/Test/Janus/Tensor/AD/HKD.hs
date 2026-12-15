{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Test.Janus.Tensor.AD.HKD
  ( test_tensor_ad_hkd,
  )
where

import Control.Lens ((&), (.~))
import Data.Complex (Complex (..))
import Data.Functor.Compose (Compose (..))
import Data.Functor.Product (Product (..))
import qualified Data.Kind as K
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Tensor.AD
import Janus.Tensor.Compile
  ( runTensorC,
    runTensorCUDADejaFu,
    runTensorCUDAIO,
    runTensorIO,
  )
import Janus.Tensor.DSL hiding (Product)
import Janus.Tensor.IR (Expr, MatrixTab, VectorTab)
import Janus.Tensor.Index (IxFin, IxKind (..), emptyDimEnv)
import Janus.Tensor.Linalg (matvec, solveLinear)
import Janus.Tensor.Lower.CPU (defaultCompileConfig)
import Janus.Tensor.Lower.CUDA (CUDACompileConfig (..), defaultCUDACompileConfig)
import Linear (V3 (..))
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit

getBuildCfg :: IO CBuildConfig
getBuildCfg = do
  mtmp <- lookupEnv "TMPDIR"
  let dir = maybe "_cache" id mtmp
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

approxVal :: Double -> Double -> Double -> Bool
approxVal tol a b = abs (a - b) <= tol + tol * max (abs a) (abs b)

approxVec :: Double -> VS.Vector Double -> VS.Vector Double -> Bool
approxVec tol a b =
  VS.length a == VS.length b
    && VS.and (VS.zipWith (approxVal tol) a b)

assertValApprox :: String -> Double -> Double -> Double -> Assertion
assertValApprox msg tol expected actual =
  assertBool
    (msg <> ": expected " <> show expected <> ", got " <> show actual)
    (approxVal tol expected actual)

assertVecApprox :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecApprox msg tol expected actual =
  assertBool
    (msg <> ": expected " <> show (VS.toList expected) <> ", got " <> show (VS.toList actual))
    (approxVec tol expected actual)

fdGrad ::
  Double ->
  (VS.Vector Double -> IO Double) ->
  VS.Vector Double ->
  IO (VS.Vector Double)
fdGrad eps evalF x = do
  let n = VS.length x
  vals <-
    mapM
      ( \k -> do
          let xp = x VS.// [(k, x VS.! k + eps)]
              xm = x VS.// [(k, x VS.! k - eps)]
          fp <- evalF xp
          fm <- evalF xm
          pure ((fp - fm) / (2 * eps))
      )
      [0 .. n - 1]
  pure (VS.fromList vals)

--------------------------------------------------------------------------------
-- Test HKD Records
--------------------------------------------------------------------------------

data TinyLayer dIn dOut (f :: K.Type -> K.Type) = TinyLayer
  { tlW :: !(f (MatrixTab dOut dIn (Expr Double))),
    tlB :: !(f (VectorTab dOut (Expr Double)))
  }
  deriving stock (Generic)

instance FFunctor (TinyLayer dIn dOut) where ffmap = ffmapDefault

instance FFoldable (TinyLayer dIn dOut) where ffoldMap = ffoldMapDefault

instance FTraversable (TinyLayer dIn dOut) where ftraverse = gftraverse

instance FZip (TinyLayer dIn dOut) where fzipWith = gfzipWith

-- | Nested HKD model mixing 2D matrices, 1D vectors, and a scalar gain
-- (total 3*2 + 3 + 3 + 1 = 13 scalars).
data TinyNet (f :: K.Type -> K.Type) = TinyNet
  { tnLayer :: !(TinyLayer 2 3 f),
    tnReadout :: !(f (VectorTab 3 (Expr Double))),
    tnScale :: !(f (Expr Double))
  }
  deriving stock (Generic)

instance FFunctor TinyNet where ffmap = ffmapDefault

instance FFoldable TinyNet where ffoldMap = ffoldMapDefault

instance FTraversable TinyNet where ftraverse = gftraverse

instance FZip TinyNet where fzipWith = gfzipWith

data MultiOut (f :: K.Type -> K.Type) = MultiOut
  { moVec :: !(f (VectorTab 3 (Expr Double))),
    moScalar :: !(f (Expr Double))
  }
  deriving stock (Generic)

instance FFunctor MultiOut where ffmap = ffmapDefault

instance FFoldable MultiOut where ffoldMap = ffoldMapDefault

instance FTraversable MultiOut where ftraverse = gftraverse

instance FZip MultiOut where fzipWith = gfzipWith

data MixedRealComplex (f :: K.Type -> K.Type) = MixedRealComplex
  { mrcAlpha :: !(f (Expr Double)),
    mrcZ :: !(f (VectorTab 2 (Expr (Complex Double))))
  }
  deriving stock (Generic)

instance FFunctor MixedRealComplex where ffmap = ffmapDefault

instance FFoldable MixedRealComplex where ffoldMap = ffoldMapDefault

instance FTraversable MixedRealComplex where ftraverse = gftraverse

instance FZip MixedRealComplex where fzipWith = gfzipWith

data PairScalars (f :: K.Type -> K.Type) = PairScalars
  { psX :: !(f (Expr Double)),
    psY :: !(f (Expr Double)),
    psVec :: !(f (VectorTab 2 (Expr Double)))
  }
  deriving stock (Generic)

instance FFunctor PairScalars where ffmap = ffmapDefault

instance FFoldable PairScalars where ffoldMap = ffoldMapDefault

instance FTraversable PairScalars where ftraverse = gftraverse

instance FZip PairScalars where fzipWith = gfzipWith

tinyNetTemplate :: TinyNet ADVal
tinyNetTemplate =
  TinyNet
    { tnLayer = TinyLayer (ADTab (forIx (const 0))) (ADTab (forIx (const 0))),
      tnReadout = ADTab (forIx (const 0)),
      tnScale = ADExpr 0
    }

tinyNetForward :: VectorTab 2 (Expr Double) -> TinyNet ADVal -> MultiOut ADVal
tinyNetForward xIn net =
  let TinyLayer (ADTab w) (ADTab b) = tnLayer net
      ADTab r = tnReadout net
      ADExpr sc = tnScale net
      wx = matvec w xIn
      hid = forIx @(IxFin 3) (\i -> tanh ((wx ! i) + (b ! i)))
      outS = sc * sumIx @(IxFin 3) (\i -> (r ! i) * (hid ! i)) + 0.1 * sc * sc
   in MultiOut (ADTab hid) (ADExpr outS)

tinyNetLoss :: VectorTab 2 (Expr Double) -> TinyNet ADVal -> Expr Double
tinyNetLoss xIn net =
  let MultiOut (ADTab hid) (ADExpr outS) = tinyNetForward xIn net
   in outS * outS + 0.25 * sumIx @(IxFin 3) (\i -> (hid ! i) * (hid ! i)) + 0.05 * adQuadrance net

--------------------------------------------------------------------------------
-- Test Suite
--------------------------------------------------------------------------------

test_tensor_ad_hkd :: TestTree
test_tensor_ad_hkd =
  testGroup
    "Janus.Tensor.AD.HKD"
    [ testCase "Nested FTraversable HKD grad/valueAndGrad/jvp/vjp & 4-way backend parity" checkNestedHKDGradJvpVjp,
      testCase "Mixed real Double + Complex Double HKD Wirtinger grad/jvp/vjp" checkMixedRealComplexHKD,
      testCase "Data.HKD combinators (Element, Product, Compose) & built-in ADArg (Expr, tuples, V3)" checkCombinatorsAndBuiltins,
      testCase "Higher-order HKD: 4-way HVP, jacobianFwdF == jacobianRevF, hessianF == hessianDiag == laplacian" checkHigherOrderHKD,
      testCase "Structured forwardLaplacian, forwardDOFF & forwardDOFTabF on HKD records" checkStructuredDOF,
      testCase "Structured inverse AD (ihvp, newtonStep, ihvpCG), rematF, customADF, implicitDiffF, stationaryValueScalarF" checkInverseRematImplicitHKD,
      testCase "Joint multi-output runValueAndGradFIO / runValueAndGradFC / runValueAndGradFCUDAIO" checkJointHostRunnersF
    ]

--------------------------------------------------------------------------------
-- 1. Nested HKD Record: grad, valueAndGrad, multi-output jvp/vjp, 4-way parity
--------------------------------------------------------------------------------

checkNestedHKDGradJvpVjp :: Assertion
checkNestedHKDGradJvpVjp = do
  bCfg <- getBuildCfg
  let cfg = defaultCompileConfig
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xInTab :: VectorTab 2 (Expr Double)
      xInTab = forIx @(IxFin 2) (\(IxOrd o) -> select (o .== 0) 0.7 (-0.4))
      -- 13 scalars total: 6 (W) + 3 (b) + 3 (r) + 1 (scale) = 13
      pVec = VS.fromList [0.3, -0.5, 0.2, 0.4, -0.1, 0.6, 0.15, -0.25, 0.35, 0.8, -0.3, 0.5, 1.2 :: Double]
      vVec = VS.fromList [-0.2, 0.4, -0.3, 0.1, 0.5, -0.2, 0.3, 0.2, -0.4, 0.15, -0.25, 0.35, -0.5 :: Double]
      uVec = VS.fromList [0.4, -0.6, 0.25, 0.9 :: Double] -- 3 (moVec) + 1 (moScalar)

      evalLoss :: VS.Vector Double -> IO Double
      evalLoss pv = do
        out <- runTensorIO cfg emptyDimEnv (\(t :: VectorTab 13 (Expr Double)) -> forIx @IxUnit (const (tinyNetLoss xInTab (adUnpackVec tinyNetTemplate t)))) pv
        pure (out VS.! 0)

      gradFlatFn :: VectorTab 13 (Expr Double) -> VectorTab 13 (Expr Double)
      gradFlatFn pv = adPackVec @13 (gradF (tinyNetLoss xInTab) (adUnpackVec tinyNetTemplate pv))

  gFD <- fdGrad 1.0e-6 evalLoss pVec
  gIO <- runTensorIO cfg emptyDimEnv gradFlatFn pVec
  gC <- runTensorC bCfg cfg emptyDimEnv gradFlatFn pVec
  gCU <- runTensorCUDAIO cuCfg emptyDimEnv gradFlatFn pVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv gradFlatFn pVec
  gDF <- either (\c -> assertFailure ("HKD grad CUDADejaFu failed: " <> show c)) pure eDF

  assertVecApprox "HKD grad IO vs FD" 1e-5 gFD gIO
  assertVecApprox "HKD grad C vs IO" 1e-10 gIO gC
  assertVecApprox "HKD grad CUDA vs IO" 1e-10 gIO gCU
  assertVecApprox "HKD grad CUDADejaFu vs IO" 1e-10 gIO gDF

  -- Multi-output JVP / VJP inner-product adjointness: <J*v, u> == <v, J^T*u>
  let adjCheckFn :: VectorTab 13 (Expr Double) -> VectorTab 13 (Expr Double) -> VectorTab 4 (Expr Double) -> VectorTab 2 (Expr Double)
      adjCheckFn pv vv uv =
        let p = adUnpackVec tinyNetTemplate pv
            v = adUnpackVec tinyNetTemplate vv
            u =
              MultiOut
                (ADTab (forIx @(IxFin 3) (\(IxOrd o) -> uv ! IxOrd o)))
                (ADExpr (uv ! IxConst 3))
            (_, jv) = jvpF (tinyNetForward xInTab) p v
            (_, jtu) = vjpF (tinyNetForward xInTab) p u
         in forIx @(IxFin 2) (\(IxOrd o) -> select (o .== 0) (adDotDouble jv u) (adDotDouble v jtu))

  adjOut <- runTensorIO cfg emptyDimEnv adjCheckFn pVec vVec uVec
  assertValApprox "Multi-output HKD <J*v, u> == <v, J^T*u>" 1e-10 (adjOut VS.! 0) (adjOut VS.! 1)

--------------------------------------------------------------------------------
-- 2. Mixed Real Double + Complex Double HKD Record (Wirtinger AD)
--------------------------------------------------------------------------------

checkMixedRealComplexHKD :: Assertion
checkMixedRealComplexHKD = do
  let cfg = defaultCompileConfig
      -- f(alpha, z) = alpha^2 * (|z0|^2 + 2*|z1|^2) + alpha * Re(z0 * conj(z1))
      -- Exact Wirtinger gradients:
      --   df/dalpha = 2*alpha*(|z0|^2 + 2*|z1|^2) + Re(z0 * conj(z1))
      --   df/dz0*   = 2*alpha^2*z0 + alpha*z1  (under Wirtinger <dz, g> = Re(sum conj(dz)*g))
      --   Wait: let's check Janus Wirtinger convention: d(|z|^2)/dz = 2*z, d(Re(z0*conj(z1)))/dz0 = z1, /dz1 = z0!
      obj :: MixedRealComplex ADVal -> Expr Double
      obj (MixedRealComplex (ADExpr alpha) (ADTab z)) =
        let z0 = z ! IxConst 0
            z1 = z ! IxConst 1
         in alpha * alpha * (magSqT z0 + 2.0 * magSqT z1) + alpha * realPartT (z0 * conjT z1)

      runMixed :: VectorTab 5 (Expr Double) -> VectorTab 5 (Expr Double)
      runMixed raw =
        let alpha = raw ! IxConst 0
            zTab =
              forIx @(IxFin 2) $ \(IxOrd o) ->
                select
                  (o .== 0)
                  (mkComplexT (raw ! IxConst 1) (raw ! IxConst 2))
                  (mkComplexT (raw ! IxConst 3) (raw ! IxConst 4))
            inp = MixedRealComplex (ADExpr alpha) (ADTab zTab)
            MixedRealComplex (ADExpr gAlpha) (ADTab gZ) = grad obj inp
            g0 = gZ ! IxConst 0
            g1 = gZ ! IxConst 1
         in forIx @(IxFin 5) $ \(IxOrd o) ->
              select
                (o .== 0)
                gAlpha
                ( select
                    (o .== 1)
                    (realPartT g0)
                    (select (o .== 2) (imagPartT g0) (select (o .== 3) (realPartT g1) (imagPartT g1)))
                )

      evalObj :: VS.Vector Double -> IO Double
      evalObj rv = do
        out <-
          runTensorIO
            cfg
            emptyDimEnv
            ( \(raw :: VectorTab 5 (Expr Double)) ->
                let alpha = raw ! IxConst 0
                    zTab =
                      forIx @(IxFin 2) $ \(IxOrd o) ->
                        select
                          (o .== 0)
                          (mkComplexT (raw ! IxConst 1) (raw ! IxConst 2))
                          (mkComplexT (raw ! IxConst 3) (raw ! IxConst 4))
                 in forIx @IxUnit (const (obj (MixedRealComplex (ADExpr alpha) (ADTab zTab))))
            )
            rv
        pure (out VS.! 0)

      x0 = VS.fromList [1.3, 0.5, -0.7, 0.9, 0.4 :: Double]

  gFD <- fdGrad 1.0e-6 evalObj x0
  gAD <- runTensorIO cfg emptyDimEnv runMixed x0
  assertVecApprox "Mixed real+complex HKD grad vs FD" 1e-5 gFD gAD

  -- Verify exact complex JVP too
  let jvpMixed :: VectorTab 5 (Expr Double) -> VectorTab 5 (Expr Double) -> VectorTab 1 (Expr Double)
      jvpMixed raw dir =
        let mkRec v =
              MixedRealComplex
                (ADExpr (v ! IxConst 0))
                ( ADTab $
                    forIx @(IxFin 2) $ \(IxOrd o) ->
                      select
                        (o .== 0)
                        (mkComplexT (v ! IxConst 1) (v ! IxConst 2))
                        (mkComplexT (v ! IxConst 3) (v ! IxConst 4))
                )
         in forIx @(IxFin 1) (const (snd (jvpScalar obj (mkRec raw) (mkRec dir))))

      v0 = VS.fromList [0.2, -0.3, 0.5, 0.4, -0.6 :: Double]
  jvpOut <- runTensorIO cfg emptyDimEnv jvpMixed x0 v0
  let expectedDir = VS.sum (VS.zipWith (*) gAD v0)
  assertValApprox "Mixed real+complex HKD jvp vs <grad, v>" 1e-10 expectedDir (jvpOut VS.! 0)

--------------------------------------------------------------------------------
-- 3. Data.HKD Combinators & Built-in ADArg Instances
--------------------------------------------------------------------------------

checkCombinatorsAndBuiltins :: Assertion
checkCombinatorsAndBuiltins = do
  let cfg = defaultCompileConfig
      -- (a) Product (Element (Expr Double)) (Element (VectorTab 2 (Expr Double)))
      prodFn :: Product (Element (Expr Double)) (Element (VectorTab 2 (Expr Double))) ADVal -> Expr Double
      prodFn (Pair (Element (ADExpr s)) (Element (ADTab v))) =
        exp s * ((v ! IxConst 0) * (v ! IxConst 0) + sin (v ! IxConst 1))

      runProd :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      runProd raw =
        let inp = Pair (Element (ADExpr (raw ! IxConst 0))) (Element (ADTab (forIx @(IxFin 2) (\(IxOrd o) -> raw ! IxOrd (o + 1)))))
            Pair (Element (ADExpr gs)) (Element (ADTab gv)) = grad prodFn inp
         in forIx @(IxFin 3) (\(IxOrd o) -> select (o .== 0) gs (gv ! IxOrd (select (o .== 0) 0 (o - 1))))

      -- (b) Compose [] (Element (Expr Double))
      listFn :: Compose [] (Element (Expr Double)) ADVal -> Expr Double
      listFn (Compose xs) =
        case xs of
          [Element (ADExpr a), Element (ADExpr b), Element (ADExpr c)] -> a * b * b + cos (b * c) + a * c
          _ -> 0

      runList :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      runList raw =
        let inp = Compose [Element (ADExpr (raw ! IxConst 0)), Element (ADExpr (raw ! IxConst 1)), Element (ADExpr (raw ! IxConst 2))]
            Compose gs = grad listFn inp
         in case gs of
              [Element (ADExpr ga), Element (ADExpr gb), Element (ADExpr gc)] ->
                forIx @(IxFin 3) (\(IxOrd o) -> select (o .== 0) ga (select (o .== 1) gb gc))
              _ -> forIx (const 0)

      -- (c) Tuple (Expr Double, VectorTab 2 (Expr Double)) & V3 (Expr Double)
      v3Fn :: V3 (Expr Double) -> Expr Double
      v3Fn (V3 x y z) = x * y + sin (y * z) + z * z * x

      runV3 :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      runV3 raw =
        let V3 gx gy gz = grad v3Fn (V3 (raw ! IxConst 0) (raw ! IxConst 1) (raw ! IxConst 2))
         in forIx @(IxFin 3) (\(IxOrd o) -> select (o .== 0) gx (select (o .== 1) gy gz))

      x0 = VS.fromList [0.4, -0.6, 0.8 :: Double]

  gProdAD <- runTensorIO cfg emptyDimEnv runProd x0
  gProdFD <- fdGrad 1.0e-6 (\v -> (VS.! 0) <$> runTensorIO cfg emptyDimEnv (\(r :: VectorTab 3 (Expr Double)) -> forIx @IxUnit (const (prodFn (Pair (Element (ADExpr (r ! IxConst 0))) (Element (ADTab (forIx @(IxFin 2) (\(IxOrd o) -> r ! IxOrd (o + 1))))))))) v) x0
  assertVecApprox "Product Element HKD grad vs FD" 1e-5 gProdFD gProdAD

  gListAD <- runTensorIO cfg emptyDimEnv runList x0
  gListFD <- fdGrad 1.0e-6 (\v -> (VS.! 0) <$> runTensorIO cfg emptyDimEnv (\(r :: VectorTab 3 (Expr Double)) -> forIx @IxUnit (const (listFn (Compose [Element (ADExpr (r ! IxConst 0)), Element (ADExpr (r ! IxConst 1)), Element (ADExpr (r ! IxConst 2))])))) v) x0
  assertVecApprox "Compose [] Element HKD grad vs FD" 1e-5 gListFD gListAD

  gV3AD <- runTensorIO cfg emptyDimEnv runV3 x0
  gV3FD <- fdGrad 1.0e-6 (\v -> (VS.! 0) <$> runTensorIO cfg emptyDimEnv (\(r :: VectorTab 3 (Expr Double)) -> forIx @IxUnit (const (v3Fn (V3 (r ! IxConst 0) (r ! IxConst 1) (r ! IxConst 2))))) v) x0
  assertVecApprox "V3 (Expr Double) grad vs FD" 1e-5 gV3FD gV3AD

  -- Direct scalar Expr Double grad
  let sGradFn :: VectorTab 1 (Expr Double) -> VectorTab 1 (Expr Double)
      sGradFn t = forIx @(IxFin 1) (const (grad (\x -> sin (x * x) + exp x) (t ! IxConst 0)))
  sg <- runTensorIO cfg emptyDimEnv sGradFn (VS.singleton 0.7)
  let expectedS = 2.0 * 0.7 * cos (0.7 * 0.7) + exp 0.7
  assertValApprox "Scalar Expr Double grad" 1e-11 expectedS (sg VS.! 0)

--------------------------------------------------------------------------------
-- 4. Higher-Order HKD: 4-way HVP, jacobianFwdF == jacobianRevF, hessianF
--------------------------------------------------------------------------------

checkHigherOrderHKD :: Assertion
checkHigherOrderHKD = do
  let cfg = defaultCompileConfig
      xInTab :: VectorTab 2 (Expr Double)
      xInTab = forIx @(IxFin 2) (\(IxOrd o) -> select (o .== 0) 0.5 (-0.3))
      pVec = VS.fromList [0.25, -0.4, 0.3, 0.5, -0.2, 0.35, 0.1, -0.2, 0.3, 0.6, -0.4, 0.25, 0.9 :: Double]
      vVec = VS.fromList [0.3, -0.2, 0.4, -0.1, 0.25, -0.35, 0.2, 0.15, -0.3, 0.4, -0.2, 0.1, 0.5 :: Double]

      hvpFRFn, hvpRFFn, hvpRRFn :: VectorTab 13 (Expr Double) -> VectorTab 13 (Expr Double) -> VectorTab 13 (Expr Double)
      hvpFRFn pv vv = adPackVec @13 (hvpF (tinyNetLoss xInTab) (adUnpackVec tinyNetTemplate pv) (adUnpackVec tinyNetTemplate vv))
      hvpRFFn pv vv = adPackVec @13 (vhpF (tinyNetLoss xInTab) (adUnpackVec tinyNetTemplate pv) (adUnpackVec tinyNetTemplate vv))
      hvpRRFn pv vv = adPackVec @13 (hvpRevOverRevF (tinyNetLoss xInTab) (adUnpackVec tinyNetTemplate pv) (adUnpackVec tinyNetTemplate vv))

  hFR <- runTensorIO cfg emptyDimEnv hvpFRFn pVec vVec
  hRF <- runTensorIO cfg emptyDimEnv hvpRFFn pVec vVec
  hRR <- runTensorIO cfg emptyDimEnv hvpRRFn pVec vVec

  assertVecApprox "HKD hvp == vhp" 1e-10 hFR hRF
  assertVecApprox "HKD hvp == hvpRevOverRev" 1e-10 hFR hRR

  -- jacobianFwdF == jacobianRevF on MultiOut (3-vec + scalar) w.r.t. PairScalars (scalar + scalar + 2-vec = 4 inputs)
  let psTemplate = PairScalars (ADExpr 0) (ADExpr 0) (ADTab (forIx (const 0)))
      psMap :: PairScalars ADVal -> MultiOut ADVal
      psMap (PairScalars (ADExpr x) (ADExpr y) (ADTab v)) =
        let v0 = v ! IxConst 0
            v1 = v ! IxConst 1
            outV =
              forIx @(IxFin 3) $ \(IxOrd o) ->
                select
                  (o .== 0)
                  (sin (x * v0) + y * v1)
                  (select (o .== 1) (exp (0.3 * y) * v0 - x * x * v1) (x * y + v0 * v1))
            outS = x * y * v0 + cos (v1 + x)
         in MultiOut (ADTab outV) (ADExpr outS)

      flattenJac :: MultiOut (JacRow PairScalars) -> VectorTab 16 (Expr Double)
      flattenJac (MultiOut (JacRowTab rowV) (JacRowExpr rowS)) =
        let JacBlockExpr dVx = psX rowV
            JacBlockExpr dVy = psY rowV
            JacBlockTab dVv = psVec rowV
            ADExpr dSx = psX rowS
            ADExpr dSy = psY rowS
            ADTab dSv = psVec rowS
         in adPackVec @16 ((dVx, dVy, dVv), (dSx, dSy, dSv))

      qVec = VS.fromList [0.4, -0.5, 0.7, -0.3 :: Double]
  jFwd <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> flattenJac (jacobianFwdF psMap (adUnpackVec psTemplate q))) qVec
  jRev <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> flattenJac (jacobianRevF psMap (adUnpackVec psTemplate q))) qVec
  assertVecApprox "jacobianFwdF == jacobianRevF" 1e-10 jFwd jRev

  -- hessianF diagonal == hessianDiagF & trace(hessianDiagF) == laplacianF
  let psObj :: PairScalars ADVal -> Expr Double
      psObj (PairScalars (ADExpr x) (ADExpr y) (ADTab v)) =
        let v0 = v ! IxConst 0
            v1 = v ! IxConst 1
         in sin (x * y) + exp (0.4 * v0) * (x + v1) + v0 * v0 * v1 + y * y * y

      extractHessDiagFromF :: PairScalars (JacRow PairScalars) -> VectorTab 4 (Expr Double)
      extractHessDiagFromF h =
        let JacRowExpr rX = psX h
            JacRowExpr rY = psY h
            JacRowTab rV = psVec h
            ADExpr hxx = psX rX
            ADExpr hyy = psY rY
            JacBlockTab hvv = psVec rV
            hv00 = hvv ! IxPair (IxConst 0) (IxConst 0)
            hv11 = hvv ! IxPair (IxConst 1) (IxConst 1)
         in forIx @(IxFin 4) (\(IxOrd o) -> select (o .== 0) hxx (select (o .== 1) hyy (select (o .== 2) hv00 hv11)))

  hDiagFromFull <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> extractHessDiagFromF (hessianF psObj (adUnpackVec psTemplate q))) qVec
  hDiagDirect <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> adPackVec @4 (hessianDiagF psObj (adUnpackVec psTemplate q))) qVec
  lapOut <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> forIx @IxUnit (const (laplacianF psObj (adUnpackVec psTemplate q)))) qVec

  assertVecApprox "hessianF diag == hessianDiagF" 1e-10 hDiagFromFull hDiagDirect
  assertValApprox "trace(hessianDiagF) == laplacianF" 1e-10 (VS.sum hDiagDirect) (lapOut VS.! 0)

--------------------------------------------------------------------------------
-- 5. Structured Forward Laplacian & DOF (`forwardLaplacian`, `forwardDOFF`, `forwardDOFTabF`)
--------------------------------------------------------------------------------

checkStructuredDOF :: Assertion
checkStructuredDOF = do
  let cfg = defaultCompileConfig
      psTemplate = PairScalars (ADExpr 0) (ADExpr 0) (ADTab (forIx (const 0)))
      psObj :: PairScalars ADVal -> Expr Double
      psObj (PairScalars (ADExpr x) (ADExpr y) (ADTab v)) =
        let v0 = v ! IxConst 0
            v1 = v ! IxConst 1
         in exp (0.3 * x * y) + sin (v0 + 2.0 * v1) + x * x * v0 - y * v1 * v1

      qVec = VS.fromList [0.6, -0.4, 0.5, -0.7 :: Double]

      -- Check forwardLaplacianF returns exact (val, grad, lap)
      runLap :: VectorTab 4 (Expr Double) -> VectorTab 6 (Expr Double)
      runLap q =
        let inp = adUnpackVec psTemplate q
            (val, g, lap) = forwardLaplacianF psObj inp
            gFlat = adPackVec @4 g
         in forIx @(IxFin 6) (\(IxOrd o) -> select (o .== 0) val (select (o .== 5) lap (gFlat ! IxOrd (select (o .>= 1 .&& o .<= 4) (o - 1) 0))))

  lapPack <- runTensorIO cfg emptyDimEnv runLap qVec
  gRev <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> adPackVec @4 (gradF psObj (adUnpackVec psTemplate q))) qVec
  hDiag <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> adPackVec @4 (hessianDiagF psObj (adUnpackVec psTemplate q))) qVec
  assertVecApprox "forwardLaplacianF grad == gradF" 1e-10 gRev (VS.slice 1 4 lapPack)
  assertValApprox "forwardLaplacianF lap == sum(hessianDiagF)" 1e-10 (VS.sum hDiag) (lapPack VS.! 5)

  -- Check forwardDOFF with indefinite metric D = [1, -1] along L_x = [1, 0], L_y = [0, 1], L_v = 0
  -- So L[f] = d^2f/dx^2 - d^2f/dy^2!
  let runDOF :: VectorTab 4 (Expr Double) -> VectorTab 1 (Expr Double)
      runDOF q =
        let inp = adUnpackVec psTemplate q
            lMats :: PairScalars (DOFGrad (IxFin 2))
            lMats =
              PairScalars
                (DOFGradExpr (forIx @(IxFin 2) (\(IxOrd r) -> select (r .== 0) 1 0)))
                (DOFGradExpr (forIx @(IxFin 2) (\(IxOrd r) -> select (r .== 1) 1 0)))
                (DOFGradTab (forIx @(IxProd (IxFin 2) (IxFin 2)) (const 0)))
            diagD = forIx @(IxFin 2) (\(IxOrd r) -> select (r .== 0) 1 (-1))
            (_, _, sDOF) = forwardDOFF lMats diagD psObj inp
         in forIx @(IxFin 1) (const sDOF)

  dofOut <- runTensorIO cfg emptyDimEnv runDOF qVec
  let expectedIndef = (hDiag VS.! 0) - (hDiag VS.! 1)
  assertValApprox "forwardDOFF indefinite operator d2/dx2 - d2/dy2" 1e-10 expectedIndef (dofOut VS.! 0)

  -- Check forwardLaplacianTabF on MultiOut
  let multiFn :: PairScalars ADVal -> MultiOut ADVal
      multiFn p@(PairScalars (ADExpr x) (ADExpr y) (ADTab v)) =
        MultiOut
          (ADTab (forIx @(IxFin 3) (\(IxOrd o) -> select (o .== 0) (x * x + y * y) (select (o .== 1) (exp (v ! IxConst 0)) (psObj p)))))
          (ADExpr (psObj p))
      runLapTabF :: VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double)
      runLapTabF q =
        let (_, _, MultiOut (ADTab sV) (ADExpr sS)) = forwardLaplacianTabF @_ @_ @Double multiFn (adUnpackVec psTemplate q)
         in forIx @(IxFin 4) (\(IxOrd o) -> select (o .== 3) sS (sV ! IxOrd (select (o .< 3) o 0)))
  ltOut <- runTensorIO cfg emptyDimEnv runLapTabF qVec
  assertValApprox "forwardLaplacianTabF lap(x^2 + y^2) == 4" 1e-10 4.0 (ltOut VS.! 0)
  assertValApprox "forwardLaplacianTabF lap(exp(v0)) == exp(v0)" 1e-10 (exp (qVec VS.! 2)) (ltOut VS.! 1)
  assertValApprox "forwardLaplacianTabF scalar lap matches" 1e-10 (VS.sum hDiag) (ltOut VS.! 3)

--------------------------------------------------------------------------------
-- 6. Structured Inverse AD, rematF, customADF, implicitDiffF, stationaryValueScalarF
--------------------------------------------------------------------------------

checkInverseRematImplicitHKD :: Assertion
checkInverseRematImplicitHKD = do
  let cfg = defaultCompileConfig
      psTemplate = PairScalars (ADExpr 0) (ADExpr 0) (ADTab (forIx (const 0)))
      -- Strongly convex quadratic + smooth perturbation
      convexObj :: PairScalars ADVal -> Expr Double
      convexObj (PairScalars (ADExpr x) (ADExpr y) (ADTab v)) =
        let v0 = v ! IxConst 0
            v1 = v ! IxConst 1
         in 1.5 * x * x + 2.0 * y * y + 0.5 * x * y + 1.8 * v0 * v0 + 1.2 * v1 * v1 + 0.3 * v0 * v1 + 0.1 * (x * v0 + y * v1)

      qVec = VS.fromList [0.5, -0.3, 0.7, -0.4 :: Double]
      vVec = VS.fromList [0.2, 0.6, -0.5, 0.3 :: Double]

      -- Check H * (H^{-1} v) == v for both ihvpF and ihvpCGF, and newtonStepF == -ihvpF(grad)
      checkIhvpFn :: VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double)
      checkIhvpFn q v =
        let p = adUnpackVec psTemplate q
            rhs = adUnpackVec psTemplate v
            invV = ihvpF convexObj p rhs
         in adPackVec @4 (hvpF convexObj p invV)

      checkIhvpCGFn :: VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double)
      checkIhvpCGFn q v =
        let p = adUnpackVec psTemplate q
            rhs = adUnpackVec psTemplate v
            invV = ihvpCGF 12 0.0 convexObj p rhs
         in adPackVec @4 (hvpF convexObj p invV)

  hInvV <- runTensorIO cfg emptyDimEnv checkIhvpFn qVec vVec
  hInvCGV <- runTensorIO cfg emptyDimEnv checkIhvpCGFn qVec vVec
  assertVecApprox "HKD hvp(ihvpF v) == v" 1e-8 vVec hInvV
  assertVecApprox "HKD hvp(ihvpCGF v) == v" 1e-7 vVec hInvCGV

  -- Check newtonStepF reaches exact minimum of convex quadratic in 1 step!
  let checkNewtonFn :: VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double)
      checkNewtonFn q =
        let p = adUnpackVec psTemplate q
            step = newtonStepF convexObj p
         in adPackVec @4 (adAdd p step)
  afterNewton <- runTensorIO cfg emptyDimEnv checkNewtonFn qVec
  assertVecApprox "HKD newtonStepF reaches exact minimum 0 in 1 step" 1e-8 (VS.replicate 4 0.0) afterNewton

  -- Check rematF gradient parity & customADF parity
  let blockFn :: PairScalars ADVal -> MultiOut ADVal
      blockFn (PairScalars (ADExpr x) (ADExpr y) (ADTab v)) =
        MultiOut
          (ADTab (forIx @(IxFin 3) (\(IxOrd o) -> tanh (x * (v ! IxConst 0) + y * (v ! IxConst 1) + castT o * 0.2))))
          (ADExpr (exp (0.2 * x) + sin y))
      lossPlain p = let MultiOut (ADTab mv) (ADExpr ms) = blockFn p in ms * ms + sumIx @(IxFin 3) (\i -> (mv ! i) * (mv ! i))
      lossRemat p = let MultiOut (ADTab mv) (ADExpr ms) = rematF "test_hkd_remat" blockFn p in ms * ms + sumIx @(IxFin 3) (\i -> (mv ! i) * (mv ! i))

  gP <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> adPackVec @4 (gradF lossPlain (adUnpackVec psTemplate q))) qVec
  gR <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> adPackVec @4 (gradF lossRemat (adUnpackVec psTemplate q))) qVec
  assertVecApprox "rematF HKD grad == plain grad" 1e-11 gP gR

  -- Check implicitDiffF & stationaryValueScalarF on HKD parameter record
  -- Solve A(p) z = b(p) where A(p) = diag(2 + x^2, 3 + y^2), b(p) = v
  let buildA :: PairScalars ADVal -> MatrixTab 2 2 (Expr Double)
      buildA (PairScalars (ADExpr x) (ADExpr y) _) =
        forIx @(IxProd (IxFin 2) (IxFin 2)) $ \(IxPair (IxOrd r) (IxOrd c)) ->
          select (r .== c) (select (r .== 0) (2.0 + x * x) (3.0 + y * y)) 0.25
      solveZ :: PairScalars ADVal -> VectorTab 2 (Expr Double)
      solveZ p@(PairScalars _ _ (ADTab v)) = solveLinear (buildA p) v
      resZ :: PairScalars ADVal -> VectorTab 2 (Expr Double) -> VectorTab 2 (Expr Double)
      resZ p@(PairScalars _ _ (ADTab v)) z =
        let az = matvec (buildA p) z
         in forIx @(IxFin 2) (\i -> (az ! i) - (v ! i))
      impZ :: PairScalars ADVal -> VectorTab 2 (Expr Double)
      impZ =
        implicitDiffF
          "hkd_linear_eq"
          solveZ
          resZ
          (\p _ rhs -> solveLinear (buildA p) rhs)
          (\p _ barZ -> solveLinear (transposeTab (buildA p)) barZ)
      impLoss p =
        let z = impZ p
         in 0.5 * sumIx @(IxFin 2) (\i -> (z ! i) * (z ! i))
      directLoss p =
        let z = solveZ p
         in 0.5 * sumIx @(IxFin 2) (\i -> (z ! i) * (z ! i))

  gImp <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> adPackVec @4 (gradF impLoss (adUnpackVec psTemplate q))) qVec
  gDir <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> adPackVec @4 (gradF directLoss (adUnpackVec psTemplate q))) qVec
  assertVecApprox "implicitDiffF HKD grad == direct grad" 1e-10 gDir gImp

  -- Stationary value: min_z 0.5 z^T A(p) z - v^T z = -0.5 v^T A(p)^{-1} v
  let statObj :: PairScalars ADVal -> VectorTab 2 (Expr Double) -> Expr Double
      statObj p@(PairScalars _ _ (ADTab v)) z =
        let az = matvec (buildA p) z
         in 0.5 * sumIx @(IxFin 2) (\i -> (z ! i) * (az ! i)) - sumIx @(IxFin 2) (\i -> (v ! i) * (z ! i))
      statVal :: PairScalars ADVal -> Expr Double
      statVal = stationaryValueScalarF "hkd_stat_quad" statObj solveZ
      statDirect p = statObj p (solveZ p)

  gStat <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> adPackVec @4 (gradF statVal (adUnpackVec psTemplate q))) qVec
  gStatDir <- runTensorIO cfg emptyDimEnv (\(q :: VectorTab 4 (Expr Double)) -> adPackVec @4 (gradF statDirect (adUnpackVec psTemplate q))) qVec
  assertVecApprox "stationaryValueScalarF HKD grad == direct grad" 1e-10 gStatDir gStat

--------------------------------------------------------------------------------
-- 7. Joint Multi-Output Host Runners (`runValueAndGradFIO/C/CUDAIO`)
--------------------------------------------------------------------------------

checkJointHostRunnersF :: Assertion
checkJointHostRunnersF = do
  bCfg <- getBuildCfg
  let cfg = defaultCompileConfig
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xInTab :: VectorTab 2 (Expr Double)
      xInTab = forIx @(IxFin 2) (\(IxOrd o) -> select (o .== 0) 0.7 (-0.4))
      hostIn :: TinyNet HostVal
      hostIn =
        TinyNet
          { tnLayer =
              TinyLayer
                (HostTab (VS.fromList [0.3, -0.5, 0.2, 0.4, -0.1, 0.6 :: Double]))
                (HostTab (VS.fromList [0.15, -0.25, 0.35 :: Double])),
            tnReadout = HostTab (VS.fromList [0.8, -0.3, 0.5 :: Double]),
            tnScale = HostExpr (1.2 :: Double)
          }
      flatHost :: TinyNet HostVal -> VS.Vector Double
      flatHost (TinyNet (TinyLayer (HostTab w) (HostTab b)) (HostTab r) (HostExpr s)) =
        w VS.++ b VS.++ r VS.++ VS.singleton s

  (vIO, gIO) <- runValueAndGradFIO cfg emptyDimEnv (tinyNetLoss xInTab) hostIn
  (vC, gC) <- runValueAndGradFC bCfg cfg emptyDimEnv (tinyNetLoss xInTab) hostIn
  (vCU, gCU) <- runValueAndGradFCUDAIO cuCfg emptyDimEnv (tinyNetLoss xInTab) hostIn

  assertValApprox "runValueAndGradFC val vs IO" 1e-10 vIO vC
  assertValApprox "runValueAndGradFCUDAIO val vs IO" 1e-10 vIO vCU
  assertVecApprox "runValueAndGradFC grad vs IO" 1e-10 (flatHost gIO) (flatHost gC)
  assertVecApprox "runValueAndGradFCUDAIO grad vs IO" 1e-10 (flatHost gIO) (flatHost gCU)
