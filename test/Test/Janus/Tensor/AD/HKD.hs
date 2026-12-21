{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Test.Janus.Tensor.AD.HKD
  ( test_tensor_ad_hkd,
  )
where

import Control.Lens ((&), (.~))
import Data.Complex (Complex (..))
import Data.Functor.Compose (Compose (..))
import Data.Functor.Identity (Identity (..))
import Data.Functor.Product (Product (..))
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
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
import Janus.Tensor.Index (IxDyn, IxFin, IxKind (..), bindDim, emptyDimEnv)
import Janus.Tensor.Linalg (matvec, solveLinear, tabFromList)
import Janus.Tensor.Lower.CPU (defaultCompileConfig)
import Janus.Tensor.Lower.CUDA (CUDACompileConfig (..), defaultCUDACompileConfig)
import Janus.Tensor.Pack (iterateWith, iterateWithCtx)
import Linear (Quaternion (..), V2 (..), V3 (..))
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
-- Plain Generic Records (zero AD wrappers!)
--------------------------------------------------------------------------------

data TinyLayer dIn dOut = TinyLayer
  { tlW :: !(MatrixTab dOut dIn (Expr Double)),
    tlB :: !(VectorTab dOut (Expr Double))
  }
  deriving stock (Generic)

-- | Nested plain Generic model mixing 2D matrices, 1D vectors, and a scalar
-- gain (total 3*2 + 3 + 3 + 1 = 13 scalars).
data TinyNet = TinyNet
  { tnLayer :: !(TinyLayer 2 3),
    tnReadout :: !(VectorTab 3 (Expr Double)),
    tnScale :: !(Expr Double)
  }
  deriving stock (Generic)

data MultiOut = MultiOut
  { moVec :: !(VectorTab 3 (Expr Double)),
    moScalar :: !(Expr Double)
  }
  deriving stock (Generic)

data MixedRealComplex = MixedRealComplex
  { mrcAlpha :: !(Expr Double),
    mrcZ :: !(VectorTab 2 (Expr (Complex Double)))
  }
  deriving stock (Generic)

data PairScalars = PairScalars
  { psX :: !(Expr Double),
    psY :: !(Expr Double),
    psVec :: !(VectorTab 2 (Expr Double))
  }
  deriving stock (Generic)

tinyNetForward :: VectorTab 2 (Expr Double) -> TinyNet -> MultiOut
tinyNetForward xIn (TinyNet (TinyLayer w b) r sc) =
  let wx = matvec w xIn
      hid = forIx @(IxFin 3) (\i -> tanh ((wx ! i) + (b ! i)))
      outS = sc * sumIx @(IxFin 3) (\i -> (r ! i) * (hid ! i)) + 0.1 * sc * sc
   in MultiOut hid outS

tinyNetLoss :: VectorTab 2 (Expr Double) -> TinyNet -> Expr Double
tinyNetLoss xIn net =
  let MultiOut hid outS = tinyNetForward xIn net
   in outS * outS + 0.25 * sumIx @(IxFin 3) (\i -> (hid ! i) * (hid ! i)) + 0.05 * sumSquares net

--------------------------------------------------------------------------------
-- Test Suite
--------------------------------------------------------------------------------

test_tensor_ad_hkd :: TestTree
test_tensor_ad_hkd =
  testGroup
    "Janus.Tensor.AD.HKD"
    [ testCase "Nested Generic record grad/valueAndGrad/jvp/vjp & 4-way backend parity" checkNestedGenericGradJvpVjp,
      testCase "Mixed real Double + Complex Double Generic record Wirtinger grad/jvp" checkMixedRealComplexGeneric,
      testCase "Standard containers (tuples, :&:, V3, Quaternion, [], NonEmpty, Vector, Seq, Map, Either, Product, Compose) & diff/diff'" checkContainersAndDiff,
      testCase "Higher-order AD on Generic records: 3-way HVP, hessianDiag, laplacian & forwardLaplacian" checkHigherOrderGeneric,
      testCase "Structured inverse AD (ihvp, ihvpCG, newtonStep), remat, customAD/customVJP, implicitDiff, stationaryValue" checkInverseRematImplicitGeneric,
      testCase "AdamState + adamStepDefault + iterateWith/iterateWithCtx & direct runValueAndGrad runners" checkAdamAndHostRunners
    ]

--------------------------------------------------------------------------------
-- 1. Nested Generic Record: grad, valueAndGrad, multi-output jvp/vjp, 4-way parity
--------------------------------------------------------------------------------

checkNestedGenericGradJvpVjp :: Assertion
checkNestedGenericGradJvpVjp = do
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
      evalLoss = runTensorIO cfg emptyDimEnv (tinyNetLoss xInTab)

      gradNet :: TinyNet -> TinyNet
      gradNet = grad (tinyNetLoss xInTab)

  gFD <- fdGrad 1.0e-6 evalLoss pVec
  gIO <- runTensorIO cfg emptyDimEnv gradNet pVec
  gC <- runTensorC bCfg cfg emptyDimEnv gradNet pVec
  gCU <- runTensorCUDAIO cuCfg emptyDimEnv gradNet pVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv gradNet pVec
  gDF <- either (\c -> assertFailure ("Generic grad CUDADejaFu failed: " <> show c)) pure eDF

  assertVecApprox "Generic record grad IO vs FD" 1e-5 gFD gIO
  assertVecApprox "Generic record grad C vs IO" 1e-10 gIO gC
  assertVecApprox "Generic record grad CUDA vs IO" 1e-10 gIO gCU
  assertVecApprox "Generic record grad CUDADejaFu vs IO" 1e-10 gIO gDF

  -- Multi-output JVP / VJP inner-product adjointness: <J*v, u> == <v, J^T*u>
  let adjCheckFn :: TinyNet -> TinyNet -> MultiOut -> VectorTab 2 (Expr Double)
      adjCheckFn p v u =
        let (_, jv) = jvp (tinyNetForward xInTab) p v
            (_, jtu) = vjp (tinyNetForward xInTab) p u
         in tabFromList @(IxFin 2) [paramDotDouble jv u, paramDotDouble v jtu]

  adjOut <- runTensorIO cfg emptyDimEnv adjCheckFn pVec vVec uVec
  assertValApprox "Multi-output Generic <J*v, u> == <v, J^T*u>" 1e-10 (adjOut VS.! 0) (adjOut VS.! 1)

--------------------------------------------------------------------------------
-- 2. Mixed Real Double + Complex Double Generic Record (Wirtinger AD)
--------------------------------------------------------------------------------

checkMixedRealComplexGeneric :: Assertion
checkMixedRealComplexGeneric = do
  let cfg = defaultCompileConfig
      obj :: MixedRealComplex -> Expr Double
      obj (MixedRealComplex alpha z) =
        let z0 = z ! IxConst 0
            z1 = z ! IxConst 1
         in alpha * alpha * (magSqT z0 + 2.0 * magSqT z1) + alpha * realPartT (z0 * conjT z1)

      mkRec :: VectorTab 5 (Expr Double) -> MixedRealComplex
      mkRec raw =
        MixedRealComplex
          (raw ! IxConst 0)
          ( forIx @(IxFin 2) $ \(IxOrd o) ->
              select
                (o .== 0)
                (mkComplexT (raw ! IxConst 1) (raw ! IxConst 2))
                (mkComplexT (raw ! IxConst 3) (raw ! IxConst 4))
          )

      runMixed :: VectorTab 5 (Expr Double) -> VectorTab 5 (Expr Double)
      runMixed raw =
        let MixedRealComplex gAlpha gZ = grad obj (mkRec raw)
            g0 = gZ ! IxConst 0
            g1 = gZ ! IxConst 1
         in tabFromList @(IxFin 5) [gAlpha, realPartT g0, imagPartT g0, realPartT g1, imagPartT g1]

      x0 = VS.fromList [1.3, 0.5, -0.7, 0.9, 0.4 :: Double]
      v0 = VS.fromList [0.2, -0.3, 0.5, 0.4, -0.6 :: Double]

  gFD <- fdGrad 1.0e-6 (runTensorIO cfg emptyDimEnv (obj . mkRec)) x0
  gAD <- runTensorIO cfg emptyDimEnv runMixed x0
  assertVecApprox "Mixed real+complex Generic grad vs FD" 1e-5 gFD gAD

  jvpOut <- runTensorIO cfg emptyDimEnv (\raw dir -> snd (jvpScalar obj (mkRec raw) (mkRec dir))) x0 v0
  let expectedDir = VS.sum (VS.zipWith (*) gAD v0)
  assertValApprox "Mixed real+complex Generic jvp vs <grad, v>" 1e-10 expectedDir jvpOut

--------------------------------------------------------------------------------
-- 3. Standard Containers & Scalar `diff` / `diff'`
--------------------------------------------------------------------------------

checkContainersAndDiff :: Assertion
checkContainersAndDiff = do
  let cfg = defaultCompileConfig
      x0 = VS.fromList [0.4, -0.6, 0.8 :: Double]

      -- (a) Scalar diff / diff'
      scalarF :: Expr Double -> Expr Double
      scalarF x = sin (x * x) + exp x
      expectedVal = sin (0.7 * 0.7) + exp 0.7
      expectedDeriv = 2.0 * 0.7 * cos (0.7 * 0.7) + exp 0.7

  dVal <- runTensorIO cfg emptyDimEnv (diff scalarF) (0.7 :: Double)
  (pVal, dVal') <- runTensorIO cfg emptyDimEnv (\x -> let (y, dy) = diff' scalarF x in tabFromList @(IxFin 2) [y, dy]) (0.7 :: Double) >>= \v -> pure (v VS.! 0, v VS.! 1)
  assertValApprox "diff scalar derivative" 1e-11 expectedDeriv dVal
  assertValApprox "diff' primal" 1e-11 expectedVal pVal
  assertValApprox "diff' derivative" 1e-11 expectedDeriv dVal'

      -- (b) :&: and Tuple
  let pairFn :: (Expr Double :&: VectorTab 2 (Expr Double)) -> Expr Double
      pairFn (s :&: v) = exp s * ((v ! IxConst 0) * (v ! IxConst 0) + sin (v ! IxConst 1))

  gPairAD <- runTensorIO cfg emptyDimEnv (grad pairFn) x0
  gPairFD <- fdGrad 1.0e-6 (runTensorIO cfg emptyDimEnv pairFn) x0
  assertVecApprox ":&: grad vs FD" 1e-5 gPairFD gPairAD

      -- (c) V3 (Expr Double)
  let v3Fn :: V3 (Expr Double) -> Expr Double
      v3Fn (V3 x y z) = x * y + sin (y * z) + z * z * x

  gV3AD <- runTensorIO cfg emptyDimEnv (grad v3Fn) x0
  gV3FD <- fdGrad 1.0e-6 (runTensorIO cfg emptyDimEnv v3Fn) x0
  assertVecApprox "V3 grad vs FD" 1e-5 gV3FD gV3AD

      -- (d) Quaternion, List, NonEmpty, Boxed Vector, Seq, Map, Either, Product, Compose
  let listFn :: [Expr Double] -> Expr Double
      listFn [a, b, c] = a * b * b + cos (b * c) + a * c
      listFn _ = 0

      runList :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      runList r =
        case grad listFn [r ! IxConst 0, r ! IxConst 1, r ! IxConst 2] of
          [ga, gb, gc] -> tabFromList @(IxFin 3) [ga, gb, gc]
          _ -> forIx (const 0)

      runNonEmpty :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      runNonEmpty r =
        case grad
          ( \ne -> case ne of
              a :| [b, c] -> a * b * b + cos (b * c) + a * c
              _ -> 0
          )
          ((r ! IxConst 0) :| [r ! IxConst 1, r ! IxConst 2]) of
          ga :| [gb, gc] -> tabFromList @(IxFin 3) [ga, gb, gc]
          _ -> forIx (const 0)

      runBoxedVec :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      runBoxedVec r =
        let g =
              grad
                (\v -> (v V.! 0) * (v V.! 1) * (v V.! 1) + cos ((v V.! 1) * (v V.! 2)) + (v V.! 0) * (v V.! 2))
                (V.fromList [r ! IxConst 0, r ! IxConst 1, r ! IxConst 2])
         in tabFromList @(IxFin 3) [g V.! 0, g V.! 1, g V.! 2]

      runSeq :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      runSeq r =
        let g =
              grad
                (\s -> (s `Seq.index` 0) * (s `Seq.index` 1) * (s `Seq.index` 1) + cos ((s `Seq.index` 1) * (s `Seq.index` 2)) + (s `Seq.index` 0) * (s `Seq.index` 2))
                (Seq.fromList [r ! IxConst 0, r ! IxConst 1, r ! IxConst 2])
         in tabFromList @(IxFin 3) [g `Seq.index` 0, g `Seq.index` 1, g `Seq.index` 2]

      runMap :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      runMap r =
        let m0 = Map.fromList [(0 :: Int, r ! IxConst 0), (1, r ! IxConst 1), (2, r ! IxConst 2)]
            g =
              grad
                (\m -> (m Map.! 0) * (m Map.! 1) * (m Map.! 1) + cos ((m Map.! 1) * (m Map.! 2)) + (m Map.! 0) * (m Map.! 2))
                m0
         in tabFromList @(IxFin 3) [g Map.! 0, g Map.! 1, g Map.! 2]

      runProdCompose :: VectorTab 3 (Expr Double) -> VectorTab 3 (Expr Double)
      runProdCompose r =
        let inp = Pair (Identity (r ! IxConst 0)) (Compose [Identity (r ! IxConst 1), Identity (r ! IxConst 2)])
         in case grad
              ( \pc -> case pc of
                  Pair (Identity a) (Compose [Identity b, Identity c]) -> a * b * b + cos (b * c) + a * c
                  _ -> 0
              )
              inp of
              Pair (Identity ga) (Compose [Identity gb, Identity gc]) -> tabFromList @(IxFin 3) [ga, gb, gc]
              _ -> forIx (const 0)

      runQuat :: VectorTab 4 (Expr Double) -> VectorTab 4 (Expr Double)
      runQuat r =
        let q0 = Quaternion (r ! IxConst 0) (V3 (r ! IxConst 1) (r ! IxConst 2) (r ! IxConst 3))
            Quaternion gw (V3 gx gy gz) =
              grad (\(Quaternion w (V3 x y z)) -> w * w + 2 * x * y + sin (y * z) + w * z) q0
         in tabFromList @(IxFin 4) [gw, gx, gy, gz]

      runEither :: VectorTab 2 (Expr Double) -> VectorTab 2 (Expr Double)
      runEither r =
        case grad
          (\e -> case e of Left (V2 a b) -> a * a + a * b; Right c -> c)
          (Left (V2 (r ! IxConst 0) (r ! IxConst 1)) :: Either (V2 (Expr Double)) (Expr Double)) of
          Left (V2 ga gb) -> tabFromList @(IxFin 2) [ga, gb]
          Right _ -> forIx (const 0)

  gListFD <- fdGrad 1.0e-6 (runTensorIO cfg emptyDimEnv (\(r :: VectorTab 3 (Expr Double)) -> listFn [r ! IxConst 0, r ! IxConst 1, r ! IxConst 2])) x0
  gList <- runTensorIO cfg emptyDimEnv runList x0
  gNE <- runTensorIO cfg emptyDimEnv runNonEmpty x0
  gBV <- runTensorIO cfg emptyDimEnv runBoxedVec x0
  gSq <- runTensorIO cfg emptyDimEnv runSeq x0
  gMp <- runTensorIO cfg emptyDimEnv runMap x0
  gPC <- runTensorIO cfg emptyDimEnv runProdCompose x0
  assertVecApprox "List grad vs FD" 1e-5 gListFD gList
  assertVecApprox "NonEmpty grad == List grad" 1e-12 gList gNE
  assertVecApprox "Boxed Vector grad == List grad" 1e-12 gList gBV
  assertVecApprox "Seq grad == List grad" 1e-12 gList gSq
  assertVecApprox "Map grad == List grad" 1e-12 gList gMp
  assertVecApprox "Product/Compose grad == List grad" 1e-12 gList gPC

  let qIn = VS.fromList [0.3, -0.5, 0.7, 0.2 :: Double]
  gQAD <- runTensorIO cfg emptyDimEnv runQuat qIn
  gQFD <- fdGrad 1.0e-6 (runTensorIO cfg emptyDimEnv (\(r :: VectorTab 4 (Expr Double)) -> let (w, x, y, z) = (r ! IxConst 0, r ! IxConst 1, r ! IxConst 2, r ! IxConst 3) in w * w + 2 * x * y + sin (y * z) + w * z)) qIn
  assertVecApprox "Quaternion grad vs FD" 1e-5 gQFD gQAD

  gEith <- runTensorIO cfg emptyDimEnv runEither (VS.fromList [1.5, -2.0 :: Double])
  assertVecApprox "Either grad" 1e-12 (VS.fromList [1.0, 1.5]) gEith

--------------------------------------------------------------------------------
-- 4. Higher-Order AD on Generic Records: 3-way HVP, hessianDiag, laplacian, forwardLaplacian
--------------------------------------------------------------------------------

checkHigherOrderGeneric :: Assertion
checkHigherOrderGeneric = do
  let cfg = defaultCompileConfig
      xInTab :: VectorTab 2 (Expr Double)
      xInTab = forIx @(IxFin 2) (\(IxOrd o) -> select (o .== 0) 0.5 (-0.3))
      pVec = VS.fromList [0.25, -0.4, 0.3, 0.5, -0.2, 0.35, 0.1, -0.2, 0.3, 0.6, -0.4, 0.25, 0.9 :: Double]
      vVec = VS.fromList [0.3, -0.2, 0.4, -0.1, 0.25, -0.35, 0.2, 0.15, -0.3, 0.4, -0.2, 0.1, 0.5 :: Double]

  hFR <- runTensorIO cfg emptyDimEnv (hvp (tinyNetLoss xInTab)) pVec vVec
  hRF <- runTensorIO cfg emptyDimEnv (vhp (tinyNetLoss xInTab)) pVec vVec
  hRR <- runTensorIO cfg emptyDimEnv (hvpRevOverRev (tinyNetLoss xInTab)) pVec vVec
  assertVecApprox "Generic hvp == vhp" 1e-10 hFR hRF
  assertVecApprox "Generic hvp == hvpRevOverRev" 1e-10 hFR hRR

  let psObj :: PairScalars -> Expr Double
      psObj (PairScalars x y v) =
        let v0 = v ! IxConst 0
            v1 = v ! IxConst 1
         in sin (x * y) + exp (0.4 * v0) * (x + v1) + v0 * v0 * v1 + y * y * y
      qVec = VS.fromList [0.4, -0.5, 0.7, -0.3 :: Double]

  hDiag <- runTensorIO cfg emptyDimEnv (hessianDiag psObj) qVec
  lapVal <- runTensorIO cfg emptyDimEnv (laplacian psObj) qVec
  (fVal, fGrad, fLap) <-
    runTensorIO
      cfg
      emptyDimEnv
      ( \(p :: PairScalars) ->
          let (val, PairScalars gx gy gv, lp) = forwardLaplacian psObj p
           in tabFromList @(IxFin 6) [val, gx, gy, gv ! IxConst 0, gv ! IxConst 1, lp]
      )
      qVec
      >>= \out -> pure (out VS.! 0, VS.slice 1 4 out, out VS.! 5)
  gRev <- runTensorIO cfg emptyDimEnv (grad psObj) qVec
  pDirect <- runTensorIO cfg emptyDimEnv psObj qVec

  assertValApprox "trace(hessianDiag) == laplacian" 1e-10 (VS.sum hDiag) lapVal
  assertValApprox "forwardLaplacian val == primal" 1e-10 pDirect fVal
  assertVecApprox "forwardLaplacian grad == grad" 1e-10 gRev fGrad
  assertValApprox "forwardLaplacian lap == laplacian" 1e-10 lapVal fLap

--------------------------------------------------------------------------------
-- 5. Inverse AD, remat, customAD/customVJP, implicitDiff, stationaryValue
--------------------------------------------------------------------------------

checkInverseRematImplicitGeneric :: Assertion
checkInverseRematImplicitGeneric = do
  let cfg = defaultCompileConfig
      convexObj :: PairScalars -> Expr Double
      convexObj (PairScalars x y v) =
        let v0 = v ! IxConst 0
            v1 = v ! IxConst 1
         in 1.5 * x * x + 2.0 * y * y + 0.5 * x * y + 1.8 * v0 * v0 + 1.2 * v1 * v1 + 0.3 * v0 * v1 + 0.1 * (x * v0 + y * v1)

      qVec = VS.fromList [0.5, -0.3, 0.7, -0.4 :: Double]
      vVec = VS.fromList [0.2, 0.6, -0.5, 0.3 :: Double]

  hInvV <- runTensorIO cfg emptyDimEnv (\p rhs -> hvp convexObj p (ihvp convexObj p rhs)) qVec vVec
  hInvCGV <- runTensorIO cfg emptyDimEnv (\p rhs -> hvp convexObj p (ihvpCG 12 0.0 convexObj p rhs)) qVec vVec
  assertVecApprox "Generic hvp(ihvp v) == v" 1e-8 vVec hInvV
  assertVecApprox "Generic hvp(ihvpCG v) == v" 1e-7 vVec hInvCGV

  afterNewton <- runTensorIO cfg emptyDimEnv (\p -> paramAdd p (newtonStep convexObj p)) qVec
  assertVecApprox "Generic newtonStep reaches exact minimum 0 in 1 step" 1e-8 (VS.replicate 4 0.0) afterNewton

  -- remat & customVJP on Generic records
  let blockFn :: PairScalars -> MultiOut
      blockFn (PairScalars x y v) =
        MultiOut
          (forIx @(IxFin 3) (\(IxOrd o) -> tanh (x * (v ! IxConst 0) + y * (v ! IxConst 1) + castT o * 0.2)))
          (exp (0.2 * x) + sin y)
      lossPlain p = let MultiOut mv ms = blockFn p in ms * ms + sumIx @(IxFin 3) (\i -> (mv ! i) * (mv ! i))
      lossRemat p = let MultiOut mv ms = remat "test_generic_remat" blockFn p in ms * ms + sumIx @(IxFin 3) (\i -> (mv ! i) * (mv ! i))

  gP <- runTensorIO cfg emptyDimEnv (grad lossPlain) qVec
  gR <- runTensorIO cfg emptyDimEnv (grad lossRemat) qVec
  assertVecApprox "remat Generic grad == plain grad" 1e-11 gP gR

  -- customAD & customVJP on PairScalars -> Expr Double
  let customSqFn :: PairScalars -> Expr Double
      customSqFn =
        customVJP
          "custom_vjp_pair"
          (\p -> 0.5 * sumSquares p)
          (\p _ barY -> paramScale barY p)
  gCus <- runTensorIO cfg emptyDimEnv (grad customSqFn) qVec
  assertVecApprox "customVJP Generic grad == p" 1e-12 qVec gCus

  -- implicitDiff & stationaryValue on Generic parameter record
  let buildA :: PairScalars -> MatrixTab 2 2 (Expr Double)
      buildA (PairScalars x y _) =
        forIx @(IxProd (IxFin 2) (IxFin 2)) $ \(IxPair (IxOrd r) (IxOrd c)) ->
          select (r .== c) (select (r .== 0) (2.0 + x * x) (3.0 + y * y)) 0.25
      solveZ :: PairScalars -> VectorTab 2 (Expr Double)
      solveZ p@(PairScalars _ _ v) = solveLinear (buildA p) v
      resZ :: PairScalars -> VectorTab 2 (Expr Double) -> VectorTab 2 (Expr Double)
      resZ p@(PairScalars _ _ v) z =
        let az = matvec (buildA p) z
         in forIx @(IxFin 2) (\i -> (az ! i) - (v ! i))
      impZ :: PairScalars -> VectorTab 2 (Expr Double)
      impZ =
        implicitDiff
          solveZ
          ImplicitSpec
            { impName = "generic_linear_eq",
              impResidual = resZ,
              impLinSolve = \p _ rhs -> solveLinear (buildA p) rhs,
              impAdjSolve = \p _ barZ -> solveLinear (transposeTab (buildA p)) barZ,
              impBatchLinSolve = Nothing
            }
      impLoss p = let z = impZ p in 0.5 * sumIx @(IxFin 2) (\i -> (z ! i) * (z ! i))
      directLoss p = let z = solveZ p in 0.5 * sumIx @(IxFin 2) (\i -> (z ! i) * (z ! i))

  gImp <- runTensorIO cfg emptyDimEnv (grad impLoss) qVec
  gDir <- runTensorIO cfg emptyDimEnv (grad directLoss) qVec
  assertVecApprox "implicitDiff Generic grad == direct grad" 1e-10 gDir gImp

  let statObj :: PairScalars -> VectorTab 2 (Expr Double) -> Expr Double
      statObj p@(PairScalars _ _ v) z =
        let az = matvec (buildA p) z
         in 0.5 * sumIx @(IxFin 2) (\i -> (z ! i) * (az ! i)) - sumIx @(IxFin 2) (\i -> (v ! i) * (z ! i))
      statVal :: PairScalars -> Expr Double
      statVal =
        stationaryValue
          StationarySpec
            { svName = "generic_stat_quad",
              svObj = statObj,
              svSolve = solveZ,
              svDOF = Nothing
            }
      statDirect p = statObj p (solveZ p)

  gStat <- runTensorIO cfg emptyDimEnv (grad statVal) qVec
  gStatDir <- runTensorIO cfg emptyDimEnv (grad statDirect) qVec
  assertVecApprox "stationaryValue Generic grad == direct grad" 1e-10 gStatDir gStat

--------------------------------------------------------------------------------
-- 6. AdamState + iterateWith/iterateWithCtx & Joint Host Runners
--------------------------------------------------------------------------------

checkAdamAndHostRunners :: Assertion
checkAdamAndHostRunners = do
  bCfg <- getBuildCfg
  let cfg = defaultCompileConfig
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xInTab :: VectorTab 2 (Expr Double)
      xInTab = forIx @(IxFin 2) (\(IxOrd o) -> select (o .== 0) 0.7 (-0.4))
      pVec = VS.fromList [0.3, -0.5, 0.2, 0.4, -0.1, 0.6, 0.15, -0.25, 0.35, 0.8, -0.3, 0.5, 1.2 :: Double]

  -- Direct runValueAndGradIO / C / CUDAIO / CUDADejaFu on TinyNet -> Expr Double
  (vIO, gIO) <- runValueAndGradIO cfg emptyDimEnv (tinyNetLoss xInTab) pVec
  (vC, gC) <- runValueAndGradC bCfg cfg emptyDimEnv (tinyNetLoss xInTab) pVec
  (vCU, gCU) <- runValueAndGradCUDAIO cuCfg emptyDimEnv (tinyNetLoss xInTab) pVec
  (eDF, _) <- runValueAndGradCUDADejaFu cuCfg emptyDimEnv (tinyNetLoss xInTab) pVec
  (vDF, gDF) <- either (\c -> assertFailure ("runValueAndGradCUDADejaFu failed: " <> show c)) pure eDF

  assertValApprox "runValueAndGradC val vs IO" 1e-10 vIO vC
  assertValApprox "runValueAndGradCUDAIO val vs IO" 1e-10 vIO vCU
  assertValApprox "runValueAndGradCUDADejaFu val vs IO" 1e-10 vIO vDF
  assertVecApprox "runValueAndGradC grad vs IO" 1e-10 gIO gC
  assertVecApprox "runValueAndGradCUDAIO grad vs IO" 1e-10 gIO gCU
  assertVecApprox "runValueAndGradCUDADejaFu grad vs IO" 1e-10 gIO gDF

  -- AdamState + adamStepDefault + iterateWithCtx over TinyNet across IO and C
  let dEnv = bindDim "Steps" 15 emptyDimEnv
      trainProg :: VectorTab 2 (Expr Double) -> TinyNet -> VectorTab 2 (Expr Double)
      trainProg xIn p0 =
        let (finSt, _) =
              iterateWithCtx @(IxDyn "Steps")
                ( \t xC st ->
                    let (lv, g) = valueAndGrad (tinyNetLoss xC) (adamParams st)
                     in (adamStepDefault 0.08 t st g, tabFromList @(IxFin 1) [lv])
                )
                xIn
                (initAdam p0)
         in tabFromList @(IxFin 2) [tinyNetLoss xIn p0, tinyNetLoss xIn (adamParams finSt)]
      xInVec = VS.fromList [0.7, -0.4 :: Double]

  outIO <- runTensorIO cfg dEnv trainProg xInVec pVec
  outC <- runTensorC bCfg cfg dEnv trainProg xInVec pVec
  assertVecApprox "iterateWithCtx AdamState C vs IO" 1e-10 outIO outC
  assertBool
    ("AdamState training decreased TinyNet loss: " <> show (outIO VS.! 0) <> " -> " <> show (outIO VS.! 1))
    (outIO VS.! 1 < outIO VS.! 0 * 0.5)

  -- Context-free iterateWith over AdamState
  let trainNoCtx :: TinyNet -> Expr Double
      trainNoCtx p0 =
        let (finSt, _) =
              iterateWith @(IxDyn "Steps")
                ( \t st ->
                    let (lv, g) = valueAndGrad (tinyNetLoss xInTab) (adamParams st)
                     in (adamStepDefault 0.08 t st g, tabFromList @(IxFin 1) [lv])
                )
                (initAdam p0)
         in tinyNetLoss xInTab (adamParams finSt)
  endNoCtx <- runTensorIO cfg dEnv trainNoCtx pVec
  assertValApprox "iterateWith == iterateWithCtx final loss" 1e-10 (outIO VS.! 1) endNoCtx
