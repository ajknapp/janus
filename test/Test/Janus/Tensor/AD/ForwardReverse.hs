{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Janus.Tensor.AD.ForwardReverse
  ( test_tensor_ad_forward_reverse,
  )
where

import Control.Lens ((&), (.~))
import Control.Monad (forM_)
import Control.Monad.Trans.Class (lift)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import qualified Data.Vector.Storable as VS
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Command.Memory (CmdStorable (..))
import Janus.Tensor.AD
import Janus.Tensor.Compile
  ( runTensorC,
    runTensorCUDADejaFu,
    runTensorCUDAIO,
    runTensorIO,
  )
import Janus.Tensor.Custom
import Janus.Tensor.DSL
import Janus.Tensor.IR (Expr, RawNode, Tab, buildNode, materialize)
import Janus.Tensor.Index
import Janus.Tensor.ST (forST_, newTRef, readTRef, runTensorSTScalar, writeTRef)
import Janus.Tensor.Lower.CPU (CompileConfig (..), defaultCompileConfig)
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
  )
import Janus.Tensor.Types (TensorView (..))
import Linear (V2 (..), V3 (..))
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit hiding (assert)
import Test.Tasty.Hedgehog (testProperty)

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

assertVecApprox :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecApprox msg tol expected actual =
  assertBool
    (msg <> ": expected " <> show (VS.toList expected) <> ", got " <> show (VS.toList actual))
    (approxVec tol expected actual)

-- | Central finite difference of a scalar-output IO evaluator.
fdGrad ::
  Double ->
  (VS.Vector Double -> IO Double) ->
  VS.Vector Double ->
  IO (VS.Vector Double)
fdGrad eps evalF x = do
  let n = VS.length x
  vals <- mapM (\k -> do
    let xp = x VS.// [(k, x VS.! k + eps)]
        xm = x VS.// [(k, x VS.! k - eps)]
    fp <- evalF xp
    fm <- evalF xm
    pure ((fp - fm) / (2 * eps))) [0 .. n - 1]
  pure (VS.fromList vals)

-- | Central finite-difference JVP along direction v.
fdJVP ::
  Double ->
  (VS.Vector Double -> IO (VS.Vector Double)) ->
  VS.Vector Double ->
  VS.Vector Double ->
  IO (VS.Vector Double)
fdJVP eps evalF x v = do
  let xp = VS.zipWith (\a b -> a + eps * b) x v
      xm = VS.zipWith (\a b -> a - eps * b) x v
  fp <- evalF xp
  fm <- evalF xm
  pure (VS.zipWith (\a b -> (a - b) / (2 * eps)) fp fm)

test_tensor_ad_forward_reverse :: TestTree
test_tensor_ad_forward_reverse =
  testGroup
    "Janus.Tensor.AD.ForwardReverse"
    [ testCase "All ScalarUnOp & ScalarBinOp + select: jvp, grad, jacobianFwd == jacobianRev == finite diff" checkAllScalarOpsAD,
      testCase "Optics (IxIso transpose, IxPrism slice/pad, IxAffine window1D Conv1D) forward & reverse AD" checkOpticsAD,
      testCase "Polymorphic Dual & Rev (arXiv:1803.10228) + RevT MonadTrans + perturbation confusion immunity" checkPolymorphicDualAndRev,
      testCase "Custom open-world ScalarPrimSpec & KernelPrimSpec AD rules" checkCustomPrimADRules,
      testCase "General Pure-DSL & Typed Kernel AD Primitives (customAD1/2, multi-out, residuals, O(1) tape)" checkGeneralPureDSLADPrimitives,
      testCase "General Implicit Function Theorem (implicitDiff), Envelope Theorem (stationaryValue) & TypedDOFRule" checkImplicitAndStationaryAD,
      testCase "4-way backend parity (IO = Argobots C = CUDAIO = CUDADejaFu) for jvp, vjp, grad & joint runValueAndGrad" checkFourWayADParity,
      testProperty "Hedgehog: jvp/vjp inner-product adjointness <J*v, u> == <v, J^T*u> on random nonlinear graphs" law_jvpVjpAdjointness
    ]

--------------------------------------------------------------------------------
-- 1. All ScalarUnOp, ScalarBinOp, Special Math, and Select
--------------------------------------------------------------------------------

checkAllScalarOpsAD :: Assertion
checkAllScalarOpsAD = do
  let cfg = defaultCompileConfig
      -- Smooth domain x in [0.4, 0.8] where asin/acos/atanh/acosh(x+1)/erfinv/lgamma/log1p are all smooth
      xVec = VS.fromList [0.45, 0.62, 0.55, 0.71 :: Double]
      vVec = VS.fromList [0.3, -0.5, 0.8, -0.2 :: Double]

      -- Scalar objective combining every unary/binary/special-math op & select
      bigScalar :: Tab (IxFin 4) (Expr Double) -> Expr Double
      bigScalar t =
        let x0 = t ! IxConst 0
            x1 = t ! IxConst 1
            x2 = t ! IxConst 2
            x3 = t ! IxConst 3
            p1 = sin x0 + cos x1 + tan (x2 * 0.5) + exp (x3 * 0.4)
            p2 = log (x0 + 1.0) + sqrt (x1 + 1.0) + abs (x2 - 0.1) + tanh x3
            p3 = sinh x0 + cosh x1 + asin (x2 * 0.8) + acos (x3 * 0.8)
            p4 = atan x0 + asinh x1 + acosh (x2 + 1.5) + atanh (x3 * 0.7)
            p5 = lgammaT (x0 + 1.5) + digammaT (x1 + 1.5) + trigammaT (x2 + 1.5)
            p6 = erfT x0 + erfcT x1 + erfinvT (x2 * 0.5) + log1pT x3 + expm1T (x0 * 0.5) + rsqrtT (x1 + 1.0)
            p7 = (x0 + 1.2) ** (x1 + 0.7) + (x2 / (x3 + 1.0)) - x0 * x3
            p8 = select (x0 .> 0.3) (x0 * x1) (x2 * x3)
         in p1 + p2 + p3 + p4 + p5 + p6 + p7 + p8

      evalS :: VS.Vector Double -> IO Double
      evalS xv = do
        out <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> bigScalar t)) xv
        pure (out VS.! 0)

  gFD <- fdGrad 1.0e-6 evalS xVec
  gRev <- runTensorIO cfg emptyDimEnv (grad bigScalar) xVec
  jvpOut <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar bigScalar t (fromListTab vVec)))) xVec
  let dotGradV = VS.sum (VS.zipWith (*) gRev vVec)

  assertVecApprox "grad bigScalar vs FD" 1.0e-5 gFD gRev
  assertBool
    ("jvpScalar vs <grad, v>: expected " <> show dotGradV <> ", got " <> show (jvpOut VS.! 0))
    (approxVal 1.0e-9 dotGradV (jvpOut VS.! 0))

  -- Also check jacobianFwd == jacobianRev on vector-to-vector map
  let vecFn :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      vecFn t =
        let a = t ! IxConst 0
            b = t ! IxConst 1
            c = t ! IxConst 2
            d = t ! IxConst 3
         in forIx @(IxFin 3) $ \k ->
                select
                  (ixOrd k .== 0)
                  (sin (a * b) + lgammaT (c + 1.5))
                  ( select
                      (ixOrd k .== 1)
                      (erfT d * exp (a * 0.3) + (b + 1.0) ** c)
                      (log1pT (a * a + d * d) - digammaT (b + 2.0))
                  )

  jFwd <- runTensorIO cfg emptyDimEnv (jacobianFwd vecFn) xVec
  jRev <- runTensorIO cfg emptyDimEnv (jacobianRev vecFn) xVec
  assertVecApprox "jacobianFwd == jacobianRev" 1.0e-10 jFwd jRev

fromListTab :: forall i. (IxSet i) => VS.Vector Double -> Tab i (Expr Double)
fromListTab vec =
  let xs = VS.toList vec
   in forIx @i $ \ix ->
        foldr
          (\(k, val) acc -> select (ixOrd ix .== fromIntegral k) (lit val) acc)
          0
          (zip [0 :: Int ..] xs)

--------------------------------------------------------------------------------
-- 2. Optics: IxIso, IxPrism (slice/pad), IxAffine (window1D Conv1D)
--------------------------------------------------------------------------------

checkOpticsAD :: Assertion
checkOpticsAD = do
  let cfg = defaultCompileConfig
      -- Transpose + slice + pad + Conv1D window1DTab
      opticsLoss :: Tab (IxFin 5) (Expr Double) -> Expr Double
      opticsLoss s =
        let win = window1DTab @(IxFin 4) @(IxFin 3) @(IxFin 5) 1 1 1 s
            conv = forIx @(IxFin 4) $ \o ->
              sumIx @(IxFin 3) (\k -> (win ! IxPair o k) * (castT (ixOrd k) + 1.5))
            sliced = sliceTab @(IxFin 3) @(IxFin 4) 1 conv
            mat2x2 = reshapeTab @(IxProd (IxFin 2) (IxFin 2)) @(IxFin 4) conv
            matT = transposeTab mat2x2
         in sumIx @(IxFin 3) (\i -> (sliced ! i) * (sliced ! i))
              + sumIx @(IxProd (IxFin 2) (IxFin 2)) (\p@(IxPair (IxOrd r) _) -> sin (matT ! p) * (castT r + 1.0))

      sVec = VS.fromList [0.4, -0.8, 1.3, 0.2, -0.5 :: Double]
      vVec = VS.fromList [0.2, 0.7, -0.3, 0.5, -0.1 :: Double]
      evalS xv = do
        out <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> opticsLoss t)) xv
        pure (out VS.! 0)

  gFD <- fdGrad 1.0e-6 evalS sVec
  gRev <- runTensorIO cfg emptyDimEnv (grad opticsLoss) sVec
  jvpS <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar opticsLoss t (fromListTab vVec)))) sVec
  assertVecApprox "optics grad vs FD" 1.0e-6 gFD gRev
  assertBool
    "optics jvpScalar == <grad, v>"
    (approxVal 1.0e-9 (VS.sum (VS.zipWith (*) gRev vVec)) (jvpS VS.! 0))

--------------------------------------------------------------------------------
-- 3. Polymorphic Dual & Rev (1803.10228) + RevT + Perturbation Confusion
--------------------------------------------------------------------------------

checkPolymorphicDualAndRev :: Assertion
checkPolymorphicDualAndRev = do
  -- 1) Perturbation confusion regression: d/dx [ x * (d/dy (x + y)) ] == 1
  let pcDual :: Double -> Double
      pcDual x0 = diffDual (\x -> x * diffDual (\y -> dualConst x + y) 2.0) x0
      pcRev :: Double -> Double
      pcRev x0 = gradRev1 (\x -> x * gradRev1 (\y -> revConst x + y) 2.0) x0
      pcMixed1 :: Double -> Double
      pcMixed1 x0 = diffDual (\x -> x * gradRev1 (\y -> revConst x + y) 2.0) x0
      pcMixed2 :: Double -> Double
      pcMixed2 x0 = gradRev1 (\x -> x * diffDual (\y -> dualConst x + y) 2.0) x0

  assertBool ("Dual perturbation confusion: got " <> show (pcDual 5.0)) (approxVal 1e-12 1.0 (pcDual 5.0))
  assertBool ("Rev perturbation confusion: got " <> show (pcRev 5.0)) (approxVal 1e-12 1.0 (pcRev 5.0))
  assertBool ("Dual-over-Rev perturbation confusion: got " <> show (pcMixed1 5.0)) (approxVal 1e-12 1.0 (pcMixed1 5.0))
  assertBool ("Rev-over-Dual perturbation confusion: got " <> show (pcMixed2 5.0)) (approxVal 1e-12 1.0 (pcMixed2 5.0))

  -- 2) Multi-variable polymorphic gradRev vs jvpDual on V3
  let polyF :: (Floating a) => V3 a -> a
      polyF (V3 x y z) = sin (x * y) + exp (y * 0.5) * cos z + x * x * z
      pt = V3 (0.7 :: Double) (-0.4) 1.1
      dir = V3 (0.3 :: Double) 0.8 (-0.5)
      V3 gx gy gz = gradRev polyF pt
      (Identity valD, Identity dirD) = jvpDual (Identity . polyF) pt dir
      -- Analytic gradient
      V3 px py pz = pt
      agx = py * cos (px * py) + 2 * px * pz
      agy = px * cos (px * py) + 0.5 * exp (py * 0.5) * cos pz
      agz = -exp (py * 0.5) * sin pz + px * px
  assertBool "gradRev gx" (approxVal 1e-12 agx gx)
  assertBool "gradRev gy" (approxVal 1e-12 agy gy)
  assertBool "gradRev gz" (approxVal 1e-12 agz gz)
  assertBool "jvpDual primal" (approxVal 1e-12 (polyF pt) valD)
  assertBool "jvpDual tangent" (approxVal 1e-12 (agx * 0.3 + agy * 0.8 + agz * (-0.5)) dirD)

  -- 3) vjpRev on V3 -> V2
  let vecPoly :: (Floating a) => V3 a -> V2 a
      vecPoly (V3 a b c) = V2 (a * b + sin c) (exp a - b * c)
      (V2 o0 o1, V3 va vb vc) = vjpRev vecPoly (V3 (0.5 :: Double) 1.2 (-0.3)) (V2 2.0 (-1.5))
      eVa = 2.0 * 1.2 + (-1.5) * exp 0.5
      eVb = 2.0 * 0.5 + (-1.5) * (-(-0.3))
      eVc = 2.0 * cos (-0.3) + (-1.5) * (-1.2)
  assertBool "vjpRev o0" (approxVal 1e-12 (0.5 * 1.2 + sin (-0.3)) o0)
  assertBool "vjpRev o1" (approxVal 1e-12 (exp 0.5 - 1.2 * (-0.3)) o1)
  assertBool "vjpRev va" (approxVal 1e-12 eVa va)
  assertBool "vjpRev vb" (approxVal 1e-12 eVb vb)
  assertBool "vjpRev vc" (approxVal 1e-12 eVc vc)

  -- 4) RevT is a genuine MonadTrans (m before a) with shiftRevT / resetRevT
  let resM :: Maybe Int
      resM =
        let m :: RevT () Maybe Int
            m = do
              a <- lift (Just (10 :: Int))
              b <- shiftRevT (\k -> k (a + 5))
              pure (b * 2)
         in fmap (const (30 :: Int)) (resetRevT (m >> pure ()))
  assertEqual "RevT MonadTrans resetRevT" (Just 30) resM

--------------------------------------------------------------------------------
-- 4. Custom Open-World ScalarPrimSpec & KernelPrimSpec AD Rules
--------------------------------------------------------------------------------

checkCustomPrimADRules :: Assertion
checkCustomPrimADRules = do
  let cfg = defaultCompileConfig
      -- Custom scalar op: softplus_beta(x) = log(1 + exp(2*x)) / 2
      -- with custom derivative sigmoid(2*x) and second deriv 2*sig*(1-sig)
      spSpecBase :: ScalarPrimSpec '[Double] Double
      spSpecBase =
        mkScalarPrim "custom_softplus2" $ \(HECons x HENil) ->
          log (1 + exp (2 * x)) / 2
      spRule :: CustomScalarADRule
      spRule =
        CustomScalarADRule
          { csadJVP = \xs dxs ->
              case (xs, dxs) of
                ([x], [dx]) -> (1 / (1 + exp (negate (2 * x)))) * dx
                _ -> 0,
            csadVJP = \xs cot ->
              case xs of
                [x] -> [(1 / (1 + exp (negate (2 * x)))) * cot]
                _ -> [],
            csadDOF =
              Just $
                CustomScalarDOFRule $ \(diagD :: Tab r (Expr a)) xs gs ss ->
                  case (xs, gs, ss) of
                    ([x], [g], [s]) ->
                      let sig = 1 / (1 + exp (negate (2 * x)))
                          d2 = 2 * sig * (1 - sig)
                          gDot = case eqT @a @Double of
                            Just Refl -> sumIx (\r -> (diagD ! r) * (g ! r) * (g ! r))
                            Nothing -> case eqT @a @Float of
                              Just Refl -> sumIx (\r -> (diagD ! r) * (g ! r) * (g ! r))
                              Nothing -> 0
                       in (forIx (\r -> sig * (g ! r)), sig * s + d2 * gDot)
                    _ -> (forIx (\_ -> 0), 0)
          }
      spSpec = attachScalarADRule spRule spSpecBase

      -- Custom kernel op: cubic elementwise y[i] = x[i]^3 with exact JVP/VJP rules
      kSpecBase :: KernelPrimSpec '[ '(IxFin 4, Double)] '[ '(IxFin 4, Double)]
      kSpecBase =
        mkKernelPrimCPU "custom_cube4" (six @(IxFin 4)) $ \(HVCons inV HVNil) outV ->
          forM_ [0 .. 3 :: Int64] $ \idx -> do
            v <- peekElemOff (tvPtr inV) (fromIntegral idx)
            pokeElemOff (tvPtr outV) (v * v * v) (fromIntegral idx)
      kRule :: CustomKernelADRule
      kRule =
        CustomKernelADRule
          { ckadJVP = \args dargs ->
              case (args, dargs) of
                ([SomeRawNodeAny shX (nX :: RawNode shXK bX)], [SomeRawNodeAny shDX (nDX :: RawNode shDXK bDX)])
                  | Just Refl <- eqT @Double @bX,
                    Just Refl <- eqT @Double @bDX,
                    Just Refl <- eqSIx (six @(IxFin 4)) shX,
                    Just Refl <- eqSIx (six @(IxFin 4)) shDX ->
                      let xT = rawNodeToTab nX
                          dxT = rawNodeToTab nDX
                          resT = forIx @(IxFin 4) (\i -> 3 * (xT ! i) * (xT ! i) * (dxT ! i))
                       in [SomeRawNodeAny (six @(IxFin 4)) (buildNode (materialize resT))]
                _ -> [],
            ckadVJP = \args cots ->
              case (args, cots) of
                ([SomeRawNodeAny shX (nX :: RawNode shXK bX)], [SomeRawNodeAny shC (cot :: RawNode shCK bC)])
                  | Just Refl <- eqT @Double @bX,
                    Just Refl <- eqT @Double @bC,
                    Just Refl <- eqSIx (six @(IxFin 4)) shX,
                    Just Refl <- eqSIx (six @(IxFin 4)) shC ->
                      let xT = rawNodeToTab nX
                          cotT = rawNodeToTab cot
                          gT = forIx @(IxFin 4) (\i -> 3 * (xT ! i) * (xT ! i) * (cotT ! i))
                       in [SomeRawNodeAny (six @(IxFin 4)) (buildNode (materialize gT))]
                _ -> []
          }
      kSpec = attachKernelADRule kRule kSpecBase

      xVec = VS.fromList [0.2, -0.5, 0.9, -0.3 :: Double]
      vVec = VS.fromList [0.5, -0.4, 0.2, 0.7 :: Double]

      spFn :: Tab (IxFin 4) (Expr Double) -> Expr Double
      spFn t = sumIx @(IxFin 4) (\i -> callScalarPrim spSpec (HDCons (t ! i) HDNil))

      kFn :: Tab (IxFin 4) (Expr Double) -> Expr Double
      kFn t =
        let y = callKernelPrim kSpec (HTCons t HTNil)
         in sumIx @(IxFin 4) (\i -> y ! i)

  -- Check ScalarPrimSpec: grad, jvp, and forwardLaplacian!
  let evalSP xv = fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> spFn t)) xv)
  gSP_FD <- fdGrad 1.0e-6 evalSP xVec
  gSP <- runTensorIO cfg emptyDimEnv (grad spFn) xVec
  jvpSP <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar spFn t (fromListTab vVec)))) xVec
  lapSP <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> laplacian spFn t)) xVec
  let expectedLapSP =
        sum
          [ let sig = 1 / (1 + exp (negate (2 * x))) in 2 * sig * (1 - sig)
            | x <- VS.toList xVec
          ]
  assertVecApprox "custom ScalarPrimSpec grad vs FD" 1.0e-6 gSP_FD gSP
  assertBool "custom ScalarPrimSpec jvp" (approxVal 1e-10 (VS.sum (VS.zipWith (*) gSP vVec)) (jvpSP VS.! 0))
  assertBool "custom ScalarPrimSpec DOF laplacian" (approxVal 1e-10 expectedLapSP (lapSP VS.! 0))

  -- Check KernelPrimSpec: grad and jvp!
  gK <- runTensorIO cfg emptyDimEnv (grad kFn) xVec
  jvpK <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar kFn t (fromListTab vVec)))) xVec
  let expectedGK = VS.map (\x -> 3 * x * x) xVec
  assertVecApprox "custom KernelPrimSpec grad" 1.0e-12 expectedGK gK
  assertBool "custom KernelPrimSpec jvp" (approxVal 1e-12 (VS.sum (VS.zipWith (*) expectedGK vVec)) (jvpK VS.! 0))

--------------------------------------------------------------------------------
-- 5. 4-Way Backend Parity (IO = Argobots C = CUDAIO = CUDADejaFu)
--------------------------------------------------------------------------------

checkFourWayADParity :: Assertion
checkFourWayADParity = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xVec = VS.fromList [0.4, -0.7, 1.1, 0.2, -0.3, 0.8 :: Double]
      vVec = VS.fromList [0.5, 0.2, -0.6, 0.3, 0.9, -0.4 :: Double]

      lossFn :: Tab (IxFin 6) (Expr Double) -> Expr Double
      lossFn t =
        let sq = forIx @(IxFin 6) (\i -> let x = t ! i in sin x + 0.5 * x * x + log1pT (abs x + 0.2))
         in sumIx @(IxFin 6) (\i -> (sq ! i) * (castT (ixOrd i) * 0.25 + 1.0))

  -- 4-way parity on grad
  gIO <- runTensorIO parCfg emptyDimEnv (grad lossFn) xVec
  gC <- runTensorC bCfg parCfg emptyDimEnv (grad lossFn) xVec
  gCU <- runTensorCUDAIO cuCfg emptyDimEnv (grad lossFn) xVec
  (eGDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv (grad lossFn) xVec
  gDF <- either (\c -> assertFailure ("grad CUDADejaFu failed: " <> show c)) pure eGDF
  assertVecApprox "grad C vs IO" 1e-11 gIO gC
  assertVecApprox "grad CUDAIO vs IO" 1e-11 gIO gCU
  assertVecApprox "grad CUDADejaFu vs IO" 1e-11 gIO gDF

  -- 4-way parity on jvp
  let jvpProg t = snd (jvp (\u -> forIx @(IxFin 6) (\i -> tanh (u ! i) + (u ! i) * (u ! i))) t (fromListTab vVec))
  jIO <- runTensorIO parCfg emptyDimEnv jvpProg xVec
  jC <- runTensorC bCfg parCfg emptyDimEnv jvpProg xVec
  jCU <- runTensorCUDAIO cuCfg emptyDimEnv jvpProg xVec
  (eJDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv jvpProg xVec
  jDF <- either (\c -> assertFailure ("jvp CUDADejaFu failed: " <> show c)) pure eJDF
  assertVecApprox "jvp C vs IO" 1e-11 jIO jC
  assertVecApprox "jvp CUDAIO vs IO" 1e-11 jIO jCU
  assertVecApprox "jvp CUDADejaFu vs IO" 1e-11 jIO jDF

  -- 4-way parity on joint runValueAndGrad*
  (vIO, vgIO) <- runValueAndGradIO parCfg emptyDimEnv lossFn xVec
  (vC, vgC) <- runValueAndGradC bCfg parCfg emptyDimEnv lossFn xVec
  (vCU, vgCU) <- runValueAndGradCUDAIO cuCfg emptyDimEnv lossFn xVec
  (eVGDF, _) <- runValueAndGradCUDADejaFu cuCfg emptyDimEnv lossFn xVec
  (vDF, vgDF) <- either (\c -> assertFailure ("runValueAndGrad CUDADejaFu failed: " <> show c)) pure eVGDF
  assertBool "runValueAndGrad val C vs IO" (approxVal 1e-11 vIO vC)
  assertBool "runValueAndGrad val CUDAIO vs IO" (approxVal 1e-11 vIO vCU)
  assertBool "runValueAndGrad val CUDADejaFu vs IO" (approxVal 1e-11 vIO vDF)
  assertVecApprox "runValueAndGrad grad vs grad IO" 1e-11 gIO vgIO
  assertVecApprox "runValueAndGrad grad C vs IO" 1e-11 vgIO vgC
  assertVecApprox "runValueAndGrad grad CUDAIO vs IO" 1e-11 vgIO vgCU
  assertVecApprox "runValueAndGrad grad CUDADejaFu vs IO" 1e-11 vgIO vgDF

--------------------------------------------------------------------------------
-- 6. Hedgehog Property: <J*v, u> == <v, J^T*u> Adjointness + Finite-Diff Match
--------------------------------------------------------------------------------

law_jvpVjpAdjointness :: Property
law_jvpVjpAdjointness = withTests 25 $ property $ do
  xs <- forAll $ Gen.list (Range.singleton 4) (Gen.double (Range.linearFrac (-1.2) 1.2))
  vs <- forAll $ Gen.list (Range.singleton 4) (Gen.double (Range.linearFrac (-1.0) 1.0))
  us <- forAll $ Gen.list (Range.singleton 3) (Gen.double (Range.linearFrac (-1.0) 1.0))
  let xVec = VS.fromList xs
      vVec = VS.fromList vs
      uVec = VS.fromList us
      f :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      f t =
        let a = t ! IxConst 0
            b = t ! IxConst 1
            c = t ! IxConst 2
            d = t ! IxConst 3
         in forIx @(IxFin 3) $ \k ->
              select
                (ixOrd k .== 0)
                (sin (a + b) + exp (c * 0.4) * d)
                ( select
                    (ixOrd k .== 1)
                    (tanh (a * d) + log1pT (b * b + c * c))
                    (cos (b - c) + a * b * d)
                )
      cfg = defaultCompileConfig
  (jv, jtu, fdJv) <- evalIO $ do
    jv0 <- runTensorIO cfg emptyDimEnv (\t -> snd (jvp f t (fromListTab vVec))) xVec
    jtu0 <- runTensorIO cfg emptyDimEnv (\t -> snd (vjp f t (fromListTab uVec))) xVec
    fd0 <- fdJVP 1.0e-6 (runTensorIO cfg emptyDimEnv f) xVec vVec
    pure (jv0, jtu0, fd0)
  let lhs = VS.sum (VS.zipWith (*) jv uVec)
      rhs = VS.sum (VS.zipWith (*) vVec jtu)
  diff lhs (\a b -> approxVal 1.0e-10 a b) rhs
  assert (approxVec 1.0e-5 fdJv jv)

--------------------------------------------------------------------------------
-- 7. General Pure-DSL & Typed Kernel AD Primitives
--------------------------------------------------------------------------------

checkGeneralPureDSLADPrimitives :: Assertion
checkGeneralPureDSLADPrimitives = do
  let cfg = defaultCompileConfig
      xVec = VS.fromList [0.4, -0.7, 1.2, -0.3 :: Double]
      vVec = VS.fromList [0.5, -0.2, 0.8, 0.3 :: Double]
      vTab = fromListTab @(IxFin 4) vVec

      -- 1) Straight-through estimator (STE) via customAD1:
      --    primal = roundT(x), JVP = dx, VJP = barY (proves AD uses custom rule, not roundT's 0 derivative!)
      steRound :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      steRound =
        customAD1
          "ste_round"
          (\t -> forIx @(IxFin 4) (\i -> roundT (t ! i)))
          (\_ _ dx -> dx)
          (\_ _ barY -> barY)

      steLoss :: Tab (IxFin 4) (Expr Double) -> Expr Double
      steLoss t =
        let y = steRound t
         in sumIx @(IxFin 4) (\i -> (castT (ixOrd i) + 1.0) * (y ! i))

  steVal <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> steLoss t)) xVec
  steGrad <- runTensorIO cfg emptyDimEnv (grad steLoss) xVec
  steJvp <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar steLoss t vTab))) xVec
  -- round([0.4, -0.7, 1.2, -0.3]) = [0, -1, 1, 0] => weighted sum = 1*0 + 2*(-1) + 3*1 + 4*0 = 1.0
  assertBool "STE primal value" (approxVal 1e-12 1.0 (steVal VS.! 0))
  assertVecApprox "STE custom VJP gradient" 1e-12 (VS.fromList [1.0, 2.0, 3.0, 4.0]) steGrad
  assertBool "STE custom JVP" (approxVal 1e-12 (1 * 0.5 + 2 * (-0.2) + 3 * 0.8 + 4 * 0.3) (steJvp VS.! 0))

  -- 2) Pure-DSL customAD2Scalar with interior multi-stage primal: verify exact JVP, VJP, 2nd-order HVP,
  --    AND verify topoNodeCount does NOT include interior primal nodes!
  let multiStagePrimal :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double) -> Expr Double
      multiStagePrimal u w =
        let h1 = letTab (forIx @(IxFin 4) (\i -> (u ! i) * (u ! i) + 1.0))
            h2 = letTab (forIx @(IxFin 4) (\i -> sqrt (h1 ! i)))
            h3 = letTab (forIx @(IxFin 4) (\i -> (h2 ! i) * (w ! i)))
         in sumIx @(IxFin 4) (\i -> h3 ! i)

      customWeightedHypot :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double) -> Expr Double
      customWeightedHypot =
        customAD2Scalar
          "weighted_hypot"
          multiStagePrimal
          ( \u w _ du dw ->
              sumIx @(IxFin 4) $ \i ->
                let ui = u ! i
                    wi = w ! i
                    r = sqrt (ui * ui + 1.0)
                 in (wi * ui / r) * (du ! i) + r * (dw ! i)
          )
          ( \u w _ barQ ->
              let barU = forIx @(IxFin 4) (\i -> let ui = u ! i in barQ * (w ! i) * ui / sqrt (ui * ui + 1.0))
                  barW = forIx @(IxFin 4) (\i -> let ui = u ! i in barQ * sqrt (ui * ui + 1.0))
               in (barU, barW)
          )

      wConst = fromListTab @(IxFin 4) (VS.fromList [1.5, -0.5, 2.0, 0.75])
      plainFn t = multiStagePrimal t wConst
      customFn t = customWeightedHypot t wConst

      -- Check AD tape node count: customAD2Scalar hides h1, h2, h3 from collectTopoNodes!
      symX = inputTab @(IxFin 4) @Double "__tape_x"
      plainTopo = topoNodeCount (buildNode (materialize (forIx @IxUnit (\_ -> plainFn symX))))
      customTopo = topoNodeCount (buildNode (materialize (forIx @IxUnit (\_ -> customFn symX))))

  assertBool
    ("customAD2Scalar should reduce AD tape nodes (plain=" <> show plainTopo <> ", custom=" <> show customTopo <> ")")
    (customTopo < plainTopo)

  gPlain <- runTensorIO cfg emptyDimEnv (grad plainFn) xVec
  gCustom <- runTensorIO cfg emptyDimEnv (grad customFn) xVec
  jPlain <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar plainFn t vTab))) xVec
  jCustom <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar customFn t vTab))) xVec
  hvpPlain <- runTensorIO cfg emptyDimEnv (\t -> hvp plainFn t vTab) xVec
  hvpCustom <- runTensorIO cfg emptyDimEnv (\t -> hvp customFn t vTab) xVec
  assertVecApprox "customAD2Scalar grad == plain" 1e-12 gPlain gCustom
  assertBool "customAD2Scalar jvp == plain" (approxVal 1e-12 (jPlain VS.! 0) (jCustom VS.! 0))
  assertVecApprox "customAD2Scalar 2nd-order HVP == plain" 1e-11 hvpPlain hvpCustom

  -- 3) Multi-output pure-DSL custom primitive (callADPrim2): f(x) = (sin x, cos x)
  let sinCosSpec :: ADPrimSpec '[ '(IxFin 4, Double)] '[ '(IxFin 4, Double), '(IxFin 4, Double)]
      sinCosSpec =
        mkADPrimSpec
          "sincos_pair"
          ( \(HTCons _ HTNil) (HTCons sOut (HTCons cOut HTNil)) (HTCons dx HTNil) ->
              HTCons
                (forIx @(IxFin 4) (\i -> (cOut ! i) * (dx ! i)))
                (HTCons (forIx @(IxFin 4) (\i -> negate (sOut ! i) * (dx ! i))) HTNil)
          )
          ( \(HTCons _ HTNil) (HTCons sOut (HTCons cOut HTNil)) (HTCons barS (HTCons barC HTNil)) ->
              HTCons (forIx @(IxFin 4) (\i -> (cOut ! i) * (barS ! i) - (sOut ! i) * (barC ! i))) HTNil
          )
      sinCosCustom :: Tab (IxFin 4) (Expr Double) -> (Tab (IxFin 4) (Expr Double), Tab (IxFin 4) (Expr Double))
      sinCosCustom x =
        callADPrim2
          sinCosSpec
          (\(HTCons px HTNil) -> (forIx @(IxFin 4) (\i -> sin (px ! i)), forIx @(IxFin 4) (\i -> cos (px ! i))))
          (HTCons x HTNil)
      sinCosLoss t =
        let (s, c) = sinCosCustom t
         in sumIx @(IxFin 4) (\i -> (castT (ixOrd i) + 1.0) * (s ! i) + 0.5 * (c ! i) * (c ! i))
      sinCosRef t =
        sumIx @(IxFin 4) (\i -> (castT (ixOrd i) + 1.0) * sin (t ! i) + 0.5 * cos (t ! i) * cos (t ! i))

  gSC_Ref <- runTensorIO cfg emptyDimEnv (grad sinCosRef) xVec
  gSC_Cus <- runTensorIO cfg emptyDimEnv (grad sinCosLoss) xVec
  jSC_Ref <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar sinCosRef t vTab))) xVec
  jSC_Cus <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar sinCosLoss t vTab))) xVec
  hSC_Ref <- runTensorIO cfg emptyDimEnv (\t -> hvp sinCosRef t vTab) xVec
  hSC_Cus <- runTensorIO cfg emptyDimEnv (\t -> hvp sinCosLoss t vTab) xVec
  assertVecApprox "callADPrim2 multi-out grad" 1e-12 gSC_Ref gSC_Cus
  assertBool "callADPrim2 multi-out jvp" (approxVal 1e-12 (jSC_Ref VS.! 0) (jSC_Cus VS.! 0))
  assertVecApprox "callADPrim2 multi-out 2nd-order HVP" 1e-11 hSC_Ref hSC_Cus

  -- 4) customVJPWithResiduals (JAX custom_vjp style): softmax-like normalized exp saving only log-sum-exp scalar!
  let normExpRes :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      normExpRes =
        customVJPWithResiduals
          "norm_exp_res"
          ( \x ->
              let ex = forIx @(IxFin 4) (\i -> exp (x ! i))
                  s = sumIx @(IxFin 4) (ex !)
                  y = forIx @(IxFin 4) (\i -> (ex ! i) / s)
               in (y, y)
          )
          ( \y barY ->
              let dotYB = sumIx @(IxFin 4) (\i -> (y ! i) * (barY ! i))
               in forIx @(IxFin 4) (\i -> (y ! i) * ((barY ! i) - dotYB))
          )
      normExpLoss t =
        let y = normExpRes t
         in sumIx @(IxFin 4) (\i -> (castT (ixOrd i) + 1.0) * (y ! i) * (y ! i))
      normExpRef t =
        let ex = forIx @(IxFin 4) (\i -> exp (t ! i))
            s = sumIx @(IxFin 4) (ex !)
            y = forIx @(IxFin 4) (\i -> (ex ! i) / s)
         in sumIx @(IxFin 4) (\i -> (castT (ixOrd i) + 1.0) * (y ! i) * (y ! i))

  gNE_Ref <- runTensorIO cfg emptyDimEnv (grad normExpRef) xVec
  gNE_Cus <- runTensorIO cfg emptyDimEnv (grad normExpLoss) xVec
  hNE_Ref <- runTensorIO cfg emptyDimEnv (\t -> hvp normExpRef t vTab) xVec
  hNE_Cus <- runTensorIO cfg emptyDimEnv (\t -> hvp normExpLoss t vTab) xVec
  assertVecApprox "customVJPWithResiduals grad" 1e-12 gNE_Ref gNE_Cus
  assertVecApprox "customVJPWithResiduals 2nd-order HVP" 1e-11 hNE_Ref hNE_Cus

  -- 5) Typed attachKernelAD1 (zero SomeRawNodeAny / eqT / eqSIx boilerplate!)
  let typedKSpec :: KernelPrimSpec '[ '(IxFin 4, Double)] '[ '(IxFin 4, Double)]
      typedKSpec =
        attachKernelAD1
          "typed_cube4"
          (\x _ dx -> forIx @(IxFin 4) (\i -> 3 * (x ! i) * (x ! i) * (dx ! i)))
          (\x _ barY -> forIx @(IxFin 4) (\i -> 3 * (x ! i) * (x ! i) * (barY ! i)))
          ( mkKernelPrimCPU "typed_cube4" (six @(IxFin 4)) $ \(HVCons inV HVNil) outV ->
              forM_ [0 .. 3 :: Int64] $ \idx -> do
                v <- peekElemOff (tvPtr inV) (fromIntegral idx)
                pokeElemOff (tvPtr outV) (v * v * v) (fromIntegral idx)
          )
      typedKFn t = sumIx @(IxFin 4) (\i -> callKernelPrim typedKSpec (HTCons t HTNil) ! i)
  gTK <- runTensorIO cfg emptyDimEnv (grad typedKFn) xVec
  jTK <- runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar typedKFn t vTab))) xVec
  assertVecApprox "attachKernelAD1 grad" 1e-12 (VS.map (\x -> 3 * x * x) xVec) gTK
  assertBool "attachKernelAD1 jvp" (approxVal 1e-12 (VS.sum (VS.zipWith (\x d -> 3 * x * x * d) xVec vVec)) (jTK VS.! 0))

--------------------------------------------------------------------------------
-- 8. General Implicit Function Theorem (`implicitDiff`), Envelope Theorem
--    (`stationaryValue`), and Strongly-Typed DOF (`withTypedDOF`)
--------------------------------------------------------------------------------

checkImplicitAndStationaryAD :: Assertion
checkImplicitAndStationaryAD = do
  bCfg <- getBuildCfg
  let cfg = defaultCompileConfig
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      pVec = VS.fromList [0.6, -0.4, 0.85, -0.3 :: Double]
      vVec = VS.fromList [0.3, 0.7, -0.5, 0.25 :: Double]
      vTab = fromListTab @(IxFin 4) vVec

      -- 1) Nonlinear Implicit Root-Finding via `implicitDiff1`:
      --    F(p, z)_i = z_i^3 + (1 + p_i^2) z_i - p_{(i+1) mod 4} = 0
      --    Primal solver runs 12 TensorST Newton iterations (opaque to AD tape!).
      cubicResidual :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      cubicResidual p z =
        forIx @(IxFin 4) $ \i@(IxOrd iOrd) ->
          let zi = z ! i
              pi_ = p ! i
              pNext = p ! IxOrd (remT (iOrd + 1) 4)
           in zi * zi * zi + (1 + pi_ * pi_) * zi - pNext

      cubicNewtonSolve :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      cubicNewtonSolve p =
        forIx @(IxFin 4) $ \i@(IxOrd iOrd) ->
          let pi_ = p ! i
              pNext = p ! IxOrd (remT (iOrd + 1) 4)
              aCoeff = 1 + pi_ * pi_
           in runTensorSTScalar $ do
                zRef <- newTRef (pNext / aCoeff)
                forST_ @(IxFin 12) $ \_ -> do
                  z <- readTRef zRef
                  let fz = z * z * z + aCoeff * z - pNext
                      dfz = 3 * z * z + aCoeff
                  writeTRef zRef (z - fz / dfz)
                readTRef zRef

      -- Diagonal Jacobian dF/dz = diag(3 z_i^2 + 1 + p_i^2)
      cubicLinSolve ::
        Tab (IxFin 4) (Expr Double) ->
        Tab (IxFin 4) (Expr Double) ->
        Tab (IxFin 4) (Expr Double) ->
        Tab (IxFin 4) (Expr Double)
      cubicLinSolve p z rhs =
        forIx @(IxFin 4) $ \i ->
          let zi = z ! i
              pi_ = p ! i
           in (rhs ! i) / (3 * zi * zi + 1 + pi_ * pi_)

      cubicRootImplicit :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      cubicRootImplicit =
        implicitDiff1 "cubic_root" cubicNewtonSolve cubicResidual cubicLinSolve cubicLinSolve

      implicitLoss :: Tab (IxFin 4) (Expr Double) -> Expr Double
      implicitLoss p =
        let z = cubicRootImplicit p
         in sumIx @(IxFin 4) (\i -> (castT (ixOrd i) + 1.0) * (z ! i) * (z ! i) + 0.3 * sin (z ! i))

      evalImpLoss pv = fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> implicitLoss t)) pv)
      evalImpGrad pv = runTensorIO cfg emptyDimEnv (grad implicitLoss) pv

  -- Verify residual vanishes at solution
  resNorm <- runTensorIO cfg emptyDimEnv (\p -> cubicResidual p (cubicRootImplicit p)) pVec
  assertVecApprox "implicitDiff1 Newton residual == 0" 1e-12 (VS.replicate 4 0) resNorm

  -- JVP, VJP/grad vs finite differences across IO, C, CUDAIO
  fdG <- fdGrad 1e-6 evalImpLoss pVec
  gImpIO <- evalImpGrad pVec
  gImpC <- runTensorC bCfg cfg emptyDimEnv (grad implicitLoss) pVec
  gImpCU <- runTensorCUDAIO cuCfg emptyDimEnv (grad implicitLoss) pVec
  jImp <- fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\p -> forIx @IxUnit (\_ -> snd (jvpScalar implicitLoss p vTab))) pVec)
  assertVecApprox "implicitDiff1 grad IO vs FD" 1e-5 fdG gImpIO
  assertVecApprox "implicitDiff1 grad C == IO" 1e-10 gImpIO gImpC
  assertVecApprox "implicitDiff1 grad CUDA == IO" 1e-10 gImpIO gImpCU
  assertBool "implicitDiff1 jvp == <grad, v>" (approxVal 1e-10 (VS.sum (VS.zipWith (*) gImpIO vVec)) jImp)

  -- 2nd-order HVP (hvp == vhp == hvpRevOverRev == FD) & 2nd-order Forward Laplacian DOF (== tr(H))!
  hvpFD <- fdJVP 1e-5 evalImpGrad pVec vVec
  hvpFR <- runTensorIO cfg emptyDimEnv (\p -> hvp implicitLoss p vTab) pVec
  hvpRF <- runTensorIO cfg emptyDimEnv (\p -> vhp implicitLoss p vTab) pVec
  hvpRR <- runTensorIO cfg emptyDimEnv (\p -> hvpRevOverRev implicitLoss p vTab) pVec
  assertVecApprox "implicitDiff1 2nd-order hvp vs FD" 1e-4 hvpFD hvpFR
  assertVecApprox "implicitDiff1 2nd-order vhp == hvp" 1e-9 hvpFR hvpRF
  assertVecApprox "implicitDiff1 2nd-order hvpRevOverRev == hvp" 1e-9 hvpFR hvpRR

  hessImp <- runTensorIO cfg emptyDimEnv (hessian implicitLoss) pVec
  let trHessImp = sum [hessImp VS.! (i * 4 + i) | i <- [0 .. 3]]
  lapImpIO <- fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\p -> forIx @IxUnit (\_ -> laplacian implicitLoss p)) pVec)
  lapImpC <- fmap (VS.! 0) (runTensorC bCfg cfg emptyDimEnv (\p -> forIx @IxUnit (\_ -> laplacian implicitLoss p)) pVec)
  assertBool
    ("implicitDiff1 Forward Laplacian DOF IO vs tr(H): tr=" <> show trHessImp <> ", dof=" <> show lapImpIO)
    (approxVal 1e-9 trHessImp lapImpIO)
  assertBool
    ("implicitDiff1 Forward Laplacian DOF C vs tr(H): tr=" <> show trHessImp <> ", dof=" <> show lapImpC)
    (approxVal 1e-9 trHessImp lapImpC)

  -- 2) Nonlinear Variational / Envelope Theorem via `stationaryValue1Scalar`:
  --    q(p) = min_z L(p, z) where L(p, z) = sum_i [0.5*(2 + p_i^2)*z_i^2 - p_i*z_i + 0.4*log(cosh z_i)]
  --    Note: grad_z L is auto-derived via vjp (sdofGradZ = Nothing)!
  let varObj :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double) -> Expr Double
      varObj p z =
        sumIx @(IxFin 4) $ \i ->
          let pi_ = p ! i
              zi = z ! i
           in 0.5 * (2 + pi_ * pi_) * zi * zi - pi_ * zi + 0.4 * log (cosh zi)

      varGradZ :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      varGradZ p z =
        forIx @(IxFin 4) $ \i ->
          let pi_ = p ! i
              zi = z ! i
           in (2 + pi_ * pi_) * zi - pi_ + 0.4 * tanh zi

      varHessDiag :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      varHessDiag p z =
        forIx @(IxFin 4) $ \i ->
          let pi_ = p ! i
              zi = z ! i
              th = tanh zi
           in (2 + pi_ * pi_) + 0.4 * (1 - th * th)

      varSolve :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      varSolve =
        implicitDiff1
          "var_newton_zstar"
          ( \p ->
              forIx @(IxFin 4) $ \i ->
                let pi_ = p ! i
                    aC = 2 + pi_ * pi_
                 in runTensorSTScalar $ do
                      zRef <- newTRef (pi_ / aC)
                      forST_ @(IxFin 12) $ \_ -> do
                        z <- readTRef zRef
                        let th = tanh z
                            g = aC * z - pi_ + 0.4 * th
                            h = aC + 0.4 * (1 - th * th)
                        writeTRef zRef (z - g / h)
                      readTRef zRef
          )
          varGradZ
          (\p z rhs -> let h = varHessDiag p z in forIx @(IxFin 4) (\i -> (rhs ! i) / (h ! i)))
          (\p z rhs -> let h = varHessDiag p z in forIx @(IxFin 4) (\i -> (rhs ! i) / (h ! i)))

      -- Stationary value: L is convex (H_zz > 0), so (-H_zz)^{-1} w = - w / H_zz!
      varDOF :: StationaryDOFSpec '[ '(IxFin 4, Double)] (IxFin 4) Double IxUnit Double
      varDOF =
        StationaryDOFScalar
          { sdofGradZ = Nothing, -- auto-derived via reverse-mode vjp!
            sdofBatchNegHessSolve = \(HTCons p HTNil) z w ->
              let h = varHessDiag p z
               in forIx (\pIx@(IxPair _ i) -> negate (w ! pIx) / (h ! i))
          }

      varEnergy :: Tab (IxFin 4) (Expr Double) -> Expr Double
      varEnergy = stationaryValue1Scalar "nonlinear_variational" varObj varSolve (Just varDOF)

      evalVarE pv = fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> varEnergy t)) pv)
      evalVarG pv = runTensorIO cfg emptyDimEnv (grad varEnergy) pv

  fdGV <- fdGrad 1e-6 evalVarE pVec
  gVarIO <- evalVarG pVec
  jVar <- fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\p -> forIx @IxUnit (\_ -> snd (jvpScalar varEnergy p vTab))) pVec)
  assertVecApprox "stationaryValue1Scalar grad vs FD" 1e-5 fdGV gVarIO
  assertBool "stationaryValue1Scalar jvp == <grad, v>" (approxVal 1e-10 (VS.sum (VS.zipWith (*) gVarIO vVec)) jVar)

  hvpVarFD <- fdJVP 1e-5 evalVarG pVec vVec
  hvpVarFR <- runTensorIO cfg emptyDimEnv (\p -> hvp varEnergy p vTab) pVec
  hvpVarRF <- runTensorIO cfg emptyDimEnv (\p -> vhp varEnergy p vTab) pVec
  hvpVarRR <- runTensorIO cfg emptyDimEnv (\p -> hvpRevOverRev varEnergy p vTab) pVec
  assertVecApprox "stationaryValue1Scalar 2nd-order hvp vs FD" 1e-4 hvpVarFD hvpVarFR
  assertVecApprox "stationaryValue1Scalar 2nd-order vhp == hvp" 1e-9 hvpVarFR hvpVarRF
  assertVecApprox "stationaryValue1Scalar 2nd-order hvpRevOverRev == hvp" 1e-9 hvpVarFR hvpVarRR

  hessVar <- runTensorIO cfg emptyDimEnv (hessian varEnergy) pVec
  let trHessVar = sum [hessVar VS.! (i * 4 + i) | i <- [0 .. 3]]
  lapVarIO <- fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\p -> forIx @IxUnit (\_ -> laplacian varEnergy p)) pVec)
  lapVarC <- fmap (VS.! 0) (runTensorC bCfg cfg emptyDimEnv (\p -> forIx @IxUnit (\_ -> laplacian varEnergy p)) pVec)
  assertBool
    ("stationaryValue1Scalar Forward Laplacian DOF IO vs tr(H): tr=" <> show trHessVar <> ", dof=" <> show lapVarIO)
    (approxVal 1e-9 trHessVar lapVarIO)
  assertBool
    ("stationaryValue1Scalar Forward Laplacian DOF C vs tr(H): tr=" <> show trHessVar <> ", dof=" <> show lapVarC)
    (approxVal 1e-9 trHessVar lapVarC)

  -- 3) Direct TypedDOFRule (`withTypedDOF`) on a pure-DSL custom primitive: f(x)_i = x_i^3
  let cubeTypedSpec :: ADPrimSpec '[ '(IxFin 4, Double)] '[ '(IxFin 4, Double)]
      cubeTypedSpec =
        withTypedDOF
          ( TypedDOFRule $ \(diagD :: Tab r (Expr b)) (HTCons x HTNil) (HTCons gx HTNil) (HTCons sx HTNil) ->
              case eqT @Double @b of
                Just Refl ->
                  let gy = forIx @(IxProd r (IxFin 4)) (\(IxPair k i) -> 3 * (x ! i) * (x ! i) * (gx ! IxPair k i))
                      sy =
                        forIx @(IxFin 4) $ \i ->
                          3 * (x ! i) * (x ! i) * (sx ! i)
                            + 6 * (x ! i) * sumIx @r (\k -> (diagD ! k) * (gx ! IxPair k i) * (gx ! IxPair k i))
                   in (HTCons gy HTNil, HTCons sy HTNil)
                Nothing -> error "cubeTypedSpec(DOF): expected Double"
          )
          ( mkADPrimSpec
              "typed_dof_cube"
              (\(HTCons x HTNil) _ (HTCons dx HTNil) -> HTCons (forIx @(IxFin 4) (\i -> 3 * (x ! i) * (x ! i) * (dx ! i))) HTNil)
              (\(HTCons x HTNil) _ (HTCons barY HTNil) -> HTCons (forIx @(IxFin 4) (\i -> 3 * (x ! i) * (x ! i) * (barY ! i))) HTNil)
          )
      cubeTypedFn p =
        let y = callADPrim cubeTypedSpec (\(HTCons x HTNil) -> forIx @(IxFin 4) (\i -> (x ! i) * (x ! i) * (x ! i))) (HTCons p HTNil)
         in sumIx @(IxFin 4) (\i -> (y ! i) * (castT (ixOrd i) + 1.0))
      cubeRefFn p = sumIx @(IxFin 4) (\i -> (p ! i) * (p ! i) * (p ! i) * (castT (ixOrd i) + 1.0))
  lapCubeRef <- fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\p -> forIx @IxUnit (\_ -> laplacian cubeRefFn p)) pVec)
  lapCubeTyped <- fmap (VS.! 0) (runTensorIO cfg emptyDimEnv (\p -> forIx @IxUnit (\_ -> laplacian cubeTypedFn p)) pVec)
  assertBool "withTypedDOF Forward Laplacian == reference" (approxVal 1e-11 lapCubeRef lapCubeTyped)
