{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Janus.Tensor.Linalg
  ( test_tensor_linalg,
  )
where

import Control.Lens ((&), (.~))
import Control.Monad (forM_)
import Control.Monad.Reader (ask)
import Data.Complex (Complex (..), magnitude)
import qualified Data.Complex as C
import Data.Int (Int64)
import Data.List (isInfixOf, sort)
import qualified Data.Vector.Storable as VS
import qualified Foreign.Ptr as FPtr
import Foreign.Storable (Storable)
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Backend.C.CUDA (CUDAThreadInfo (..))
import Janus.Backend.C.CUDA.Foreign (CUlaunchConfig (..), CUstream (..))
import Janus.Command.Cond (whenM_)
import Janus.Command.Memory (CmdStorable (..))
import Janus.Command.Range (CmdRange (..))
import Janus.Expression.Cast (ExpIntegralCast (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor
import Janus.Tensor.AD
import Janus.Tensor.DSL (inputTab)
import System.Environment (lookupEnv)
import Test.Tasty
import Test.Tasty.HUnit

--------------------------------------------------------------------------------
-- Helpers & Deterministic Test Matrix Generators
--------------------------------------------------------------------------------

getBuildCfg :: IO CBuildConfig
getBuildCfg = do
  mtmp <- lookupEnv "TMPDIR"
  let dir = maybe "_cache" id mtmp
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

classicCfg :: CompileConfig
classicCfg = defaultCompileConfig {ccOptBackend = OptClassic, ccUseParallel = True}

ilpCfg :: CompileConfig
ilpCfg = defaultCompileConfig {ccOptBackend = OptILP defaultILPConfig, ccUseParallel = True}

unwrapVec :: forall a. (TensorScalar a) => SomeHostOutput -> VS.Vector a
unwrapVec = maybe (error "unwrapHostOutput type mismatch") id . unwrapHostOutput @a

cuCfg :: CUDACompileConfig
cuCfg = defaultCUDACompileConfig

assertCloseD :: String -> Double -> Double -> Double -> Assertion
assertCloseD lbl tol a b =
  assertBool
    (lbl <> ": expected " <> show a <> " ~= " <> show b <> " (diff=" <> show (abs (a - b)) <> ", tol=" <> show tol <> ")")
    (abs (a - b) <= tol + tol * max (abs a) (abs b))

assertVecCloseD :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecCloseD lbl tol a b = do
  assertEqual (lbl <> " length") (VS.length a) (VS.length b)
  let maxErr = VS.maximum (VS.zipWith (\x y -> abs (x - y)) a b)
      scale = max 1.0 (VS.maximum (VS.map abs a))
  assertBool
    (lbl <> ": maxErr=" <> show maxErr <> " > tol=" <> show (tol * scale))
    (maxErr <= tol * scale)

assertVecCloseF :: String -> Float -> VS.Vector Float -> VS.Vector Float -> Assertion
assertVecCloseF lbl tol a b = do
  assertEqual (lbl <> " length") (VS.length a) (VS.length b)
  let maxErr = VS.maximum (VS.zipWith (\x y -> abs (x - y)) a b)
      scale = max 1.0 (VS.maximum (VS.map abs a))
  assertBool
    (lbl <> ": maxErr=" <> show maxErr <> " > tol=" <> show (tol * scale))
    (maxErr <= tol * scale)

assertVecCloseCD :: String -> Double -> VS.Vector (Complex Double) -> VS.Vector (Complex Double) -> Assertion
assertVecCloseCD lbl tol a b = do
  assertEqual (lbl <> " length") (VS.length a) (VS.length b)
  let maxErr = VS.maximum (VS.zipWith (\x y -> magnitude (x - y)) a b)
      scale = max 1.0 (VS.maximum (VS.map magnitude a))
  assertBool
    (lbl <> ": maxErr=" <> show maxErr <> " > tol=" <> show (tol * scale))
    (maxErr <= tol * scale)

assertVecCloseCF :: String -> Float -> VS.Vector (Complex Float) -> VS.Vector (Complex Float) -> Assertion
assertVecCloseCF lbl tol a b = do
  assertEqual (lbl <> " length") (VS.length a) (VS.length b)
  let maxErr = VS.maximum (VS.zipWith (\x y -> magnitude (x - y)) a b)
      scale = max 1.0 (VS.maximum (VS.map magnitude a))
  assertBool
    (lbl <> ": maxErr=" <> show maxErr <> " > tol=" <> show (tol * scale))
    (maxErr <= tol * scale)

-- | Deterministic well-conditioned real SPD matrix (n x n).
mkRealSPD :: (Floating a, Storable a) => Int -> VS.Vector a
mkRealSPD n =
  VS.generate (n * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
        val =
          sum
            [ let fi = fromIntegral (((i + 1) * (k + 3)) `mod` 11 - 5) * 0.17
                  fj = fromIntegral (((j + 1) * (k + 3)) `mod` 11 - 5) * 0.17
               in fi * fj
              | k <- [0 .. min (n - 1) 7]
            ]
     in if i == j then val + fromIntegral n * 0.4 + 2.5 else val

-- | Deterministic well-conditioned complex HPD matrix (n x n, A = A^H > 0).
mkComplexHPD :: (RealFloat a, Storable (Complex a)) => Int -> VS.Vector (Complex a)
mkComplexHPD n =
  VS.generate (n * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
        re0 =
          sum
            [ let ai = fromIntegral (((i + 1) * (k + 2)) `mod` 9 - 4) * 0.15
                  aj = fromIntegral (((j + 1) * (k + 2)) `mod` 9 - 4) * 0.15
                  bi = fromIntegral (((i + 2) * (k + 5)) `mod` 7 - 3) * 0.12
                  bj = fromIntegral (((j + 2) * (k + 5)) `mod` 7 - 3) * 0.12
               in ai * aj + bi * bj
              | k <- [0 .. min (n - 1) 7]
            ]
        im0 =
          sum
            [ let ai = fromIntegral (((i + 1) * (k + 2)) `mod` 9 - 4) * 0.15
                  aj = fromIntegral (((j + 1) * (k + 2)) `mod` 9 - 4) * 0.15
                  bi = fromIntegral (((i + 2) * (k + 5)) `mod` 7 - 3) * 0.12
                  bj = fromIntegral (((j + 2) * (k + 5)) `mod` 7 - 3) * 0.12
               in bi * aj - ai * bj
              | k <- [0 .. min (n - 1) 7]
            ]
     in if i == j
          then (re0 + fromIntegral n * 0.4 + 2.5) :+ 0
          else re0 :+ im0

-- | Deterministic real symmetric matrix with both positive and negative eigenvalues.
mkRealSym :: (Floating a, Storable a) => Int -> VS.Vector a
mkRealSym n =
  VS.generate (n * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
        (lo, hi) = if i <= j then (i, j) else (j, i)
     in if i == j
          then fromIntegral (i - n `div` 2) * 0.75 + sin (fromIntegral (i + 1)) * 0.3
          else cos (fromIntegral ((lo + 1) * (hi + 2))) * 0.4 / (1.0 + fromIntegral (hi - lo) * 0.25)

-- | Deterministic complex Hermitian matrix with mixed-sign eigenvalues.
mkComplexHerm :: (RealFloat a, Storable (Complex a)) => Int -> VS.Vector (Complex a)
mkComplexHerm n =
  VS.generate (n * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
        (lo, hi) = if i <= j then (i, j) else (j, i)
        re = cos (fromIntegral ((lo + 1) * (hi + 2))) * 0.35 / (1.0 + fromIntegral (hi - lo) * 0.25)
        imMag = sin (fromIntegral ((lo + 2) * (hi + 3))) * 0.28 / (1.0 + fromIntegral (hi - lo) * 0.25)
     in if i == j
          then (fromIntegral (i - n `div` 2) * 0.75 + 0.15) :+ 0
          else if i > j then re :+ imMag else re :+ negate imMag

-- | Deterministic non-symmetric invertible real matrix (with zero leading diagonal to force pivoting!).
mkRealGeneral :: (Floating a, Storable a) => Int -> VS.Vector a
mkRealGeneral n =
  VS.generate (n * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
     in if i == 0 && j == 0 && n > 1
          then 0.0
          else
            let diagBoost = if ((i + 1) `mod` n) == j then 3.2 else 0.0
             in diagBoost + sin (fromIntegral ((i + 1) * 5 + (j + 1) * 3)) * 0.6

-- | Deterministic non-Hermitian invertible complex matrix (with zero leading diagonal to force pivoting!).
mkComplexGeneral :: (RealFloat a, Storable (Complex a)) => Int -> VS.Vector (Complex a)
mkComplexGeneral n =
  VS.generate (n * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
     in if i == 0 && j == 0 && n > 1
          then 0 :+ 0
          else
            let diagBoost = if ((i + 1) `mod` n) == j then 3.1 :+ 0.4 else 0 :+ 0
                re = sin (fromIntegral ((i + 1) * 5 + (j + 1) * 3)) * 0.55
                im = cos (fromIntegral ((i + 1) * 2 + (j + 1) * 7)) * 0.45
             in diagBoost + (re :+ im)

-- | Deterministic well-conditioned triangular matrix.
mkTriReal :: (Floating a, Storable a) => TriUplo -> TriDiag -> Int -> VS.Vector a
mkTriReal uplo diag n =
  VS.generate (n * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
        active = case uplo of LowerTri -> j <= i; UpperTri -> j >= i
     in if not active
          then 0.0
          else
            if i == j
              then case diag of
                UnitDiag -> 1.0
                NonUnitDiag -> 2.2 + 0.3 * fromIntegral (i `mod` 5)
              else 0.25 * sin (fromIntegral ((i + 1) * 3 + (j + 1) * 7)) / (1.0 + fromIntegral (abs (i - j)) * 0.4)

mkTriComplex :: (RealFloat a, Storable (Complex a)) => TriUplo -> TriDiag -> Int -> VS.Vector (Complex a)
mkTriComplex uplo diag n =
  VS.generate (n * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
        active = case uplo of LowerTri -> j <= i; UpperTri -> j >= i
     in if not active
          then 0 :+ 0
          else
            if i == j
              then case diag of
                UnitDiag -> 1 :+ 0
                NonUnitDiag -> (2.1 + 0.25 * fromIntegral (i `mod` 4)) :+ (0.45 * cos (fromIntegral (i + 1)))
              else
                let sc = 0.22 / (1.0 + fromIntegral (abs (i - j)) * 0.4)
                 in (sc * sin (fromIntegral ((i + 1) * 3 + (j + 1) * 5))) :+ (sc * cos (fromIntegral ((i + 2) * 4 + (j + 1) * 3)))

-- | Host matrix multiply helper for exact residual checks.
hostMatMul :: (Num a, Storable a) => Int -> Int -> Int -> VS.Vector a -> VS.Vector a -> VS.Vector a
hostMatMul m k n a b =
  VS.generate (m * n) $ \idx ->
    let i = idx `div` n
        j = idx `mod` n
     in sum [(a VS.! (i * k + p)) * (b VS.! (p * n + j)) | p <- [0 .. k - 1]]

hostApplyOp :: (RealFloat a, Storable (Complex a)) => TriTrans -> Int -> VS.Vector (Complex a) -> VS.Vector (Complex a)
hostApplyOp NoTrans _ a = a
hostApplyOp Trans n a = VS.generate (n * n) (\idx -> a VS.! ((idx `mod` n) * n + (idx `div` n)))
hostApplyOp ConjTrans n a = VS.generate (n * n) (\idx -> C.conjugate (a VS.! ((idx `mod` n) * n + (idx `div` n))))

hostApplyOpReal :: (Num a, Storable a) => TriTrans -> Int -> VS.Vector a -> VS.Vector a
hostApplyOpReal NoTrans _ a = a
hostApplyOpReal _ n a = VS.generate (n * n) (\idx -> a VS.! ((idx `mod` n) * n + (idx `div` n)))

-- | Central finite-difference gradient on host Double vector.
fdGrad :: Double -> (VS.Vector Double -> IO Double) -> VS.Vector Double -> IO (VS.Vector Double)
fdGrad eps f x =
  VS.generateM (VS.length x) $ \k -> do
    let xp = x VS.// [(k, (x VS.! k) + eps)]
        xm = x VS.// [(k, (x VS.! k) - eps)]
    fp <- f xp
    fm <- f xm
    pure ((fp - fm) / (2 * eps))

--------------------------------------------------------------------------------
-- 1. Multi-Output Heterogeneous NKernelPrim Infrastructure
--------------------------------------------------------------------------------

testMultiOutputKernelPrim :: Assertion
testMultiOutputKernelPrim = do
  bCfg <- getBuildCfg
  let spec :: KernelPrimSpec '[ '(IxFin 6, Double)] '[ '(IxFin 6, Double), '(IxFin 6, Int64)]
      spec =
        mkMultiKernelPrim
          "test_multi_out_hetero"
          (HSCons (six @(IxFin 6)) (HSCons (six @(IxFin 6)) HSNil))
          ( \(HVCons inV HVNil) (HVCons outD (HVCons outI HVNil)) ->
              rangeM 0 6 $ \k -> do
                v <- peekElemOff (tvPtr inV) k
                pokeElemOff (tvPtr outD) (2.0 * v + 1.0) k
                pokeElemOff (tvPtr outI) (k * 3 + 1) k
          )
          ( \_ ->
              CUlaunchConfig
                { _cuLaunchConfigGridDimX = 1,
                  _cuLaunchConfigGridDimY = 1,
                  _cuLaunchConfigGridDimZ = 1,
                  _cuLaunchConfigBlockDimX = 6,
                  _cuLaunchConfigBlockDimY = 1,
                  _cuLaunchConfigBlockDimZ = 1,
                  _cuLaunchConfigSharedMemBytes = 0,
                  _cuLaunchConfigStream = CUstream FPtr.nullPtr
                }
          )
          ( \(HVCons inV HVNil) (HVCons outD (HVCons outI HVNil)) -> do
              ti <- ask
              let k = toIntegral (_cudaThreadInfoThreadIdxX ti)
              whenM_ (k `lt` 6) $ do
                v <- peekElemOff (tvPtr inV) k
                pokeElemOff (tvPtr outD) (2.0 * v + 1.0) k
                pokeElemOff (tvPtr outI) (k * 3 + 1) k
          )
      progBoth :: Tab (IxFin 6) (Expr Double) -> Tab (IxFin 6) (Expr Double)
      progBoth x =
        let (yD, yI) = callKernelPrim2 spec (HTCons x HTNil)
         in forIx @(IxFin 6) (\i -> (yD ! i) + castT (yI ! i))
      -- Partial projection: consume ONLY output 1 (Int64)
      progSecondOnly :: Tab (IxFin 6) (Expr Double) -> Tab (IxFin 6) (Expr Int64)
      progSecondOnly x = snd (callKernelPrim2 spec (HTCons x HTNil))
      xVec = VS.fromList [0.5, -1.0, 2.0, 3.5, -0.25, 4.0 :: Double]
      expectedBoth = VS.generate 6 (\k -> (2.0 * (xVec VS.! k) + 1.0) + fromIntegral (k * 3 + 1))
      expectedSecond = VS.generate 6 (\k -> fromIntegral (k * 3 + 1) :: Int64)

  vIO <- runTensorIO classicCfg emptyDimEnv progBoth xVec
  vCClassic <- runTensorC bCfg classicCfg emptyDimEnv progBoth xVec
  vCILP <- runTensorC bCfg ilpCfg emptyDimEnv progBoth xVec
  vCU <- runTensorCUDAIO cuCfg emptyDimEnv progBoth xVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv progBoth xVec
  vDF <- either (\c -> assertFailure ("Multi-output CUDADejaFu failed: " <> show c)) pure eDF

  assertVecCloseD "multi-out IO" 1e-12 expectedBoth vIO
  assertVecCloseD "multi-out C Classic" 1e-12 expectedBoth vCClassic
  assertVecCloseD "multi-out C ILP" 1e-12 expectedBoth vCILP
  assertVecCloseD "multi-out CUDAIO" 1e-12 expectedBoth vCU
  assertVecCloseD "multi-out CUDADejaFu" 1e-12 expectedBoth vDF

  -- Partial projection check
  p2IO <- runTensorIO classicCfg emptyDimEnv progSecondOnly xVec
  p2C <- runTensorC bCfg ilpCfg emptyDimEnv progSecondOnly xVec
  assertEqual "partial projection IO" expectedSecond p2IO
  assertEqual "partial projection C ILP" expectedSecond p2C

--------------------------------------------------------------------------------
-- 2. BLIS Contractions (dot, vdot, trace, matmul, matvec, vecmat) Real & Complex
--------------------------------------------------------------------------------

testBLISContractions :: Assertion
testBLISContractions = do
  bCfg <- getBuildCfg
  let m = 37
      k = 41
      n = 29
      aR = VS.generate (m * k) (\i -> sin (fromIntegral (i + 1) * 0.13) :: Double)
      bR = VS.generate (k * n) (\i -> cos (fromIntegral (i + 1) * 0.17) :: Double)
      xR = VS.generate k (\i -> sin (fromIntegral (i + 1) * 0.21) :: Double)
      yR = VS.generate k (\i -> cos (fromIntegral (i + 1) * 0.19) :: Double)
      aC = VS.generate (m * k) (\i -> (sin (fromIntegral (i + 1) * 0.13)) :+ (cos (fromIntegral (i + 1) * 0.09)) :: Complex Double)
      bC = VS.generate (k * n) (\i -> (cos (fromIntegral (i + 1) * 0.17)) :+ (sin (fromIntegral (i + 1) * 0.11)) :: Complex Double)
      xC = VS.generate k (\i -> (sin (fromIntegral (i + 1) * 0.21)) :+ (cos (fromIntegral (i + 1) * 0.07)) :: Complex Double)
      yC = VS.generate k (\i -> (cos (fromIntegral (i + 1) * 0.19)) :+ (sin (fromIntegral (i + 1) * 0.15)) :: Complex Double)
      sqC = VS.generate (n * n) (\i -> (sin (fromIntegral (i + 1) * 0.11)) :+ (cos (fromIntegral (i + 1) * 0.07)) :: Complex Double)

      inpR =
        bindHostInput @(IxProd (IxFin 37) (IxFin 41)) "A" aR $
          bindHostInput @(IxProd (IxFin 41) (IxFin 29)) "B" bR $
            bindHostInput @(IxFin 41) "x" xR $
              bindHostInput @(IxFin 41) "y" yR emptyHostInputs
      inpC =
        bindHostInput @(IxProd (IxFin 37) (IxFin 41)) "A" aC $
          bindHostInput @(IxProd (IxFin 41) (IxFin 29)) "B" bC $
            bindHostInput @(IxFin 41) "x" xC $
              bindHostInput @(IxFin 41) "y" yC $
                bindHostInput @(IxProd (IxFin 29) (IxFin 29)) "S" sqC emptyHostInputs

      aRT = inputTab @(IxProd (IxFin 37) (IxFin 41)) @Double "A"
      bRT = inputTab @(IxProd (IxFin 41) (IxFin 29)) @Double "B"
      xRT = inputTab @(IxFin 41) @Double "x"
      yRT = inputTab @(IxFin 41) @Double "y"

      aCT = inputTab @(IxProd (IxFin 37) (IxFin 41)) @(Complex Double) "A"
      bCT = inputTab @(IxProd (IxFin 41) (IxFin 29)) @(Complex Double) "B"
      xCT = inputTab @(IxFin 41) @(Complex Double) "x"
      yCT = inputTab @(IxFin 41) @(Complex Double) "y"
      sCT = inputTab @(IxProd (IxFin 29) (IxFin 29)) @(Complex Double) "S"

  -- Real GEMM, GEMV, GEVM, DOT
  mmIO <- evalTensorIO classicCfg emptyDimEnv inpR (matmul aRT bRT)
  mmC <- evalTensorC bCfg ilpCfg emptyDimEnv inpR (matmul aRT bRT)
  mmPort <- evalTensorCPortable bCfg classicCfg emptyDimEnv inpR (matmul aRT bRT)
  mmCU <- evalTensorCUDAIO cuCfg emptyDimEnv inpR (matmul aRT bRT)
  assertVecCloseD "real matmul C vs IO" 1e-11 mmIO mmC
  assertVecCloseD "real matmul Portable vs IO" 1e-11 mmIO mmPort
  assertVecCloseD "real matmul CUDAIO vs IO" 1e-11 mmIO mmCU

  gvIO <- evalTensorIO classicCfg emptyDimEnv inpR (matvec aRT xRT)
  gvC <- evalTensorC bCfg ilpCfg emptyDimEnv inpR (matvec aRT xRT)
  assertVecCloseD "real matvec C vs IO" 1e-11 gvIO gvC

  vmIO <- evalTensorIO classicCfg emptyDimEnv inpR (vecmat xRT bRT)
  vmC <- evalTensorC bCfg ilpCfg emptyDimEnv inpR (vecmat xRT bRT)
  assertVecCloseD "real vecmat C vs IO" 1e-11 vmIO vmC

  dtIO <- evalTensorIO classicCfg emptyDimEnv inpR (forIx @IxUnit (\_ -> dot xRT yRT))
  dtC <- evalTensorC bCfg ilpCfg emptyDimEnv inpR (forIx @IxUnit (\_ -> dot xRT yRT))
  assertVecCloseD "real dot C vs IO" 1e-11 dtIO dtC

  -- Complex 4M GEMM, GEMV, GEVM, DOT, VDOT, TRACE
  cmmIO <- evalTensorIO classicCfg emptyDimEnv inpC (matmul aCT bCT)
  cmmC <- evalTensorC bCfg ilpCfg emptyDimEnv inpC (matmul aCT bCT)
  cmmPort <- evalTensorCPortable bCfg classicCfg emptyDimEnv inpC (matmul aCT bCT)
  cmmCU <- evalTensorCUDAIO cuCfg emptyDimEnv inpC (matmul aCT bCT)
  assertVecCloseCD "complex matmul C vs IO" 1e-11 cmmIO cmmC
  assertVecCloseCD "complex matmul Portable vs IO" 1e-11 cmmIO cmmPort
  assertVecCloseCD "complex matmul CUDAIO vs IO" 1e-11 cmmIO cmmCU

  cgvIO <- evalTensorIO classicCfg emptyDimEnv inpC (matvec aCT xCT)
  cgvC <- evalTensorC bCfg ilpCfg emptyDimEnv inpC (matvec aCT xCT)
  assertVecCloseCD "complex matvec C vs IO" 1e-11 cgvIO cgvC

  cvmIO <- evalTensorIO classicCfg emptyDimEnv inpC (vecmat xCT bCT)
  cvmC <- evalTensorC bCfg ilpCfg emptyDimEnv inpC (vecmat xCT bCT)
  assertVecCloseCD "complex vecmat C vs IO" 1e-11 cvmIO cvmC

  cdtIO <- evalTensorIO classicCfg emptyDimEnv inpC (forIx @IxUnit (\_ -> dot xCT yCT))
  cdtC <- evalTensorC bCfg ilpCfg emptyDimEnv inpC (forIx @IxUnit (\_ -> dot xCT yCT))
  assertVecCloseCD "complex dot C vs IO" 1e-11 cdtIO cdtC

  cvdIO <- evalTensorIO classicCfg emptyDimEnv inpC (forIx @IxUnit (\_ -> vdot xCT yCT))
  cvdC <- evalTensorC bCfg ilpCfg emptyDimEnv inpC (forIx @IxUnit (\_ -> vdot xCT yCT))
  let expectedVdot = sum [conjugate (xC VS.! i) * (yC VS.! i) | i <- [0 .. k - 1]]
  assertVecCloseCD "complex vdot IO vs host" 1e-11 (VS.singleton expectedVdot) cvdIO
  assertVecCloseCD "complex vdot C vs IO" 1e-11 cvdIO cvdC

  ctrIO <- evalTensorIO classicCfg emptyDimEnv inpC (forIx @IxUnit (\_ -> trace sCT))
  ctrC <- evalTensorC bCfg ilpCfg emptyDimEnv inpC (forIx @IxUnit (\_ -> trace sCT))
  let expectedTr = sum [sqC VS.! (i * n + i) | i <- [0 .. n - 1]]
  assertVecCloseCD "complex trace IO vs host" 1e-11 (VS.singleton expectedTr) ctrIO
  assertVecCloseCD "complex trace C vs IO" 1e-11 ctrIO ctrC

--------------------------------------------------------------------------------
-- 3. Triangular Linear Solve (TRSM / TRSV)
--------------------------------------------------------------------------------

testTrsmAllModes :: Assertion
testTrsmAllModes = do
  bCfg <- getBuildCfg
  -- Test all combinations of Side x Uplo x Trans x Diag on 5x3 Double & Complex Double!
  let m = 5
      n = 3
      bReal = VS.generate (m * n) (\i -> sin (fromIntegral (i + 1) * 0.7) :: Double)
      bCplx = VS.generate (m * n) (\i -> sin (fromIntegral (i + 1) * 0.7) :+ cos (fromIntegral (i + 1) * 0.5) :: Complex Double)
  forM_ [SideLeft, SideRight] $ \side ->
    forM_ [LowerTri, UpperTri] $ \uplo ->
      forM_ [NoTrans, Trans, ConjTrans] $ \trans ->
        forM_ [NonUnitDiag, UnitDiag] $ \diag -> do
          let k = case side of SideLeft -> m; SideRight -> n
              aR = mkTriReal uplo diag k :: VS.Vector Double
              aC = mkTriComplex uplo diag k :: VS.Vector (Complex Double)
              lbl = show (side, uplo, trans, diag)
          case side of
            SideLeft -> do
              let inpR = bindHostInput @(IxProd (IxFin 5) (IxFin 5)) "A" aR (bindHostInput @(IxProd (IxFin 5) (IxFin 3)) "B" bReal emptyHostInputs)
                  progR = trsm side uplo trans diag (inputTab @(IxProd (IxFin 5) (IxFin 5)) @Double "A") (inputTab @(IxProd (IxFin 5) (IxFin 3)) @Double "B")
              xIO <- evalTensorIO classicCfg emptyDimEnv inpR progR
              xC <- evalTensorC bCfg ilpCfg emptyDimEnv inpR progR
              xCU <- evalTensorCUDAIO cuCfg emptyDimEnv inpR progR
              let reconR = hostMatMul m m n (hostApplyOpReal trans m aR) xIO
              assertVecCloseD ("TRSM real " <> lbl <> " residual") 1e-11 bReal reconR
              assertVecCloseD ("TRSM real " <> lbl <> " C vs IO") 1e-11 xIO xC
              assertVecCloseD ("TRSM real " <> lbl <> " CUDAIO vs IO") 1e-11 xIO xCU

              let inpC = bindHostInput @(IxProd (IxFin 5) (IxFin 5)) "A" aC (bindHostInput @(IxProd (IxFin 5) (IxFin 3)) "B" bCplx emptyHostInputs)
                  progC = trsm side uplo trans diag (inputTab @(IxProd (IxFin 5) (IxFin 5)) @(Complex Double) "A") (inputTab @(IxProd (IxFin 5) (IxFin 3)) @(Complex Double) "B")
              xcIO <- evalTensorIO classicCfg emptyDimEnv inpC progC
              xcC <- evalTensorC bCfg ilpCfg emptyDimEnv inpC progC
              xcCU <- evalTensorCUDAIO cuCfg emptyDimEnv inpC progC
              let reconC = hostMatMul m m n (hostApplyOp trans m aC) xcIO
              assertVecCloseCD ("TRSM complex " <> lbl <> " residual") 1e-11 bCplx reconC
              assertVecCloseCD ("TRSM complex " <> lbl <> " C vs IO") 1e-11 xcIO xcC
              assertVecCloseCD ("TRSM complex " <> lbl <> " CUDAIO vs IO") 1e-11 xcIO xcCU
            SideRight -> do
              let inpR = bindHostInput @(IxProd (IxFin 3) (IxFin 3)) "A" aR (bindHostInput @(IxProd (IxFin 5) (IxFin 3)) "B" bReal emptyHostInputs)
                  progR = trsm side uplo trans diag (inputTab @(IxProd (IxFin 3) (IxFin 3)) @Double "A") (inputTab @(IxProd (IxFin 5) (IxFin 3)) @Double "B")
              xIO <- evalTensorIO classicCfg emptyDimEnv inpR progR
              xC <- evalTensorC bCfg ilpCfg emptyDimEnv inpR progR
              xCU <- evalTensorCUDAIO cuCfg emptyDimEnv inpR progR
              let reconR = hostMatMul m n n xIO (hostApplyOpReal trans n aR)
              assertVecCloseD ("TRSM real " <> lbl <> " residual") 1e-11 bReal reconR
              assertVecCloseD ("TRSM real " <> lbl <> " C vs IO") 1e-11 xIO xC
              assertVecCloseD ("TRSM real " <> lbl <> " CUDAIO vs IO") 1e-11 xIO xCU

              let inpC = bindHostInput @(IxProd (IxFin 3) (IxFin 3)) "A" aC (bindHostInput @(IxProd (IxFin 5) (IxFin 3)) "B" bCplx emptyHostInputs)
                  progC = trsm side uplo trans diag (inputTab @(IxProd (IxFin 3) (IxFin 3)) @(Complex Double) "A") (inputTab @(IxProd (IxFin 5) (IxFin 3)) @(Complex Double) "B")
              xcIO <- evalTensorIO classicCfg emptyDimEnv inpC progC
              xcC <- evalTensorC bCfg ilpCfg emptyDimEnv inpC progC
              xcCU <- evalTensorCUDAIO cuCfg emptyDimEnv inpC progC
              let reconC = hostMatMul m n n xcIO (hostApplyOp trans n aC)
              assertVecCloseCD ("TRSM complex " <> lbl <> " residual") 1e-11 bCplx reconC
              assertVecCloseCD ("TRSM complex " <> lbl <> " C vs IO") 1e-11 xcIO xcC
              assertVecCloseCD ("TRSM complex " <> lbl <> " CUDAIO vs IO") 1e-11 xcIO xcCU

testTrsmBlockedAndDyn :: Assertion
testTrsmBlockedAndDyn = do
  bCfg <- getBuildCfg
  -- Blocked 65x33 Float & Complex Float + dynamic IxDyn + CUDADejaFu
  let m = 65
      n = 33
      aF = mkTriReal LowerTri NonUnitDiag m :: VS.Vector Float
      bF = VS.generate (m * n) (\i -> sin (fromIntegral (i + 1) * 0.23) :: Float)
      inpF = bindHostInput @(IxProd (IxFin 65) (IxFin 65)) "A" aF (bindHostInput @(IxProd (IxFin 65) (IxFin 33)) "B" bF emptyHostInputs)
      progF = solveTriangularLeft LowerTri NoTrans NonUnitDiag (inputTab @(IxProd (IxFin 65) (IxFin 65)) @Float "A") (inputTab @(IxProd (IxFin 65) (IxFin 33)) @Float "B")
  xIO <- evalTensorIO classicCfg emptyDimEnv inpF progF
  xC <- evalTensorC bCfg ilpCfg emptyDimEnv inpF progF
  xPort <- evalTensorCPortable bCfg classicCfg emptyDimEnv inpF progF
  let reconF = hostMatMul m m n aF xC
  assertVecCloseF "TRSM blocked 65x33 Float residual" 1e-4 bF reconF
  assertVecCloseF "TRSM blocked 65x33 Float C vs IO" 1e-4 xIO xC
  assertVecCloseF "TRSM blocked 65x33 Float Portable vs IO" 1e-4 xIO xPort

  -- Dynamic IxDyn + CUDADejaFu race freedom
  let envDyn = bindDim "M" 4 (bindDim "N" 3 emptyDimEnv)
      aDyn = mkTriComplex UpperTri NonUnitDiag 4 :: VS.Vector (Complex Double)
      bDyn = VS.generate 12 (\i -> sin (fromIntegral (i + 1)) :+ cos (fromIntegral (i + 2)) :: Complex Double)
      inpDyn =
        bindHostInput @(IxProd (IxDyn "M") (IxDyn "M")) "A" aDyn $
          bindHostInput @(IxProd (IxDyn "M") (IxDyn "N")) "B" bDyn emptyHostInputs
      progDyn = solveTriangularLeft UpperTri ConjTrans NonUnitDiag (inputTab @(IxProd (IxDyn "M") (IxDyn "M")) @(Complex Double) "A") (inputTab @(IxProd (IxDyn "M") (IxDyn "N")) @(Complex Double) "B")
  xdC <- evalTensorC bCfg ilpCfg envDyn inpDyn progDyn
  (eDF, _) <- evalTensorCUDADejaFu cuCfg envDyn inpDyn progDyn
  xdDF <- either (\c -> assertFailure ("TRSM CUDADejaFu failed: " <> show c)) pure eDF
  assertVecCloseCD "TRSM Dyn Complex C vs CUDADejaFu" 1e-11 xdC xdDF

--------------------------------------------------------------------------------
-- 4. Cholesky Decomposition (POTRF)
--------------------------------------------------------------------------------

testCholeskyAllTypesAndBackends :: Assertion
testCholeskyAllTypesAndBackends = do
  bCfg <- getBuildCfg
  -- 1) Double & Complex Double (LowerTri & UpperTri) across IO, C Classic, C ILP, PortableC, CUDAIO, CUDADejaFu
  let n = 5
      aD = mkRealSPD n :: VS.Vector Double
      aCD = mkComplexHPD n :: VS.Vector (Complex Double)
      bD = VS.generate n (\i -> fromIntegral (i + 1) * 0.5 :: Double)
      bCD = VS.generate n (\i -> (fromIntegral (i + 1) * 0.5) :+ (fromIntegral (n - i) * 0.3) :: Complex Double)

  forM_ [LowerTri, UpperTri] $ \uplo -> do
    lIO <- runTensorIO classicCfg emptyDimEnv (choleskyWith @(IxFin 5) @Double uplo) aD
    lC <- runTensorC bCfg ilpCfg emptyDimEnv (choleskyWith @(IxFin 5) @Double uplo) aD
    lPort <- evalTensorCPortable bCfg classicCfg emptyDimEnv (bindHostInput @(IxProd (IxFin 5) (IxFin 5)) "A" aD emptyHostInputs) (choleskyWith uplo (inputTab @(IxProd (IxFin 5) (IxFin 5)) @Double "A"))
    lCU <- runTensorCUDAIO cuCfg emptyDimEnv (choleskyWith @(IxFin 5) @Double uplo) aD
    let reconD = case uplo of
          LowerTri -> hostMatMul n n n lC (hostApplyOpReal Trans n lC)
          UpperTri -> hostMatMul n n n (hostApplyOpReal Trans n lC) lC
    assertVecCloseD ("Cholesky Double " <> show uplo <> " recon") 1e-11 aD reconD
    assertVecCloseD ("Cholesky Double " <> show uplo <> " C vs IO") 1e-11 lIO lC
    assertVecCloseD ("Cholesky Double " <> show uplo <> " Portable vs IO") 1e-11 lIO lPort
    assertVecCloseD ("Cholesky Double " <> show uplo <> " CUDAIO vs IO") 1e-11 lIO lCU

    lcIO <- runTensorIO classicCfg emptyDimEnv (choleskyWith @(IxFin 5) @(Complex Double) uplo) aCD
    lcC <- runTensorC bCfg ilpCfg emptyDimEnv (choleskyWith @(IxFin 5) @(Complex Double) uplo) aCD
    lcCU <- runTensorCUDAIO cuCfg emptyDimEnv (choleskyWith @(IxFin 5) @(Complex Double) uplo) aCD
    let reconCD = case uplo of
          LowerTri -> hostMatMul n n n lcC (hostApplyOp ConjTrans n lcC)
          UpperTri -> hostMatMul n n n (hostApplyOp ConjTrans n lcC) lcC
    assertVecCloseCD ("Cholesky Complex Double " <> show uplo <> " recon") 1e-11 aCD reconCD
    assertVecCloseCD ("Cholesky Complex Double " <> show uplo <> " C vs IO") 1e-11 lcIO lcC
    assertVecCloseCD ("Cholesky Complex Double " <> show uplo <> " CUDAIO vs IO") 1e-11 lcIO lcCU

  -- 2) choleskySolve (Real & Complex)
  let inpSolveD = bindHostInput @(IxProd (IxFin 5) (IxFin 5)) "A" aD (bindHostInput @(IxFin 5) "b" bD emptyHostInputs)
      inpSolveC = bindHostInput @(IxProd (IxFin 5) (IxFin 5)) "A" aCD (bindHostInput @(IxFin 5) "b" bCD emptyHostInputs)
  xD <- evalTensorC bCfg ilpCfg emptyDimEnv inpSolveD (choleskySolve (inputTab @(IxProd (IxFin 5) (IxFin 5)) @Double "A") (inputTab @(IxFin 5) @Double "b"))
  xCD <- evalTensorC bCfg ilpCfg emptyDimEnv inpSolveC (choleskySolve (inputTab @(IxProd (IxFin 5) (IxFin 5)) @(Complex Double) "A") (inputTab @(IxFin 5) @(Complex Double) "b"))
  assertVecCloseD "choleskySolve Double Ax=b" 1e-11 bD (hostMatMul n n 1 aD xD)
  assertVecCloseCD "choleskySolve Complex Double Ax=b" 1e-11 bCD (hostMatMul n n 1 aCD xCD)

  -- 3) Blocked n=65 Float & Complex Float + dynamic IxDyn + CUDADejaFu
  let nBlk = 65
      aBlkF = mkRealSPD nBlk :: VS.Vector Float
      aBlkCF = mkComplexHPD nBlk :: VS.Vector (Complex Float)
  lBlkF <- runTensorC bCfg ilpCfg emptyDimEnv (cholesky @(IxFin 65) @Float) aBlkF
  lBlkCF <- runTensorC bCfg ilpCfg emptyDimEnv (cholesky @(IxFin 65) @(Complex Float)) aBlkCF
  assertVecCloseF "Cholesky blocked 65 Float recon" 5e-4 aBlkF (hostMatMul nBlk nBlk nBlk lBlkF (hostApplyOpReal Trans nBlk lBlkF))
  assertVecCloseCF "Cholesky blocked 65 Complex Float recon" 5e-4 aBlkCF (hostMatMul nBlk nBlk nBlk lBlkCF (hostApplyOp ConjTrans nBlk lBlkCF))

  let envDyn = bindDim "N" 4 emptyDimEnv
      aDyn = mkComplexHPD 4 :: VS.Vector (Complex Double)
  lDynC <- runTensorC bCfg ilpCfg envDyn (cholesky @(IxDyn "N") @(Complex Double)) aDyn
  (eDF, _) <- runTensorCUDADejaFu cuCfg envDyn (cholesky @(IxDyn "N") @(Complex Double)) aDyn
  lDynDF <- either (\c -> assertFailure ("Cholesky CUDADejaFu failed: " <> show c)) pure eDF
  assertVecCloseCD "Cholesky Dyn Complex C vs CUDADejaFu" 1e-11 lDynC lDynDF

  -- Inspect generated CUDA code for complex Cholesky: tiny 5x5 runs serial on
  -- thread 0 (0 __syncthreads), while cooperative 16x16 emits __syncthreads(),
  -- and both avoid C11 _Complex!
  let cudaSrcSmall = unlines (showTensorCUDA cuCfg emptyDimEnv ["A"] (cholesky (inputTab @(IxProd (IxFin 5) (IxFin 5)) @(Complex Double) "A")))
      cudaSrc = unlines (showTensorCUDA cuCfg emptyDimEnv ["A"] (cholesky (inputTab @(IxProd (IxFin 16) (IxFin 16)) @(Complex Double) "A")))
  assertBool "CUDA tiny 5x5 Cholesky avoids __syncthreads" (not ("__syncthreads" `isInfixOf` cudaSrcSmall))
  assertBool "CUDA tiny 5x5 Cholesky avoids C11 _Complex" (not ("_Complex" `isInfixOf` cudaSrcSmall))
  assertBool "CUDA 16x16 Cholesky emits __syncthreads" ("__syncthreads" `isInfixOf` cudaSrc)
  assertBool "CUDA 16x16 Cholesky avoids C11 _Complex" (not ("_Complex" `isInfixOf` cudaSrc))

--------------------------------------------------------------------------------
-- 5. LU Decomposition with Partial Pivoting (GETRF)
--------------------------------------------------------------------------------

testLUAllTypesAndBackends :: Assertion
testLUAllTypesAndBackends = do
  bCfg <- getBuildCfg
  let n = 6
      aD = mkRealGeneral n :: VS.Vector Double
      bD = VS.generate n (\i -> sin (fromIntegral (i + 1) * 1.1) :: Double)
      aCD = mkComplexGeneral n :: VS.Vector (Complex Double)
      bCD = VS.generate n (\i -> sin (fromIntegral (i + 1)) :+ cos (fromIntegral (i + 2)) :: Complex Double)

  -- Check explicit P*A = L*U and valid permutation!
  let inpD = bindHostInput @(IxProd (IxFin 6) (IxFin 6)) "A" aD (bindHostInput @(IxFin 6) "b" bD emptyHostInputs)
      inpCD = bindHostInput @(IxProd (IxFin 6) (IxFin 6)) "A" aCD (bindHostInput @(IxFin 6) "b" bCD emptyHostInputs)
      (lTabD, uTabD, pTabD) = lu (inputTab @(IxProd (IxFin 6) (IxFin 6)) @Double "A")
      (lTabC, uTabC, pTabC) = lu (inputTab @(IxProd (IxFin 6) (IxFin 6)) @(Complex Double) "A")

  lD <- evalTensorC bCfg ilpCfg emptyDimEnv inpD lTabD
  uD <- evalTensorC bCfg ilpCfg emptyDimEnv inpD uTabD
  pD <- evalTensorC bCfg ilpCfg emptyDimEnv inpD pTabD
  assertEqual "LU Double perm is permutation" [0 .. 5 :: Int64] (sort (VS.toList pD))
  let paD = VS.generate (n * n) (\idx -> aD VS.! (fromIntegral (pD VS.! (idx `div` n)) * n + (idx `mod` n)))
  assertVecCloseD "LU Double P*A = L*U" 1e-11 paD (hostMatMul n n n lD uD)

  lC <- evalTensorC bCfg ilpCfg emptyDimEnv inpCD lTabC
  uC <- evalTensorC bCfg ilpCfg emptyDimEnv inpCD uTabC
  pC <- evalTensorC bCfg ilpCfg emptyDimEnv inpCD pTabC
  assertEqual "LU Complex Double perm is permutation" [0 .. 5 :: Int64] (sort (VS.toList pC))
  let paC = VS.generate (n * n) (\idx -> aCD VS.! (fromIntegral (pC VS.! (idx `div` n)) * n + (idx `mod` n)))
  assertVecCloseCD "LU Complex Double P*A = L*U" 1e-11 paC (hostMatMul n n n lC uC)

  -- Check solveLinear across IO, C Classic, C ILP, PortableC, CUDAIO!
  let solveD = solveLinear (inputTab @(IxProd (IxFin 6) (IxFin 6)) @Double "A") (inputTab @(IxFin 6) @Double "b")
      solveCD = solveLinear (inputTab @(IxProd (IxFin 6) (IxFin 6)) @(Complex Double) "A") (inputTab @(IxFin 6) @(Complex Double) "b")
  xDIO <- evalTensorIO classicCfg emptyDimEnv inpD solveD
  xDC <- evalTensorC bCfg ilpCfg emptyDimEnv inpD solveD
  xDPort <- evalTensorCPortable bCfg classicCfg emptyDimEnv inpD solveD
  xDCU <- evalTensorCUDAIO cuCfg emptyDimEnv inpD solveD
  assertVecCloseD "solveLinear Double Ax=b" 1e-11 bD (hostMatMul n n 1 aD xDC)
  assertVecCloseD "solveLinear Double C vs IO" 1e-11 xDIO xDC
  assertVecCloseD "solveLinear Double Portable vs IO" 1e-11 xDIO xDPort
  assertVecCloseD "solveLinear Double CUDAIO vs IO" 1e-11 xDIO xDCU

  xCIO <- evalTensorIO classicCfg emptyDimEnv inpCD solveCD
  xCC <- evalTensorC bCfg ilpCfg emptyDimEnv inpCD solveCD
  xCCU <- evalTensorCUDAIO cuCfg emptyDimEnv inpCD solveCD
  assertVecCloseCD "solveLinear Complex Double Ax=b" 1e-11 bCD (hostMatMul n n 1 aCD xCC)
  assertVecCloseCD "solveLinear Complex Double C vs IO" 1e-11 xCIO xCC
  assertVecCloseCD "solveLinear Complex Double CUDAIO vs IO" 1e-11 xCIO xCCU

  -- Blocked n=65 Float & Complex Float
  let nBlk = 65
      aBlkF = mkRealGeneral nBlk :: VS.Vector Float
      bBlkF = VS.generate nBlk (\i -> cos (fromIntegral (i + 1) * 0.3) :: Float)
      aBlkCF = mkComplexGeneral nBlk :: VS.Vector (Complex Float)
      bBlkCF = VS.generate nBlk (\i -> sin (fromIntegral (i + 1) * 0.2) :+ cos (fromIntegral (i + 1) * 0.4) :: Complex Float)
      inpBlkF = bindHostInput @(IxProd (IxFin 65) (IxFin 65)) "A" aBlkF (bindHostInput @(IxFin 65) "b" bBlkF emptyHostInputs)
      inpBlkCF = bindHostInput @(IxProd (IxFin 65) (IxFin 65)) "A" aBlkCF (bindHostInput @(IxFin 65) "b" bBlkCF emptyHostInputs)
  xBlkF <- evalTensorC bCfg ilpCfg emptyDimEnv inpBlkF (solveLinear (inputTab @(IxProd (IxFin 65) (IxFin 65)) @Float "A") (inputTab @(IxFin 65) @Float "b"))
  xBlkCF <- evalTensorC bCfg ilpCfg emptyDimEnv inpBlkCF (solveLinear (inputTab @(IxProd (IxFin 65) (IxFin 65)) @(Complex Float) "A") (inputTab @(IxFin 65) @(Complex Float) "b"))
  assertVecCloseF "solveLinear blocked 65 Float Ax=b" 5e-4 bBlkF (hostMatMul nBlk nBlk 1 aBlkF xBlkF)
  assertVecCloseCF "solveLinear blocked 65 Complex Float Ax=b" 5e-4 bBlkCF (hostMatMul nBlk nBlk 1 aBlkCF xBlkCF)

  -- Dynamic IxDyn + CUDADejaFu
  let envDyn = bindDim "N" 4 emptyDimEnv
      aDyn = mkComplexGeneral 4 :: VS.Vector (Complex Double)
      bDyn = VS.generate 4 (\i -> fromIntegral (i + 1) :+ negate (fromIntegral i) :: Complex Double)
      inpDyn = bindHostInput @(IxProd (IxDyn "N") (IxDyn "N")) "A" aDyn (bindHostInput @(IxDyn "N") "b" bDyn emptyHostInputs)
      progDyn = solveLinear (inputTab @(IxProd (IxDyn "N") (IxDyn "N")) @(Complex Double) "A") (inputTab @(IxDyn "N") @(Complex Double) "b")
  xDynC <- evalTensorC bCfg ilpCfg envDyn inpDyn progDyn
  (eDF, _) <- evalTensorCUDADejaFu cuCfg envDyn inpDyn progDyn
  xDynDF <- either (\c -> assertFailure ("LU CUDADejaFu failed: " <> show c)) pure eDF
  assertVecCloseCD "LU Dyn Complex C vs CUDADejaFu" 1e-11 xDynC xDynDF

--------------------------------------------------------------------------------
-- 6. Symmetric / Hermitian Eigensolver (SYEV / HEEV)
--------------------------------------------------------------------------------

checkEighReal :: String -> Double -> Int -> VS.Vector Double -> VS.Vector Double -> VS.Vector Double -> Assertion
checkEighReal lbl tol n a w q = do
  -- 1) Ascending order
  forM_ [0 .. n - 2] $ \i ->
    assertBool
      (lbl <> " ascending at " <> show i <> ": " <> show (w VS.! i) <> " > " <> show (w VS.! (i + 1)))
      ((w VS.! i) <= (w VS.! (i + 1)) + tol)
  -- 2) Orthonormality Q^T Q = I
  let qtq = hostMatMul n n n (hostApplyOpReal Trans n q) q
      ident = VS.generate (n * n) (\idx -> if idx `div` n == idx `mod` n then 1.0 else 0.0)
  assertVecCloseD (lbl <> " Q^T Q = I") tol ident qtq
  -- 3) Eigen-equation A Q = Q diag(w)
  let aq = hostMatMul n n n a q
      qw = VS.generate (n * n) (\idx -> (q VS.! idx) * (w VS.! (idx `mod` n)))
  assertVecCloseD (lbl <> " A Q = Q diag(w)") tol qw aq

checkEighComplex :: String -> Double -> Int -> VS.Vector (Complex Double) -> VS.Vector Double -> VS.Vector (Complex Double) -> Assertion
checkEighComplex lbl tol n a w q = do
  forM_ [0 .. n - 2] $ \i ->
    assertBool
      (lbl <> " ascending at " <> show i)
      ((w VS.! i) <= (w VS.! (i + 1)) + tol)
  let qhq = hostMatMul n n n (hostApplyOp ConjTrans n q) q
      ident = VS.generate (n * n) (\idx -> if idx `div` n == idx `mod` n then 1 :+ 0 else 0 :+ 0)
  assertVecCloseCD (lbl <> " Q^H Q = I") tol ident qhq
  let aq = hostMatMul n n n a q
      qw = VS.generate (n * n) (\idx -> (q VS.! idx) * ((w VS.! (idx `mod` n)) :+ 0))
  assertVecCloseCD (lbl <> " A Q = Q diag(w)") tol qw aq

testEighAllTypesAndBackends :: Assertion
testEighAllTypesAndBackends = do
  bCfg <- getBuildCfg
  -- 1) n=6 Real Double & Complex Double across IO, C Classic, C ILP, PortableC, CUDAIO
  let n = 6
      aD = mkRealSym n :: VS.Vector Double
      aCD = mkComplexHerm n :: VS.Vector (Complex Double)
      inpD = bindHostInput @(IxProd (IxFin 6) (IxFin 6)) "A" aD emptyHostInputs
      inpCD = bindHostInput @(IxProd (IxFin 6) (IxFin 6)) "A" aCD emptyHostInputs
      (wTabD, qTabD) = eigh (inputTab @(IxProd (IxFin 6) (IxFin 6)) @Double "A")
      (wTabC, qTabC) = eigh (inputTab @(IxProd (IxFin 6) (IxFin 6)) @(Complex Double) "A")

  [wD_IO_b, qD_IO_b] <- evalMultiTensorIO classicCfg emptyDimEnv inpD [SomeRawNode (buildNode (materialize wTabD)), SomeRawNode (buildNode (materialize qTabD))]
  [wD_C_b, qD_C_b] <- evalMultiTensorC bCfg ilpCfg emptyDimEnv inpD [SomeRawNode (buildNode (materialize wTabD)), SomeRawNode (buildNode (materialize qTabD))]
  [wD_CU_b, qD_CU_b] <- evalMultiTensorCUDAIO cuCfg emptyDimEnv inpD [SomeRawNode (buildNode (materialize wTabD)), SomeRawNode (buildNode (materialize qTabD))]
  wD_Port <- evalTensorCPortable bCfg classicCfg emptyDimEnv inpD (eigvalsh (inputTab @(IxProd (IxFin 6) (IxFin 6)) @Double "A"))

  let wD_IO = unwrapVec @Double wD_IO_b
      qD_IO = unwrapVec @Double qD_IO_b
      wD_C = unwrapVec @Double wD_C_b
      qD_C = unwrapVec @Double qD_C_b
      wD_CU = unwrapVec @Double wD_CU_b
      qD_CU = unwrapVec @Double qD_CU_b

  checkEighReal "eigh Double IO" 1e-10 n aD wD_IO qD_IO
  checkEighReal "eigh Double C ILP" 1e-10 n aD wD_C qD_C
  checkEighReal "eigh Double CUDAIO" 1e-10 n aD wD_CU qD_CU
  assertVecCloseD "eigh Double w C vs IO" 1e-10 wD_IO wD_C
  assertVecCloseD "eigh Double w CUDAIO vs IO" 1e-10 wD_IO wD_CU
  assertVecCloseD "eigvalsh Double Portable vs eigh w" 1e-10 wD_IO wD_Port

  [wC_IO_b, qC_IO_b] <- evalMultiTensorIO classicCfg emptyDimEnv inpCD [SomeRawNode (buildNode (materialize wTabC)), SomeRawNode (buildNode (materialize qTabC))]
  [wC_C_b, qC_C_b] <- evalMultiTensorC bCfg ilpCfg emptyDimEnv inpCD [SomeRawNode (buildNode (materialize wTabC)), SomeRawNode (buildNode (materialize qTabC))]
  [wC_CU_b, qC_CU_b] <- evalMultiTensorCUDAIO cuCfg emptyDimEnv inpCD [SomeRawNode (buildNode (materialize wTabC)), SomeRawNode (buildNode (materialize qTabC))]
  wC_Only <- evalTensorC bCfg ilpCfg emptyDimEnv inpCD (eigvalsh (inputTab @(IxProd (IxFin 6) (IxFin 6)) @(Complex Double) "A"))

  let wC_IO = unwrapVec @Double wC_IO_b
      qC_IO = unwrapVec @(Complex Double) qC_IO_b
      wC_C = unwrapVec @Double wC_C_b
      qC_C = unwrapVec @(Complex Double) qC_C_b
      wC_CU = unwrapVec @Double wC_CU_b
      qC_CU = unwrapVec @(Complex Double) qC_CU_b

  checkEighComplex "eigh Complex Double IO" 1e-10 n aCD wC_IO qC_IO
  checkEighComplex "eigh Complex Double C ILP" 1e-10 n aCD wC_C qC_C
  checkEighComplex "eigh Complex Double CUDAIO" 1e-10 n aCD wC_CU qC_CU
  assertVecCloseD "eigh Complex Double w C vs IO" 1e-10 wC_IO wC_C
  assertVecCloseD "eigh Complex Double w CUDAIO vs IO" 1e-10 wC_IO wC_CU
  assertVecCloseD "eigvalsh Complex Double vs eigh w" 1e-10 wC_IO wC_Only

  -- 2) Edge cases: n=1, degenerate repeated eigenvalues (2*I_4)
  let a1 = VS.singleton (3.5 :+ 0.0 :: Complex Double)
      inp1 = bindHostInput @(IxProd (IxFin 1) (IxFin 1)) "A" a1 emptyHostInputs
      (w1T, q1T) = eigh (inputTab @(IxProd (IxFin 1) (IxFin 1)) @(Complex Double) "A")
  [w1b, q1b] <- evalMultiTensorC bCfg ilpCfg emptyDimEnv inp1 [SomeRawNode (buildNode (materialize w1T)), SomeRawNode (buildNode (materialize q1T))]
  checkEighComplex "eigh n=1 Complex" 1e-12 1 a1 (unwrapVec @Double w1b) (unwrapVec @(Complex Double) q1b)

  let deg4 = VS.generate 16 (\idx -> if idx `div` 4 == idx `mod` 4 then 2.0 else 0.0 :: Double)
      inpDeg = bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "A" deg4 emptyHostInputs
      (wDegT, qDegT) = eigh (inputTab @(IxProd (IxFin 4) (IxFin 4)) @Double "A")
  [wDegB, qDegB] <- evalMultiTensorC bCfg ilpCfg emptyDimEnv inpDeg [SomeRawNode (buildNode (materialize wDegT)), SomeRawNode (buildNode (materialize qDegT))]
  checkEighReal "eigh degenerate 2*I_4" 1e-10 4 deg4 (unwrapVec @Double wDegB) (unwrapVec @Double qDegB)

  -- 3) Blocked n=48 Real Double & Complex Double (exercises LATRD + SYR2K/HER2K + blocked ORGTR/UNGTR + SIMD Givens!)
  let nBlk = 48
      aBlkR = mkRealSym nBlk :: VS.Vector Double
      aBlkC = mkComplexHerm nBlk :: VS.Vector (Complex Double)
      inpBlkR = bindHostInput @(IxProd (IxFin 48) (IxFin 48)) "A" aBlkR emptyHostInputs
      inpBlkC = bindHostInput @(IxProd (IxFin 48) (IxFin 48)) "A" aBlkC emptyHostInputs
      (wBR, qBR) = eigh (inputTab @(IxProd (IxFin 48) (IxFin 48)) @Double "A")
      (wBC, qBC) = eigh (inputTab @(IxProd (IxFin 48) (IxFin 48)) @(Complex Double) "A")
  [wBRb, qBRb] <- evalMultiTensorC bCfg ilpCfg emptyDimEnv inpBlkR [SomeRawNode (buildNode (materialize wBR)), SomeRawNode (buildNode (materialize qBR))]
  [wBCb, qBCb] <- evalMultiTensorC bCfg ilpCfg emptyDimEnv inpBlkC [SomeRawNode (buildNode (materialize wBC)), SomeRawNode (buildNode (materialize qBC))]
  checkEighReal "eigh blocked 48 Double" 1e-9 nBlk aBlkR (unwrapVec @Double wBRb) (unwrapVec @Double qBRb)
  checkEighComplex "eigh blocked 48 Complex Double" 1e-9 nBlk aBlkC (unwrapVec @Double wBCb) (unwrapVec @(Complex Double) qBCb)

  -- 4) Float & Complex Float check
  let aF = mkRealSym 8 :: VS.Vector Float
      aCF = mkComplexHerm 8 :: VS.Vector (Complex Float)
      inpF = bindHostInput @(IxProd (IxFin 8) (IxFin 8)) "A" aF emptyHostInputs
      inpCF = bindHostInput @(IxProd (IxFin 8) (IxFin 8)) "A" aCF emptyHostInputs
      (wFT, qFT) = eigh (inputTab @(IxProd (IxFin 8) (IxFin 8)) @Float "A")
      (wCFT, qCFT) = eigh (inputTab @(IxProd (IxFin 8) (IxFin 8)) @(Complex Float) "A")
  [wFb, qFb] <- evalMultiTensorC bCfg ilpCfg emptyDimEnv inpF [SomeRawNode (buildNode (materialize wFT)), SomeRawNode (buildNode (materialize qFT))]
  [wCFb, qCFb] <- evalMultiTensorC bCfg ilpCfg emptyDimEnv inpCF [SomeRawNode (buildNode (materialize wCFT)), SomeRawNode (buildNode (materialize qCFT))]
  let wF = unwrapVec @Float wFb
      qF = unwrapVec @Float qFb
      wCF = unwrapVec @Float wCFb
      qCF = unwrapVec @(Complex Float) qCFb
  assertVecCloseF "eigh 8 Float AQ=Qdiag(w)" 1e-4 (VS.generate 64 (\idx -> (qF VS.! idx) * (wF VS.! (idx `mod` 8)))) (hostMatMul 8 8 8 aF qF)
  assertVecCloseCF "eigh 8 Complex Float AQ=Qdiag(w)" 1e-4 (VS.generate 64 (\idx -> (qCF VS.! idx) * ((wCF VS.! (idx `mod` 8)) :+ 0))) (hostMatMul 8 8 8 aCF qCF)

  -- 5) Dynamic IxDyn + CUDADejaFu concurrency race verification!
  let envDyn = bindDim "N" 4 emptyDimEnv
      aDyn = mkComplexHerm 4 :: VS.Vector (Complex Double)
      inpDyn = bindHostInput @(IxProd (IxDyn "N") (IxDyn "N")) "A" aDyn emptyHostInputs
      (wDynT, qDynT) = eigh (inputTab @(IxProd (IxDyn "N") (IxDyn "N")) @(Complex Double) "A")
  (eDF, _) <- evalMultiTensorCUDADejaFu cuCfg envDyn inpDyn [SomeRawNode (buildNode (materialize wDynT)), SomeRawNode (buildNode (materialize qDynT))]
  outsDF <- either (\c -> assertFailure ("eigh CUDADejaFu failed: " <> show c)) pure eDF
  case outsDF of
    [wDFb, qDFb] ->
      checkEighComplex "eigh Dyn Complex CUDADejaFu" 1e-10 4 aDyn (unwrapVec @Double wDFb) (unwrapVec @(Complex Double) qDFb)
    _ -> assertFailure "Expected 2 outputs from eigh CUDADejaFu"

  -- 6) Codegen inspection: tiny 6x6 eigh runs serial on thread 0 (0 __syncthreads),
  -- while cooperative 16x16 eigh emits __syncthreads, and both avoid C11 _Complex
  let cudaSrcSmall = unlines (showTensorCUDA cuCfg emptyDimEnv ["A"] (fst (eigh (inputTab @(IxProd (IxFin 6) (IxFin 6)) @(Complex Double) "A"))))
      cudaSrc = unlines (showTensorCUDA cuCfg emptyDimEnv ["A"] (fst (eigh (inputTab @(IxProd (IxFin 16) (IxFin 16)) @(Complex Double) "A"))))
  assertBool "CUDA tiny 6x6 eigh avoids __syncthreads" (not ("__syncthreads" `isInfixOf` cudaSrcSmall))
  assertBool "CUDA tiny 6x6 eigh avoids C11 _Complex" (not ("_Complex" `isInfixOf` cudaSrcSmall))
  assertBool "CUDA 16x16 eigh emits __syncthreads" ("__syncthreads" `isInfixOf` cudaSrc)
  assertBool "CUDA 16x16 eigh avoids C11 _Complex" (not ("_Complex" `isInfixOf` cudaSrc))

--------------------------------------------------------------------------------
-- 7. Analytic Automatic Differentiation (Real, Complex Wirtinger, 2nd-Order)
--------------------------------------------------------------------------------

checkGradAndJVP ::
  forall i.
  (IxSet i) =>
  CBuildConfig ->
  String ->
  Double ->
  (Tab i (Expr Double) -> Expr Double) ->
  VS.Vector Double ->
  VS.Vector Double ->
  Assertion
checkGradAndJVP bCfg lbl tol f xVec vVec = do
  let evalF xv = fmap (VS.! 0) (runTensorIO classicCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> f t)) xv)
  gFD <- fdGrad 1.0e-6 evalF xVec
  gIO <- runTensorIO classicCfg emptyDimEnv (grad f) xVec
  gC <- runTensorC bCfg ilpCfg emptyDimEnv (grad f) xVec
  gCU <- runTensorCUDAIO cuCfg emptyDimEnv (grad f) xVec
  let vTab = tabFromList @i (map lit (VS.toList vVec))
      jvpFn t = forIx @IxUnit (\_ -> snd (jvpScalar f t vTab))
  jvpIO <- fmap (VS.! 0) (runTensorIO classicCfg emptyDimEnv jvpFn xVec)
  jvpC <- fmap (VS.! 0) (runTensorC bCfg ilpCfg emptyDimEnv jvpFn xVec)
  let expectedJvp = VS.sum (VS.zipWith (*) gFD vVec)
  assertVecCloseD (lbl <> " grad IO vs FD") tol gFD gIO
  assertVecCloseD (lbl <> " grad C vs FD") tol gFD gC
  assertVecCloseD (lbl <> " grad CUDAIO vs FD") tol gFD gCU
  assertCloseD (lbl <> " JVP IO vs <grad,v>") tol expectedJvp jvpIO
  assertCloseD (lbl <> " JVP C vs <grad,v>") tol expectedJvp jvpC

testRealLinalgAD :: Assertion
testRealLinalgAD = do
  bCfg <- getBuildCfg
  let n = 4
      v16 = VS.generate 16 (\i -> sin (fromIntegral (i + 1) * 0.43) * 0.3 :: Double)

  -- 1) TRSM AD (SideLeft Lower NoTrans, SideLeft Upper Trans, SideRight Lower UnitDiag)
  let trsmBaseA = mkTriReal LowerTri NonUnitDiag n :: VS.Vector Double
      trsmBaseB = VS.generate 12 (\i -> cos (fromIntegral (i + 1) * 0.5) :: Double)
      trsmX = VS.generate 16 (\i -> trsmBaseA VS.! i)
      bTabConst = tabFromList @(IxProd (IxFin 4) (IxFin 3)) (map lit (VS.toList trsmBaseB))
      w3 = tabFromList @(IxProd (IxFin 4) (IxFin 3)) [lit (0.3 * fromIntegral (i + 1)) | i <- [0 .. 11 :: Int]]
      trsmLossLeft a =
        let x = solveTriangularLeft LowerTri NoTrans NonUnitDiag a bTabConst
         in sumIx @(IxProd (IxFin 4) (IxFin 3)) (\ij -> (w3 ! ij) * (x ! ij) * (x ! ij))
      trsmLossTrans a =
        let x = solveTriangularLeft LowerTri Trans NonUnitDiag a bTabConst
         in sumIx @(IxProd (IxFin 4) (IxFin 3)) (\ij -> (w3 ! ij) * (x ! ij))
      trsmLossRight a =
        let b44 = tabFromList @(IxProd (IxFin 4) (IxFin 4)) [lit (sin (fromIntegral (i + 1))) | i <- [0 .. 15 :: Int]]
            x = solveTriangularRight LowerTri NoTrans UnitDiag a b44
         in sumIx @(IxProd (IxFin 4) (IxFin 4)) (\ij -> (x ! ij) * (x ! ij))
  checkGradAndJVP bCfg "AD TRSM Left Lower NoTrans" 1e-5 trsmLossLeft trsmX v16
  checkGradAndJVP bCfg "AD TRSM Left Lower Trans" 1e-5 trsmLossTrans trsmX v16
  checkGradAndJVP bCfg "AD TRSM Right Lower UnitDiag" 1e-5 trsmLossRight trsmX v16

  -- 2) Cholesky AD (LowerTri & UpperTri)
  let spd4 = mkRealSPD n :: VS.Vector Double
      w16 = tabFromList @(IxProd (IxFin 4) (IxFin 4)) [lit (cos (fromIntegral (i + 1) * 0.7)) | i <- [0 .. 15 :: Int]]
      cholLoss uplo a =
        let fac = choleskyWith uplo a
         in sumIx @(IxProd (IxFin 4) (IxFin 4)) (\ij -> (w16 ! ij) * (fac ! ij) + 0.25 * (fac ! ij) * (fac ! ij))
  checkGradAndJVP bCfg "AD Cholesky LowerTri" 1e-5 (cholLoss LowerTri) spd4 v16
  checkGradAndJVP bCfg "AD Cholesky UpperTri" 1e-5 (cholLoss UpperTri) spd4 v16

  -- 3) LU & solveLinear AD
  let gen4 = mkRealGeneral n :: VS.Vector Double
      rhs4 = tabFromList @(IxFin 4) [lit 1.0, lit (-0.5), lit 2.2, lit 0.7]
      luLoss a =
        let (luM, _) = luFactor a
         in sumIx @(IxProd (IxFin 4) (IxFin 4)) (\ij -> (w16 ! ij) * (luM ! ij))
      solveLoss a =
        let x = solveLinear a rhs4
         in sumIx @(IxFin 4) (\i -> (x ! i) * (x ! i) * (castT (ixOrd i) + 1.0))
  checkGradAndJVP bCfg "AD luFactor" 1e-5 luLoss gen4 v16
  checkGradAndJVP bCfg "AD solveLinear" 1e-5 solveLoss gen4 v16

  -- 4) Eigh (loss depending on BOTH eigenvalues w AND eigenvectors Q!) & eigvalsh AD
  -- Use a matrix with well-separated eigenvalues so eigenvectors are smooth!
  let sym4 =
        VS.fromList
          [ 1.0, 0.3, -0.2, 0.1,
            0.3, 3.0, 0.4, -0.15,
            -0.2, 0.4, 5.5, 0.25,
            0.1, -0.15, 0.25, 8.0 :: Double
          ]
      eighValLoss a =
        let w = eigvalsh a
         in sumIx @(IxFin 4) (\i -> (castT (ixOrd i) + 1.0) * (w ! i) * (w ! i))
      -- Gauge-invariant eigenvector loss: sum_k c_k * (q_k . u)^2 (sign-invariant in q_k!)
      uVec = tabFromList @(IxFin 4) [lit 0.4, lit (-0.7), lit 0.5, lit 0.3]
      eighBothLoss a =
        let (w, q) = eigh a
            wTerm = sumIx @(IxFin 4) (\k -> (castT (ixOrd k) + 1.0) * (w ! k))
            qTerm =
              sumIx @(IxFin 4) $ \k ->
                let proj = sumIx @(IxFin 4) (\r -> (q ! IxPair r k) * (uVec ! r))
                 in (castT (ixOrd k) + 0.5) * proj * proj
         in wTerm + qTerm
  checkGradAndJVP bCfg "AD eigvalsh Double" 1e-5 eighValLoss sym4 v16
  checkGradAndJVP bCfg "AD eigh (w + Q) Double" 1e-5 eighBothLoss sym4 v16

  -- 5) 2nd-order AD (HVP & Hessian) through trsm and cholesky!
  let hvpCholFn = hvp (cholLoss LowerTri)
      hvpTrsmFn = hvp trsmLossLeft
      vTab16 = tabFromList @(IxProd (IxFin 4) (IxFin 4)) (map lit (VS.toList v16))
  hvpCholC <- runTensorC bCfg ilpCfg emptyDimEnv (\a -> hvpCholFn a vTab16) spd4
  hvpTrsmC <- runTensorC bCfg ilpCfg emptyDimEnv (\a -> hvpTrsmFn a vTab16) trsmX
  let eps2 = 1.0e-5
      spdP = VS.zipWith (\x d -> x + eps2 * d) spd4 v16
      spdM = VS.zipWith (\x d -> x - eps2 * d) spd4 v16
      trsmP = VS.zipWith (\x d -> x + eps2 * d) trsmX v16
      trsmM = VS.zipWith (\x d -> x - eps2 * d) trsmX v16
  gCholP <- runTensorIO classicCfg emptyDimEnv (grad (cholLoss LowerTri)) spdP
  gCholM <- runTensorIO classicCfg emptyDimEnv (grad (cholLoss LowerTri)) spdM
  let hvpCholFD = VS.zipWith (\p m -> (p - m) / (2 * eps2)) gCholP gCholM
  gTrsmP <- runTensorIO classicCfg emptyDimEnv (grad trsmLossLeft) trsmP
  gTrsmM <- runTensorIO classicCfg emptyDimEnv (grad trsmLossLeft) trsmM
  let hvpTrsmFD = VS.zipWith (\p m -> (p - m) / (2 * eps2)) gTrsmP gTrsmM
  assertVecCloseD "2nd-order HVP Cholesky vs FD" 1e-4 hvpCholFD hvpCholC
  assertVecCloseD "2nd-order HVP TRSM vs FD" 1e-4 hvpTrsmFD hvpTrsmC

testComplexWirtingerAD :: Assertion
testComplexWirtingerAD = do
  bCfg <- getBuildCfg
  -- Parameterize complex 3x3 matrices by 18 real parameters theta = (re[9], im[9])!
  let theta =
        VS.fromList
          [ 3.5, 0.2, -0.3,
            0.2, 5.2, 0.25,
            -0.3, 0.25, 7.8,
            0.0, 0.4, -0.25,
            -0.4, 0.0, 0.35,
            0.25, -0.35, 0.0 :: Double
          ]
      v18 = VS.generate 18 (\i -> cos (fromIntegral (i + 1) * 0.61) * 0.25 :: Double)
      mkMatC :: Tab (IxFin 18) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr (Complex Double))
      mkMatC th =
        forIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair i j) ->
          let k = ixOrd i * 3 + ixOrd j
           in mkComplexT (th ! IxOrd k) (th ! IxOrd (k + 9))
      mkHermC :: Tab (IxFin 18) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr (Complex Double))
      mkHermC th =
        let m = mkMatC th
         in forIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair i j) ->
              0.5 * ((m ! IxPair i j) + conjT (m ! IxPair j i))

      -- 1) Complex TRSM (ConjTrans!)
      bC =
        tabFromList @(IxProd (IxFin 3) (IxFin 2))
          [ lit (1.0 :+ 0.3), lit ((-0.5) :+ 0.7),
            lit (0.8 :+ (-0.4)), lit (1.2 :+ 0.2),
            lit ((-0.6) :+ 0.9), lit (0.4 :+ (-0.8))
          ]
      trsmCLoss th =
        let a = mkMatC th
            x = solveTriangularLeft LowerTri ConjTrans NonUnitDiag a bC
         in sumIx @(IxProd (IxFin 3) (IxFin 2)) (\ij -> magSqT (x ! ij))
      -- 2) Complex Cholesky (LowerTri & UpperTri)
      cholCLoss uplo th =
        let a = mkHermC th
            l = choleskyWith uplo a
         in sumIx @(IxProd (IxFin 3) (IxFin 3)) (\ij -> (castT (ixOrd ij) + 1.0) * magSqT (l ! ij))
      -- 3) Complex LU / solveLinear
      rhsC = tabFromList @(IxFin 3) [lit (1.0 :+ 0.2), lit ((-0.4) :+ 0.6), lit (0.7 :+ (-0.5))]
      solveCLoss th =
        let a = mkMatC th
            x = solveLinear a rhsC
         in sumIx @(IxFin 3) (\i -> (castT (ixOrd i) + 1.0) * magSqT (x ! i))
      -- 4) Complex Hermitian eigh (eigenvalues + gauge-invariant |q_k^H u|^2 eigenvector loss!)
      uC = tabFromList @(IxFin 3) [lit (0.5 :+ 0.2), lit ((-0.3) :+ 0.6), lit (0.4 :+ (-0.3))]
      eighCLoss th =
        let a = mkHermC th
            (w, q) = eigh a
            wTerm = sumIx @(IxFin 3) (\k -> (castT (ixOrd k) + 1.0) * (w ! k) * (w ! k))
            qTerm =
              sumIx @(IxFin 3) $ \k ->
                let proj = sumIx @(IxFin 3) (\r -> conjT (q ! IxPair r k) * (uC ! r))
                 in (castT (ixOrd k) + 0.5) * magSqT proj
         in wTerm + qTerm
      eigvalshCLoss th =
        let a = mkHermC th
            w = eigvalsh a
         in sumIx @(IxFin 3) (\k -> (castT (ixOrd k) + 1.0) * (w ! k) * (w ! k))

  checkGradAndJVP bCfg "Wirtinger AD Complex TRSM ConjTrans" 1e-5 trsmCLoss theta v18
  checkGradAndJVP bCfg "Wirtinger AD Complex Cholesky Lower" 1e-5 (cholCLoss LowerTri) theta v18
  checkGradAndJVP bCfg "Wirtinger AD Complex Cholesky Upper" 1e-5 (cholCLoss UpperTri) theta v18
  checkGradAndJVP bCfg "Wirtinger AD Complex solveLinear" 1e-5 solveCLoss theta v18
  checkGradAndJVP bCfg "Wirtinger AD Complex eigvalsh" 1e-5 eigvalshCLoss theta v18
  checkGradAndJVP bCfg "Wirtinger AD Complex eigh (w + Q)" 1e-5 eighCLoss theta v18

--------------------------------------------------------------------------------
-- 8. Fused Inverse Quadratic Form (x^H A^{-1} x): All Backends, AD, DOF & O(1) Tape
--------------------------------------------------------------------------------

testInvQuadFormAllBackends :: Assertion
testInvQuadFormAllBackends = do
  bCfg <- getBuildCfg
  -- 1) Small n=4 Real Double & Complex Double, LowerTri & UpperTri across 5 backends + CUDADejaFu
  let n4 = 4
      aD4 = mkRealSPD n4 :: VS.Vector Double
      xD4 = VS.fromList [0.7, -1.2, 0.45, 0.9 :: Double]
      aCD4 = mkComplexHPD n4 :: VS.Vector (Complex Double)
      xCD4 = VS.fromList [0.7 :+ (-0.2), (-1.1) :+ 0.5, 0.4 :+ 0.8, (-0.3) :+ (-0.6) :: Complex Double]

      inpD4 =
        bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "A" aD4 $
          bindHostInput @(IxFin 4) "x" xD4 emptyHostInputs
      inpCD4 =
        bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "A" aCD4 $
          bindHostInput @(IxFin 4) "x" xCD4 emptyHostInputs

      aDT = inputTab @(IxProd (IxFin 4) (IxFin 4)) @Double "A"
      xDT = inputTab @(IxFin 4) @Double "x"
      aCT = inputTab @(IxProd (IxFin 4) (IxFin 4)) @(Complex Double) "A"
      xCT = inputTab @(IxFin 4) @(Complex Double) "x"

      -- Reference: x^H A^{-1} x = ||L^{-1} x||^2 via cholesky + solveLowerTri + quadrance
      refReal = forIx @IxUnit (\_ -> quadrance (solveLowerTri (cholesky aDT) xDT))
      refCplx = forIx @IxUnit (\_ -> realPartT (quadrance (solveLowerTri (cholesky aCT) xCT)))

  refD4 <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpD4 refReal)
  refCD4 <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpCD4 refCplx)

  forM_ [LowerTri, UpperTri] $ \uplo -> do
    let qDTab = forIx @IxUnit (\_ -> invQuadFormWith uplo aDT xDT)
        qCTab = forIx @IxUnit (\_ -> invQuadFormWith uplo aCT xCT)
    dIO <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpD4 qDTab)
    dC <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg emptyDimEnv inpD4 qDTab)
    dPort <- fmap (VS.! 0) (evalTensorCPortable bCfg classicCfg emptyDimEnv inpD4 qDTab)
    dCU <- fmap (VS.! 0) (evalTensorCUDAIO cuCfg emptyDimEnv inpD4 qDTab)
    (eDDF, _) <- evalTensorCUDADejaFu cuCfg emptyDimEnv inpD4 qDTab
    dDF <- fmap (VS.! 0) (either (\c -> assertFailure ("invQuadForm Real CUDADejaFu failed: " <> show c)) pure eDDF)

    assertCloseD ("invQuadForm Real Double IO " <> show uplo) 1e-11 refD4 dIO
    assertCloseD ("invQuadForm Real Double C ILP " <> show uplo) 1e-11 refD4 dC
    assertCloseD ("invQuadForm Real Double Portable " <> show uplo) 1e-11 refD4 dPort
    assertCloseD ("invQuadForm Real Double CUDAIO " <> show uplo) 1e-11 refD4 dCU
    assertCloseD ("invQuadForm Real Double CUDADejaFu " <> show uplo) 1e-11 refD4 dDF

    cIO <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpCD4 qCTab)
    cC <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg emptyDimEnv inpCD4 qCTab)
    cPort <- fmap (VS.! 0) (evalTensorCPortable bCfg classicCfg emptyDimEnv inpCD4 qCTab)
    cCU <- fmap (VS.! 0) (evalTensorCUDAIO cuCfg emptyDimEnv inpCD4 qCTab)
    (eCDF, _) <- evalTensorCUDADejaFu cuCfg emptyDimEnv inpCD4 qCTab
    cDF <- fmap (VS.! 0) (either (\c -> assertFailure ("invQuadForm Complex CUDADejaFu failed: " <> show c)) pure eCDF)

    assertCloseD ("invQuadForm Complex Double IO " <> show uplo) 1e-11 refCD4 cIO
    assertCloseD ("invQuadForm Complex Double C ILP " <> show uplo) 1e-11 refCD4 cC
    assertCloseD ("invQuadForm Complex Double Portable " <> show uplo) 1e-11 refCD4 cPort
    assertCloseD ("invQuadForm Complex Double CUDAIO " <> show uplo) 1e-11 refCD4 cCU
    assertCloseD ("invQuadForm Complex Double CUDADejaFu " <> show uplo) 1e-11 refCD4 cDF

  -- 2) Blocked n=48 Real Double & Complex Double + Float / Complex Float + n=1 + IxDyn
  let nBlk = 48
      aBlkR = mkRealSPD nBlk :: VS.Vector Double
      xBlkR = VS.generate nBlk (\i -> sin (fromIntegral (i + 1) * 0.27) :: Double)
      inpBlkR =
        bindHostInput @(IxProd (IxFin 48) (IxFin 48)) "A" aBlkR $
          bindHostInput @(IxFin 48) "x" xBlkR emptyHostInputs
      aBlkT = inputTab @(IxProd (IxFin 48) (IxFin 48)) @Double "A"
      xBlkT = inputTab @(IxFin 48) @Double "x"
  refBlk <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg emptyDimEnv inpBlkR (forIx @IxUnit (\_ -> quadrance (solveLowerTri (cholesky aBlkT) xBlkT))))
  gotBlkL <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg emptyDimEnv inpBlkR (forIx @IxUnit (\_ -> invQuadForm aBlkT xBlkT)))
  gotBlkU <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg emptyDimEnv inpBlkR (forIx @IxUnit (\_ -> invQuadFormWith UpperTri aBlkT xBlkT)))
  assertCloseD "invQuadForm blocked 48 LowerTri" 1e-10 refBlk gotBlkL
  assertCloseD "invQuadForm blocked 48 UpperTri" 1e-10 refBlk gotBlkU

  -- Float & Complex Float
  let aF = mkRealSPD 6 :: VS.Vector Float
      xF = VS.generate 6 (\i -> cos (fromIntegral (i + 1) * 0.3) :: Float)
      inpF = bindHostInput @(IxProd (IxFin 6) (IxFin 6)) "A" aF $ bindHostInput @(IxFin 6) "x" xF emptyHostInputs
      aFT = inputTab @(IxProd (IxFin 6) (IxFin 6)) @Float "A"
      xFT = inputTab @(IxFin 6) @Float "x"
  refF <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpF (forIx @IxUnit (\_ -> quadrance (solveLowerTri (cholesky aFT) xFT))))
  gotFC <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg emptyDimEnv inpF (forIx @IxUnit (\_ -> invQuadForm aFT xFT)))
  assertBool ("invQuadForm Float: expected " <> show refF <> ", got " <> show gotFC) (abs (refF - gotFC) <= 1e-4 * max 1.0 (abs refF))

  let aCF = mkComplexHPD 6 :: VS.Vector (Complex Float)
      xCF = VS.generate 6 (\i -> (sin (fromIntegral (i + 1) * 0.3)) :+ (cos (fromIntegral (i + 1) * 0.5)) :: Complex Float)
      inpCF = bindHostInput @(IxProd (IxFin 6) (IxFin 6)) "A" aCF $ bindHostInput @(IxFin 6) "x" xCF emptyHostInputs
      aCFT = inputTab @(IxProd (IxFin 6) (IxFin 6)) @(Complex Float) "A"
      xCFT = inputTab @(IxFin 6) @(Complex Float) "x"
  refCF <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpCF (forIx @IxUnit (\_ -> realPartT (quadrance (solveLowerTri (cholesky aCFT) xCFT)))))
  gotCFC <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg emptyDimEnv inpCF (forIx @IxUnit (\_ -> invQuadForm aCFT xCFT)))
  assertBool ("invQuadForm Complex Float: expected " <> show refCF <> ", got " <> show gotCFC) (abs (refCF - gotCFC) <= 1e-4 * max 1.0 (abs refCF))

  -- Edge n=1 & Dynamic IxDyn
  let inp1 = bindHostInput @(IxProd (IxFin 1) (IxFin 1)) "A" (VS.singleton (4.0 :: Double)) $ bindHostInput @(IxFin 1) "x" (VS.singleton (3.0 :: Double)) emptyHostInputs
  got1 <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg emptyDimEnv inp1 (forIx @IxUnit (\_ -> invQuadForm (inputTab @(IxProd (IxFin 1) (IxFin 1)) @Double "A") (inputTab @(IxFin 1) @Double "x"))))
  assertCloseD "invQuadForm n=1 (3^2 / 4 = 2.25)" 1e-12 2.25 got1

  let envDyn = bindDim "N" 4 emptyDimEnv
      inpDyn =
        bindHostInput @(IxProd (IxDyn "N") (IxDyn "N")) "A" aD4 $
          bindHostInput @(IxDyn "N") "x" xD4 emptyHostInputs
      qDyn = forIx @IxUnit (\_ -> invQuadForm (inputTab @(IxProd (IxDyn "N") (IxDyn "N")) @Double "A") (inputTab @(IxDyn "N") @Double "x"))
  gotDynC <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg envDyn inpDyn qDyn)
  gotDynCU <- fmap (VS.! 0) (evalTensorCUDAIO cuCfg envDyn inpDyn qDyn)
  assertCloseD "invQuadForm IxDyn C" 1e-11 refD4 gotDynC
  assertCloseD "invQuadForm IxDyn CUDAIO" 1e-11 refD4 gotDynCU

testInvQuadFormADAndTapeSavings :: Assertion
testInvQuadFormADAndTapeSavings = do
  bCfg <- getBuildCfg
  -- 1) First-order Real JVP & VJP differentiating w.r.t. BOTH A (4x4) and x (4) simultaneously!
  let n = 4
      spd4 = mkRealSPD n :: VS.Vector Double
      x4 = VS.fromList [0.7, -1.1, 0.5, 0.85 :: Double]
      pack20 = spd4 VS.++ x4
      v20 = VS.generate 20 (\i -> sin (fromIntegral (i + 1) * 0.41) * 0.25 :: Double)

      unpackA :: Tab (IxFin 20) (Expr Double) -> Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double)
      unpackA p = forIx @(IxProd (IxFin 4) (IxFin 4)) (\(IxPair i j) -> p ! IxOrd (ixOrd i * 4 + ixOrd j))
      unpackX :: Tab (IxFin 20) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      unpackX p = forIx @(IxFin 4) (\i -> p ! IxOrd (16 + ixOrd i))

      iqfLoss uplo p =
        let q = invQuadFormWith uplo (unpackA p) (unpackX p)
         in sin q + 0.25 * q * q

  checkGradAndJVP bCfg "AD invQuadForm LowerTri (A, x)" 1e-5 (iqfLoss LowerTri) pack20 v20
  checkGradAndJVP bCfg "AD invQuadForm UpperTri (A, x)" 1e-5 (iqfLoss UpperTri) pack20 v20

  -- 2) Complex Wirtinger AD w.r.t. real parameters theta (18 for 3x3 HPD A + 6 for complex x = 24 params)
  let theta24 =
        VS.fromList
          [ 3.5, 0.2, -0.3,
            0.2, 5.2, 0.25,
            -0.3, 0.25, 7.8,
            0.0, 0.4, -0.25,
            -0.4, 0.0, 0.35,
            0.25, -0.35, 0.0,
            0.6, -0.9, 0.4,
            -0.3, 0.7, -0.5 :: Double
          ]
      v24 = VS.generate 24 (\i -> cos (fromIntegral (i + 1) * 0.53) * 0.2 :: Double)
      mkHermC24 :: Tab (IxFin 24) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr (Complex Double))
      mkHermC24 th =
        let m = forIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair i j) ->
              let k = ixOrd i * 3 + ixOrd j
               in mkComplexT (th ! IxOrd k) (th ! IxOrd (k + 9))
         in forIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair i j) ->
              0.5 * ((m ! IxPair i j) + conjT (m ! IxPair j i))
      mkVecC24 :: Tab (IxFin 24) (Expr Double) -> Tab (IxFin 3) (Expr (Complex Double))
      mkVecC24 th = forIx @(IxFin 3) (\i -> mkComplexT (th ! IxOrd (18 + ixOrd i)) (th ! IxOrd (21 + ixOrd i)))
      iqfCLoss uplo th =
        let q = invQuadFormWith uplo (mkHermC24 th) (mkVecC24 th)
         in log1pT q + 0.3 * q * q

  checkGradAndJVP bCfg "Wirtinger AD Complex invQuadForm LowerTri" 1e-5 (iqfCLoss LowerTri) theta24 v24
  checkGradAndJVP bCfg "Wirtinger AD Complex invQuadForm UpperTri" 1e-5 (iqfCLoss UpperTri) theta24 v24

  -- 3) Higher-Order AD: hvp == vhp == hvpRevOverRev == hessian * v == FD(grad)
  let vTab20 = tabFromList @(IxFin 20) (map lit (VS.toList v20))
  hvpFR <- runTensorC bCfg ilpCfg emptyDimEnv (\p -> hvp (iqfLoss LowerTri) p vTab20) pack20
  hvpRF <- runTensorIO classicCfg emptyDimEnv (\p -> vhp (iqfLoss LowerTri) p vTab20) pack20
  hvpRR <- runTensorIO classicCfg emptyDimEnv (\p -> hvpRevOverRev (iqfLoss LowerTri) p vTab20) pack20
  let eps2 = 1.0e-5
      pPlus = VS.zipWith (\a d -> a + eps2 * d) pack20 v20
      pMinus = VS.zipWith (\a d -> a - eps2 * d) pack20 v20
  gP <- runTensorIO classicCfg emptyDimEnv (grad (iqfLoss LowerTri)) pPlus
  gM <- runTensorIO classicCfg emptyDimEnv (grad (iqfLoss LowerTri)) pMinus
  let hvpFD = VS.zipWith (\p m -> (p - m) / (2 * eps2)) gP gM
  assertVecCloseD "2nd-order HVP invQuadForm vs FD" 1e-4 hvpFD hvpFR
  assertVecCloseD "2nd-order vhp == hvp invQuadForm" 1e-9 hvpFR hvpRF
  assertVecCloseD "2nd-order hvpRevOverRev == hvp invQuadForm" 1e-9 hvpFR hvpRR

  -- 4) Single-Pass Forward Laplacian (DOF) through invQuadForm (varying BOTH A(z) and x(z)!)
  let z0 = VS.fromList [0.35, -0.45, 0.25 :: Double]
      baseA3 = tabFromList @(IxProd (IxFin 3) (IxFin 3)) (map lit (VS.toList (mkRealSPD 3 :: VS.Vector Double)))
      mkAZ :: Tab (IxFin 3) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
      mkAZ z =
        forIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair i j) ->
          (baseA3 ! IxPair i j) + 0.15 * (z ! i) * (z ! j) + select (ixOrd i .== ixOrd j) (0.2 * exp (0.3 * (z ! i))) 0
      mkXZ :: Tab (IxFin 3) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      mkXZ z = forIx @(IxFin 3) (\i -> sin (z ! i) + 0.5 * (z ! i) * (z ! i) + 0.4)
  forM_ [LowerTri, UpperTri] $ \uplo -> do
    let fLap z = invQuadFormWith uplo (mkAZ z) (mkXZ z)
    lapDOF_IO <- fmap (VS.! 0) (runTensorIO classicCfg emptyDimEnv (\z -> forIx @IxUnit (\_ -> laplacian fLap z)) z0)
    lapDOF_C <- fmap (VS.! 0) (runTensorC bCfg ilpCfg emptyDimEnv (\z -> forIx @IxUnit (\_ -> laplacian fLap z)) z0)
    hMat <- runTensorIO classicCfg emptyDimEnv (hessian fLap) z0
    let trHess = sum [hMat VS.! (i * 3 + i) | i <- [0 .. 2]]
    assertCloseD ("Forward Laplacian DOF invQuadForm " <> show uplo <> " IO vs tr(H)") 1e-9 trHess lapDOF_IO
    assertCloseD ("Forward Laplacian DOF invQuadForm " <> show uplo <> " C vs tr(H)") 1e-9 trHess lapDOF_C

  -- 5) Quantitative O(1) Scalar Tape & Scratchpad Savings vs Naive Cholesky Composition!
  --    Sequential 4-step chain over a 16x16 SPD matrix A (2048 B/matrix):
  --      q_0 = x^T A^{-1} x
  --      q_k = x^T (A + (0.15*k + 0.02 * sin q_{k-1}) I)^{-1} x,  k = 1..3
  --    Because each step depends sequentially on q_{k-1}, all 4 forward steps must
  --    complete before backprop starts:
  --      * Naive Cholesky composition keeps all 4 Cholesky factors L_0..L_3
  --        (4 * 2048 B) + y_0..y_3 live across fwd->bwd AND allocates n x n
  --        matrix-matrix TRSM intermediates inside choleskyADRule!
  --      * Fused invQuadForm keeps ONLY the 4 scalars q_0..q_3 live across
  --        fwd->bwd and reuses a single transient Cholesky workspace!
  let nM = 16 :: Int
      spd16 = mkRealSPD nM :: VS.Vector Double
      x16Const = tabFromList @(IxFin 16) [lit (sin (fromIntegral (i + 1) * 0.23) + 0.2) | i <- [0 .. nM - 1]]
      eye16 :: Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      eye16 = eyeTab

      stepMat :: Int -> Expr Double -> Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      stepMat k qPrev a =
        let shift = lit (0.15 * fromIntegral k) + 0.02 * sin qPrev
         in forIx @(IxProd (IxFin 16) (IxFin 16)) (\ij -> (a ! ij) + shift * (eye16 ! ij))

      chainFused :: Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Expr Double
      chainFused a =
        let q0 = invQuadForm a x16Const
            q1 = invQuadForm (stepMat 1 q0 a) x16Const
            q2 = invQuadForm (stepMat 2 q1 a) x16Const
            q3 = invQuadForm (stepMat 3 q2 a) x16Const
         in q0 + q1 + q2 + q3

      chainNaive :: Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Expr Double
      chainNaive a =
        let evalN mat =
              let l = cholesky mat
                  y = solveLowerTri l x16Const
               in quadrance y
            q0 = evalN a
            q1 = evalN (stepMat 1 q0 a)
            q2 = evalN (stepMat 2 q1 a)
            q3 = evalN (stepMat 3 q2 a)
         in q0 + q1 + q2 + q3

      symA16 = inputTab @(IxProd (IxFin 16) (IxFin 16)) @Double "__iqf_a16"
      topoFused = topoNodeCount (buildNode (materialize (forIx @IxUnit (\_ -> chainFused symA16))))
      topoNaive = topoNodeCount (buildNode (materialize (forIx @IxUnit (\_ -> chainNaive symA16))))

      (valFusedE, gradFusedT) = valueAndGrad chainFused symA16
      (valNaiveE, gradNaiveT) = valueAndGrad chainNaive symA16
      planFused =
        optimizeMultiToClusterPlan
          defaultCPUILPConfig
          defaultPlanConfig
          emptyDimEnv
          [SomeRawNode (buildNode (materialize (forIx @IxUnit (\_ -> valFusedE)))), SomeRawNode (buildNode (materialize gradFusedT))]
      planNaive =
        optimizeMultiToClusterPlan
          defaultCPUILPConfig
          defaultPlanConfig
          emptyDimEnv
          [SomeRawNode (buildNode (materialize (forIx @IxUnit (\_ -> valNaiveE)))), SomeRawNode (buildNode (materialize gradNaiveT))]

  assertBool
    ("invQuadForm AD tape node count (" <> show topoFused <> ") should be strictly smaller than naive Cholesky (" <> show topoNaive <> ")")
    (topoFused < topoNaive)
  assertBool
    ( "invQuadForm joint valueAndGrad scratchpad ("
        <> show (cpScratchBytes planFused)
        <> " B) should be strictly smaller than naive Cholesky ("
        <> show (cpScratchBytes planNaive)
        <> " B)"
    )
    (cpScratchBytes planFused < cpScratchBytes planNaive)

  -- Numerical parity between fused invQuadForm and naive Cholesky composition on C ILP!
  (vFusedC, gFusedC) <- runValueAndGradC bCfg ilpCfg emptyDimEnv chainFused spd16
  (vNaiveC, gNaiveC) <- runValueAndGradC bCfg ilpCfg emptyDimEnv chainNaive spd16
  assertCloseD "sequential chain invQuadForm value == naive" 1e-11 vNaiveC vFusedC
  assertVecCloseD "sequential chain invQuadForm grad == naive" 1e-10 gNaiveC gFusedC

--------------------------------------------------------------------------------
-- 9. Atomic Solves (`choleskySolve*`, `solveLinear*`) & Broader Inverse Forms
--    (`invBilinearForm`, `invQuadFormMat`, `traceInvQuadForm`, `logdetSPD`,
--    `logdetAndInvQuadForm`): All Backends, Real/Complex AD, HVP, DOF & Tape
--------------------------------------------------------------------------------

testAtomicSolvesAndInverseFormsBackends :: Assertion
testAtomicSolvesAndInverseFormsBackends = do
  bCfg <- getBuildCfg
  let n4 = 4
      k3 = 3
      aSPD = mkRealSPD n4 :: VS.Vector Double
      aHPD = mkComplexHPD n4 :: VS.Vector (Complex Double)
      aGen = mkRealGeneral n4 :: VS.Vector Double
      aCGen = mkComplexGeneral n4 :: VS.Vector (Complex Double)
      x4 = VS.fromList [0.7, -1.2, 0.45, 0.9 :: Double]
      y4 = VS.fromList [-0.5, 0.85, 1.1, -0.35 :: Double]
      xC4 = VS.fromList [0.7 :+ (-0.2), (-1.1) :+ 0.5, 0.4 :+ 0.8, (-0.3) :+ (-0.6) :: Complex Double]
      yC4 = VS.fromList [(-0.4) :+ 0.6, 0.9 :+ (-0.3), (-0.2) :+ (-0.7), 0.5 :+ 0.4 :: Complex Double]
      bMatR = VS.generate (n4 * k3) (\i -> sin (fromIntegral (i + 1) * 0.47) * 1.1 :: Double)
      bMatC = VS.generate (n4 * k3) (\i -> sin (fromIntegral (i + 1) * 0.47) :+ cos (fromIntegral (i + 1) * 0.31) :: Complex Double)

      inpSPD =
        bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "A" aSPD $
          bindHostInput @(IxProd (IxFin 4) (IxFin 3)) "B" bMatR $
            bindHostInput @(IxFin 4) "x" x4 emptyHostInputs
      inpHPD =
        bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "A" aHPD $
          bindHostInput @(IxProd (IxFin 4) (IxFin 3)) "B" bMatC $
            bindHostInput @(IxFin 4) "x" xC4 emptyHostInputs
      inpGen =
        bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "A" aGen $
          bindHostInput @(IxProd (IxFin 4) (IxFin 3)) "B" bMatR $
            bindHostInput @(IxFin 4) "x" x4 $
              bindHostInput @(IxFin 4) "y" y4 emptyHostInputs
      inpCGen =
        bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "A" aCGen $
          bindHostInput @(IxProd (IxFin 4) (IxFin 3)) "B" bMatC $
            bindHostInput @(IxFin 4) "x" xC4 $
              bindHostInput @(IxFin 4) "y" yC4 emptyHostInputs

      aDT = inputTab @(IxProd (IxFin 4) (IxFin 4)) @Double "A"
      bDT = inputTab @(IxProd (IxFin 4) (IxFin 3)) @Double "B"
      xDT = inputTab @(IxFin 4) @Double "x"
      yDT = inputTab @(IxFin 4) @Double "y"

      aCT = inputTab @(IxProd (IxFin 4) (IxFin 4)) @(Complex Double) "A"
      bCT = inputTab @(IxProd (IxFin 4) (IxFin 3)) @(Complex Double) "B"
      xCT = inputTab @(IxFin 4) @(Complex Double) "x"
      yCT = inputTab @(IxFin 4) @(Complex Double) "y"

      -- Reference computations via explicit factorizations
      refCholMatD =
        let l = cholesky aDT
         in solveTriangularLeft LowerTri ConjTrans NonUnitDiag l (solveTriangularLeft LowerTri NoTrans NonUnitDiag l bDT)
      refCholMatC =
        let l = cholesky aCT
         in solveTriangularLeft LowerTri ConjTrans NonUnitDiag l (solveTriangularLeft LowerTri NoTrans NonUnitDiag l bCT)
      refGenMatD =
        let (luP, perm) = luFactor aDT
         in luSolveMat luP perm bDT
      refGenMatC =
        let (luP, perm) = luFactor aCT
         in luSolveMat luP perm bCT
      refBilinD = forIx @IxUnit (\_ -> let (luP, perm) = luFactor aDT in dot xDT (luSolve luP perm yDT))
      refBilinC = forIx @IxUnit (\_ -> let (luP, perm) = luFactor aCT in vdot xCT (luSolve luP perm yCT))
      refQMatD = matmul (forIx @(IxProd (IxFin 3) (IxFin 4)) (\(IxPair j i) -> bDT ! IxPair i j)) refCholMatD
      refQMatC = matmul (forIx @(IxProd (IxFin 3) (IxFin 4)) (\(IxPair j i) -> conjT (bCT ! IxPair i j))) refCholMatC
      refTrQD = forIx @IxUnit (\_ -> trace refQMatD)
      refTrQC = forIx @IxUnit (\_ -> realPartT (trace refQMatC))
      refLogDetD = forIx @IxUnit (\_ -> let l = cholesky aDT in 2 * sumIx @(IxFin 4) (\i -> log (l ! IxPair i i)))
      refLogDetC = forIx @IxUnit (\_ -> let l = cholesky aCT in 2 * sumIx @(IxFin 4) (\i -> log (realPartT (l ! IxPair i i))))
      refIQFD = forIx @IxUnit (\_ -> invQuadForm aDT xDT)
      refIQFC = forIx @IxUnit (\_ -> invQuadForm aCT xCT)

  refCM_D <- evalTensorIO classicCfg emptyDimEnv inpSPD refCholMatD
  refCM_C <- evalTensorIO classicCfg emptyDimEnv inpHPD refCholMatC
  refGM_D <- evalTensorIO classicCfg emptyDimEnv inpGen refGenMatD
  refGM_C <- evalTensorIO classicCfg emptyDimEnv inpCGen refGenMatC
  refBi_D <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpGen refBilinD)
  refBi_C <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpCGen refBilinC)
  refQM_D <- evalTensorIO classicCfg emptyDimEnv inpSPD refQMatD
  refQM_C <- evalTensorIO classicCfg emptyDimEnv inpHPD refQMatC
  refTQ_D <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpSPD refTrQD)
  refTQ_C <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpHPD refTrQC)
  refLD_D <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpSPD refLogDetD)
  refLD_C <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpHPD refLogDetC)
  refQ_D <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpSPD refIQFD)
  refQ_C <- fmap (VS.! 0) (evalTensorIO classicCfg emptyDimEnv inpHPD refIQFC)

  let checkAllBackendsD ::
        forall sh.
        (IxSet sh) =>
        String ->
        HostInputMap ->
        VS.Vector Double ->
        Tab sh (Expr Double) ->
        Assertion
      checkAllBackendsD lbl inp expected tab = do
        vIO <- evalTensorIO classicCfg emptyDimEnv inp tab
        vC <- evalTensorC bCfg ilpCfg emptyDimEnv inp tab
        vPort <- evalTensorCPortable bCfg classicCfg emptyDimEnv inp tab
        vCU <- evalTensorCUDAIO cuCfg emptyDimEnv inp tab
        (eDF, _) <- evalTensorCUDADejaFu cuCfg emptyDimEnv inp tab
        vDF <- either (\c -> assertFailure (lbl <> " CUDADejaFu failed: " <> show c)) pure eDF
        assertVecCloseD (lbl <> " IO") 1e-10 expected vIO
        assertVecCloseD (lbl <> " C ILP") 1e-10 expected vC
        assertVecCloseD (lbl <> " Portable") 1e-10 expected vPort
        assertVecCloseD (lbl <> " CUDAIO") 1e-10 expected vCU
        assertVecCloseD (lbl <> " CUDADejaFu") 1e-10 expected vDF

      checkAllBackendsC ::
        forall sh.
        (IxSet sh) =>
        String ->
        HostInputMap ->
        VS.Vector (Complex Double) ->
        Tab sh (Expr (Complex Double)) ->
        Assertion
      checkAllBackendsC lbl inp expected tab = do
        vIO <- evalTensorIO classicCfg emptyDimEnv inp tab
        vC <- evalTensorC bCfg ilpCfg emptyDimEnv inp tab
        vPort <- evalTensorCPortable bCfg classicCfg emptyDimEnv inp tab
        vCU <- evalTensorCUDAIO cuCfg emptyDimEnv inp tab
        (eDF, _) <- evalTensorCUDADejaFu cuCfg emptyDimEnv inp tab
        vDF <- either (\c -> assertFailure (lbl <> " CUDADejaFu failed: " <> show c)) pure eDF
        assertVecCloseCD (lbl <> " IO") 1e-10 expected vIO
        assertVecCloseCD (lbl <> " C ILP") 1e-10 expected vC
        assertVecCloseCD (lbl <> " Portable") 1e-10 expected vPort
        assertVecCloseCD (lbl <> " CUDAIO") 1e-10 expected vCU
        assertVecCloseCD (lbl <> " CUDADejaFu") 1e-10 expected vDF

  -- SPD / HPD family across LowerTri & UpperTri, Real & Complex, 5 backends + CUDADejaFu
  forM_ [LowerTri, UpperTri] $ \uplo -> do
    checkAllBackendsD ("choleskySolveMat Real " <> show uplo) inpSPD refCM_D (choleskySolveMatWith uplo aDT bDT)
    checkAllBackendsC ("choleskySolveMat Complex " <> show uplo) inpHPD refCM_C (choleskySolveMatWith uplo aCT bCT)
    checkAllBackendsD ("invQuadFormMat Real " <> show uplo) inpSPD refQM_D (invQuadFormMatWith uplo aDT bDT)
    checkAllBackendsC ("invQuadFormMat Complex " <> show uplo) inpHPD refQM_C (invQuadFormMatWith uplo aCT bCT)
    checkAllBackendsD ("traceInvQuadForm Real " <> show uplo) inpSPD (VS.singleton refTQ_D) (forIx @IxUnit (\_ -> traceInvQuadFormWith uplo aDT bDT))
    checkAllBackendsD ("traceInvQuadForm Complex " <> show uplo) inpHPD (VS.singleton refTQ_C) (forIx @IxUnit (\_ -> traceInvQuadFormWith uplo aCT bCT))
    checkAllBackendsD ("logdetSPD Real " <> show uplo) inpSPD (VS.singleton refLD_D) (forIx @IxUnit (\_ -> logdetSPDWith uplo aDT))
    checkAllBackendsD ("logdetSPD Complex " <> show uplo) inpHPD (VS.singleton refLD_C) (forIx @IxUnit (\_ -> logdetSPDWith uplo aCT))
    let (ldD, qD) = logdetAndInvQuadFormWith uplo aDT xDT
        (ldC, qC) = logdetAndInvQuadFormWith uplo aCT xCT
    checkAllBackendsD ("logdetAndInvQuadForm Real " <> show uplo) inpSPD (VS.fromList [refLD_D, refQ_D]) (tabFromList @(IxFin 2) [ldD, qD])
    checkAllBackendsD ("logdetAndInvQuadForm Complex " <> show uplo) inpHPD (VS.fromList [refLD_C, refQ_C]) (tabFromList @(IxFin 2) [ldC, qC])

  -- General (non-symmetric) LU family across Real & Complex, 5 backends + CUDADejaFu
  checkAllBackendsD "solveLinearMat Real" inpGen refGM_D (solveLinearMat aDT bDT)
  checkAllBackendsC "solveLinearMat Complex" inpCGen refGM_C (solveLinearMat aCT bCT)
  checkAllBackendsD "invBilinearForm Real" inpGen (VS.singleton refBi_D) (forIx @IxUnit (\_ -> invBilinearForm aDT xDT yDT))
  checkAllBackendsC "invBilinearForm Complex" inpCGen (VS.singleton refBi_C) (forIx @IxUnit (\_ -> invBilinearForm aCT xCT yCT))

  -- Dynamic IxDyn + blocked n=48 smoke checks on C ILP & CUDAIO
  let dEnv = bindDim "N" 4 (bindDim "K" 3 emptyDimEnv)
      aDyn = inputTab @(IxProd (IxDyn "N") (IxDyn "N")) @Double "A"
      bDyn = inputTab @(IxProd (IxDyn "N") (IxDyn "K")) @Double "B"
      xDyn = inputTab @(IxDyn "N") @Double "x"
      yDyn = inputTab @(IxDyn "N") @Double "y"
  dynPosvC <- evalTensorC bCfg ilpCfg dEnv inpSPD (choleskySolveMat aDyn bDyn)
  dynGesvC <- evalTensorC bCfg ilpCfg dEnv inpGen (solveLinearMat aDyn bDyn)
  dynBiC <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg dEnv inpGen (forIx @IxUnit (\_ -> invBilinearForm aDyn xDyn yDyn)))
  dynQmC <- evalTensorC bCfg ilpCfg dEnv inpSPD (invQuadFormMat aDyn bDyn)
  dynLdC <- fmap (VS.! 0) (evalTensorC bCfg ilpCfg dEnv inpSPD (forIx @IxUnit (\_ -> logdetSPD aDyn)))
  assertVecCloseD "choleskySolveMat IxDyn C" 1e-10 refCM_D dynPosvC
  assertVecCloseD "solveLinearMat IxDyn C" 1e-10 refGM_D dynGesvC
  assertCloseD "invBilinearForm IxDyn C" 1e-10 refBi_D dynBiC
  assertVecCloseD "invQuadFormMat IxDyn C" 1e-10 refQM_D dynQmC
  assertCloseD "logdetSPD IxDyn C" 1e-10 refLD_D dynLdC

  -- Blocked n=48 check on C ILP (tests blocked POTRF/GETRF + TRSM + GEMM path!)
  let n48 = 48
      a48 = mkRealSPD n48 :: VS.Vector Double
      b48 = VS.generate (n48 * 3) (\i -> sin (fromIntegral (i + 1) * 0.29) :: Double)
      inp48 =
        bindHostInput @(IxProd (IxFin 48) (IxFin 48)) "A" a48 $
          bindHostInput @(IxProd (IxFin 48) (IxFin 3)) "B" b48 emptyHostInputs
      a48T = inputTab @(IxProd (IxFin 48) (IxFin 48)) @Double "A"
      b48T = inputTab @(IxProd (IxFin 48) (IxFin 3)) @Double "B"
  x48Posv <- evalTensorC bCfg ilpCfg emptyDimEnv inp48 (choleskySolveMat a48T b48T)
  x48Gesv <- evalTensorC bCfg ilpCfg emptyDimEnv inp48 (solveLinearMat a48T b48T)
  assertVecCloseD "blocked 48x3 choleskySolveMat == solveLinearMat" 1e-9 x48Posv x48Gesv

testAtomicSolvesAndInverseFormsADAndTape :: Assertion
testAtomicSolvesAndInverseFormsADAndTape = do
  bCfg <- getBuildCfg
  -- 1) Real 1st-order JVP & VJP w.r.t. BOTH matrix and vector/RHS inputs
  let spd3 = mkRealSPD 3 :: VS.Vector Double
      gen3 = mkRealGeneral 3 :: VS.Vector Double
      x3 = VS.fromList [0.7, -1.1, 0.5 :: Double]
      y3 = VS.fromList [-0.4, 0.9, 0.6 :: Double]
      b3x2 = VS.fromList [0.6, -0.5, 0.8, 0.4, -0.7, 0.9 :: Double]
      packSPD12 = spd3 VS.++ x3
      v12 = VS.generate 12 (\i -> sin (fromIntegral (i + 1) * 0.43) * 0.2 :: Double)
      packSPD15 = spd3 VS.++ b3x2
      v15 = VS.generate 15 (\i -> cos (fromIntegral (i + 1) * 0.37) * 0.2 :: Double)
      packGen15 = gen3 VS.++ x3 VS.++ y3
      vG15 = VS.generate 15 (\i -> sin (fromIntegral (i + 1) * 0.51) * 0.2 :: Double)

      unA3_12 :: Tab (IxFin 12) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
      unA3_12 p = forIx @(IxProd (IxFin 3) (IxFin 3)) (\(IxPair i j) -> p ! IxOrd (ixOrd i * 3 + ixOrd j))
      unA3_15 :: Tab (IxFin 15) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
      unA3_15 p = forIx @(IxProd (IxFin 3) (IxFin 3)) (\(IxPair i j) -> p ! IxOrd (ixOrd i * 3 + ixOrd j))
      unV3_12 :: Int -> Tab (IxFin 12) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      unV3_12 off p = forIx @(IxFin 3) (\i -> p ! IxOrd (lit (fromIntegral off) + ixOrd i))
      unV3_15 :: Int -> Tab (IxFin 15) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      unV3_15 off p = forIx @(IxFin 3) (\i -> p ! IxOrd (lit (fromIntegral off) + ixOrd i))
      unB3x2 :: Tab (IxFin 15) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 2)) (Expr Double)
      unB3x2 p = forIx @(IxProd (IxFin 3) (IxFin 2)) (\(IxPair i j) -> p ! IxOrd (9 + ixOrd i * 2 + ixOrd j))

      w2x2 = tabFromList @(IxProd (IxFin 2) (IxFin 2)) [lit 1.2, lit (-0.4), lit 0.7, lit 1.5]
      w3x2 = tabFromList @(IxProd (IxFin 3) (IxFin 2)) [lit 0.8, lit (-0.5), lit 1.1, lit 0.3, lit (-0.6), lit 0.9]

  forM_ [LowerTri, UpperTri] $ \uplo -> do
    checkGradAndJVP
      bCfg
      ("AD choleskySolveWith " <> show uplo)
      1e-5
      (\p -> let v = choleskySolveWith uplo (unA3_12 p) (unV3_12 9 p) in sumIx @(IxFin 3) (\i -> (castT (ixOrd i) + 1.0) * (v ! i) * (v ! i)))
      packSPD12
      v12
    checkGradAndJVP
      bCfg
      ("AD choleskySolveMatWith " <> show uplo)
      1e-5
      (\p -> let x = choleskySolveMatWith uplo (unA3_15 p) (unB3x2 p) in sumIx @(IxProd (IxFin 3) (IxFin 2)) (\ij -> (w3x2 ! ij) * (x ! ij)))
      packSPD15
      v15
    checkGradAndJVP
      bCfg
      ("AD invQuadFormMatWith " <> show uplo)
      1e-5
      (\p -> let q = invQuadFormMatWith uplo (unA3_15 p) (unB3x2 p) in sumIx @(IxProd (IxFin 2) (IxFin 2)) (\ij -> (w2x2 ! ij) * (q ! ij)))
      packSPD15
      v15
    checkGradAndJVP
      bCfg
      ("AD traceInvQuadFormWith " <> show uplo)
      1e-5
      (\p -> let tq = traceInvQuadFormWith uplo (unA3_15 p) (unB3x2 p) in sin tq + 0.2 * tq * tq)
      packSPD15
      v15
    checkGradAndJVP
      bCfg
      ("AD logdetSPDWith " <> show uplo)
      1e-5
      (\p -> let ld = logdetSPDWith uplo (unA3_12 p) in ld + 0.3 * ld * ld)
      packSPD12
      v12
    checkGradAndJVP
      bCfg
      ("AD logdetAndInvQuadFormWith both " <> show uplo)
      1e-5
      (\p -> let (ld, q) = logdetAndInvQuadFormWith uplo (unA3_12 p) (unV3_12 9 p) in 0.5 * (ld + q) + 0.1 * ld * q)
      packSPD12
      v12
    -- Quad-only fast path (barLogDet == 0 skips A^{-1}!)
    checkGradAndJVP
      bCfg
      ("AD logdetAndInvQuadFormWith quad-only " <> show uplo)
      1e-5
      (\p -> let (_, q) = logdetAndInvQuadFormWith uplo (unA3_12 p) (unV3_12 9 p) in sin q + 0.25 * q * q)
      packSPD12
      v12

  checkGradAndJVP
    bCfg
    "AD solveLinearMat (general)"
    1e-5
    (\p -> let x = solveLinearMat (unA3_15 p) (unB3x2 p) in sumIx @(IxProd (IxFin 3) (IxFin 2)) (\ij -> (w3x2 ! ij) * (x ! ij)))
    (gen3 VS.++ b3x2)
    v15
  checkGradAndJVP
    bCfg
    "AD invBilinearForm (general)"
    1e-5
    (\p -> let b = invBilinearForm (unA3_15 p) (unV3_15 9 p) (unV3_15 12 p) in sin b + 0.3 * b * b)
    packGen15
    vG15

  -- 2) Complex Wirtinger AD for all new/refactored primitives!
  let theta30 =
        VS.fromList
          ( [ 3.5, 0.2, -0.3,
              0.2, 5.2, 0.25,
              -0.3, 0.25, 7.8,
              0.0, 0.4, -0.25,
              -0.4, 0.0, 0.35,
              0.25, -0.35, 0.0
            ]
              <> [0.6, -0.9, 0.4, -0.3, 0.7, -0.5]
              <> [-0.5, 0.8, -0.2, 0.4, -0.6, 0.3 :: Double]
          )
      v30 = VS.generate 30 (\i -> cos (fromIntegral (i + 1) * 0.49) * 0.18 :: Double)
      mkHermC30 :: Tab (IxFin 30) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr (Complex Double))
      mkHermC30 th =
        let m = forIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair i j) ->
              let k = ixOrd i * 3 + ixOrd j
               in mkComplexT (th ! IxOrd k) (th ! IxOrd (k + 9))
         in forIx @(IxProd (IxFin 3) (IxFin 3)) (\(IxPair i j) -> 0.5 * ((m ! IxPair i j) + conjT (m ! IxPair j i)))
      mkGenC30 :: Tab (IxFin 30) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 3)) (Expr (Complex Double))
      mkGenC30 th =
        forIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair i j) ->
          let k = ixOrd i * 3 + ixOrd j
           in mkComplexT ((th ! IxOrd k) + select (ixOrd i .== ixOrd j) 1.5 (0.25 * castT (ixOrd i))) (th ! IxOrd (k + 9) + 0.1 * castT (ixOrd j))
      mkVecC30 :: Int -> Tab (IxFin 30) (Expr Double) -> Tab (IxFin 3) (Expr (Complex Double))
      mkVecC30 off th = forIx @(IxFin 3) (\i -> mkComplexT (th ! IxOrd (lit (fromIntegral off) + ixOrd i)) (th ! IxOrd (lit (fromIntegral (off + 3)) + ixOrd i)))
      mkMatC30 :: Tab (IxFin 30) (Expr Double) -> Tab (IxProd (IxFin 3) (IxFin 2)) (Expr (Complex Double))
      mkMatC30 th =
        forIx @(IxProd (IxFin 3) (IxFin 2)) $ \(IxPair i j) ->
          let v0 = mkVecC30 18 th ! i
              v1 = mkVecC30 24 th ! i
           in select (ixOrd j .== 0) v0 v1

  checkGradAndJVP
    bCfg
    "Wirtinger AD Complex choleskySolveMat"
    1e-5
    (\th -> let x = choleskySolveMat (mkHermC30 th) (mkMatC30 th) in sumIx @(IxProd (IxFin 3) (IxFin 2)) (\ij -> magSqT (x ! ij)))
    theta30
    v30
  checkGradAndJVP
    bCfg
    "Wirtinger AD Complex invBilinearForm"
    1e-5
    (\th -> let b = invBilinearForm (mkGenC30 th) (mkVecC30 18 th) (mkVecC30 24 th) in realPartT b + 0.4 * magSqT b)
    theta30
    v30
  checkGradAndJVP
    bCfg
    "Wirtinger AD Complex invQuadFormMat"
    1e-5
    (\th -> let q = invQuadFormMat (mkHermC30 th) (mkMatC30 th) in sumIx @(IxProd (IxFin 2) (IxFin 2)) (\ij -> realPartT (q ! ij) + 0.2 * magSqT (q ! ij)))
    theta30
    v30
  checkGradAndJVP
    bCfg
    "Wirtinger AD Complex traceInvQuadForm"
    1e-5
    (\th -> let tq = traceInvQuadForm (mkHermC30 th) (mkMatC30 th) in log1pT tq + 0.2 * tq * tq)
    theta30
    v30
  checkGradAndJVP
    bCfg
    "Wirtinger AD Complex logdetSPD"
    1e-5
    (\th -> let ld = logdetSPD (mkHermC30 th) in ld + 0.2 * ld * ld)
    theta30
    v30
  checkGradAndJVP
    bCfg
    "Wirtinger AD Complex logdetAndInvQuadForm"
    1e-5
    (\th -> let (ld, q) = logdetAndInvQuadForm (mkHermC30 th) (mkVecC30 18 th) in 0.5 * (ld + q) + 0.1 * ld * q)
    theta30
    v30

  -- 3) 2nd-order HVP (hvp == vhp == hvpRevOverRev == FD) & 2nd-order Forward Laplacian DOF (== tr(H))!
  let z0 = VS.fromList [0.35, -0.45, 0.25 :: Double]
      vz0 = VS.fromList [0.5, -0.3, 0.7 :: Double]
      vzTab = tabFromList @(IxFin 3) (map lit (VS.toList vz0))
      baseSPD3 = tabFromList @(IxProd (IxFin 3) (IxFin 3)) (map lit (VS.toList spd3))
      baseGen3 = tabFromList @(IxProd (IxFin 3) (IxFin 3)) (map lit (VS.toList gen3))
      mkASPD z =
        forIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair i j) ->
          (baseSPD3 ! IxPair i j) + 0.15 * (z ! i) * (z ! j) + select (ixOrd i .== ixOrd j) (0.2 * exp (0.3 * (z ! i))) 0
      mkAGen z =
        forIx @(IxProd (IxFin 3) (IxFin 3)) $ \(IxPair i j) ->
          (baseGen3 ! IxPair i j) + 0.18 * (z ! i) * cos (z ! j) + select (ixOrd i .== ixOrd j) (0.25 * (z ! i) * (z ! i)) 0
      mkXZ z = forIx @(IxFin 3) (\i -> sin (z ! i) + 0.5 * (z ! i) * (z ! i) + 0.4)
      mkYZ z = forIx @(IxFin 3) (\i -> cos (z ! i) - 0.3 * (z ! i) + 0.2)
      mkBZ z =
        forIx @(IxProd (IxFin 3) (IxFin 2)) $ \(IxPair i j) ->
          select (ixOrd j .== 0) (mkXZ z ! i) (mkYZ z ! i)

      checkHVPAndDOF :: String -> (Tab (IxFin 3) (Expr Double) -> Expr Double) -> Assertion
      checkHVPAndDOF lbl fn = do
        hvpFR <- runTensorIO classicCfg emptyDimEnv (\z -> hvp fn z vzTab) z0
        hvpRF <- runTensorIO classicCfg emptyDimEnv (\z -> vhp fn z vzTab) z0
        hvpRR <- runTensorIO classicCfg emptyDimEnv (\z -> hvpRevOverRev fn z vzTab) z0
        let eps2 = 1.0e-5
            zP = VS.zipWith (\a d -> a + eps2 * d) z0 vz0
            zM = VS.zipWith (\a d -> a - eps2 * d) z0 vz0
        gP <- runTensorIO classicCfg emptyDimEnv (grad fn) zP
        gM <- runTensorIO classicCfg emptyDimEnv (grad fn) zM
        let hvpFD = VS.zipWith (\p m -> (p - m) / (2 * eps2)) gP gM
        assertVecCloseD (lbl <> " 2nd-order hvp vs FD") 1e-4 hvpFD hvpFR
        assertVecCloseD (lbl <> " 2nd-order vhp == hvp") 1e-9 hvpFR hvpRF
        assertVecCloseD (lbl <> " 2nd-order hvpRevOverRev == hvp") 1e-9 hvpFR hvpRR
        hMat <- runTensorIO classicCfg emptyDimEnv (hessian fn) z0
        let trHess = sum [hMat VS.! (i * 3 + i) | i <- [0 .. 2]]
        lapIO <- fmap (VS.! 0) (runTensorIO classicCfg emptyDimEnv (\z -> forIx @IxUnit (\_ -> laplacian fn z)) z0)
        lapC <- fmap (VS.! 0) (runTensorC bCfg ilpCfg emptyDimEnv (\z -> forIx @IxUnit (\_ -> laplacian fn z)) z0)
        assertCloseD (lbl <> " Forward Laplacian DOF IO vs tr(H)") 1e-9 trHess lapIO
        assertCloseD (lbl <> " Forward Laplacian DOF C vs tr(H)") 1e-9 trHess lapC

  checkHVPAndDOF "choleskySolve" (\z -> let v = choleskySolve (mkASPD z) (mkXZ z) in sumIx @(IxFin 3) (\i -> (castT (ixOrd i) + 1.0) * (v ! i) * (v ! i)))
  checkHVPAndDOF "solveLinear" (\z -> let v = solveLinear (mkAGen z) (mkXZ z) in sumIx @(IxFin 3) (\i -> (castT (ixOrd i) + 1.0) * (v ! i) * (v ! i)))
  checkHVPAndDOF "invBilinearForm" (\z -> invBilinearForm (mkAGen z) (mkXZ z) (mkYZ z))
  checkHVPAndDOF "invQuadFormMat" (\z -> let q = invQuadFormMat (mkASPD z) (mkBZ z) in sumIx @(IxProd (IxFin 2) (IxFin 2)) (\ij -> (w2x2 ! ij) * (q ! ij)))
  checkHVPAndDOF "traceInvQuadForm" (\z -> traceInvQuadForm (mkASPD z) (mkBZ z))
  checkHVPAndDOF "logdetSPD" (\z -> logdetSPD (mkASPD z))
  checkHVPAndDOF "logdetAndInvQuadForm" (\z -> let (ld, q) = logdetAndInvQuadForm (mkASPD z) (mkXZ z) in 0.5 * (ld + q))

  -- 4) Quantitative tape & scratchpad savings vs naive factorization composition on 16x16 chains!
  let nM = 16 :: Int
      x16Const = tabFromList @(IxFin 16) [lit (sin (fromIntegral (i + 1) * 0.23) + 0.2) | i <- [0 .. nM - 1]]
      y16Const = tabFromList @(IxFin 16) [lit (cos (fromIntegral (i + 1) * 0.31) - 0.1) | i <- [0 .. nM - 1]]
      eye16 :: Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      eye16 = eyeTab
      stepMat :: Int -> Expr Double -> Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double)
      stepMat k qPrev a =
        let shift = lit (0.15 * fromIntegral k) + 0.02 * sin qPrev
         in forIx @(IxProd (IxFin 16) (IxFin 16)) (\ij -> (a ! ij) + shift * (eye16 ! ij))
      symA16 = inputTab @(IxProd (IxFin 16) (IxFin 16)) @Double "__gen_a16"

      checkTapeAndScratch ::
        String ->
        Bool ->
        (Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Expr Double) ->
        (Tab (IxProd (IxFin 16) (IxFin 16)) (Expr Double) -> Expr Double) ->
        Assertion
      checkTapeAndScratch lbl strictTopo fusedFn naiveFn = do
        let topoF = topoNodeCount (buildNode (materialize (forIx @IxUnit (\_ -> fusedFn symA16))))
            topoN = topoNodeCount (buildNode (materialize (forIx @IxUnit (\_ -> naiveFn symA16))))
            (vF, gF) = valueAndGrad fusedFn symA16
            (vN, gN) = valueAndGrad naiveFn symA16
            pF =
              optimizeMultiToClusterPlan
                defaultCPUILPConfig
                defaultPlanConfig
                emptyDimEnv
                [SomeRawNode (buildNode (materialize (forIx @IxUnit (\_ -> vF)))), SomeRawNode (buildNode (materialize gF))]
            pN =
              optimizeMultiToClusterPlan
                defaultCPUILPConfig
                defaultPlanConfig
                emptyDimEnv
                [SomeRawNode (buildNode (materialize (forIx @IxUnit (\_ -> vN)))), SomeRawNode (buildNode (materialize gN))]
        assertBool
          (lbl <> " AD tape node count (" <> show topoF <> ") vs naive (" <> show topoN <> ")")
          (if strictTopo then topoF < topoN else topoF <= topoN)
        assertBool
          (lbl <> " joint valueAndGrad scratchpad (" <> show (cpScratchBytes pF) <> " B) < naive (" <> show (cpScratchBytes pN) <> " B)")
          (cpScratchBytes pF < cpScratchBytes pN)

      mkChain stepE a =
        let q0 = stepE a
            q1 = stepE (stepMat 1 q0 a)
            q2 = stepE (stepMat 2 q1 a)
            q3 = stepE (stepMat 3 q2 a)
         in q0 + q1 + q2 + q3

      b16x2Const :: Tab (IxProd (IxFin 16) (IxFin 2)) (Expr Double)
      b16x2Const =
        forIx @(IxProd (IxFin 16) (IxFin 2)) $ \(IxPair i j) ->
          select (ixOrd j .== 0) (x16Const ! i) (y16Const ! i)

  checkTapeAndScratch
    "choleskySolve"
    True
    (mkChain (\m -> dot x16Const (choleskySolve m x16Const)))
    (mkChain (\m -> let l = cholesky m; y = solveLowerTri l x16Const; v = solveTriangularVec LowerTri ConjTrans NonUnitDiag l y in dot x16Const v))
  checkTapeAndScratch
    "invBilinearForm"
    True
    (mkChain (\m -> invBilinearForm m x16Const y16Const))
    (mkChain (\m -> let (luP, perm) = luFactor m in dot x16Const (luSolve luP perm y16Const)))
  checkTapeAndScratch
    "traceInvQuadForm"
    True
    (mkChain (\m -> traceInvQuadForm m b16x2Const))
    (mkChain (\m -> let l = cholesky m; y = solveTriangularLeft LowerTri NoTrans NonUnitDiag l b16x2Const in sumIx @(IxProd (IxFin 16) (IxFin 2)) (\ij -> (y ! ij) * (y ! ij))))
  checkTapeAndScratch
    "logdetSPD"
    False
    (mkChain logdetSPD)
    (mkChain (\m -> let l = cholesky m in 2 * sumIx @(IxFin 16) (\i -> log (l ! IxPair i i))))
  checkTapeAndScratch
    "logdetAndInvQuadForm"
    True
    (mkChain (\m -> let (ld, q) = logdetAndInvQuadForm m x16Const in ld + q))
    (mkChain (\m -> let l = cholesky m; y = solveLowerTri l x16Const in 2 * sumIx @(IxFin 16) (\i -> log (l ! IxPair i i)) + quadrance y))

--------------------------------------------------------------------------------
-- Test Tree
--------------------------------------------------------------------------------

test_tensor_linalg :: TestTree
test_tensor_linalg =
  testGroup
    "Janus.Tensor.Linalg (BLIS/LAPACK Kernels, Multi-Output KernelPrim, Complex & AD)"
    [ testCase "Multi-output heterogeneous NKernelPrim (single call, partial projection, CPU+CUDA+DejaFu)" testMultiOutputKernelPrim,
      testCase "BLIS Level-1/2/3 contractions (dot, vdot, trace, matmul, matvec, vecmat) Real & Complex" testBLISContractions,
      testCase "Triangular linear solve (TRSM/TRSV): all 12 real & complex flag combinations" testTrsmAllModes,
      testCase "Triangular linear solve (TRSM): blocked 65x33, dynamic IxDyn, CUDADejaFu" testTrsmBlockedAndDyn,
      testCase "Cholesky (POTRF): Lower/Upper, Real/Complex, Float/Double, blocked 65, IxDyn, CUDADejaFu" testCholeskyAllTypesAndBackends,
      testCase "LU with partial pivoting (GETRF): Real/Complex, Float/Double, blocked 65, IxDyn, CUDADejaFu" testLUAllTypesAndBackends,
      testCase "Symmetric/Hermitian eigensolver (eigh/eigvalsh): Real/Complex, blocked 48, degenerate, IxDyn, CUDADejaFu" testEighAllTypesAndBackends,
      testCase "Analytic JVP, VJP & 2nd-order HVP AD for TRSM, Cholesky, LU, eigh/eigvalsh (Real)" testRealLinalgAD,
      testCase "Analytic Complex Wirtinger JVP & VJP AD for TRSM, Cholesky, LU, eigh/eigvalsh" testComplexWirtingerAD,
      testCase "Fused Inverse Quadratic Form (invQuadForm): Lower/Upper, Real/Complex, Float/Double, blocked 48, IxDyn, CUDADejaFu" testInvQuadFormAllBackends,
      testCase "Fused Inverse Quadratic Form AD: Real/Complex JVP+VJP, 2nd-order HVP, Forward Laplacian DOF & O(1) tape savings" testInvQuadFormADAndTapeSavings,
      testCase "Atomic Solves (choleskySolve*, solveLinear*) & Inverse Forms (invBilinearForm, invQuadFormMat, traceInvQuadForm, logdetSPD, logdetAndInvQuadForm): All Backends" testAtomicSolvesAndInverseFormsBackends,
      testCase "Atomic Solves & Inverse Forms AD: Real/Complex JVP+VJP, 2nd-order HVP, Forward Laplacian DOF & tape/scratchpad savings" testAtomicSolvesAndInverseFormsADAndTape
    ]
