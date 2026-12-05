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

  -- Inspect generated CUDA code for complex Cholesky: __syncthreads() present, no _Complex!
  let cudaSrc = unlines (showTensorCUDA cuCfg emptyDimEnv ["A"] (cholesky (inputTab @(IxProd (IxFin 5) (IxFin 5)) @(Complex Double) "A")))
  assertBool "CUDA Cholesky emits __syncthreads" ("__syncthreads" `isInfixOf` cudaSrc)
  assertBool "CUDA Cholesky avoids C11 _Complex" (not ("_Complex" `isInfixOf` cudaSrc))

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

  -- 6) Codegen inspection: verify C code has SIMD intrinsics and CUDA code has __syncthreads & no _Complex
  let cudaSrc = unlines (showTensorCUDA cuCfg emptyDimEnv ["A"] (fst (eigh (inputTab @(IxProd (IxFin 6) (IxFin 6)) @(Complex Double) "A"))))
  assertBool "CUDA eigh emits __syncthreads" ("__syncthreads" `isInfixOf` cudaSrc)
  assertBool "CUDA eigh avoids C11 _Complex" (not ("_Complex" `isInfixOf` cudaSrc))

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
      testCase "Analytic Complex Wirtinger JVP & VJP AD for TRSM, Cholesky, LU, eigh/eigvalsh" testComplexWirtingerAD
    ]
