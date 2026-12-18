{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Janus.Tensor.AD.AlgebraicAndST
  ( test_tensor_ad_algebraic_st,
  )
where

import Control.Lens ((&), (.~))
import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import GHC.Generics (Generic)
import Janus.Backend.C.AbtGrid (withAbtLaunchCounts, withArgobotsXstreams)
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Tensor.AD
import Janus.Tensor.Algebra
import Janus.Tensor.Compile
  ( runTensorC,
    runTensorCUDADejaFu,
    runTensorCUDAIO,
    runTensorDejaFu,
    runTensorIO,
  )
import Janus.Tensor.Contract (contract3, contract4)
import Janus.Tensor.DSL
import Janus.Tensor.Foil
  ( ExtEvidence (..),
    Name,
    S (VoidS),
    VarRole (..),
    binderExt,
    dExtTrans,
    emptyScope,
    nameOf,
    scopeNext,
    sinkName,
    unsafeNameInScope,
    withFresh,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    Expr,
    Ix,
    RawExpr (..),
    RawExprS (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STProgram (..),
    STSliceOp (..),
    STStmt (..),
    STTriMask (..),
    STUpdateMode (..),
    STValidationError (..),
    Tab,
    buildNode,
    materialize,
    mkLit,
    mkReadSTRef,
    reifyMonoid,
    sinkClosedExpr,
    sinkClosedNode,
    validateSTProgram,
    validateSTScalarProgram,
  )
import Janus.Tensor.Index
import Janus.Tensor.Lower.CPU
  ( AssocScanMode (..),
    CompileConfig (..),
    bindHostInput,
    defaultCompileConfig,
    emptyHostInputs,
    evalTensorCPortable,
  )
import Janus.Tensor.Lower.CUDA
  ( CUDACompileConfig (..),
    defaultCUDACompileConfig,
  )
import Janus.Tensor.ST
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
  vals <- mapM (\k -> do
    let xp = x VS.// [(k, x VS.! k + eps)]
        xm = x VS.// [(k, x VS.! k - eps)]
    fp <- evalF xp
    fm <- evalF xm
    pure ((fp - fm) / (2 * eps))) [0 .. n - 1]
  pure (VS.fromList vals)

fromListTab :: forall i. (IxSet i) => VS.Vector Double -> Tab i (Expr Double)
fromListTab vec =
  let xs = VS.toList vec
   in forIx @i $ \ix ->
        foldr
          (\(k, val) acc -> select (ixOrd ix .== fromIntegral k) (lit val) acc)
          0
          (zip [0 :: Int ..] xs)

test_tensor_ad_algebraic_st :: TestTree
test_tensor_ad_algebraic_st =
  testGroup
    "Janus.Tensor.AD.AlgebraicAndST"
    [ testCase "Kogge-Stone parallel adder: CPU Serial vs Argobots Kogge-Stone, multi-block CUDA (n=64, B=8), affine scan & CUDADejaFu" checkKoggeStoneBackends,
      testCase "AD (Forward, Reverse, DOF) of Kogge-Stone AssocScan & Reduce (Sum, Product w/ zero)" checkKoggeStoneAddMulAD,
      testCase "AD (Forward, Reverse, DOF) of Kogge-Stone AssocScan & Reduce (MaxT, MinT, LogSumExp)" checkKoggeStoneExtremumLseAD,
      testCase "AD (Forward, Reverse, DOF) of Kogge-Stone Affine Scan (w.r.t. both a and b)" checkKoggeStoneAffineAD,
      testCase "AD (Forward, Reverse, DOF) of AccumM (NRunAccum) & NScatter (Add, LogAddExp, Max, Mul) + 4-way & CUDADejaFu" checkAccumAndScatterAD,
      testCase "AD (Forward, Reverse, DOF) of 2/3/4-way NContract across StandardSR (adjoint NContract!), LogSR, TropicalMaxSR, TropicalMinSR" checkSemiringContractAD,
      testCase "AD (Forward, Reverse, DOF) of TensorST (TRef, MTab, forST_, whenST, whileST, ERunSTScalar) across 4 backends" checkTensorSTAD,
      testCase "TensorST static IR validation (all 4 STValidationError cases + valid parForST_ local ref & outer read)" checkTensorSTValidation,
      testCase "TensorST 7-way backend parity (IO, adaptive C, oversubscribed C, PortableC, ParallelDejaFu, CUDAIO, CUDADejaFu) + 1 grid launch" checkTensorSTCrossBackendParity
    ]

--------------------------------------------------------------------------------
-- 1. Parallel Kogge-Stone Adder: Serial vs Parallel CPU, Multi-Block CUDA & DejaFu
--------------------------------------------------------------------------------

checkKoggeStoneBackends :: Assertion
checkKoggeStoneBackends = do
  bCfg <- getBuildCfg
  let serialCfg =
        defaultCompileConfig
          { ccUseParallel = True,
            ccParallelThreshold = 1,
            ccAssocScanMode = AssocScanSerial
          }
      ksCfg =
        defaultCompileConfig
          { ccUseParallel = True,
            ccParallelThreshold = 1,
            ccAssocScanMode = AssocScanKoggeStone
          }
      -- Force multi-block 3-phase CUDA Kogge-Stone: nElems=64 > cudaBlockSize=8 (8 blocks!)
      cuMultiCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xs64 = VS.generate 64 (\k -> fromIntegral ((k * 7 + 3) `mod` 13) * 0.25 - 1.0 :: Double)

      ksProg :: Tab (IxFin 64) (Expr Double) -> Tab (IxFin 64) (Expr Double)
      ksProg = fmap getSum . koggeStoneScan . fmap Sum

  rIO <- runTensorIO serialCfg emptyDimEnv ksProg xs64
  rSerialC <- runTensorC bCfg serialCfg emptyDimEnv ksProg xs64
  rKoggeC <- runTensorC bCfg ksCfg emptyDimEnv ksProg xs64
  rMultiCU <- runTensorCUDAIO cuMultiCfg emptyDimEnv ksProg xs64
  (eDF, _) <- runTensorCUDADejaFu cuMultiCfg emptyDimEnv ksProg xs64
  rDF <- either (\c -> assertFailure ("Multi-block Kogge-Stone CUDADejaFu failed: " <> show c)) pure eDF

  assertVecApprox "Kogge-Stone Serial C vs IO" 1e-11 rIO rSerialC
  assertVecApprox "Kogge-Stone Argobots Parallel C vs IO" 1e-11 rIO rKoggeC
  assertVecApprox "Kogge-Stone Multi-Block CUDA (n=64, B=8) vs IO" 1e-11 rIO rMultiCU
  assertVecApprox "Kogge-Stone Multi-Block CUDADejaFu vs IO" 1e-11 rIO rDF

  -- Also verify koggeStoneAccum & koggeStoneScanPoly
  accVal <- runTensorC bCfg ksCfg emptyDimEnv (\(t :: Tab (IxFin 64) (Expr Double)) -> forIx @IxUnit (\_ -> getSum (koggeStoneAccum (fmap Sum t)))) xs64
  assertBool "koggeStoneAccum == sum" (approxVal 1e-11 (VS.sum xs64) (accVal VS.! 0))
  polyRes <- runTensorIO ksCfg emptyDimEnv (koggeStoneScanPoly @(IxFin 5) letTab (+) select) (VS.fromList [1.0, 2.0, 3.0, 4.0, 5.0 :: Double])
  assertVecApprox "koggeStoneScanPoly" 1e-12 (VS.fromList [1.0, 3.0, 6.0, 10.0, 15.0]) polyRes

  -- Verify koggeStoneAffineScan: x_t = a_t * x_{t-1} + b_t
  let aVec = VS.fromList [0.5, 0.8, -0.3, 1.2, 0.4, 0.9 :: Double]
      bVec = VS.fromList [1.0, 2.0, -1.0, 0.5, 3.0, -0.5 :: Double]
      affProg :: Tab (IxFin 6) (Expr Double) -> Tab (IxFin 6) (Expr Double) -> Tab (IxFin 6) (Expr Double)
      affProg = koggeStoneAffineScan
  affIO <- runTensorIO ksCfg emptyDimEnv affProg aVec bVec
  affC <- runTensorC bCfg ksCfg emptyDimEnv affProg aVec bVec
  let expectedAff =
        drop 1 $
          scanl
            (\prev (a, b) -> a * prev + b)
            0.0
            (zip (VS.toList aVec) (VS.toList bVec))
  assertVecApprox "koggeStoneAffineScan IO vs exact recurrence" 1e-12 (VS.fromList expectedAff) affIO
  assertVecApprox "koggeStoneAffineScan C vs IO" 1e-12 affIO affC

--------------------------------------------------------------------------------
-- 2. AD of Kogge-Stone AssocScan & Reduce across Monoids
--------------------------------------------------------------------------------

checkAllScanModes :: String -> (Tab (IxFin 6) (Expr Double) -> Expr Double) -> VS.Vector Double -> Assertion
checkAllScanModes label f pt = do
  bCfg <- getBuildCfg
  let ksCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1, ccAssocScanMode = AssocScanKoggeStone}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 4}
      vVec = VS.fromList [0.4, 0.1, -0.3, 0.5, 0.2, -0.6 :: Double]
      vTab = fromListTab @(IxFin 6) vVec
      evalS xv = fmap (VS.! 0) (runTensorIO ksCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> f t)) xv)
  gFD <- fdGrad 1.0e-6 evalS pt
  gRev <- runTensorIO ksCfg emptyDimEnv (grad f) pt
  gC <- runTensorC bCfg ksCfg emptyDimEnv (grad f) pt
  gCU <- runTensorCUDAIO cuCfg emptyDimEnv (grad f) pt
  jvpS <- runTensorIO ksCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar f t vTab))) pt
  lapS <- runTensorIO ksCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> laplacian f t)) pt
  hMat <- runTensorIO ksCfg emptyDimEnv (hessian f) pt
  let trH = sum [hMat VS.! (k * 6 + k) | k <- [0 .. 5]]
  assertVecApprox (label <> " grad vs FD") 1e-5 gFD gRev
  assertVecApprox (label <> " grad C vs IO") 1e-10 gRev gC
  assertVecApprox (label <> " grad CUDA vs IO") 1e-10 gRev gCU
  assertBool (label <> " jvpScalar == <grad, v>") (approxVal 1e-9 (VS.sum (VS.zipWith (*) gRev vVec)) (jvpS VS.! 0))
  assertBool (label <> " DOF laplacian == tr(H)") (approxVal 1e-8 trH (lapS VS.! 0))

-- | Smooth custom user 'Monoid' @(x, y) -> x + y + 0.1 * x * y@ with identity @0.0@
-- exercising automatic JVP, VJP, and 2nd-order Forward-Laplacian (DOF) on
-- custom Haskell 'Monoid' instances!
newtype SmoothCustomMon = SmoothCustomMon {getSmoothCustom :: Expr Double}
  deriving stock (Generic)

instance Semigroup SmoothCustomMon where
  SmoothCustomMon x <> SmoothCustomMon y = SmoothCustomMon (x + y + 0.1 * x * y)

instance Monoid SmoothCustomMon where
  mempty = SmoothCustomMon 0.0

checkKoggeStoneAddMulAD :: Assertion
checkKoggeStoneAddMulAD = do
  let ksCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1, ccAssocScanMode = AssocScanKoggeStone}
      xVec = VS.fromList [1.2, 0.8, 1.5, 0.6, 2.1, 0.9 :: Double]
      wTab = fromListTab @(IxFin 6) (VS.fromList [0.3, -0.5, 0.7, 0.2, -0.4, 0.6 :: Double])
  checkAllScanModes "koggeStoneScan Sum" (\t -> let s = fmap getSum (koggeStoneScan (fmap Sum t)) in sumIx @(IxFin 6) (\i -> (wTab ! i) * sin (s ! i))) xVec
  checkAllScanModes "koggeStoneScan Product" (\t -> let s = fmap getProduct (koggeStoneScan (fmap Product t)) in sumIx @(IxFin 6) (\i -> (wTab ! i) * (s ! i))) xVec
  checkAllScanModes "koggeStoneScan CustomUserMonoid" (\t -> let s = fmap getSmoothCustom (koggeStoneScan (fmap SmoothCustomMon t)) in sumIx @(IxFin 6) (\i -> (wTab ! i) * sin (s ! i))) xVec
  checkAllScanModes "foldMapIx CustomUserMonoid" (\t -> sin (getSmoothCustom (foldMapIx (\i -> SmoothCustomMon ((t ! i) * (wTab ! i)))))) xVec
  let xWithZero = VS.fromList [1.5, 0.0, 2.0, -0.5, 3.0, 0.4 :: Double]
      mulRed :: Tab (IxFin 6) (Expr Double) -> Expr Double
      mulRed t = getProduct (foldMapIx (\i -> Product (t ! i)))
  gMulZero <- runTensorIO ksCfg emptyDimEnv (grad mulRed) xWithZero
  assertVecApprox "foldMapIx Product with zero element" 1e-11 (VS.fromList [0, -1.8, 0, 0, 0, 0]) gMulZero

checkKoggeStoneExtremumLseAD :: Assertion
checkKoggeStoneExtremumLseAD = do
  let xVec = VS.fromList [1.2, 0.8, 1.5, 0.6, 2.1, 0.9 :: Double]
      wTab = fromListTab @(IxFin 6) (VS.fromList [0.3, -0.5, 0.7, 0.2, -0.4, 0.6 :: Double])
  checkAllScanModes "koggeStoneScan MaxT" (\t -> let s = fmap getMaxT (koggeStoneScan (fmap MaxT t)) in sumIx @(IxFin 6) (\i -> (wTab ! i) * (s ! i))) xVec
  checkAllScanModes "koggeStoneScan MinT" (\t -> let s = fmap getMinT (koggeStoneScan (fmap MinT t)) in sumIx @(IxFin 6) (\i -> (wTab ! i) * (s ! i))) xVec
  checkAllScanModes "koggeStoneScan LogSumExp" (\t -> let s = fmap getLogSumExp (koggeStoneScan (fmap LogSumExp t)) in sumIx @(IxFin 6) (\i -> (wTab ! i) * (s ! i))) xVec
  checkAllScanModes "logSumExpIx" (\t -> logSumExpIx @(IxFin 6) (\i -> (t ! i) * (t ! i) * 0.3 + (t ! i))) xVec

checkKoggeStoneAffineAD :: Assertion
checkKoggeStoneAffineAD = do
  let xVec = VS.fromList [1.2, 0.8, 1.5, 0.6, 2.1, 0.9 :: Double]
      wTab = fromListTab @(IxFin 6) (VS.fromList [0.3, -0.5, 0.7, 0.2, -0.4, 0.6 :: Double])
      aConst = fromListTab @(IxFin 6) (VS.fromList [0.7, -0.4, 0.9, 0.5, -0.6, 0.8])
  checkAllScanModes "koggeStoneAffineScan w.r.t. b" (\b -> let s = koggeStoneAffineScan aConst b in sumIx @(IxFin 6) (\i -> (wTab ! i) * (s ! i) * (s ! i))) xVec
  checkAllScanModes "koggeStoneAffineScan w.r.t. a" (\a -> let s = koggeStoneAffineScan a wTab in sumIx @(IxFin 6) (\i -> sin (s ! i))) xVec

--------------------------------------------------------------------------------
-- 3. AD of AccumM (NRunAccum) & NScatter across Commutative Monoids
--------------------------------------------------------------------------------

checkAccumAndScatterAD :: Assertion
checkAccumAndScatterAD = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xVec = VS.fromList [1.1, 0.6, 1.8, 0.9, 1.4, 0.5 :: Double]
      vVec = VS.fromList [0.2, -0.3, 0.5, 0.1, -0.4, 0.6 :: Double]
      vTab = fromListTab @(IxFin 6) vVec

      -- Sum AccumM histogram with collisions: buckets 0,1,2,0,1,2
      accumAddLoss :: Tab (IxFin 6) (Expr Double) -> Expr Double
      accumAddLoss xs =
        let hist = runAccumAdd $ \ref ->
              parForAccum @(IxFin 6) $ \i@(IxOrd iOrd) -> do
                let b :: Ix '[Sta 3]
                    b = IxOrd (remT iOrd 3)
                accumWrite ref b (Sum (sin (xs ! i) + (xs ! i) * (xs ! i)))
         in sumIx @(IxFin 3) (\b -> (hist ! b) * (hist ! b) * (castT (ixOrd b) + 1.0))

      -- LogAddExp AccumM
      accumLseLoss :: Tab (IxFin 6) (Expr Double) -> Expr Double
      accumLseLoss xs =
        let hist = fmap getLogAddExp $ runAccum $ \ref ->
              parForAccum @(IxFin 6) $ \i@(IxOrd iOrd) -> do
                let b :: Ix '[Sta 3]
                    b = IxOrd (remT iOrd 3)
                accumWrite ref b (LogAddExp (xs ! i))
         in sumIx @(IxFin 3) (\b -> (hist ! b) * (castT (ixOrd b) + 0.5))

      -- MaxT AccumM (strictly distinct per bucket: 1.1 vs 0.9, 0.6 vs 1.4, 1.8 vs 0.5)
      accumMaxLoss :: Tab (IxFin 6) (Expr Double) -> Expr Double
      accumMaxLoss xs =
        let hist = fmap getMaxT $ runAccum $ \ref ->
              parForAccum @(IxFin 6) $ \i@(IxOrd iOrd) -> do
                let b :: Ix '[Sta 3]
                    b = IxOrd (remT iOrd 3)
                accumWrite ref b (MaxT (xs ! i))
         in sumIx @(IxFin 3) (\b -> (hist ! b) * (castT (ixOrd b) + 1.0))

      -- Product AccumM
      accumMulLoss :: Tab (IxFin 6) (Expr Double) -> Expr Double
      accumMulLoss xs =
        let hist = fmap getProduct $ runAccum $ \ref ->
              parForAccum @(IxFin 6) $ \i@(IxOrd iOrd) -> do
                let b :: Ix '[Sta 3]
                    b = IxOrd (remT iOrd 3)
                accumWrite ref b (Product (xs ! i))
         in sumIx @(IxFin 3) (\b -> (hist ! b) * (castT (ixOrd b) + 1.0))

      -- NScatter Sum
      scatterLoss :: Tab (IxFin 6) (Expr Double) -> Expr Double
      scatterLoss xs =
        let sc =
              fmap getSum $
                scatter @(IxFin 3) @(IxFin 6)
                  (\(IxOrd iOrd) -> IxOrd (remT iOrd 3))
                  (\i -> Sum ((xs ! i) * (xs ! i)))
         in sumIx @(IxFin 3) (\b -> sin (sc ! b) + (sc ! b))

      checkLoss :: String -> (Tab (IxFin 6) (Expr Double) -> Expr Double) -> Assertion
      checkLoss name f = do
        let evalS xv = fmap (VS.! 0) (runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> f t)) xv)
        gFD <- fdGrad 1.0e-6 evalS xVec
        gIO <- runTensorIO parCfg emptyDimEnv (grad f) xVec
        gC <- runTensorC bCfg parCfg emptyDimEnv (grad f) xVec
        gCU <- runTensorCUDAIO cuCfg emptyDimEnv (grad f) xVec
        (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv (grad f) xVec
        gDF <- either (\c -> assertFailure (name <> " CUDADejaFu failed: " <> show c)) pure eDF
        jvpS <- runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar f t vTab))) xVec
        lapS <- runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> laplacian f t)) xVec
        hMat <- runTensorIO parCfg emptyDimEnv (hessian f) xVec
        let trH = sum [hMat VS.! (k * 6 + k) | k <- [0 .. 5]]
        assertVecApprox (name <> " grad vs FD") 1e-5 gFD gIO
        assertVecApprox (name <> " grad C vs IO") 1e-10 gIO gC
        assertVecApprox (name <> " grad CUDA vs IO") 1e-10 gIO gCU
        assertVecApprox (name <> " grad CUDADejaFu vs IO") 1e-10 gIO gDF
        assertBool (name <> " jvp == <grad, v>") (approxVal 1e-9 (VS.sum (VS.zipWith (*) gIO vVec)) (jvpS VS.! 0))
        assertBool (name <> " DOF laplacian == tr(H)") (approxVal 1e-7 trH (lapS VS.! 0))

  checkLoss "AccumM Sum" accumAddLoss
  checkLoss "AccumM LogAddExp" accumLseLoss
  checkLoss "AccumM MaxT" accumMaxLoss
  checkLoss "AccumM Product" accumMulLoss
  checkLoss "NScatter Sum" scatterLoss

--------------------------------------------------------------------------------
-- 4. AD of Commutative Semiring Tensor Contractions (2/3/4-way NContract)
--------------------------------------------------------------------------------

hasContractNode :: RawNode n i a -> Bool
hasContractNode = \case
  NContract {} -> True
  NFor _ _ _ body -> hasContractExpr body
  NReindex _ _ inner -> hasContractNode inner
  NAnnotate _ _ inner -> hasContractNode inner
  NAssocScan _ _ _ inner -> hasContractNode inner
  NScan _ _ initE inner _ _ stepE -> hasContractExpr initE || hasContractNode inner || hasContractExpr stepE
  NScatter _ _ _ _ _ _ valE -> hasContractExpr valE
  NRunAccum _ _ _ (AccumProgram stmts) -> any hasContractAccum stmts
  NRunST _ _ (STProgram stms _) -> any hasContractST stms
  NRunSTOut _ (STMultiCall _ stms _) _ -> any hasContractST stms
  NKernelPrim _ _ _ -> False
  NIterate _ _ _ _ _ initN stepBody -> hasContractNode initN || hasContractNode stepBody
  NInput {} -> False
  where
    hasContractExpr :: RawExpr m b -> Bool
    hasContractExpr = \case
      EIndex _ n _ -> hasContractNode n
      EUnOp _ _ x -> hasContractExpr x
      EBinOp _ _ x y -> hasContractExpr x || hasContractExpr y
      ESelect _ c t f -> hasContractExpr c || hasContractExpr t || hasContractExpr f
      EIf _ c t f -> hasContractExpr c || hasContractExpr t || hasContractExpr f
      ELet _ _ rhs body -> hasContractExpr rhs || hasContractExpr body
      EReduce _ _ _ _ b -> hasContractExpr b
      ERunSTScalar _ (STProgram stms (RawExprS res)) -> any hasContractST stms || hasContractExpr res
      EAnnotate _ _ x -> hasContractExpr x
      EScalarPrim _ _ _ -> False
      _ -> False
    hasContractAccum :: AccumStmt m j b -> Bool
    hasContractAccum = \case
      AccumWrite _ e -> hasContractExpr e
      AccumParFor _ _ ss -> any hasContractAccum ss
      AccumWhen _ ss -> any hasContractAccum ss
    hasContractST :: STStmt m -> Bool
    hasContractST = \case
      STNewRef _ e -> hasContractExpr e
      STWriteRef _ e -> hasContractExpr e
      STNewMTab _ _ n -> hasContractNode n
      STWriteMTab _ _ _ e -> hasContractExpr e
      STAtomicAddMTab _ _ _ e -> hasContractExpr e
      STFor _ _ ss -> any hasContractST ss
      STParFor _ _ ss -> any hasContractST ss
      STReduce _ _ _ e _ -> hasContractExpr e
      STContractUpdate {} -> True
      STWhen _ ss -> any hasContractST ss
      STWhile c ss -> hasContractExpr c || any hasContractST ss

checkSemiringContractAD :: Assertion
checkSemiringContractAD = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaTileDim = 2}
      aVec = VS.fromList [0.4, -0.7, 1.1, 0.2, 0.8, -0.5 :: Double] -- 2x3
      bVec = VS.fromList [0.6, 1.3, -0.2, 0.9, -0.4, 0.7 :: Double] -- 3x2
      cVec = VS.fromList [0.5, -0.3, 1.2, 0.8 :: Double] -- 2x2
      dVec = VS.fromList [0.9, 0.4, -0.6, 1.1 :: Double] -- 2x2
      bTab = fromListTab @(IxProd (IxFin 3) (IxFin 2)) bVec
      cTab = fromListTab @(IxProd (IxFin 2) (IxFin 2)) cVec
      dTab = fromListTab @(IxProd (IxFin 2) (IxFin 2)) dVec
      vVec = VS.fromList [0.3, -0.2, 0.5, 0.1, -0.4, 0.7 :: Double]
      vTab = fromListTab @(IxProd (IxFin 2) (IxFin 3)) vVec

      checkSR :: forall sr. (TensorSemiring sr Double) => String -> Proxy sr -> Assertion
      checkSR name _ = do
        let loss3 :: Tab (IxProd (IxFin 2) (IxFin 3)) (Expr Double) -> Expr Double
            loss3 a =
              let res = contract3 @sr a bTab cTab
               in sumIx @(IxProd (IxFin 2) (IxFin 2)) (\p -> (res ! p) * (res ! p) * 0.5 + (res ! p))
            evalS xv = fmap (VS.! 0) (runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> loss3 t)) xv)
        gFD <- fdGrad 1.0e-6 evalS aVec
        gIO <- runTensorIO parCfg emptyDimEnv (grad loss3) aVec
        gC <- runTensorC bCfg parCfg emptyDimEnv (grad loss3) aVec
        gCU <- runTensorCUDAIO cuCfg emptyDimEnv (grad loss3) aVec
        jvpS <- runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar loss3 t vTab))) aVec
        lapS <- runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> laplacian loss3 t)) aVec
        hMat <- runTensorIO parCfg emptyDimEnv (hessian loss3) aVec
        let trH = sum [hMat VS.! (k * 6 + k) | k <- [0 .. 5]]
        assertVecApprox (name <> " 3-way contract grad vs FD") 1e-5 gFD gIO
        assertVecApprox (name <> " 3-way contract grad C vs IO") 1e-10 gIO gC
        assertVecApprox (name <> " 3-way contract grad CUDA vs IO") 1e-10 gIO gCU
        assertBool (name <> " jvp == <grad, v>") (approxVal 1e-9 (VS.sum (VS.zipWith (*) gIO vVec)) (jvpS VS.! 0))
        assertBool (name <> " DOF laplacian == tr(H)") (approxVal 1e-7 trH (lapS VS.! 0))

  checkSR "StandardSR" (Proxy @StandardSR)
  checkSR "LogSR" (Proxy @LogSR)
  checkSR "TropicalMaxSR" (Proxy @TropicalMaxSR)
  checkSR "TropicalMinSR" (Proxy @TropicalMinSR)

  -- Verify StandardSR 4-way contraction AD and that the emitted adjoint IR uses NContract!
  let loss4 :: Tab (IxProd (IxFin 2) (IxFin 3)) (Expr Double) -> Expr Double
      loss4 a =
        let res = contract4 @StandardSR a bTab cTab dTab
         in sumIx @(IxProd (IxFin 2) (IxFin 2)) (\p -> res ! p)
      grad4Node = buildNode (materialize (grad loss4 (inputTab @(IxProd (IxFin 2) (IxFin 3)) @Double "A")))
  assertBool "StandardSR adjoint must emit NContract (feeds back into contraction planner!)" (hasContractNode grad4Node)

  let eval4 xv = fmap (VS.! 0) (runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> loss4 t)) xv)
  g4FD <- fdGrad 1.0e-6 eval4 aVec
  g4IO <- runTensorIO parCfg emptyDimEnv (grad loss4) aVec
  assertVecApprox "StandardSR 4-way contract grad vs FD" 1e-5 g4FD g4IO

--------------------------------------------------------------------------------
-- 5. AD of TensorST (TRef, MTab, forST_, whenST, whileST, ERunSTScalar)
--------------------------------------------------------------------------------

checkTensorSTAD :: Assertion
checkTensorSTAD = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      xVec = VS.fromList [0.6, -0.4, 0.9, 0.3 :: Double]
      vVec = VS.fromList [0.5, -0.2, 0.4, 0.7 :: Double]
      vTab = fromListTab @(IxFin 4) vVec

      -- Stateful TensorST program exercising TRef, MTab, forST_, whenST, and bounded whileST!
      stTabProg :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      stTabProg xs = runTensorST $ do
        accRef <- newTRef (0.5 :: Expr Double)
        buf <- newMTab xs
        -- Loop 1: forST_ updating both TRef and MTab with whenST branch
        forST_ @(IxFin 4) $ \i -> do
          cur <- readMTab buf i
          prevAcc <- readTRef accRef
          let nxt = prevAcc * 0.6 + sin cur + cur * cur * 0.25
          writeTRef accRef nxt
          whenST (ixOrd i .> 0) $ do
            pVal <- readMTab buf (IxOrd (ixOrd i - 1))
            writeMTab buf i (cur + 0.3 * pVal + 0.2 * nxt)
        -- Loop 2: bounded whileST (3 iterations of nonlinear relaxation on accRef)
        iterRef <- newTRef (0 :: Expr Int64)
        whileST (peekTRef iterRef .< (3 :: Expr Int64)) $ do
          k <- readTRef iterRef
          aVal <- readTRef accRef
          writeTRef accRef (aVal * 0.75 + cos aVal * 0.2)
          writeTRef iterRef (k + 1)
        finAcc <- readTRef accRef
        forST_ @(IxFin 4) $ \i -> do
          cur <- readMTab buf i
          writeMTab buf i (cur + 0.5 * finAcc)
        freezeMTab buf

      stLoss :: Tab (IxFin 4) (Expr Double) -> Expr Double
      stLoss xs =
        let out = stTabProg xs
            -- Also include ERunSTScalar!
            sc = runTensorSTScalar $ do
              r <- newTRef (xs ! IxConst 0)
              forST_ @(IxFin 4) $ \i -> do
                v <- readTRef r
                writeTRef r (v * 0.5 + (xs ! i) * (xs ! i))
              readTRef r
         in sumIx @(IxFin 4) (\i -> (out ! i) * (out ! i) * 0.5) + sc

      evalS xv = fmap (VS.! 0) (runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> stLoss t)) xv)

  gFD <- fdGrad 1.0e-6 evalS xVec
  gIO <- runTensorIO parCfg emptyDimEnv (grad stLoss) xVec
  gC <- runTensorC bCfg parCfg emptyDimEnv (grad stLoss) xVec
  gCU <- runTensorCUDAIO cuCfg emptyDimEnv (grad stLoss) xVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv (grad stLoss) xVec
  gDF <- either (\c -> assertFailure ("TensorST grad CUDADejaFu failed: " <> show c)) pure eDF

  jvpS <- runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> snd (jvpScalar stLoss t vTab))) xVec
  lapS <- runTensorIO parCfg emptyDimEnv (\t -> forIx @IxUnit (\_ -> laplacian stLoss t)) xVec
  hMat <- runTensorIO parCfg emptyDimEnv (hessian stLoss) xVec
  let trH = sum [hMat VS.! (k * 4 + k) | k <- [0 .. 3]]

  assertVecApprox "TensorST grad vs FD" 1e-5 gFD gIO
  assertVecApprox "TensorST grad C vs IO" 1e-10 gIO gC
  assertVecApprox "TensorST grad CUDA vs IO" 1e-10 gIO gCU
  assertVecApprox "TensorST grad CUDADejaFu vs IO" 1e-10 gIO gDF
  assertBool "TensorST jvp == <grad, v>" (approxVal 1e-9 (VS.sum (VS.zipWith (*) gIO vVec)) (jvpS VS.! 0))
  assertBool "TensorST DOF laplacian == tr(H)" (approxVal 1e-7 trH (lapS VS.! 0))

--------------------------------------------------------------------------------
-- 6. TensorST Static IR Validation (All 4 STValidationError Cases)
--------------------------------------------------------------------------------

checkTensorSTValidation :: Assertion
checkTensorSTValidation = do
  let s4 = six @(IxFin 4)
      zeroD = mkLit (0.0 :: Double)
      oneD = mkLit (1.0 :: Double)
      zeroNode = buildNode (materialize (forIx @(IxFin 4) (\_ -> (0.0 :: Expr Double))))
      sumSpec = reifyMonoid @(Sum (Expr Double))
      mkDummySlice :: Name MTabR n -> STMTabSlice n Double
      mkDummySlice tid =
        STMTabSlice
          { smsTabId = tid,
            smsRowOff = mkLit (0 :: Int64),
            smsColOff = mkLit (0 :: Int64),
            smsRows = mkLit (2 :: Int64),
            smsCols = mkLit (2 :: Int64),
            smsRowStride = mkLit (2 :: Int64),
            smsOp = STOpNoTrans
          }
      mkCuStmt :: Name MTabR n -> STStmt n
      mkCuStmt tid =
        let sl = mkDummySlice tid
         in STContractUpdate (someSemiring @StandardSR @Double) STAddAssign sl sl sl STTriNone

  -- 1. Writing an outer TRef inside STParFor -> STOuterRefWriteInParFor
  let badOuterWrite :: STProgram VoidS Proxy
      badOuterWrite =
        withFresh @RefR emptyScope $ \bRef sc1 ->
          let r0 = nameOf bRef
           in withFresh @IxR sc1 $ \bIx _ ->
                STProgram
                  [ STNewRef r0 (sinkClosedExpr zeroD),
                    STParFor s4 bIx [STWriteRef (sinkName r0) (sinkClosedExpr oneD)]
                  ]
                  Proxy
  assertEqual
    "outer TRef write inside STParFor must fail validation"
    (Left (STOuterRefWriteInParFor 0))
    (validateSTProgram badOuterWrite)

  -- 2. Allocating an MTab inside STParFor -> STMTabAllocInParFor
  let badMTabAlloc :: STProgram VoidS Proxy
      badMTabAlloc =
        withFresh @IxR emptyScope $ \bIx _ ->
          STProgram
            [ STParFor s4 bIx [STNewMTab (unsafeNameInScope 7) s4 (sinkClosedNode zeroNode)]
            ]
            Proxy
  assertEqual
    "MTab allocation inside STParFor must fail validation"
    (Left (STMTabAllocInParFor 7))
    (validateSTProgram badMTabAlloc)

  -- 3. Nested collective operations inside STParFor -> STNestedCollectiveInParFor
  let badNestedParFor :: STProgram VoidS Proxy
      badNestedParFor =
        withFresh @IxR emptyScope $ \bIx0 sc1 ->
          withFresh @IxR sc1 $ \bIx1 _ ->
            STProgram [STParFor s4 bIx0 [STParFor s4 bIx1 []]] Proxy
      badNestedReduce :: STProgram VoidS Proxy
      badNestedReduce =
        withFresh @RefR emptyScope $ \bRef0 sc1 ->
          let r0 = nameOf bRef0
           in withFresh @IxR sc1 $ \bIx1 sc2 ->
                withFresh @IxR sc2 $ \bIx2 _ ->
                  STProgram
                    [ STNewRef r0 (sinkClosedExpr zeroD),
                      STParFor s4 bIx1 [STReduce sumSpec s4 bIx2 (sinkClosedExpr zeroD) (sinkName r0)]
                    ]
                    Proxy
      badNestedCU :: STProgram VoidS Proxy
      badNestedCU =
        withFresh @IxR emptyScope $ \bIx0 _ ->
          STProgram [STParFor s4 bIx0 [mkCuStmt (unsafeNameInScope 0)]] Proxy
  assertEqual
    "nested STParFor inside STParFor must fail validation"
    (Left (STNestedCollectiveInParFor "STParFor"))
    (validateSTProgram badNestedParFor)
  assertEqual
    "nested STReduce inside STParFor must fail validation"
    (Left (STNestedCollectiveInParFor "STReduce"))
    (validateSTProgram badNestedReduce)
  assertEqual
    "nested STContractUpdate inside STParFor must fail validation"
    (Left (STNestedCollectiveInParFor "STContractUpdate"))
    (validateSTProgram badNestedCU)

  -- 4. Collective ops inside ERunSTScalar -> STCollectiveInScalarST
  let badScalarParFor :: STProgram VoidS (RawExprS Double)
      badScalarParFor =
        withFresh @IxR emptyScope $ \bIx0 _ ->
          STProgram [STParFor s4 bIx0 []] (RawExprS zeroD)
      badScalarReduce :: STProgram VoidS (RawExprS Double)
      badScalarReduce =
        withFresh @RefR emptyScope $ \bRef0 sc1 ->
          let r0 = nameOf bRef0
           in withFresh @IxR sc1 $ \bIx1 _ ->
                STProgram
                  [ STNewRef r0 (sinkClosedExpr zeroD),
                    STReduce sumSpec s4 bIx1 (sinkClosedExpr zeroD) r0
                  ]
                  (RawExprS (sinkClosedExpr zeroD))
      badScalarCU :: STProgram VoidS (RawExprS Double)
      badScalarCU =
        STProgram [mkCuStmt (unsafeNameInScope 0 :: Name MTabR VoidS)] (RawExprS zeroD)
  assertEqual
    "STParFor inside ERunSTScalar must fail validation"
    (Left (STCollectiveInScalarST "STParFor"))
    (validateSTScalarProgram badScalarParFor)
  assertEqual
    "STReduce inside ERunSTScalar must fail validation"
    (Left (STCollectiveInScalarST "STReduce"))
    (validateSTScalarProgram badScalarReduce)
  assertEqual
    "STContractUpdate inside ERunSTScalar must fail validation"
    (Left (STCollectiveInScalarST "STContractUpdate"))
    (validateSTScalarProgram badScalarCU)

  -- 5. Valid program: outer TRef read + local TRef allocation & write inside STParFor
  let validPar :: STProgram VoidS (Name MTabR)
      validPar =
        withFresh @RefR emptyScope $ \bRef0 sc1 ->
          let r0 = nameOf bRef0
           in withFresh @MTabR sc1 $ \bTab1 sc2 ->
                let t1 = nameOf bTab1
                    r0' = sinkName r0
                 in withFresh @IxR sc2 $ \bIx2 sc3 ->
                      let rLoc = unsafeNameInScope (scopeNext sc3)
                       in case dExtTrans (binderExt bRef0) (binderExt bTab1) of
                            Ext ->
                              STProgram
                                [ STNewRef r0' (sinkClosedExpr oneD),
                                  STNewMTab t1 s4 (sinkClosedNode zeroNode),
                                  STParFor
                                    s4
                                    bIx2
                                    [ STNewRef rLoc (mkReadSTRef @Double (sinkName r0')),
                                      STWriteRef rLoc (sinkClosedExpr oneD)
                                    ]
                                ]
                                t1
  assertEqual
    "valid parForST_ (outer TRef read + local TRef write) must pass validation"
    (Right ())
    (validateSTProgram validPar)

--------------------------------------------------------------------------------
-- 7. TensorST 7-Way Cross-Backend Parity & Oversubscription Stress
--------------------------------------------------------------------------------

checkTensorSTCrossBackendParity :: Assertion
checkTensorSTCrossBackendParity = do
  bCfg <- getBuildCfg
  let adaptCfg = defaultCompileConfig {ccUseParallel = True, ccParallelThreshold = 1}
      oversubCfg =
        defaultCompileConfig
          { ccUseParallel = True,
            ccParallelThreshold = 1,
            ccCPUGridOverride = Just (4, 8)
          }
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      inVec = VS.fromList [0.25 * fromIntegral (i + 1) - 1.5 :: Double | i <- [0 :: Int .. 15]]

      -- Collective TensorST exercising:
      --   * whileST + parForST_ with loop-local TRef & read-only outer TRef
      --   * sumST (STReduce) writing an outer TRef
      --   * contractUpdateST (STContractUpdate) updating a 4x4 matrix slice
      --   * runTensorSTScalar nested inside forIx
      prog :: Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double) -> Tab (IxProd (IxFin 4) (IxFin 4)) (Expr Double)
      prog inp =
        let stOut = runTensorST $ do
              matA <- newMTab inp
              matC <- newMTab (forIx @(IxProd (IxFin 4) (IxFin 4)) (\_ -> 0.0 :: Expr Double))
              scaleRef <- newTRef (1.0 :: Expr Double)
              iterRef <- newTRef (0 :: Expr Int64)
              whileSTM (fmap (.< (2 :: Expr Int64)) (readTRef iterRef)) $ do
                parForST_ @(IxProd (IxFin 4) (IxFin 4)) $ \ij -> do
                  sc <- readTRef scaleRef
                  loc <- newTRef (sc * 0.5)
                  cur <- readMTab matA ij
                  lv <- readTRef loc
                  writeTRef loc (lv + cur * 0.25)
                  lv2 <- readTRef loc
                  writeMTab matA ij (cur * 0.8 + lv2)
                sumST @(IxProd (IxFin 4) (IxFin 4)) scaleRef $ \ij ->
                  (liveMTab matA ! ij) * 0.05
                contractUpdateST
                  (Proxy @StandardSR)
                  STAddAssign
                  (mtabSlice2D matC 0 0 4 4 4 STOpNoTrans)
                  (mtabSlice2D matA 0 0 4 4 4 STOpNoTrans)
                  (mtabSlice2D matA 0 0 4 4 4 STOpTrans)
                  STTriNone
                modifyTRef iterRef (+ 1)
              freezeMTab matC
         in forIx @(IxProd (IxFin 4) (IxFin 4)) $ \ij ->
              let sc = runTensorSTScalar @Double $ do
                    r <- newTRef (stOut ! ij)
                    forST_ @(IxFin 3) $ \_ -> do
                      v <- readTRef r
                      writeTRef r (v * 0.5 + 0.1)
                    readTRef r
               in (stOut ! ij) + sc

  vIO <- runTensorIO adaptCfg emptyDimEnv prog inVec

  -- Adaptive Argobots Grid C (must be 1 grid launch, 0 pfor launches)
  (vC, gAdapt, pAdapt) <-
    withAbtLaunchCounts (runTensorC bCfg adaptCfg emptyDimEnv prog inVec)
  assertEqual "TensorST adaptive C grid launches" 1 gAdapt
  assertEqual "TensorST adaptive C pfor launches" 0 pAdapt
  assertVecApprox "TensorST adaptive C vs IO" 1e-10 vIO vC

  -- Oversubscribed Argobots Grid C: 32 ULTs (4x8) on 2 ESs
  (vCOver, gOver, pOver) <-
    withArgobotsXstreams 2 $
      withAbtLaunchCounts (runTensorC bCfg oversubCfg emptyDimEnv prog inVec)
  assertEqual "TensorST oversubscribed C grid launches" 1 gOver
  assertEqual "TensorST oversubscribed C pfor launches" 0 pOver
  assertVecApprox "TensorST oversubscribed C vs IO" 1e-10 vIO vCOver

  -- PortableC single-grid backend
  let inpTab = inputTab @(IxProd (IxFin 4) (IxFin 4)) @Double "in0"
      hostIns = bindHostInput @(IxProd (IxFin 4) (IxFin 4)) "in0" inVec emptyHostInputs
  (vPort, gPort, pPort) <-
    withAbtLaunchCounts (evalTensorCPortable bCfg adaptCfg emptyDimEnv hostIns (prog inpTab))
  assertEqual "TensorST PortableC grid launches" 1 gPort
  assertEqual "TensorST PortableC pfor launches" 0 pPort
  assertVecApprox "TensorST PortableC vs IO" 1e-10 vIO vPort

  -- ParallelDejaFu
  (ePDF, _) <- runTensorDejaFu adaptCfg 2 emptyDimEnv prog inVec
  vPDF <- either (\c -> assertFailure ("TensorST ParallelDejaFu failed: " <> show c)) pure ePDF
  assertVecApprox "TensorST ParallelDejaFu vs IO" 1e-10 vIO vPDF

  -- CUDAIO & CUDADejaFu
  vCU <- runTensorCUDAIO cuCfg emptyDimEnv prog inVec
  assertVecApprox "TensorST CUDAIO vs IO" 1e-10 vIO vCU

  (eCDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv prog inVec
  vCDF <- either (\c -> assertFailure ("TensorST CUDADejaFu failed: " <> show c)) pure eCDF
  assertVecApprox "TensorST CUDADejaFu vs IO" 1e-10 vIO vCDF
