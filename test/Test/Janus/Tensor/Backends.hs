{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Test.Janus.Tensor.Backends
  ( test_tensor_backends,
  )
where

import Control.Exception (try)
import Control.Lens ((&), (.~), (^.))
import Control.Monad (forM_, when)
import Control.Monad.Reader (MonadReader, ask)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, tails)
import Data.Proxy (Proxy (..))
import qualified Data.Vector.Storable as VS
import Data.Word (Word64, Word8)
import Foreign.Ptr (Ptr)
import qualified Foreign.Ptr as FPtr
import qualified Foreign.Storable as FS
import GHC.Generics (Generic)
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Janus.Backend.C (JanusCCSE, JanusCMCSE, JanusCMT, JanusCT, PortableC, withJanusC)
import Janus.Backend.C.AbtGrid (JanusAbtGridCCSE, emitAbtGridLaunchCSEWithHints, mkAbtGridDims1D, showJanusAbtGrid)
import Janus.Backend.C.Build (CBuildConfig, cBuildConfigCacheDir, defaultCBuildConfig)
import Janus.Backend.C.CUDA
  ( CUDADejaFu (..),
    CUDADejaFuM,
    CUDAThreadInfo (..),
    CUException (..),
    CmdSharedMem (..),
    CmdSync (..),
    JanusCUDACSE,
    JanusCUDAMCSE,
    launchCUDADejaFuM,
    launchCUDADejaFuMWith,
    mkCUDAFeatureMapWithHints,
    showJanusCUDA,
    showJanusCUDAWithHints,
    withCUDALaunchCount,
  )
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64)
import Janus.Backend.C.Target (SyncOptHints (..), cudaSM80)
import Janus.CSE (CSEExp, CSEM, withCSEWithFeatures)
import Janus.Backend.C.CUDA.Foreign (CUlaunchConfig (..), CUstream (..))
import Janus.Backend.C.Hardware (gtx1650TiProfile)
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory (CmdDynamicAligned (..), CmdStorable (..), ExpPtr (..), allocaAligned)
import Janus.Command.Parallel (CmdParallel (..))
import Janus.Command.Range (CmdRange (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Command.While (CmdWhile (..))
import Janus.Constraints (LocalArgs (..))
import Janus.Data.HKD (ExpPtrWord (..))
import Janus.Data.Tensor
  ( Tensor (..),
    TensorIndex (..),
    readTensor,
    reifyTensorBounds,
    withTensor,
    writeTensor,
  )
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Cast (ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Tensor.AD (valueAndGrad)
import Janus.Typed (JanusTyped)
import Janus.Tensor.Algebra
import Janus.Tensor.Compile
import Janus.Tensor.Compile.ILP (defaultCPUILPConfig, defaultGPUILPConfig, greedyCPUILPConfig, greedyGPUILPConfig)
import Janus.Tensor.Contract (contract3)
import Janus.Tensor.Custom
import Janus.Tensor.DSL hiding ((:.))
import Janus.Tensor.IR (Expr, Tab, reifyMonoid)
import Janus.Tensor.Index
import Janus.Tensor.Linalg (cholesky, choleskySolve, dot, matmul, tabFromList)
import Janus.Tensor.Lower.CPU
import Janus.Tensor.Lower.CUDA
import Janus.Tensor.ST
import Janus.Tensor.Types (TensorView (..), fromJanusTensor)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Test.DejaFu.Schedule (roundRobinSched, roundRobinSchedNP)
import Test.DejaFu.Settings (defaultMemType)
import Test.Tasty
import Test.Tasty.HUnit hiding (assert)
import Test.Tasty.Hedgehog (testProperty)

getBuildCfg :: IO CBuildConfig
getBuildCfg = do
  mtmp <- lookupEnv "TMPDIR"
  let dir = maybe "_cache" id mtmp
  pure (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

approxVec :: Double -> VS.Vector Double -> VS.Vector Double -> Bool
approxVec tol a b =
  VS.length a == VS.length b
    && VS.and (VS.zipWith (\x y -> abs (x - y) <= tol + tol * max (abs x) (abs y)) a b)

assertVecApprox :: String -> Double -> VS.Vector Double -> VS.Vector Double -> Assertion
assertVecApprox msg tol expected actual =
  assertBool
    (msg <> ": expected " <> show (VS.toList expected) <> ", got " <> show (VS.toList actual))
    (approxVec tol expected actual)

test_tensor_backends :: TestTree
test_tensor_backends =
  testGroup
    "Janus.Tensor.Backends"
    [ testCase "4-way parity (IO = Argobots C = CUDAIO = CUDADejaFu): fused ops, optics & special math" checkFusedAndOpticsParity,
      testCase "4-way parity: N-ary contractions across StandardSR, LogSR, TropicalMaxSR, TropicalMinSR" checkSemiringContractions,
      testCase "4-way parity: online LogSumExp, AssocScan, Scan, RunAccum, and RunST" checkAlgebraicAndSTParity,
      testCase "4-way parity: custom user CommutativeMonoid via generic 64-bit atomicCAS" checkCustomCommMonoidCAS,
      testCase "Zero-allocation static C codegen (zero malloc/calloc/free, stack_buf_ scratchpad)" checkZeroAllocStaticC,
      testCase "Open-world backdoor ScalarPrimSpec & KernelPrimSpec (CPU + CUDA)" checkBackdoorPrimitives,
      testCase "Embedding Janus.Tensor inside larger Janus program via zero-copy Janus.Data.Tensor" checkJanusDataTensorBridge,
      testCase "Generated CUDA C++ (.cu) contains __global__, __shared__, __syncthreads" checkCUDACodegen,
      testCase "NIterate (AD + choleskySolve + LICM + nSteps=0 + HNodes) & heterogeneous (:&:) multi-output parity" checkIterateAndMultiOutParity,
      testCase "Cooperative single-kernel GPU execution (1 .cu, 1 .cubin, 1 launch, Classic & ILP)" checkCooperativeSingleKernelGPU,
      testCase "Sync reduction & race-freedom regressions (TensorST, ContractionTree, SyncBlockSmem)" checkSyncReductionAndRaceFreedom,
      testCase "Streamlined sync regressions (Cholesky 32/128, static BLIS arena, 1-barrier double-buffered reduce DejaFu)" checkStreamlinedSyncRegressions,
      testCase "Global synchronization optimization (Janus.CSE.SyncOpt) on CUDA, CUDADejaFu & Argobots C" checkGlobalSyncOpt,
      testProperty "DejaFu property: GPU tiled semiring matmul, AssocScan, Scatter & Reduce (CUDADejaFuM)" law_cudaDejaFuKernels,
      testProperty "DejaFu property: multi-threaded CPU parallel For, Contract & Atomic Scatter (ParallelDejaFuM)" law_cpuParallelDejaFu
    ]

--------------------------------------------------------------------------------
-- 1. 4-Way Parity: Fused Pointwise, Optics, & Special Math
--------------------------------------------------------------------------------

checkFusedAndOpticsParity :: Assertion
checkFusedAndOpticsParity = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      -- Transpose + special math (lgamma, erf, log1p)
      prog :: Tab (IxProd (IxFin 3) (IxFin 4)) (Expr Double) -> Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double)
      prog x =
        let tr = transposeTab x
         in forIx $ \p ->
              let v = tr ! p
               in lgammaT (abs v + 1.5) + erfT (v * 0.25) + log1pT (abs v)
      xVec = VS.fromList [0.5, -1.2, 2.3, 0.0, -0.7, 1.8, 3.1, -2.0, 0.25, 0.75, -0.5, 1.0 :: Double]

  vIO <- runTensorIO parCfg emptyDimEnv prog xVec
  vC <- runTensorC bCfg parCfg emptyDimEnv prog xVec
  vCUDAIO <- runTensorCUDAIO cuCfg emptyDimEnv prog xVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv prog xVec
  vDF <- either (\c -> assertFailure ("CUDADejaFu failed: " <> show c)) pure eDF

  assertVecApprox "C vs IO" 1e-11 vIO vC
  assertVecApprox "CUDAIO vs IO" 1e-11 vIO vCUDAIO
  assertVecApprox "CUDADejaFu vs IO" 1e-11 vIO vDF

  -- Also verify 1D sliding window (IxAffine)
  let convOut :: Tab (IxFin 5) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      convOut s =
        let win = window1DTab @(IxFin 4) @(IxFin 3) @(IxFin 5) 1 1 1 s
         in forIx $ \o -> sumIx @(IxFin 3) (\k -> (win ! IxPair o k) * (castT (ixOrd k) + 1.0))
      sVec = VS.fromList [1.0, 2.0, 3.0, 4.0, 5.0 :: Double]
  cIO <- runTensorIO parCfg emptyDimEnv convOut sVec
  cC <- runTensorC bCfg parCfg emptyDimEnv convOut sVec
  cCU <- runTensorCUDAIO cuCfg emptyDimEnv convOut sVec
  -- Expected with pad=1, kWeights=[1,2,3]:
  -- o=0: 0*1 + 1*2 + 2*3 = 8
  -- o=1: 1*1 + 2*2 + 3*3 = 14
  -- o=2: 2*1 + 3*2 + 4*3 = 20
  -- o=3: 3*1 + 4*2 + 5*3 = 26
  assertVecApprox "window1D conv IO" 1e-12 (VS.fromList [8, 14, 20, 26]) cIO
  assertVecApprox "window1D conv C" 1e-12 cIO cC
  assertVecApprox "window1D conv CUDAIO" 1e-12 cIO cCU

--------------------------------------------------------------------------------
-- 2. 4-Way Parity: N-ary Contractions Across Built-In Semirings
--------------------------------------------------------------------------------

checkSemiringContractions :: Assertion
checkSemiringContractions = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaTileDim = 2}
      aVec = VS.generate 12 (\i -> fromIntegral (i + 1) * 0.25) :: VS.Vector Double
      bVec = VS.generate 8 (\i -> fromIntegral (i + 1) * 0.5 - 1.0) :: VS.Vector Double
      cVec = VS.generate 6 (\i -> fromIntegral (i + 1) * 0.3) :: VS.Vector Double

      checkSR :: forall sr. (TensorSemiring sr Double) => String -> Proxy sr -> Assertion
      checkSR name _ = do
        let expr3 ::
              Tab (IxProd (IxFin 3) (IxFin 4)) (Expr Double) ->
              Tab (IxProd (IxFin 4) (IxFin 2)) (Expr Double) ->
              Tab (IxProd (IxFin 2) (IxFin 3)) (Expr Double) ->
              Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
            expr3 = contract3 @sr
        vIO <- runTensorIO parCfg emptyDimEnv expr3 aVec bVec cVec
        vC <- runTensorC bCfg parCfg emptyDimEnv expr3 aVec bVec cVec
        vCU <- runTensorCUDAIO cuCfg emptyDimEnv expr3 aVec bVec cVec
        (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv expr3 aVec bVec cVec
        vDF <- either (\cond -> assertFailure (name <> " CUDADejaFu failed: " <> show cond)) pure eDF
        assertVecApprox (name <> " C vs IO") 1e-11 vIO vC
        assertVecApprox (name <> " CUDAIO vs IO") 1e-11 vIO vCU
        assertVecApprox (name <> " CUDADejaFu vs IO") 1e-11 vIO vDF

  checkSR "StandardSR" (Proxy @StandardSR)
  checkSR "LogSR" (Proxy @LogSR)
  checkSR "TropicalMaxSR" (Proxy @TropicalMaxSR)
  checkSR "TropicalMinSR" (Proxy @TropicalMinSR)

  -- Also verify auto-recognized matmul matches explicit contract
  let mm ::
        Tab (IxProd (IxFin 3) (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 2)) (Expr Double) ->
        Tab (IxProd (IxFin 3) (IxFin 2)) (Expr Double)
      mm = matmul
  mIO <- runTensorIO parCfg emptyDimEnv mm aVec bVec
  mC <- runTensorC bCfg parCfg emptyDimEnv mm aVec bVec
  mCU <- runTensorCUDAIO cuCfg emptyDimEnv mm aVec bVec
  assertVecApprox "matmul C vs IO" 1e-12 mIO mC
  assertVecApprox "matmul CUDAIO vs IO" 1e-12 mIO mCU

--------------------------------------------------------------------------------
-- 3. 4-Way Parity: LogSumExp, AssocScan, Scan, RunAccum, RunST
--------------------------------------------------------------------------------

checkAlgebraicAndSTParity :: Assertion
checkAlgebraicAndSTParity = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      -- 1) Numerically stable online LogSumExp with +1000 shift (naive exp overflows Double!)
      lseFn :: Tab (IxProd (IxFin 2) (IxFin 5)) (Expr Double) -> Tab (IxFin 2) (Expr Double)
      lseFn mat = forIx $ \r -> logSumExpIx @(IxFin 5) (\c -> mat ! IxPair r c)
      mVec = VS.fromList [1000.0, 1001.0, 1002.0, 1000.5, 999.0, -500.0, -499.0, -501.0, -500.5, -498.0 :: Double]
  lIO <- runTensorIO parCfg emptyDimEnv lseFn mVec
  lC <- runTensorC bCfg parCfg emptyDimEnv lseFn mVec
  lCU <- runTensorCUDAIO cuCfg emptyDimEnv lseFn mVec
  assertBool "LogSumExp must stay finite at +1000" (not (isNaN (lIO VS.! 0)) && not (isInfinite (lIO VS.! 0)))
  assertVecApprox "LogSumExp C vs IO" 1e-11 lIO lC
  assertVecApprox "LogSumExp CUDAIO vs IO" 1e-11 lIO lCU

  -- 2) Parallel AssocScan (Sum) & sequential Scan
  let xsVec = VS.fromList [1.0, 2.0, 3.0, 4.0, 5.0, 6.0 :: Double]
      aScan :: Tab (IxFin 6) (Expr Double) -> Tab (IxFin 6) (Expr Double)
      aScan = fmap getSum . assocScan . fmap Sum
      sScan :: Tab (IxFin 6) (Expr Double) -> Tab (IxFin 6) (Expr Double)
      sScan xs = scanIx (0.0 :: Expr Double) xs (\acc v -> acc * 0.5 + v)
  aIO <- runTensorIO parCfg emptyDimEnv aScan xsVec
  aC <- runTensorC bCfg parCfg emptyDimEnv aScan xsVec
  aCU <- runTensorCUDAIO cuCfg emptyDimEnv aScan xsVec
  (eADF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv aScan xsVec
  aDF <- either (\c -> assertFailure ("AssocScan DejaFu failed: " <> show c)) pure eADF
  assertVecApprox "AssocScan expected" 1e-12 (VS.fromList [1, 3, 6, 10, 15, 21]) aIO
  assertVecApprox "AssocScan C" 1e-12 aIO aC
  assertVecApprox "AssocScan CUDAIO" 1e-12 aIO aCU
  assertVecApprox "AssocScan CUDADejaFu" 1e-12 aIO aDF

  sIO <- runTensorIO parCfg emptyDimEnv sScan xsVec
  sC <- runTensorC bCfg parCfg emptyDimEnv sScan xsVec
  sCU <- runTensorCUDAIO cuCfg emptyDimEnv sScan xsVec
  assertVecApprox "Scan C" 1e-12 sIO sC
  assertVecApprox "Scan CUDAIO" 1e-12 sIO sCU

  -- 3) Dex RunAccum (parallel commutative-monoid histogram / accumulation)
  let accProg :: Tab (IxFin 6) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      accProg xs = runAccumAdd $ \ref ->
        parForAccum @(IxFin 6) $ \i@(IxOrd iOrd) -> do
          accumWrite ref (IxOrd (remT iOrd 3)) (Sum (xs ! i))
  rIO <- runTensorIO parCfg emptyDimEnv accProg xsVec
  rC <- runTensorC bCfg parCfg emptyDimEnv accProg xsVec
  rCU <- runTensorCUDAIO cuCfg emptyDimEnv accProg xsVec
  (eRDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv accProg xsVec
  rDF <- either (\c -> assertFailure ("RunAccum DejaFu failed: " <> show c)) pure eRDF
  -- buckets: 0 -> 1+4=5, 1 -> 2+5=7, 2 -> 3+6=9
  assertVecApprox "RunAccum expected" 1e-12 (VS.fromList [5, 7, 9]) rIO
  assertVecApprox "RunAccum C" 1e-12 rIO rC
  assertVecApprox "RunAccum CUDAIO" 1e-12 rIO rCU
  assertVecApprox "RunAccum CUDADejaFu" 1e-12 rIO rDF

  -- 4) Rank-2 locally stateful TensorST (in-place prefix-doubling with TRef + MTab + forST_)
  let stProg :: Tab (IxFin 6) (Expr Double) -> Tab (IxFin 6) (Expr Double)
      stProg xs = runTensorST $ do
        buf <- newMTab xs
        runSum <- newTRef (0.0 :: Expr Double)
        forST_ @(IxFin 6) $ \i -> do
          v <- readMTab buf i
          modifyTRef runSum (+ v)
          cur <- readTRef runSum
          writeMTab buf i (cur * 2.0)
        freezeMTab buf
  stIO <- runTensorIO parCfg emptyDimEnv stProg xsVec
  stC <- runTensorC bCfg parCfg emptyDimEnv stProg xsVec
  stCU <- runTensorCUDAIO cuCfg emptyDimEnv stProg xsVec
  assertVecApprox "RunST expected" 1e-12 (VS.fromList [2, 6, 12, 20, 30, 42]) stIO
  assertVecApprox "RunST C" 1e-12 stIO stC
  assertVecApprox "RunST CUDAIO" 1e-12 stIO stCU

--------------------------------------------------------------------------------
-- 4. Custom User CommutativeMonoid via Generic Lock-Free 64-bit atomicCAS
--------------------------------------------------------------------------------

-- | User-defined standard Haskell 'Monoid' + 'CommutativeMonoid':
-- @(x, y) -> x + y + x*y = (1 + x)*(1 + y) - 1@ with identity @0.0@
-- (associative & commutative, classified as 'MonoidFastCustom' so it exercises
-- the generic lock-free 64-bit @atomicCAS@ loop across CPU & CUDA!).
newtype UserFormalGroup = UserFormalGroup {getUserFG :: Expr Double}
  deriving stock (Generic)

instance Semigroup UserFormalGroup where
  UserFormalGroup x <> UserFormalGroup y = UserFormalGroup (x + y + x * y)

instance Monoid UserFormalGroup where
  mempty = UserFormalGroup 0.0

instance CommutativeMonoid UserFormalGroup

checkCustomCommMonoidCAS :: Assertion
checkCustomCommMonoidCAS = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      -- Values x_i so 1 + x_i = [2.0, 3.0, 4.0, 5.0, 1.5, 2.5, 0.5, 2.0]:
      xsVec = VS.fromList [1.0, 2.0, 3.0, 4.0, 0.5, 1.5, -0.5, 1.0 :: Double]
      -- Scatter into 2 buckets (even/odd) concurrently using lock-free 64-bit CAS!
      scat :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 2) (Expr Double)
      scat xs =
        fmap getUserFG $
          scatter (\(IxOrd jOrd) -> IxOrd (remT jOrd 2)) (UserFormalGroup . (xs !))
  vIO <- runTensorIO parCfg emptyDimEnv scat xsVec
  vC <- runTensorC bCfg parCfg emptyDimEnv scat xsVec
  vCU <- runTensorCUDAIO cuCfg emptyDimEnv scat xsVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv scat xsVec
  vDF <- either (\c -> assertFailure ("Custom CAS CUDADejaFu failed: " <> show c)) pure eDF
  -- bucket 0: 2*4*1.5*0.5 - 1 = 5.0; bucket 1: 3*5*2.5*2.0 - 1 = 74.0
  assertVecApprox "Custom CAS expected" 1e-11 (VS.fromList [5.0, 74.0]) vIO
  assertVecApprox "Custom CAS C" 1e-11 vIO vC
  assertVecApprox "Custom CAS CUDAIO" 1e-11 vIO vCU
  assertVecApprox "Custom CAS CUDADejaFu" 1e-11 vIO vDF

--------------------------------------------------------------------------------
-- 5. Zero-Allocation Static C Inspection Test
--------------------------------------------------------------------------------

checkZeroAllocStaticC :: Assertion
checkZeroAllocStaticC = do
  let prog ::
        Tab (IxProd (IxFin 4) (IxFin 6)) (Expr Double) ->
        Tab (IxProd (IxFin 6) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 3) (IxFin 5)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 5)) (Expr Double)
      prog a b c =
        let chain = letTab (contract3 @StandardSR a b c)
         in forIx (\p -> (chain ! p) + 1.0)
      scratchB = planFnScratchBytes (ccPlanConfig defaultCompileConfig) emptyDimEnv prog
  assertBool ("expected positive static scratchpad bytes <= 64KiB, got " <> show scratchB) (scratchB > 0 && scratchB <= 65536)

  cSrc <- showTensorFnC defaultCompileConfig emptyDimEnv "zero_alloc_chain" prog
  assertBool "Static C codegen MUST use stack_buf_ scratchpad" ("stack_buf_" `isInfixOf` cSrc)
  assertBool "Static C codegen MUST NOT call malloc(" (not ("malloc(" `isInfixOf` cSrc))
  assertBool "Static C codegen MUST NOT call calloc(" (not ("calloc(" `isInfixOf` cSrc))
  assertBool "Static C codegen MUST NOT call aligned_alloc(" (not ("aligned_alloc(" `isInfixOf` cSrc))
  assertBool "Static C codegen MUST NOT call free(" (not ("free(" `isInfixOf` cSrc))

--------------------------------------------------------------------------------
-- 6. Open-World Backdoor Primitives (ScalarPrimSpec & KernelPrimSpec)
--------------------------------------------------------------------------------

checkBackdoorPrimitives :: Assertion
checkBackdoorPrimitives = do
  bCfg <- getBuildCfg
  let parCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}
      cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8}
      -- 1) Custom ScalarPrimSpec: smooth swish-like x * (1 / (1 + exp(-x)))
      swishSpec :: ScalarPrimSpec '[Double] Double
      swishSpec = mkScalarPrim "custom_swish" $ \(HECons z HENil) -> z / (1 + exp (negate z))

      -- 2) Custom KernelPrimSpec (both Argobots CPU & CmdCUDA!): scale-and-shift y[i] = 3 * x[i] + 1
      scaleShiftSpec :: KernelPrimSpec '[ '(IxFin 8, Double)] '[ '(IxFin 8, Double)]
      scaleShiftSpec =
        mkKernelPrim
          "custom_scale_shift"
          (six @(IxFin 8))
          ( \(HVCons inV HVNil) outV ->
              parallelForRangeM "kprim_cpu" 0 8 2 (LACons (tvPtr inV) (LACons (tvPtr outV) LANil)) $
                \_ lo hi (LACons pIn (LACons pOut LANil)) ->
                  rangeM lo hi $ \i -> do
                    v <- peekElemOff pIn i
                    pokeElemOff pOut (3.0 * v + 1.0) i
          )
          ( \_ ->
              CUlaunchConfig
                { _cuLaunchConfigGridDimX = 1,
                  _cuLaunchConfigGridDimY = 1,
                  _cuLaunchConfigGridDimZ = 1,
                  _cuLaunchConfigBlockDimX = 8,
                  _cuLaunchConfigBlockDimY = 1,
                  _cuLaunchConfigBlockDimZ = 1,
                  _cuLaunchConfigSharedMemBytes = 0,
                  _cuLaunchConfigStream = CUstream FPtr.nullPtr
                }
          )
          ( \(HVCons inV HVNil) outV -> do
              ti <- ask
              let i = toIntegral (_cudaThreadInfoThreadIdxX ti)
              whenM_ (i `lt` 8) $ do
                v <- peekElemOff (tvPtr inV) i
                pokeElemOff (tvPtr outV) (3.0 * v + 1.0) i
          )

      prog :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      prog x =
        let scaled = callKernelPrim scaleShiftSpec (HTCons x HTNil)
         in forIx (\i -> callScalarPrim swishSpec (HDCons (scaled ! i) HDNil))
      xVec = VS.fromList [-2.0, -1.0, -0.5, 0.0, 0.5, 1.0, 1.5, 2.0 :: Double]

  vIO <- runTensorIO parCfg emptyDimEnv prog xVec
  vC <- runTensorC bCfg parCfg emptyDimEnv prog xVec
  vCU <- runTensorCUDAIO cuCfg emptyDimEnv prog xVec
  (eDF, _) <- runTensorCUDADejaFu cuCfg emptyDimEnv prog xVec
  vDF <- either (\c -> assertFailure ("Backdoor CUDADejaFu failed: " <> show c)) pure eDF

  assertVecApprox "Backdoor C vs IO" 1e-12 vIO vC
  assertVecApprox "Backdoor CUDAIO vs IO" 1e-12 vIO vCU
  assertVecApprox "Backdoor CUDADejaFu vs IO" 1e-12 vIO vDF

--------------------------------------------------------------------------------
-- 7. Embedding Inside Larger Janus Program via Zero-Copy Janus.Data.Tensor
--------------------------------------------------------------------------------

checkJanusDataTensorBridge :: Assertion
checkJanusDataTensorBridge = do
  bCfg <- getBuildCfg
  let bounds = reifyTensorBounds (Proxy @'[3, 3])
      -- Build a larger Janus C function that takes Janus.Data.Tensor pointers,
      -- compiles a pure Haskell tensor function (`matmul`) directly into the
      -- Janus monad via `compileTensor` (zero `inputTab`!), and reads back
      -- the trace using `Janus.Data.Tensor.readTensor`!
      cProg :: JanusCCSE (Ptr Double) -> JanusCCSE (Ptr Double) -> JanusCCSE (Ptr Double) -> JanusCMCSE (JanusCCSE Double)
      cProg pA pB pOut = do
        let tA = Tensor bounds pA :: Tensor '[3, 3] JanusCCSE Double
            tB = Tensor bounds pB :: Tensor '[3, 3] JanusCCSE Double
            tOut = Tensor bounds pOut :: Tensor '[3, 3] JanusCCSE Double
        compileTensor
          defaultCompileConfig
          emptyDimEnv
          (matmul @(IxFin 3) @(IxFin 3) @(IxFin 3) @Double)
          (fromJanusTensor tA)
          (fromJanusTensor tB)
          (fromJanusTensor tOut)
        d0 <- readTensor tOut (0 :. 0 :. Z)
        d1 <- readTensor tOut (1 :. 1 :. Z)
        d2 <- readTensor tOut (2 :. 2 :. Z)
        pure (d0 + d1 + d2)

  withTensor @'[3, 3] @Identity @Double bounds $ \tA@(Tensor _ (Identity pA)) ->
    withTensor @'[3, 3] @Identity @Double bounds $ \tB@(Tensor _ (Identity pB)) ->
      withTensor @'[3, 3] @Identity @Double bounds $ \(Tensor _ (Identity pOut)) -> do
        -- A = [[1,2,3],[4,5,6],[7,8,9]], B = I_3 -> A*B = A, trace = 1 + 5 + 9 = 15
        forM_ [0 .. 2 :: Int64] $ \r ->
          forM_ [0 .. 2 :: Int64] $ \c -> do
            writeTensor tA (Identity r :. Identity c :. Z) (Identity (fromIntegral (r * 3 + c + 1)))
            writeTensor tB (Identity r :. Identity c :. Z) (Identity (if r == c then 1.0 else 0.0))
        trVal <- withJanusC @PortableC bCfg cProg (\fn -> fn pA pB pOut)
        assertBool ("expected trace 15.0, got " <> show trVal) (abs (trVal - 15.0) < 1e-12)

  -- Also verify `compileTensorPtrs` passed DIRECTLY to `withJanusC` with BOTH
  -- a scalar `Expr Double` argument and a scalar `Expr Double` return value!
  let scaledDot :: Expr Double -> Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double) -> Expr Double
      scaledDot alpha u v = alpha * dot u v
      uVec = VS.fromList [1.0, 2.0, 3.0, 4.0 :: Double]
      vVec = VS.fromList [5.0, 6.0, 7.0, 8.0 :: Double]
      -- 2.5 * (1*5 + 2*6 + 3*7 + 4*8) = 2.5 * 70 = 175.0
      compiledPtrFn :: JanusCCSE Double -> JanusCCSE (Ptr Double) -> JanusCCSE (Ptr Double) -> JanusCMCSE (JanusCCSE Double)
      compiledPtrFn = compileTensorPtrs defaultCompileConfig emptyDimEnv scaledDot
  VS.unsafeWith uVec $ \pU ->
    VS.unsafeWith vVec $ \pV -> do
      gotC <- withJanusC @PortableC bCfg compiledPtrFn (\fn -> fn 2.5 pU pV)
      assertBool ("expected scaledDot C = 175.0, got " <> show gotC) (abs (gotC - 175.0) < 1e-12)
  gotIO <- runTensorIO defaultCompileConfig emptyDimEnv scaledDot 2.5 uVec vVec
  gotCU <- runTensorCUDAIO defaultCUDACompileConfig emptyDimEnv scaledDot 2.5 uVec vVec
  assertBool ("expected scaledDot IO = 175.0, got " <> show gotIO) (abs (gotIO - 175.0) < 1e-12)
  assertBool ("expected scaledDot CUDAIO = 175.0, got " <> show gotCU) (abs (gotCU - 175.0) < 1e-12)

--------------------------------------------------------------------------------
-- 8. Native CUDA C++ Codegen Verification (`showStageCUDA`)
--------------------------------------------------------------------------------

checkCUDACodegen :: Assertion
checkCUDACodegen = do
  let gemmCu =
        showStageCUDA "tiled_gemm_f64" $ \aRaw bRaw cRaw ->
          cudaTiledMatmulKernel
            (Proxy @StandardSR)
            (Proxy @16)
            4
            8
            8
            8
            (fromVoidPtr (toVoidPtr aRaw) :: JanusCUDACSE (Ptr Double))
            (fromVoidPtr (toVoidPtr bRaw) :: JanusCUDACSE (Ptr Double))
            (fromVoidPtr (toVoidPtr cRaw) :: JanusCUDACSE (Ptr Double))
      scanCu =
        showStageCUDA "assoc_scan_lse_f64" $ \inRaw outRaw _ ->
          cudaAssocScanBlockKernel
            emptyDimEnv
            (reifyMonoid @(LogSumExp (Expr Double)))
            (Proxy @16)
            12
            (fromVoidPtr (toVoidPtr inRaw) :: JanusCUDACSE (Ptr Double))
            (fromVoidPtr (toVoidPtr outRaw) :: JanusCUDACSE (Ptr Double))
  assertBool "CUDA GEMM must emit __global__" ("__global__" `isInfixOf` gemmCu)
  assertBool "CUDA GEMM must emit __shared__" ("__shared__" `isInfixOf` gemmCu)
  assertBool "CUDA GEMM must emit __syncthreads" ("__syncthreads" `isInfixOf` gemmCu)
  assertBool "CUDA AssocScan must emit __shared__" ("__shared__" `isInfixOf` scanCu)
  assertBool "CUDA AssocScan must emit __syncthreads" ("__syncthreads" `isInfixOf` scanCu)

--------------------------------------------------------------------------------
-- 9. DejaFu Property Tests for GPU Kernels (`CUDADejaFuM`)
--------------------------------------------------------------------------------

law_cudaDejaFuKernels :: Property
law_cudaDejaFuKernels = withTests 20 . property $ do
  -- Randomized 3x4 * 4x3 matmul, 8-elem AssocScan, and 6-elem atomic Scatter under DejaFu!
  aList <- forAll $ Gen.list (Range.singleton 12) (Gen.double (Range.linearFrac (-5) 5))
  bList <- forAll $ Gen.list (Range.singleton 12) (Gen.double (Range.linearFrac (-5) 5))
  useNonPreemptive <- forAll Gen.bool
  let cuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaTileDim = 2}
      mm ::
        Tab (IxProd (IxFin 3) (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
      mm = matmul
      aVec = VS.fromList aList
      bVec = VS.fromList bList
      sched = if useNonPreemptive then roundRobinSchedNP else roundRobinSched

  -- 1) Tiled shared-memory GPU matmul under DejaFu
  vIO <- evalIO $ runTensorIO defaultCompileConfig emptyDimEnv mm aVec bVec
  (eDF, (), _) <- evalIO $ runTensorCUDADejaFuWith sched defaultMemType () cuCfg emptyDimEnv mm aVec bVec
  case eDF of
    Left cond -> fail ("CUDADejaFu tiled matmul failed: " <> show cond)
    Right vDF -> assert (approxVec 1e-10 vIO vDF)

  -- 2) Shared-memory block LogSumExp reduction kernel directly under CUDADejaFuM
  let vec = VS.fromList (take 8 aList)
  (eRed, (), _) <- evalIO $
    VS.unsafeWith vec $ \srcP ->
      allocaAligned @Double 1 $ \outP ->
        let lcfg =
              CUlaunchConfig
                { _cuLaunchConfigGridDimX = 1,
                  _cuLaunchConfigGridDimY = 1,
                  _cuLaunchConfigGridDimZ = 1,
                  _cuLaunchConfigBlockDimX = 8,
                  _cuLaunchConfigBlockDimY = 1,
                  _cuLaunchConfigBlockDimZ = 1,
                  _cuLaunchConfigSharedMemBytes = 0,
                  _cuLaunchConfigStream = CUstream FPtr.nullPtr
                }
         in do
              (r, s1, tr) <-
                launchCUDADejaFuMWith
                  sched
                  defaultMemType
                  ()
                  lcfg
                  (cudaReduceBlockKernel @Double @8 @CUDADejaFuM @CUDADejaFu emptyDimEnv (reifyMonoid @(LogSumExp (Expr Double))) (Proxy @8) 8 (CUDADejaFu srcP) (CUDADejaFu outP))
              vOut <- FS.peekElemOff outP 0
              pure (fmap (const vOut) r, s1, tr)
  let maxA = maximum (take 8 aList)
      expectedLSE = maxA + log (sum [exp (x - maxA) | x <- take 8 aList])
  case eRed of
    Left cond -> fail ("CUDADejaFu LogSumExp block reduce failed: " <> show cond)
    Right gotLSE -> assert (abs (gotLSE - expectedLSE) <= 1e-10 + 1e-10 * abs expectedLSE)

--------------------------------------------------------------------------------
-- 10. DejaFu Property Tests for Parallel CPU Kernels (`ParallelDejaFuM`)
--------------------------------------------------------------------------------

law_cpuParallelDejaFu :: Property
law_cpuParallelDejaFu = withTests 20 . property $ do
  xsList <- forAll $ Gen.list (Range.singleton 12) (Gen.double (Range.linearFrac (-10) 10))
  nWorkers <- forAll $ Gen.int (Range.linear 2 4)
  let parCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}
      -- Parallel atomic scatter-add into 3 buckets + elementwise transform
      prog :: Tab (IxFin 12) (Expr Double) -> Tab (IxFin 3) (Expr Double)
      prog xs =
        let scattered = scatterAdd @(IxFin 3) @(IxFin 12) (\(IxOrd jOrd) -> IxOrd (remT jOrd 3)) (\j -> (xs ! j) * 2.0)
         in forIx (\i -> (scattered ! i) + 1.0)
      xsVec = VS.fromList xsList
  vIO <- evalIO $ runTensorIO (parCfg {ccUseParallel = False}) emptyDimEnv prog xsVec
  (eDF, _) <- evalIO $ runTensorDejaFu parCfg nWorkers emptyDimEnv prog xsVec
  case eDF of
    Left cond -> fail ("ParallelDejaFu failed: " <> show cond)
    Right vDF -> assert (approxVec 1e-10 vIO vDF)

--------------------------------------------------------------------------------
-- 11. NIterate & Heterogeneous (:&:) Multi-Output Parity (IO / C / CUDAIO / DejaFu)
--------------------------------------------------------------------------------

checkIterateAndMultiOutParity :: Assertion
checkIterateAndMultiOutParity = do
  bCfg <- getBuildCfg
  let cClassic = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True, ccILPConfig = greedyCPUILPConfig}
      cILP = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True, ccILPConfig = defaultCPUILPConfig}
      cuClassic = defaultCUDACompileConfig {cudaBlockSize = 8, cudaTileDim = 2, cudaSingleKernel = True, cudaILPConfig = greedyGPUILPConfig}
      cuILP = defaultCUDACompileConfig {cudaBlockSize = 8, cudaTileDim = 2, cudaSingleKernel = True, cudaILPConfig = defaultGPUILPConfig}

      -- Program A: NIterate with LICM (choleskySolve on invariant SPD matrix) + valueAndGrad inside step
      iterProg ::
        Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double) ->
        Tab (IxFin 3) (Expr Double) ->
        Tab (IxFin 3) (Expr Double) ->
        Tab (IxFin 3) (Expr Double) :&: Tab (IxProd (IxDyn "Steps") (IxFin 1)) (Expr Double)
      iterProg aMat bIn x0 =
        let stepFn ::
              Expr Int64 ->
              HNodesDSL '[ '(IxProd (IxFin 3) (IxFin 3), Double), '(IxFin 3, Double)] ->
              Tab (IxFin 3) (Expr Double) ->
              Tab (IxSum (IxFin 3) (IxFin 1)) (Expr Double)
            stepFn _t (HTCons aCtx (HTCons bCtx HTNil)) xCur =
              let xStar = choleskySolve aCtx bCtx
                  (lossVal, g) =
                    valueAndGrad
                      (\x -> 0.5 * sumIx @(IxFin 3) (\i -> let d = (x ! i) - (xStar ! i) in d * d))
                      xCur
                  xNext = forIx @(IxFin 3) (\i -> (xCur ! i) - 0.35 * (g ! i))
               in concatTab xNext (tabFromList @(IxFin 1) [lossVal])
            (xFin, diags) =
              iterateStepsWithHNodes @(IxDyn "Steps")
                stepFn
                (HTCons aMat (HTCons bIn HTNil))
                x0
         in xFin :&: diags

      aVec = VS.fromList [4.0, 1.0, 0.2, 1.0, 3.5, -0.3, 0.2, -0.3, 2.8 :: Double]
      bVec = VS.fromList [1.5, -2.0, 0.7 :: Double]
      x0Vec = VS.fromList [0.0, 0.0, 0.0 :: Double]

  -- Check both Steps = 5 and edge case Steps = 0
  forM_ [5, 0 :: Int] $ \nSt -> do
    let dEnv = bindDim "Steps" nSt emptyDimEnv
    refX :&: refD <- runTensorMultiIO defaultCompileConfig dEnv iterProg aVec bVec x0Vec
    cClX :&: cClD <- runTensorMultiC bCfg cClassic dEnv iterProg aVec bVec x0Vec
    cIlX :&: cIlD <- runTensorMultiC bCfg cILP dEnv iterProg aVec bVec x0Vec
    cuClX :&: cuClD <- runTensorMultiCUDAIO cuClassic dEnv iterProg aVec bVec x0Vec
    cuIlX :&: cuIlD <- runTensorMultiCUDAIO cuILP dEnv iterProg aVec bVec x0Vec
    (eDf, _) <- runTensorMultiCUDADejaFu cuClassic dEnv iterProg aVec bVec x0Vec
    dfX :&: dfD <- either (\c -> assertFailure ("NIterate CUDADejaFu failed: " <> show c)) pure eDf
    assertVecApprox ("NIterate C-Classic X (steps=" <> show nSt <> ")") 1e-10 refX cClX
    assertVecApprox ("NIterate C-Classic D (steps=" <> show nSt <> ")") 1e-10 refD cClD
    assertVecApprox ("NIterate C-ILP X (steps=" <> show nSt <> ")") 1e-10 refX cIlX
    assertVecApprox ("NIterate C-ILP D (steps=" <> show nSt <> ")") 1e-10 refD cIlD
    assertVecApprox ("NIterate CUDAIO-Classic X (steps=" <> show nSt <> ")") 1e-10 refX cuClX
    assertVecApprox ("NIterate CUDAIO-Classic D (steps=" <> show nSt <> ")") 1e-10 refD cuClD
    assertVecApprox ("NIterate CUDAIO-ILP X (steps=" <> show nSt <> ")") 1e-10 refX cuIlX
    assertVecApprox ("NIterate CUDAIO-ILP D (steps=" <> show nSt <> ")") 1e-10 refD cuIlD
    assertVecApprox ("NIterate CUDADejaFu X (steps=" <> show nSt <> ")") 1e-10 refX dfX
    assertVecApprox ("NIterate CUDADejaFu D (steps=" <> show nSt <> ")") 1e-10 refD dfD

  -- Program B: heterogeneous (:&:) outputs (Double, Float, Int64, Word64) + passthrough NInput + duplicate digest
  let multiProg ::
        Tab (IxFin 6) (Expr Double) ->
        Tab (IxFin 6) (Expr Float) ->
        Tab (IxFin 6) (Expr Double)
          :&: Tab (IxFin 6) (Expr Double)
          :&: Tab (IxFin 6) (Expr Double)
          :&: Tab (IxFin 6) (Expr Float)
          :&: Tab (IxFin 6) (Expr Int64)
          :&: Tab (IxFin 6) (Expr Word64)
      multiProg xs ys =
        let doubled = letTab (forIx @(IxFin 6) (\i -> (xs ! i) * 2.0 + 1.0))
            ysScaled = forIx @(IxFin 6) (\i -> (ys ! i) * 3.0 - 0.5)
            ints = forIx @(IxFin 6) (\i -> ixOrd i * 10 + 7)
            wordsOut = forIx @(IxFin 6) (\i -> castT (ixOrd i + 1) :: Expr Word64)
         in xs :&: doubled :&: doubled :&: ysScaled :&: ints :&: wordsOut
      xsIn = VS.fromList [1.0, -2.5, 3.25, 0.0, 4.5, -1.25 :: Double]
      ysIn = VS.fromList [0.5, 1.5, -2.0, 3.0, 0.25, -0.75 :: Float]
  r0 :&: r1 :&: r2 :&: r3 :&: r4 :&: r5 <- runTensorMultiIO defaultCompileConfig emptyDimEnv multiProg xsIn ysIn
  forM_
    [ ("C-Classic", runTensorMultiC bCfg cClassic emptyDimEnv multiProg xsIn ysIn),
      ("C-ILP", runTensorMultiC bCfg cILP emptyDimEnv multiProg xsIn ysIn),
      ("CUDAIO-Classic", runTensorMultiCUDAIO cuClassic emptyDimEnv multiProg xsIn ysIn),
      ("CUDAIO-ILP", runTensorMultiCUDAIO cuILP emptyDimEnv multiProg xsIn ysIn)
    ]
    $ \(lbl, act) -> do
      o0 :&: o1 :&: o2 :&: o3 :&: o4 :&: o5 <- act
      assertVecApprox (lbl <> " passthrough Double") 1e-12 r0 o0
      assertVecApprox (lbl <> " dup1 Double") 1e-12 r1 o1
      assertVecApprox (lbl <> " dup2 Double") 1e-12 r2 o2
      assertVecApprox (lbl <> " Float") 1e-5 (VS.map realToFrac r3) (VS.map realToFrac o3)
      assertEqual (lbl <> " Int64") r4 o4
      assertEqual (lbl <> " Word64") r5 o5
  (eMultiDF, _) <- runTensorMultiCUDADejaFu cuClassic emptyDimEnv multiProg xsIn ysIn
  d0 :&: d1 :&: d2 :&: d3 :&: d4 :&: d5 <- either (\c -> assertFailure ("MultiOut CUDADejaFu failed: " <> show c)) pure eMultiDF
  assertVecApprox "CUDADejaFu passthrough Double" 1e-12 r0 d0
  assertVecApprox "CUDADejaFu dup1 Double" 1e-12 r1 d1
  assertVecApprox "CUDADejaFu dup2 Double" 1e-12 r2 d2
  assertVecApprox "CUDADejaFu Float" 1e-5 (VS.map realToFrac r3) (VS.map realToFrac d3)
  assertEqual "CUDADejaFu Int64" r4 d4
  assertEqual "CUDADejaFu Word64" r5 d5

--------------------------------------------------------------------------------
-- 12. Native GPU Single-Kernel Cooperative Execution Verification
--------------------------------------------------------------------------------

checkCooperativeSingleKernelGPU :: Assertion
checkCooperativeSingleKernelGPU = do
  baseCfg <- getBuildCfg
  let baseDir = baseCfg ^. cBuildConfigCacheDir
      withFreshCache :: String -> (CBuildConfig -> FilePath -> IO a) -> IO a
      withFreshCache tag act = do
        let dir = baseDir </> ("janus_coop_sk_" <> tag)
        ex <- doesDirectoryExist dir
        when ex (removeDirectoryRecursive dir)
        createDirectoryIfMissing True dir
        let bCfg = baseCfg & cBuildConfigCacheDir .~ dir
        res <- act bCfg dir
        files <- listDirectory dir
        let cuFiles = filter (".cu" `isSuffixOf`) files
            cubinFiles = filter (".cubin" `isSuffixOf`) files
        assertEqual (tag <> ": expected 1 .cu file, got " <> show cuFiles) 1 (length cuFiles)
        assertEqual (tag <> ": expected 1 .cubin file, got " <> show cubinFiles) 1 (length cubinFiles)
        pure res

      -- Multi-stage + AssocScan + NIterate + heterogeneous (:&:) output
      coopProg ::
        Tab (IxFin 32) (Expr Double) ->
        Tab (IxFin 32) (Expr Double) :&: Tab (IxProd (IxFin 4) (IxFin 1)) (Expr Double) :&: Tab (IxFin 32) (Expr Int64)
      coopProg xs =
        let scanned = fmap getSum (assocScan (fmap Sum xs))
            stepFn t st =
              let s = sumIx @(IxFin 32) (st !) / 32.0
                  nxt = forIx @(IxFin 32) (\i -> 0.5 * (st ! i) + 0.5 * s + 0.01 * castT t)
               in concatTab nxt (tabFromList @(IxFin 1) [s])
            (finSt, diags) = iterateSteps @(IxFin 4) stepFn scanned
            idxOut = forIx @(IxFin 32) (\i -> select ((finSt ! i) .>= 0.0) (ixOrd i) (negate (ixOrd i)))
         in finSt :&: diags :&: idxOut

      -- Huge hoisted reduction (>= 2048 elements) triggering multi-SM cooperative grid reduction
      bigRedProg :: Tab (IxFin 4096) (Expr Double) -> Tab (IxFin 2) (Expr Double)
      bigRedProg xs =
        let s1 = sumIx @(IxFin 4096) (xs !)
            s2 = sumIx @(IxFin 4096) (\i -> let v = xs ! i in v * v)
         in tabFromList @(IxFin 2) [s1, s2]

      xs32 = VS.generate 32 (\k -> sin (fromIntegral k * 0.3 :: Double))
      xs4096 = VS.generate 4096 (\k -> cos (fromIntegral k * 0.01 :: Double))

  -- Verify size-32 coopProg demotes to a single-block non-cooperative kernel
  -- (gridDim = 1, __syncthreads only, zero cooperative_groups / this_grid().sync()),
  -- while multi-block bigRedProg (size 4096) emits 1 cooperative kernel with this_grid().sync().
  let natClassic = (nativeCUDACompileConfig gtx1650TiProfile) {cudaSingleKernel = True, cudaILPConfig = greedyGPUILPConfig}
      cuStages = showTensorMultiFnCUDAWithLaunch natClassic emptyDimEnv coopProg
  assertEqual ("coopProg showTensorMultiFnCUDAWithLaunch must emit 1 kernel, got " <> show (length cuStages)) 1 (length cuStages)
  let (coopLaunch, cuSrc) = case cuStages of
        [(lc, _, src)] -> (lc, src)
        _ -> error "expected 1 kernel for coopProg"
  assertEqual "size-32 coopProg must launch with gridDimX = 1" 1 (_cuLaunchConfigGridDimX coopLaunch)
  assertBool "size-32 coopProg must use __syncthreads()" ("__syncthreads()" `isInfixOf` cuSrc)
  assertBool "size-32 coopProg must NOT include cooperative_groups.h" (not ("cooperative_groups.h" `isInfixOf` cuSrc))
  assertBool "size-32 coopProg must NOT call this_grid().sync()" (not ("this_grid().sync()" `isInfixOf` cuSrc))

  let bigStages = showTensorFnCUDAWithLaunch natClassic emptyDimEnv bigRedProg
  assertEqual ("bigRedProg showTensorFnCUDAWithLaunch must emit 1 kernel, got " <> show (length bigStages)) 1 (length bigStages)
  let bigSrc = case bigStages of
        [(_, _, src)] -> src
        _ -> ""
  assertBool "multi-block bigRedProg .cu must include cooperative_groups.h" ("cooperative_groups.h" `isInfixOf` bigSrc)
  assertBool "multi-block bigRedProg .cu must call this_grid().sync()" ("this_grid().sync()" `isInfixOf` bigSrc)

  refF :&: refD :&: refI <- runTensorMultiIO defaultCompileConfig emptyDimEnv coopProg xs32
  refBig <- runTensorIO defaultCompileConfig emptyDimEnv bigRedProg xs4096

  eNative <- try @CUException $
    forM_
      [ ("greedy", greedyGPUILPConfig),
        ("ilp", defaultGPUILPConfig)
      ]
      $ \(tag, optB) -> do
        let natCfg = (nativeCUDACompileConfig gtx1650TiProfile) {cudaSingleKernel = True, cudaILPConfig = optB}
        (nLaunches, gotF :&: gotD :&: gotI) <-
          withFreshCache ("coop_" <> tag) $ \bCfg _ ->
            withCUDALaunchCount (runTensorMultiCUDA bCfg natCfg emptyDimEnv coopProg xs32)
        assertEqual ("coop_" <> tag <> ": expected exactly 1 CUDA kernel launch") 1 nLaunches
        assertVecApprox ("coop_" <> tag <> " finSt") 1e-10 refF gotF
        assertVecApprox ("coop_" <> tag <> " diags") 1e-10 refD gotD
        assertEqual ("coop_" <> tag <> " idxOut") refI gotI

        (nBigLaunches, gotBig) <-
          withFreshCache ("bigred_" <> tag) $ \bCfg _ ->
            withCUDALaunchCount (runTensorCUDA bCfg natCfg emptyDimEnv bigRedProg xs4096)
        assertEqual ("bigred_" <> tag <> ": expected exactly 1 CUDA kernel launch") 1 nBigLaunches
        assertVecApprox ("bigred_" <> tag <> " sum/sumsq") 1e-9 refBig gotBig

  case eNative of
    Left (CUException _) -> pure ()
    Right () -> pure ()

--------------------------------------------------------------------------------
-- 13. Sync-Reduction & Race-Freedom Regression Tests
--------------------------------------------------------------------------------

checkSyncReductionAndRaceFreedom :: Assertion
checkSyncReductionAndRaceFreedom = do
  bCfg <- getBuildCfg
  let countSub :: String -> String -> Int
      countSub pat str = length [() | t <- tails str, pat `isPrefixOf` t]

      natCuCfg = (nativeCUDACompileConfig gtx1650TiProfile) {cudaSingleKernel = True, cudaILPConfig = greedyGPUILPConfig}
      dfCuCfg = defaultCUDACompileConfig {cudaBlockSize = 8, cudaTileDim = 2, cudaSingleKernel = True, cudaILPConfig = greedyGPUILPConfig}
      cDefCfg = defaultCompileConfig {ccUseParallel = True, ccILPConfig = greedyCPUILPConfig}
      cParCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True, ccILPConfig = greedyCPUILPConfig}

  -- 1) TensorST with N=1 parForST_: zero barriers on both C and CUDA
  let stSize1Prog :: Tab (IxFin 4) (Expr Double) -> Tab (IxFin 4) (Expr Double)
      stSize1Prog xs = runTensorST $ do
        m <- newMTab xs
        parForST_ @(IxFin 1) $ \_ -> do
          v0 <- readMTab m (IxOrd 0)
          writeMTab m (IxOrd 0) (v0 * 2.0 + 1.0)
        freezeMTab m
      v4 = VS.fromList [1.5, -2.0, 3.0, 4.5 :: Double]
  cSrc1 <- showTensorFnC cParCfg emptyDimEnv "st_size1" stSize1Prog
  assertEqual "N=1 parForST_ C must emit 0 janus_abt_sync_grid" 0 (countSub "janus_abt_sync_grid(janus_tctx)" cSrc1)
  let cuSrc1 = concatMap (\(_, _, s) -> s) (showTensorFnCUDAWithLaunch natCuCfg emptyDimEnv stSize1Prog)
  assertEqual "N=1 parForST_ CUDA must emit 0 __syncthreads()" 0 (countSub "__syncthreads()" cuSrc1)
  assertEqual "N=1 parForST_ CUDA must emit 0 this_grid().sync()" 0 (countSub "this_grid().sync()" cuSrc1)
  r1IO <- runTensorIO cDefCfg emptyDimEnv stSize1Prog v4
  r1C <- runTensorC bCfg cParCfg emptyDimEnv stSize1Prog v4
  r1CU <- runTensorCUDAIO dfCuCfg emptyDimEnv stSize1Prog v4
  (e1DF, _) <- runTensorCUDADejaFu dfCuCfg emptyDimEnv stSize1Prog v4
  r1DF <- either (\c -> assertFailure ("N=1 parForST_ CUDADejaFu failed: " <> show c)) pure e1DF
  assertVecApprox "N=1 parForST_ C" 1e-12 r1IO r1C
  assertVecApprox "N=1 parForST_ CUDAIO" 1e-12 r1IO r1CU
  assertVecApprox "N=1 parForST_ CUDADejaFu" 1e-12 r1IO r1DF

  -- 2) TensorST with read-only whileSTM after a parallel write: barrier hoisted
  --    before the while loop (0 barriers inside while) + DejaFu race-freedom
  let stWhileROProg :: Tab (IxFin 16) (Expr Double) -> Tab (IxFin 16) (Expr Double)
      stWhileROProg xs = runTensorST $ do
        m <- newMTab xs
        parForST_ @(IxFin 16) $ \i -> do
          v <- readMTab m i
          writeMTab m i (v * 2.0 + 0.5)
        kRef <- newTRef (0 :: Expr Int64)
        accRef <- newTRef (0.0 :: Expr Double)
        whileSTM (readTRef kRef >>= \k -> pure (k .< 16)) $ do
          k <- readTRef kRef
          v <- readMTab m (IxOrd k)
          modifyTRef accRef (+ v)
          writeTRef kRef (k + 1)
        tot <- readTRef accRef
        parForST_ @(IxFin 16) $ \i -> do
          v <- readMTab m i
          writeMTab m i (v + tot * 0.1)
        freezeMTab m
      v16 = VS.generate 16 (\k -> fromIntegral (k - 7) * 0.25 + 0.5 :: Double)
      extractWhileBody :: String -> String
      extractWhileBody s =
        case dropWhile (not . ("while" `isPrefixOf`)) (tails s) of
          [] -> ""
          (w : _) ->
            let afterBrace = drop 1 (dropWhile (/= '{') w)
                go :: Int -> String -> String
                go _ [] = []
                go 0 _ = []
                go d ('{' : cs) = '{' : go (d + 1) cs
                go d ('}' : cs) = if d == 1 then "" else '}' : go (d - 1) cs
                go d (c : cs) = c : go d cs
             in go 1 afterBrace
  cSrc2 <- showTensorFnC cParCfg emptyDimEnv "st_while_ro" stWhileROProg
  assertEqual "Read-only whileSTM C must emit 0 syncs inside while body" 0 (countSub "janus_abt_sync_grid(janus_tctx)" (extractWhileBody cSrc2))
  let cuSrc2 = concatMap (\(_, _, s) -> s) (showTensorFnCUDAWithLaunch natCuCfg emptyDimEnv stWhileROProg)
  assertEqual "Read-only whileSTM CUDA must emit 0 __syncthreads() inside while body" 0 (countSub "__syncthreads()" (extractWhileBody cuSrc2))
  r2IO <- runTensorIO cDefCfg emptyDimEnv stWhileROProg v16
  r2C <- runTensorC bCfg cParCfg emptyDimEnv stWhileROProg v16
  r2CU <- runTensorCUDAIO dfCuCfg emptyDimEnv stWhileROProg v16
  (e2CPU, _) <- runTensorDejaFu cParCfg 4 emptyDimEnv stWhileROProg v16
  r2CPU <- either (\c -> assertFailure ("Read-only whileSTM CPU DejaFu failed: " <> show c)) pure e2CPU
  (e2GPU, _) <- runTensorCUDADejaFu dfCuCfg emptyDimEnv stWhileROProg v16
  r2GPU <- either (\c -> assertFailure ("Read-only whileSTM CUDA DejaFu failed: " <> show c)) pure e2GPU
  assertVecApprox "Read-only whileSTM C" 1e-11 r2IO r2C
  assertVecApprox "Read-only whileSTM CUDAIO" 1e-11 r2IO r2CU
  assertVecApprox "Read-only whileSTM CPU DejaFu" 1e-11 r2IO r2CPU
  assertVecApprox "Read-only whileSTM CUDA DejaFu" 1e-11 r2IO r2GPU

  -- 3) Consecutive same-index parForST_ of equal size N: 0 barriers between them
  let stSameIdxProg :: Tab (IxFin 16) (Expr Double) -> Tab (IxFin 16) (Expr Double)
      stSameIdxProg xs = runTensorST $ do
        m <- newMTab xs
        parForST_ @(IxFin 16) $ \i -> do
          v <- readMTab m i
          writeMTab m i (v * 3.0 + 1.0)
        parForST_ @(IxFin 16) $ \i -> do
          v <- readMTab m i
          writeMTab m i (v * 0.5 - 2.0)
        freezeMTab m
  cSrc3 <- showTensorFnC cParCfg emptyDimEnv "st_same_idx" stSameIdxProg
  assertEqual "Consecutive same-index parForST_ C must emit 0 janus_abt_sync_grid" 0 (countSub "janus_abt_sync_grid(janus_tctx)" cSrc3)
  let cuSrc3 = concatMap (\(_, _, s) -> s) (showTensorFnCUDAWithLaunch natCuCfg emptyDimEnv stSameIdxProg)
  assertEqual "Consecutive same-index parForST_ CUDA must emit 0 __syncthreads()" 0 (countSub "__syncthreads()" cuSrc3)
  r3IO <- runTensorIO cDefCfg emptyDimEnv stSameIdxProg v16
  r3C <- runTensorC bCfg cParCfg emptyDimEnv stSameIdxProg v16
  (e3CPU, _) <- runTensorDejaFu cParCfg 4 emptyDimEnv stSameIdxProg v16
  r3CPU <- either (\c -> assertFailure ("Same-index parForST_ CPU DejaFu failed: " <> show c)) pure e3CPU
  (e3GPU, _) <- runTensorCUDADejaFu dfCuCfg emptyDimEnv stSameIdxProg v16
  r3GPU <- either (\c -> assertFailure ("Same-index parForST_ CUDA DejaFu failed: " <> show c)) pure e3GPU
  assertVecApprox "Same-index parForST_ C" 1e-12 r3IO r3C
  assertVecApprox "Same-index parForST_ CPU DejaFu" 1e-12 r3IO r3CPU
  assertVecApprox "Same-index parForST_ CUDA DejaFu" 1e-12 r3IO r3GPU

  -- 4) Multi-step small ContractionTree (max dim <= blkSz & below CPU threshold):
  --    0 this_grid().sync() on CUDA and 0 janus_abt_sync_grid on C
  let smallContractProg ::
        Tab (IxProd (IxFin 3) (IxFin 4)) (Expr Double) ->
        Tab (IxProd (IxFin 4) (IxFin 2)) (Expr Double) ->
        Tab (IxProd (IxFin 2) (IxFin 3)) (Expr Double) ->
        Tab (IxProd (IxFin 3) (IxFin 3)) (Expr Double)
      smallContractProg a b c =
        let m = letTab (contract3 @StandardSR a b c)
         in forIx (\p -> (m ! p) + 1.0)
      aV = VS.generate 12 (\i -> fromIntegral (i + 1) * 0.25) :: VS.Vector Double
      bV = VS.generate 8 (\i -> fromIntegral (i + 1) * 0.5 - 1.0) :: VS.Vector Double
      cV = VS.generate 6 (\i -> fromIntegral (i + 1) * 0.3) :: VS.Vector Double
  cSrc4 <- showTensorFnC cDefCfg emptyDimEnv "small_contract3" smallContractProg
  assertEqual "Small ContractionTree C must emit 0 janus_abt_sync_grid" 0 (countSub "janus_abt_sync_grid(janus_tctx)" cSrc4)
  let cuStages4 = showTensorFnCUDAWithLaunch natCuCfg emptyDimEnv smallContractProg
      cuSrc4 = concatMap (\(_, _, s) -> s) cuStages4
  assertEqual "Small ContractionTree CUDA must emit 1 kernel" 1 (length cuStages4)
  assertEqual "Small ContractionTree CUDA must emit 0 this_grid().sync()" 0 (countSub "this_grid().sync()" cuSrc4)
  r4IO <- runTensorIO cDefCfg emptyDimEnv smallContractProg aV bV cV
  r4C <- runTensorC bCfg cDefCfg emptyDimEnv smallContractProg aV bV cV
  r4CU <- runTensorCUDAIO dfCuCfg emptyDimEnv smallContractProg aV bV cV
  (e4DF, _) <- runTensorCUDADejaFu dfCuCfg emptyDimEnv smallContractProg aV bV cV
  r4DF <- either (\c -> assertFailure ("Small ContractionTree CUDADejaFu failed: " <> show c)) pure e4DF
  assertVecApprox "Small ContractionTree C" 1e-11 r4IO r4C
  assertVecApprox "Small ContractionTree CUDAIO" 1e-11 r4IO r4CU
  assertVecApprox "Small ContractionTree CUDADejaFu" 1e-11 r4IO r4DF

  -- 5) SyncBlockSmem arena coloring & release barrier preservation in Janus.CSE.SyncOpt
  let touchSmemCross ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdSharedMem m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpBits e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        m ()
      touchSmemCross outP = do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
            nbr = iand (tid + 1) (31 :: e Int64)
        withSharedArray (Proxy @32) $ \(s :: e (Ptr Double)) -> do
          pokeElemOff s (1.0 :: e Double) tid
          syncBlock
          v <- peekElemOff s nbr
          pokeElemOff outP v gid
          syncBlockSmem
      crossGridRead :: JanusCUDACSE (Ptr Double) -> JanusCUDAMCSE ()
      crossGridRead outP = do
        ti <- ask
        let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: JanusCUDACSE Int64
        v <- peekElemOff outP (iand (gid + 1) (31 :: JanusCUDACSE Int64))
        pokeElemOff outP (v + 1.0) gid
      kRetSrc = showJanusCUDA "smem_ret" (touchSmemCross @JanusCUDAMCSE @JanusCUDACSE)
      kGridSrc =
        showJanusCUDA "smem_grid" $ \(outP :: JanusCUDACSE (Ptr Double)) -> do
          touchSmemCross outP
          syncGrid
          crossGridRead outP
          touchSmemCross outP
      kTwoSrc =
        showJanusCUDA "smem_two" $ \(outP :: JanusCUDACSE (Ptr Double)) -> do
          touchSmemCross outP
          touchSmemCross outP
      kLoopNoSyncSrc =
        showJanusCUDA "smem_loop_nosync" $ \(outP :: JanusCUDACSE (Ptr Double)) ->
          rangeM 0 (4 :: JanusCUDACSE Int64) $ \_ ->
            touchSmemCross outP
      kLoopGridSyncSrc =
        showJanusCUDA "smem_loop_gridsync" $ \(outP :: JanusCUDACSE (Ptr Double)) ->
          rangeM 0 (4 :: JanusCUDACSE Int64) $ \_ -> do
            touchSmemCross outP
            syncGrid
            crossGridRead outP
  assertEqual "SyncBlockSmem before kernel return drops release (keeps 1 intra syncBlock)" 1 (countSub "__syncthreads()" kRetSrc)
  assertEqual "SyncBlockSmem before SyncGrid drops release (keeps 2 intra syncBlocks)" 2 (countSub "__syncthreads()" kGridSrc)
  assertEqual "SyncBlockSmem before SyncGrid keeps SyncGrid for cross-block RAW" 1 (countSub "this_grid().sync()" kGridSrc)
  assertEqual "Two consecutive withSharedArray scopes coalesce via arena coloring to 1 __syncthreads()" 1 (countSub "__syncthreads()" kTwoSrc)
  assertEqual "SyncBlockSmem inside loop without other barrier preserves loop-carried WAR release (2 __syncthreads())" 2 (countSub "__syncthreads()" kLoopNoSyncSrc)
  assertEqual "SyncBlockSmem inside loop followed by SyncGrid drops release (keeps 1 intra __syncthreads())" 1 (countSub "__syncthreads()" kLoopGridSyncSrc)
  assertEqual "SyncBlockSmem inside loop followed by SyncGrid keeps SyncGrid" 1 (countSub "this_grid().sync()" kLoopGridSyncSrc)

--------------------------------------------------------------------------------
-- 12. Global Synchronization Optimization (Janus.CSE.SyncOpt)
--------------------------------------------------------------------------------

checkGlobalSyncOpt :: Assertion
checkGlobalSyncOpt = do
  bCfg <- getBuildCfg
  let countSub :: String -> String -> Int
      countSub needle hay = length (filter (needle `isPrefixOf`) (tails hay))
      mkLaunch :: Int -> Int -> CUlaunchConfig
      mkLaunch g b = CUlaunchConfig (fromIntegral g) 1 1 (fromIntegral b) 1 1 0 (CUstream FPtr.nullPtr)
      runDF :: String -> CUlaunchConfig -> CUDADejaFuM () -> IO ()
      runDF tag lcfg act = do
        (resRR, _) <- launchCUDADejaFuM lcfg act
        either (\c -> assertFailure (tag <> " CUDADejaFu (RR) failed: " <> show c)) pure resRR
        (resNP, _, _) <- launchCUDADejaFuMWith roundRobinSchedNP defaultMemType () lcfg act
        either (\c -> assertFailure (tag <> " CUDADejaFu (NP) failed: " <> show c)) pure resNP
      disjointHints g b =
        SyncOptHints
          { sohKnownGridDimX = g,
            sohMaxGridDimX = g,
            sohKnownBlockDimX = b,
            sohDisjointParams = True,
            sohSmemBudget = 16384
          }

  -- 1) Global hitting-set barrier elimination:
  --    write A; syncGrid; write B; syncGrid; read A, B (disjoint A, B) -> 1 syncGrid (not 2)
  let hsKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpBits e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      hsKernel pA pB pOut = do
        ti <- ask
        let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
            nbr = iand (gid + 1) (7 :: e Int64)
        pokeElemOff pA (10.0 :: e Double) gid
        syncGrid
        pokeElemOff pB (20.0 :: e Double) gid
        syncGrid
        a <- peekElemOff pA nbr
        b <- peekElemOff pB nbr
        pokeElemOff pOut (a + b) gid
      hsHints = disjointHints (Just 2) (Just 4)
      hsCuSrc = showJanusCUDAWithHints cudaSM80 hsHints (Just (4, 1)) False "hs_elim" (hsKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Hitting-set CUDA must eliminate 1st redundant syncGrid (keep 1)" 1 (countSub "this_grid().sync()" hsCuSrc)
  let hsHostC :: JanusCT LinuxX86_64 (Ptr Double) -> JanusCT LinuxX86_64 (Ptr Double) -> JanusCT LinuxX86_64 (Ptr Double) -> JanusCMT LinuxX86_64 ()
      hsHostC pA pB pOut =
        emitAbtGridLaunchCSEWithHints "hs_c" (mkAbtGridDims1D 2 4) hsHints (LACons pA (LACons pB (LACons pOut LANil))) $
          \(LACons gA (LACons gB (LACons gOut LANil))) -> hsKernel gA gB gOut
  hsCSrc <- showJanusAbtGrid @LinuxX86_64 "hs_c_main" hsHostC
  assertEqual "Hitting-set C (AbtGrid) must eliminate 1st redundant syncGrid (keep 1)" 1 (countSub "janus_abt_sync_grid(janus_tctx)" hsCSrc)
  allocaAligned @Double 8 $ \pA ->
    allocaAligned @Double 8 $ \pB ->
      allocaAligned @Double 8 $ \pOut -> do
        let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 hsHints) (hsKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
        runDF "Hitting-set" (mkLaunch 2 4) (optDF (CUDADejaFu pA) (CUDADejaFu pB) (CUDADejaFu pOut))
        got <- VS.generateM 8 (FS.peekElemOff pOut)
        assertVecApprox "Hitting-set DejaFu values" 1e-12 (VS.replicate 8 30.0) got

  -- 2) Same-thread grid-strided RAW elimination: 0 barriers
  let stridedKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdRange m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      stridedKernel pBuf pOut = do
        ti <- ask
        let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
            stride = toIntegral (_cudaThreadInfoGridDimX ti * _cudaThreadInfoBlockDimX ti) :: e Int64
        rangeM 0 (2 :: e Int64) $ \iv -> do
          let idx = gid + iv * stride
          pokeElemOff pBuf (3.0 :: e Double) idx
        syncGrid
        rangeM 0 (2 :: e Int64) $ \iv -> do
          let idx = gid + iv * stride
          v <- peekElemOff pBuf idx
          pokeElemOff pOut (v + 1.0) idx
      stHints = disjointHints (Just 2) (Just 4)
      stCuSrc = showJanusCUDAWithHints cudaSM80 stHints (Just (4, 1)) False "strided_raw" (stridedKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Same-thread grid-strided RAW must emit 0 this_grid().sync()" 0 (countSub "this_grid().sync()" stCuSrc)
  allocaAligned @Double 16 $ \pBuf ->
    allocaAligned @Double 16 $ \pOut -> do
      let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 stHints) (stridedKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
      runDF "Same-thread strided RAW" (mkLaunch 2 4) (optDF (CUDADejaFu pBuf) (CUDADejaFu pOut))
      got <- VS.generateM 16 (FS.peekElemOff pOut)
      assertVecApprox "Same-thread strided RAW DejaFu values" 1e-12 (VS.replicate 16 4.0) got

  -- 3) Dead write-only output barrier elimination: 0 barriers
  let deadWriteCuSrc =
        showJanusCUDAWithHints cudaSM80 (disjointHints (Just 2) (Just 4)) (Just (4, 1)) False "dead_write" $
          \(pOut :: JanusCUDACSE (Ptr Double)) (pScratch :: JanusCUDACSE (Ptr Double)) -> do
            ti <- ask
            let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: JanusCUDACSE Int64
            pokeElemOff pOut (7.0 :: JanusCUDACSE Double) gid
            syncGrid
            pokeElemOff pScratch (9.0 :: JanusCUDACSE Double) gid
  assertEqual "Dead write-only barrier must emit 0 this_grid().sync()" 0 (countSub "this_grid().sync()" deadWriteCuSrc)

  -- 4) Thread-guarded load sinking:
  --    if (tid == 0) smem[0] = v; syncBlock; x = smem[0]; if (tid == 0) out[0] = x; -> 0 __syncthreads()
  let sinkKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdSharedMem m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpEq e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        m ()
      sinkKernel pOut = do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        withSharedArray (Proxy @4) $ \(smem :: e (Ptr Double)) -> do
          whenM_ (tid `eq` 0) $
            pokeElemOff smem (42.0 :: e Double) 0
          syncBlock
          x <- peekElemOff smem 0
          whenM_ (tid `eq` 0) $
            pokeElemOff pOut x 0
      sinkHints = disjointHints (Just 1) (Just 4)
      sinkCuSrc = showJanusCUDAWithHints cudaSM80 sinkHints (Just (4, 1)) False "load_sink" (sinkKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Thread-guarded load sinking must emit 0 __syncthreads()" 0 (countSub "__syncthreads()" sinkCuSrc)
  allocaAligned @Double 4 $ \pOut -> do
    let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 sinkHints) (sinkKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
    runDF "Thread-guarded load sinking" (mkLaunch 1 4) (optDF (CUDADejaFu pOut))
    v0 <- FS.peekElemOff pOut 0
    assertVecApprox "Thread-guarded load sinking value" 1e-12 (VS.singleton 42.0) (VS.singleton v0)

  -- 5) Shared-memory arena coloring + ASAP barrier coalescing:
  --    Two independent reductions (3 syncBlock/syncBlockSmem unoptimized) -> 1 __syncthreads()
  let twoRedKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdSharedMem m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpEq e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      twoRedKernel pX pY pOut = do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        withSharedArray (Proxy @4) $ \(s1 :: e (Ptr Double)) -> do
          vx <- peekElemOff pX tid
          pokeElemOff s1 vx tid
          syncBlock
          whenM_ (tid `eq` 0) $ do
            a0 <- peekElemOff s1 0
            a1 <- peekElemOff s1 1
            a2 <- peekElemOff s1 2
            a3 <- peekElemOff s1 3
            pokeElemOff pOut (a0 + a1 + a2 + a3) 0
          syncBlockSmem
        withSharedArray (Proxy @4) $ \(s2 :: e (Ptr Double)) -> do
          vy <- peekElemOff pY tid
          pokeElemOff s2 vy tid
          syncBlock
          whenM_ (tid `eq` 0) $ do
            b0 <- peekElemOff s2 0
            b1 <- peekElemOff s2 1
            b2 <- peekElemOff s2 2
            b3 <- peekElemOff s2 3
            pokeElemOff pOut (b0 + b1 + b2 + b3) 1
          syncBlockSmem
      redHints = disjointHints (Just 1) (Just 4)
      redCuSrc = showJanusCUDAWithHints cudaSM80 redHints (Just (4, 1)) False "two_red" (twoRedKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Two independent smem reductions must coalesce to 1 __syncthreads()" 1 (countSub "__syncthreads()" redCuSrc)
  allocaAligned @Double 4 $ \pX ->
    allocaAligned @Double 4 $ \pY ->
      allocaAligned @Double 2 $ \pOut -> do
        forM_ [0 .. 3] $ \i -> do
          FS.pokeElemOff pX i (fromIntegral (i + 1))
          FS.pokeElemOff pY i (fromIntegral ((i + 1) * 10))
        let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 redHints) (twoRedKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
        runDF "Coalesced two reductions" (mkLaunch 1 4) (optDF (CUDADejaFu pX) (CUDADejaFu pY) (CUDADejaFu pOut))
        got <- VS.generateM 2 (FS.peekElemOff pOut)
        assertVecApprox "Coalesced two reductions values" 1e-12 (VS.fromList [10.0, 100.0]) got

  -- 6) SyncGrid -> SyncBlock scope downgrading:
  --    Block-0-only producer and consumer (idx < 4 with knownBlockDimX = Just 8) separated by syncGrid
  --    -> 0 this_grid().sync() and 1 __syncthreads()
  let downgradeKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpOrd e Int64,
          ExpBits e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      downgradeKernel pBuf pOut = do
        ti <- ask
        let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
        whenM_ (gid `lt` 4) $
          pokeElemOff pBuf (5.0 :: e Double) gid
        syncGrid
        whenM_ (gid `lt` 4) $ do
          v <- peekElemOff pBuf (iand (gid + 1) 3)
          pokeElemOff pOut (v + 2.0) gid
      dgHints = disjointHints (Just 2) (Just 8)
      dgCuSrc = showJanusCUDAWithHints cudaSM80 dgHints (Just (8, 1)) False "dg_block0" (downgradeKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Block-0-only producer/consumer must emit 0 this_grid().sync()" 0 (countSub "this_grid().sync()" dgCuSrc)
  assertEqual "Block-0-only producer/consumer must downgrade to 1 __syncthreads()" 1 (countSub "__syncthreads()" dgCuSrc)
  allocaAligned @Double 4 $ \pBuf ->
    allocaAligned @Double 4 $ \pOut -> do
      let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 dgHints) (downgradeKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
      runDF "SyncGrid -> SyncBlock downgrade" (mkLaunch 2 8) (optDF (CUDADejaFu pBuf) (CUDADejaFu pOut))
      got <- VS.generateM 4 (FS.peekElemOff pOut)
      assertVecApprox "SyncGrid -> SyncBlock downgrade values" 1e-12 (VS.replicate 4 7.0) got

  -- 7) Loop-carried safety & hoisting:
  --    (a) Single-buffered Jacobi loop preserves BOTH barriers (verified race-free by DejaFu)
  let jacobiKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdRange m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpBits e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      jacobiKernel pBuf pOut = do
        ti <- ask
        let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
            nbr = iand (gid + 1) 7
        pokeElemOff pBuf (1.0 :: e Double) gid
        syncGrid
        rangeM 0 (3 :: e Int64) $ \_ -> do
          v <- peekElemOff pBuf nbr
          syncGrid
          pokeElemOff pBuf (v + 1.0) gid
          syncGrid
        fin <- peekElemOff pBuf gid
        pokeElemOff pOut fin gid
      jacHints = disjointHints (Just 2) (Just 4)
      jacCuSrc = showJanusCUDAWithHints cudaSM80 jacHints (Just (4, 1)) False "jacobi_loop" (jacobiKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Single-buffered Jacobi loop must preserve pre-loop + 2 in-loop syncGrids (3 total)" 3 (countSub "this_grid().sync()" jacCuSrc)
  allocaAligned @Double 8 $ \pBuf ->
    allocaAligned @Double 8 $ \pOut -> do
      let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 jacHints) (jacobiKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
      runDF "Jacobi loop soundness" (mkLaunch 2 4) (optDF (CUDADejaFu pBuf) (CUDADejaFu pOut))
      got <- VS.generateM 8 (FS.peekElemOff pOut)
      assertVecApprox "Jacobi loop values" 1e-12 (VS.replicate 8 4.0) got

  --    (b) Read-only loop after write keeps pre-loop barrier (drops internal)
  let roLoopCuSrc =
        showJanusCUDAWithHints cudaSM80 jacHints (Just (4, 1)) False "ro_loop" $
          \(pBuf :: JanusCUDACSE (Ptr Double)) (pOut :: JanusCUDACSE (Ptr Double)) -> do
            ti <- ask
            let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: JanusCUDACSE Int64
                nbr = iand (gid + 1) 7
            pokeElemOff pBuf (2.0 :: JanusCUDACSE Double) gid
            syncGrid
            rangeM 0 (4 :: JanusCUDACSE Int64) $ \_ -> do
              syncGrid
              v <- peekElemOff pBuf nbr
              pokeElemOff pOut v gid
  assertEqual "Read-only loop after write keeps cheaper pre-loop syncGrid and drops in-loop syncGrid" 1 (countSub "this_grid().sync()" roLoopCuSrc)

  --    (c) Non-empty loop ending with syncGrid drops duplicate post-loop syncGrid
  let postLoopCuSrc =
        showJanusCUDAWithHints cudaSM80 jacHints (Just (4, 1)) False "post_loop" $
          \(pBuf :: JanusCUDACSE (Ptr Double)) (pOut :: JanusCUDACSE (Ptr Double)) -> do
            ti <- ask
            let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: JanusCUDACSE Int64
                nbr = iand (gid + 1) 7
            rangeM 0 (3 :: JanusCUDACSE Int64) $ \_ -> do
              pokeElemOff pBuf (3.0 :: JanusCUDACSE Double) gid
              syncGrid
            syncGrid
            v <- peekElemOff pBuf nbr
            pokeElemOff pOut v gid
  assertEqual "Non-empty loop ending with syncGrid drops duplicate post-loop syncGrid" 1 (countSub "this_grid().sync()" postLoopCuSrc)

  -- 8) CPU C (AbtGrid) BLIS shared-panel acquire/release & Tensor multi-stage GEMM+reduce
  let blisHostC :: JanusCT LinuxX86_64 (Ptr (Ptr Word8)) -> JanusCT LinuxX86_64 (Ptr Double) -> JanusCMT LinuxX86_64 ()
      blisHostC pSlot pOut =
        emitAbtGridLaunchCSEWithHints "blis_panel" (mkAbtGridDims1D 4 1) (disjointHints Nothing (Just 1)) (LACons pSlot (LACons pOut LANil)) $
          \(LACons gSlot (LACons gOut LANil)) -> do
            ti <- ask
            let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: JanusAbtGridCCSE LinuxX86_64 Int64
            whenM_ (gid `eq` 0) $ do
              raw <- scratchAcquire (64 :: JanusAbtGridCCSE LinuxX86_64 Int64)
              poke gSlot (fromVoidPtr raw)
            syncGrid
            syncGrid
            pPanelRaw <- peek gSlot
            let pPanel = fromVoidPtr (toVoidPtr pPanelRaw) :: JanusAbtGridCCSE LinuxX86_64 (Ptr Double)
            rangeM 0 (2 :: JanusAbtGridCCSE LinuxX86_64 Int64) $ \_ -> do
              pokeElemOff pPanel (1.0 :: JanusAbtGridCCSE LinuxX86_64 Double) gid
              syncGrid
            v <- peekElemOff pPanel (iand (gid + 1) 3)
            pokeElemOff gOut v gid
            syncGrid
            whenM_ (gid `eq` 0) $ do
              pRel <- peek gSlot
              scratchRelease (toVoidPtr pRel)
  blisCSrc <- showJanusAbtGrid @LinuxX86_64 "blis_panel_main" blisHostC
  assertEqual "BLIS panel C must collapse duplicate acquire syncGrid (3 total: acquire, loop, pre-release)" 3 (countSub "janus_abt_sync_grid(janus_tctx)" blisCSrc)

  let cParCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}
      gemmRedProg :: Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) -> Tab (IxProd (IxFin 8) (IxFin 8)) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      gemmRedProg a b =
        let m = letTab (matmul a b)
         in forIx (\i -> sumIx @(IxFin 8) (\j -> m ! IxPair i j))
      a8 = VS.generate 64 (\i -> fromIntegral ((i `mod` 7) + 1) * 0.25) :: VS.Vector Double
      b8 = VS.generate 64 (\i -> fromIntegral ((i `mod` 5) + 1) * 0.5 - 1.0) :: VS.Vector Double
  rIO <- runTensorIO cParCfg emptyDimEnv gemmRedProg a8 b8
  rC <- runTensorC bCfg cParCfg emptyDimEnv gemmRedProg a8 b8
  (eDF, _) <- runTensorDejaFu cParCfg 4 emptyDimEnv gemmRedProg a8 b8
  rDF <- either (\c -> assertFailure ("GEMM+reduce CPU DejaFu failed: " <> show c)) pure eDF
  assertVecApprox "GEMM+reduce C vs IO" 1e-11 rIO rC
  assertVecApprox "GEMM+reduce CPU DejaFu vs IO" 1e-11 rIO rDF

  -- 9) Non-zero scratchpad base offsets & conditional upper-bound refinement:
  --    Two sub-buffers at arg_1 + 3264 and arg_1 + 8832 accessed with same-thread grid-strided indices
  --    must emit 0 this_grid().sync(); shifted +8 byte offset must preserve 1 this_grid().sync().
  let scratchOffKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdRange m e,
          CmdStorable m e Double,
          ExpPtr e Word8,
          JanusTyped e Word8,
          JanusTyped e Double,
          ExpPtrCast e,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpOrd e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Word8) ->
        e (Ptr Double) ->
        m ()
      scratchOffKernel pScratch pOut = do
        ti <- ask
        let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
            stride = toIntegral (_cudaThreadInfoGridDimX ti * _cudaThreadInfoBlockDimX ti) :: e Int64
            pA = fromVoidPtr (toVoidPtr (ptrAdd pScratch (3264 :: e Int64))) :: e (Ptr Double)
            pB = fromVoidPtr (toVoidPtr (ptrAdd pScratch (8832 :: e Int64))) :: e (Ptr Double)
        rangeM 0 (2 :: e Int64) $ \iv -> do
          let idx = gid + iv * stride
          whenM_ (idx `lt` 16) $ do
            pokeElemOff pA (6.0 :: e Double) idx
            pokeElemOff pB (1.0 :: e Double) idx
        syncGrid
        rangeM 0 (2 :: e Int64) $ \iv -> do
          let idx = gid + iv * stride
          whenM_ (idx `lt` 16) $ do
            va <- peekElemOff pA idx
            vb <- peekElemOff pB idx
            pokeElemOff pOut (va + vb) idx
      scHints = disjointHints (Just 2) (Just 4)
      scCuSrc = showJanusCUDAWithHints cudaSM80 scHints (Just (4, 1)) False "scratch_off" (scratchOffKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Non-zero scratchpad offset same-thread RAW must emit 0 this_grid().sync()" 0 (countSub "this_grid().sync()" scCuSrc)
  allocaAligned @Word8 16384 $ \pSc ->
    allocaAligned @Double 16 $ \pOut -> do
      let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 scHints) (scratchOffKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
      runDF "Scratchpad offset same-thread" (mkLaunch 2 4) (optDF (CUDADejaFu pSc) (CUDADejaFu pOut))
      got <- VS.generateM 16 (FS.peekElemOff pOut)
      assertVecApprox "Scratchpad offset same-thread values" 1e-12 (VS.replicate 16 7.0) got

  let shiftedScratchCuSrc =
        showJanusCUDAWithHints cudaSM80 scHints (Just (4, 1)) False "scratch_shifted" $
          \(pScratch :: JanusCUDACSE (Ptr Word8)) (pOut :: JanusCUDACSE (Ptr Double)) -> do
            ti <- ask
            let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: JanusCUDACSE Int64
                pA = fromVoidPtr (toVoidPtr (ptrAdd pScratch (3264 :: JanusCUDACSE Int64))) :: JanusCUDACSE (Ptr Double)
                pShifted = fromVoidPtr (toVoidPtr (ptrAdd pScratch (3272 :: JanusCUDACSE Int64))) :: JanusCUDACSE (Ptr Double)
            pokeElemOff pA (6.0 :: JanusCUDACSE Double) gid
            syncGrid
            v <- peekElemOff pShifted gid
            pokeElemOff pOut v gid
  assertEqual "Shifted +8B scratchpad offset must soundly preserve 1 this_grid().sync()" 1 (countSub "this_grid().sync()" shiftedScratchCuSrc)

  -- 10) CPU AbtGrid balanced-remainder chunk partitioning (gridRangeNoSync pattern):
  --     Two consecutive balanced-remainder loops over the same scratchpad sub-buffer -> 0 janus_abt_sync_grid
  let balancedChunkHostC :: JanusCT LinuxX86_64 (Ptr Word8) -> JanusCT LinuxX86_64 (Ptr Double) -> JanusCMT LinuxX86_64 ()
      balancedChunkHostC pSc pOut =
        emitAbtGridLaunchCSEWithHints "bal_chunk" (mkAbtGridDims1D 4 1) (disjointHints Nothing (Just 1)) (LACons pSc (LACons pOut LANil)) $
          \(LACons gSc (LACons gOut LANil)) -> do
            ti <- ask
            let gTid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: JanusAbtGridCCSE LinuxX86_64 Int64
                nThr = toIntegral (_cudaThreadInfoGridDimX ti * _cudaThreadInfoBlockDimX ti) :: JanusAbtGridCCSE LinuxX86_64 Int64
                pBuf = fromVoidPtr (toVoidPtr (ptrAdd gSc (1024 :: JanusAbtGridCCSE LinuxX86_64 Int64))) :: JanusAbtGridCCSE LinuxX86_64 (Ptr Double)
                total = 37 :: JanusAbtGridCCSE LinuxX86_64 Int64
                nChunks = ifThenElse (total `lt` nThr) total nThr
                runBalChunk body =
                  whenM_ (gTid `lt` nChunks) $ do
                    let baseSz = total `quotient` nChunks
                        remSz = total `remainder` nChunks
                        hasExtra = gTid `lt` remSz
                        extraBefore = ifThenElse hasExtra gTid remSz
                        cLo = gTid * baseSz + extraBefore
                        cHi = cLo + baseSz + ifThenElse hasExtra 1 0
                    rangeM cLo cHi body
            runBalChunk $ \i -> pokeElemOff pBuf (11.0 :: JanusAbtGridCCSE LinuxX86_64 Double) i
            syncGrid
            runBalChunk $ \i -> do
              v <- peekElemOff pBuf i
              pokeElemOff gOut (v + 1.0) i
  balChunkCSrc <- showJanusAbtGrid @LinuxX86_64 "bal_chunk_main" balancedChunkHostC
  assertEqual "CPU AbtGrid balanced-remainder same-N RAW must emit 0 janus_abt_sync_grid" 0 (countSub "janus_abt_sync_grid(janus_tctx)" balChunkCSrc)

  -- 11) Warp-0 / lane-0 conjunction (warpId == 0 && lane == 0 ==> tid == 0) + load sinking:
  --     Drops post-reduction broadcast __syncthreads() (1 __syncthreads() instead of 2) + DejaFu passes.
  let warp0Lane0Kernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdSharedMem m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpIntegral e Int64,
          ExpEq e Int64,
          ExpOrd e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        m ()
      warp0Lane0Kernel pOut = do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
            lane = tid `remainder` 32
            warpId = tid `quotient` 32
        withSharedArray (Proxy @8) $ \(smem :: e (Ptr Double)) -> do
          whenM_ (lane `eq` 0) $
            pokeElemOff smem (1.0 :: e Double) warpId
          syncBlock
          whenM_ (warpId `eq` 0) $ do
            whenM_ (lane `lt` 2) $ do
              _ <- peekElemOff smem lane
              pure ()
            whenM_ (lane `eq` 0) $
              pokeElemOff smem (99.0 :: e Double) 0
          syncBlock
          fin <- peekElemOff smem 0
          whenM_ (gid `eq` 0) $
            pokeElemOff pOut fin 0
      wlHints = disjointHints (Just 1) (Just 64)
      wlCuSrc = showJanusCUDAWithHints cudaSM80 wlHints (Just (64, 1)) False "warp0_lane0" (warp0Lane0Kernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Warp-0/lane-0 conjunction + load sinking must drop 2nd __syncthreads() (keep 1)" 1 (countSub "__syncthreads()" wlCuSrc)
  allocaAligned @Double 4 $ \pOut -> do
    let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 wlHints) (warp0Lane0Kernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
    runDF "Warp-0/lane-0 conjunction" (mkLaunch 1 64) (optDF (CUDADejaFu pOut))
    v0 <- FS.peekElemOff pOut 0
    assertVecApprox "Warp-0/lane-0 conjunction value" 1e-12 (VS.singleton 99.0) (VS.singleton v0)

  -- 10) Bounded grid geometry (`sohMaxGridDimX`): proves blockIdx.x < maxGridDimX
  --     and downgrades syncGrid -> __syncthreads() when sohMaxGridDimX == Just 1
  --     even when sohKnownGridDimX == Nothing.
  let maxGridKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpEq e Int64,
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      maxGridKernel pBuf pOut = do
        ti <- ask
        let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
            tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        whenM_ (tid `eq` 0) $
          pokeElemOff pBuf (fromIntegral (1 :: Int) :: e Double) bid
        syncGrid
        whenM_ (tid `eq` 0) $
          pokeElemOff pBuf (2.0 :: e Double) (bid + 4)
        syncGrid
        whenM_ (tid `eq` 0) $ do
          v0 <- peekElemOff pBuf bid
          v1 <- peekElemOff pBuf (bid + 4)
          pokeElemOff pOut (v0 + v1) bid
      maxGridHints =
        SyncOptHints
          { sohDisjointParams = True,
            sohKnownBlockDimX = Just 4,
            sohKnownGridDimX = Nothing,
            sohMaxGridDimX = Just 4,
            sohSmemBudget = 49152
          }
      maxGridCu = showJanusCUDAWithHints cudaSM80 maxGridHints (Just (4, 1)) False "max_grid_bounds" (maxGridKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "sohMaxGridDimX=4 proves [0..3] disjoint from [4..7] (0 this_grid().sync())" 0 (countSub "this_grid().sync()" maxGridCu)
  let maxGrid1Hints = maxGridHints {sohMaxGridDimX = Just 1}
      maxGrid1Kernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpEq e Int64,
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      maxGrid1Kernel pBuf pOut = do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        pokeElemOff pBuf (3.0 :: e Double) tid
        syncGrid
        whenM_ (tid `eq` 0) $ do
          v <- peekElemOff pBuf 3
          pokeElemOff pOut v 0
      maxGrid1Cu = showJanusCUDAWithHints cudaSM80 maxGrid1Hints (Just (4, 1)) False "max_grid_1" (maxGrid1Kernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "sohMaxGridDimX=1 downgrades syncGrid -> 0 this_grid().sync()" 0 (countSub "this_grid().sync()" maxGrid1Cu)
  assertEqual "sohMaxGridDimX=1 preserves 1 __syncthreads() for cross-thread RAW" 1 (countSub "__syncthreads()" maxGrid1Cu)

  -- 11) Transparent-scope AnaEnv preservation + Phase B1 trailing consumer absorption:
  --     withSharedArray closes immediately after reading smem[0], while consumer
  --     `if (tx == 0) out[0] = fin` sits outside withSharedArray.
  let bcastKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdSharedMem m e,
          CmdStorable m e Double,
          MonadReader (CUDAThreadInfo e) m,
          ExpIntegralCast e Int32 Int64,
          ExpIntegral e Int64,
          ExpEq e Int64,
          ExpOrd e Int64,
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        m ()
      bcastKernel pOut = do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            lane = tid `remainder` 32
            warpId = tid `quotient` 32
        fin <- withSharedArray (Proxy @8) $ \(smem :: e (Ptr Double)) -> do
          whenM_ (lane `eq` 0) $
            pokeElemOff smem (7.0 :: e Double) warpId
          syncBlock
          whenM_ (warpId `eq` 0) $ do
            whenM_ (lane `lt` 2) $ do
              _ <- peekElemOff smem lane
              pure ()
            whenM_ (lane `eq` 0) $
              pokeElemOff smem (42.0 :: e Double) 0
          syncBlock
          peekElemOff smem 0
        whenM_ (tid `eq` 0) $
          pokeElemOff pOut fin 0
      bcastHints = disjointHints (Just 1) (Just 64)
      bcastCu = showJanusCUDAWithHints cudaSM80 bcastHints (Just (64, 1)) False "bcast_absorb" (bcastKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Phase B1 trailing consumer absorption drops broadcast __syncthreads() (keep 1)" 1 (countSub "__syncthreads()" bcastCu)
  allocaAligned @Double 4 $ \pOut -> do
    let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 bcastHints) (bcastKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
    runDF "Trailing consumer absorption" (mkLaunch 1 64) (optDF (CUDADejaFu pOut))
    v0 <- FS.peekElemOff pOut 0
    assertVecApprox "Trailing consumer absorption value" 1e-12 (VS.singleton 42.0) (VS.singleton v0)

  -- 12) Ping-pong pointer disjointness (positive) + sub-slice overflow (negative soundness)
  let pingPongKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdRange m e,
          CmdRef m e,
          CmdStorable m e Double,
          JanusTyped e (Ptr Double),
          JanusTyped e Int64,
          MonadReader (CUDAThreadInfo e) m,
          ExpCond e,
          ExpIntegralCast e Int32 Int64,
          ExpEq e Int64,
          ExpOrd e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      pingPongKernel pA pB pOut = do
        ti <- ask
        let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
        rA <- newRef pA
        rB <- newRef pB
        rangeM (0 :: e Int64) (3 :: e Int64) $ \_ -> do
          cur <- readRef rA
          nxt <- readRef rB
          -- Cross-thread read from cur (gid ^ 1 -> neighbor thread)
          let nbr = ifThenElse (gid `lt` 7) (gid + 1) 0
          v <- peekElemOff cur nbr
          -- Spurious intra-iteration barrier (cur and nxt are disjoint ping-pong buffers!)
          syncGrid
          pokeElemOff nxt (v + 1.0) gid
          -- Required loop-carried barrier before next iteration reads nxt as cur
          syncGrid
          writeRef rA nxt
          writeRef rB cur
        finPtr <- readRef rA
        fv <- peekElemOff finPtr gid
        pokeElemOff pOut fv gid
      ppHints = disjointHints (Just 2) (Just 4)
      ppCu = showJanusCUDAWithHints cudaSM80 ppHints (Just (4, 1)) False "pingpong_pos" (pingPongKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Ping-pong disjointness eliminates intra-iter syncGrid (keeps only 1)" 1 (countSub "this_grid().sync()" ppCu)
  allocaAligned @Double 8 $ \pA ->
    allocaAligned @Double 8 $ \pB ->
      allocaAligned @Double 8 $ \pOut -> do
        let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 ppHints) (pingPongKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
            expected = VS.generate 8 (\i -> fromIntegral ((i + 3) `mod` 8) + 3.0)
        forM_ [0 .. 7] $ \i -> FS.pokeElemOff pA i (fromIntegral i)
        (resRR, _) <- launchCUDADejaFuM (mkLaunch 2 4) (optDF (CUDADejaFu pA) (CUDADejaFu pB) (CUDADejaFu pOut))
        either (\c -> assertFailure ("Ping-pong positive CUDADejaFu (RR) failed: " <> show c)) pure resRR
        gotRR <- VS.generateM 8 (FS.peekElemOff pOut)
        assertVecApprox "Ping-pong positive values (RR)" 1e-12 expected gotRR
        forM_ [0 .. 7] $ \i -> FS.pokeElemOff pA i (fromIntegral i)
        (resNP, _, _) <- launchCUDADejaFuMWith roundRobinSchedNP defaultMemType () (mkLaunch 2 4) (optDF (CUDADejaFu pA) (CUDADejaFu pB) (CUDADejaFu pOut))
        either (\c -> assertFailure ("Ping-pong positive CUDADejaFu (NP) failed: " <> show c)) pure resNP
        gotNP <- VS.generateM 8 (FS.peekElemOff pOut)
        assertVecApprox "Ping-pong positive values (NP)" 1e-12 expected gotNP

  -- Negative soundness: ping-pong sub-slices of ONE buffer where an access overflows spanBytes
  let pingPongOverflowKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdRange m e,
          CmdRef m e,
          CmdStorable m e Double,
          ExpPtr e Word8,
          ExpPtrCast e,
          JanusTyped e (Ptr Double),
          JanusTyped e (Ptr Word8),
          JanusTyped e Double,
          JanusTyped e Word8,
          JanusTyped e Int64,
          MonadReader (CUDAThreadInfo e) m,
          ExpCond e,
          ExpIntegralCast e Int32 Int64,
          ExpEq e Int64,
          ExpOrd e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Word8) ->
        e (Ptr Double) ->
        m ()
      pingPongOverflowKernel pSc pOut = do
        ti <- ask
        let gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
            pA = fromVoidPtr (toVoidPtr pSc) :: e (Ptr Double)
            pB = fromVoidPtr (toVoidPtr (ptrAdd pSc (32 :: e Int64))) :: e (Ptr Double) -- span = 32 bytes (4 doubles)
        rA <- newRef pA
        rB <- newRef pB
        rangeM (0 :: e Int64) (2 :: e Int64) $ \_ -> do
          cur <- readRef rA
          nxt <- readRef rB
          -- Cross-thread read up to offset 7*8 = 56 >= 32 bytes (overflows into pB!)
          let nbr = ifThenElse (gid `lt` 7) (gid + 1) 0
          v <- peekElemOff cur nbr
          syncGrid
          whenM_ (gid `lt` 4) $
            pokeElemOff nxt (v + 1.0) gid
          syncGrid
          writeRef rA nxt
          writeRef rB cur
        whenM_ (gid `lt` 4) $ do
          finPtr <- readRef rA
          fv <- peekElemOff finPtr gid
          pokeElemOff pOut fv gid
      ppOvCu = showJanusCUDAWithHints cudaSM80 ppHints (Just (4, 1)) False "pingpong_overflow" (pingPongOverflowKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Ping-pong overflow must preserve BOTH this_grid().sync() barriers" 2 (countSub "this_grid().sync()" ppOvCu)

  -- 13) Phase B0 identical-guard coalescing + nested guard flattening -> Phase B3 coalescing
  let guardMergeKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdRef m e,
          CmdStorable m e Double,
          JanusTyped e Int64,
          MonadReader (CUDAThreadInfo e) m,
          ExpCond e,
          ExpIntegralCast e Int32 Int64,
          ExpEq e Int64,
          ExpOrd e Int64,
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      guardMergeKernel pA pB pOut = do
        ti <- ask
        let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
            tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        whenM_ (bid `eq` 0) $ do
          whenM_ (bid `eq` 0) $ do
            pokeElemOff pA (10.0 :: e Double) tid
          syncBlock
          whenM_ (tid `eq` 0) $ do
            v <- peekElemOff pA 3
            pokeElemOff pOut v 0
        offB <- letM (tid + 0)
        whenM_ (bid `eq` 0) $ do
          pokeElemOff pB (20.0 :: e Double) offB
          syncBlock
          whenM_ (tid `eq` 0) $ do
            v <- peekElemOff pB 3
            pokeElemOff pOut v 1
      gmHints = disjointHints (Just 2) (Just 4)
      gmCu = showJanusCUDAWithHints cudaSM80 gmHints (Just (4, 1)) False "guard_merge" (guardMergeKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "Phase B0 guard merge + B3 coalescing merges 2 block-0 __syncthreads() into 1" 1 (countSub "__syncthreads()" gmCu)
  allocaAligned @Double 4 $ \pA ->
    allocaAligned @Double 4 $ \pB ->
      allocaAligned @Double 4 $ \pOut -> do
        let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 gmHints) (guardMergeKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
        runDF "Phase B0 guard merge" (mkLaunch 2 4) (optDF (CUDADejaFu pA) (CUDADejaFu pB) (CUDADejaFu pOut))
        got <- VS.generateM 2 (FS.peekElemOff pOut)
        assertVecApprox "Phase B0 guard merge values" 1e-12 (VS.fromList [10.0, 20.0]) got

  -- 13b) Phase B0 negative soundness: distinct non-exact guards (ptrToWord64Expr p == 0)
  --      must NOT collide via SIOther and flatten an inner if-else branch!
  let nonExactGuardKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdStorable m e Double,
          ExpPtrWord e,
          ExpEq e Word64,
          Num (e Word64),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Word8) ->
        e (Ptr Word8) ->
        e (Ptr Double) ->
        m ()
      nonExactGuardKernel p1 p2 pOut = do
        whenM_ (ptrToWord64Expr p1 `eq` (0 :: e Word64)) $ do
          syncBlock
          ifThenElseM_
            (ptrToWord64Expr p2 `eq` (0 :: e Word64))
            (pokeElemOff pOut (1.0 :: e Double) (0 :: e Int64))
            (pokeElemOff pOut (2.0 :: e Double) (0 :: e Int64))
  allocaAligned @Word8 8 $ \pNonNull ->
    allocaAligned @Double 1 $ \pOut -> do
      let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 gmHints) (nonExactGuardKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
      runDF "Phase B0 non-exact guard soundness" (mkLaunch 1 4) (optDF (CUDADejaFu FPtr.nullPtr) (CUDADejaFu pNonNull) (CUDADejaFu pOut))
      gotVal <- FS.peekElemOff pOut 0
      assertEqual "Phase B0 must not flatten distinct ptr==0 guards" (2.0 :: Double) gotVal

  -- 14) Phase B3 barrier-absorbing ALAP wave compaction:
  --     sinks (0,1,0) diagnostic write past SyncGrid into (1,0,0), absorbing __syncthreads()!
  let alapKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdSharedMem m e,
          CmdStorable m e Double,
          JanusTyped e Int64,
          MonadReader (CUDAThreadInfo e) m,
          ExpCond e,
          ExpIntegralCast e Int32 Int64,
          ExpEq e Int64,
          ExpOrd e Int64,
          Num (e Int32),
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      alapKernel pBuf pDiag pOut = do
        ti <- ask
        let bid = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
            tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            gid = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
        withSharedArray (Proxy @4) $ \(smem :: e (Ptr Double)) -> do
          pokeElemOff smem (5.0 :: e Double) tid
          pokeElemOff pBuf (11.0 :: e Double) gid
          syncBlock
          whenM_ (bid `eq` 0) $
            whenM_ (tid `eq` 0) $ do
              sv <- peekElemOff smem 3
              pokeElemOff pDiag sv 0
          syncGrid
          let nbr = ifThenElse (gid `lt` 7) (gid + 1) 0
          gv <- peekElemOff pBuf nbr
          pokeElemOff pOut gv gid
      alapHints = disjointHints (Just 2) (Just 4)
      alapCu = showJanusCUDAWithHints cudaSM80 alapHints (Just (4, 1)) False "alap_compact" (alapKernel @JanusCUDAMCSE @JanusCUDACSE)
  assertEqual "ALAP compaction absorbs __syncthreads() into following SyncGrid (0 __syncthreads())" 0 (countSub "__syncthreads()" alapCu)
  assertEqual "ALAP compaction keeps 1 this_grid().sync()" 1 (countSub "this_grid().sync()" alapCu)
  allocaAligned @Double 8 $ \pBuf ->
    allocaAligned @Double 4 $ \pDiag ->
      allocaAligned @Double 8 $ \pOut -> do
        let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 alapHints) (alapKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
        runDF "ALAP compaction" (mkLaunch 2 4) (optDF (CUDADejaFu pBuf) (CUDADejaFu pDiag) (CUDADejaFu pOut))
        d0 <- FS.peekElemOff pDiag 0
        o0 <- FS.peekElemOff pOut 0
        assertVecApprox "ALAP compaction diag+out" 1e-12 (VS.fromList [5.0, 11.0]) (VS.fromList [d0, o0])

  -- 15) Phase B0.5 general lead-thread serial loop collapse
  let leadLoopKernel ::
        forall m e.
        ( Monad m,
          CmdSync m,
          CmdCond m e,
          CmdRef m e,
          CmdWhile m e,
          CmdStorable m e Double,
          JanusTyped e Bool,
          JanusTyped e Int64,
          MonadReader (CUDAThreadInfo e) m,
          ExpCond e,
          ExpIntegralCast e Int32 Int64,
          ExpEq e Int64,
          ExpOrd e Int64,
          Num (e Int64),
          Fractional (e Double)
        ) =>
        e (Ptr Double) ->
        e (Ptr Double) ->
        m ()
      leadLoopKernel pIn pOut = do
        ti <- ask
        let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
        rI <- newRef (0 :: e Int64)
        whileM ((0 :: e Int64) `eq` 0) $ \contRef -> do
          i <- readRef rI
          ifThenElseM_
            (i `lt` 4)
            ( do
                whenM_ (tid `eq` 0) $ do
                  v <- peekElemOff pIn i
                  pokeElemOff pOut (v + 1.0) i
                syncBlock
                writeRef rI (i + 1)
            )
            (writeRef contRef ((0 :: e Int64) `eq` 1))
        -- All threads read pOut after loop: trailing __syncthreads() must remain!
        vFin <- peekElemOff pOut tid
        pokeElemOff pIn vFin tid
      llHints = disjointHints (Just 1) (Just 4)
      llCu = showJanusCUDAWithHints cudaSM80 llHints (Just (4, 1)) False "lead_loop_collapse" (leadLoopKernel @JanusCUDAMCSE @JanusCUDACSE)
  -- The loop should be collapsed inside `if (tx == 0)` with 0 __syncthreads() inside `while`
  -- and at most 1 trailing __syncthreads() before the post-loop parallel read!
  assertBool
    ("Phase B0.5 lead-loop collapse must keep <= 1 __syncthreads(), got " <> show (countSub "__syncthreads()" llCu))
    (countSub "__syncthreads()" llCu <= 1)
  allocaAligned @Double 4 $ \pIn ->
    allocaAligned @Double 4 $ \pOut -> do
      let optDF = withCSEWithFeatures (mkCUDAFeatureMapWithHints cudaSM80 llHints) (leadLoopKernel @(CSEM CUDADejaFuM CUDADejaFu) @(CSEExp CUDADejaFu))
          expected = VS.fromList [1.0, 11.0, 21.0, 31.0]
      forM_ [0 .. 3] $ \i -> FS.pokeElemOff pIn i (fromIntegral (i * 10))
      (resRR, _) <- launchCUDADejaFuM (mkLaunch 1 4) (optDF (CUDADejaFu pIn) (CUDADejaFu pOut))
      either (\c -> assertFailure ("Phase B0.5 lead-loop collapse (RR) failed: " <> show c)) pure resRR
      gotRR <- VS.generateM 4 (FS.peekElemOff pIn)
      assertVecApprox "Phase B0.5 lead-loop collapse values (RR)" 1e-12 expected gotRR
      forM_ [0 .. 3] $ \i -> FS.pokeElemOff pIn i (fromIntegral (i * 10))
      (resNP, _, _) <- launchCUDADejaFuMWith roundRobinSchedNP defaultMemType () (mkLaunch 1 4) (optDF (CUDADejaFu pIn) (CUDADejaFu pOut))
      either (\c -> assertFailure ("Phase B0.5 lead-loop collapse (NP) failed: " <> show c)) pure resNP
      gotNP <- VS.generateM 4 (FS.peekElemOff pIn)
      assertVecApprox "Phase B0.5 lead-loop collapse values (NP)" 1e-12 expected gotNP

--------------------------------------------------------------------------------
-- 13. Streamlined Sync Reductions & Concurrency Regressions
--------------------------------------------------------------------------------

checkStreamlinedSyncRegressions :: Assertion
checkStreamlinedSyncRegressions = do
  let countSub sub str = length [() | s <- tails str, sub `isPrefixOf` s]
  -- 1) 32x32 Cholesky runs serially on tid == 0 with 0 janus_abt_sync_grid
  chol32Src <- showTensorFnC defaultCompileConfig emptyDimEnv "chol32_sync" (cholesky @(IxFin 32) @Double)
  assertEqual "32x32 Cholesky C must emit 0 janus_abt_sync_grid" 0 (countSub "janus_abt_sync_grid(janus_tctx)" chol32Src)

  -- 2) Blocked 128x128 Cholesky eliminates O(N) panel potf2 barriers (<= 24 total vs 300+ previously)
  chol128Src <- showTensorFnC defaultCompileConfig emptyDimEnv "chol128_sync" (cholesky @(IxFin 128) @Double)
  let chol128Syncs = countSub "janus_abt_sync_grid(janus_tctx)" chol128Src
  assertBool
    ("Blocked 128x128 Cholesky C must emit <= 24 janus_abt_sync_grid, got " <> show chol128Syncs)
    (chol128Syncs <= 24)

  -- 3) 64x64 Float cooperative BLIS GEMM uses static panel arena (0 dynamic panel acquires inside grid kernel)
  let gemm64 :: Tab (IxProd (IxFin 64) (IxFin 64)) (Expr Float) -> Tab (IxProd (IxFin 64) (IxFin 64)) (Expr Float) -> Tab (IxProd (IxFin 64) (IxFin 64)) (Expr Float)
      gemm64 = matmul
  gemm64Src <- showTensorFnC (defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}) emptyDimEnv "gemm64_static_blis" gemm64
  -- Host-side top-level scratch arena is the ONLY janus_scratch_acquire_c call site
  -- (showTensorFnC concatenates several TUs that each re-declare the prototype);
  -- the cooperative BLIS grid kernel uses static BLIS panel slots (0 panel acquires).
  let acqCalls = countSub "= janus_scratch_acquire_c(" gemm64Src
  assertEqual
    "Cooperative BLIS grid kernel must not call janus_scratch_acquire_c (only the 1 host arena call)"
    1
    acqCalls

  -- 4) DejaFu race-freedom & parity for 1-barrier double-buffered cooperative reductions
  --    (consecutive reductions across 4 iterations of iterateTab)
  let parCfg = defaultCompileConfig {ccParallelThreshold = 1, ccUseParallel = True}
      redIterFn :: Tab (IxFin 16) (Expr Double) -> Tab (IxFin 16) (Expr Double)
      redIterFn x =
        let stepFn _ cur =
              let s1 = sumIx @(IxFin 16) (\i -> cur ! i)
                  s2 = sumIx @(IxFin 16) (\i -> (cur ! i) * (cur ! i))
                  nxt = forIx @(IxFin 16) (\i -> (cur ! i) * 0.5 + (s1 + s2) * 0.01)
               in concatTab nxt (tabFromList @(IxFin 1) [s1])
         in fst (iterateSteps @(IxFin 4) stepFn x)
      vIn = VS.generate 16 (\i -> fromIntegral (i + 1) * 0.1 :: Double)
  refVal <- runTensorIO defaultCompileConfig emptyDimEnv redIterFn vIn
  (eDF, _) <- runTensorDejaFu parCfg 4 emptyDimEnv redIterFn vIn
  case eDF of
    Left cond -> assertFailure ("1-barrier double-buffered reduction DejaFu failed: " <> show cond)
    Right gotDF -> assertVecApprox "1-barrier double-buffered reduction DejaFu parity" 1e-10 refVal gotDF

  -- 5) spanCoalesceableSerialST: dead-after-run TRef coalesces (positive) while
  --    live-after-run TRef stays outside serial block (negative soundness), verified on CUDADejaFu!
  let stDeadRefFn :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      stDeadRefFn xs = runTensorST $ do
        buf <- newMTab xs
        iRef <- newTRef (0 :: Expr Int64)
        whileSTM (readTRef iRef >>= \i -> pure (i .< 4)) $ do
          i <- readTRef iRef
          v <- readMTab buf (IxOrd i)
          writeMTab buf (IxOrd i) (v + 10.0)
          writeTRef iRef (i + 1)
        -- iRef is dead here; parForST_ reads buf
        parForST_ @(IxFin 8) $ \j -> do
          v <- readMTab buf j
          writeMTab buf j (v * 2.0)
        freezeMTab buf
      stLiveRefFn :: Tab (IxFin 8) (Expr Double) -> Tab (IxFin 8) (Expr Double)
      stLiveRefFn xs = runTensorST $ do
        buf <- newMTab xs
        iRef <- newTRef (0 :: Expr Int64)
        sumRef <- newTRef (0.0 :: Expr Double)
        whileSTM (readTRef iRef >>= \i -> pure (i .< 4)) $ do
          i <- readTRef iRef
          v <- readMTab buf (IxOrd i)
          writeMTab buf (IxOrd i) (v + 10.0)
          modifyTRef sumRef (+ v)
          writeTRef iRef (i + 1)
        -- sumRef is LIVE here (read after whileSTM and used in parForST_)!
        tot <- readTRef sumRef
        parForST_ @(IxFin 8) $ \j -> do
          v <- readMTab buf j
          writeMTab buf j (v + tot)
        freezeMTab buf
      v8 = VS.generate 8 (\i -> fromIntegral (i + 1) :: Double)
      cuCfg8 = defaultCUDACompileConfig {cudaBlockSize = 8}
  let deadCu = concatMap (\(_, _, s) -> s) (showTensorFnCUDAWithLaunch cuCfg8 emptyDimEnv stDeadRefFn)
  assertBool
    ("spanCoalesceableSerialST dead-ref CUDA must emit <= 2 __syncthreads(), got " <> show (countSub "__syncthreads()" deadCu))
    (countSub "__syncthreads()" deadCu <= 2)
  refDead <- runTensorIO defaultCompileConfig emptyDimEnv stDeadRefFn v8
  (eDeadDF, _) <- runTensorCUDADejaFu cuCfg8 emptyDimEnv stDeadRefFn v8
  case eDeadDF of
    Left cond -> assertFailure ("spanCoalesceableSerialST dead-ref CUDADejaFu failed: " <> show cond)
    Right gotDead -> assertVecApprox "spanCoalesceableSerialST dead-ref parity" 1e-12 refDead gotDead
  refLive <- runTensorIO defaultCompileConfig emptyDimEnv stLiveRefFn v8
  (eLiveDF, _) <- runTensorCUDADejaFu cuCfg8 emptyDimEnv stLiveRefFn v8
  case eLiveDF of
    Left cond -> assertFailure ("spanCoalesceableSerialST live-ref CUDADejaFu failed: " <> show cond)
    Right gotLive -> assertVecApprox "spanCoalesceableSerialST live-ref parity" 1e-12 refLive gotLive

  -- 6) 8-bank multi-reduction parity on CPU DejaFu & CUDADejaFu (6 independent large reductions)
  let sixRedFn :: Tab (IxFin 64) (Expr Double) -> Tab (IxFin 6) (Expr Double)
      sixRedFn xs =
        let r0 = sumIx @(IxFin 64) (\i -> xs ! i)
            r1 = sumIx @(IxFin 64) (\i -> (xs ! i) * (xs ! i))
            r2 = sumIx @(IxFin 64) (\i -> (xs ! i) + 1.0)
            r3 = sumIx @(IxFin 64) (\i -> (xs ! i) * 2.0)
            r4 = sumIx @(IxFin 64) (\i -> (xs ! i) * 0.5)
            r5 = sumIx @(IxFin 64) (\i -> (xs ! i) - 1.0)
         in tabFromList @(IxFin 6) [r0, r1, r2, r3, r4, r5]
      v64 = VS.generate 64 (\i -> fromIntegral (i + 1) * 0.05 :: Double)
      cuCfgSmall = defaultCUDACompileConfig {cudaBlockSize = 8}
  refSix <- runTensorIO defaultCompileConfig emptyDimEnv sixRedFn v64
  (eSixCPU, _) <- runTensorDejaFu parCfg 4 emptyDimEnv sixRedFn v64
  case eSixCPU of
    Left cond -> assertFailure ("6-reduction CPU DejaFu failed: " <> show cond)
    Right gotSix -> assertVecApprox "6-reduction CPU DejaFu parity" 1e-10 refSix gotSix
  (eSixGPU, _) <- runTensorCUDADejaFu cuCfgSmall emptyDimEnv sixRedFn v64
  case eSixGPU of
    Left cond -> assertFailure ("6-reduction CUDADejaFu failed: " <> show cond)
    Right gotSix -> assertVecApprox "6-reduction CUDADejaFu parity" 1e-10 refSix gotSix

  -- 7) CSE dynamic-shape closed EReduce hoisting (fixes O(N^2) inlined logSumExpIx on IxDyn)
  let dynSoftmaxFn :: Tab (IxDyn "Np") (Expr Double) -> Tab (IxDyn "Np") (Expr Double)
      dynSoftmaxFn xs =
        let logW = forIx @(IxDyn "Np") (\i -> let d = (xs ! i) / 1.5 in (-0.5) * d * d)
            lse = logSumExpIx @(IxDyn "Np") (logW !)
         in forIx @(IxDyn "Np") (\i -> exp ((logW ! i) - lse))
      dEnv64 = bindDim "Np" 64 emptyDimEnv
      dEnv0 = bindDim "Np" 0 emptyDimEnv
      cuCfgDyn = defaultCUDACompileConfig {cudaBlockSize = 32, cudaSingleKernel = True}
      dynCu = concatMap (\(_, _, s) -> s) (showTensorFnCUDAWithLaunch cuCfgDyn dEnv64 dynSoftmaxFn)
  assertBool
    ("Dynamic-shape logSumExpIx must be hoisted out of NFor (expected <= 1 exp per element, no nested 64-iter exp loop); got:\n" <> take 1200 dynCu)
    (not ("< 64LL; " `isInfixOf` dynCu && countSub "exp(" dynCu >= 3))
  refDyn64 <- runTensorIO defaultCompileConfig dEnv64 dynSoftmaxFn v64
  (eDynDF, _) <- runTensorCUDADejaFu (defaultCUDACompileConfig {cudaBlockSize = 8}) (bindDim "Np" 16 emptyDimEnv) dynSoftmaxFn (VS.take 16 v64)
  refDyn16 <- runTensorIO defaultCompileConfig (bindDim "Np" 16 emptyDimEnv) dynSoftmaxFn (VS.take 16 v64)
  case eDynDF of
    Left cond -> assertFailure ("Dynamic-shape hoisted EReduce CUDADejaFu failed: " <> show cond)
    Right gotDyn -> assertVecApprox "Dynamic-shape hoisted EReduce CUDADejaFu parity" 1e-12 refDyn16 gotDyn
  refDyn0 <- runTensorIO defaultCompileConfig dEnv0 dynSoftmaxFn VS.empty
  assertEqual "Dynamic-shape N=0 empty output" 0 (VS.length refDyn0)
  gotDyn0CU <- runTensorCUDAIO cuCfgDyn dEnv0 dynSoftmaxFn VS.empty
  assertEqual "Dynamic-shape N=0 CUDAIO empty output" 0 (VS.length gotDyn0CU)
  gotDyn64CU <- runTensorCUDAIO cuCfgDyn dEnv64 dynSoftmaxFn v64
  assertVecApprox "Dynamic-shape N=64 hoisted EReduce CUDAIO parity" 1e-12 refDyn64 gotDyn64CU

  -- 8) Reverse-mode AD nested-product gather-broadcast lowering (zero atomicAdd)
  let gatherBroadcastLoss :: Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double) -> Expr Double
      gatherBroadcastLoss wb =
        sumIx @(IxProd (IxProd (IxFin 8) (IxFin 8)) (IxFin 4)) $ \(IxPair (IxPair (IxOrd r) (IxOrd c)) h) ->
          let x = castT r * 0.1
              y = castT c * 0.1
              w0 = wb ! IxPair h (IxConst 0)
              w1 = wb ! IxPair h (IxConst 1)
              b = wb ! IxPair h (IxConst 2)
              inner = sumIx @(IxFin 2) (\k -> (castT (ixOrd k) + 1.0) * tanh (w0 * x + w1 * y + b))
           in inner * inner
      gatherBroadcastGrad :: Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double) -> Tab (IxProd (IxFin 4) (IxFin 3)) (Expr Double)
      gatherBroadcastGrad = snd . valueAndGrad gatherBroadcastLoss
      wbVec = VS.generate 12 (\i -> fromIntegral (i + 1) * 0.07 - 0.3 :: Double)
      gradCu = concatMap (\(_, _, s) -> s) (showTensorFnCUDAWithLaunch (defaultCUDACompileConfig {cudaBlockSize = 32, cudaSingleKernel = True}) emptyDimEnv gatherBroadcastGrad)
  assertBool
    ("Nested-product gather-broadcast AD must emit zero atomicAdd, got " <> show (countSub "atomicAdd" gradCu))
    (countSub "atomicAdd" gradCu == 0)
  refG <- runTensorIO defaultCompileConfig emptyDimEnv gatherBroadcastGrad wbVec
  gotGCU <- runTensorCUDAIO (defaultCUDACompileConfig {cudaBlockSize = 32, cudaSingleKernel = True}) emptyDimEnv gatherBroadcastGrad wbVec
  assertVecApprox "Nested-product gather-broadcast AD CUDAIO parity" 1e-11 refG gotGCU

  -- 9) Multi-block cooperative CUDA lowering for STWhile + wide STParFor (whileTabWith)
  let wideWhileFn :: Tab (IxFin 32) (Expr Double) -> Tab (IxFin 32) (Expr Double)
      wideWhileFn xs =
        runTensorST $ do
          bufA <- newMTab xs
          bufB <- newMTab xs
          stepRef <- newTRef (0 :: Expr Int64)
          whileSTM (readTRef stepRef >>= \k -> pure (k .< 4)) $ do
            parForST_ @(IxFin 32) $ \i@(IxOrd iOrd) -> do
              prev <- readMTab bufA i
              nbr <- readMTab bufA (IxOrd (select (iOrd .< 31) (iOrd + 1) 0))
              writeMTab bufB i (0.5 * (prev + nbr))
            parForST_ @(IxFin 32) $ \i -> do
              v <- readMTab bufB i
              writeMTab bufA i v
            modifyTRef stepRef (+ 1)
          freezeMTab bufA
      v32 = VS.generate 32 (\i -> sin (fromIntegral i * 0.3) :: Double)
      cuCfgMB = defaultCUDACompileConfig {cudaBlockSize = 8, cudaSingleKernel = True}
      mbCu = concatMap (\(_, _, s) -> s) (showTensorFnCUDAWithLaunch cuCfgMB emptyDimEnv wideWhileFn)
  assertBool
    ("Wide STWhile + STParFor CUDA must run full-grid with syncGrid, got:\n" <> take 1000 mbCu)
    ("this_grid().sync()" `isInfixOf` mbCu)
  refMB <- runTensorIO defaultCompileConfig emptyDimEnv wideWhileFn v32
  (eMBDF, _) <- runTensorCUDADejaFu cuCfgMB emptyDimEnv wideWhileFn v32
  case eMBDF of
    Left cond -> assertFailure ("Wide STWhile full-grid CUDADejaFu failed: " <> show cond)
    Right gotMB -> assertVecApprox "Wide STWhile full-grid CUDADejaFu parity" 1e-12 refMB gotMB

  -- 10) Tall-skinny CUDA contractions: CTA-per-output, warp-per-output & CTA-0 dot reduce
  let tallSkinnyFn :: Tab (IxProd (IxFin 128) (IxFin 8)) (Expr Double) -> Tab (IxFin 9) (Expr Double)
      tallSkinnyFn mat =
        let -- 128 -> 8 tall-skinny contraction (nOut = 8, K = 128 => CTA-per-output across grid)
            w = forIx @(IxFin 128) (\k -> sin (castT (ixOrd k) * 0.13) + 0.5)
            colSums = letTab (forIx @(IxFin 8) (\j -> sumIx @(IxFin 128) (\k -> mat ! IxPair k j * (w ! k))))
            -- Scalar dot product (nOut = 1, K = 128 => CTA-0 block reduce)
            wNorm = sumIx @(IxFin 128) (\k -> (w ! k) * (w ! k))
         in forIx @(IxFin 9) $ \(IxOrd iOrd) ->
              select (iOrd .< 8) (colSums ! IxOrd (select (iOrd .< 8) iOrd 0)) wNorm
      vMat = VS.generate (128 * 8) (\i -> cos (fromIntegral i * 0.03) :: Double)
      cuCfgTS = defaultCUDACompileConfig {cudaBlockSize = 32, cudaSingleKernel = True}
      tsCu = concatMap (\(_, _, s) -> s) (showTensorFnCUDAWithLaunch cuCfgTS emptyDimEnv tallSkinnyFn)
  assertBool
    ("Tall-skinny CUDA contraction must use __shfl_down_sync parallel reduction, got:\n" <> take 1500 tsCu)
    ("__shfl_down_sync" `isInfixOf` tsCu)
  assertBool
    ("Tall-skinny CUDA contraction must not run a 128-iteration serial loop, got:\n" <> take 1500 tsCu)
    (not ("< 128LL;" `isInfixOf` tsCu))
  refTS <- runTensorIO defaultCompileConfig emptyDimEnv tallSkinnyFn vMat
  gotTSCU <- runTensorCUDAIO cuCfgTS emptyDimEnv tallSkinnyFn vMat
  assertVecApprox "Tall-skinny CUDA contraction CUDAIO parity" 1e-11 refTS gotTSCU

  -- 11) Parallel STParFor generic reverse-mode AD:
  --     - disjoint MTab adjoints (zero atomics),
  --     - colliding stencil MTab adjoints (STAtomicAddMTab),
  --     - outer TRef read inside parForST_ (parallel STReduce adjoint),
  --     - thread-local TRef mutated inside parForST_ (privatized end-of-iter tape).
  let parSTLoss :: Tab (IxFin 16) (Expr Double) -> Expr Double
      parSTLoss xs =
        let outTab = runTensorST $ do
              scaleRef <- newTRef (sumIx @(IxFin 16) (\i -> (xs ! i) * 0.05) + 1.0)
              bufA <- newMTab xs
              bufB <- newMTab (forIx @(IxFin 16) (\_ -> 0.0 :: Expr Double))
              -- Step 1: disjoint parForST_ reading outer TRef + mutating thread-local TRef
              parForST_ @(IxFin 16) $ \i -> do
                loc <- newTRef (0.0 :: Expr Double)
                v <- readMTab bufA i
                writeTRef loc (v * v + 0.25 * v)
                lv <- readTRef loc
                sc <- readTRef scaleRef
                writeMTab bufB i (lv * sc)
              -- Step 2: colliding 2-point cyclic stencil parForST_ (triggers STAtomicAddMTab in rev!)
              parForST_ @(IxFin 16) $ \i@(IxOrd iOrd) -> do
                v0 <- readMTab bufB i
                v1 <- readMTab bufB (IxOrd (select (iOrd .< 15) (iOrd + 1) 0))
                writeMTab bufA i (0.6 * v0 + 0.4 * v1)
              freezeMTab bufA
         in sumIx @(IxFin 16) (\i -> (outTab ! i) * (castT (ixOrd i) * 0.1 + 0.5))
      parSTGrad :: Tab (IxFin 16) (Expr Double) -> Tab (IxFin 16) (Expr Double)
      parSTGrad = snd . valueAndGrad parSTLoss
      v16 = VS.generate 16 (\i -> sin (fromIntegral (i + 1) * 0.4) * 0.5 + 0.2 :: Double)
      parGradCu = concatMap (\(_, _, s) -> s) (showTensorFnCUDAWithLaunch (defaultCUDACompileConfig {cudaBlockSize = 8, cudaSingleKernel = True}) emptyDimEnv parSTGrad)
  assertBool
    ("Parallel STParFor AD with colliding stencil must emit atomicAdd in CUDA, got:\n" <> take 1500 parGradCu)
    ("atomicAdd" `isInfixOf` parGradCu)
  refPG <- runTensorIO defaultCompileConfig emptyDimEnv parSTGrad v16
  -- Central finite-difference verification of exact gradients
  let epsFD = 1e-6 :: Double
  fdPG <-
    VS.generateM 16 $ \idx -> do
      let vp = v16 VS.// [(idx, (v16 VS.! idx) + epsFD)]
          vm = v16 VS.// [(idx, (v16 VS.! idx) - epsFD)]
      lp <- runTensorIO defaultCompileConfig emptyDimEnv (\t -> forIx @IxUnit (\_ -> parSTLoss t)) vp
      lm <- runTensorIO defaultCompileConfig emptyDimEnv (\t -> forIx @IxUnit (\_ -> parSTLoss t)) vm
      pure (((lp VS.! 0) - (lm VS.! 0)) / (2.0 * epsFD))
  assertVecApprox "Parallel STParFor AD vs central finite differences" 1e-6 fdPG refPG
  -- Parallel CPU C + CPU DejaFu + CUDAIO + CUDADejaFu race-freedom & parity!
  gotPGC <- runTensorC defaultCBuildConfig parCfg emptyDimEnv parSTGrad v16
  assertVecApprox "Parallel STParFor AD C parity" 1e-11 refPG gotPGC
  (ePGCPU, _) <- runTensorDejaFu parCfg 4 emptyDimEnv parSTGrad v16
  case ePGCPU of
    Left cond -> assertFailure ("Parallel STParFor AD CPU DejaFu failed: " <> show cond)
    Right gotDF -> assertVecApprox "Parallel STParFor AD CPU DejaFu parity" 1e-11 refPG gotDF
  let cuCfgPG = defaultCUDACompileConfig {cudaBlockSize = 8, cudaSingleKernel = True}
  gotPGCU <- runTensorCUDAIO cuCfgPG emptyDimEnv parSTGrad v16
  assertVecApprox "Parallel STParFor AD CUDAIO parity" 1e-11 refPG gotPGCU
  (ePGGPU, _) <- runTensorCUDADejaFu cuCfgPG emptyDimEnv parSTGrad v16
  case ePGGPU of
    Left cond -> assertFailure ("Parallel STParFor AD CUDADejaFu failed: " <> show cond)
    Right gotDF -> assertVecApprox "Parallel STParFor AD CUDADejaFu parity" 1e-11 refPG gotDF
