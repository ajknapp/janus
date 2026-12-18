{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Janus.Backend.C.CUDA
  ( module Janus.Backend.C.CUDA.Types,
    module Janus.Backend.C.CUDA.Kernel,
    module Janus.Backend.C.CUDA.Runtime,
    module Janus.Backend.C.CUDA.SharedMem,
    module Janus.Backend.C.CUDA.Warp,
    module Janus.Backend.C.CUDA.WMMA,
    module Janus.Backend.C.CUDA.AsyncCopy,
    module Janus.Backend.C.CUDA.Atomic,
    module Janus.Backend.C.CUDA.CPUSIMD,
    module Janus.Backend.C.CUDA.SIMD.Base,
    module Janus.Backend.C.CUDA.SIMD.MaskCmp,
    module Janus.Backend.C.CUDA.SIMD.Float,
    module Janus.Backend.C.CUDA.SIMD.Bits,
    module Janus.Backend.C.CUDA.SIMD.ReduceDot,

    -- * Unified CUDA Kernel Capability Bundle
    CmdCUDA,

    -- * CSE-Backed CUDA Expression, Command, & Reference Type Aliases
    JanusCUDACSE,
    JanusCUDAMCSE,
    JanusCUDARefCSE,

    -- * CSE-to-CUDA Compilation & Evaluation Classes
    JanusCUDACSEParam,
    JanusCUDACSEEvaluate,
    JanusCUDACSEEval,
    mkCUDAFeatureMap,
    mkCUDAFeatureMapWithHints,

    -- * CUDA Driver Types & Memory Transfers
    CUException (..),
    CUresult (..),
    CUdevice,
    CUctx,
    CUdeviceptr (..),
    CUlaunchConfig (..),
    CUstream (..),
    cuMemcpyHtoD,
    cuMemcpyDtoH,
    cuMemcpyDtoD,

    -- * CUDA Device Availability Helpers
    hasCUDADevice,
    runIfCUDADevice,
    withCUDADeviceIfAvailable,

    -- * CSE-Backed CUDA Inspection & Kernel Launch Entrypoints
    showJanusCUDAWithBounds,
    showJanusCUDAWithHints,
    showJanusCUDAWith,
    showJanusCUDA,
    printJanusCUDAWith,
    printJanusCUDA,
    withJanusCUDAFnWithBounds,
    withJanusCUDAWithBounds,
    withJanusCUDACooperativeFnWithBounds,
    withJanusCUDACooperativeWithBounds,
    withJanusCUDAFnWithHints,
    withJanusCUDAWithHints,
    withJanusCUDAWithHintsAndFiles,
    withJanusCUDACooperativeFnWithHints,
    withJanusCUDACooperativeWithHints,
    withJanusCUDAFnWith,
    withJanusCUDAWith,
    withJanusCUDAFn,
    withJanusCUDA,
  )
where

import Control.Exception (try)
import Control.Monad.Reader (MonadReader)
import qualified Data.Dependent.HashMap as DHM
import Data.Functor.Identity (Identity (..))
import Data.Int (Int32, Int64)
import Data.Word (Word32, Word64)
import Foreign.Marshal.Alloc (alloca)
import System.IO (hPutStrLn, stderr)
import Janus.Backend.C.Build (CBuildConfig)
import Janus.Backend.C.CUDA.AsyncCopy
import Janus.Backend.C.CUDA.Atomic
import Janus.Backend.C.CUDA.CPU ()
import Janus.Backend.C.CUDA.CPUSIMD
import Janus.Backend.C.CUDA.Foreign
  ( CUException (..),
    CUctx,
    CUdevice,
    CUdeviceptr (..),
    CUfunction,
    CUlaunchConfig (..),
    CUresult (..),
    CUstream (..),
    cuInit,
    cuMemcpyDtoD,
    cuMemcpyDtoH,
    cuMemcpyHtoD,
    withCuCtx,
    withCuDevice,
  )
import Janus.Backend.C.CUDA.Gang ()
import Janus.Backend.C.CUDA.Kernel
import Janus.Backend.C.CUDA.Runtime
import Janus.Backend.C.CUDA.SharedMem
import Janus.Backend.C.CUDA.SIMD.Arith ()
import Janus.Backend.C.CUDA.SIMD.Base
import Janus.Backend.C.CUDA.SIMD.Bits
import Janus.Backend.C.CUDA.SIMD.Cast ()
import Janus.Backend.C.CUDA.SIMD.Float
import Janus.Backend.C.CUDA.SIMD.MaskCmp
import Janus.Backend.C.CUDA.SIMD.Mem ()
import Janus.Backend.C.CUDA.SIMD.ReduceDot
import Janus.Backend.C.CUDA.SIMD.Shuffle ()
import Janus.Backend.C.CUDA.Types
import Janus.Backend.C.CUDA.WMMA
import Janus.Backend.C.CUDA.Warp
import Janus.Command.Memory (CmdPrefetch, CmdStackArray)
import Janus.Constraints (CmdJanus)
import Janus.Expression.SIMD (CmdSIMDMem, ExpSIMD (..), ExpSIMDArith, ExpSIMDCmp, ExpSIMDFloat, ExpSIMDMask, ExpSIMDVec)
import Janus.Expression.SpecialMath (ExpSpecialMath)
import Janus.SPMD.Gang (CmdOptimalGang)
import Janus.SPMD.Types (ExpPair)
import Janus.Typed (JanusTyped)
import Janus.Backend.C.Target
  ( CUDAFeatures,
    SyncOptHints (..),
    TargetFeatureMap,
    cudaFeatureKey,
    cudaSM80,
    defaultSyncOptHints,
    observeCUDAFeatures,
    syncOptHintsKey,
  )
import Janus.CSE
  ( CSEExp,
    CSEInterpret,
    CSEM,
    CSEOptimize,
    CSERef,
    CSETarget,
    withCSEWithFeatures,
  )

-- | Full CUDA kernel capability bundle (satisfied by 'JanusCUDAM'/'JanusCUDA',
-- 'JanusCUDAMCSE'/'JanusCUDACSE', 'CUDAIOM'/'CUDAIO', and 'CUDADejaFuM'/'CUDADejaFu').
type CmdCUDA m e =
  ( CmdJanus m e,
    CmdStackArray m e,
    CmdPrefetch m e,
    CmdOptimalGang m e,
    CmdWMMA m e,
    CmdAsyncCopy m e,
    ExpSIMD e,
    JanusTyped e (SIMDVector e 4 Float),
    ExpSIMDVec e 4 Float,
    ExpSIMDMask e 4 Float,
    ExpSIMDCmp e 4 Float,
    ExpSIMDArith e 4 Float,
    ExpSIMDFloat e 4 Float,
    Floating (e (SIMDVector e 4 Float)),
    CmdSIMDMem m e 4 Float,
    JanusTyped e (SIMDVector e 2 Double),
    ExpSIMDVec e 2 Double,
    ExpSIMDMask e 2 Double,
    ExpSIMDCmp e 2 Double,
    ExpSIMDArith e 2 Double,
    ExpSIMDFloat e 2 Double,
    Floating (e (SIMDVector e 2 Double)),
    CmdSIMDMem m e 2 Double,
    ExpPair e,
    ExpSpecialMath e Float,
    ExpSpecialMath e Double,
    MonadReader (CUDAThreadInfo e) m,
    CmdSync m,
    CmdSharedMem m e,
    CmdWarpShuffle m e Int32,
    CmdWarpShuffle m e Word32,
    CmdWarpShuffle m e Int64,
    CmdWarpShuffle m e Word64,
    CmdWarpShuffle m e Float,
    CmdWarpShuffle m e Double,
    CmdAtomic m e,
    CmdAtomicAdd m e Int32,
    CmdAtomicAdd m e Word32,
    CmdAtomicAdd m e Int64,
    CmdAtomicAdd m e Word64,
    CmdAtomicAdd m e Float,
    CmdAtomicAdd m e Double,
    CmdAtomicMinMax m e Int32,
    CmdAtomicMinMax m e Word32,
    CmdAtomicMinMax m e Int64,
    CmdAtomicMinMax m e Word64,
    CmdAtomicMinMax m e Float,
    CmdAtomicMinMax m e Double,
    CmdAtomicBits m e Int32,
    CmdAtomicBits m e Word32,
    CmdAtomicBits m e Int64,
    CmdAtomicBits m e Word64
  )

type JanusCUDACSE = CSEExp JanusCUDA

type JanusCUDAMCSE = CSEM JanusCUDAM JanusCUDA

type JanusCUDARefCSE = CSERef JanusCUDAM JanusCUDA

class
  (CSEOptimize r, CSEInterpret r, JanusCUDAParam (CSETarget r)) =>
  JanusCUDACSEParam r

instance
  (CSEOptimize r, CSEInterpret r, JanusCUDAParam (CSETarget r)) =>
  JanusCUDACSEParam r

class
  (JanusCUDACSEParam r, JanusCUDAEvaluate (CSETarget r)) =>
  JanusCUDACSEEvaluate r

instance
  (JanusCUDACSEParam r, JanusCUDAEvaluate (CSETarget r)) =>
  JanusCUDACSEEvaluate r

type JanusCUDACSEEval r = JanusCUDAEval (CSETarget r)

mkCUDAFeatureMap :: CUDAFeatures -> TargetFeatureMap
mkCUDAFeatureMap fs = DHM.singleton cudaFeatureKey (Identity fs)

mkCUDAFeatureMapWithHints :: CUDAFeatures -> SyncOptHints -> TargetFeatureMap
mkCUDAFeatureMapWithHints fs hints =
  DHM.insert syncOptHintsKey (Identity hints) (mkCUDAFeatureMap fs)

showJanusCUDAWithHints ::
  forall r.
  (JanusCUDACSEParam r) =>
  CUDAFeatures ->
  SyncOptHints ->
  Maybe (Int, Int) ->
  Bool ->
  String ->
  r ->
  String
showJanusCUDAWithHints fs hints mBounds restrictPtrs name a =
  showRawJanusCUDAWithBounds fs mBounds restrictPtrs name (withCSEWithFeatures (mkCUDAFeatureMapWithHints fs hints) a)

showJanusCUDAWithBounds :: forall r. (JanusCUDACSEParam r) => CUDAFeatures -> Maybe (Int, Int) -> Bool -> String -> r -> String
showJanusCUDAWithBounds fs mBounds =
  showJanusCUDAWithHints fs (defaultSyncOptHints {sohKnownBlockDimX = fst <$> mBounds}) mBounds
showJanusCUDAWith :: forall r. (JanusCUDACSEParam r) => CUDAFeatures -> String -> r -> String
showJanusCUDAWith fs = showJanusCUDAWithBounds fs Nothing False

showJanusCUDA :: forall r. (JanusCUDACSEParam r) => String -> r -> String
showJanusCUDA = showJanusCUDAWith cudaSM80

printJanusCUDAWith :: (JanusCUDACSEParam r) => CUDAFeatures -> r -> IO ()
printJanusCUDAWith fs = putStrLn . showJanusCUDAWith fs "janus_main"

printJanusCUDA :: (JanusCUDACSEParam r) => r -> IO ()
printJanusCUDA = putStrLn . showJanusCUDA "janus_main"

withJanusCUDAFnWithHints ::
  forall r a.
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  SyncOptHints ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDAFnWithHints reqFeatures hints mBounds restrictPtrs dev ctx config f k =
  withRawJanusCUDAFnWithBounds
    reqFeatures
    mBounds
    restrictPtrs
    dev
    ctx
    config
    (withCSEWithFeatures (mkCUDAFeatureMapWithHints reqFeatures hints) f)
    k

withJanusCUDAWithHintsAndFiles ::
  (JanusCUDACSEEvaluate r) =>
  Bool ->
  CUDAFeatures ->
  SyncOptHints ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ([FilePath] -> (CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDAWithHintsAndFiles isCoop reqFeatures hints mBounds restrictPtrs dev ctx config f k =
  withRawJanusCUDAFnWithBoundsAndFiles
    isCoop
    reqFeatures
    mBounds
    restrictPtrs
    dev
    ctx
    config
    (withCSEWithFeatures (mkCUDAFeatureMapWithHints reqFeatures hints) f)
    (\cufiles _ launchFn -> k cufiles launchFn)

withJanusCUDAWithHints ::
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  SyncOptHints ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDAWithHints fs hints mBounds restrictPtrs dev ctx config f k =
  withJanusCUDAFnWithHints fs hints mBounds restrictPtrs dev ctx config f (const k)

withJanusCUDACooperativeFnWithHints ::
  forall r a.
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  SyncOptHints ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDACooperativeFnWithHints reqFeatures hints mBounds restrictPtrs dev ctx config f k =
  withRawJanusCUDACooperativeFnWithBounds
    reqFeatures
    mBounds
    restrictPtrs
    dev
    ctx
    config
    (withCSEWithFeatures (mkCUDAFeatureMapWithHints reqFeatures hints) f)
    k

withJanusCUDACooperativeWithHints ::
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  SyncOptHints ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDACooperativeWithHints fs hints mBounds restrictPtrs dev ctx config f k =
  withJanusCUDACooperativeFnWithHints fs hints mBounds restrictPtrs dev ctx config f (const k)

withJanusCUDAFnWithBounds ::
  forall r a.
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDAFnWithBounds reqFeatures mBounds =
  withJanusCUDAFnWithHints reqFeatures (defaultSyncOptHints {sohKnownBlockDimX = fst <$> mBounds}) mBounds

withJanusCUDAWithBounds ::
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDAWithBounds fs mBounds =
  withJanusCUDAWithHints fs (defaultSyncOptHints {sohKnownBlockDimX = fst <$> mBounds}) mBounds

withJanusCUDACooperativeFnWithBounds ::
  forall r a.
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDACooperativeFnWithBounds reqFeatures mBounds =
  withJanusCUDACooperativeFnWithHints reqFeatures (defaultSyncOptHints {sohKnownBlockDimX = fst <$> mBounds}) mBounds

withJanusCUDACooperativeWithBounds ::
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  Maybe (Int, Int) ->
  Bool ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDACooperativeWithBounds fs mBounds =
  withJanusCUDACooperativeWithHints fs (defaultSyncOptHints {sohKnownBlockDimX = fst <$> mBounds}) mBounds
withJanusCUDAFnWith ::
  forall r a.
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDAFnWith reqFeatures = withJanusCUDAFnWithBounds reqFeatures Nothing False

withJanusCUDAWith ::
  (JanusCUDACSEEvaluate r) =>
  CUDAFeatures ->
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDAWith fs dev ctx config f k = withJanusCUDAFnWith fs dev ctx config f (const k)

withJanusCUDAFn ::
  (JanusCUDACSEEvaluate r) =>
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  (CUfunction -> (CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDAFn dev ctx config f k = do
  fs <- observeCUDAFeatures dev
  withJanusCUDAFnWith fs dev ctx config f k

withJanusCUDA ::
  (JanusCUDACSEEvaluate r) =>
  CUdevice ->
  CUctx ->
  CBuildConfig ->
  r ->
  ((CUlaunchConfig -> JanusCUDACSEEval r) -> IO a) ->
  IO a
withJanusCUDA dev ctx config f k = withJanusCUDAFn dev ctx config f (const k)

-- | Check whether at least one CUDA device can be initialized on this machine.
-- Returns 'False' cleanly when no GPU is present, CUDA is disabled via
-- @CUDA_VISIBLE_DEVICES=""@, or only the CUDA stub library is linked.
hasCUDADevice :: IO Bool
hasCUDADevice = do
  r <- try (cuInit 0 >> withCuDevice 0 (\_ -> pure ()))
  case r of
    Right () -> pure True
    Left (CUException _) -> pure False

-- | Run an 'IO' action if a CUDA device is available; otherwise print a warning
-- to 'stderr' and succeed cleanly. Useful for GPU examples and doctests that
-- should also pass on CPU-only machines.
runIfCUDADevice :: IO () -> IO ()
runIfCUDADevice action = do
  avail <- hasCUDADevice
  if avail
    then action
    else hPutStrLn stderr "Warning: no CUDA device available; skipping GPU execution."

-- | Initialize CUDA device 0 and a temporary 'CUctx' if a GPU is available,
-- passing them to the callback; otherwise print a warning to 'stderr' and
-- succeed cleanly.
withCUDADeviceIfAvailable :: (CUdevice -> CUctx -> IO ()) -> IO ()
withCUDADeviceIfAvailable k =
  runIfCUDADevice $
    alloca $ \pctx ->
      withCuDevice 0 $ \dev ->
        withCuCtx pctx 0 dev (k dev)
