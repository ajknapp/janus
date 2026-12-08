{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- | Open-world "back door" constructors allowing users to inject custom
-- primitives written directly in Janus without modifying @Janus.Tensor@:
--
-- * 'ScalarPrimSpec': pure pointwise Janus expressions that fuse directly
--   inside @For@/@Reduce@/@Scan@/@TensorST@ loops on both CPU and GPU.
-- * 'KernelPrimSpec': whole-tensor (single- or multi-output, heterogeneous
--   shape & scalar type) Janus commands operating on materialized
--   'TensorView's, with Argobots multi-threaded CPU lowering, optional
--   AVX-512\/AVX2\/SSE2 SIMD lowering ('CPUKernelSIMDLowering'), optional
--   pre-planned scratchpad bytes ('kpExtraScratchBytes'), and optional CUDA
--   kernel lowering ('CUDAKernelLowering', automatically testable on CPU via
--   'CUDAIO' and 'CUDADejaFu').
--
-- Both carry an open-world 'PrimAttrMap' so external libraries (such as
-- "Janus.Tensor.AD") can attach derivative rules or hints without coupling
-- @Janus.Tensor@ to AD.
module Janus.Tensor.Custom
  ( -- * Purity & Heterogeneous Argument / Output Lists
    PrimPurity (..),
    HExprs (..),
    HViews (..),
    HShapes (..),
    OutIdx (..),
    outIdxInt,
    outIdxShape,

    -- * Scalar Backdoor Primitive
    ScalarPrimSpec (..),
    mkScalarPrim,

    -- * Whole-Tensor Multi-Output Kernel Backdoor Primitive
    CPULowerCtx (..),
    CPUKernelSIMDLowering (..),
    CUDAKernelLowering (..),
    KernelPrimSpec (..),
    mkKernelPrimCPU,
    mkKernelPrim,
    mkMultiKernelPrimCPU,
    mkMultiKernelPrim,
    mkMultiKernelPrimFull,
  )
where

import qualified Data.Kind as K
import qualified Data.Text as Text
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import Janus.Backend.C.CUDA (CmdCUDA)
import Janus.Backend.C.CUDA.Foreign (CUlaunchConfig)
import Janus.Backend.C.Hardware (CPUProfile)
import Janus.Command.Parallel (CmdParWorker)
import Janus.Command.Parallel.SIMD (CmdParSIMDWorker)
import Janus.Constraints (ExpJanus)
import Janus.SPMD.Types (ExpPair)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Index (DimEnv, IxKind, SIx)
import Janus.Tensor.Types (PrimAttrMap, TensorView, emptyPrimAttrs)

data PrimPurity
  = PrimPure
  | PrimEffectful
  deriving (Eq, Ord, Show)

-- | Heterogeneous list of Janus scalar expressions for 'ScalarPrimSpec'.
data HExprs (e :: K.Type -> K.Type) (ts :: [K.Type]) where
  HENil :: HExprs e '[]
  HECons :: (TensorScalar a) => !(e a) -> !(HExprs e ts) -> HExprs e (a ': ts)

-- | Heterogeneous list of runtime 'TensorView's (allowing arbitrary shapes
-- AND scalar element types per tensor) for 'KernelPrimSpec'.
data HViews (e :: K.Type -> K.Type) (specs :: [(IxKind, K.Type)]) where
  HVNil :: HViews e '[]
  HVCons ::
    (TensorScalar a) =>
    !(TensorView e sh a) ->
    !(HViews e rest) ->
    HViews e ('(sh, a) ': rest)

-- | Heterogeneous list of output shapes & element-type witnesses for a
-- multi-output 'KernelPrimSpec'.
data HShapes (specs :: [(IxKind, K.Type)]) where
  HSNil :: HShapes '[]
  HSCons ::
    (TensorScalar a) =>
    !(SIx sh) ->
    !(HShapes rest) ->
    HShapes ('(sh, a) ': rest)

-- | Typed projection index identifying output @k@ of shape @i@ and element
-- type @a@ within a multi-output 'KernelPrimSpec'.
data OutIdx (outs :: [(IxKind, K.Type)]) (i :: IxKind) (a :: K.Type) where
  OZ :: OutIdx ('(i, a) ': rest) i a
  OS :: !(OutIdx rest i a) -> OutIdx (other ': rest) i a

outIdxInt :: OutIdx outs i a -> Int
outIdxInt OZ = 0
outIdxInt (OS rest) = 1 + outIdxInt rest

outIdxShape :: HShapes outs -> OutIdx outs i a -> SIx i
outIdxShape shs = \case
  OZ -> case shs of HSCons sh _ -> sh
  OS idx -> case shs of HSCons _ rest -> outIdxShape rest idx

-- | Open-world pointwise scalar primitive written in Janus ('ExpJanus').
-- Fuses cleanly inside @For@, @Reduce@, @Scan@, and @TensorST@ loops.
data ScalarPrimSpec (args :: [K.Type]) (ret :: K.Type) = ScalarPrimSpec
  { spName :: !Text.Text,
    spLower :: forall e. (ExpJanus e, ExpPair e) => HExprs e args -> e ret,
    spAttrs :: !PrimAttrMap
  }

mkScalarPrim ::
  Text.Text ->
  (forall e. (ExpJanus e, ExpPair e) => HExprs e args -> e ret) ->
  ScalarPrimSpec args ret
mkScalarPrim name lower =
  ScalarPrimSpec
    { spName = name,
      spLower = lower,
      spAttrs = emptyPrimAttrs
    }

-- | Hardware & parallelism context passed to SIMD-capable CPU kernel lowerings.
data CPULowerCtx = CPULowerCtx
  { clcUseParallel :: !Bool,
    clcParallelThreshold :: !Int,
    clcNumCores :: !Int,
    clcL2Bytes :: !Int,
    clcHardwareProfile :: !CPUProfile
  }

-- | Optional SIMD-capable ('CmdParSIMDWorker') CPU lowering wrapper for a
-- 'KernelPrimSpec' (unlocking AVX-512\/AVX2\/SSE2 BLIS microkernels while
-- keeping 'kpLowerCPU' polymorphic over 'CmdParWorker' / 'PortableC').
newtype CPUKernelSIMDLowering (inSpecs :: [(IxKind, K.Type)]) (outSpecs :: [(IxKind, K.Type)]) = CPUKernelSIMDLowering
  { ckslBody ::
      forall m e.
      (CmdParSIMDWorker m e) =>
      CPULowerCtx ->
      e (Ptr Word8) ->
      HViews e inSpecs ->
      HViews e outSpecs ->
      m ()
  }

-- | CUDA kernel lowering wrapper (avoids impredicative polymorphism inside 'Maybe').
-- Receives the pre-planned 64-byte-aligned device scratch buffer (sized by
-- 'kpExtraScratchBytes'), input views, and output views.
data CUDAKernelLowering (inSpecs :: [(IxKind, K.Type)]) (outSpecs :: [(IxKind, K.Type)]) = CUDAKernelLowering
  { cklLaunch :: !(DimEnv -> CUlaunchConfig),
    cklBody ::
      forall m e.
      (CmdCUDA m e) =>
      e (Ptr Word8) ->
      HViews e inSpecs ->
      HViews e outSpecs ->
      m ()
  }

-- | Open-world whole-tensor (single- or multi-output) kernel primitive written
-- in Janus.
--
-- * 'kpLowerCPU' has full 'CmdParWorker' access (including Argobots
--   'Janus.Command.Parallel.parallelForRangeM' and thread-safe atomics) and
--   works on all CPU backends including 'PortableC'.
-- * 'kpLowerCPUSIMD' (optional) unlocks explicit AVX-512\/AVX2\/SSE2 SIMD +
--   Argobots lowering ('CmdParSIMDWorker') with hardware profile metadata.
-- * 'kpLowerCUDA' (optional) provides a launch-config calculator and a
--   'CmdCUDA' kernel executing identically on native GPU ('JanusCUDAMCSE')
--   and CPU simulators ('CUDAIOM' / 'CUDADejaFuM').
data KernelPrimSpec (inSpecs :: [(IxKind, K.Type)]) (outSpecs :: [(IxKind, K.Type)]) = KernelPrimSpec
  { kpName :: !Text.Text,
    kpPurity :: !PrimPurity,
    kpOutShapes :: !(HShapes outSpecs),
    kpExtraScratchBytes :: !(DimEnv -> Int),
    -- | Optional pairs @(inIdx, outIdx)@ declaring that the kernel's first step
    -- copies input @inIdx@ 1-to-1 into output @outIdx@, and that the kernel
    -- handles @inPtr == outPtr@ safely in-place. Allows @OptILP@ to evaluate
    -- virtual 'NFor' input prologues directly into output buffer @outIdx@ with
    -- zero intermediate scratch allocation and zero copy pass.
    kpInPlaceInitFrom :: ![(Int, Int)],
    kpLowerCPU ::
      forall m e.
      (CmdParWorker m e) =>
      e (Ptr Word8) ->
      HViews e inSpecs ->
      HViews e outSpecs ->
      m (),
    kpLowerCPUSIMD :: !(Maybe (CPUKernelSIMDLowering inSpecs outSpecs)),
    kpLowerCUDA :: !(Maybe (CUDAKernelLowering inSpecs outSpecs)),
    kpAttrs :: !PrimAttrMap
  }

-- | Ergonomic single-output CPU-only 'KernelPrimSpec' constructor.
mkKernelPrimCPU ::
  (TensorScalar a) =>
  Text.Text ->
  SIx outShape ->
  (forall m e. (CmdParWorker m e) => HViews e inSpecs -> TensorView e outShape a -> m ()) ->
  KernelPrimSpec inSpecs '[ '(outShape, a)]
mkKernelPrimCPU name outSh cpuLower =
  KernelPrimSpec
    { kpName = name,
      kpPurity = PrimPure,
      kpOutShapes = HSCons outSh HSNil,
      kpExtraScratchBytes = const 0,
      kpInPlaceInitFrom = [],
      kpLowerCPU = \_ ins (HVCons outV HVNil) -> cpuLower ins outV,
      kpLowerCPUSIMD = Nothing,
      kpLowerCUDA = Nothing,
      kpAttrs = emptyPrimAttrs
    }

-- | Ergonomic single-output CPU + CUDA 'KernelPrimSpec' constructor.
mkKernelPrim ::
  (TensorScalar a) =>
  Text.Text ->
  SIx outShape ->
  (forall m e. (CmdParWorker m e) => HViews e inSpecs -> TensorView e outShape a -> m ()) ->
  (DimEnv -> CUlaunchConfig) ->
  (forall m e. (CmdCUDA m e) => HViews e inSpecs -> TensorView e outShape a -> m ()) ->
  KernelPrimSpec inSpecs '[ '(outShape, a)]
mkKernelPrim name outSh cpuLower mkLaunch cudaLower =
  KernelPrimSpec
    { kpName = name,
      kpPurity = PrimPure,
      kpOutShapes = HSCons outSh HSNil,
      kpExtraScratchBytes = const 0,
      kpInPlaceInitFrom = [],
      kpLowerCPU = \_ ins (HVCons outV HVNil) -> cpuLower ins outV,
      kpLowerCPUSIMD = Nothing,
      kpLowerCUDA = Just (CUDAKernelLowering mkLaunch (\_ ins (HVCons outV HVNil) -> cudaLower ins outV)),
      kpAttrs = emptyPrimAttrs
    }

-- | Multi-output CPU-only 'KernelPrimSpec' constructor.
mkMultiKernelPrimCPU ::
  Text.Text ->
  HShapes outSpecs ->
  (forall m e. (CmdParWorker m e) => HViews e inSpecs -> HViews e outSpecs -> m ()) ->
  KernelPrimSpec inSpecs outSpecs
mkMultiKernelPrimCPU name outShs cpuLower =
  KernelPrimSpec
    { kpName = name,
      kpPurity = PrimPure,
      kpOutShapes = outShs,
      kpExtraScratchBytes = const 0,
      kpInPlaceInitFrom = [],
      kpLowerCPU = \_ -> cpuLower,
      kpLowerCPUSIMD = Nothing,
      kpLowerCUDA = Nothing,
      kpAttrs = emptyPrimAttrs
    }

-- | Multi-output CPU + CUDA 'KernelPrimSpec' constructor.
mkMultiKernelPrim ::
  Text.Text ->
  HShapes outSpecs ->
  (forall m e. (CmdParWorker m e) => HViews e inSpecs -> HViews e outSpecs -> m ()) ->
  (DimEnv -> CUlaunchConfig) ->
  (forall m e. (CmdCUDA m e) => HViews e inSpecs -> HViews e outSpecs -> m ()) ->
  KernelPrimSpec inSpecs outSpecs
mkMultiKernelPrim name outShs cpuLower mkLaunch cudaLower =
  KernelPrimSpec
    { kpName = name,
      kpPurity = PrimPure,
      kpOutShapes = outShs,
      kpExtraScratchBytes = const 0,
      kpInPlaceInitFrom = [],
      kpLowerCPU = \_ -> cpuLower,
      kpLowerCPUSIMD = Nothing,
      kpLowerCUDA = Just (CUDAKernelLowering mkLaunch (\_ -> cudaLower)),
      kpAttrs = emptyPrimAttrs
    }

-- | Full multi-output 'KernelPrimSpec' constructor with pre-planned scratchpad
-- sizing, portable CPU fallback, SIMD CPU lowering, and CUDA lowering.
mkMultiKernelPrimFull ::
  Text.Text ->
  HShapes outSpecs ->
  (DimEnv -> Int) ->
  (forall m e. (CmdParWorker m e) => e (Ptr Word8) -> HViews e inSpecs -> HViews e outSpecs -> m ()) ->
  (forall m e. (CmdParSIMDWorker m e) => CPULowerCtx -> e (Ptr Word8) -> HViews e inSpecs -> HViews e outSpecs -> m ()) ->
  (DimEnv -> CUlaunchConfig) ->
  (forall m e. (CmdCUDA m e) => e (Ptr Word8) -> HViews e inSpecs -> HViews e outSpecs -> m ()) ->
  KernelPrimSpec inSpecs outSpecs
mkMultiKernelPrimFull name outShs scratchFn cpuLower simdLower mkLaunch cudaLower =
  KernelPrimSpec
    { kpName = name,
      kpPurity = PrimPure,
      kpOutShapes = outShs,
      kpExtraScratchBytes = scratchFn,
      kpInPlaceInitFrom = [],
      kpLowerCPU = cpuLower,
      kpLowerCPUSIMD = Just (CPUKernelSIMDLowering simdLower),
      kpLowerCUDA = Just (CUDAKernelLowering mkLaunch cudaLower),
      kpAttrs = emptyPrimAttrs
    }
