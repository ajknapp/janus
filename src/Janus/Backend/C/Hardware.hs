{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveLift #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hardware microarchitecture & memory-hierarchy profiles for @Janus@ and
-- @Janus.Tensor@ optimization passes (Phase-1 fusion/layout MILP, Phase-2
-- memory scheduling, Phase-3 loop/tiling/memory-hierarchy/vectorization MILP,
-- and CPU/CUDA lowering).
--
-- Profiles can be:
--
-- * Probed live from the host CPU/GPU ('observeHostCPUProfile',
--   'observeGPUProfile', 'observeDefaultGPUProfile', 'observeMachineProfile').
-- * Selected from calibrated built-in presets ('defaultCPUProfile',
--   'portableCPUProfile', 'gtx1650TiProfile', 'rtx3090Profile',
--   'a100Profile', 'h100Profile').
-- * Saved to disk, edited/checked into source control, loaded at runtime, or
--   embedded at compile time via Template Haskell ('saveHardwareProfile',
--   'loadHardwareProfile', 'loadHardwareProfileTH', 'saveMachineProfile',
--   'loadMachineProfile', 'loadMachineProfileTH', 'observeAndSaveMachineProfile').
module Janus.Backend.C.Hardware
  ( -- * Precision Policy & Calibration Provenance
    MathPrecisionPolicy (..),
    PerfCalibrationSource (..),

    -- * Memory Hierarchy & Hardware Profiles
    CacheLevel (..),
    CPUProfile (..),
    WMMAShape (..),
    GPUProfile (..),
    HardwareProfile (..),
    MachineProfile (..),

    -- * Analytical Roofline & Effective Bandwidth Helpers
    cpuAnalyticalPeakFlopsDouble,
    cpuPeakFlopsDouble,
    cpuPeakFlopsFloat,
    cpuSingleCorePeakFlopsDouble,
    gpuPeakFlopsDouble,
    cpuEffectiveBandwidth,
    gpuEffectiveBandwidth,
    hardwarePeakFlops,
    hardwarePeakFlopsFor,
    hardwareTranscFlopsFor,
    hardwareMemBandwidth,
    hardwareLaunchLatencySec,
    hardwareBarrierLatencySec,
    hardwareSerialStepSec,
    hardwareTransposeBwRatio,

    -- * Built-In Calibrated Presets
    defaultCPUProfile,
    portableCPUProfile,
    gtx1650TiProfile,
    rtx3090Profile,
    a100Profile,
    h100Profile,

    -- * Live Host Hardware Probing & Environment Resolution
    observeHostCPUProfile,
    observeDefaultCPUProfile,
    observeGPUProfile,
    observeDefaultGPUProfile,
    observeMachineProfile,
    resolveEnvMachineProfile,
    loadAnyMachineProfileEither,

    -- * Persistence (Save, Load, & Compile-Time Template Haskell)
    hardwareProfileFormatVersion,
    formatHardwareProfile,
    parseHardwareProfile,
    saveHardwareProfile,
    loadHardwareProfileEither,
    loadHardwareProfile,
    loadHardwareProfileTH,
    formatMachineProfile,
    parseMachineProfile,
    saveMachineProfile,
    loadMachineProfileEither,
    loadMachineProfile,
    loadMachineProfileTH,
    observeAndSaveCPUProfile,
    observeAndSaveGPUProfile,
    observeAndSaveHardwareProfile,
    observeAndSaveMachineProfile,
  )
where

import Control.Exception (SomeException, bracket, try)
import Data.Hashable (Hashable)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import qualified Data.Text as Text
import Foreign.Marshal.Alloc (free, malloc)
import Foreign.Storable (peek)
import GHC.Generics (Generic)
import System.IO.Unsafe (unsafePerformIO)
import Janus.Backend.C.CUDA.Foreign
  ( CUdevice,
    pattern CU_DEVICE_ATTRIBUTE_CLOCK_RATE,
    pattern CU_DEVICE_ATTRIBUTE_GLOBAL_MEMORY_BUS_WIDTH,
    pattern CU_DEVICE_ATTRIBUTE_L2_CACHE_SIZE,
    pattern CU_DEVICE_ATTRIBUTE_MAX_BLOCKS_PER_MULTIPROCESSOR,
    pattern CU_DEVICE_ATTRIBUTE_MAX_REGISTERS_PER_MULTIPROCESSOR,
    pattern CU_DEVICE_ATTRIBUTE_MAX_SHARED_MEMORY_PER_BLOCK,
    pattern CU_DEVICE_ATTRIBUTE_MAX_SHARED_MEMORY_PER_BLOCK_OPTIN,
    pattern CU_DEVICE_ATTRIBUTE_MAX_SHARED_MEMORY_PER_MULTIPROCESSOR,
    pattern CU_DEVICE_ATTRIBUTE_MAX_THREADS_PER_BLOCK,
    pattern CU_DEVICE_ATTRIBUTE_MAX_THREADS_PER_MULTIPROCESSOR,
    pattern CU_DEVICE_ATTRIBUTE_MEMORY_CLOCK_RATE,
    pattern CU_DEVICE_ATTRIBUTE_MULTIPROCESSOR_COUNT,
    pattern CU_DEVICE_ATTRIBUTE_WARP_SIZE,
    cuDeviceGetAttribute,
    cuDeviceGetName,
    cuInit,
    withCuDevice,
  )
import Janus.Backend.C.Target
  ( CUDAFeatures (..),
    X86Feature (..),
    X86Features,
    cudaHasCpAsync,
    cudaHasWMMABF16,
    cudaHasWMMAFP16,
    cudaHasWMMATF32,
    cudaSM,
    cudaSM75,
    cudaSM80,
    cudaSM86,
    cudaSM90,
    hasX86Feature,
    observeCUDAFeatures,
    observeHostX86Features,
    x86AVX2,
    x86Baseline,
  )
import Janus.CBits.Hardware (CPUHwInfo (..), queryHostCPUHwInfo)
import qualified Language.Haskell.TH as TH
import qualified Language.Haskell.TH.Syntax as THS
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory)
import Text.Read (readMaybe)

--------------------------------------------------------------------------------
-- 1. Floating-Point Precision Policy
--------------------------------------------------------------------------------

-- | Controls permissible floating-point algebraic & precision transformations.
data MathPrecisionPolicy
  = -- | Strict IEEE-754 evaluation order (no associative re-association, no TF32).
    PrecisionIEEE
  | -- | Default: permits FMA, SIMD/parallel tree reductions, and loop tiling
    -- while preserving full IEEE FP32/FP64 mantissa precision.
    PrecisionRelaxedAssoc
  | -- | Opt-in: permits CUDA Tensor Core TF32 (@wmma::precision::tf32@,
    -- 10-bit mantissa inputs with FP32 accumulation) for 'Float' contractions
    -- on SM >= 8.0, in addition to 'PrecisionRelaxedAssoc'.
    PrecisionAllowTF32
  deriving stock (Eq, Ord, Show, Read, Generic, THS.Lift)

instance Hashable MathPrecisionPolicy

-- | Provenance of the performance rates in a 'CPUProfile' or 'GPUProfile'.
data PerfCalibrationSource
  = -- | Derived analytically from ISA / sysfs / CUDA device attributes.
    PerfAnalytical
  | -- | Empirically measured via microbenchmarks on the target device.
    PerfMeasured
  deriving stock (Eq, Ord, Show, Read, Generic, THS.Lift)

instance Hashable PerfCalibrationSource

--------------------------------------------------------------------------------
-- 2. Hardware Profile Types
--------------------------------------------------------------------------------

data CacheLevel = CacheLevel
  { clName :: !Text.Text,
    clSizeBytes :: !Int,
    clLineBytes :: !Int,
    clBandwidth :: !Double,
    clLatencyNs :: !Double,
    clSharedBy :: !Int
  }
  deriving stock (Eq, Ord, Show, Read, Generic, THS.Lift)

instance Hashable CacheLevel

data CPUProfile = CPUProfile
  { cpuName :: !Text.Text,
    cpuX86Features :: !X86Features,
    cpuNumCores :: !Int,
    cpuSimdBytes :: !Int,
    cpuNumVecRegs :: !Int,
    cpuFmaUnitsPerCore :: !Int,
    cpuFmaLatency :: !Int,
    cpuClockGHz :: !Double,
    cpuL1d :: !CacheLevel,
    cpuL2 :: !CacheLevel,
    cpuL3 :: !CacheLevel,
    cpuDramBandwidth :: !Double,
    cpuParLaunchNs :: !Double,
    -- | Sustained multi-core FP64 FLOP/s (@<= 0@ falls back to analytical formula).
    cpuPeakFlopsF64 :: !Double,
    -- | Sustained multi-core FP32 FLOP/s (@<= 0@ falls back to @2 * FP64@).
    cpuPeakFlopsF32 :: !Double,
    -- | Sustained single-core FP64 FLOP/s (@<= 0@ falls back to @FP64 / cores@).
    cpuSingleCoreFlopsF64 :: !Double,
    -- | Sustained multi-core FP64 transcendental ops/s (@exp@/@sin@; @<= 0@ falls back).
    cpuTranscFlopsF64 :: !Double,
    -- | Sustained multi-core FP32 transcendental ops/s (@exp@/@sin@; @<= 0@ falls back).
    cpuTranscFlopsF32 :: !Double,
    -- | Measured cooperative grid barrier latency (ns).
    cpuSyncBarrierNs :: !Double,
    -- | Measured single-thread serial recurrence step latency (ns/elem).
    cpuSerialStepNs :: !Double,
    -- | Measured 2D transpose effective bandwidth ratio vs streaming DRAM.
    cpuTransposeBwRatio :: !Double,
    -- | Whether rates are analytical estimates or empirically measured.
    cpuPerfSource :: !PerfCalibrationSource
  }
  deriving stock (Eq, Ord, Show, Read, Generic, THS.Lift)

instance Hashable CPUProfile

data WMMAShape = WMMAShape
  { wmmaM :: !Int,
    wmmaN :: !Int,
    wmmaK :: !Int,
    wmmaElemTag :: !Text.Text
  }
  deriving stock (Eq, Ord, Show, Read, Generic, THS.Lift)

instance Hashable WMMAShape

data GPUProfile = GPUProfile
  { gpuName :: !Text.Text,
    gpuCUDAFeatures :: !CUDAFeatures,
    gpuNumSMs :: !Int,
    gpuWarpSize :: !Int,
    gpuMaxThreadsPerBlock :: !Int,
    gpuMaxThreadsPerSM :: !Int,
    gpuMaxBlocksPerSM :: !Int,
    gpuSmemPerBlockBytes :: !Int,
    gpuSmemPerSMBytes :: !Int,
    gpuSmemBanks :: !Int,
    gpuRegsPerSM :: !Int,
    gpuMaxRegsPerThread :: !Int,
    gpuL2Bytes :: !Int,
    gpuHbmBandwidth :: !Double,
    gpuPeakFP32Flops :: !Double,
    gpuPeakTensorFlops :: !Double,
    gpuLaunchLatencyNs :: !Double,
    gpuSupportsCpAsync :: !Bool,
    gpuWMMAShapes :: ![WMMAShape],
    -- | Sustained FP64 FLOP/s (@<= 0@ derives from SM architecture ratio).
    gpuPeakFP64Flops :: !Double,
    -- | Sustained L2 cache bandwidth in bytes/s (@<= 0@ falls back to @2.2 * HBM@).
    gpuL2Bandwidth :: !Double,
    -- | Sustained FP32 transcendental ops/s (@exp@/@sin@; @<= 0@ falls back).
    gpuTranscFlopsF32 :: !Double,
    -- | Sustained FP64 transcendental ops/s (@exp@/@sin@; @<= 0@ falls back).
    gpuTranscFlopsF64 :: !Double,
    -- | Measured cooperative grid barrier latency (ns).
    gpuBarrierLatencyNs :: !Double,
    -- | Measured 1-thread GPU serial recurrence step latency (ns/elem).
    gpuSerialStepNs :: !Double,
    -- | Whether rates are analytical estimates or empirically measured.
    gpuPerfSource :: !PerfCalibrationSource
  }
  deriving stock (Eq, Ord, Show, Read, Generic, THS.Lift)

instance Hashable GPUProfile

data HardwareProfile
  = HWProfileCPU !CPUProfile
  | HWProfileGPU !GPUProfile
  deriving stock (Eq, Ord, Show, Read, Generic, THS.Lift)

instance Hashable HardwareProfile

-- | Combined host machine profile (CPU + optional CUDA GPU), convenient for
-- saving a target machine once and compiling both CPU and GPU kernels against it.
data MachineProfile = MachineProfile
  { mpCPU :: !CPUProfile,
    mpGPU :: !(Maybe GPUProfile)
  }
  deriving stock (Eq, Ord, Show, Read, Generic, THS.Lift)

instance Hashable MachineProfile

--------------------------------------------------------------------------------
-- 3. Analytical Roofline & Effective Memory-Hierarchy Bandwidth Helpers
--------------------------------------------------------------------------------

-- | Pure theoretical analytical FP64 peak from ISA/core/clock parameters.
cpuAnalyticalPeakFlopsDouble :: CPUProfile -> Double
cpuAnalyticalPeakFlopsDouble p =
  let lanes = fromIntegral (max 1 (cpuSimdBytes p `div` 8))
      fmaFactor = if hasX86Feature (cpuX86Features p) X86_FMA then 2.0 else 1.0
   in fromIntegral (max 1 (cpuNumCores p))
        * fromIntegral (max 1 (cpuFmaUnitsPerCore p))
        * fmaFactor
        * lanes
        * cpuClockGHz p
        * 1.0e9

cpuPeakFlopsDouble :: CPUProfile -> Double
cpuPeakFlopsDouble p
  | cpuPeakFlopsF64 p > 0.0 = cpuPeakFlopsF64 p
  | otherwise = cpuAnalyticalPeakFlopsDouble p

cpuPeakFlopsFloat :: CPUProfile -> Double
cpuPeakFlopsFloat p
  | cpuPeakFlopsF32 p > 0.0 = cpuPeakFlopsF32 p
  | otherwise = 2.0 * cpuPeakFlopsDouble p

cpuSingleCorePeakFlopsDouble :: CPUProfile -> Double
cpuSingleCorePeakFlopsDouble p
  | cpuSingleCoreFlopsF64 p > 0.0 = cpuSingleCoreFlopsF64 p
  | otherwise = cpuPeakFlopsDouble p / fromIntegral (max 1 (cpuNumCores p))

-- | Architectural FP64-to-FP32 throughput ratio for NVIDIA GPUs.
-- Datacenter architectures (Volta SM 7.0, Ampere SM 8.0, Hopper SM 9.0) have
-- 1:2 FP64; consumer Turing (SM 7.5) has 1:32; consumer Ampere/Ada (SM 8.6/8.9)
-- has 1:64.
gpuAnalyticalFP64Ratio :: Text.Text -> CUDAFeatures -> Double
gpuAnalyticalFP64Ratio devName fs
  | any (`Text.isInfixOf` devName) ["A100", "H100", "H200", "B100", "B200", "V100", "GV100", "P100", "A30"] = 0.5
  | fs == cudaSM 7 0 || fs == cudaSM 8 0 || fs == cudaSM 9 0 = 0.5
  | fs >= cudaSM 8 6 = 1.0 / 64.0
  | otherwise = 1.0 / 32.0

gpuPeakFlopsDouble :: GPUProfile -> Double
gpuPeakFlopsDouble p
  | gpuPeakFP64Flops p > 0.0 = gpuPeakFP64Flops p
  | otherwise = max 1.0e9 (gpuPeakFP32Flops p * gpuAnalyticalFP64Ratio (gpuName p) (gpuCUDAFeatures p))

-- | Smoothly blend between two bandwidth tiers across @[0.75 * cap, 1.5 * cap]@.
blendTierBw :: Int -> Int -> Double -> Double -> Double
blendTierBw workingBytes capBytes fastBw slowBw
  | capBytes <= 0 = slowBw
  | workingBytes <= (capBytes * 3) `div` 4 = fastBw
  | workingBytes >= (capBytes * 3) `div` 2 = slowBw
  | otherwise =
      let lo = fromIntegral ((capBytes * 3) `div` 4) :: Double
          hi = fromIntegral ((capBytes * 3) `div` 2) :: Double
          t = (fromIntegral workingBytes - lo) / max 1.0 (hi - lo)
       in fastBw * (1.0 - t) + slowBw * t

-- | Estimate effective memory bandwidth (bytes/s) for a working set of
-- @workingBytes@ across the CPU L1d / L2 / L3 / DRAM hierarchy.
cpuEffectiveBandwidth :: CPUProfile -> Int -> Double
cpuEffectiveBandwidth p workingBytes =
  let nCores = max 1 (cpuNumCores p)
      l1Cap = max 4096 (clSizeBytes (cpuL1d p))
      l2Cap = max l1Cap (clSizeBytes (cpuL2 p) * nCores)
      l3Cap = max l2Cap (clSizeBytes (cpuL3 p))
      bwDram = max 1.0e8 (cpuDramBandwidth p)
      bwL3 = max bwDram (clBandwidth (cpuL3 p))
      bwL2 = max bwL3 (clBandwidth (cpuL2 p) * fromIntegral nCores)
      bwL1 = max bwL2 (clBandwidth (cpuL1d p) * fromIntegral nCores)
   in if workingBytes <= (l1Cap * 3) `div` 2
        then blendTierBw workingBytes l1Cap bwL1 bwL2
        else if workingBytes <= (l2Cap * 3) `div` 2
          then blendTierBw workingBytes l2Cap bwL2 bwL3
          else blendTierBw workingBytes l3Cap bwL3 bwDram

-- | Estimate effective memory bandwidth (bytes/s) on GPU across L2 / HBM.
gpuEffectiveBandwidth :: GPUProfile -> Int -> Double
gpuEffectiveBandwidth p workingBytes =
  let bwHbm = max 1.0e9 (gpuHbmBandwidth p)
      bwL2 = max bwHbm (if gpuL2Bandwidth p > 0.0 then gpuL2Bandwidth p else bwHbm * 2.2)
      l2Cap = max 65536 (gpuL2Bytes p)
   in blendTierBw workingBytes l2Cap bwL2 bwHbm

hardwarePeakFlops :: HardwareProfile -> Double
hardwarePeakFlops (HWProfileCPU p) = cpuPeakFlopsDouble p
hardwarePeakFlops (HWProfileGPU p) = gpuPeakFP32Flops p

-- | Precision-aware sustained peak FLOP/s for a given scalar element tag and byte width.
hardwarePeakFlopsFor :: HardwareProfile -> Text.Text -> Int -> Double
hardwarePeakFlopsFor (HWProfileCPU p) elemTag elemBytes
  | elemTag `elem` ["f32", "cf32", "c32", "i32", "u32"] || elemBytes <= 4 = cpuPeakFlopsFloat p
  | otherwise = cpuPeakFlopsDouble p
hardwarePeakFlopsFor (HWProfileGPU p) elemTag elemBytes
  | elemTag `elem` ["f64", "cf64", "c64"] || (elemTag == "" && elemBytes >= 8) = gpuPeakFlopsDouble p
  | elemTag `elem` ["f16", "bf16"] && gpuPeakTensorFlops p > 0.0 = gpuPeakTensorFlops p
  | otherwise = gpuPeakFP32Flops p

-- | Precision-aware sustained transcendental (@exp@/@sin@/@log@) ops/s.
hardwareTranscFlopsFor :: HardwareProfile -> Text.Text -> Int -> Double
hardwareTranscFlopsFor (HWProfileCPU p) elemTag elemBytes
  | elemTag `elem` ["f32", "cf32", "c32"] || elemBytes <= 4 =
      if cpuTranscFlopsF32 p > 0.0 then cpuTranscFlopsF32 p else max 1.0e8 (cpuPeakFlopsFloat p / 10.0)
  | otherwise =
      if cpuTranscFlopsF64 p > 0.0 then cpuTranscFlopsF64 p else max 1.0e8 (cpuPeakFlopsDouble p / 12.0)
hardwareTranscFlopsFor (HWProfileGPU p) elemTag elemBytes
  | elemTag `elem` ["f64", "cf64", "c64"] || (elemTag == "" && elemBytes >= 8) =
      if gpuTranscFlopsF64 p > 0.0 then gpuTranscFlopsF64 p else max 1.0e8 (gpuPeakFlopsDouble p * 0.45)
  | otherwise =
      if gpuTranscFlopsF32 p > 0.0 then gpuTranscFlopsF32 p else max 1.0e8 (gpuPeakFP32Flops p / 8.0)

hardwareMemBandwidth :: HardwareProfile -> Double
hardwareMemBandwidth (HWProfileCPU p) = cpuDramBandwidth p
hardwareMemBandwidth (HWProfileGPU p) = gpuHbmBandwidth p

hardwareLaunchLatencySec :: HardwareProfile -> Double
hardwareLaunchLatencySec (HWProfileCPU p) = max 1.0e-8 (cpuParLaunchNs p * 1.0e-9)
hardwareLaunchLatencySec (HWProfileGPU p) = max 1.0e-8 (gpuLaunchLatencyNs p * 1.0e-9)

hardwareBarrierLatencySec :: HardwareProfile -> Double
hardwareBarrierLatencySec (HWProfileCPU p) =
  max 1.0e-8 ((if cpuSyncBarrierNs p > 0.0 then cpuSyncBarrierNs p else 2500.0) * 1.0e-9)
hardwareBarrierLatencySec (HWProfileGPU p) =
  max 1.0e-8 ((if gpuBarrierLatencyNs p > 0.0 then gpuBarrierLatencyNs p else 4000.0) * 1.0e-9)

hardwareSerialStepSec :: HardwareProfile -> Double
hardwareSerialStepSec (HWProfileCPU p) =
  max 1.0e-10 ((if cpuSerialStepNs p > 0.0 then cpuSerialStepNs p else 2.0) * 1.0e-9)
hardwareSerialStepSec (HWProfileGPU p) =
  max 1.0e-9 ((if gpuSerialStepNs p > 0.0 then gpuSerialStepNs p else 90.0) * 1.0e-9)

hardwareTransposeBwRatio :: HardwareProfile -> Double
hardwareTransposeBwRatio (HWProfileCPU p) =
  if cpuTransposeBwRatio p > 0.0 then max 0.1 (min 1.0 (cpuTransposeBwRatio p)) else 0.55
hardwareTransposeBwRatio (HWProfileGPU _) = 0.80

--------------------------------------------------------------------------------
-- 4. Calibrated Built-In Presets
--------------------------------------------------------------------------------

defaultCPUProfile :: CPUProfile
defaultCPUProfile =
  CPUProfile
    { cpuName = "x86_64-avx2-default",
      cpuX86Features = x86AVX2,
      cpuNumCores = 8,
      cpuSimdBytes = 32,
      cpuNumVecRegs = 16,
      cpuFmaUnitsPerCore = 2,
      cpuFmaLatency = 4,
      cpuClockGHz = 3.5,
      cpuL1d = CacheLevel "L1d" (32 * 1024) 64 2.0e11 1.2 1,
      cpuL2 = CacheLevel "L2" (256 * 1024) 64 8.0e10 4.0 1,
      cpuL3 = CacheLevel "L3" (16 * 1024 * 1024) 64 2.5e11 14.0 8,
      cpuDramBandwidth = 5.0e10,
      cpuParLaunchNs = 150.0,
      cpuPeakFlopsF64 = 0.0,
      cpuPeakFlopsF32 = 0.0,
      cpuSingleCoreFlopsF64 = 0.0,
      cpuTranscFlopsF64 = 0.0,
      cpuTranscFlopsF32 = 0.0,
      cpuSyncBarrierNs = 2500.0,
      cpuSerialStepNs = 2.0,
      cpuTransposeBwRatio = 0.55,
      cpuPerfSource = PerfAnalytical
    }

portableCPUProfile :: CPUProfile
portableCPUProfile =
  defaultCPUProfile
    { cpuName = "portable-sse2",
      cpuX86Features = x86Baseline,
      cpuSimdBytes = 16,
      cpuFmaUnitsPerCore = 1
    }

wmmaShapesForSM :: CUDAFeatures -> [WMMAShape]
wmmaShapesForSM fs =
  [WMMAShape 16 16 16 "f16" | cudaHasWMMAFP16 fs]
    <> [WMMAShape 16 16 16 "bf16" | cudaHasWMMABF16 fs]
    <> [WMMAShape 16 16 8 "tf32" | cudaHasWMMATF32 fs]

gtx1650TiProfile :: GPUProfile
gtx1650TiProfile =
  GPUProfile
    { gpuName = "NVIDIA GeForce GTX 1650 Ti (SM 7.5, no Tensor Cores)",
      gpuCUDAFeatures = cudaSM75,
      gpuNumSMs = 16,
      gpuWarpSize = 32,
      gpuMaxThreadsPerBlock = 1024,
      gpuMaxThreadsPerSM = 1024,
      gpuMaxBlocksPerSM = 16,
      gpuSmemPerBlockBytes = 48 * 1024,
      gpuSmemPerSMBytes = 64 * 1024,
      gpuSmemBanks = 32,
      gpuRegsPerSM = 65536,
      gpuMaxRegsPerThread = 255,
      gpuL2Bytes = 1024 * 1024,
      gpuHbmBandwidth = 1.92e11,
      gpuPeakFP32Flops = 3.0e12,
      gpuPeakTensorFlops = 0.0,
      gpuLaunchLatencyNs = 3500.0,
      gpuSupportsCpAsync = False,
      gpuWMMAShapes = [],
      gpuPeakFP64Flops = 3.0e12 / 32.0,
      gpuL2Bandwidth = 1.92e11 * 2.2,
      gpuTranscFlopsF32 = 3.0e12 / 8.0,
      gpuTranscFlopsF64 = (3.0e12 / 32.0) * 0.45,
      gpuBarrierLatencyNs = 4000.0,
      gpuSerialStepNs = 90.0,
      gpuPerfSource = PerfAnalytical
    }

rtx3090Profile :: GPUProfile
rtx3090Profile =
  GPUProfile
    { gpuName = "NVIDIA GeForce RTX 3090 (SM 8.6)",
      gpuCUDAFeatures = cudaSM86,
      gpuNumSMs = 82,
      gpuWarpSize = 32,
      gpuMaxThreadsPerBlock = 1024,
      gpuMaxThreadsPerSM = 1536,
      gpuMaxBlocksPerSM = 16,
      gpuSmemPerBlockBytes = 48 * 1024,
      gpuSmemPerSMBytes = 100 * 1024,
      gpuSmemBanks = 32,
      gpuRegsPerSM = 65536,
      gpuMaxRegsPerThread = 255,
      gpuL2Bytes = 6 * 1024 * 1024,
      gpuHbmBandwidth = 9.36e11,
      gpuPeakFP32Flops = 3.56e13,
      gpuPeakTensorFlops = 1.42e14,
      gpuLaunchLatencyNs = 3000.0,
      gpuSupportsCpAsync = True,
      gpuWMMAShapes = wmmaShapesForSM cudaSM86,
      gpuPeakFP64Flops = 3.56e13 / 64.0,
      gpuL2Bandwidth = 9.36e11 * 2.5,
      gpuTranscFlopsF32 = 3.56e13 / 8.0,
      gpuTranscFlopsF64 = (3.56e13 / 64.0) * 0.45,
      gpuBarrierLatencyNs = 3500.0,
      gpuSerialStepNs = 70.0,
      gpuPerfSource = PerfAnalytical
    }

a100Profile :: GPUProfile
a100Profile =
  GPUProfile
    { gpuName = "NVIDIA A100 80GB (SM 8.0)",
      gpuCUDAFeatures = cudaSM80,
      gpuNumSMs = 108,
      gpuWarpSize = 32,
      gpuMaxThreadsPerBlock = 1024,
      gpuMaxThreadsPerSM = 2048,
      gpuMaxBlocksPerSM = 32,
      gpuSmemPerBlockBytes = 48 * 1024,
      gpuSmemPerSMBytes = 164 * 1024,
      gpuSmemBanks = 32,
      gpuRegsPerSM = 65536,
      gpuMaxRegsPerThread = 255,
      gpuL2Bytes = 40 * 1024 * 1024,
      gpuHbmBandwidth = 2.0e12,
      gpuPeakFP32Flops = 1.95e13,
      gpuPeakTensorFlops = 3.12e14,
      gpuLaunchLatencyNs = 2500.0,
      gpuSupportsCpAsync = True,
      gpuWMMAShapes = wmmaShapesForSM cudaSM80,
      gpuPeakFP64Flops = 9.75e12,
      gpuL2Bandwidth = 4.4e12,
      gpuTranscFlopsF32 = 1.95e13 / 8.0,
      gpuTranscFlopsF64 = 9.75e12 * 0.45,
      gpuBarrierLatencyNs = 3000.0,
      gpuSerialStepNs = 65.0,
      gpuPerfSource = PerfAnalytical
    }

h100Profile :: GPUProfile
h100Profile =
  GPUProfile
    { gpuName = "NVIDIA H100 SXM (SM 9.0)",
      gpuCUDAFeatures = cudaSM90,
      gpuNumSMs = 132,
      gpuWarpSize = 32,
      gpuMaxThreadsPerBlock = 1024,
      gpuMaxThreadsPerSM = 2048,
      gpuMaxBlocksPerSM = 32,
      gpuSmemPerBlockBytes = 48 * 1024,
      gpuSmemPerSMBytes = 228 * 1024,
      gpuSmemBanks = 32,
      gpuRegsPerSM = 65536,
      gpuMaxRegsPerThread = 255,
      gpuL2Bytes = 50 * 1024 * 1024,
      gpuHbmBandwidth = 3.35e12,
      gpuPeakFP32Flops = 6.7e13,
      gpuPeakTensorFlops = 9.89e14,
      gpuLaunchLatencyNs = 2000.0,
      gpuSupportsCpAsync = True,
      gpuWMMAShapes = wmmaShapesForSM cudaSM90,
      gpuPeakFP64Flops = 3.35e13,
      gpuL2Bandwidth = 7.4e12,
      gpuTranscFlopsF32 = 6.7e13 / 8.0,
      gpuTranscFlopsF64 = 3.35e13 * 0.45,
      gpuBarrierLatencyNs = 2500.0,
      gpuSerialStepNs = 55.0,
      gpuPerfSource = PerfAnalytical
    }

--------------------------------------------------------------------------------
-- 5. Live Host Hardware Probing
--------------------------------------------------------------------------------

-- | Probe the current host CPU's ISA features, physical core count, clock rate,
-- and L1d/L2/L3 cache hierarchy from Linux sysfs / CPUID.
observeHostCPUProfile :: IO CPUProfile
observeHostCPUProfile = do
  fs <- observeHostX86Features
  hw <- queryHostCPUHwInfo
  let nCores = max 1 (hwNumPhysicalCores hw)
      hasAvx512 = hasX86Feature fs X86_AVX512F
      hasAvx2 = hasX86Feature fs X86_AVX2
      hasAvx = hasX86Feature fs X86_AVX
      simdB = if hasAvx512 then 64 else if hasAvx || hasAvx2 then 32 else 16
      numVecRegs = if hasAvx512 then 32 else 16
      fmaUnits = if hasX86Feature fs X86_FMA then 2 else 1
      clk = max 1.0 (hwClockGHz hw)
      l1Bw = fromIntegral simdB * 2.0 * clk * 1.0e9
      l2Bw = l1Bw * 0.45
      l3Bw = min 5.0e11 (l2Bw * fromIntegral nCores * 0.45)
  pure
    CPUProfile
      { cpuName = Text.pack (hwModelName hw),
        cpuX86Features = fs,
        cpuNumCores = nCores,
        cpuSimdBytes = simdB,
        cpuNumVecRegs = numVecRegs,
        cpuFmaUnitsPerCore = fmaUnits,
        cpuFmaLatency = 4,
        cpuClockGHz = clk,
        cpuL1d = CacheLevel "L1d" (hwL1dSizeBytes hw) (hwL1dLineBytes hw) l1Bw 1.2 1,
        cpuL2 = CacheLevel "L2" (hwL2SizeBytes hw) (hwL2LineBytes hw) l2Bw 4.0 1,
        cpuL3 = CacheLevel "L3" (hwL3SizeBytes hw) (hwL3LineBytes hw) l3Bw 14.0 nCores,
        cpuDramBandwidth = 5.0e10,
        cpuParLaunchNs = 150.0,
        cpuPeakFlopsF64 = 0.0,
        cpuPeakFlopsF32 = 0.0,
        cpuSingleCoreFlopsF64 = 0.0,
        cpuTranscFlopsF64 = 0.0,
        cpuTranscFlopsF32 = 0.0,
        cpuSyncBarrierNs = 2500.0,
        cpuSerialStepNs = 2.0,
        cpuTransposeBwRatio = 0.55,
        cpuPerfSource = PerfAnalytical
      }

{-# NOINLINE cachedHostCPUProfileRef #-}
cachedHostCPUProfileRef :: IORef (Maybe CPUProfile)
cachedHostCPUProfileRef = unsafePerformIO (newIORef Nothing)

-- | Process-cached live host 'CPUProfile' probe (avoids re-reading sysfs/CPUID
-- on every 'evalTensorC' call while still auto-detecting host AVX-512/AVX2,
-- physical core count, and L1/L2/L3 caches).
observeDefaultCPUProfile :: IO CPUProfile
observeDefaultCPUProfile = do
  m <- readIORef cachedHostCPUProfileRef
  case m of
    Just cp -> pure cp
    Nothing -> do
      cp <- observeHostCPUProfile
      atomicModifyIORef' cachedHostCPUProfileRef $ \cur ->
        case cur of
          Just existing -> (Just existing, existing)
          Nothing -> (Just cp, cp)

-- | Query microarchitecture and memory-hierarchy limits directly from a live
-- CUDA 'CUdevice'.
observeGPUProfile :: CUdevice -> IO GPUProfile
observeGPUProfile dev = do
  fs <- observeCUDAFeatures dev
  devName <- Text.pack <$> cuDeviceGetName dev
  let getAttr attr defVal = do
        res <- try $ bracket malloc free $ \ip -> do
          cuDeviceGetAttribute ip attr dev
          fromIntegral <$> peek ip
        case res :: Either SomeException Int of
          Right v | v > 0 -> pure v
          _ -> pure defVal
  numSMs <- getAttr CU_DEVICE_ATTRIBUTE_MULTIPROCESSOR_COUNT 32
  warpSz <- getAttr CU_DEVICE_ATTRIBUTE_WARP_SIZE 32
  maxThrBlk <- getAttr CU_DEVICE_ATTRIBUTE_MAX_THREADS_PER_BLOCK 1024
  maxThrSM <- getAttr CU_DEVICE_ATTRIBUTE_MAX_THREADS_PER_MULTIPROCESSOR 1536
  maxBlkSM <- getAttr CU_DEVICE_ATTRIBUTE_MAX_BLOCKS_PER_MULTIPROCESSOR 16
  smemBlk <- getAttr CU_DEVICE_ATTRIBUTE_MAX_SHARED_MEMORY_PER_BLOCK (48 * 1024)
  _smemOptIn <- getAttr CU_DEVICE_ATTRIBUTE_MAX_SHARED_MEMORY_PER_BLOCK_OPTIN smemBlk
  smemSM <- getAttr CU_DEVICE_ATTRIBUTE_MAX_SHARED_MEMORY_PER_MULTIPROCESSOR (64 * 1024)
  regsSM <- getAttr CU_DEVICE_ATTRIBUTE_MAX_REGISTERS_PER_MULTIPROCESSOR 65536
  l2Sz <- getAttr CU_DEVICE_ATTRIBUTE_L2_CACHE_SIZE (2 * 1024 * 1024)
  clkKHz <- getAttr CU_DEVICE_ATTRIBUTE_CLOCK_RATE 1500000
  memClkKHz <- getAttr CU_DEVICE_ATTRIBUTE_MEMORY_CLOCK_RATE 6000000
  busBits <- getAttr CU_DEVICE_ATTRIBUTE_GLOBAL_MEMORY_BUS_WIDTH 256
  let -- Effective DDR bandwidth: memClock (Hz) * 2 * (busWidth / 8)
      hbmBw = fromIntegral memClkKHz * 1.0e3 * 2.0 * (fromIntegral busBits / 8.0)
      -- Approximate FP32 CUDA cores per SM by architecture generation
      fp32PerSM =
        if fs >= cudaSM 8 6
          then 128 :: Double
          else if fs >= cudaSM 7 0 then 64.0 else 128.0
      peakFP32 = fromIntegral numSMs * fp32PerSM * 2.0 * (fromIntegral clkKHz * 1.0e3)
      -- GTX 16xx Turing (TU116/TU117) lacks Tensor Cores despite SM 7.5!
      isGTX16 = "GTX 16" `Text.isInfixOf` devName
      wmmaList = if isGTX16 then [] else wmmaShapesForSM fs
      peakTensor = if null wmmaList then 0.0 else peakFP32 * 8.0
      peakFP64 = max 1.0e9 (peakFP32 * gpuAnalyticalFP64Ratio devName fs)
  pure
    GPUProfile
      { gpuName = devName,
        gpuCUDAFeatures = fs,
        gpuNumSMs = numSMs,
        gpuWarpSize = warpSz,
        gpuMaxThreadsPerBlock = maxThrBlk,
        gpuMaxThreadsPerSM = maxThrSM,
        gpuMaxBlocksPerSM = maxBlkSM,
        gpuSmemPerBlockBytes = smemBlk,
        gpuSmemPerSMBytes = smemSM,
        gpuSmemBanks = 32,
        gpuRegsPerSM = regsSM,
        gpuMaxRegsPerThread = 255,
        gpuL2Bytes = l2Sz,
        gpuHbmBandwidth = hbmBw,
        gpuPeakFP32Flops = peakFP32,
        gpuPeakTensorFlops = peakTensor,
        gpuLaunchLatencyNs = 3000.0,
        gpuSupportsCpAsync = cudaHasCpAsync fs,
        gpuWMMAShapes = wmmaList,
        gpuPeakFP64Flops = peakFP64,
        gpuL2Bandwidth = hbmBw * 2.2,
        gpuTranscFlopsF32 = peakFP32 / 8.0,
        gpuTranscFlopsF64 = peakFP64 * 0.45,
        gpuBarrierLatencyNs = 4000.0,
        gpuSerialStepNs = 90.0,
        gpuPerfSource = PerfAnalytical
      }

-- | Probe CUDA device 0 if available, falling back to 'a100Profile' on
-- headless CPU-only hosts.
observeDefaultGPUProfile :: IO GPUProfile
observeDefaultGPUProfile = do
  res <- try (cuInit 0 >> withCuDevice 0 observeGPUProfile)
  case res :: Either SomeException GPUProfile of
    Right gp -> pure gp
    Left _ -> pure a100Profile

-- | Probe both host CPU and optional CUDA device 0 into a 'MachineProfile'.
observeMachineProfile :: IO MachineProfile
observeMachineProfile = do
  cp <- observeHostCPUProfile
  eGpu <- try (cuInit 0 >> withCuDevice 0 observeGPUProfile)
  let mGpu = case eGpu :: Either SomeException GPUProfile of
        Right gp -> Just gp
        Left _ -> Nothing
  pure (MachineProfile cp mGpu)

--------------------------------------------------------------------------------
-- 6. Persistence: Save, Load, v1->v2 Upgrade, & Compile-Time Template Haskell
--------------------------------------------------------------------------------

hardwareProfileFormatVersion :: String
hardwareProfileFormatVersion = "-- janus-hw-profile-v2"

stripHeaderComments :: String -> String
stripHeaderComments =
  unlines . filter (not . isPrefixOf "--") . lines

-- | Upgrade legacy @janus-hw-profile-v1@ 'Show' records by appending default
-- v2 fields to any @CPUProfile { ... }@ or @GPUProfile { ... }@ record that
-- predates the measured-performance fields.
upgradeV1ProfileText :: String -> String
upgradeV1ProfileText = go
  where
    cpuV2Suffix =
      ", cpuPeakFlopsF64 = 0.0, cpuPeakFlopsF32 = 0.0, cpuSingleCoreFlopsF64 = 0.0"
        <> ", cpuTranscFlopsF64 = 0.0, cpuTranscFlopsF32 = 0.0, cpuSyncBarrierNs = 2500.0"
        <> ", cpuSerialStepNs = 2.0, cpuTransposeBwRatio = 0.55, cpuPerfSource = PerfAnalytical"
    gpuV2Suffix =
      ", gpuPeakFP64Flops = 0.0, gpuL2Bandwidth = 0.0, gpuTranscFlopsF32 = 0.0"
        <> ", gpuTranscFlopsF64 = 0.0, gpuBarrierLatencyNs = 4000.0, gpuSerialStepNs = 90.0"
        <> ", gpuPerfSource = PerfAnalytical"

    go [] = []
    go s@(c : cs)
      | "CPUProfile {" `isPrefixOf` s =
          let (body, rest) = splitBalanced (drop (length ("CPUProfile {" :: String)) s)
              body' = upgradeV1ProfileText body
              patched =
                if "cpuPerfSource" `isInfixOfStr` body'
                  then body'
                  else body' <> cpuV2Suffix
           in "CPUProfile {" <> patched <> "}" <> go rest
      | "GPUProfile {" `isPrefixOf` s =
          let (body, rest) = splitBalanced (drop (length ("GPUProfile {" :: String)) s)
              body' = upgradeV1ProfileText body
              patched =
                if "gpuPerfSource" `isInfixOfStr` body'
                  then body'
                  else body' <> gpuV2Suffix
           in "GPUProfile {" <> patched <> "}" <> go rest
      | otherwise = c : go cs

    isInfixOfStr :: String -> String -> Bool
    isInfixOfStr needle hay = any (needle `isPrefixOf`) (tailsStr hay)
      where
        tailsStr [] = [[]]
        tailsStr xs@(_ : ys) = xs : tailsStr ys

    splitBalanced :: String -> (String, String)
    splitBalanced = walk (0 :: Int) False []
      where
        walk _ _ acc [] = (reverse acc, [])
        walk d True acc ('\\' : c : cs) = walk d True (c : '\\' : acc) cs
        walk d True acc ('"' : cs) = walk d False ('"' : acc) cs
        walk d True acc (c : cs) = walk d True (c : acc) cs
        walk d False acc ('"' : cs) = walk d True ('"' : acc) cs
        walk d False acc ('{' : cs) = walk (d + 1) False ('{' : acc) cs
        walk 0 False acc ('}' : cs) = (reverse acc, cs)
        walk d False acc ('}' : cs) = walk (d - 1) False ('}' : acc) cs
        walk d False acc (c : cs) = walk d False (c : acc) cs

formatHardwareProfile :: HardwareProfile -> String
formatHardwareProfile hp =
  unlines
    [ hardwareProfileFormatVersion,
      "-- Edit or commit this file for reproducible cross-target optimization.",
      show hp
    ]

parseHardwareProfile :: FilePath -> String -> Either String HardwareProfile
parseHardwareProfile path raw =
  let body = stripHeaderComments raw
   in case readMaybe @HardwareProfile body of
        Just hp -> Right hp
        Nothing ->
          case readMaybe @HardwareProfile (upgradeV1ProfileText body) of
            Just hp -> Right hp
            Nothing -> Left ("Janus.Backend.C.Hardware: failed to parse HardwareProfile from " <> path)

writeFileEnsuringDir :: FilePath -> String -> IO ()
writeFileEnsuringDir path content = do
  let dir = takeDirectory path
  if null dir || dir == "."
    then pure ()
    else createDirectoryIfMissing True dir
  writeFile path content

-- | Save a 'HardwareProfile' (CPU or GPU) to disk in a human-readable,
-- version-tagged format.
saveHardwareProfile :: FilePath -> HardwareProfile -> IO ()
saveHardwareProfile path hp = writeFileEnsuringDir path (formatHardwareProfile hp)

-- | Load a saved 'HardwareProfile' from disk, returning @Left err@ on parse failure.
loadHardwareProfileEither :: FilePath -> IO (Either String HardwareProfile)
loadHardwareProfileEither path = parseHardwareProfile path <$> readFile path

-- | Load a saved 'HardwareProfile' from disk, throwing an 'IOError' on parse failure.
loadHardwareProfile :: FilePath -> IO HardwareProfile
loadHardwareProfile path = do
  eRes <- loadHardwareProfileEither path
  case eRes of
    Right hp -> pure hp
    Left err -> ioError (userError err)

-- | Embed a saved 'HardwareProfile' file at compile time via Template Haskell,
-- registering @path@ via 'THS.qAddDependentFile' so GHC recompiles
-- automatically whenever the profile file changes.
--
-- @
-- targetGPU :: HardwareProfile
-- targetGPU = $(loadHardwareProfileTH "profiles/a100.hw")
-- @
loadHardwareProfileTH :: FilePath -> TH.Q TH.Exp
loadHardwareProfileTH path = do
  THS.qAddDependentFile path
  raw <- TH.runIO (readFile path)
  case parseHardwareProfile path raw of
    Right hp -> THS.lift hp
    Left err -> fail err

formatMachineProfile :: MachineProfile -> String
formatMachineProfile mp =
  unlines
    [ hardwareProfileFormatVersion,
      "-- Bundled CPU + optional GPU MachineProfile.",
      show mp
    ]

parseMachineProfile :: FilePath -> String -> Either String MachineProfile
parseMachineProfile path raw =
  let body = stripHeaderComments raw
   in case readMaybe @MachineProfile body of
        Just mp -> Right mp
        Nothing ->
          case readMaybe @MachineProfile (upgradeV1ProfileText body) of
            Just mp -> Right mp
            Nothing -> Left ("Janus.Backend.C.Hardware: failed to parse MachineProfile from " <> path)

-- | Load either a 'MachineProfile' or a single-device 'HardwareProfile' info
-- file, normalizing the latter into a 'MachineProfile' (filling missing CPU
-- with 'defaultCPUProfile').
loadAnyMachineProfileEither :: FilePath -> IO (Either String MachineProfile)
loadAnyMachineProfileEither path = do
  eRaw <- try @SomeException (readFile path)
  case eRaw of
    Left err -> pure (Left ("Janus.Backend.C.Hardware: failed to read " <> path <> ": " <> show err))
    Right raw ->
      case parseMachineProfile path raw of
        Right mp -> pure (Right mp)
        Left _ ->
          case parseHardwareProfile path raw of
            Right (HWProfileCPU cp) -> pure (Right (MachineProfile cp Nothing))
            Right (HWProfileGPU gp) -> pure (Right (MachineProfile defaultCPUProfile (Just gp)))
            Left err -> pure (Left err)

{-# NOINLINE cachedEnvMachineProfileRef #-}
cachedEnvMachineProfileRef :: IORef (Maybe (FilePath, MachineProfile))
cachedEnvMachineProfileRef = unsafePerformIO (newIORef Nothing)

-- | If the @JANUS_HW_PROFILE@ environment variable is set, load (and cache by
-- file path) the referenced 'MachineProfile' or 'HardwareProfile' info file.
resolveEnvMachineProfile :: IO (Maybe MachineProfile)
resolveEnvMachineProfile = do
  mPath <- lookupEnv "JANUS_HW_PROFILE"
  case mPath of
    Nothing -> pure Nothing
    Just "" -> pure Nothing
    Just fp -> do
      cached <- readIORef cachedEnvMachineProfileRef
      case cached of
        Just (fp0, mp) | fp0 == fp -> pure (Just mp)
        _ -> do
          eMp <- loadAnyMachineProfileEither fp
          case eMp of
            Left _ -> pure Nothing
            Right mp -> do
              atomicModifyIORef' cachedEnvMachineProfileRef (\_ -> (Just (fp, mp), ()))
              pure (Just mp)

saveMachineProfile :: FilePath -> MachineProfile -> IO ()
saveMachineProfile path mp = writeFileEnsuringDir path (formatMachineProfile mp)

loadMachineProfileEither :: FilePath -> IO (Either String MachineProfile)
loadMachineProfileEither path = parseMachineProfile path <$> readFile path

loadMachineProfile :: FilePath -> IO MachineProfile
loadMachineProfile path = do
  eRes <- loadMachineProfileEither path
  case eRes of
    Right mp -> pure mp
    Left err -> ioError (userError err)

loadMachineProfileTH :: FilePath -> TH.Q TH.Exp
loadMachineProfileTH path = do
  THS.qAddDependentFile path
  raw <- TH.runIO (readFile path)
  case parseMachineProfile path raw of
    Right mp -> THS.lift mp
    Left err -> fail err

-- | Probe host CPU and save it as a 'HardwareProfile' at @path@.
observeAndSaveCPUProfile :: FilePath -> IO CPUProfile
observeAndSaveCPUProfile path = do
  cp <- observeHostCPUProfile
  saveHardwareProfile path (HWProfileCPU cp)
  pure cp

-- | Probe a CUDA device and save it as a 'HardwareProfile' at @path@.
observeAndSaveGPUProfile :: FilePath -> CUdevice -> IO GPUProfile
observeAndSaveGPUProfile path dev = do
  gp <- observeGPUProfile dev
  saveHardwareProfile path (HWProfileGPU gp)
  pure gp

-- | Probe the host CPU (or GPU when @useGPU == True@) and save to @path@.
observeAndSaveHardwareProfile :: Bool -> FilePath -> IO HardwareProfile
observeAndSaveHardwareProfile useGPU path = do
  hp <-
    if useGPU
      then HWProfileGPU <$> observeDefaultGPUProfile
      else HWProfileCPU <$> observeHostCPUProfile
  saveHardwareProfile path hp
  pure hp

-- | Probe both host CPU and optional GPU 0 and save as a 'MachineProfile' at @path@.
observeAndSaveMachineProfile :: FilePath -> IO MachineProfile
observeAndSaveMachineProfile path = do
  mp <- observeMachineProfile
  saveMachineProfile path mp
  pure mp
