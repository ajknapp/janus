{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Hardware-calibrated Roofline cost models, typed 'ScalarKind' metadata,
-- tropical @(max, +)@ Roofline expressions (shared between concrete evaluation
-- and kind-typed MILP epigraph constraints), layout classification, and
-- Foil-scoped gather\/index analyzers.
module Janus.Tensor.Compile.ILP.Cost
  ( -- * Typed Scalar Kind Metadata
    ScalarKind (..),
    scalarKindOf,
    parseScalarKind,
    scalarKindTag,
    scalarKindBytes,
    scalarKindIsComplex,
    scalarKindIsFP32Class,
    scalarKindIsBool,
    pickDominantScalarKind,
    dominantBindingScalarKind,

    -- * Hardware-Calibrated Cost Models & Tropical Roofline Algebra
    ILPCostModel (..),
    cpuILPCostModel,
    gpuILPCostModel,
    memoryFirstILPCostModel,
    ilpCostModelFromHardware,
    icPeakFlopsFor,
    icTranscFlopsFor,
    smoothRoofline,
    effBandwidth,
    effComputePeaks,
    RooflineExpr (..),
    evalRoofline,
    emitRooflineMILP,

    -- * Layout Classification, Access & ALU Penalties
    LayoutFlags (..),
    classifyLayout,
    layoutAccessPenaltyBytes,
    layoutIndexAluFlops,

    -- * Foil Expression & Gather Analyzers
    evalSIxSafe,
    sixIsKnown,
    IndexWalkPolicy (..),
    allExprIndices,
    isPureContigViewExpr,
    ixIsSimpleVar,
    morphGatherPenalty,
    ixGatherInfo,
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import Foreign.Storable (Storable (sizeOf))
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    CacheLevel (..),
    GPUProfile (..),
    HardwareProfile (..),
    cpuEffectiveBandwidth,
    cpuPeakFlopsDouble,
    cpuPeakFlopsFloat,
    cpuSingleCorePeakFlopsDouble,
    gpuEffectiveBandwidth,
    gpuPeakFlopsDouble,
    hardwareBarrierLatencySec,
    hardwareLaunchLatencySec,
    hardwareMemBandwidth,
    hardwarePeakFlops,
    hardwarePeakFlopsFor,
    hardwareSerialStepSec,
    hardwareTranscFlopsFor,
    hardwareTransposeBwRatio,
  )
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.Cluster (SomeClusterBinding (..))
import Janus.Tensor.Compile.DagWalk (sixEvalSizeDefault)
import Janus.Tensor.Compile.ILP.Solver
  ( ContVar,
    LinExpr,
    MILPBuilder,
    MILPSolution,
    addContVar,
    addLinGe,
    evalLinExpr,
    linConst,
    linSum,
    linVar,
    negInf,
    posInf,
    (.>=.),
  )
import Janus.Tensor.Compile.Layout
  ( InterleaveStyle (..),
    LayoutLevelSpec (..),
    PadSpec (..),
    TensorLayout (..),
    layoutInnermostUnitAxis,
    layoutIsRowMajor,
  )
import Janus.Tensor.Foil (binderId, nameId)
import Janus.Tensor.IR
  ( HExprArgs (..),
    RawExpr (..),
    RawIx (..),
    RawNode,
    ScalarBinOp (..),
    ScalarUnOp (..),
  )
import Janus.Tensor.Index
  ( DimEnv,
    DimSpec (..),
    IxAffine (..),
    IxIso (..),
    IxMorph (..),
    IxPrism (..),
    SIx (..),
    isOrdinalIdentityIso,
    sixFlatDims,
  )

--------------------------------------------------------------------------------
-- 1. Typed Scalar Kind Metadata
--------------------------------------------------------------------------------

-- | Typed scalar element classification replacing stringly-typed @"f32"@ /
-- @"cf64"@ / @"bool"@ checks across Cost, FusionGraph, EdgePrune, Estimate,
-- and LoopModel.
data ScalarKind
  = SKFloat16
  | SKBFloat16
  | SKFloat32
  | SKFloat64
  | SKComplex32
  | SKComplex64
  | SKInt32
  | SKInt64
  | SKUInt32
  | SKUInt64
  | SKBool
  | SKOther !Text.Text !Int
  deriving stock (Eq, Ord, Show, Read)

parseScalarKind :: Text.Text -> Int -> ScalarKind
parseScalarKind tag eb = case tag of
  "f16" -> SKFloat16
  "bf16" -> SKBFloat16
  "f32" -> SKFloat32
  "f64" -> SKFloat64
  "cf32" -> SKComplex32
  "c32" -> SKComplex32
  "cf64" -> SKComplex64
  "c64" -> SKComplex64
  "i32" -> SKInt32
  "i64" -> SKInt64
  "u32" -> SKUInt32
  "u64" -> SKUInt64
  "bool" -> SKBool
  "" -> if eb <= 4 then SKFloat32 else SKFloat64
  other -> SKOther other (max 1 eb)

scalarKindOf :: forall a. (TensorScalar a) => Proxy a -> ScalarKind
scalarKindOf p = parseScalarKind (scalarName p) (sizeOf (undefined :: a))

scalarKindTag :: ScalarKind -> Text.Text
scalarKindTag = \case
  SKFloat16 -> "f16"
  SKBFloat16 -> "bf16"
  SKFloat32 -> "f32"
  SKFloat64 -> "f64"
  SKComplex32 -> "cf32"
  SKComplex64 -> "cf64"
  SKInt32 -> "i32"
  SKInt64 -> "i64"
  SKUInt32 -> "u32"
  SKUInt64 -> "u64"
  SKBool -> "bool"
  SKOther t _ -> t

scalarKindBytes :: ScalarKind -> Int
scalarKindBytes = \case
  SKFloat16 -> 2
  SKBFloat16 -> 2
  SKFloat32 -> 4
  SKFloat64 -> 8
  SKComplex32 -> 8
  SKComplex64 -> 16
  SKInt32 -> 4
  SKInt64 -> 8
  SKUInt32 -> 4
  SKUInt64 -> 8
  SKBool -> 1
  SKOther _ b -> max 1 b

scalarKindIsComplex :: ScalarKind -> Bool
scalarKindIsComplex = \case
  SKComplex32 -> True
  SKComplex64 -> True
  _ -> False

scalarKindIsFP32Class :: ScalarKind -> Bool
scalarKindIsFP32Class = \case
  SKFloat16 -> True
  SKBFloat16 -> True
  SKFloat32 -> True
  SKComplex32 -> True
  SKInt32 -> True
  SKUInt32 -> True
  _ -> False

scalarKindIsBool :: ScalarKind -> Bool
scalarKindIsBool = (== SKBool)

-- | Prefer wider numeric scalar kinds over 1-byte 'SKBool' predicates.
pickDominantScalarKind :: ScalarKind -> ScalarKind -> ScalarKind
pickDominantScalarKind acc cur
  | scalarKindIsBool acc && not (scalarKindIsBool cur) = cur
  | scalarKindIsBool cur && not (scalarKindIsBool acc) = acc
  | scalarKindBytes cur > scalarKindBytes acc = cur
  | otherwise = acc

-- | Extract the dominant numeric 'ScalarKind' across a cluster's bindings
-- (defaulting to 'SKFloat64' when empty or all-'SKBool').
dominantBindingScalarKind :: [SomeClusterBinding l] -> ScalarKind
dominantBindingScalarKind bs =
  case bs of
    [] -> SKFloat64
    _ ->
      let sk =
            foldl'
              (\acc (SomeClusterBinding {cbExpr = (_ :: RawExpr l a)}) -> pickDominantScalarKind acc (scalarKindOf (Proxy @a)))
              SKBool
              bs
       in if scalarKindIsBool sk then SKFloat64 else sk

--------------------------------------------------------------------------------
-- 2. Hardware-Calibrated Cost Models
--------------------------------------------------------------------------------

data ILPCostModel = ILPCostModel
  { icName :: !Text.Text,
    icPeakFlops :: !Double,
    icMemBandwidth :: !Double,
    icLaunchLatency :: !Double,
    icStridedGatherPenalty :: !Double,
    icWriteWeight :: !Double,
    icReadWeight :: !Double,
    icDefaultDynExtent :: !Int,
    -- | Precision-aware & empirically calibrated hardware rates
    icPeakFlopsF32 :: !Double,
    icPeakFlopsF64 :: !Double,
    icSingleCoreFlopsF64 :: !Double,
    icTranscFlopsF32 :: !Double,
    icTranscFlopsF64 :: !Double,
    icBarrierLatency :: !Double,
    icSerialStepSec :: !Double,
    icTransposeBwRatio :: !Double
  }
  deriving stock (Eq, Ord, Show)

cpuILPCostModel :: ILPCostModel
cpuILPCostModel =
  ILPCostModel
    { icName = "CPU-Roofline-ILP",
      icPeakFlops = 2.0e11,
      icMemBandwidth = 5.0e10,
      icLaunchLatency = 1.0e-7,
      icStridedGatherPenalty = 2.0e-10,
      icWriteWeight = 1.0,
      icReadWeight = 1.0,
      icDefaultDynExtent = 64,
      icPeakFlopsF32 = 4.0e11,
      icPeakFlopsF64 = 2.0e11,
      icSingleCoreFlopsF64 = 2.5e10,
      icTranscFlopsF32 = 4.0e10,
      icTranscFlopsF64 = 2.0e10,
      icBarrierLatency = 2.5e-6,
      icSerialStepSec = 2.0e-9,
      icTransposeBwRatio = 0.55
    }

gpuILPCostModel :: ILPCostModel
gpuILPCostModel =
  ILPCostModel
    { icName = "GPU-Roofline-ILP",
      icPeakFlops = 2.0e13,
      icMemBandwidth = 9.0e11,
      icLaunchLatency = 3.0e-6,
      icStridedGatherPenalty = 1.5e-10,
      icWriteWeight = 1.0,
      icReadWeight = 1.0,
      icDefaultDynExtent = 64,
      icPeakFlopsF32 = 2.0e13,
      icPeakFlopsF64 = 1.0e13,
      icSingleCoreFlopsF64 = 1.0e10,
      icTranscFlopsF32 = 2.5e12,
      icTranscFlopsF64 = 6.0e11,
      icBarrierLatency = 4.0e-6,
      icSerialStepSec = 9.0e-8,
      icTransposeBwRatio = 0.80
    }

memoryFirstILPCostModel :: ILPCostModel
memoryFirstILPCostModel =
  ILPCostModel
    { icName = "Memory-First-ILP",
      icPeakFlops = 5.0e11,
      icMemBandwidth = 2.0e10,
      icLaunchLatency = 5.0e-7,
      icStridedGatherPenalty = 5.0e-11,
      icWriteWeight = 3.0,
      icReadWeight = 2.0,
      icDefaultDynExtent = 64,
      icPeakFlopsF32 = 1.0e12,
      icPeakFlopsF64 = 5.0e11,
      icSingleCoreFlopsF64 = 6.25e10,
      icTranscFlopsF32 = 1.0e11,
      icTranscFlopsF64 = 5.0e10,
      icBarrierLatency = 2.5e-6,
      icSerialStepSec = 2.0e-9,
      icTransposeBwRatio = 0.55
    }

ilpCostModelFromHardware :: HardwareProfile -> ILPCostModel
ilpCostModelFromHardware hw =
  case hw of
    HWProfileCPU cp ->
      let f64 = max 1.0e9 (cpuPeakFlopsDouble cp)
          f32 = max 1.0e9 (cpuPeakFlopsFloat cp)
       in ILPCostModel
            { icName = "CPU-ILP[" <> cpuName cp <> "]",
              icPeakFlops = max 1.0e9 (hardwarePeakFlops hw),
              icMemBandwidth = max 1.0e9 (hardwareMemBandwidth hw),
              icLaunchLatency = max 1.0e-8 (hardwareLaunchLatencySec hw),
              icStridedGatherPenalty = 2.0e-10,
              icWriteWeight = 1.0,
              icReadWeight = 1.0,
              icDefaultDynExtent = 64,
              icPeakFlopsF32 = f32,
              icPeakFlopsF64 = f64,
              icSingleCoreFlopsF64 = max 1.0e8 (cpuSingleCorePeakFlopsDouble cp),
              icTranscFlopsF32 = max 1.0e8 (hardwareTranscFlopsFor hw "f32" 4),
              icTranscFlopsF64 = max 1.0e8 (hardwareTranscFlopsFor hw "f64" 8),
              icBarrierLatency = hardwareBarrierLatencySec hw,
              icSerialStepSec = hardwareSerialStepSec hw,
              icTransposeBwRatio = hardwareTransposeBwRatio hw
            }
    HWProfileGPU gp ->
      let f32 = max 1.0e10 (gpuPeakFP32Flops gp)
          f64 = max 1.0e9 (gpuPeakFlopsDouble gp)
       in ILPCostModel
            { icName = "GPU-ILP[" <> gpuName gp <> "]",
              icPeakFlops = max 1.0e10 (hardwarePeakFlops hw),
              icMemBandwidth = max 1.0e10 (hardwareMemBandwidth hw),
              icLaunchLatency = max 1.0e-7 (hardwareLaunchLatencySec hw),
              icStridedGatherPenalty = 1.5e-10,
              icWriteWeight = 1.0,
              icReadWeight = 1.0,
              icDefaultDynExtent = 64,
              icPeakFlopsF32 = f32,
              icPeakFlopsF64 = f64,
              icSingleCoreFlopsF64 = max 1.0e7 (f64 / fromIntegral (max 1 (gpuNumSMs gp * 32))),
              icTranscFlopsF32 = max 1.0e8 (hardwareTranscFlopsFor hw "f32" 4),
              icTranscFlopsF64 = max 1.0e8 (hardwareTranscFlopsFor hw "f64" 8),
              icBarrierLatency = hardwareBarrierLatencySec hw,
              icSerialStepSec = hardwareSerialStepSec hw,
              icTransposeBwRatio = hardwareTransposeBwRatio hw
            }

-- | Precision-aware sustained peak FLOP/s from an 'ILPCostModel'.
icPeakFlopsFor :: ILPCostModel -> ScalarKind -> Double
icPeakFlopsFor cm sk
  | scalarKindIsFP32Class sk = max 1.0e8 (icPeakFlopsF32 cm)
  | otherwise = max 1.0e8 (icPeakFlopsF64 cm)

-- | Precision-aware sustained transcendental (@exp@/@sin@/@log@) ops/s from an 'ILPCostModel'.
icTranscFlopsFor :: ILPCostModel -> ScalarKind -> Double
icTranscFlopsFor cm sk = case sk of
  SKFloat16 -> max 1.0e7 (icTranscFlopsF32 cm)
  SKBFloat16 -> max 1.0e7 (icTranscFlopsF32 cm)
  SKFloat32 -> max 1.0e7 (icTranscFlopsF32 cm)
  SKComplex32 -> max 1.0e7 (icTranscFlopsF32 cm)
  _ -> max 1.0e7 (icTranscFlopsF64 cm)

-- | Smooth Roofline combiner: @sqrt(T_comp^2 + T_mem^2)@.
smoothRoofline :: Double -> Double -> Double
smoothRoofline tc tm = sqrt (tc * tc + tm * tm)

-- | Single-source-of-truth effective memory bandwidth (bytes/s) for a kernel.
effBandwidth :: HardwareProfile -> Bool -> Int -> Int -> Double
effBandwidth hw isPar nElems workBytes =
  let wb = max 64 workBytes
   in case hw of
        HWProfileCPU cp ->
          let fullBw = max 1.0e8 (cpuEffectiveBandwidth cp wb)
              nCores = max 1 (cpuNumCores cp)
           in if isPar || nCores <= 1
                then fullBw
                else
                  let dramBw = max 1.0e8 (cpuDramBandwidth cp)
                      l3Bytes = max 1048576 (clSizeBytes (cpuL3 cp))
                   in if wb > (l3Bytes * 3) `div` 2
                        then 0.65 * dramBw
                        else max (0.65 * dramBw) (fullBw / fromIntegral nCores)
        HWProfileGPU gp ->
          let fullBw = max 1.0e9 (gpuEffectiveBandwidth gp wb)
              numSMs = max 1 (gpuNumSMs gp)
              nBlks = max 1 ((nElems + 255) `div` 256)
              occ = min 1.0 (max (1.0 / fromIntegral numSMs) (fromIntegral nBlks / fromIntegral (numSMs * 2)))
           in max 1.0e8 (fullBw * occ)

-- | Single-source-of-truth effective @(standardFlopsPerSec, transcOpsPerSec)@
-- compute peaks for a kernel.
effComputePeaks :: HardwareProfile -> Bool -> Int -> ScalarKind -> Bool -> Bool -> (Double, Double)
effComputePeaks hw isPar nElems sk isContract hasWhile =
  let elemTag = scalarKindTag sk
      elemBytes = scalarKindBytes sk
      basePeak = max 1.0e7 (hardwarePeakFlopsFor hw elemTag elemBytes)
      baseTr = max 1.0e6 (hardwareTranscFlopsFor hw elemTag elemBytes)
   in case hw of
        HWProfileGPU gp ->
          let numSMs = max 1 (gpuNumSMs gp)
              fullSat = fromIntegral (numSMs * 256) :: Double
              occ = min 1.0 (max (1.0 / fromIntegral numSMs) (fromIntegral (max 1 nElems) / fullSat))
              divStd
                | isContract = 1.0
                | hasWhile = 2.5
                | otherwise = 1.35
              divTr = if hasWhile then 2.5 else 1.0
           in (max 1.0e7 (basePeak * occ / divStd), max 1.0e6 (baseTr * occ / divTr))
        HWProfileCPU cp ->
          let nCores = max 1 (cpuNumCores cp)
              simdLanes = max 1 (cpuSimdBytes cp `div` max 1 elemBytes)
              coreDiv = if isPar then 1.0 else fromIntegral nCores
              simdDiv
                | isContract = 1.0
                | hasWhile = fromIntegral (max 2 simdLanes)
                | isPar = 1.8
                | otherwise = fromIntegral (max 2 simdLanes)
           in (max 1.0e6 (basePeak / (coreDiv * simdDiv)), max 1.0e6 (baseTr / coreDiv))

--------------------------------------------------------------------------------
-- 3. Unified Tropical `(max, +)` Roofline Algebra
--------------------------------------------------------------------------------

data RooflineExpr s
  = RoofConst !Double
  | RoofLinear !(LinExpr s)
  | RoofMax ![RooflineExpr s]
  | RoofAdd ![RooflineExpr s]
  deriving stock (Eq, Show)

-- | Concrete tropical evaluation of a 'RooflineExpr' under a solved 'MILPSolution'.
evalRoofline :: MILPSolution s -> RooflineExpr s -> Double
evalRoofline sol = \case
  RoofConst c -> c
  RoofLinear e -> evalLinExpr sol e
  RoofMax [] -> 0.0
  RoofMax xs -> maximum (map (evalRoofline sol) xs)
  RoofAdd xs -> sum (map (evalRoofline sol) xs)

-- | Emit exact linear epigraph constraints for a 'RooflineExpr' in a branded
-- 'MILPBuilder s', returning the continuous variable representing its value.
emitRooflineMILP :: Double -> RooflineExpr s -> MILPBuilder s (ContVar s)
emitRooflineMILP objWeight expr = do
  outV <- addContVar negInf posInf objWeight
  constrainGe outV expr
  pure outV
  where
    constrainGe :: ContVar s -> RooflineExpr s -> MILPBuilder s ()
    constrainGe target = \case
      RoofConst c -> addLinGe (linVar target) c
      RoofLinear e -> linVar target .>=. e
      RoofMax [] -> linVar target .>=. linConst 0.0
      RoofMax xs -> mapM_ (constrainGe target) xs
      RoofAdd xs -> do
        childVars <- mapM (emitRooflineMILP 0.0) xs
        linVar target .>=. linSum (map linVar childVars)

--------------------------------------------------------------------------------
-- 4. Layout Classification, Access & Addressing ALU Penalties
--------------------------------------------------------------------------------

data LayoutFlags = LayoutFlags
  { lfIsNonRow :: !Bool,
    lfIsCompactStruct :: !Bool,
    lfIsTiled :: !Bool,
    lfIsStrided :: !Bool
  }
  deriving stock (Eq, Show)

classifyLayout :: Int -> TensorLayout -> LayoutFlags
classifyLayout d lay =
  LayoutFlags
    { lfIsNonRow = not (layoutIsRowMajor d lay),
      lfIsCompactStruct = case lay of
        LayoutPackedTriangular {} -> True
        LayoutDiagonal {ldBand = Just _} -> True
        _ -> False,
      lfIsTiled = case lay of
        LayoutTiled {} -> True
        LayoutHierarchical {} -> True
        _ -> False,
      lfIsStrided = case lay of
        LayoutStrided {} -> True
        _ -> False
    }

layoutAccessPenaltyBytes :: HardwareProfile -> Int -> [Int] -> TensorLayout -> Maybe Int -> Double
layoutAccessPenaltyBytes hw elemBytes dims lay mPrefAxis =
  let d = length dims
      eb = max 1 elemBytes
      totalBytes = max 1 (product dims) * eb
      (l1Cap, l2Cap) = case hw of
        HWProfileCPU cp ->
          ( max 16384 (clSizeBytes (cpuL1d cp)),
            max 65536 (clSizeBytes (cpuL2 cp))
          )
        HWProfileGPU gp ->
          ( max 16384 (gpuSmemPerBlockBytes gp),
            max 262144 (gpuL2Bytes gp)
          )
      fitsL1 = totalBytes <= l1Cap
      fitsL2 = totalBytes <= l2Cap
      rowBytes = if null dims then eb else max 1 (last dims) * eb
      stencilFitsL1 = case hw of
        HWProfileCPU _ -> d == 2 && (3 * rowBytes <= l1Cap `div` 2) && fitsL2
        HWProfileGPU _ -> False
      unitAx = layoutInnermostUnitAxis d lay
      stridedFactor = case hw of
        HWProfileCPU _ -> if fitsL1 then 1.35 else 2.4
        HWProfileGPU _ -> 3.5
      rowMultiAxisPen
        | fitsL1 = 1.0
        | stencilFitsL1 = 1.04
        | fitsL2 = 1.15
        | otherwise = 1.45
      nonStridedSimdPen = case hw of
        HWProfileCPU _ -> 0.35
        HWProfileGPU _ -> 0.45
      safeAt idx xs def =
        case drop idx xs of
          (x : _) | idx >= 0 -> x
          _ -> def
   in case lay of
        LayoutHierarchical _ ->
          case (mPrefAxis, unitAx) of
            (Just p, Just u) | p == u -> 1.02 + nonStridedSimdPen
            _ -> 1.12 + nonStridedSimdPen
        LayoutMorton {} -> 1.18 + nonStridedSimdPen
        LayoutHilbert {} -> 1.15 + nonStridedSimdPen
        LayoutTiled {} ->
          case (mPrefAxis, unitAx) of
            (Just p, Just u) | p == u -> 1.0 + nonStridedSimdPen
            _ -> 1.25 + nonStridedSimdPen
        LayoutPackedTriangular {} -> 1.05
        LayoutDiagonal {} -> 1.10
        LayoutInterleaved ax (InterleaveAoSoA _) _ ->
          case mPrefAxis of
            Just p | p == ax -> 1.0
            _ ->
              case hw of
                HWProfileCPU _ -> max 1.55 (rowMultiAxisPen + nonStridedSimdPen)
                HWProfileGPU _ -> max 2.20 (rowMultiAxisPen + nonStridedSimdPen)
        LayoutStrided perm pads ->
          case (mPrefAxis, unitAx) of
            (Just p, Just u) | p == u ->
              let innerDim = safeAt u dims 1
                  innerPos = length perm - 1
                  innerPad = safeAt innerPos pads PadNone
                  simdElems = case hw of
                    HWProfileCPU cp -> max 1 (cpuSimdBytes cp `div` eb)
                    HWProfileGPU _ -> max 1 (16 `div` eb)
                  unaligned = d >= 2 && innerDim > simdElems && (innerDim `mod` simdElems /= 0)
               in case innerPad of
                    PadNone | unaligned ->
                      case hw of
                        HWProfileCPU _ -> 1.06
                        HWProfileGPU _ -> 1.12
                    _ -> 1.0
            (Just _, _) -> stridedFactor
            (Nothing, _) -> rowMultiAxisPen
        _ ->
          case (mPrefAxis, unitAx) of
            (Just p, Just u) | p == u -> 1.0
            (Just _, _) -> stridedFactor
            (Nothing, _) -> rowMultiAxisPen

layoutIndexAluFlops :: TensorLayout -> Double
layoutIndexAluFlops = \case
  LayoutStrided {} -> 0.0
  LayoutTiled {} -> 0.5
  LayoutInterleaved _ InterleaveAoS _ -> 0.0
  LayoutInterleaved _ (InterleaveAoSoA _) _ -> 0.5
  LayoutInterleaved _ (InterleaveBankStripe _ _) _ -> 0.5
  LayoutDiagonal {} -> 1.0
  LayoutPackedTriangular {} -> 1.5
  LayoutMorton {} -> 3.0
  LayoutHilbert {} -> 6.0
  LayoutHierarchical ls ->
    case ls of
      [] -> 0.0
      _ ->
        let levelVols = map (max 1 . product . map snd . llTileExtents) ls
         in 0.5 + sum [layoutIndexAluFlops (llLevelLayout l) / fromIntegral vol | (l, vol) <- zip ls levelVols]

--------------------------------------------------------------------------------
-- 5. Foil Expression & Gather Analyzers
--------------------------------------------------------------------------------

evalSIxSafe :: Int -> DimEnv -> SIx i -> Int
evalSIxSafe = sixEvalSizeDefault

-- | True iff every dimension of @sh@ is either static or explicitly bound in
-- @dEnv@ (so static buffer-size and square-matrix assumptions are sound).
sixIsKnown :: DimEnv -> SIx i -> Bool
sixIsKnown dEnv sh = all dimKnown (sixFlatDims sh)
  where
    dimKnown (DimStatic _) = True
    dimKnown (DimDyn nm) = Map.member nm dEnv

-- | Policy controlling how 'allExprIndices' handles nested reduction / ST /
-- guarded-affine constructs.
data IndexWalkPolicy = IndexWalkPolicy
  { iwpAllowReduce :: !(Int -> Bool), -- ^ Given reducer binder ID, whether to descend (False = reject)
    iwpAllowSTReads :: !Bool
  }

-- | Shared Foil-safe universal predicate over every 'EIndex' occurrence inside
-- a 'RawExpr' (replaces duplicated 60-line AST walkers in row-local and
-- assoc-scan-unpack checks).
allExprIndices ::
  IndexWalkPolicy ->
  (forall m j c. (TensorScalar c) => RawNode m j c -> RawIx m j -> Bool) ->
  RawExpr n a ->
  Bool
allExprIndices pol checkIdx = goE
  where
    goIx :: forall m k. RawIx m k -> Bool
    goIx = \case
      RIxPair a b -> goIx a && goIx b
      RIxFst a -> goIx a
      RIxSnd a -> goIx a
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e' -> goE e'
      _ -> True

    goH :: forall m ts. HExprArgs m ts -> Bool
    goH HANil = True
    goH (HACons e' r) = goE e' && goH r

    goE :: forall m c. RawExpr m c -> Bool
    goE = \case
      ELit {} -> True
      EScalarVar {} -> True
      EOrd _ ix -> goIx ix
      EShapeSize {} -> True
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x && goE y
      ECmp _ _ x y -> goE x && goE y
      ESelect _ c t f -> goE c && goE t && goE f
      EIf _ c t f -> goE c && goE t && goE f
      ELet _ _ r bd -> goE r && goE bd
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r im -> goE r && goE im
      EIndex _ sNode ix -> goIx ix && checkIdx sNode ix
      EReduce _ _ _ b bd -> iwpAllowReduce pol (binderId b) && goE bd
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadSTRef {} -> iwpAllowSTReads pol
      EReadMTab _ _ _ ix -> iwpAllowSTReads pol && goIx ix
      EGuardedAffine {} -> False
      ERunSTScalar {} -> False

isPureContigViewExpr :: Int -> RawExpr n a -> Bool
isPureContigViewExpr lv = \case
  EAnnotate _ _ x -> isPureContigViewExpr lv x
  EIndex _ _ ix -> ixIsContigView lv ix
  _ -> False
  where
    ixIsConst :: RawIx m k -> Bool
    ixIsConst = \case
      RIxConst {} -> True
      RIxPair a b -> ixIsConst a && ixIsConst b
      RIxInL _ a -> ixIsConst a
      RIxInR _ b -> ixIsConst b
      RIxTag _ a -> ixIsConst a
      RIxUntag a -> ixIsConst a
      RIxApplyIso _ a -> ixIsConst a
      RIxFromOrd _ e -> exprIsConst e
      _ -> False

    exprIsConst :: RawExpr m b -> Bool
    exprIsConst = \case
      ELit {} -> True
      EShapeSize {} -> True
      EOrd _ ix -> ixIsConst ix
      EUnOp _ _ x -> exprIsConst x
      EBinOp _ _ x y -> exprIsConst x && exprIsConst y
      EAnnotate _ _ x -> exprIsConst x
      _ -> False

    exprIsOffsetVar :: RawExpr m b -> Bool
    exprIsOffsetVar = \case
      EOrd _ ix -> ixIsContigView lv ix
      EBinOp _ BAdd x y -> (exprIsOffsetVar x && exprIsConst y) || (exprIsConst x && exprIsOffsetVar y)
      EBinOp _ BSub x y -> exprIsOffsetVar x && exprIsConst y
      EAnnotate _ _ x -> exprIsOffsetVar x
      _ -> False

    ixIsContigView :: Int -> RawIx m k -> Bool
    ixIsContigView v = \case
      RIxVar v' _ -> nameId v' == v
      RIxPair a b -> ixIsConst a && ixIsContigView v b
      RIxInL _ a -> ixIsContigView v a
      RIxInR _ b -> ixIsContigView v b
      RIxTag _ a -> ixIsContigView v a
      RIxUntag a -> ixIsContigView v a
      RIxApplyIso iso a -> isOrdinalIdentityIso iso && ixIsContigView v a
      RIxFromOrd _ e -> exprIsOffsetVar e
      _ -> False

ixIsSimpleVar :: Int -> RawIx n k -> Bool
ixIsSimpleVar v = \case
  RIxVar vid _ -> nameId vid == v
  RIxTag _ a -> ixIsSimpleVar v a
  RIxUntag a -> ixIsSimpleVar v a
  RIxApplyIso (IsoRefl _) a -> ixIsSimpleVar v a
  _ -> False

morphGatherPenalty :: IxMorph i j -> Double
morphGatherPenalty = \case
  MorphIso iso -> isoPenalty iso
  MorphPrism pr -> prismPenalty pr
  MorphAffine aff -> affinePenalty aff
  where
    isoPenalty :: IxIso a b -> Double
    isoPenalty = \case
      IsoRefl {} -> 0.0
      IsoAssocL {} -> 0.0
      IsoAssocR {} -> 0.0
      IsoUnitL {} -> 0.0
      IsoUnitLInv {} -> 0.0
      IsoUnitR {} -> 0.0
      IsoUnitRInv {} -> 0.0
      IsoReshape {} -> 0.0
      IsoTag {} -> 0.0
      IsoUntag {} -> 0.0
      IsoRev {} -> 0.1
      IsoShift {} -> 0.1
      IsoSwap {} -> 1.0
      IsoProd f g -> max (isoPenalty f) (isoPenalty g)
      IsoSum f g -> max (isoPenalty f) (isoPenalty g)
      IsoComp g f -> min 1.0 (isoPenalty g + isoPenalty f)

    prismPenalty :: IxPrism a b -> Double
    prismPenalty = \case
      PrismIso iso -> isoPenalty iso
      PrismSlice {} -> 0.0
      PrismInL {} -> 0.0
      PrismInR {} -> 0.0
      PrismStride _ _ _ st -> if st <= 1 then 0.0 else 0.6
      PrismDiag {} -> 0.8
      PrismProd f g -> max (prismPenalty f) (prismPenalty g)
      PrismComp g f -> min 1.0 (prismPenalty g + prismPenalty f)

    affinePenalty :: IxAffine a b -> Double
    affinePenalty = \case
      AffineBroadcast {} -> 0.0
      AffineWindow1D _ _ _ st dil _ ->
        if st <= 1 && dil <= 1 then 0.05 else 0.35
      AffineProd f g -> max (affinePenalty f) (affinePenalty g)

data OrdAccess
  = OAConst
  | OABlock
  | OAUnit
  | OARev
  | OAStrided
  | OAUnknown
  deriving stock (Eq, Ord, Show)

ixGatherInfo :: Int -> RawIx n k -> (Bool, Double)
ixGatherInfo loopVar ix
  | ixIsSimpleVar loopVar ix = (True, 0.0)
  | otherwise = (False, go ix)
  where
    joinOA :: OrdAccess -> OrdAccess -> OrdAccess
    joinOA = max

    oaPenalty :: OrdAccess -> Double
    oaPenalty = \case
      OAConst -> 0.0
      OABlock -> 0.0
      OAUnit -> 0.0
      OARev -> 0.1
      OAStrided -> 0.5
      OAUnknown -> 0.75

    classifyIx :: IM.IntMap OrdAccess -> RawIx m k' -> OrdAccess
    classifyIx env = \case
      RIxVar v _ -> if nameId v == loopVar then OAUnit else OAConst
      RIxConst {} -> OAConst
      RIxPair a b ->
        case (classifyIx env a, classifyIx env b) of
          (OAConst, pb) -> pb
          (OABlock, pb) -> pb
          (_, OAConst) -> OAStrided
          (_, OABlock) -> OAStrided
          (OAUnit, OAUnit) -> OAStrided
          (pa, pb) -> joinOA pa pb
      RIxFst p ->
        case classifyIx env p of
          OAConst -> OAConst
          OAUnit -> OABlock
          other -> other
      RIxSnd p -> classifyIx env p
      RIxInL _ a -> classifyIx env a
      RIxInR _ b -> classifyIx env b
      RIxTag _ a -> classifyIx env a
      RIxUntag a -> classifyIx env a
      RIxApplyIso iso a ->
        let pa = classifyIx env a
            mp = morphGatherPenalty (MorphIso iso)
         in if mp <= 0.0
              then pa
              else if mp <= 0.15 then joinOA OARev pa else joinOA OAStrided pa
      RIxApplyPrism pr a ->
        let pa = classifyIx env a
            mp = morphGatherPenalty (MorphPrism pr)
         in if mp <= 0.0
              then pa
              else if mp <= 0.15 then joinOA OARev pa else joinOA OAStrided pa
      RIxFromOrd _ e -> classifyExpr env e

    classifyExpr :: IM.IntMap OrdAccess -> RawExpr m b -> OrdAccess
    classifyExpr env = \case
      ELit {} -> OAConst
      EShapeSize {} -> OAConst
      EScalarVar _ v _ -> IM.findWithDefault OAConst (nameId v) env
      EOrd _ ix' -> classifyIx env ix'
      EAnnotate _ _ x -> classifyExpr env x
      ECast _ x -> classifyExpr env x
      EUnOp _ op x ->
        case (op, classifyExpr env x) of
          (_, OAConst) -> OAConst
          (UNeg, OAUnit) -> OARev
          (UNeg, OARev) -> OAUnit
          (UNeg, other) -> other
          _ -> OAUnknown
      ELet _ b rhs body ->
        let env' = IM.insert (binderId b) (classifyExpr env rhs) env
         in classifyExpr env' body
      ESelect _ _ t f -> joinOA (classifyExpr env t) (classifyExpr env f)
      EIf _ _ t f -> joinOA (classifyExpr env t) (classifyExpr env f)
      EBinOp _ op x y ->
        let px = classifyExpr env x
            py = classifyExpr env y
         in case op of
              BAdd ->
                case (px, py) of
                  (OAConst, b) -> b
                  (a, OAConst) -> a
                  (OABlock, b) -> b
                  (a, OABlock) -> a
                  (OAUnknown, _) -> OAUnknown
                  (_, OAUnknown) -> OAUnknown
                  _ -> OAStrided
              BSub ->
                case (px, py) of
                  (a, OAConst) -> a
                  (a, OABlock) -> a
                  (OAConst, OAUnit) -> OARev
                  (OABlock, OAUnit) -> OARev
                  (OAUnknown, _) -> OAUnknown
                  (_, OAUnknown) -> OAUnknown
                  _ -> OAStrided
              BMul ->
                case (px, py) of
                  (OAConst, OAConst) -> OAConst
                  (OABlock, OAConst) -> OABlock
                  (OAConst, OABlock) -> OABlock
                  (OAUnknown, _) -> OAUnknown
                  (_, OAUnknown) -> OAUnknown
                  _ -> OAStrided
              BRem ->
                case (px, py) of
                  (OAConst, OAConst) -> OAConst
                  (OAUnit, OAConst) -> OAUnit
                  (OABlock, OAConst) -> OABlock
                  (OAUnknown, _) -> OAUnknown
                  (_, OAUnknown) -> OAUnknown
                  _ -> OAStrided
              BQuot ->
                case (px, py) of
                  (OAConst, OAConst) -> OAConst
                  (OAUnit, OAConst) -> OABlock
                  (OABlock, OAConst) -> OABlock
                  (OAUnknown, _) -> OAUnknown
                  (_, OAUnknown) -> OAUnknown
                  _ -> OAStrided
              _ ->
                if px == OAConst && py == OAConst then OAConst else OAUnknown
      _ -> OAUnknown

    go :: RawIx m k' -> Double
    go = \case
      RIxVar {} -> 0.0
      RIxConst {} -> 0.0
      p@(RIxPair a b) ->
        max (oaPenalty (classifyIx IM.empty p)) (max (go a) (go b))
      RIxFst p -> max 0.25 (go p)
      RIxSnd p -> go p
      RIxInL _ a -> go a
      RIxInR _ b -> go b
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxApplyIso iso a -> min 1.0 (morphGatherPenalty (MorphIso iso) + go a)
      RIxApplyPrism pr a -> min 1.0 (morphGatherPenalty (MorphPrism pr) + go a)
      RIxFromOrd _ e -> oaPenalty (classifyExpr IM.empty e)
