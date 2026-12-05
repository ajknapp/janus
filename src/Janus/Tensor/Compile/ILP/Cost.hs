{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Hardware-calibrated Roofline cost models and static expression/gather
-- analyzers for the @Janus.Tensor@ HiGHS ILP graph optimizer.
module Janus.Tensor.Compile.ILP.Cost
  ( ILPCostModel (..),
    cpuILPCostModel,
    gpuILPCostModel,
    memoryFirstILPCostModel,
    ilpCostModelFromHardware,
    layoutAccessPenalty,
    evalSIxSafe,
    exprComputeCost,
    exprContainsReduce,
    exprContainsST,
    ixIsSimpleVar,
    morphGatherPenalty,
    ixGatherInfo,
  )
where

import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import GHC.TypeLits (symbolVal)
import GHC.TypeNats (natVal)
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    GPUProfile (..),
    HardwareProfile (..),
    hardwareLaunchLatencySec,
    hardwareMemBandwidth,
    hardwarePeakFlops,
  )
import Janus.Tensor.Compile.Layout
  ( InterleaveStyle (..),
    TensorLayout (..),
    layoutInnermostUnitAxis,
  )
import Janus.Tensor.IR
  ( HExprArgs (..),
    IxExpr (..),
    RawExpr (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarUnOp (..),
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxAffine (..),
    IxIso (..),
    IxMorph (..),
    IxPrism (..),
    SIx (..),
  )

-- | Hardware-calibrated cost model parameters for the Phase-1 ILP objective.
-- All latency/bandwidth defaults match 'Janus.Tensor.Contract.Hypergraph'
-- ('cpuCostModel' and 'gpuRooflineCostModel') and are freely overridable.
data ILPCostModel = ILPCostModel
  { icName :: !Text.Text,
    -- | Peak compute throughput in effective FLOP/s (CPU: 200 GFLOP/s, GPU: 20 TFLOP/s).
    icPeakFlops :: !Double,
    -- | Effective DRAM/HBM memory bandwidth in bytes/s (CPU: 50 GB/s, GPU: 900 GB/s).
    icMemBandwidth :: !Double,
    -- | Fixed launch overhead per fused cluster/kernel in seconds.
    icLaunchLatency :: !Double,
    -- | Additional latency per element for non-contiguous / strided gathers when inlined.
    icStridedGatherPenalty :: !Double,
    -- | Weight on manifest write traffic (1.0 = physical roofline bytes/BW).
    icWriteWeight :: !Double,
    -- | Weight on manifest read traffic (1.0 = physical roofline bytes/BW).
    icReadWeight :: !Double,
    -- | Fallback extent for symbolic 'IxDyn' axes if absent from 'DimEnv'.
    icDefaultDynExtent :: !Int
  }
  deriving stock (Eq, Ord, Show)

-- | Hardware-calibrated CPU roofline model (~200 GFLOP/s, ~50 GB/s DRAM, 100 ns launch).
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
      icDefaultDynExtent = 64
    }

-- | Hardware-calibrated GPU roofline model (~20 TFLOP/s, ~900 GB/s HBM, 3 us kernel launch).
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
      icDefaultDynExtent = 64
    }

-- | Memory-first model prioritizing minimal manifest buffers and scratchpad
-- traffic (ideal for keeping statically-sized graphs inside the 64 KiB
-- 'ScratchAuto' stack budget).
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
      icDefaultDynExtent = 64
    }

-- | Derive a calibrated Phase-1 'ILPCostModel' directly from a concrete
-- 'HardwareProfile' (probed host CPU/GPU or loaded saved profile).
ilpCostModelFromHardware :: HardwareProfile -> ILPCostModel
ilpCostModelFromHardware hw =
  case hw of
    HWProfileCPU cp ->
      ILPCostModel
        { icName = "CPU-ILP[" <> cpuName cp <> "]",
          icPeakFlops = max 1.0e9 (hardwarePeakFlops hw),
          icMemBandwidth = max 1.0e9 (hardwareMemBandwidth hw),
          icLaunchLatency = max 1.0e-8 (hardwareLaunchLatencySec hw),
          icStridedGatherPenalty = 2.0e-10,
          icWriteWeight = 1.0,
          icReadWeight = 1.0,
          icDefaultDynExtent = 64
        }
    HWProfileGPU gp ->
      ILPCostModel
        { icName = "GPU-ILP[" <> gpuName gp <> "]",
          icPeakFlops = max 1.0e10 (hardwarePeakFlops hw),
          icMemBandwidth = max 1.0e10 (hardwareMemBandwidth hw),
          icLaunchLatency = max 1.0e-7 (hardwareLaunchLatencySec hw),
          icStridedGatherPenalty = 1.5e-10,
          icWriteWeight = 1.0,
          icReadWeight = 1.0,
          icDefaultDynExtent = 64
        }

-- | Relative memory-traffic / cache-miss penalty multiplier for reading a
-- buffer stored in @layout@ when the consumer accesses along preferred unit
-- axis @mPrefAxis@ (@Nothing@ = multi-axis / strided / transposed access).
-- Returns a multiplier >= 1.0 (1.0 = ideal unit-stride coalesced/SIMD access).
layoutAccessPenalty :: HardwareProfile -> [Int] -> TensorLayout -> Maybe Int -> Double
layoutAccessPenalty hw dims lay mPrefAxis =
  let d = length dims
      unitAx = layoutInnermostUnitAxis d lay
      stridedFactor = case hw of
        HWProfileCPU _ -> 2.4
        HWProfileGPU _ -> 3.5
   in case lay of
        LayoutHierarchical _ ->
          -- Hierarchical Morton/Hilbert-of-tiles gives near-optimal locality along ALL axes!
          case (mPrefAxis, unitAx) of
            (Just p, Just u) | p == u -> 1.02
            _ -> 1.12
        LayoutMorton {} -> 1.18
        LayoutHilbert {} -> 1.15
        LayoutTiled {} ->
          case (mPrefAxis, unitAx) of
            (Just p, Just u) | p == u -> 1.0
            _ -> 1.25
        LayoutPackedTriangular {} -> 1.05
        LayoutDiagonal {} -> 1.10
        LayoutInterleaved ax (InterleaveAoSoA _) _ ->
          case mPrefAxis of
            Just p | p == ax -> 1.0
            _ -> 1.15
        _ ->
          case (mPrefAxis, unitAx) of
            (Just p, Just u) | p == u -> 1.0
            (Just _, _) -> stridedFactor
            (Nothing, _) -> 1.45

-- | Evaluate a 'SIx' shape cardinality safely using 'DimEnv', falling back to
-- @defaultDyn@ when an 'IxDyn' axis is not bound in @dEnv@.
evalSIxSafe :: Int -> DimEnv -> SIx i -> Int
evalSIxSafe defDyn env = go
  where
    go :: SIx k -> Int
    go = \case
      SIxUnit -> 1
      SIxFin p -> fromIntegral (natVal p)
      SIxDyn p -> Map.findWithDefault defDyn (Text.pack (symbolVal p)) env
      SIxProd a b -> go a * go b
      SIxSum a b -> go a + go b
      SIxTagged _ a -> go a

unOpCost :: ScalarUnOp a -> Double
unOpCost = \case
  UNeg -> 1.0
  UAbs -> 1.0
  USignum -> 2.0
  URecip -> 4.0
  UExp -> 12.0
  ULog -> 12.0
  USqrt -> 8.0
  USin -> 16.0
  UCos -> 16.0
  UTan -> 20.0
  UAsin -> 24.0
  UAcos -> 24.0
  UAtan -> 20.0
  USinh -> 20.0
  UCosh -> 20.0
  UTanh -> 18.0
  UAsinh -> 24.0
  UAcosh -> 24.0
  UAtanh -> 24.0
  ULGamma -> 48.0
  UDigamma -> 56.0
  UTrigamma -> 64.0
  UErf -> 36.0
  UErfc -> 36.0
  UErfInv -> 64.0
  ULog1p -> 14.0
  UExpm1 -> 14.0
  URsqrt -> 8.0
  UFloor -> 2.0
  UCeil -> 2.0
  UTrunc -> 2.0
  URound -> 2.0
  UConj -> 1.0
  UNot -> 1.0

binOpCost :: ScalarBinOp a -> Double
binOpCost = \case
  BAdd -> 1.0
  BSub -> 1.0
  BMul -> 1.0
  BDiv -> 6.0
  BPow -> 28.0
  BFMod -> 10.0
  BQuot -> 8.0
  BRem -> 8.0
  BAnd -> 1.0
  BOr -> 1.0

-- | Estimate the effective FLOP cost of a single evaluation of a 'RawExpr'
-- (counting only the expression's own work, not upstream 'EIndex' producers).
exprComputeCost :: Int -> DimEnv -> RawExpr a -> Double
exprComputeCost defDyn env = go
  where
    go :: RawExpr b -> Double
    go = \case
      ELit {} -> 0.25
      EScalarVar {} -> 0.25
      EOrd _ ix -> ixCost ix
      EShapeSize {} -> 0.25
      EUnOp _ op x -> unOpCost op + go x
      EBinOp _ op x y -> binOpCost op + go x + go y
      ECmp _ _ x y -> 1.0 + go x + go y
      ESelect _ c t f -> 1.5 + go c + go t + go f
      EIf _ c t f -> 2.0 + go c + 0.5 * (go t + go f)
      ELet _ _ rhs body -> 0.5 + go rhs + go body
      ECast _ x -> 1.0 + go x
      ERealPart _ x -> 0.5 + go x
      EImagPart _ x -> 0.5 + go x
      EMkComplex _ r i -> 1.0 + go r + go i
      EIndex _ _ ix -> 1.0 + ixCost ix
      EReduce _ _ sh _ body ->
        let n = fromIntegral (max 1 (evalSIxSafe defDyn env sh))
         in n * (2.0 + go body)
      EScalarPrim _ _ args -> 48.0 + goArgs args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> 1.0
      EReadMTab _ _ _ ix -> 2.0 + ixCost ix
      ERunSTScalar _ (STProgram stms res) ->
        sum (map stCost stms) + go res
      EGuardedAffine _ _ ix _ body -> 3.0 + ixCost ix + go body

    goArgs :: HExprArgs ts -> Double
    goArgs HANil = 0.0
    goArgs (HACons e rest) = go e + goArgs rest

    ixCost :: IxExpr k -> Double
    ixCost = \case
      RIxVar {} -> 0.0
      RIxConst {} -> 0.0
      RIxPair a b -> 2.0 + ixCost a + ixCost b
      RIxFst p -> 2.0 + ixCost p
      RIxSnd p -> 2.0 + ixCost p
      RIxInL _ a -> ixCost a
      RIxInR _ b -> 1.0 + ixCost b
      RIxTag _ a -> ixCost a
      RIxUntag a -> ixCost a
      RIxApplyIso _ a -> 2.0 + ixCost a
      RIxApplyPrism _ a -> 2.0 + ixCost a
      RIxFromOrd _ e -> go e

    stCost :: STStmt -> Double
    stCost = \case
      STNewRef _ e -> 1.0 + go e
      STWriteRef _ e -> 1.0 + go e
      STNewMTab _ sh _ -> fromIntegral (max 1 (evalSIxSafe defDyn env sh)) * 2.0
      STWriteMTab _ _ ix e -> 2.0 + ixCost ix + go e
      STFor sh _ body ->
        fromIntegral (max 1 (evalSIxSafe defDyn env sh)) * (1.0 + sum (map stCost body))
      STWhile c body -> 16.0 * (1.0 + go c + sum (map stCost body))
      STWhen c body -> 1.0 + go c + sum (map stCost body)

exprContainsReduce :: RawExpr a -> Bool
exprContainsReduce = go
  where
    go :: RawExpr b -> Bool
    go = \case
      ELit {} -> False
      EScalarVar {} -> False
      EOrd _ ix -> goIx ix
      EShapeSize {} -> False
      EUnOp _ _ x -> go x
      EBinOp _ _ x y -> go x || go y
      ECmp _ _ x y -> go x || go y
      ESelect _ c t f -> go c || go t || go f
      EIf _ c t f -> go c || go t || go f
      ELet _ _ rhs body -> go rhs || go body
      ECast _ x -> go x
      ERealPart _ x -> go x
      EImagPart _ x -> go x
      EMkComplex _ r i -> go r || go i
      EIndex _ _ ix -> goIx ix
      EReduce {} -> True
      EScalarPrim _ _ args -> goArgs args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> False
      EReadMTab _ _ _ ix -> goIx ix
      ERunSTScalar _ (STProgram _ r) -> go r
      EGuardedAffine _ _ ix _ body -> goIx ix || go body

    goArgs :: HExprArgs ts -> Bool
    goArgs HANil = False
    goArgs (HACons e rest) = go e || goArgs rest

    goIx :: IxExpr k -> Bool
    goIx = \case
      RIxPair a b -> goIx a || goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> go e
      _ -> False

exprContainsST :: RawExpr a -> Bool
exprContainsST = go
  where
    go :: RawExpr b -> Bool
    go = \case
      ELit {} -> False
      EScalarVar {} -> False
      EOrd _ ix -> goIx ix
      EShapeSize {} -> False
      EUnOp _ _ x -> go x
      EBinOp _ _ x y -> go x || go y
      ECmp _ _ x y -> go x || go y
      ESelect _ c t f -> go c || go t || go f
      EIf _ c t f -> go c || go t || go f
      ELet _ _ rhs body -> go rhs || go body
      ECast _ x -> go x
      ERealPart _ x -> go x
      EImagPart _ x -> go x
      EMkComplex _ r i -> go r || go i
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ _ body -> go body
      EScalarPrim _ _ args -> goArgs args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> True
      EReadMTab {} -> True
      ERunSTScalar {} -> True
      EGuardedAffine _ _ ix _ body -> goIx ix || go body

    goArgs :: HExprArgs ts -> Bool
    goArgs HANil = False
    goArgs (HACons e rest) = go e || goArgs rest

    goIx :: IxExpr k -> Bool
    goIx = \case
      RIxPair a b -> goIx a || goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> go e
      _ -> False

-- | Check whether an index expression is a direct, contiguous reference to the
-- given loop variable (possibly wrapped only in zero-cost tags).
ixIsSimpleVar :: Int -> IxExpr k -> Bool
ixIsSimpleVar v = \case
  RIxVar vid _ -> vid == v
  RIxTag _ a -> ixIsSimpleVar v a
  RIxUntag a -> ixIsSimpleVar v a
  RIxApplyIso (IsoRefl _) a -> ixIsSimpleVar v a
  _ -> False

-- | Estimate relative strided/non-coalesced gather penalty factor (0.0 = contiguous,
-- 1.0 = heavily strided/transposed) for an 'IxMorph'.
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

-- | Classify an 'IxExpr' access relative to an enclosing loop variable @loopVar@:
-- returns @(isExact1To1Pointwise, stridePenaltyFactor)@.
ixGatherInfo :: Int -> IxExpr k -> (Bool, Double)
ixGatherInfo loopVar ix
  | ixIsSimpleVar loopVar ix = (True, 0.0)
  | otherwise = (False, go ix)
  where
    go :: IxExpr m -> Double
    go = \case
      RIxVar {} -> 0.0
      RIxConst {} -> 0.0
      RIxPair a b -> max (go a) (go b)
      RIxFst p -> max 0.25 (go p)
      RIxSnd p -> max 0.1 (go p)
      RIxInL _ a -> go a
      RIxInR _ b -> go b
      RIxTag _ a -> go a
      RIxUntag a -> go a
      RIxApplyIso iso a -> min 1.0 (morphGatherPenalty (MorphIso iso) + go a)
      RIxApplyPrism pr a -> min 1.0 (morphGatherPenalty (MorphPrism pr) + go a)
      RIxFromOrd {} -> 0.75
