{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Hardware-calibrated Roofline cost models, unified tropical @(max, +)@
-- Roofline expressions (shared between concrete evaluation and branded MILP
-- epigraph constraints), and Foil-scoped static expression\/gather analyzers.
--
-- All expression summaries ('exprComputeCost', 'exprAstSize',
-- 'exprHasExpensiveOp', 'exprRegPressure', 'exprContainsReduce',
-- 'exprContainsST') delegate to the single-pass memoized Galois interpreter in
-- "Janus.Tensor.Compile.DagWalk", eliminating 6 redundant AST traversals.
module Janus.Tensor.Compile.ILP.Cost
  ( -- * Hardware-Calibrated Cost Models & Tropical Roofline Algebra
    ILPCostModel (..),
    cpuILPCostModel,
    gpuILPCostModel,
    memoryFirstILPCostModel,
    ilpCostModelFromHardware,
    icPeakFlopsFor,
    icTranscFlopsFor,
    RooflineExpr (..),
    evalRoofline,
    emitRooflineMILP,

    -- * Layout Access & ALU Penalties
    layoutAccessPenalty,
    layoutAccessPenaltyBytes,
    layoutIndexAluFlops,

    -- * Single-Pass Foil Expression & Gather Analyzers
    evalSIxSafe,
    exprComputeCost,
    exprTranscCost,
    exprHasWhile,
    exprAstSize,
    exprHasExpensiveOp,
    exprRegPressure,
    exprContainsReduce,
    exprContainsST,
    isPureContigViewExpr,
    ixIsSimpleVar,
    morphGatherPenalty,
    ixGatherInfo,
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import GHC.TypeLits (symbolVal)
import GHC.TypeNats (natVal)
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    CacheLevel (..),
    GPUProfile (..),
    HardwareProfile (..),
    cpuPeakFlopsDouble,
    cpuPeakFlopsFloat,
    cpuSingleCorePeakFlopsDouble,
    gpuPeakFlopsDouble,
    hardwareBarrierLatencySec,
    hardwareLaunchLatencySec,
    hardwareMemBandwidth,
    hardwarePeakFlops,
    hardwareSerialStepSec,
    hardwareTranscFlopsFor,
    hardwareTransposeBwRatio,
  )
import Janus.Tensor.Compile.Algebra.Lattice (MaxPlus (..))
import Janus.Tensor.Compile.DagWalk (ExprSummary (..), analyzeExprSummary)
import Janus.Tensor.Compile.ILP.Solver (MILPBuilder, VarId, addContVar, addRowGe)
import Janus.Tensor.Compile.Layout
  ( InterleaveStyle (..),
    LayoutLevelSpec (..),
    PadSpec (..),
    TensorLayout (..),
    layoutInnermostUnitAxis,
  )
import Janus.Tensor.Foil (binderId, nameId)
import Janus.Tensor.IR (RawExpr (..), RawIx (..), ScalarBinOp (..))
import Janus.Tensor.Index
  ( DimEnv,
    IxAffine (..),
    IxIso (..),
    IxMorph (..),
    IxPrism (..),
    SIx (..),
    isOrdinalIdentityIso,
  )

--------------------------------------------------------------------------------
-- 1. Hardware-Calibrated Cost Models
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
      icTranscFlopsF64 = 4.5e12,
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
icPeakFlopsFor :: ILPCostModel -> Text.Text -> Int -> Double
icPeakFlopsFor cm elemTag elemBytes
  | elemTag `elem` ["f32", "cf32", "c32", "i32", "u32", "f16", "bf16"] || (elemTag == "" && elemBytes <= 4) =
      max 1.0e8 (icPeakFlopsF32 cm)
  | otherwise =
      max 1.0e8 (icPeakFlopsF64 cm)

-- | Precision-aware sustained transcendental (@exp@/@sin@/@log@) ops/s from an 'ILPCostModel'.
icTranscFlopsFor :: ILPCostModel -> Text.Text -> Int -> Double
icTranscFlopsFor cm elemTag elemBytes
  | elemTag `elem` ["f32", "cf32", "c32", "f16", "bf16"] || (elemTag == "" && elemBytes <= 4) =
      max 1.0e7 (icTranscFlopsF32 cm)
  | otherwise =
      max 1.0e7 (icTranscFlopsF64 cm)

--------------------------------------------------------------------------------
-- 2. Unified Tropical `(max, +)` Roofline Algebra
--------------------------------------------------------------------------------

-- | Shared tropical @(max, +)@ Roofline expression algebra over linear terms.
-- Interpreted identically into concrete 'Double' costs ('evalRoofline') and
-- exact branded MILP epigraph constraints ('emitRooflineMILP').
data RooflineExpr s
  = RoofConst !Double
  | RoofLinear ![(VarId s, Double)] !Double
  | RoofMax ![RooflineExpr s]
  | RoofAdd ![RooflineExpr s]
  deriving stock (Eq, Show)

-- | Concrete tropical evaluation of a 'RooflineExpr' given variable values.
evalRoofline :: (VarId s -> Double) -> RooflineExpr s -> Double
evalRoofline valOf = \case
  RoofConst c -> c
  RoofLinear ts c -> c + sum [w * valOf v | (v, w) <- ts]
  RoofMax [] -> 0.0
  RoofMax xs -> maximum (map (evalRoofline valOf) xs)
  RoofAdd xs -> sum (map (evalRoofline valOf) xs)

-- | Emit exact linear epigraph constraints for a 'RooflineExpr' in a branded
-- 'MILPBuilder s', returning the continuous variable representing its value.
emitRooflineMILP :: Double -> RooflineExpr s -> MILPBuilder s (VarId s)
emitRooflineMILP objWeight expr = do
  outV <- addContVar 0.0 1.0e18 objWeight
  constrainGe outV expr
  pure outV
  where
    constrainGe :: VarId s -> RooflineExpr s -> MILPBuilder s ()
    constrainGe target = \case
      RoofConst c -> addRowGe [(target, 1.0)] c
      RoofLinear ts c -> addRowGe ((target, 1.0) : [(v, negate w) | (v, w) <- ts]) c
      RoofMax xs -> mapM_ (constrainGe target) xs
      RoofAdd xs -> do
        childVars <- mapM (emitRooflineMILP 0.0) xs
        addRowGe ((target, 1.0) : [(cv, -1.0) | cv <- childVars]) 0.0

--------------------------------------------------------------------------------
-- 3. Layout Access & Addressing ALU Penalties
--------------------------------------------------------------------------------

layoutAccessPenalty :: HardwareProfile -> [Int] -> TensorLayout -> Maybe Int -> Double
layoutAccessPenalty hw dims lay mPrefAxis =
  layoutAccessPenaltyBytes hw 8 dims lay mPrefAxis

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
              -- Interleaving a non-innermost axis puts stride-W on the innermost
              -- logical axis, breaking GPU warp coalescing and CPU SIMD.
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
                    HWProfileCPU cp -> max 4 (cpuSimdBytes cp `div` 4)
                    HWProfileGPU _ -> 4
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
            amortVols = scanr1 (*) levelVols
         in 0.5 + sum [layoutIndexAluFlops (llLevelLayout l) / fromIntegral vol | (l, vol) <- zip ls amortVols]

--------------------------------------------------------------------------------
-- 4. Single-Pass Foil Expression & Gather Analyzers (Backed by `DagWalk`)
--------------------------------------------------------------------------------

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

exprRegPressure :: RawExpr n a -> Int
exprRegPressure e =
  case esRegPressure (analyzeExprSummary Map.empty e) of
    NegInf -> 1
    MaxPlus r -> max 1 r

exprComputeCost :: DimEnv -> RawExpr n a -> Double
exprComputeCost dEnv e = esFlops (analyzeExprSummary dEnv e)

exprTranscCost :: DimEnv -> RawExpr n a -> Double
exprTranscCost dEnv e = esTranscFlops (analyzeExprSummary dEnv e)

exprHasWhile :: RawExpr n a -> Bool
exprHasWhile e = esHasWhile (analyzeExprSummary Map.empty e)

exprAstSize :: RawExpr n a -> Int
exprAstSize e = esAstSize (analyzeExprSummary Map.empty e)

exprHasExpensiveOp :: RawExpr n a -> Bool
exprHasExpensiveOp e = esHasExpensiveOp (analyzeExprSummary Map.empty e)

exprContainsReduce :: RawExpr n a -> Bool
exprContainsReduce e = esHasReduce (analyzeExprSummary Map.empty e)

exprContainsST :: RawExpr n a -> Bool
exprContainsST e = esHasRunST (analyzeExprSummary Map.empty e)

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
  | otherwise = (False, go IM.empty ix)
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
          (pa, OAConst) -> pa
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
      EUnOp _ _ x ->
        case classifyExpr env x of
          OAConst -> OAConst
          OAUnit -> OARev
          other -> other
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

    go :: IM.IntMap OrdAccess -> RawIx m k' -> Double
    go env = \case
      RIxVar {} -> 0.0
      RIxConst {} -> 0.0
      RIxPair a b -> max (go env a) (go env b)
      RIxFst p -> max 0.25 (go env p)
      RIxSnd p -> go env p
      RIxInL _ a -> go env a
      RIxInR _ b -> go env b
      RIxTag _ a -> go env a
      RIxUntag a -> go env a
      RIxApplyIso iso a -> min 1.0 (morphGatherPenalty (MorphIso iso) + go env a)
      RIxApplyPrism pr a -> min 1.0 (morphGatherPenalty (MorphPrism pr) + go env a)
      RIxFromOrd _ e -> oaPenalty (classifyExpr env e)
