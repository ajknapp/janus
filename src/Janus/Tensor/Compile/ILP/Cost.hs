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
    layoutAccessPenaltyBytes,
    layoutIndexAluFlops,
    evalSIxSafe,
    exprComputeCost,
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

import Control.Monad.State.Strict (State, evalState, gets, modify')
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import GHC.TypeLits (symbolVal)
import GHC.TypeNats (natVal)
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    CacheLevel (..),
    GPUProfile (..),
    HardwareProfile (..),
    hardwareLaunchLatencySec,
    hardwareMemBandwidth,
    hardwarePeakFlops,
  )
import Janus.Tensor.Compile.Layout
  ( InterleaveStyle (..),
    LayoutLevelSpec (..),
    PadSpec (..),
    TensorLayout (..),
    layoutInnermostUnitAxis,
  )
import Janus.Tensor.IR
  ( Digest,
    HExprArgs (..),
    IxExpr (..),
    MonoidFastKind (..),
    MonoidSpec (..),
    RawExpr (..),
    STProgram (..),
    STStmt (..),
    ScalarBinOp (..),
    ScalarUnOp (..),
    rawExprDigest,
  )
import Janus.Tensor.Index
  ( DimEnv,
    IxAffine (..),
    IxIso (..),
    IxMorph (..),
    IxPrism (..),
    SIx (..),
    isOrdinalIdentityIso,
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
  layoutAccessPenaltyBytes hw 8 dims lay mPrefAxis

-- | Cache-capacity-aware version of 'layoutAccessPenalty' taking the scalar
-- element byte width @elemBytes@. When the entire tensor fits comfortably in
-- L1d cache (or a 2D stencil's 3-row footprint fits in half of L1d), row-major
-- multi-axis access incurs zero cache-capacity misses, whereas non-strided
-- tiled\/space-filling layouts break contiguous SIMD loads\/stores and add
-- integer division\/modulo indexing overhead.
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
        HWProfileCPU _ ->
          if fitsL1 || (mPrefAxis == Nothing && stencilFitsL1) then 0.22 else 0.0
        HWProfileGPU _ -> if fitsL1 then 0.15 else 0.0
   in case lay of
        LayoutHierarchical _ ->
          -- Hierarchical Morton/Hilbert-of-tiles gives near-optimal locality along ALL axes
          -- on large (> L1d) tensors, but adds SIMD/addressing overhead on L1-resident tensors.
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
            _ -> 1.15
        LayoutStrided perm pads ->
          case (mPrefAxis, unitAx) of
            (Just p, Just u) | p == u ->
              let innerDim = if u >= 0 && u < d then dims !! u else 1
                  innerPos = length perm - 1
                  innerPad = if innerPos >= 0 && innerPos < length pads then pads !! innerPos else PadNone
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

-- | Return 'True' when an 'NFor' body with loop variable @lv@ is a pure
-- zero-compute contiguous slice\/view of another tensor (e.g.
-- @forIx (\\i -> base ! IxPair (IxConst k) i)@, @sliceTab off base@,
-- @forIx (\\i -> base ! IxInL i)@), performing zero arithmetic FLOPs and
-- preserving unit-stride memory locality (excludes transposes / mod-div gathers).
isPureContigViewExpr :: Int -> RawExpr a -> Bool
isPureContigViewExpr lv = \case
  EAnnotate _ _ x -> isPureContigViewExpr lv x
  EIndex _ _ ix -> ixIsContigView lv ix
  _ -> False
  where
    ixIsConst :: IxExpr k -> Bool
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

    exprIsConst :: RawExpr b -> Bool
    exprIsConst = \case
      ELit {} -> True
      EShapeSize {} -> True
      EOrd _ ix -> ixIsConst ix
      EUnOp _ _ x -> exprIsConst x
      EBinOp _ _ x y -> exprIsConst x && exprIsConst y
      EAnnotate _ _ x -> exprIsConst x
      _ -> False

    exprIsOffsetVar :: RawExpr b -> Bool
    exprIsOffsetVar = \case
      EOrd _ ix -> ixIsContigView lv ix
      EBinOp _ BAdd x y -> (exprIsOffsetVar x && exprIsConst y) || (exprIsConst x && exprIsOffsetVar y)
      EBinOp _ BSub x y -> exprIsOffsetVar x && exprIsConst y
      EAnnotate _ _ x -> exprIsOffsetVar x
      _ -> False

    ixIsContigView :: Int -> IxExpr k -> Bool
    ixIsContigView v = \case
      RIxVar v' _ -> v' == v
      RIxPair a b -> ixIsConst a && ixIsContigView v b
      RIxInL _ a -> ixIsContigView v a
      RIxInR _ b -> ixIsContigView v b
      RIxTag _ a -> ixIsContigView v a
      RIxUntag a -> ixIsContigView v a
      RIxApplyIso iso a -> isOrdinalIdentityIso iso && ixIsContigView v a
      RIxFromOrd _ e -> exprIsOffsetVar e
      _ -> False

-- | Estimated per-element address-calculation ALU cost (effective FP-equivalent
-- FLOPs, accounting for integer ALU overlap and tile-level amortization in
-- hierarchical layouts) for indexing a buffer stored in @layout@. Used by
-- Phase-1 MILP so complex space-filling layouts (Morton/Hilbert) are only
-- chosen when cache-locality savings genuinely exceed their addressing overhead.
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
    -- Outer space-filling levels are computed once per inner tile, amortizing
    -- their bit-interleaving cost by the product of tile extents at levels >= i.
    case ls of
      [] -> 0.0
      _ ->
        let levelVols = map (max 1 . product . map snd . llTileExtents) ls
            amortVols = scanr1 (*) levelVols
         in 0.5 + sum [layoutIndexAluFlops (llLevelLayout l) / fromIntegral vol | (l, vol) <- zip ls amortVols]

-- | Estimate the scalar register pressure (approximate peak live scalar
-- temporaries / accumulators) required to evaluate a 'RawExpr' inside a fused
-- loop body. Memoized by 'rawExprDigest' for strictly @O(|V| + |E|)@ time.
exprRegPressure :: RawExpr a -> Int
exprRegPressure root = max 1 (evalState (go root) Map.empty)
  where
    go :: RawExpr b -> State (Map.Map Digest Int) Int
    go expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just r -> pure r
        Nothing -> do
          r <- goWork expr
          modify' (Map.insert dig r)
          pure r

    goWork :: RawExpr b -> State (Map.Map Digest Int) Int
    goWork = \case
      ELit {} -> pure 1
      EScalarVar {} -> pure 1
      EOrd {} -> pure 1
      EShapeSize {} -> pure 1
      EUnOp _ _ x -> max 2 <$> go x
      EBinOp _ _ x y -> do
        rx <- go x
        ry <- go y
        pure (if rx == ry then rx + 1 else max rx ry)
      ECmp _ _ x y -> (\rx ry -> max rx ry + 1) <$> go x <*> go y
      ESelect _ c t f -> (\rc rt rf -> maximum [rc, rt, rf] + 1) <$> go c <*> go t <*> go f
      EIf _ c t f -> (\rc rt rf -> maximum [rc, rt, rf] + 1) <$> go c <*> go t <*> go f
      ELet _ _ rhs body -> (\rr rb -> max rr (rb + 1)) <$> go rhs <*> go body
      ECast _ x -> go x
      ERealPart _ x -> go x
      EImagPart _ x -> go x
      EMkComplex _ r i -> (\rr ri -> max rr ri + 1) <$> go r <*> go i
      EIndex {} -> pure 2
      EReduce _ _ _ _ body -> (+ 4) <$> go body
      EScalarPrim _ _ args -> (+ 4) <$> goArgs args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> pure 1
      EReadMTab {} -> pure 2
      ERunSTScalar {} -> pure 8
      EGuardedAffine _ _ _ _ body -> (+ 2) <$> go body

    goArgs :: HExprArgs ts -> State (Map.Map Digest Int) Int
    goArgs HANil = pure 0
    goArgs (HACons e rest) = (\re rr -> max re (rr + 1)) <$> go e <*> goArgs rest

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
-- Memoized by 'rawExprDigest' for strictly @O(|V| + |E|)@ time on shared DAGs.
exprComputeCost :: Int -> DimEnv -> RawExpr a -> Double
exprComputeCost defDyn env root = evalState (go root) Map.empty
  where
    go :: RawExpr b -> State (Map.Map Digest Double) Double
    go expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just c -> pure c
        Nothing -> do
          c <- goWork expr
          modify' (Map.insert dig c)
          pure c

    goWork :: RawExpr b -> State (Map.Map Digest Double) Double
    goWork = \case
      ELit {} -> pure 0.25
      EScalarVar {} -> pure 0.25
      EOrd _ ix -> ixCost ix
      EShapeSize {} -> pure 0.25
      EUnOp _ op x -> (unOpCost op +) <$> go x
      EBinOp _ op x y -> (\cx cy -> binOpCost op + cx + cy) <$> go x <*> go y
      ECmp _ _ x y -> (\cx cy -> 1.0 + cx + cy) <$> go x <*> go y
      ESelect _ c t f -> (\cc ct cf -> 1.5 + cc + ct + cf) <$> go c <*> go t <*> go f
      EIf _ c t f -> (\cc ct cf -> 2.0 + cc + 0.5 * (ct + cf)) <$> go c <*> go t <*> go f
      ELet _ _ rhs body -> (\cr cb -> 0.5 + cr + cb) <$> go rhs <*> go body
      ECast _ x -> (1.0 +) <$> go x
      ERealPart _ x -> (0.5 +) <$> go x
      EImagPart _ x -> (0.5 +) <$> go x
      EMkComplex _ r i -> (\cr ci -> 1.0 + cr + ci) <$> go r <*> go i
      EIndex _ _ ix -> (1.0 +) <$> ixCost ix
      EReduce _ mon sh _ body -> do
        let n = fromIntegral (max 1 (evalSIxSafe defDyn env sh))
            mCost = case msFastKind mon of
              MonoidFastLogAddExp -> 16.0
              MonoidFastCustom -> 6.0
              _ -> 2.0
        cb <- go body
        pure (n * (mCost + cb))
      EScalarPrim _ _ args -> (48.0 +) <$> goArgs args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> pure 1.0
      EReadMTab _ _ _ ix -> (2.0 +) <$> ixCost ix
      ERunSTScalar _ (STProgram stms res) -> do
        sc <- sum <$> mapM stCost stms
        rc <- go res
        pure (sc + rc)
      EGuardedAffine _ _ ix _ body -> (\ic bc -> 3.0 + ic + bc) <$> ixCost ix <*> go body

    goArgs :: HExprArgs ts -> State (Map.Map Digest Double) Double
    goArgs HANil = pure 0.0
    goArgs (HACons e rest) = (+) <$> go e <*> goArgs rest

    ixCost :: IxExpr k -> State (Map.Map Digest Double) Double
    ixCost = \case
      RIxVar {} -> pure 0.0
      RIxConst {} -> pure 0.0
      RIxPair a b -> (\ca cb -> 2.0 + ca + cb) <$> ixCost a <*> ixCost b
      RIxFst p -> (2.0 +) <$> ixCost p
      RIxSnd p -> (2.0 +) <$> ixCost p
      RIxInL _ a -> ixCost a
      RIxInR _ b -> (1.0 +) <$> ixCost b
      RIxTag _ a -> ixCost a
      RIxUntag a -> ixCost a
      RIxApplyIso _ a -> (2.0 +) <$> ixCost a
      RIxApplyPrism _ a -> (2.0 +) <$> ixCost a
      RIxFromOrd _ e -> go e

    stCost :: STStmt -> State (Map.Map Digest Double) Double
    stCost = \case
      STNewRef _ e -> (1.0 +) <$> go e
      STWriteRef _ e -> (1.0 +) <$> go e
      STNewMTab _ sh _ -> pure (fromIntegral (max 1 (evalSIxSafe defDyn env sh)) * 2.0)
      STWriteMTab _ _ ix e -> (\ic ec -> 2.0 + ic + ec) <$> ixCost ix <*> go e
      STAtomicAddMTab _ _ ix e -> (\ic ec -> 4.0 + ic + ec) <$> ixCost ix <*> go e
      STFor sh _ body -> do
        bc <- sum <$> mapM stCost body
        pure (fromIntegral (max 1 (evalSIxSafe defDyn env sh)) * (1.0 + bc))
      STWhile c body -> do
        cc <- go c
        bc <- sum <$> mapM stCost body
        pure (16.0 * (1.0 + cc + bc))
      STWhen c body -> do
        cc <- go c
        bc <- sum <$> mapM stCost body
        pure (1.0 + cc + bc)
      STParFor sh _ body -> do
        bc <- sum <$> mapM stCost body
        pure (fromIntegral (max 1 (evalSIxSafe defDyn env sh)) * (1.0 + bc))
      STReduce mon sh _ body _ -> do
        let n = fromIntegral (max 1 (evalSIxSafe defDyn env sh))
            mCost = case msFastKind mon of
              MonoidFastLogAddExp -> 16.0
              MonoidFastCustom -> 6.0
              _ -> 2.0
        bc <- go body
        pure (n * (mCost + bc))
      STContractUpdate _ _ _ _ _ _ ->
        -- Blocked BLAS-3 sub-matrix update inside ST (heavy work!)
        pure 4096.0

-- | Estimate the code-size weight (weighted AST node count) of a 'RawExpr' for
-- pull-inlining guardrails (bounding exponential AST/code blowup when a node is
-- transitively inlined across multiple index sites). Memoized by 'rawExprDigest'.
exprAstSize :: RawExpr a -> Int
exprAstSize root = evalState (go root) Map.empty
  where
    go :: RawExpr b -> State (Map.Map Digest Int) Int
    go expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just n -> pure n
        Nothing -> do
          n <- goWork expr
          modify' (Map.insert dig n)
          pure n

    goWork :: RawExpr b -> State (Map.Map Digest Int) Int
    goWork = \case
      ELit {} -> pure 1
      EScalarVar {} -> pure 1
      EOrd {} -> pure 1
      EShapeSize {} -> pure 1
      EUnOp _ op x -> do
        cx <- go x
        let w = if unOpCost op >= 8.0 then 6 else 1
        pure (w + cx)
      EBinOp _ op x y -> do
        cx <- go x
        cy <- go y
        let w = if binOpCost op >= 10.0 then 6 else 1
        pure (w + cx + cy)
      ECmp _ _ x y -> (\cx cy -> 1 + cx + cy) <$> go x <*> go y
      ESelect _ c t f -> (\cc ct cf -> 2 + cc + ct + cf) <$> go c <*> go t <*> go f
      EIf _ c t f -> (\cc ct cf -> 3 + cc + ct + cf) <$> go c <*> go t <*> go f
      ELet _ _ rhs body -> (\cr cb -> 1 + cr + cb) <$> go rhs <*> go body
      ECast _ x -> (1 +) <$> go x
      ERealPart _ x -> (1 +) <$> go x
      EImagPart _ x -> (1 +) <$> go x
      EMkComplex _ r i -> (\cr ci -> 1 + cr + ci) <$> go r <*> go i
      EIndex {} -> pure 2
      EReduce _ _ _ _ body -> (12 +) <$> go body
      EScalarPrim _ _ args -> (12 +) <$> goArgs args
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> pure 1
      EReadMTab {} -> pure 2
      ERunSTScalar {} -> pure 32
      EGuardedAffine _ _ _ _ body -> (4 +) <$> go body

    goArgs :: HExprArgs ts -> State (Map.Map Digest Int) Int
    goArgs HANil = pure 0
    goArgs (HACons e rest) = (+) <$> go e <*> goArgs rest

-- | Return 'True' when a 'RawExpr' contains an expensive transcendental/special
-- op, PRNG/custom scalar primitive, reduction, or stateful ST block that should
-- not be duplicated across multiple contraction tiles or multi-index fanouts.
exprHasExpensiveOp :: RawExpr a -> Bool
exprHasExpensiveOp root = evalState (go root) Map.empty
  where
    go :: RawExpr b -> State (Map.Map Digest Bool) Bool
    go expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just b -> pure b
        Nothing -> do
          b <- goWork expr
          modify' (Map.insert dig b)
          pure b

    goWork :: RawExpr b -> State (Map.Map Digest Bool) Bool
    goWork = \case
      ELit {} -> pure False
      EScalarVar {} -> pure False
      EOrd {} -> pure False
      EShapeSize {} -> pure False
      EUnOp _ op x ->
        if unOpCost op >= 8.0 then pure True else go x
      EBinOp _ op x y ->
        if binOpCost op >= 10.0
          then pure True
          else do
            bx <- go x
            if bx then pure True else go y
      ECmp _ _ x y -> do
        bx <- go x
        if bx then pure True else go y
      ESelect _ c t f -> do
        bc <- go c
        if bc
          then pure True
          else do
            bt <- go t
            if bt then pure True else go f
      EIf _ c t f -> do
        bc <- go c
        if bc
          then pure True
          else do
            bt <- go t
            if bt then pure True else go f
      ELet _ _ rhs body -> do
        br <- go rhs
        if br then pure True else go body
      ECast _ x -> go x
      ERealPart _ x -> go x
      EImagPart _ x -> go x
      EMkComplex _ r i -> do
        br <- go r
        if br then pure True else go i
      EIndex {} -> pure False
      EReduce {} -> pure True
      EScalarPrim {} -> pure True
      EAnnotate _ _ x -> go x
      EReadSTRef {} -> pure False
      EReadMTab {} -> pure False
      ERunSTScalar {} -> pure True
      EGuardedAffine _ _ _ _ body -> go body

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
