{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Unified post-Phase-1\/2\/3 hardware-calibrated Roofline runtime estimator
-- for finalized 'ClusterPlan's.
--
-- Evaluates every 'FusedCluster' in a solved 'ClusterPlan' using the target
-- 'HardwareProfile' (measured or analytical), accounting for:
--
-- * Precision-specific sustained compute throughput (CPU FP32\/FP64, GPU
--   FP32\/FP64\/Tensor Core) and separate transcendental (@exp@\/@sin@\/@log@)
--   throughput.
-- * Smooth working-set memory-hierarchy bandwidth (CPU L1d\/L2\/L3\/DRAM and
--   GPU L2\/HBM), including root output writes, transpose bandwidth ratios,
--   and active core\/SM occupancy scaling.
-- * Exact structural execution semantics: single-thread serial recurrences
--   ('ClusterScanSeq'), multi-pass parallel scans ('ClusterAssocScan'),
--   Gauss-Legendre integrated 'STProgram' parallel+serial+barrier costs
--   ('ClusterRunST' \/ 'ClusterRunSTMulti'), bounded 'STWhile' scalar loops,
--   and recursive 'ClusterIterate' step aggregation.
-- * Wavefront barrier counting for cooperative grid execution ('ExecGrid') vs.
--   per-cluster launches ('ExecMultiKernel').
--
-- All predicted runtimes are strictly non-negative and physically grounded in
-- seconds.
module Janus.Tensor.Compile.ILP.Estimate
  ( PlanRuntimeEstimate (..),
    emptyPlanRuntimeEstimate,
    estimateClusterPlanRuntime,
    estimateClusterPlanRuntimeDefault,
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Foreign.Storable (Storable (sizeOf))
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    CacheLevel (..),
    GPUProfile (..),
    HardwareProfile (..),
    cpuEffectiveBandwidth,
    cpuSingleCorePeakFlopsDouble,
    defaultCPUProfile,
    gpuEffectiveBandwidth,
    hardwareBarrierLatencySec,
    hardwareLaunchLatencySec,
    hardwarePeakFlopsFor,
    hardwareSerialStepSec,
    hardwareTranscFlopsFor,
    hardwareTransposeBwRatio,
  )
import Janus.Tensor.Algebra (TensorScalar (..))
import Janus.Tensor.Compile.Cluster
  ( ClusterPlan (..),
    FusedCluster (..),
    RowLocalStep (..),
    SeqScanStep (..),
    SomeClusterBinding (..),
    SomeLeafPrologue (..),
    SomeScatterOp (..),
    SomeSeqScanOp (..),
    SomeSparsePatch (..),
    clusterDeps,
    clusterId,
    clusterManifestOutputs,
  )
import Janus.Tensor.Compile.DagWalk
  ( DagFoldAlg (..),
    DagRec,
    ExprSummary (..),
    STCostSummary (..),
    analyzeExprSummary,
    analyzeSTProgramCost,
    recExpr,
    recIx,
    runMemoDagExpr,
  )
import Janus.Tensor.Compile.Algebra.GaloisT (GaloisId (..))
import Janus.Tensor.Compile.Layout (layoutIsRowMajor, layoutPhysicalSize)
import Janus.Tensor.Compile.Verified (DigestAliases, resolveDigestKey)
import Janus.Tensor.Contract.Hypergraph
  ( BinaryStepMeta (..),
    ContractionTree (..),
  )
import Janus.Tensor.Foil (S (VoidS))
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractSpec,
    Digest,
    HExprArgs (..),
    HNodeArgs (..),
    KernelCall (..),
    RawExpr (..),
    RawIx (..),
    RawNode (..),
    STMultiCall (..),
    STProgram (..),
    STStmt,
    monoidSpecAccBytes,
    rawNodeDigest,
    rawNodeShape,
  )
import Janus.Tensor.Index (DimEnv, IxIso (..), sixEvalSize)

-- | Structured runtime estimate (in seconds) for an entire 'ClusterPlan'.
data PlanRuntimeEstimate = PlanRuntimeEstimate
  { preTotalSec :: !Double,
    preComputeSec :: !Double,
    preMemorySec :: !Double,
    preOverheadSec :: !Double,
    preTotalFlops :: !Double,
    preTotalMemBytes :: !Double,
    preNumBarriers :: !Int,
    preClusterTimes :: ![(Int, Double)]
  }
  deriving stock (Eq, Ord, Show)

emptyPlanRuntimeEstimate :: PlanRuntimeEstimate
emptyPlanRuntimeEstimate =
  PlanRuntimeEstimate
    { preTotalSec = 0.0,
      preComputeSec = 0.0,
      preMemorySec = 0.0,
      preOverheadSec = 0.0,
      preTotalFlops = 0.0,
      preTotalMemBytes = 0.0,
      preNumBarriers = 0,
      preClusterTimes = []
    }

-- | Smooth Roofline combiner: @sqrt(T_comp^2 + T_mem^2)@ converges to exact
-- @max(T_comp, T_mem)@ in strongly compute- or memory-bound regimes and models
-- partial (~30%) overlap imperfection when compute and memory are balanced.
smoothRoofline :: Double -> Double -> Double
smoothRoofline tc tm = sqrt (tc * tc + tm * tm)

-- | Estimate pure-kernel runtime using the 'HardwareProfile' embedded in the
-- 'ClusterPlan' (defaulting to 'defaultCPUProfile' if absent).
estimateClusterPlanRuntimeDefault :: Bool -> Bool -> DimEnv -> ClusterPlan -> PlanRuntimeEstimate
estimateClusterPlanRuntimeDefault isExecGrid usePar dEnv plan =
  let hw = maybe (HWProfileCPU defaultCPUProfile) id (cpHardware plan)
   in estimateClusterPlanRuntime hw isExecGrid usePar dEnv plan

-- | Estimate pure-kernel execution time (seconds) for a finalized 'ClusterPlan'
-- on a target 'HardwareProfile'.
estimateClusterPlanRuntime ::
  HardwareProfile ->
  Bool -> -- isExecGrid (True = single cooperative grid, False = multi-kernel)
  Bool -> -- useParallel
  DimEnv ->
  ClusterPlan ->
  PlanRuntimeEstimate
estimateClusterPlanRuntime hw isExecGrid usePar dEnv plan =
  let clusters = cpClusters plan
      perCl = map (estimateOneCluster hw isExecGrid usePar dEnv plan) clusters
      sumComp = sum [cComp c | c <- perCl]
      sumMem = sum [cMem c | c <- perCl]
      sumBody = sum [cTotal c | c <- perCl]
      sumFlops = sum [cFlops c | c <- perCl]
      sumBytes = sum [cBytes c | c <- perCl]
      nWaves = countWavefrontLayers (cpAliases plan) clusters
      nBarriers = if isExecGrid && usePar && planIsParallelGrid clusters then max 0 (nWaves - 1) else 0
      launchLat =
        if isExecGrid
          then
            if usePar && planIsParallelGrid clusters
              then hardwareLaunchLatencySec hw
              else case hw of
                HWProfileCPU _ -> 5.0e-9
                HWProfileGPU _ -> hardwareLaunchLatencySec hw
          else fromIntegral (length clusters) * hardwareLaunchLatencySec hw
      barOh = fromIntegral nBarriers * hardwareBarrierLatencySec hw
      gridOh = launchLat + barOh
      totalOh = gridOh + sum [cExtraOh c | c <- perCl]
      totalSec = max 0.0 (sumBody + gridOh)
   in PlanRuntimeEstimate
        { preTotalSec = totalSec,
          preComputeSec = sumComp,
          preMemorySec = sumMem,
          preOverheadSec = totalOh,
          preTotalFlops = sumFlops,
          preTotalMemBytes = sumBytes,
          preNumBarriers = nBarriers,
          preClusterTimes = [(cId c, cTotal c) | c <- perCl]
        }

data ClusterEst = ClusterEst
  { cId :: !Int,
    cComp :: !Double,
    cMem :: !Double,
    cExtraOh :: !Double,
    cTotal :: !Double,
    cFlops :: !Double,
    cBytes :: !Double
  }

planIsParallelGrid :: [FusedCluster] -> Bool
planIsParallelGrid = any clPar
  where
    clPar = \case
      ClusterFor {cfNumElems = n} -> n >= 1024
      ClusterRowLocal {crlOuterDim = o, crlInnerDim = i} -> o * i >= 1024
      ClusterAssocScan {casNumElems = n} -> n >= 1024
      ClusterScatter {cscSrcElems = n} -> n >= 1024
      ClusterRunAccum {craNumElems = n} -> n >= 1024
      ClusterContract {ccOutElems = n, ccExtraScratchBytes = ex} -> n >= 64 || ex >= 16384
      ClusterRunST {crstNumElems = n} -> n >= 64
      ClusterRunSTMulti {} -> True
      ClusterIterate {citStepPrePlan = mPre, citStepLoopPlan = mLp} ->
        maybe False (planIsParallelGrid . cpClusters) mPre
          || maybe False (planIsParallelGrid . cpClusters) mLp
      _ -> False

-- | Count wavefront barrier levels across the cluster DAG (matching 'GridSync').
countWavefrontLayers ::
  DigestAliases ->
  [FusedCluster] ->
  Int
countWavefrontLayers aliases cls =
  let prodOf =
        Map.fromList
          [ (resolveDigestKey aliases d, clusterId cl)
            | cl <- cls,
              (d, _, _) <- clusterManifestOutputs cl
          ]
      step acc cl =
        let cid = clusterId cl
            deps = Set.toList (clusterDeps aliases cl)
            predWaves =
              [ IM.findWithDefault 0 pid acc
                | d <- deps,
                  Just pid <- [Map.lookup (resolveDigestKey aliases d) prodOf],
                  pid /= cid
              ]
            w = case predWaves of
              [] -> 1 :: Int
              ps -> 1 + maximum ps
         in IM.insert cid w acc
      waves = foldl' step IM.empty cls
   in if IM.null waves then 0 else maximum (IM.elems waves)

--------------------------------------------------------------------------------
-- Hardware Rate Helpers
--------------------------------------------------------------------------------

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
                  -- Single-core serial execution cannot saturate all memory channels
                  -- or aggregate multi-core L1/L2 cache bandwidth.
                  let dramBw = max 1.0e8 (cpuDramBandwidth cp)
                   in if wb > (clSizeBytes' cp * 3) `div` 2
                        then 0.65 * dramBw
                        else max (0.65 * dramBw) (fullBw / fromIntegral nCores)
        HWProfileGPU gp ->
          let fullBw = max 1.0e9 (gpuEffectiveBandwidth gp wb)
              numSMs = max 1 (gpuNumSMs gp)
              nBlks = max 1 ((nElems + 255) `div` 256)
              occ = min 1.0 (max (1.0 / fromIntegral numSMs) (fromIntegral nBlks / fromIntegral (numSMs * 2)))
           in max 1.0e8 (fullBw * occ)
  where
    clSizeBytes' cp = max 1048576 (clSizeBytes (cpuL3 cp))

effComputePeaks :: HardwareProfile -> Bool -> Int -> Text.Text -> Int -> Bool -> Bool -> (Double, Double)
effComputePeaks hw isPar nElems elemTag elemBytes isContract hasWhile =
  let basePeak = max 1.0e7 (hardwarePeakFlopsFor hw elemTag elemBytes)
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
-- Expression Load / Transpose Inspector
--------------------------------------------------------------------------------

data ReadProfile = ReadProfile
  { rpExtReads :: !(Map.Map Digest Int),
    rpHasSwap :: !Bool
  }

instance Semigroup ReadProfile where
  ReadProfile m1 s1 <> ReadProfile m2 s2 =
    ReadProfile (Map.unionWith (+) m1 m2) (s1 || s2)

instance Monoid ReadProfile where
  mempty = ReadProfile Map.empty False

scanReadsExpr :: RawExpr n a -> ReadProfile
scanReadsExpr = runGaloisId . runMemoDagExpr id alg ()
  where
    alg =
      DagFoldAlg
        { dfNode = \_ () _ -> pure mempty,
          dfExpr = \rec () -> \case
            EUnOp _ _ x -> recExpr rec () x
            EBinOp _ _ x y -> (<>) <$> recExpr rec () x <*> recExpr rec () y
            ECmp _ _ x y -> (<>) <$> recExpr rec () x <*> recExpr rec () y
            ESelect _ c t f -> (\a b d -> a <> b <> d) <$> recExpr rec () c <*> recExpr rec () t <*> recExpr rec () f
            EIf _ c t f -> (\a b d -> a <> b <> d) <$> recExpr rec () c <*> recExpr rec () t <*> recExpr rec () f
            ELet _ _ r b -> (<>) <$> recExpr rec () r <*> recExpr rec () b
            ECast _ x -> recExpr rec () x
            ERealPart _ x -> recExpr rec () x
            EImagPart _ x -> recExpr rec () x
            EMkComplex _ r i -> (<>) <$> recExpr rec () r <*> recExpr rec () i
            EIndex _ n ix ->
              let d = rawNodeDigest n
                  sw = ixHasSwapLocal ix
               in (ReadProfile (Map.singleton d 1) sw <>) <$> recIx rec () ix
            EReduce _ _ _ _ b -> recExpr rec () b
            ERunSTScalar _ _ -> pure mempty
            EScalarPrim _ _ args -> goHArgs rec args
            EAnnotate _ _ x -> recExpr rec () x
            EGuardedAffine _ _ ix _ b -> (<>) <$> recIx rec () ix <*> recExpr rec () b
            _ -> pure mempty,
          dfIx = \rec () -> \case
            RIxPair a b -> (<>) <$> recIx rec () a <*> recIx rec () b
            RIxFst p -> recIx rec () p
            RIxSnd p -> recIx rec () p
            RIxInL _ a -> recIx rec () a
            RIxInR _ b -> recIx rec () b
            RIxTag _ a -> recIx rec () a
            RIxUntag a -> recIx rec () a
            RIxApplyIso _ a -> recIx rec () a
            RIxApplyPrism _ a -> recIx rec () a
            RIxFromOrd _ e -> recExpr rec () e
            _ -> pure mempty
        }
    goHArgs :: forall s m n0 ts. (Applicative m) => DagRec s () ReadProfile m -> HExprArgs n0 ts -> m ReadProfile
    goHArgs _ HANil = pure mempty
    goHArgs rec (HACons e rest) = (<>) <$> recExpr rec () e <*> goHArgs rec rest

ixHasSwapLocal :: RawIx n k -> Bool
ixHasSwapLocal = \case
  RIxApplyIso iso inner -> isoHasSwap iso || ixHasSwapLocal inner
  RIxPair a b -> (mentionsSnd a && mentionsFst b) || ixHasSwapLocal a || ixHasSwapLocal b
  RIxFst p -> ixHasSwapLocal p
  RIxSnd p -> ixHasSwapLocal p
  RIxApplyPrism _ a -> ixHasSwapLocal a
  _ -> False
  where
    isoHasSwap :: IxIso i j -> Bool
    isoHasSwap = \case
      IsoSwap _ _ -> True
      IsoComp a b -> isoHasSwap a || isoHasSwap b
      IsoProd a b -> isoHasSwap a || isoHasSwap b
      IsoSum a b -> isoHasSwap a || isoHasSwap b
      _ -> False
    mentionsFst :: RawIx m k' -> Bool
    mentionsFst = \case
      RIxFst _ -> True
      RIxPair a b -> mentionsFst a || mentionsFst b
      RIxTag _ a -> mentionsFst a
      RIxUntag a -> mentionsFst a
      RIxApplyIso _ a -> mentionsFst a
      RIxApplyPrism _ a -> mentionsFst a
      _ -> False
    mentionsSnd :: RawIx m k' -> Bool
    mentionsSnd = \case
      RIxSnd _ -> True
      RIxPair a b -> mentionsSnd a || mentionsSnd b
      RIxTag _ a -> mentionsSnd a
      RIxUntag a -> mentionsSnd a
      RIxApplyIso _ a -> mentionsSnd a
      RIxApplyPrism _ a -> mentionsSnd a
      _ -> False

--------------------------------------------------------------------------------
-- Per-Cluster Roofline Estimation
--------------------------------------------------------------------------------

physBytesForDigest :: ClusterPlan -> Digest -> Int -> Int -> Double
physBytesForDigest plan rawD logicalElems eb =
  let d = resolveDigestKey (cpAliases plan) rawD
      nEl = case (Map.lookup d (cpLayouts plan), Map.lookup d (cpLayoutDims plan)) of
        (Just lay, Just ds) | not (layoutIsRowMajor (length ds) lay) -> layoutPhysicalSize ds lay
        _ -> logicalElems
   in fromIntegral (max 1 nEl * max 1 eb)

bindingsSummary :: DimEnv -> [SomeClusterBinding l] -> (Double, Double, Bool, Bool, Text.Text, Int, ReadProfile)
bindingsSummary dEnv bs =
  let go (fl, tr, wh, rd, tg, eb, rp) (SomeClusterBinding {cbElemBytes = b, cbExpr = (ex :: RawExpr l a)}) =
        let sm = analyzeExprSummary dEnv ex
            r = scanReadsExpr ex
         in (fl + esFlops sm, tr + esTranscFlops sm, wh || esHasWhile sm, rd || esHasReduce sm, if Text.null tg then scalarName (Proxy @a) else tg, if eb == 0 then b else eb, rp <> r)
   in foldl' go (0.0, 0.0, False, False, "", 0, mempty) bs

estimateOneCluster ::
  HardwareProfile ->
  Bool ->
  Bool ->
  DimEnv ->
  ClusterPlan ->
  FusedCluster ->
  ClusterEst
estimateOneCluster hw isExecGrid usePar dEnv plan = \case
  ClusterFor {cfId = cid, cfNumElems = nEl, cfBindings = bs, cfSparsePatches = patches} ->
    let (flPer, trPer, hasWhile, hasRed, eTag0, eb0, rp) = bindingsSummary dEnv bs
        eb = max 1 (if eb0 == 0 then 8 else eb0)
        eTag = if Text.null eTag0 then (if eb <= 4 then "f32" else "f64") else eTag0
        n = max 1 nEl
        nD = fromIntegral n :: Double
        -- A ClusterFor containing an inner EReduce (e.g. scalar dot product
        -- forIx @IxUnit (\_ -> sumIx @N ...)) parallelizes across the reduction
        -- domain (~flPer / 3 elements), not just the 1 output element!
        effParN =
          if hasRed
            then max n (round (min 1.0e9 (max 1.0 (nD * max 1.0 (flPer / 3.0)))))
            else n
        isPar = usePar && (effParN >= 1024 || (effParN >= 64 && (trPer > 0.0 || hasWhile || flPer >= 32.0)))
        (stdPeak, trPeak) = effComputePeaks hw isPar effParN eTag eb False hasWhile
        patchElems = fromIntegral (sum [max 1 (spParamElems p) | p <- patches]) :: Double
        stdFl = max 0.0 (flPer - trPer) * nD + patchElems * 2.0
        trFl = trPer * nD
        compT = stdFl / stdPeak + trFl / trPeak
        nDistinctIn = Map.size (rpExtReads rp)
        readElems = if hasRed then fromIntegral effParN else nD
        readB = fromIntegral nDistinctIn * readElems * fromIntegral eb
        writeB =
          sum
            [ physBytesForDigest plan (cbDigest b) (cbNumElems b) (cbElemBytes b)
              | b <- bs,
                cbManifest b
            ]
        patchB = 2.0 * patchElems * fromIntegral eb
        totBytes = readB + writeB + patchB
        baseBw = effBandwidth hw isPar effParN (round (min 1.0e9 totBytes))
        effBw = if rpHasSwap rp then baseBw * hardwareTransposeBwRatio hw else baseBw
        memT = totBytes / max 1.0e6 effBw
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) (stdFl + trFl) totBytes

  ClusterRowLocal {crlId = cid, crlOuterDim = oDim, crlInnerDim = iDim, crlGlobalOuts = gOuts, crlSteps = steps} ->
    let n = max 1 (oDim * iDim)
        nD = fromIntegral n :: Double
        allBs = concatMap rlsBindings steps
        (flPer, trPer, hasWhile, _, eTag0, eb0, rp) = bindingsSummary dEnv allBs
        eb = max 1 (if eb0 == 0 then 8 else eb0)
        eTag = if Text.null eTag0 then (if eb <= 4 then "f32" else "f64") else eTag0
        isPar = usePar && n >= 1024
        (stdPeak, trPeak) = effComputePeaks hw isPar n eTag eb False hasWhile
        stdFl = max 0.0 (flPer - trPer) * nD
        trFl = trPer * nD
        compT = stdFl / stdPeak + trFl / trPeak
        nExtIn = Map.size (rpExtReads rp)
        readB = fromIntegral nExtIn * nD * fromIntegral eb
        writeB = sum [fromIntegral (cnt * b) | (_, (cnt, b)) <- Map.toList gOuts]
        totBytes = readB + writeB
        memT = totBytes / max 1.0e6 (effBandwidth hw isPar n (round (min 1.0e9 totBytes)))
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) (stdFl + trFl) totBytes

  ClusterScanSeq {cssId = cid, cssNumElems = nEl, cssSteps = steps} ->
    let n = max 1 nEl
        nD = fromIntegral n :: Double
        serStep = hardwareSerialStepSec hw
        (flPer, trPer, eb, nOut, eTag) =
          foldl'
            ( \(fAcc, tAcc, ebAcc, oAcc, tgAcc) st -> case st of
                SeqStepBind (SomeClusterBinding {cbManifest = m, cbElemBytes = b, cbExpr = (ex :: RawExpr l a)}) ->
                  let sm = analyzeExprSummary dEnv ex
                   in (fAcc + esFlops sm, tAcc + esTranscFlops sm, max ebAcc b, oAcc + if m then 1 else 0, if Text.null tgAcc then scalarName (Proxy @a) else tgAcc)
                SeqStepScan (SomeSeqScan {ssManifest = m, ssElemBytes = b, ssStepExpr = (ex :: RawExpr l a)}) ->
                  let sm = analyzeExprSummary dEnv ex
                   in (fAcc + max 2.0 (esFlops sm), tAcc + esTranscFlops sm, max ebAcc b, oAcc + if m then 1 else 0, if Text.null tgAcc then scalarName (Proxy @a) else tgAcc)
                SeqStepScan (SomeSeqAssocScan {sasManifest = m, sasElemBytes = b, sasMonoid = ms}) ->
                  let accB = max b (monoidSpecAccBytes ms)
                   in (fAcc + max 2.0 (2.0 * fromIntegral (max 1 (accB `div` max 1 b))), tAcc, max ebAcc b, oAcc + if m then 1 else 0, tgAcc)
            )
            (0.0, 0.0, 8, 0, "")
            steps
        eTag' = if Text.null eTag then (if eb <= 4 then "f32" else "f64") else eTag
        serPeak = case hw of
          HWProfileCPU cp -> max 1.0e8 (cpuSingleCorePeakFlopsDouble cp)
          HWProfileGPU gp -> max 1.0e7 (hardwarePeakFlopsFor hw eTag' eb / fromIntegral (max 1 (gpuNumSMs gp * 64)))
        stepDepth = max 1.0 (min 4.0 (flPer / 2.0))
        compT = nD * max (serStep * stepDepth) (flPer / serPeak) + (nD * trPer) / max 1.0e6 (serPeak * 0.25)
        totBytes = nD * fromIntegral (eb * (1 + max 1 nOut))
        memT = totBytes / max 1.0e6 (effBandwidth hw False n (round (min 1.0e9 totBytes)))
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) (nD * flPer) totBytes

  ClusterAssocScan {casId = cid, casMonoid = mspec, casNumElems = nEl, casElemBytes = eb, casPreBindings = preBs, casPostBindings = postBs} ->
    let n = max 1 nEl
        nD = fromIntegral n :: Double
        accB = max eb (monoidSpecAccBytes mspec)
        (preFl, preTr, _, _, tgPre, _, _) = bindingsSummary dEnv preBs
        (postFl, postTr, _, _, tgPost, _, _) = bindingsSummary dEnv postBs
        eTag = if not (Text.null tgPre) then tgPre else if not (Text.null tgPost) then tgPost else (if eb <= 4 then "f32" else "f64")
        scanFl = max 2.0 (2.0 * fromIntegral (max 1 (accB `div` max 1 eb)))
        totFlPer = preFl + postFl + scanFl
        totTrPer = preTr + postTr
        isPar = usePar && n >= 1024
        (stdPeak, trPeak) = effComputePeaks hw isPar n eTag eb False False
        compT = nD * (max 0.0 (totFlPer - totTrPer) / stdPeak + totTrPer / trPeak)
        -- Hierarchical parallel scan: upsweep + downsweep + final output (~3.5x array traffic)
        totBytes = 3.5 * nD * fromIntegral accB
        memT = totBytes / max 1.0e6 (effBandwidth hw isPar n (round (min 1.0e9 totBytes)))
        barOh = if isPar then 2.0 * hardwareBarrierLatencySec hw else 0.0
     in ClusterEst cid compT memT barOh (smoothRoofline compT memT + barOh) (nD * totFlPer) totBytes

  ClusterScatter {cscId = cid, cscSrcElems = nSrc, cscPreBindings = preBs, cscScatters = scs} ->
    let n = max 1 nSrc
        nD = fromIntegral n :: Double
        (preFl, preTr, _, _, eTag0, eb0, _) = bindingsSummary dEnv preBs
        scFl =
          sum
            [ esFlops (analyzeExprSummary dEnv valE) + 4.0
              | SomeScatterOp {scValExpr = valE} <- scs
            ]
        eb = max 1 (if eb0 == 0 then 8 else eb0)
        eTag = if Text.null eTag0 then (if eb <= 4 then "f32" else "f64") else eTag0
        isPar = usePar && n >= 1024
        (stdPeak, trPeak) = effComputePeaks hw isPar n eTag eb False False
        compT = nD * (max 0.0 (preFl + scFl - preTr) / stdPeak + preTr / trPeak)
        -- Atomic read-modify-write scatter traffic (~3x penalty for contention/random access)
        totBytes = 3.0 * nD * fromIntegral (eb * max 1 (length scs))
        memT = totBytes / max 1.0e6 (effBandwidth hw isPar n (round (min 1.0e9 totBytes)))
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) (nD * (preFl + scFl)) totBytes

  ClusterContract {ccId = cid, ccSpec = (_ :: ContractSpec VoidS i a), ccTree = tree, ccOutElems = outEl, ccElemBytes = eb, ccLeafPrologues = prols, ccPostBindings = postBs, ccSparsePatches = patches} ->
    let eTag = scalarName (Proxy @a)
        nOut = max 1 outEl
        steps = collectBinarySteps tree
        evalStep (bm :: BinaryStepMeta) =
          let fl = bsFlops bm
              ioB = bsIoBytes bm
              outB = bsOutBytes bm
              stepOutEl = max 1 (round (outB / fromIntegral (max 1 eb)) :: Int)
              isPar = usePar && (fl >= 32768.0 || stepOutEl >= 256)
              (peak, _) = effComputePeaks hw isPar (max stepOutEl (round (sqrt (max 1.0 fl)) :: Int)) eTag eb True False
              -- Scale small contractions by parallel tile saturation
              satFactor = case hw of
                HWProfileCPU cp ->
                  let nCores = max 1 (cpuNumCores cp)
                   in if isPar && stepOutEl < nCores * 256
                        then max (1.0 / fromIntegral nCores) (fromIntegral stepOutEl / fromIntegral (nCores * 256))
                        else 1.0
                HWProfileGPU gp ->
                  let nSMs = max 1 (gpuNumSMs gp)
                   in if stepOutEl < nSMs * 1024
                        then max (1.0 / fromIntegral nSMs) (fromIntegral stepOutEl / fromIntegral (nSMs * 1024))
                        else 1.0
              cT = fl / max 1.0e7 (peak * satFactor)
              mT = ioB / max 1.0e6 (effBandwidth hw isPar stepOutEl (round (min 1.0e9 ioB)))
           in (cT, mT, fl, ioB)
        stepRes = map evalStep steps
        (postFlPer, postTrPer, _, _, _, _, _) = bindingsSummary dEnv postBs
        prolFl =
          sum
            [ let sm = analyzeExprSummary dEnv lpe
               in esFlops sm * fromIntegral (max 1 (sixEvalSize dEnv lpsh))
              | SomeLeafPrologue {lpShape = lpsh, lpExpr = lpe} <- IM.elems prols
            ]
        (stdP, trP) = effComputePeaks hw (usePar && nOut >= 1024) nOut eTag eb False False
        patchElems = fromIntegral (sum [max 1 (spParamElems p) | p <- patches]) :: Double
        patchFl = patchElems * 2.0
        patchB = 2.0 * patchElems * fromIntegral (max 1 eb)
        extraCompT = (fromIntegral nOut * max 0.0 (postFlPer - postTrPer) + prolFl + patchFl) / stdP + (fromIntegral nOut * postTrPer) / trP
        compT = sum [c | (c, _, _, _) <- stepRes] + extraCompT
        memT = sum [m | (_, m, _, _) <- stepRes]
        totFl = sum [f | (_, _, f, _) <- stepRes] + fromIntegral nOut * postFlPer + prolFl + patchFl
        totB = sum [b | (_, _, _, b) <- stepRes] + patchB
        barOh = fromIntegral (max 0 (length steps - 1)) * hardwareBarrierLatencySec hw
        totT = sum [smoothRoofline c m | (c, m, _, _) <- stepRes] + extraCompT + barOh
     in ClusterEst cid compT memT barOh totT totFl totB

  ClusterRunAccum {craId = cid, craNumElems = nEl, craElemBytes = eb, craProgram = AccumProgram stms} ->
    let n = max 1 nEl
        accFl = sum [estAccStmt dEnv s | s <- stms]
        eTag = if eb <= 4 then "f32" else "f64"
        isPar = usePar && n >= 1024
        (stdPeak, _) = effComputePeaks hw isPar n eTag eb False False
        compT = accFl / stdPeak
        totBytes = 2.0 * fromIntegral (n * max 1 eb)
        memT = totBytes / max 1.0e6 (effBandwidth hw isPar n (round (min 1.0e9 totBytes)))
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) accFl totBytes

  ClusterRunST {crstId = cid, crstElemProxy = (_ :: Proxy a), crstNumElems = nEl, crstElemBytes = eb, crstProgram = STProgram stms _, crstPostBindings = postBs} ->
    estimateSTCluster hw usePar dEnv cid (scalarName (Proxy @a)) (max 1 nEl) (max 1 eb) stms postBs

  ClusterRunSTMulti {crsmId = cid, crsmCall = STMultiCall _ stms _, crsmOutputs = outs} ->
    let totOutEl = max 1 (sum [cnt | (_, cnt, _) <- outs])
        eb = case outs of ((_, _, b) : _) -> max 1 b; [] -> 8
        eTag = if eb <= 4 then "f32" else "f64"
     in estimateSTCluster hw usePar dEnv cid eTag totOutEl eb stms ([] :: [SomeClusterBinding VoidS])

  ClusterKernelPrim {ckpId = cid, ckpCall = call, ckpOutputs = outs} ->
    let outBytes = sum [fromIntegral (max 1 cnt * max 1 b) | (_, cnt, b) <- outs]
        inBytes = hNodeArgsBytes dEnv (kcArgs call)
        totBytes = inBytes + outBytes
        totOutEl = max 1 (sum [cnt | (_, cnt, _) <- outs])
        eb = case outs of ((_, _, b) : _) -> max 1 b; [] -> 8
        eTag = if eb <= 4 then "f32" else "f64"
        isPar = usePar && totOutEl >= 256
        (stdPeak, _) = effComputePeaks hw isPar totOutEl eTag eb False False
        estFl = 16.0 * fromIntegral totOutEl
        compT = estFl / stdPeak
        memT = totBytes / max 1.0e6 (effBandwidth hw isPar totOutEl (round (min 1.0e9 totBytes)))
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) estFl totBytes

  ClusterIterate {citId = cid, citStepsShape = stepsSh, citStateShape = stSh, citElemBytes = eb, citStepPrePlan = mPreP, citStepLoopPlan = mLoopP} ->
    let nSteps = max 1 (sixEvalSize dEnv stepsSh)
        nStepsD = fromIntegral nSteps :: Double
        stElems = max 1 (sixEvalSize dEnv stSh)
        preEst = maybe emptyPlanRuntimeEstimate (estimateClusterPlanRuntime hw isExecGrid usePar dEnv) mPreP
        loopEst = maybe emptyPlanRuntimeEstimate (estimateClusterPlanRuntime hw isExecGrid usePar dEnv) mLoopP
        -- Inside a fused single-kernel loop, per-step overhead is a grid barrier
        -- plus state buffer ping-pong copy (not a full host kernel relaunch!).
        stepCopyB = 2.0 * fromIntegral (stElems * max 1 eb)
        stepCopyT = stepCopyB / max 1.0e6 (effBandwidth hw usePar stElems (round (min 1.0e9 stepCopyB)))
        stepBarT = if usePar then hardwareBarrierLatencySec hw else 5.0e-9
        -- Subtract redundant top-level launch latency from loopEst when fused inside ExecGrid
        perStepLaunchRefund =
          if isExecGrid
            then min (preOverheadSec loopEst) (hardwareLaunchLatencySec hw)
            else 0.0
        loopStepSec = max 0.0 (preTotalSec loopEst - perStepLaunchRefund) + stepBarT + stepCopyT
        loopStepOh = max 0.0 (preOverheadSec loopEst - perStepLaunchRefund) + stepBarT
        totComp = preComputeSec preEst + nStepsD * preComputeSec loopEst
        totMem = preMemorySec preEst + nStepsD * (preMemorySec loopEst + stepCopyT)
        totOh = preOverheadSec preEst + nStepsD * loopStepOh
        totSec = preTotalSec preEst + nStepsD * loopStepSec
        totFl = preTotalFlops preEst + nStepsD * preTotalFlops loopEst
        totB = preTotalMemBytes preEst + nStepsD * (preTotalMemBytes loopEst + stepCopyB)
     in ClusterEst cid totComp totMem totOh totSec totFl totB

estimateSTCluster ::
  forall stL bindL.
  HardwareProfile ->
  Bool ->
  DimEnv ->
  Int ->
  Text.Text ->
  Int ->
  Int ->
  [STStmt stL] ->
  [SomeClusterBinding bindL] ->
  ClusterEst
estimateSTCluster hw usePar dEnv cid eTag nEl eb stms postBs =
  let stc = analyzeSTProgramCost dEnv eb stms
      (postFlPer, postTrPer, _, _, _, _, _) = bindingsSummary dEnv postBs
      blisFl = stBlisFlops stc
      parStdFl = max 0.0 (stParFlops stc - stParTranscFlops stc) + fromIntegral nEl * max 0.0 (postFlPer - postTrPer)
      parTrFl = stParTranscFlops stc + fromIntegral nEl * postTrPer
      serStdFl = max 0.0 (stSerialFlops stc - stSerialTranscFlops stc)
      serTrFl = stSerialTranscFlops stc
      isPar = usePar && (blisFl > 0.0 || stParFlops stc > 0.0 || nEl >= 1024)
      (blisPeak0, _) = effComputePeaks hw isPar nEl eTag eb True False
      -- Blocked STContractUpdate (SYRK/GEMM) with many small sub-blocks incurs
      -- packing/dispatch overhead relative to a single large full-matrix GEMM.
      blisPeak = case hw of
        HWProfileCPU _ | stNumBarriers stc >= 4.0 -> max 1.0e7 (blisPeak0 * 0.35)
        _ -> blisPeak0
      (parPeak, parTrPeak) = effComputePeaks hw isPar nEl eTag eb False (stHasWhile stc)
      serPeak = case hw of
        HWProfileCPU cp ->
          let simdLanes = max 2 (cpuSimdBytes cp `div` max 1 eb)
           in max 1.0e8 (cpuSingleCorePeakFlopsDouble cp / fromIntegral simdLanes)
        HWProfileGPU gp -> max 1.0e7 (hardwarePeakFlopsFor hw eTag eb / fromIntegral (max 1 (gpuNumSMs gp * 32)))
      serStep = hardwareSerialStepSec hw
      parCompT = blisFl / blisPeak + parStdFl / parPeak + parTrFl / parTrPeak
      serCompT = max (stSerialSteps stc * serStep) (serStdFl / serPeak + serTrFl / max 1.0e6 (serPeak * 0.25))
      outB = fromIntegral (nEl * eb)
      totBytes = stMemBytes stc + outB
      wsBytes = max 64 (round (min 1.0e9 (totBytes / max 1.0 (1.0 + stNumBarriers stc))))
      memT = totBytes / max 1.0e6 (effBandwidth hw isPar nEl wsBytes)
      barOh = if usePar then stNumBarriers stc * hardwareBarrierLatencySec hw else 0.0
      totComp = parCompT + serCompT
      totFl = blisFl + parStdFl + parTrFl + serStdFl + serTrFl
   in ClusterEst cid totComp memT barOh (smoothRoofline totComp memT + barOh) totFl totBytes

collectBinarySteps :: ContractionTree -> [BinaryStepMeta]
collectBinarySteps (CLeaf _ _) = []
collectBinarySteps (CBinary m l r) = collectBinarySteps l <> collectBinarySteps r <> [m]

estAccStmt :: DimEnv -> AccumStmt n i a -> Double
estAccStmt dEnv = \case
  AccumWrite _ e -> max 2.0 (esFlops (analyzeExprSummary dEnv e))
  AccumParFor sh _ body ->
    fromIntegral (max 1 (sixEvalSize dEnv sh)) * sum (map (estAccStmt dEnv) body)
  AccumWhen c body ->
    esFlops (analyzeExprSummary dEnv c) + 0.5 * sum (map (estAccStmt dEnv) body)

hNodeArgsBytes :: DimEnv -> HNodeArgs n specs -> Double
hNodeArgsBytes _ HNNil = 0.0
hNodeArgsBytes dEnv (HNCons (n :: RawNode n sh b) rest) =
  fromIntegral (max 1 (sixEvalSize dEnv (rawNodeShape n)) * sizeOf (undefined :: b))
    + hNodeArgsBytes dEnv rest
