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
-- Shares its bandwidth\/compute Roofline formulas and 'ScalarKind' metadata
-- directly with "Janus.Tensor.Compile.ILP.Cost", its expression analysis with
-- "Janus.Tensor.Compile.DagWalk", its physical sizing with
-- "Janus.Tensor.Compile.Liveness", and its parallel-grid & wavefront
-- classifications with "Janus.Tensor.Compile.Cluster".
module Janus.Tensor.Compile.ILP.Estimate
  ( PlanRuntimeEstimate (..),
    emptyPlanRuntimeEstimate,
    estimateClusterPlanRuntime,
  )
where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Foreign.Storable (Storable (sizeOf))
import Janus.Backend.C.Hardware
  ( CPUProfile (..),
    GPUProfile (..),
    HardwareProfile (..),
    cpuSingleCorePeakFlopsDouble,
    hardwareBarrierLatencySec,
    hardwareLaunchLatencySec,
    hardwarePeakFlopsFor,
    hardwareSerialStepSec,
    hardwareTransposeBwRatio,
  )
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
    assignClusterWavesWith,
    clusterManifestOutputs,
    planNeedsParallelGrid,
  )
import Janus.Tensor.Compile.DagWalk
  ( ExprSummary (..),
    STCostSummary (..),
    analyzeExprSummary,
    analyzeSTProgramCost,
  )
import Janus.Tensor.Compile.ILP.Cost
  ( ScalarKind (..),
    effBandwidth,
    effComputePeaks,
    evalSIxSafe,
    pickDominantScalarKind,
    scalarKindBytes,
    scalarKindIsBool,
    scalarKindOf,
    scalarKindTag,
    smoothRoofline,
  )
import Janus.Tensor.Compile.Liveness (BufferSlot (..), physElemsOf)
import Janus.Tensor.Compile.Verified (resolveDigestKey)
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
    HNodeArgs (..),
    KernelCall (..),
    RawExpr (..),
    RawNode (..),
    STMultiCall (..),
    STProgram (..),
    STStmt,
    monoidSpecAccBytes,
    rawNodeShape,
  )
import Janus.Tensor.Index (DimEnv)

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

-- | Build a canonical lookup table of known buffer byte sizes for all
-- materialized tensors in a 'ClusterPlan' (so scalar/1D-bias reads inside a
-- 2D loop are charged at most their actual producer size).
planKnownBufBytes :: ClusterPlan -> Map.Map Digest Double
planKnownBufBytes plan =
  let aliases = cpAliases plan
      resolveA = resolveDigestKey aliases
      fromClusters =
        Map.fromList
          [ (resolveA d, physBytesForDigest plan d nEl eb)
            | cl <- cpClusters plan,
              (d, nEl, eb) <- clusterManifestOutputs cl
          ]
      fromSlots =
        Map.fromList
          [ (resolveA d, fromIntegral (max 1 (bsNumElems sl) * max 1 (bsElemBytes sl)))
            | (d, sl) <- Map.toList (cpSlots plan)
          ]
   in Map.union fromClusters fromSlots

-- | Number of distinct populated wavefront layers in a 'ClusterPlan',
-- preferring the authoritative 'cpClusterWaves' map when populated.
planWaveCount :: ClusterPlan -> Int
planWaveCount plan
  | null (cpClusters plan) = 0
  | IM.size (cpClusterWaves plan) == length (cpClusters plan) =
      IS.size (IS.fromList (IM.elems (cpClusterWaves plan)))
  | otherwise =
      let waved = assignClusterWavesWith (cpAliases plan) (cpLayouts plan) (cpLayoutDims plan) (cpClusters plan)
       in IS.size (IS.fromList (map fst waved))

-- | Launch latency charged for a single cooperative grid execution.
gridLaunchLatencySec :: HardwareProfile -> Bool -> [FusedCluster] -> Double
gridLaunchLatencySec hw usePar clusters =
  if usePar && planNeedsParallelGrid clusters
    then hardwareLaunchLatencySec hw
    else case hw of
      HWProfileCPU _ -> 5.0e-9
      HWProfileGPU _ -> hardwareLaunchLatencySec hw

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
      knownBufs = planKnownBufBytes plan
      perCl = map (estimateOneCluster hw isExecGrid usePar dEnv plan knownBufs) clusters
      sumComp = sum [cComp c | c <- perCl]
      sumMem = sum [cMem c | c <- perCl]
      sumBody = sum [cTotal c | c <- perCl]
      sumFlops = sum [cFlops c | c <- perCl]
      sumBytes = sum [cBytes c | c <- perCl]
      nWaves = planWaveCount plan
      isGpu = case hw of HWProfileGPU _ -> True; HWProfileCPU _ -> False
      isParGrid = usePar && (isGpu || planNeedsParallelGrid clusters)
      nBarriers = if isExecGrid && isParGrid then max 0 (nWaves - 1) else 0
      launchLat =
        if isExecGrid
          then gridLaunchLatencySec hw usePar clusters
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

-- | Aggregated compute, access, and dominant scalar summary over a sequence
-- of cluster bindings.
data BindingsSummary = BindingsSummary
  { bdsFlops :: !Double,
    bdsTranscFlops :: !Double,
    bdsHasWhile :: !Bool,
    bdsHasReduce :: !Bool,
    bdsScalarKind :: !(Maybe ScalarKind),
    bdsExtReads :: !(Map.Map Digest Int),
    bdsHasSwap :: !Bool
  }

emptyBindingsSummary :: BindingsSummary
emptyBindingsSummary =
  BindingsSummary
    { bdsFlops = 0.0,
      bdsTranscFlops = 0.0,
      bdsHasWhile = False,
      bdsHasReduce = False,
      bdsScalarKind = Nothing,
      bdsExtReads = Map.empty,
      bdsHasSwap = False
    }

defaultNumericKind :: Int -> ScalarKind
defaultNumericKind eb = if eb <= 4 then SKFloat32 else SKFloat64

numericScalarKind :: Maybe ScalarKind -> Int -> ScalarKind
numericScalarKind mSk fallbackEb =
  case mSk of
    Just sk | not (scalarKindIsBool sk) -> sk
    _ -> defaultNumericKind fallbackEb

--------------------------------------------------------------------------------
-- Per-Cluster Roofline Estimation
--------------------------------------------------------------------------------

physBytesForDigest :: ClusterPlan -> Digest -> Int -> Int -> Double
physBytesForDigest plan rawD logicalElems eb =
  let pEl = physElemsOf (cpAliases plan) (cpLayouts plan) (cpLayoutDims plan) rawD logicalElems
   in fromIntegral (max 1 pEl * max 1 eb)

-- | Estimate total bytes read across all distinct external buffers referenced
-- in @extReads@, capping each known intermediate buffer by its physical size
-- so broadcasted scalars or 1D biases are not charged @N * eb@.
readBytesForExtReads ::
  ClusterPlan ->
  Map.Map Digest Double ->
  Map.Map Digest Int ->
  Double ->
  Int ->
  Double
readBytesForExtReads plan knownBufs extReads readElems eb =
  let aliases = cpAliases plan
      canonDigs = Map.fromListWith (+) [(resolveDigestKey aliases d, cnt) | (d, cnt) <- Map.toList extReads]
      defaultBytes = readElems * fromIntegral (max 1 eb)
   in sum
        [ maybe defaultBytes (min defaultBytes) (Map.lookup cd knownBufs)
          | cd <- Map.keys canonDigs
        ]

-- | Aggregate FLOPs, transcendental FLOPs, control-flow flags, dominant
-- 'ScalarKind', external buffer reads, and transpose-swap presence across a
-- cluster's bindings via single-pass 'DagWalk.analyzeExprSummary'.
summarizeBindings :: DimEnv -> [SomeClusterBinding l] -> BindingsSummary
summarizeBindings dEnv = foldl' go emptyBindingsSummary
  where
    go acc (SomeClusterBinding {cbExpr = (ex :: RawExpr l a)}) =
      let sm = analyzeExprSummary dEnv ex
          curSk = scalarKindOf (Proxy @a)
          sk' = case bdsScalarKind acc of
            Nothing -> Just curSk
            Just prev -> Just (pickDominantScalarKind prev curSk)
       in BindingsSummary
            { bdsFlops = bdsFlops acc + esFlops sm,
              bdsTranscFlops = bdsTranscFlops acc + esTranscFlops sm,
              bdsHasWhile = bdsHasWhile acc || esHasWhile sm,
              bdsHasReduce = bdsHasReduce acc || esHasReduce sm,
              bdsScalarKind = sk',
              bdsExtReads = Map.unionWith (+) (bdsExtReads acc) (esExtReads sm),
              bdsHasSwap = bdsHasSwap acc || esHasSwap sm
            }

estimateOneCluster ::
  HardwareProfile ->
  Bool ->
  Bool ->
  DimEnv ->
  ClusterPlan ->
  Map.Map Digest Double ->
  FusedCluster ->
  ClusterEst
estimateOneCluster hw isExecGrid usePar dEnv plan knownBufs = \case
  ClusterFor {cfId = cid, cfNumElems = nEl, cfBindings = bs, cfSparsePatches = patches} ->
    let sm = summarizeBindings dEnv bs
        sk = numericScalarKind (bdsScalarKind sm) 8
        eb = scalarKindBytes sk
        n = max 1 nEl
        nD = fromIntegral n :: Double
        effParN =
          if bdsHasReduce sm
            then max n (round (min 1.0e9 (max 1.0 (nD * max 1.0 (bdsFlops sm / 3.0)))))
            else n
        isPar = usePar && (effParN >= 1024 || (effParN >= 64 && (bdsTranscFlops sm > 0.0 || bdsHasWhile sm || bdsFlops sm >= 32.0)))
        (stdPeak, trPeak) = effComputePeaks hw isPar effParN sk False (bdsHasWhile sm)
        patchElems = fromIntegral (sum [max 1 (spParamElems p) | p <- patches]) :: Double
        stdFl = max 0.0 (bdsFlops sm - bdsTranscFlops sm) * nD + patchElems * 2.0
        trFl = bdsTranscFlops sm * nD
        compT = stdFl / stdPeak + trFl / trPeak
        readElems = if bdsHasReduce sm then fromIntegral effParN else nD
        readB = readBytesForExtReads plan knownBufs (bdsExtReads sm) readElems eb
        writeB =
          sum
            [ physBytesForDigest plan (cbDigest b) (cbNumElems b) (cbElemBytes b)
              | b <- bs,
                cbManifest b
            ]
        patchB = 2.0 * patchElems * fromIntegral eb
        totBytes = readB + writeB + patchB
        baseBw = effBandwidth hw isPar effParN (round (min 1.0e9 totBytes))
        effBw = if bdsHasSwap sm then baseBw * hardwareTransposeBwRatio hw else baseBw
        memT = totBytes / max 1.0e6 effBw
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) (stdFl + trFl) totBytes

  ClusterRowLocal {crlId = cid, crlOuterDim = oDim, crlInnerDim = iDim, crlGlobalOuts = gOuts, crlSteps = steps} ->
    let n = max 1 (oDim * iDim)
        nD = fromIntegral n :: Double
        sm = summarizeBindings dEnv (concatMap rlsBindings steps)
        sk = numericScalarKind (bdsScalarKind sm) 8
        eb = scalarKindBytes sk
        isPar = usePar && n >= 1024
        (stdPeak, trPeak) = effComputePeaks hw isPar n sk False (bdsHasWhile sm)
        stdFl = max 0.0 (bdsFlops sm - bdsTranscFlops sm) * nD
        trFl = bdsTranscFlops sm * nD
        compT = stdFl / stdPeak + trFl / trPeak
        readB = readBytesForExtReads plan knownBufs (bdsExtReads sm) nD eb
        writeB = sum [physBytesForDigest plan d cnt b | (d, (cnt, b)) <- Map.toList gOuts]
        totBytes = readB + writeB
        baseBw = effBandwidth hw isPar n (round (min 1.0e9 totBytes))
        effBw = if bdsHasSwap sm then baseBw * hardwareTransposeBwRatio hw else baseBw
        memT = totBytes / max 1.0e6 effBw
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) (stdFl + trFl) totBytes

  ClusterScanSeq {cssId = cid, cssNumElems = nEl, cssSteps = steps} ->
    let n = max 1 nEl
        nD = fromIntegral n :: Double
        serStep = hardwareSerialStepSec hw
        addSk mPrev curSk = Just (maybe curSk (`pickDominantScalarKind` curSk) mPrev)
        (flPer, trPer, nOut, mSk) =
          foldl'
            ( \(fAcc, tAcc, oAcc, skAcc) st -> case st of
                SeqStepBind (SomeClusterBinding {cbManifest = m, cbExpr = (ex :: RawExpr l a)}) ->
                  let sm = analyzeExprSummary dEnv ex
                   in (fAcc + esFlops sm, tAcc + esTranscFlops sm, oAcc + if m then 1 else 0, addSk skAcc (scalarKindOf (Proxy @a)))
                SeqStepScan (SomeSeqScan {ssManifest = m, ssStepExpr = (ex :: RawExpr l a)}) ->
                  let sm = analyzeExprSummary dEnv ex
                   in (fAcc + max 2.0 (esFlops sm), tAcc + esTranscFlops sm, oAcc + if m then 1 else 0, addSk skAcc (scalarKindOf (Proxy @a)))
                SeqStepScan (SomeSeqAssocScan {sasManifest = m, sasElemBytes = b, sasMonoid = ms}) ->
                  let accB = max b (monoidSpecAccBytes ms)
                   in (fAcc + max 2.0 (2.0 * fromIntegral (max 1 (accB `div` max 1 b))), tAcc, oAcc + if m then 1 else 0, addSk skAcc (defaultNumericKind b))
            )
            (0.0, 0.0, 0 :: Int, Nothing)
            steps
        sk = numericScalarKind mSk 8
        eb = scalarKindBytes sk
        serPeak = case hw of
          HWProfileCPU cp -> max 1.0e8 (cpuSingleCorePeakFlopsDouble cp)
          HWProfileGPU gp -> max 1.0e7 (hardwarePeakFlopsFor hw (scalarKindTag sk) eb / fromIntegral (max 1 (gpuNumSMs gp * 64)))
        stdFlPer = max 0.0 (flPer - trPer)
        stepDepth = max 1.0 (min 4.0 (flPer / 2.0))
        compT = nD * max (serStep * stepDepth) (stdFlPer / serPeak) + (nD * trPer) / max 1.0e6 (serPeak * 0.25)
        totBytes = nD * fromIntegral (eb * (1 + max 1 nOut))
        memT = totBytes / max 1.0e6 (effBandwidth hw False n (round (min 1.0e9 totBytes)))
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) (nD * flPer) totBytes

  ClusterAssocScan {casId = cid, casMonoid = mspec, casNumElems = nEl, casElemBytes = eb, casPreBindings = preBs, casPostBindings = postBs} ->
    let n = max 1 nEl
        nD = fromIntegral n :: Double
        accB = max eb (monoidSpecAccBytes mspec)
        preSm = summarizeBindings dEnv preBs
        postSm = summarizeBindings dEnv postBs
        mSk = case (bdsScalarKind preSm, bdsScalarKind postSm) of
          (Just a, Just b) -> Just (pickDominantScalarKind a b)
          (Just a, Nothing) -> Just a
          (Nothing, Just b) -> Just b
          (Nothing, Nothing) -> Nothing
        sk = numericScalarKind mSk eb
        scanFl = max 2.0 (2.0 * fromIntegral (max 1 (accB `div` max 1 eb)))
        totFlPer = bdsFlops preSm + bdsFlops postSm + scanFl
        totTrPer = bdsTranscFlops preSm + bdsTranscFlops postSm
        isPar = usePar && n >= 1024
        (stdPeak, trPeak) = effComputePeaks hw isPar n sk False False
        compT = nD * (max 0.0 (totFlPer - totTrPer) / stdPeak + totTrPer / trPeak)
        totBytes = 3.5 * nD * fromIntegral accB
        memT = totBytes / max 1.0e6 (effBandwidth hw isPar n (round (min 1.0e9 totBytes)))
        barOh = if isPar then 2.0 * hardwareBarrierLatencySec hw else 0.0
     in ClusterEst cid compT memT barOh (smoothRoofline compT memT + barOh) (nD * totFlPer) totBytes

  ClusterScatter {cscId = cid, cscSrcElems = nSrc, cscPreBindings = preBs, cscScatters = scs} ->
    let n = max 1 nSrc
        nD = fromIntegral n :: Double
        preSm = summarizeBindings dEnv preBs
        scFl =
          sum
            [ esFlops (analyzeExprSummary dEnv valE) + 4.0
              | SomeScatterOp {scValExpr = valE} <- scs
            ]
        sk = numericScalarKind (bdsScalarKind preSm) 8
        eb = scalarKindBytes sk
        isPar = usePar && n >= 1024
        (stdPeak, trPeak) = effComputePeaks hw isPar n sk False False
        compT = nD * (max 0.0 (bdsFlops preSm + scFl - bdsTranscFlops preSm) / stdPeak + bdsTranscFlops preSm / trPeak)
        totBytes = 3.0 * nD * fromIntegral (eb * max 1 (length scs))
        memT = totBytes / max 1.0e6 (effBandwidth hw isPar n (round (min 1.0e9 totBytes)))
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) (nD * (bdsFlops preSm + scFl)) totBytes

  ClusterContract {ccId = cid, ccSpec = (_ :: ContractSpec VoidS i a), ccTree = tree, ccOutElems = outEl, ccElemBytes = eb, ccLeafPrologues = prols, ccPostBindings = postBs, ccSparsePatches = patches} ->
    let sk = scalarKindOf (Proxy @a)
        nOut = max 1 outEl
        steps = collectBinarySteps tree
        evalStep (bm :: BinaryStepMeta) =
          let fl = bsFlops bm
              ioB = bsIoBytes bm
              outB = bsOutBytes bm
              stepOutEl = max 1 (round (outB / fromIntegral (max 1 eb)) :: Int)
              isPar = usePar && (fl >= 32768.0 || stepOutEl >= 256)
              (peak, _) = effComputePeaks hw isPar (max stepOutEl (round (sqrt (max 1.0 fl)) :: Int)) sk True False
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
        postSm = summarizeBindings dEnv postBs
        prolRes =
          [ let sm = analyzeExprSummary dEnv lpe
                pEl = max 1 (evalSIxSafe 64 dEnv lpsh)
             in (esFlops sm * fromIntegral pEl, esTranscFlops sm * fromIntegral pEl, readBytesForExtReads plan knownBufs (esExtReads sm) (fromIntegral pEl) eb)
            | SomeLeafPrologue {lpShape = lpsh, lpExpr = lpe} <- IM.elems prols
          ]
        prolFl = sum [f | (f, _, _) <- prolRes]
        prolTr = sum [t | (_, t, _) <- prolRes]
        prolB = sum [b | (_, _, b) <- prolRes]
        isParPost = usePar && nOut >= 1024
        (stdP, trP) = effComputePeaks hw isParPost nOut sk False False
        patchElems = fromIntegral (sum [max 1 (spParamElems p) | p <- patches]) :: Double
        patchFl = patchElems * 2.0
        patchB = 2.0 * patchElems * fromIntegral (max 1 eb)
        postReadB = readBytesForExtReads plan knownBufs (bdsExtReads postSm) (fromIntegral nOut) eb
        postWriteB = sum [physBytesForDigest plan (cbDigest b) (cbNumElems b) (cbElemBytes b) | b <- postBs, cbManifest b]
        extraBytes = patchB + postReadB + postWriteB + prolB
        extraMemT =
          if extraBytes <= 0.0
            then 0.0
            else extraBytes / max 1.0e6 (effBandwidth hw isParPost nOut (round (min 1.0e9 extraBytes)))
        extraCompT =
          (fromIntegral nOut * max 0.0 (bdsFlops postSm - bdsTranscFlops postSm) + max 0.0 (prolFl - prolTr) + patchFl) / stdP
            + (fromIntegral nOut * bdsTranscFlops postSm + prolTr) / trP
        compT = sum [c | (c, _, _, _) <- stepRes] + extraCompT
        memT = sum [m | (_, m, _, _) <- stepRes] + extraMemT
        totFl = sum [f | (_, _, f, _) <- stepRes] + fromIntegral nOut * bdsFlops postSm + prolFl + patchFl
        totB = sum [b | (_, _, _, b) <- stepRes] + extraBytes
        barOh = if usePar then fromIntegral (max 0 (length steps - 1)) * hardwareBarrierLatencySec hw else 0.0
        totT = sum [smoothRoofline c m | (c, m, _, _) <- stepRes] + smoothRoofline extraCompT extraMemT + barOh
     in ClusterEst cid compT memT barOh totT totFl totB

  ClusterRunAccum {craId = cid, craNumElems = nEl, craElemBytes = eb, craProgram = AccumProgram stms} ->
    let n = max 1 nEl
        accFl = sum [estAccStmt dEnv s | s <- stms]
        sk = defaultNumericKind eb
        isPar = usePar && n >= 1024
        (stdPeak, _) = effComputePeaks hw isPar n sk False False
        compT = accFl / stdPeak
        totBytes = 2.0 * fromIntegral (n * max 1 eb)
        memT = totBytes / max 1.0e6 (effBandwidth hw isPar n (round (min 1.0e9 totBytes)))
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) accFl totBytes

  ClusterRunST {crstId = cid, crstElemProxy = (_ :: Proxy a), crstNumElems = nEl, crstProgram = STProgram stms _, crstPostBindings = postBs} ->
    estimateSTCluster hw usePar dEnv cid (scalarKindOf (Proxy @a)) (max 1 nEl) stms postBs

  ClusterRunSTMulti {crsmId = cid, crsmCall = STMultiCall _ stms _, crsmOutputs = outs} ->
    let totOutEl = max 1 (sum [cnt | (_, cnt, _) <- outs])
        eb = case outs of ((_, _, b) : _) -> max 1 b; [] -> 8
     in estimateSTCluster hw usePar dEnv cid (defaultNumericKind eb) totOutEl stms ([] :: [SomeClusterBinding VoidS])

  ClusterKernelPrim {ckpId = cid, ckpCall = call, ckpOutputs = outs} ->
    let outBytes = sum [fromIntegral (max 1 cnt * max 1 b) | (_, cnt, b) <- outs]
        inBytes = hNodeArgsBytes dEnv (kcArgs call)
        totBytes = inBytes + outBytes
        totOutEl = max 1 (sum [cnt | (_, cnt, _) <- outs])
        eb = case outs of ((_, _, b) : _) -> max 1 b; [] -> 8
        sk = defaultNumericKind eb
        isPar = usePar && totOutEl >= 256
        (stdPeak, _) = effComputePeaks hw isPar totOutEl sk False False
        estFl = 16.0 * fromIntegral totOutEl
        compT = estFl / stdPeak
        memT = totBytes / max 1.0e6 (effBandwidth hw isPar totOutEl (round (min 1.0e9 totBytes)))
     in ClusterEst cid compT memT 0.0 (smoothRoofline compT memT) estFl totBytes

  ClusterIterate {citId = cid, citStepsShape = stepsSh, citStateShape = stSh, citElemBytes = eb, citStepPrePlan = mPreP, citStepLoopPlan = mLoopP} ->
    let nSteps = max 1 (evalSIxSafe 64 dEnv stepsSh)
        nStepsD = fromIntegral nSteps :: Double
        stElems = max 1 (evalSIxSafe 64 dEnv stSh)
        preEst = maybe emptyPlanRuntimeEstimate (estimateClusterPlanRuntime hw isExecGrid usePar dEnv) mPreP
        loopEst = maybe emptyPlanRuntimeEstimate (estimateClusterPlanRuntime hw isExecGrid usePar dEnv) mLoopP
        stepCopyB = 2.0 * fromIntegral (stElems * max 1 eb)
        stepCopyT = stepCopyB / max 1.0e6 (effBandwidth hw usePar stElems (round (min 1.0e9 stepCopyB)))
        stepBarT = if usePar then hardwareBarrierLatencySec hw else 5.0e-9
        loopLaunch = maybe 0.0 (gridLaunchLatencySec hw usePar . cpClusters) mLoopP
        perStepLaunchRefund =
          if isExecGrid
            then min (preOverheadSec loopEst) loopLaunch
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
  ScalarKind ->
  Int ->
  [STStmt stL] ->
  [SomeClusterBinding bindL] ->
  ClusterEst
estimateSTCluster hw usePar dEnv cid sk nEl stms postBs =
  let eb = scalarKindBytes sk
      stc = analyzeSTProgramCost dEnv eb stms
      postSm = summarizeBindings dEnv postBs
      blisFl = stBlisFlops stc
      parStdFl = max 0.0 (stParFlops stc - stParTranscFlops stc) + fromIntegral nEl * max 0.0 (bdsFlops postSm - bdsTranscFlops postSm)
      parTrFl = stParTranscFlops stc + fromIntegral nEl * bdsTranscFlops postSm
      serStdFl = max 0.0 (stSerialFlops stc - stSerialTranscFlops stc)
      serTrFl = stSerialTranscFlops stc
      isPar = usePar && (blisFl > 0.0 || stParFlops stc > 0.0 || nEl >= 1024)
      (blisPeak0, _) = effComputePeaks hw isPar nEl sk True False
      blisPeak = case hw of
        HWProfileCPU _ | stNumBarriers stc >= 4.0 -> max 1.0e7 (blisPeak0 * 0.35)
        _ -> blisPeak0
      (parPeak, parTrPeak) = effComputePeaks hw isPar nEl sk False (stHasWhile stc)
      serPeak = case hw of
        HWProfileCPU cp ->
          let nCores = max 1 (cpuNumCores cp)
              simdLanes = max 1 (cpuSimdBytes cp `div` max 1 eb)
              precPeak = hardwarePeakFlopsFor hw (scalarKindTag sk) eb
           in max 1.0e8 (precPeak / fromIntegral (nCores * simdLanes))
        HWProfileGPU gp -> max 1.0e7 (hardwarePeakFlopsFor hw (scalarKindTag sk) eb / fromIntegral (max 1 (gpuNumSMs gp * 32)))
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
    fromIntegral (max 1 (evalSIxSafe 64 dEnv sh)) * sum (map (estAccStmt dEnv) body)
  AccumWhen c body ->
    esFlops (analyzeExprSummary dEnv c) + 0.5 * sum (map (estAccStmt dEnv) body)

hNodeArgsBytes :: DimEnv -> HNodeArgs n specs -> Double
hNodeArgsBytes _ HNNil = 0.0
hNodeArgsBytes dEnv (HNCons (n :: RawNode n sh b) rest) =
  fromIntegral (max 1 (evalSIxSafe 64 dEnv (rawNodeShape n)) * sizeOf (undefined :: b))
    + hNodeArgsBytes dEnv rest
