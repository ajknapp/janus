{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | High-performance pure-Janus CPU microkernels powering "Janus.Tensor.Lower.CPU":
--
-- * **BLIS 5-Loop GEMM\/Contraction Engine** ('lowerBLISContractSIMD',
--   'lowerBLISContractGeneric'): @JC -> PC -> IC -> JR -> IR@ cache blocking
--   with contiguous 64-byte-aligned @packA@ \/ @packB@ panels (evaluating fused
--   leaf prologues in \(O(MK + KN)\) instead of \(O(MNK)\)), explicit AVX2\/SSE2
--   @MR × NR@ register-resident FMA microkernels ('ExpSIMDFloat', 'CmdSIMDMem'),
--   software prefetching ('prefetchRead'), loop unrolling ('rangeHintM'), and
--   Argobots parallel dispatch ('parallelForRangeSIMDM').
-- * **L1-Tiled 2D Transpose** ('lowerTiledTransposeCPU'): cache-blocked
--   @T × T@ transpose avoiding cache-line thrashing on large matrices.
-- * **Work-Efficient 2-Pass Parallel Associative Scan**
--   ('lowerTwoPassAssocScanCPU'): \(O(N)\) work (2 passes + tiny \(P \le 64\)
--   block-prefix pass) over any open-world (possibly non-commutative)
--   'TensorMonoid'.
module Janus.Tensor.Lower.CPU.BLIS
  ( -- * BLIS 5-Loop Contraction Microkernels
    lowerBLISContractSIMD,
    lowerBLISContractGeneric,

    -- * L1-Tiled 2D Transpose
    lowerTiledTransposeCPU,

    -- * Work-Efficient O(N) Parallel Associative Scan
    lowerTwoPassAssocScanCPU,

    -- * Helper Stride Computation
    computeAxisStrides,
    withPanelBuffer,
  )
where

import Control.Monad (forM_, when)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import Data.Proxy (Proxy (..))
import Data.Typeable ((:~:) (Refl), eqT)
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat, Nat, natVal)
import Janus.Command.Cond (CmdCond (..))
import Janus.Command.Memory
  ( CmdDynamicAligned (..),
    CmdMem (..),
    CmdPrefetch (..),
    CmdStackArray (..),
    CmdStorable (..),
    ExpPtr (..),
  )
import Janus.Command.Parallel (CmdParWorker, CmdParallel (..))
import Janus.Command.Parallel.SIMD (CmdParSIMD (..), CmdParSIMDWorker)
import Janus.Command.Range (CmdRange (..), LoopHint (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (CmdJanus, withJanusType)
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Expression.SIMD
  ( CmdSIMDMem (..),
    ExpSIMD (..),
    ExpSIMDArith (..),
    ExpSIMDFloat (..),
    ExpSIMDVec (..),
    SIMDShape,
  )
import Janus.Fix (LocalArgs (..))
import Janus.Tensor.Algebra
  ( StandardSR,
    TensorMonoid (..),
    TensorScalar,
    TensorSemiring (..),
  )
import Janus.Tensor.Compile.LoopSchedule (CPUMicroSchedule (..))
import Janus.Tensor.Contract.Hypergraph (BinaryStepMeta (..), IndexId)
import Janus.Typed (JanusTyped)

--------------------------------------------------------------------------------
-- 1. Common Helpers
--------------------------------------------------------------------------------

-- | Compute row-major strides for an ordered list of axis labels.
computeAxisStrides :: IM.IntMap Int -> [IndexId] -> IM.IntMap Int
computeAxisStrides verts labels =
  let revDims = reverse [(v, IM.findWithDefault 1 v verts) | v <- labels]
      go _ [] = []
      go stride ((v, d) : rest) = (v, stride) : go (stride * d) rest
   in IM.fromListWith (+) (go 1 revDims)

-- | Allocate a 64-byte-aligned panel buffer: uses stack storage via
-- 'withStackBytes' when @<= 4096@ bytes (safe inside Argobots ULTs), and
-- 'alignedMalloc'\/'free' for larger cache panels.
withPanelBuffer ::
  forall a m e r.
  (CmdJanus m e, CmdStackArray m e, Storable a, TensorScalar a) =>
  Int ->
  (e (Ptr a) -> m r) ->
  m r
withPanelBuffer nElems k =
  withJanusType @a @e $ do
    let nBytes = max 64 (nElems * sizeOf (undefined :: a))
    if nBytes <= 4096
      then withStackBytes nBytes $ \raw ->
        k (fromVoidPtr (toVoidPtr raw))
      else do
        raw <- alignedMalloc (fromIntegral nBytes) 64
        res <- k (fromVoidPtr raw)
        free raw
        pure res

-- | Decompose a flattened composite coordinate into source linear offset
-- given axis dimensions and strides. When there is a single axis (the 99%
-- GEMM / batched-GEMM case), emits a single strength-reduced multiply with
-- zero integer divisions!
linearizeComposite ::
  forall e.
  (ExpIntegral e Int64, Num (e Int64)) =>
  IM.IntMap Int ->
  [IndexId] ->
  IM.IntMap Int ->
  e Int64 ->
  e Int64
linearizeComposite _ [] _ _ = 0
linearizeComposite _ [ax] srcStrides idx =
  idx * fromIntegral (IM.findWithDefault 0 ax srcStrides)
linearizeComposite verts axes srcStrides flatIdx =
  let compStrides = computeAxisStrides verts axes
   in foldr
        ( \v acc ->
            let d = IM.findWithDefault 1 v verts
                cS = fromIntegral (IM.findWithDefault 1 v compStrides) :: e Int64
                rS = fromIntegral (IM.findWithDefault 0 v srcStrides) :: e Int64
             in acc + ((flatIdx `quotient` cS) `remainder` fromIntegral d) * rS
        )
        0
        axes

--------------------------------------------------------------------------------
-- 2. Explicit SIMD Register-Resident MR × (2*V) BLIS Microkernel
--------------------------------------------------------------------------------

-- | Pure-Janus SIMD @MR × (2*V)@ BLIS microkernel for 'StandardSR' on
-- 'Float' (AVX2 @V=8@ / SSE2 @V=4@) and 'Double' (AVX2 @V=4@ / SSE2 @V=2@).
--
-- Keeps all @2 * MR@ vector accumulators in hardware YMM\/XMM registers across
-- the entire @kc@ inner loop with K-unrolling and L1 prefetching, then stores
-- (or accumulates when @accC == True@) back to @C@.
blisSimdMicroKernel ::
  forall v a m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v a,
    KnownNat v,
    TensorScalar a,
    Num (e a),
    JanusTyped e (SIMDVector e v a),
    ExpSIMDVec e v a,
    ExpSIMDArith e v a,
    ExpSIMDFloat e v a,
    CmdSIMDMem m e v a
  ) =>
  Proxy v ->
  Int -> -- mr (compile-time unrolled rows, e.g. 4 or 6)
  Int -> -- unrollK
  Int -> -- prefetchDist (elements ahead; 0 disables)
  e Int64 -> -- kc (actual K panel length)
  e Int64 -> -- actualM (<= mr)
  e Int64 -> -- actualN (<= 2*v)
  e (Ptr a) -> -- packA: layout [k * mr + r], contiguous
  e (Ptr a) -> -- packB: layout [k * nr + c], contiguous (nr = 2*v)
  e (Ptr a) -> -- cTilePtr: pointer to C[i0, j0]
  e Int64 -> -- ldc: row stride of C in elements
  Bool -> -- accumulate into existing C (True when pc > 0)
  m ()
blisSimdMicroKernel pV mr unrollK prefDist kc actualM actualN packA packB cTilePtr ldc accumC =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let vInt = fromIntegral (natVal pV) :: Int
            nr = 2 * vInt
            vE = fromIntegral vInt :: e Int64
            nrE = fromIntegral nr :: e Int64
            mrE = fromIntegral mr :: e Int64
            isFullTile = (actualM `eq` mrE) `land` (actualN `eq` nrE)
        -- Allocate 2 * MR vector accumulator registers
        accRefs <-
          sequence
            [ do
                r0 <- newRef (vzero @e @v @a)
                r1 <- newRef (vzero @e @v @a)
                pure (r0, r1)
              | _ <- [0 .. mr - 1]
            ]
        -- K-loop: 100% in-register FMA with optional L1 prefetch & unroll hint
        let kHint = LoopHint {lhUnroll = if unrollK > 1 then Just unrollK else Nothing, lhIvdep = True, lhStep = 1}
        rangeHintM kHint 0 kc $ \k -> do
          let aBase = k * mrE
              bBase = k * nrE
          when (prefDist > 0) $ do
            let pOff = fromIntegral prefDist :: e Int64
            prefetchRead 3 (ptrIndex packA (aBase + pOff * mrE))
            prefetchRead 3 (ptrIndex packB (bBase + pOff * nrE))
          b0 <- vload @m @e @v @a (ptrIndex packB bBase)
          b1 <- vload @m @e @v @a (ptrIndex packB (bBase + vE))
          forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (r0, r1)) -> do
            aScalar <- peekElemOff packA (aBase + fromIntegral rIdx)
            let aVec = vsplat @e @v @a aScalar
            c0 <- readRef r0
            c1 <- readRef r1
            writeRef r0 (vfma aVec b0 c0)
            writeRef r1 (vfma aVec b1 c1)

        -- Writeback: fast contiguous SIMD store on interior tiles, exact scalar
        -- masked writeback on boundary tiles (handles arbitrary non-multiple M, N).
        ifThenElseM_
          isFullTile
          ( forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (r0, r1)) -> do
              let rowPtr = ptrIndex cTilePtr (fromIntegral rIdx * ldc)
              v0 <- readRef r0
              v1 <- readRef r1
              if accumC
                then do
                  old0 <- vload @m @e @v @a rowPtr
                  old1 <- vload @m @e @v @a (ptrIndex rowPtr vE)
                  vstore @m @e @v @a rowPtr (vadd old0 v0)
                  vstore @m @e @v @a (ptrIndex rowPtr vE) (vadd old1 v1)
                else do
                  vstore @m @e @v @a rowPtr v0
                  vstore @m @e @v @a (ptrIndex rowPtr vE) v1
          )
          ( -- Stack-spill tiny MR x NR buffer (<= 6 * 16 * 4 = 384 bytes) to scatter edge cleanly
            withStackBytes (mr * nr * sizeOf (undefined :: a)) $ \tmpRaw -> do
              let tmpP = fromVoidPtr (toVoidPtr tmpRaw) :: e (Ptr a)
              forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (r0, r1)) -> do
                let tRow = ptrIndex tmpP (fromIntegral rIdx * nrE)
                v0 <- readRef r0
                v1 <- readRef r1
                vstore @m @e @v @a tRow v0
                vstore @m @e @v @a (ptrIndex tRow vE) v1
              rangeM 0 actualM $ \r ->
                rangeM 0 actualN $ \c -> do
                  val <- peekElemOff tmpP (r * nrE + c)
                  let dstIdx = r * ldc + c
                  if accumC
                    then do
                      old <- peekElemOff cTilePtr dstIdx
                      pokeElemOff cTilePtr (old + val) dstIdx
                    else pokeElemOff cTilePtr val dstIdx
          )

-- | Pack an @mc × kc@ sub-panel of A into contiguous micro-panel layout
-- @[ (ir / mr) * (mr * kc) + k * mr + r ]@ (zero-padding partial tail rows).
-- Evaluates @readA@ ONCE per element of A (O(M*K) total across the whole GEMM!).
packAPanel ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  Int -> -- mr
  e a -> -- zero element
  e Int64 -> -- mc (actual rows <= MC)
  e Int64 -> -- kc (actual cols <= KC)
  e Int64 -> -- i0 (starting M index)
  e Int64 -> -- p0 (starting K index)
  (e Int64 -> e Int64 -> m (e a)) -> -- readA(mIdx, kIdx)
  e (Ptr a) -> -- packA destination
  m ()
packAPanel mr zeroE mc kc i0 p0 readA packA =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let mrE = fromIntegral mr :: e Int64
            nPanels = (mc + mrE - 1) `quotient` mrE
        rangeM 0 nPanels $ \mp -> do
          let ir = mp * mrE
              panelBase = mp * mrE * kc
              hint = LoopHint {lhUnroll = Just 2, lhIvdep = True, lhStep = 1}
          rangeHintM hint 0 kc $ \k -> do
            let dstBase = panelBase + k * mrE
                kGlobal = p0 + k
            forM_ [0 .. mr - 1] $ \r -> do
              let rE = fromIntegral r :: e Int64
                  mLocal = ir + rE
              ifThenElseM_
                (mLocal `lt` mc)
                (readA (i0 + mLocal) kGlobal >>= \v -> pokeElemOff packA v (dstBase + rE))
                (pokeElemOff packA zeroE (dstBase + rE))

-- | Pack a @kc × nc@ sub-panel of B into contiguous micro-panel layout
-- @[ (jr / nr) * (kc * nr) + k * nr + c ]@ (zero-padding partial tail cols).
-- Evaluates @readB@ ONCE per element of B (O(K*N) total across the whole GEMM!).
packBPanel ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  Int -> -- nr
  e a -> -- zero element
  e Int64 -> -- kc (actual rows <= KC)
  e Int64 -> -- nc (actual cols <= NC)
  e Int64 -> -- p0 (starting K index)
  e Int64 -> -- j0 (starting N index)
  (e Int64 -> e Int64 -> m (e a)) -> -- readB(kIdx, nIdx)
  e (Ptr a) -> -- packB destination
  m ()
packBPanel nr zeroE kc nc p0 j0 readB packB =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let nrE = fromIntegral nr :: e Int64
            nPanels = (nc + nrE - 1) `quotient` nrE
        rangeM 0 nPanels $ \np -> do
          let jr = np * nrE
              panelBase = np * nrE * kc
              hint = LoopHint {lhUnroll = Just 2, lhIvdep = True, lhStep = 1}
          rangeHintM hint 0 kc $ \k -> do
            let dstBase = panelBase + k * nrE
                kGlobal = p0 + k
            rangeM 0 nrE $ \c -> do
              let nLocal = jr + c
              ifThenElseM_
                (nLocal `lt` nc)
                (readB kGlobal (j0 + nLocal) >>= \v -> pokeElemOff packB v (dstBase + c))
                (pokeElemOff packB zeroE (dstBase + c))

--------------------------------------------------------------------------------
-- 3. Top-Level BLIS 5-Loop Contraction Engines (SIMD + Generic Semiring)
--------------------------------------------------------------------------------

-- | Witness tying concrete x86-64 SIMD vector shape @(v, a)@ to the
-- capabilities carried by 'CmdParSIMDWorker' inside polymorphic parallel workers.
data BLISShape (v :: Nat) a where
  BLISFloat8 :: BLISShape 8 Float
  BLISFloat4 :: BLISShape 4 Float
  BLISDouble4 :: BLISShape 4 Double
  BLISDouble2 :: BLISShape 2 Double

-- | Execute a binary tensor contraction step using the pure-Janus BLIS 5-loop
-- SIMD engine ('StandardSR' 'Float' AVX2\/SSE2 and 'StandardSR' 'Double'
-- AVX2\/SSE2), falling back seamlessly to 'lowerBLISContractGeneric' for
-- non-standard semirings, integer types, or tiny degenerate contractions.
lowerBLISContractSIMD ::
  forall sr a m e.
  (CmdParSIMDWorker m e, TensorSemiring sr a) =>
  Bool -> -- useParallel
  Int -> -- parallelThreshold
  Maybe CPUMicroSchedule ->
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  e (Ptr a) -> -- lhsPtr
  e (Ptr a) -> -- rhsPtr
  e (Ptr a) -> -- outPtr
  m ()
lowerBLISContractSIMD usePar parThresh mSched pSR verts meta lhsPtr rhsPtr outPtr =
  let bDim = product [IM.findWithDefault 1 v verts | v <- bsBatch meta]
      mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
      nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
      kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
      canUseBlis = mDim >= 4 && nDim >= 4 && kDim >= 4
   in case (canUseBlis, eqT @sr @StandardSR, eqT @a @Float, eqT @a @Double) of
        (True, Just Refl, Just Refl, _) ->
          let vw = maybe 8 cmsVecWidth mSched
           in if vw >= 8
                then runBLISSIMD BLISFloat8 usePar parThresh mSched verts meta bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                else runBLISSIMD BLISFloat4 usePar parThresh mSched verts meta bDim mDim nDim kDim lhsPtr rhsPtr outPtr
        (True, Just Refl, _, Just Refl) ->
          let vw = maybe 4 cmsVecWidth mSched
           in if vw >= 4
                then runBLISSIMD BLISDouble4 usePar parThresh mSched verts meta bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                else runBLISSIMD BLISDouble2 usePar parThresh mSched verts meta bDim mDim nDim kDim lhsPtr rhsPtr outPtr
        _ ->
          lowerBLISContractGeneric usePar parThresh mSched pSR verts meta lhsPtr rhsPtr outPtr

runBLISSIMD ::
  forall v a m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v a,
    KnownNat v,
    TensorScalar a
  ) =>
  BLISShape v a ->
  Bool ->
  Int ->
  Maybe CPUMicroSchedule ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Int ->
  Int ->
  Int ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
runBLISSIMD shape usePar parThresh mSched verts meta bDim mDim nDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let vInt = fromIntegral (natVal (Proxy @v)) :: Int
          nr = 2 * vInt
          -- Select MR from Phase-3 schedule (clamped to {2, 4, 6} for clean unrolling)
          mrSched = case mSched >>= safeHead . cmsRegTile of
            Just r | r >= 6 && vInt <= 8 -> 6
            Just r | r >= 4 -> 4
            Just r | r >= 2 -> 2
            _ -> if vInt >= 8 then 6 else 4
          mr = min mrSched (max 1 mDim)
          mcRaw = case mSched >>= safeHead . cmsTileL2 of
            Just x | x >= mr -> x
            _ -> 64
          kcRaw = case mSched >>= safeHead . cmsTileL1 of
            Just x | x >= 8 -> x
            _ -> 128
          ncRaw = case mSched >>= safeHead . cmsTileL3 of
            Just x | x >= nr -> x
            _ -> 256
          -- Round MC/NC to multiples of MR/NR, capped to actual dims
          mc = min mDim (max mr ((mcRaw `div` mr) * mr))
          kc = min kDim (max 8 kcRaw)
          nc = min nDim (max nr ((ncRaw `div` nr) * nr))
          unrollK = case mSched >>= lookup 3 . cmsUnroll of
            Just u -> max 1 (min 4 u)
            Nothing -> 4
          prefDist = maybe 4 cmsPrefetchDist mSched
          lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
          rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
          outStrides = computeAxisStrides verts (bsOutLabels meta)
          -- Check if output C has canonical contiguous N-inner layout (C[b, m, n])
          -- so blisSimdMicroKernel can write directly to C[b*MN + m*N + n]!
          cContig =
            length (bsM meta) <= 1
              && length (bsN meta) <= 1
              && (null (bsN meta) || IM.findWithDefault 0 (headDef 0 (bsN meta)) outStrides == 1)
          cStrideM =
            if null (bsM meta)
              then 0
              else IM.findWithDefault nDim (headDef 0 (bsM meta)) outStrides
          nMcTiles = (mDim + mc - 1) `div` mc
          totalJobs = bDim * nMcTiles
          totalWork = bDim * mDim * nDim * kDim
          doPar = usePar && totalWork >= max 16384 (parThresh * 16) && totalJobs >= 2

      let runJobRange ::
            forall m0 e0.
            ( CmdParSIMDWorker m0 e0,
              Num (e0 a),
              JanusTyped e0 (SIMDVector e0 v a),
              ExpSIMDVec e0 v a,
              ExpSIMDArith e0 v a,
              ExpSIMDFloat e0 v a,
              CmdSIMDMem m0 e0 v a
            ) =>
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runJobRange lP rP oP jobLo jobHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let mcPad = ((mc + mr - 1) `div` mr) * mr
                    ncPad = ((nc + nr - 1) `div` nr) * nr
                    mE = fromIntegral mDim :: e0 Int64
                    nE = fromIntegral nDim :: e0 Int64
                    kE = fromIntegral kDim :: e0 Int64
                    mcE = fromIntegral mc :: e0 Int64
                    kcE = fromIntegral kc :: e0 Int64
                    ncE = fromIntegral nc :: e0 Int64
                    mrE = fromIntegral mr :: e0 Int64
                    nrE = fromIntegral nr :: e0 Int64
                    nMcE = fromIntegral nMcTiles :: e0 Int64
                    nNcTiles = (nDim + nc - 1) `div` nc
                    nKcTiles = (kDim + kc - 1) `div` kc
                    minI x y = ifThenElse (x `lt` y) x y
                withPanelBuffer @a (mcPad * kc) $ \packA ->
                  withPanelBuffer @a (kc * ncPad) $ \packB ->
                    -- If C is non-contiguous (rare multi-axis N), stage into a small mc x nc buffer
                    withPanelBuffer @a (if cContig then 1 else mc * nc) $ \cStage ->
                      rangeM jobLo jobHi $ \job -> do
                        let bIdx = job `quotient` nMcE
                            icIdx = job `remainder` nMcE
                            i0 = icIdx * mcE
                            curMc = minI mcE (mE - i0)
                            aBatchOff = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                            bBatchOff = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                            cBatchOff = linearizeComposite verts (bsBatch meta) outStrides bIdx
                            readA mI kI =
                              let off =
                                    aBatchOff
                                      + linearizeComposite verts (bsM meta) lhsStrides mI
                                      + linearizeComposite verts (bsK meta) lhsStrides kI
                               in peekElemOff lP off
                            readB kI nI =
                              let off =
                                    bBatchOff
                                      + linearizeComposite verts (bsK meta) rhsStrides kI
                                      + linearizeComposite verts (bsN meta) rhsStrides nI
                               in peekElemOff rP off
                        -- Loop 5 (JC): iterate over N macro-tiles
                        rangeM 0 (fromIntegral nNcTiles) $ \jcIdx -> do
                          let j0 = jcIdx * ncE
                              curNc = minI ncE (nE - j0)
                              nJr = (curNc + nrE - 1) `quotient` nrE
                              nIr = (curMc + mrE - 1) `quotient` mrE
                          -- Loop 4 (PC): iterate over K strips
                          rangeM 0 (fromIntegral nKcTiles) $ \pcIdx -> do
                            let p0 = pcIdx * kcE
                                curKc = minI kcE (kE - p0)
                            -- Pack A[i0..i0+curMc, p0..p0+curKc] and B[p0..p0+curKc, j0..j0+curNc]
                            packAPanel mr 0 curMc curKc i0 p0 readA packA
                            packBPanel nr 0 curKc curNc p0 j0 readB packB
                            let emitMicro accFlag =
                                  rangeM 0 nJr $ \jrIdx -> do
                                    let jr = jrIdx * nrE
                                        curNr = minI nrE (curNc - jr)
                                        bPanelPtr = ptrIndex packB (jrIdx * nrE * curKc)
                                    rangeM 0 nIr $ \irIdx -> do
                                      let ir = irIdx * mrE
                                          curMr = minI mrE (curMc - ir)
                                          aPanelPtr = ptrIndex packA (irIdx * mrE * curKc)
                                          (cPtr, cLdc) =
                                            if cContig
                                              then
                                                ( ptrIndex oP (cBatchOff + (i0 + ir) * fromIntegral cStrideM + (j0 + jr)),
                                                  fromIntegral cStrideM :: e0 Int64
                                                )
                                              else
                                                ( ptrIndex cStage (ir * curNc + jr),
                                                  curNc
                                                )
                                      blisSimdMicroKernel
                                        (Proxy @v)
                                        mr
                                        unrollK
                                        prefDist
                                        curKc
                                        curMr
                                        curNr
                                        aPanelPtr
                                        bPanelPtr
                                        cPtr
                                        cLdc
                                        accFlag
                            ifThenElseM_
                              (pcIdx `eq` 0)
                              (emitMicro False)
                              (emitMicro True)
                          when (not cContig) $
                            rangeM 0 curMc $ \r ->
                              rangeM 0 curNc $ \c -> do
                                val <- peekElemOff cStage (r * curNc + c)
                                let outOff =
                                      cBatchOff
                                        + linearizeComposite verts (bsM meta) outStrides (i0 + r)
                                        + linearizeComposite verts (bsN meta) outStrides (j0 + c)
                                pokeElemOff oP val outOff

          runJobDispatch ::
            forall m0 e0.
            (CmdParSIMDWorker m0 e0) =>
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runJobDispatch = case shape of
            BLISFloat8 -> runJobRange
            BLISFloat4 -> runJobRange
            BLISDouble4 -> runJobRange
            BLISDouble2 -> runJobRange

      if doPar
        then do
          let grain = fromIntegral (max 1 (maybe 1 cmsGrainSize mSched)) :: e Int64
              args = LACons lhsPtr (LACons rhsPtr (LACons outPtr LANil))
          parallelForRangeSIMDM "tensor_blis_simd" 0 (fromIntegral totalJobs) grain args $
            \_ lo hi (LACons wL (LACons wR (LACons wO LANil))) ->
              runJobDispatch wL wR wO lo hi
        else runJobDispatch lhsPtr rhsPtr outPtr 0 (fromIntegral totalJobs)
  where
    safeHead [] = Nothing
    safeHead (x : _) = Just x
    headDef d [] = d
    headDef _ (x : _) = x

-- | General cache-blocked 5-loop contraction engine working on ANY
-- 'CmdParWorker' (including 'PortableC') and ANY 'TensorSemiring' ('LogSR',
-- 'TropicalMaxSR', 'TropicalMinSR', 'BooleanSR', integers, etc.) with
-- strength-reduced strides and loop unroll\/ivdep hints.
lowerBLISContractGeneric ::
  forall sr a m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  Bool ->
  Int ->
  Maybe CPUMicroSchedule ->
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerBLISContractGeneric usePar parThresh mSched pSR verts meta lhsPtr rhsPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let bDim = product [IM.findWithDefault 1 v verts | v <- bsBatch meta]
          mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
          nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
          kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
          lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
          rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
          outStrides = computeAxisStrides verts (bsOutLabels meta)
          tileM = min mDim 32
          tileN = min nDim 32
          tileK = min kDim 64
          unrollK = case mSched >>= lookup 3 . cmsUnroll of
            Just u -> max 1 (min 4 u)
            Nothing -> 4
          totalRows = bDim * mDim
          doPar = usePar && totalRows * nDim >= max 256 parThresh && totalRows >= 2

          runRows ::
            forall m0 e0.
            (CmdParWorker m0 e0) =>
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runRows lP rP oP rowLo rowHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let mE = fromIntegral mDim :: e0 Int64
                    nE = fromIntegral nDim :: e0 Int64
                    kE = fromIntegral kDim :: e0 Int64
                    tNE = fromIntegral (max 1 tileN) :: e0 Int64
                    tKE = fromIntegral (max 1 tileK) :: e0 Int64
                    _ = tileM
                    nNTiles = (nDim + max 1 tileN - 1) `div` max 1 tileN
                    nKTiles = (kDim + max 1 tileK - 1) `div` max 1 tileK
                    minI x y = ifThenElse (x `lt` y) x y
                    kHint = LoopHint {lhUnroll = if unrollK > 1 then Just unrollK else Nothing, lhIvdep = True, lhStep = 1}
                rangeM rowLo rowHi $ \bmIdx -> do
                  let bIdx = bmIdx `quotient` mE
                      mIdx = bmIdx `remainder` mE
                      aBase =
                        linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                          + linearizeComposite verts (bsM meta) lhsStrides mIdx
                      bBatch = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                      cBase =
                        linearizeComposite verts (bsBatch meta) outStrides bIdx
                          + linearizeComposite verts (bsM meta) outStrides mIdx
                  rangeM 0 (fromIntegral nNTiles) $ \jn -> do
                    let j0 = jn * tNE
                        jHi = minI nE (j0 + tNE)
                    -- Zero-initialize C[b, m, j0..jHi)
                    rangeM j0 jHi $ \j ->
                      pokeElemOff
                        oP
                        (semiringZero pSR (Proxy @a))
                        (cBase + linearizeComposite verts (bsN meta) outStrides j)
                    -- K-tiled outer-product / dot-product accumulation
                    rangeM 0 (fromIntegral nKTiles) $ \pk -> do
                      let p0 = pk * tKE
                          pHi = minI kE (p0 + tKE)
                      rangeM j0 jHi $ \j -> do
                        let bNBase = bBatch + linearizeComposite verts (bsN meta) rhsStrides j
                            cOff = cBase + linearizeComposite verts (bsN meta) outStrides j
                        accRef <- newRef =<< peekElemOff oP cOff
                        rangeHintM kHint p0 pHi $ \k -> do
                          va <- peekElemOff lP (aBase + linearizeComposite verts (bsK meta) lhsStrides k)
                          vb <- peekElemOff rP (bNBase + linearizeComposite verts (bsK meta) rhsStrides k)
                          cur <- readRef accRef
                          writeRef accRef (semiringFMA pSR cur va vb)
                        fin <- readRef accRef
                        pokeElemOff oP fin cOff

      if doPar
        then do
          let grain = fromIntegral (max 1 (totalRows `div` 16)) :: e Int64
              args = LACons lhsPtr (LACons rhsPtr (LACons outPtr LANil))
          parallelForRangeM "tensor_blis_gen" 0 (fromIntegral totalRows) grain args $
            \_ lo hi (LACons wL (LACons wR (LACons wO LANil))) ->
              runRows wL wR wO lo hi
        else runRows lhsPtr rhsPtr outPtr 0 (fromIntegral totalRows)

--------------------------------------------------------------------------------
-- 4. L1-Cache-Blocked 2D Transpose
--------------------------------------------------------------------------------

-- | L1-cache-blocked 2D transpose @dst[j * rows + i] = src[i * cols + j]@
-- using a @tile × tile@ L1 blocking factor (from 'CPUMicroSchedule.cmsTileL1',
-- default 32) so every cache line read and written is fully utilized before
-- eviction.
lowerTiledTransposeCPU ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool ->
  Int ->
  Int -> -- tile size T (e.g. 32)
  Int -> -- src rows (dst cols)
  Int -> -- src cols (dst rows)
  e (Ptr a) -> -- src
  e (Ptr a) -> -- dst
  m ()
lowerTiledTransposeCPU usePar parThresh tile0 rows cols srcPtr dstPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let t = max 4 (min 64 tile0)
          nRowTiles = (rows + t - 1) `div` t
          nColTiles = (cols + t - 1) `div` t
          totalElems = rows * cols
          doPar = usePar && totalElems >= max 1024 parThresh && nRowTiles >= 2

          runTileRows ::
            forall m0 e0.
            (CmdParWorker m0 e0) =>
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runTileRows sP dP rtLo rtHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let tE = fromIntegral t :: e0 Int64
                    rE = fromIntegral rows :: e0 Int64
                    cE = fromIntegral cols :: e0 Int64
                    minI x y = ifThenElse (x `lt` y) x y
                    hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
                rangeM rtLo rtHi $ \rt -> do
                  let i0 = rt * tE
                      iHi = minI rE (i0 + tE)
                  rangeM 0 (fromIntegral nColTiles) $ \ct -> do
                    let j0 = ct * tE
                        jHi = minI cE (j0 + tE)
                    rangeM i0 iHi $ \i ->
                      rangeHintM hint j0 jHi $ \j -> do
                        v <- peekElemOff sP (i * cE + j)
                        pokeElemOff dP v (j * rE + i)

      if doPar
        then do
          let grain = fromIntegral (max 1 (nRowTiles `div` 16)) :: e Int64
              args = LACons srcPtr (LACons dstPtr LANil)
          parallelForRangeM "tensor_tiled_transpose" 0 (fromIntegral nRowTiles) grain args $
            \_ lo hi (LACons wS (LACons wD LANil)) ->
              runTileRows wS wD lo hi
        else runTileRows srcPtr dstPtr 0 (fromIntegral nRowTiles)

--------------------------------------------------------------------------------
-- 5. Work-Efficient O(N) 2-Pass Parallel Prefix Scan
--------------------------------------------------------------------------------

-- | Work-efficient \(O(N)\) 2-pass parallel inclusive prefix scan over ANY
-- open-world (possibly non-commutative) 'TensorMonoid'.
--
-- Replaces \(O(N \log N)\) Kogge-Stone on CPU:
-- 1. **Pass 1 (Parallel)**: Each of \(P \le 64\) chunks performs a serial
--    in-register inclusive prefix scan into @accBuf@, recording its chunk
--    total in @blockTotals[p]@.
-- 2. **Pass 2 (Serial over \(P \le 64\))**: Exclusive prefix of @blockTotals@
--    in a single L1 cache line.
-- 3. **Pass 3 (Parallel)**: Left-combines @blockOffsets[p]@ into chunk @p@
--    (for \(p > 0\)) and finalizes directly into @dstPtr@.
lowerTwoPassAssocScanCPU ::
  forall op a m e.
  (CmdParWorker m e, TensorMonoid op a) =>
  Proxy op ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  Int ->
  m ()
lowerTwoPassAssocScanCPU pOp srcPtr dstPtr extraBuf nElems =
  withJanusType @a @e $
    withJanusType @(MonoidAcc op a) @e $
      withJanusType @Int64 @e $ do
        let nChunks = max 2 (min 64 (nElems `div` 256))
            chunkSz = (nElems + nChunks - 1) `div` nChunks
            actualChunks = (nElems + chunkSz - 1) `div` chunkSz
            align64 n = if n <= 0 then 0 else ((n + 63) `div` 64) * 64
            accBytes = align64 (nElems * sizeOf (undefined :: MonoidAcc op a))
            accBufRaw = extraBuf
            blkTotRaw = ptrAdd extraBuf (fromIntegral accBytes)
            accBuf = fromVoidPtr (toVoidPtr accBufRaw) :: e (Ptr (MonoidAcc op a))
            blkTot = fromVoidPtr (toVoidPtr blkTotRaw) :: e (Ptr (MonoidAcc op a))
            nE = fromIntegral nElems :: e Int64
            cSzE = fromIntegral chunkSz :: e Int64

        -- Pass 1: Parallel chunk-local inclusive scan
        let args1 = LACons srcPtr (LACons accBuf (LACons blkTot LANil))
        parallelForRangeM "tensor_scan_p1" 0 (fromIntegral actualChunks) 1 args1 $
          \(_ :: e0 Int32) cLo cHi (LACons wSrc (LACons wAcc (LACons wTot LANil))) ->
            withJanusType @a @e0 $
              withJanusType @(MonoidAcc op a) @e0 $
                withJanusType @Int64 @e0 $ do
                  let nE0 = fromIntegral nElems :: e0 Int64
                      cSz0 = fromIntegral chunkSz :: e0 Int64
                  rangeM cLo cHi $ \c -> do
                    let iLo = c * cSz0
                        iHiRaw = iLo + cSz0
                        iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                    accRef <- newRef (monoidEmpty pOp (Proxy @a))
                    rangeM iLo iHi $ \i -> do
                      x <- peekElemOff wSrc i
                      cur <- readRef accRef
                      let nxt = monoidCombine @op @a pOp cur (monoidInject @op @a pOp x)
                      writeRef accRef nxt
                      pokeElemOff wAcc nxt i
                    fin <- readRef accRef
                    pokeElemOff wTot fin c

        -- Pass 2: Serial exclusive prefix over actualChunks <= 64 totals
        runRef <- newRef (monoidEmpty pOp (Proxy @a))
        rangeM 0 (fromIntegral actualChunks) $ \c -> do
          tot <- peekElemOff blkTot c
          prev <- readRef runRef
          pokeElemOff blkTot prev c
          writeRef runRef (monoidCombine @op @a pOp prev tot)

        -- Pass 3: Parallel left-combine chunk prefix + finalize to dstPtr
        let args3 = LACons accBuf (LACons blkTot (LACons dstPtr LANil))
        parallelForRangeM "tensor_scan_p3" 0 (fromIntegral actualChunks) 1 args3 $
          \(_ :: e0 Int32) cLo cHi (LACons wAcc (LACons wOff (LACons wDst LANil))) ->
            withJanusType @a @e0 $
              withJanusType @(MonoidAcc op a) @e0 $
                withJanusType @Int64 @e0 $ do
                  let nE0 = fromIntegral nElems :: e0 Int64
                      cSz0 = fromIntegral chunkSz :: e0 Int64
                      hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
                  rangeM cLo cHi $ \c -> do
                    let iLo = c * cSz0
                        iHiRaw = iLo + cSz0
                        iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                    prefix <- peekElemOff wOff c
                    ifThenElseM_
                      (c `eq` 0)
                      ( rangeHintM hint iLo iHi $ \i -> do
                          loc <- peekElemOff wAcc i
                          pokeElemOff wDst (monoidFinalize @op @a pOp loc) i
                      )
                      ( rangeHintM hint iLo iHi $ \i -> do
                          loc <- peekElemOff wAcc i
                          let combined = monoidCombine @op @a pOp prefix loc
                          pokeElemOff wDst (monoidFinalize @op @a pOp combined) i
                      )
        let _ = (nE, cSzE)
        pure ()
