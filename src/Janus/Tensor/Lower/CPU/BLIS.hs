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
  ( -- * BLAS-3 / LAPACK Option Enums
    TriSide (..),
    TriUplo (..),
    TriTrans (..),
    TriDiag (..),
    WritebackMode (..),

    -- * BLIS 5-Loop Contraction Microkernels (Real & Complex + Level-1/2)
    lowerBLISContractSIMD,
    lowerBLISContractSIMDWithLayouts,
    lowerBLISContractGeneric,
    lowerBLISContractGenericWithLayouts,
    lowerBLISTraceSIMD,

    -- * In-Place Strided Level-3 BLIS Primitives (Real & Complex)
    blisGemmUpdateSIMD,
    blisGemmUpdateGeneric,
    blisSyrkUpdateSIMD,
    blisSyrkUpdateGeneric,
    blisSyr2kUpdateSIMD,
    blisSyr2kUpdateGeneric,

    -- * Layout-Aware Element Read / Write Helpers
    readPtrWithLayout,
    writePtrWithLayout,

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
import Data.Complex (Complex)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import Data.Maybe (isNothing)
import Data.Proxy (Proxy (..))
import Data.Typeable ((:~:) (Refl), eqT)
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat, Nat, natVal)
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory
  ( CmdDynamicAligned (..),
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
import Janus.Expression.Cast (ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Math (ExpComplex (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Expression.SIMD
  ( CmdSIMDMem (..),
    ExpSIMD (..),
    ExpSIMDArith (..),
    ExpSIMDFloat (..),
    ExpSIMDReduce (..),
    ExpSIMDVec (..),
    SIMDShape,
  )
import Janus.Fix (LocalArgs (..))
import Janus.Tensor.Algebra
  ( StandardSR,
    TensorMonoid (..),
    TensorScalar (..),
    TensorSemiring (..),
  )
import Janus.Tensor.Compile.Layout
  ( LayoutAddrE (..),
    TensorLayout,
    decomposeFlatRowMajorM,
    evalLayoutAddrM,
    layoutRequiresMasking,
  )
import Janus.Tensor.Compile.LoopSchedule (CPUMicroSchedule (..))
import Janus.Tensor.Contract.Hypergraph (BinaryStepMeta (..), IndexId)
import Janus.Typed (JanusTyped)

--------------------------------------------------------------------------------
-- 1. Common Helpers & BLAS-3 Option Enums
--------------------------------------------------------------------------------

-- | Which side the triangular matrix multiplies from in 'TRSM'.
data TriSide = SideLeft | SideRight
  deriving (Eq, Ord, Show)

-- | Which triangle of a matrix is active ('LowerTri' or 'UpperTri').
data TriUplo = LowerTri | UpperTri
  deriving (Eq, Ord, Show)

-- | Matrix transpose / conjugate-transpose modifier ('NoTrans', 'Trans', 'ConjTrans').
data TriTrans = NoTrans | Trans | ConjTrans
  deriving (Eq, Ord, Show)

-- | Whether a triangular matrix has explicit diagonal entries or implicit unit diagonal.
data TriDiag = NonUnitDiag | UnitDiag
  deriving (Eq, Ord, Show)

-- | Microkernel writeback update mode for in-place Level-3 BLIS updates:
-- @C := C_acc@ ('WBStore'), @C += C_acc@ ('WBAccumAdd'), @C -= C_acc@ ('WBAccumSub').
data WritebackMode
  = WBStore
  | WBAccumAdd
  | WBAccumSub
  deriving (Eq, Ord, Show)

-- | Compute row-major strides for an ordered list of axis labels.
computeAxisStrides :: IM.IntMap Int -> [IndexId] -> IM.IntMap Int
computeAxisStrides verts labels =
  let revDims = reverse [(v, IM.findWithDefault 1 v verts) | v <- labels]
      go _ [] = []
      go stride ((v, d) : rest) = (v, stride) : go (stride * d) rest
   in IM.fromListWith (+) (go 1 revDims)

-- | Read a scalar from @ptr@ at logical flat row-major ordinal @flatOrd@,
-- transparently applying any non-default physical 'TensorLayout'. When
-- @Nothing@, compiles directly to @peekElemOff ptr flatOrd@ with zero overhead.
readPtrWithLayout ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  Maybe (TensorLayout, [Int]) ->
  e (Ptr a) ->
  e Int64 ->
  m (e a)
readPtrWithLayout mLay ptr flatOrd =
  withJanusType @a @e $
    case mLay of
      Just (lay, dims) -> do
        coords <- decomposeFlatRowMajorM dims flatOrd
        addr <- evalLayoutAddrM dims lay coords
        if not (layoutRequiresMasking lay)
          then peekElemOff ptr (laeOffset addr)
          else do
            resRef <- newRef (ifThenElse (laeIsImplicitUnit addr) (scalarOneE (Proxy @a)) (scalarZeroE (Proxy @a)))
            whenM_ (laeInMemory addr) $ do
              v <- peekElemOff ptr (laeOffset addr)
              writeRef resRef v
            readRef resRef
      Nothing -> peekElemOff ptr flatOrd

-- | Write a scalar to @ptr@ at logical flat row-major ordinal @flatOrd@,
-- transparently applying any non-default physical 'TensorLayout'. When
-- @Nothing@, compiles directly to @pokeElemOff ptr val flatOrd@ with zero overhead.
writePtrWithLayout ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  Maybe (TensorLayout, [Int]) ->
  e (Ptr a) ->
  e a ->
  e Int64 ->
  m ()
writePtrWithLayout mLay dstP val flatOrd =
  withJanusType @a @e $
    case mLay of
      Just (lay, dims) -> do
        coords <- decomposeFlatRowMajorM dims flatOrd
        addr <- evalLayoutAddrM dims lay coords
        if not (layoutRequiresMasking lay)
          then pokeElemOff dstP val (laeOffset addr)
          else whenM_ (laeInMemory addr) (pokeElemOff dstP val (laeOffset addr))
      Nothing -> pokeElemOff dstP val flatOrd

-- | Allocate a 64-byte-aligned panel buffer: uses stack storage via
-- 'withStackBytes' when @<= 4096@ bytes (safe inside Argobots ULTs), and the
-- persistent mapped scratch pool ('scratchAcquire'\/'scratchRelease') for
-- larger cache panels to eliminate per-call @mmap@\/@munmap@ soft page faults.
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
        raw <- scratchAcquire (fromIntegral nBytes)
        res <- k (fromVoidPtr raw)
        scratchRelease raw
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
  Bool -> -- knownFullTile (True on interior tiles: eliminates branch & stack spill buf)
  m ()
blisSimdMicroKernel pV mr _unrollK prefDist kc actualM actualN packA packB cTilePtr ldc accumC knownFullTile =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let vInt = fromIntegral (natVal pV) :: Int
            nr = 2 * vInt
            vE = fromIntegral vInt :: e Int64
            nrE = fromIntegral nr :: e Int64
            mrE = fromIntegral mr :: e Int64
            isFullTile = (actualM `eq` mrE) `land` (actualN `eq` nrE)
            emitPrefetchC =
              forM_ [0 .. mr - 1] $ \rIdx ->
                prefetchWrite 3 (ptrIndex cTilePtr (fromIntegral rIdx * ldc))
        -- Prefetch C tile rows for write (RFO) into L1 before K-loop writeback
        when (prefDist > 0) $
          if knownFullTile
            then emitPrefetchC
            else whenM_ isFullTile emitPrefetchC
        -- Allocate 2 * MR vector accumulator registers
        accRefs <-
          sequence
            [ do
                r0 <- newRef (vzero @e @v @a)
                r1 <- newRef (vzero @e @v @a)
                pure (r0, r1)
              | _ <- [0 .. mr - 1]
            ]
        -- Clean 1-step K-loop (no manual K-unroll, no pragma unroll): keeps all
        -- 2*MR vector accumulators permanently pinned in hardware YMM/ZMM registers
        -- using pure vfmadd231ps/vfmadd231pd with ZERO vmovaps register copies!
        -- Both packA and packB are strictly contiguous stride-1 panels, so the
        -- hardware L1/L2 stream prefetcher handles them with zero load-port overhead.
        let stepK :: e Int64 -> m ()
            stepK k = do
              let aBase = k * mrE
                  bBase = k * nrE
              b0 <- vloadAligned @m @e @v @a (ptrIndex packB bBase)
              b1 <- vloadAligned @m @e @v @a (ptrIndex packB (bBase + vE))
              forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (r0, r1)) -> do
                aScalar <- peekElemOff packA (aBase + fromIntegral rIdx)
                let aVec = vsplat @e @v @a aScalar
                c0 <- readRef r0
                c1 <- readRef r1
                writeRef r0 (vfma aVec b0 c0)
                writeRef r1 (vfma aVec b1 c1)
            kHint = LoopHint {lhUnroll = Nothing, lhIvdep = True, lhStep = 1}
        rangeHintM kHint 0 kc stepK

        -- Writeback: interior tiles skip the runtime check & stack buffer completely.
        let emitFullWriteback =
              forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (r0, r1)) -> do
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
        if knownFullTile
          then emitFullWriteback
          else
            ifThenElseM_
              isFullTile
              emitFullWriteback
              ( -- Stack-spill tiny MR x NR buffer to scatter boundary edge cleanly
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

-- | Branch-free unrolled packing of A micro-panels @[mpLo .. mpHi)@ into
-- @packA[(mp - mpLo) * mr * kc + k * mr + r]@, with pointer-hoisted fast path
-- when @A@ is contiguous along @K@ (standard row-major NN\/NT).
packAPanelRange ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  Int -> -- mr
  e a -> -- zero element
  Bool -> -- aContigK (single M & K axes, stride K == 1)
  Int -> -- aStrideM (valid when aContigK)
  e Int64 -> -- aBatchOff (valid when aContigK)
  e (Ptr a) -> -- raw A pointer (valid when aContigK)
  e Int64 -> -- mDim (total M bound)
  e Int64 -> -- kc (actual K panel length)
  e Int64 -> -- p0 (starting K index)
  e Int64 -> -- mpLo (first MR panel index)
  e Int64 -> -- mpHi (exclusive MR panel index)
  (e Int64 -> e Int64 -> m (e a)) -> -- fallback readA(mGlobal, kGlobal)
  e (Ptr a) -> -- packA destination (relative to mpLo)
  m ()
packAPanelRange mr zeroE aContigK aStrideM aBatchOff lP mDimE kc p0 mpLo mpHi readA packA =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let mrE = fromIntegral mr :: e Int64
            aStrideME = fromIntegral aStrideM :: e Int64
            hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
        rangeM mpLo mpHi $ \mp -> do
          let iRow = mp * mrE
              panelBase = (mp - mpLo) * mrE * kc
              isFull = (iRow + mrE) `le` mDimE
          ifThenElseM_
            isFull
            ( if aContigK
                then do
                  let rowPtrs =
                        [ ptrIndex lP (aBatchOff + (iRow + fromIntegral r) * aStrideME + p0)
                          | r <- [0 .. mr - 1]
                        ]
                      kc4 = kc `quotient` 4
                      kMain4 = kc4 * 4
                      hint4 = LoopHint {lhUnroll = Just 2, lhIvdep = True, lhStep = 1}
                  -- 4-way K-blocked transpose: loads 4 contiguous elements per row
                  -- (enabling GCC vector load+shuffle) and writes sequential stride-1
                  -- micro-columns to packA.
                  rangeHintM hint4 0 kc4 $ \q -> do
                    let k0 = q * 4
                    rows4 <-
                      sequence
                        [ do
                            v0 <- peekElemOff rp k0
                            v1 <- peekElemOff rp (k0 + 1)
                            v2 <- peekElemOff rp (k0 + 2)
                            v3 <- peekElemOff rp (k0 + 3)
                            pure (r, v0, v1, v2, v3)
                          | (r, rp) <- zip [0 :: Int ..] rowPtrs
                        ]
                    let dst0 = panelBase + k0 * mrE
                        dst1 = dst0 + mrE
                        dst2 = dst1 + mrE
                        dst3 = dst2 + mrE
                    forM_ rows4 $ \(r, v0, _, _, _) ->
                      pokeElemOff packA v0 (dst0 + fromIntegral r)
                    forM_ rows4 $ \(r, _, v1, _, _) ->
                      pokeElemOff packA v1 (dst1 + fromIntegral r)
                    forM_ rows4 $ \(r, _, _, v2, _) ->
                      pokeElemOff packA v2 (dst2 + fromIntegral r)
                    forM_ rows4 $ \(r, _, _, _, v3) ->
                      pokeElemOff packA v3 (dst3 + fromIntegral r)
                  rangeM kMain4 kc $ \k -> do
                    let dstBase = panelBase + k * mrE
                    forM_ (zip [0 :: Int ..] rowPtrs) $ \(r, rp) -> do
                      v <- peekElemOff rp k
                      pokeElemOff packA v (dstBase + fromIntegral r)
                else
                  rangeHintM hint 0 kc $ \k -> do
                    let dstBase = panelBase + k * mrE
                        kGlobal = p0 + k
                    forM_ [0 .. mr - 1] $ \r -> do
                      v <- readA (iRow + fromIntegral r) kGlobal
                      pokeElemOff packA v (dstBase + fromIntegral r)
            )
            ( rangeHintM (LoopHint (Just 2) True 1) 0 kc $ \k -> do
                let dstBase = panelBase + k * mrE
                    kGlobal = p0 + k
                forM_ [0 .. mr - 1] $ \r -> do
                  let rE = fromIntegral r :: e Int64
                      mGlobal = iRow + rE
                  ifThenElseM_
                    (mGlobal `lt` mDimE)
                    (readA mGlobal kGlobal >>= \v -> pokeElemOff packA v (dstBase + rE))
                    (pokeElemOff packA zeroE (dstBase + rE))
            )

-- | SIMD-vectorized packing of B micro-panels @[npLo .. npHi)@ into
-- @packB[np * nr * kc + k * nr + c]@, using 2× aligned SIMD loads\/stores per
-- @k@ row when @B@ is contiguous along @N@ (standard row-major NN\/TN).
packBPanelRangeSIMD ::
  forall v a m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v a,
    KnownNat v,
    TensorScalar a,
    JanusTyped e (SIMDVector e v a),
    CmdSIMDMem m e v a
  ) =>
  Proxy v ->
  e a -> -- zero element
  Bool -> -- bContigN (single K & N axes, stride N == 1)
  Int -> -- bStrideK (valid when bContigN)
  e Int64 -> -- bBatchOff (valid when bContigN)
  e (Ptr a) -> -- raw B pointer (valid when bContigN)
  e Int64 -> -- kc (actual K panel length)
  e Int64 -> -- curNc (actual N panel length)
  e Int64 -> -- p0 (starting K index)
  e Int64 -> -- j0 (starting N index)
  e Int64 -> -- npLo (first NR panel index)
  e Int64 -> -- npHi (exclusive NR panel index)
  (e Int64 -> e Int64 -> m (e a)) -> -- fallback readB(kGlobal, nGlobal)
  e (Ptr a) -> -- packB destination
  m ()
packBPanelRangeSIMD pV zeroE bContigN bStrideK bBatchOff rP kc curNc p0 j0 npLo npHi readB packB =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let vInt = fromIntegral (natVal pV) :: Int
            nr = 2 * vInt
            vE = fromIntegral vInt :: e Int64
            nrE = fromIntegral nr :: e Int64
            bStrideKE = fromIntegral bStrideK :: e Int64
            hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
        rangeM npLo npHi $ \np -> do
          let jr = np * nrE
              panelBase = np * nrE * kc
              isFull = (jr + nrE) `le` curNc
          ifThenElseM_
            isFull
            ( if bContigN
                then do
                  let colBase = bBatchOff + p0 * bStrideKE + (j0 + jr)
                  rangeHintM hint 0 kc $ \k -> do
                    let srcP = ptrIndex rP (colBase + k * bStrideKE)
                        dstP = ptrIndex packB (panelBase + k * nrE)
                    v0 <- vload @m @e @v @a srcP
                    v1 <- vload @m @e @v @a (ptrIndex srcP vE)
                    vstoreAligned @m @e @v @a dstP v0
                    vstoreAligned @m @e @v @a (ptrIndex dstP vE) v1
                else
                  rangeHintM (LoopHint (Just 2) True 1) 0 kc $ \k -> do
                    let dstBase = panelBase + k * nrE
                        kGlobal = p0 + k
                    rangeM 0 nrE $ \c -> do
                      v <- readB kGlobal (j0 + jr + c)
                      pokeElemOff packB v (dstBase + c)
            )
            ( rangeHintM (LoopHint (Just 2) True 1) 0 kc $ \k -> do
                let dstBase = panelBase + k * nrE
                    kGlobal = p0 + k
                rangeM 0 nrE $ \c -> do
                  let nLocal = jr + c
                  ifThenElseM_
                    (nLocal `lt` curNc)
                    (readB kGlobal (j0 + nLocal) >>= \v -> pokeElemOff packB v (dstBase + c))
                    (pokeElemOff packB zeroE (dstBase + c))
            )

-- | Pack an @mc × kc@ sub-panel of A into contiguous micro-panel layout.
packAPanel ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  Int ->
  e a ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  (e Int64 -> e Int64 -> m (e a)) ->
  e (Ptr a) ->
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

-- | Pack a @kc × nc@ sub-panel of B into contiguous micro-panel layout.
packBPanel ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  Int ->
  e a ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  (e Int64 -> e Int64 -> m (e a)) ->
  e (Ptr a) ->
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
  BLISFloat16 :: BLISShape 16 Float
  BLISFloat8 :: BLISShape 8 Float
  BLISFloat4 :: BLISShape 4 Float
  BLISDouble8 :: BLISShape 8 Double
  BLISDouble4 :: BLISShape 4 Double
  BLISDouble2 :: BLISShape 2 Double

-- | Execute a binary tensor contraction step using the pure-Janus BLIS 5-loop
-- SIMD engine ('StandardSR' 'Float' AVX-512\/AVX2\/SSE2 and 'StandardSR'
-- 'Double' AVX-512\/AVX2\/SSE2), falling back seamlessly to
-- 'lowerBLISContractGeneric' for non-standard semirings, integer types, or
-- tiny degenerate contractions.
lowerBLISContractSIMD ::
  forall sr a m e.
  (CmdParSIMDWorker m e, TensorSemiring sr a) =>
  Bool -> -- useParallel
  Int -> -- parallelThreshold
  Int -> -- physical core count (caps parallel chunks to avoid SMT cache contention)
  Int -> -- private L2 cache size in bytes (sizes per-worker packA)
  Maybe CPUMicroSchedule ->
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  e (Ptr a) -> -- lhsPtr
  e (Ptr a) -> -- rhsPtr
  e (Ptr a) -> -- outPtr
  m ()
lowerBLISContractSIMD usePar parThresh numCores0 l2Bytes0 mSched pSR verts meta lhsPtr rhsPtr outPtr =
  lowerBLISContractSIMDWithLayouts
    usePar
    parThresh
    numCores0
    l2Bytes0
    mSched
    pSR
    verts
    meta
    Nothing
    Nothing
    Nothing
    lhsPtr
    rhsPtr
    outPtr

-- | Layout-aware variant of 'lowerBLISContractSIMD'. When LHS/RHS have custom
-- physical 'TensorLayout's (e.g., Morton/Hilbert/ColMajor/Tiled), @packA@ and
-- @packB@ unpack on the fly in \(O(MK + KN)\) so 100% of the \(O(MNK)\)
-- compute still runs on the full AVX-512\/AVX2\/SSE2 BLIS microkernel.
lowerBLISContractSIMDWithLayouts ::
  forall sr a m e.
  (CmdParSIMDWorker m e, TensorSemiring sr a) =>
  Bool -> -- useParallel
  Int -> -- parallelThreshold
  Int -> -- physical core count
  Int -> -- private L2 cache size in bytes
  Maybe CPUMicroSchedule ->
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Maybe (TensorLayout, [Int]) -> -- optional LHS layout
  Maybe (TensorLayout, [Int]) -> -- optional RHS layout
  Maybe (TensorLayout, [Int]) -> -- optional output layout
  e (Ptr a) -> -- lhsPtr
  e (Ptr a) -> -- rhsPtr
  e (Ptr a) -> -- outPtr
  m ()
lowerBLISContractSIMDWithLayouts usePar parThresh numCores0 l2Bytes0 mSched pSR verts meta mLayA mLayB mLayC lhsPtr rhsPtr outPtr =
  let bDim = product [IM.findWithDefault 1 v verts | v <- bsBatch meta]
      mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
      nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
      kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
      numCores = max 1 numCores0
      l2Bytes = max 65536 l2Bytes0
      canBlisGemm = mDim >= 4 && nDim >= 4 && kDim >= 4
      canBlisComplexGemm = mDim >= 2 && nDim >= 2 && kDim >= 2
      canBlisL12 = kDim >= 4 && isNothing mLayA && isNothing mLayB && isNothing mLayC
   in case (eqT @sr @StandardSR, eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
        (Just Refl, Just Refl, _, _, _)
          | canBlisGemm ->
              let vw = maybe 8 cmsVecWidth mSched
               in if vw >= 16
                    then runBLISSIMD BLISFloat16 usePar parThresh numCores l2Bytes mSched verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISSIMD BLISFloat8 usePar parThresh numCores l2Bytes mSched verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISSIMD BLISFloat4 usePar parThresh numCores l2Bytes mSched verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim == 1 && length (bsK meta) == 1 ->
              let vw = maybe 8 cmsVecWidth mSched
               in if vw >= 16
                    then runBLISDotReal BLISFloat16 usePar parThresh numCores verts meta kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISDotReal BLISFloat8 usePar parThresh numCores verts meta kDim lhsPtr rhsPtr outPtr
                        else runBLISDotReal BLISFloat4 usePar parThresh numCores verts meta kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && nDim == 1 && mDim >= 1 && length (bsM meta) <= 1 && length (bsK meta) == 1 ->
              let vw = maybe 8 cmsVecWidth mSched
               in if vw >= 16
                    then runBLISGemvReal BLISFloat16 usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISGemvReal BLISFloat8 usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGemvReal BLISFloat4 usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim >= 4 && length (bsN meta) == 1 && length (bsK meta) == 1 ->
              let vw = maybe 8 cmsVecWidth mSched
               in if vw >= 16
                    then runBLISGevmReal BLISFloat16 usePar parThresh numCores verts meta nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISGevmReal BLISFloat8 usePar parThresh numCores verts meta nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGevmReal BLISFloat4 usePar parThresh numCores verts meta nDim kDim lhsPtr rhsPtr outPtr
        (Just Refl, _, Just Refl, _, _)
          | canBlisGemm ->
              let vw = maybe 4 cmsVecWidth mSched
               in if vw >= 8
                    then runBLISSIMD BLISDouble8 usePar parThresh numCores l2Bytes mSched verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISSIMD BLISDouble4 usePar parThresh numCores l2Bytes mSched verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISSIMD BLISDouble2 usePar parThresh numCores l2Bytes mSched verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim == 1 && length (bsK meta) == 1 ->
              let vw = maybe 4 cmsVecWidth mSched
               in if vw >= 8
                    then runBLISDotReal BLISDouble8 usePar parThresh numCores verts meta kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISDotReal BLISDouble4 usePar parThresh numCores verts meta kDim lhsPtr rhsPtr outPtr
                        else runBLISDotReal BLISDouble2 usePar parThresh numCores verts meta kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && nDim == 1 && mDim >= 1 && length (bsM meta) <= 1 && length (bsK meta) == 1 ->
              let vw = maybe 4 cmsVecWidth mSched
               in if vw >= 8
                    then runBLISGemvReal BLISDouble8 usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISGemvReal BLISDouble4 usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGemvReal BLISDouble2 usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim >= 4 && length (bsN meta) == 1 && length (bsK meta) == 1 ->
              let vw = maybe 4 cmsVecWidth mSched
               in if vw >= 8
                    then runBLISGevmReal BLISDouble8 usePar parThresh numCores verts meta nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISGevmReal BLISDouble4 usePar parThresh numCores verts meta nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGevmReal BLISDouble2 usePar parThresh numCores verts meta nDim kDim lhsPtr rhsPtr outPtr
        (Just Refl, _, _, Just Refl, _)
          | canBlisComplexGemm ->
              let vw = maybe 8 cmsVecWidth mSched
               in if vw >= 16
                    then runBLISComplexContract BLISFloat16 usePar parThresh numCores l2Bytes verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISComplexContract BLISFloat8 usePar parThresh numCores l2Bytes verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISComplexContract BLISFloat4 usePar parThresh numCores l2Bytes verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim == 1 && length (bsK meta) == 1 ->
              runBLISDotComplex @Float usePar parThresh numCores verts meta kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && nDim == 1 && mDim >= 1 && length (bsM meta) <= 1 && length (bsK meta) == 1 ->
              runBLISGemvComplex @Float usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr
        (Just Refl, _, _, _, Just Refl)
          | canBlisComplexGemm ->
              let vw = maybe 4 cmsVecWidth mSched
               in if vw >= 8
                    then runBLISComplexContract BLISDouble8 usePar parThresh numCores l2Bytes verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISComplexContract BLISDouble4 usePar parThresh numCores l2Bytes verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISComplexContract BLISDouble2 usePar parThresh numCores l2Bytes verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim == 1 && length (bsK meta) == 1 ->
              runBLISDotComplex @Double usePar parThresh numCores verts meta kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && nDim == 1 && mDim >= 1 && length (bsM meta) <= 1 && length (bsK meta) == 1 ->
              runBLISGemvComplex @Double usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr
        _ ->
          lowerBLISContractGenericWithLayouts usePar parThresh mSched pSR verts meta mLayA mLayB mLayC lhsPtr rhsPtr outPtr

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
  Int ->
  Int ->
  Maybe CPUMicroSchedule ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Maybe (TensorLayout, [Int]) ->
  Maybe (TensorLayout, [Int]) ->
  Maybe (TensorLayout, [Int]) ->
  Int ->
  Int ->
  Int ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
runBLISSIMD shape usePar parThresh numCores l2Bytes mSched verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let vInt = fromIntegral (natVal (Proxy @v)) :: Int
          nr = 2 * vInt
          elemBytes = sizeOf (undefined :: a)
          isAvx512Shape = vInt * elemBytes >= 64
          -- Select MR from Phase-3 schedule:
          --   AVX-512 (32 ZMM regs): MR = 12, NR = 2*V (24 ZMM accumulators + 2 B + 2 A-bcast = 28/32)
          --   AVX2    (16 YMM regs): MR = 6,  NR = 2*V (12 YMM accumulators + 2 B + 2 A-bcast = 16/16)
          --   SSE2    (16 XMM regs): MR = 4,  NR = 2*V
          mrSched = case mSched >>= safeHead . cmsRegTile of
            Just r | isAvx512Shape && r >= 12 -> 12
            Just r | isAvx512Shape && r >= 8 -> 8
            Just r | r >= 6 -> 6
            Just r | r >= 4 -> 4
            Just r | r >= 2 -> 2
            _ -> if isAvx512Shape then 12 else if vInt >= 8 then 6 else 4
          mr = min mrSched (max 1 mDim)
          mcRaw = case mSched >>= safeHead . cmsTileL2 of
            Just x | x >= mr -> x
            _ -> 120
          kcRaw = case mSched >>= safeHead . cmsTileL1 of
            Just x | x >= 8 -> x
            _ -> 256
          ncRaw = case mSched >>= safeHead . cmsTileL3 of
            Just x | x >= nr -> x
            _ -> 512
          -- Cache-optimal L1/L2/L3 blocking calibrated to private L2 size:
          --   KC <= 256 (<= 192 for AVX-512 f64) keeps MR*KC + KC*NR inside 48 KB L1d.
          --   NC sized to <= L2/2 keeps BOTH packB and per-core packA hot inside each
          --   core's private L2 cache, avoiding 4-core L3 bandwidth contention on 1024^3/2048^3+!
          kcCap = if isAvx512Shape && elemBytes >= 8 then 192 else 256
          kc = min kDim (max 8 (min kcCap kcRaw))
          maxNcL2 = max nr ((((l2Bytes `div` 2) `div` max 1 (kc * elemBytes)) `div` nr) * nr)
          nc = min nDim (max nr (min maxNcL2 ((max ncRaw maxNcL2 `div` nr) * nr)))
          mcMaxL2 = min 264 (max mr ((((l2Bytes `div` 4) `div` max 1 (kc * elemBytes)) `div` mr) * mr))
          mc = min mDim (max mr (min mcMaxL2 ((max mcRaw mcMaxL2 `div` mr) * mr)))
          unrollK = case mSched >>= lookup 3 . cmsUnroll of
            Just u -> max 1 (min 4 u)
            Nothing -> 4
          prefDist = maybe 4 cmsPrefetchDist mSched
          lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
          rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
          outStrides = computeAxisStrides verts (bsOutLabels meta)
          -- Contiguity flags for vectorized packB / pointer-hoisted packA / direct C stores
          aContigK =
            isNothing mLayA
              && length (bsM meta) <= 1
              && length (bsK meta) <= 1
              && (null (bsK meta) || IM.findWithDefault 0 (headDef 0 (bsK meta)) lhsStrides == 1)
          aStrideM =
            if null (bsM meta)
              then 0
              else IM.findWithDefault kDim (headDef 0 (bsM meta)) lhsStrides
          bContigN =
            isNothing mLayB
              && length (bsK meta) <= 1
              && length (bsN meta) <= 1
              && (null (bsN meta) || IM.findWithDefault 0 (headDef 0 (bsN meta)) rhsStrides == 1)
          bStrideK =
            if null (bsK meta)
              then 0
              else IM.findWithDefault nDim (headDef 0 (bsK meta)) rhsStrides
          cContig =
            isNothing mLayC
              && length (bsM meta) <= 1
              && length (bsN meta) <= 1
              && (null (bsN meta) || IM.findWithDefault 0 (headDef 0 (bsN meta)) outStrides == 1)
          cStrideM =
            if null (bsM meta)
              then 0
              else IM.findWithDefault nDim (headDef 0 (bsM meta)) outStrides
          totalWork = bDim * mDim * nDim * kDim
          doPar = usePar && numCores >= 2 && totalWork >= max 16384 (parThresh * 16)
          nIrTotal = (mDim + mr - 1) `div` mr
          mcPanels = max 1 (mc `div` mr)
          ncPad = ((nc + nr - 1) `div` nr) * nr
          nNcTiles = (nDim + nc - 1) `div` nc
          nKcTiles = (kDim + kc - 1) `div` kc

      -- Shared-L3 multi-core BLIS macro-kernel for contiguous-N output C (99% GEMM / batched GEMM).
      -- Packs B ONCE per (JC, PC) in parallel across all physical cores into shared L3 packB,
      -- then parallelizes the macro-kernel across physical cores over M micro-panels (or N
      -- micro-panels for skinny-M shapes), with each core keeping its private packA in L2!
      let runSharedL3Batch ::
            forall m0 e0.
            ( CmdParSIMDWorker m0 e0,
              Num (e0 a),
              JanusTyped e0 (SIMDVector e0 v a),
              ExpSIMDVec e0 v a,
              ExpSIMDArith e0 v a,
              ExpSIMDFloat e0 v a,
              CmdSIMDMem m0 e0 v a
            ) =>
            Bool -> -- parallelize inside this batch?
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 -> -- bIdx
            m0 ()
          runSharedL3Batch parInner lP rP oP bIdx =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let mE = fromIntegral mDim :: e0 Int64
                    nE = fromIntegral nDim :: e0 Int64
                    kE = fromIntegral kDim :: e0 Int64
                    kcE = fromIntegral kc :: e0 Int64
                    ncE = fromIntegral nc :: e0 Int64
                    nrE = fromIntegral nr :: e0 Int64
                    numCoresE = fromIntegral numCores :: e0 Int64
                    minI x y = ifThenElse (x `lt` y) x y
                    aBatchOff = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                    bBatchOff = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                    cBatchOff = linearizeComposite verts (bsBatch meta) outStrides bIdx
                let packAPerCoreElems = mcPanels * mr * kc
                    nPackASlots = if parInner then numCores else 1
                withPanelBuffer @a (kc * ncPad) $ \packB ->
                  withPanelBuffer @a (nPackASlots * packAPerCoreElems) $ \packAAllBuf ->
                    -- Loop 5 (JC): iterate over N macro-tiles
                    rangeM 0 (fromIntegral nNcTiles) $ \jcIdx -> do
                      let j0 = jcIdx * ncE
                          curNc = minI ncE (nE - j0)
                          nJr = (curNc + nrE - 1) `quotient` nrE
                      -- Loop 4 (PC): iterate over K strips
                      rangeM 0 (fromIntegral nKcTiles) $ \pcIdx -> do
                        let p0 = pcIdx * kcE
                            curKc = minI kcE (kE - p0)
                            packBWorker ::
                              forall mw ew.
                              ( CmdParSIMDWorker mw ew,
                                Num (ew a),
                                JanusTyped ew (SIMDVector ew v a),
                                CmdSIMDMem mw ew v a
                              ) =>
                              ew (Ptr a) ->
                              ew (Ptr a) ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              mw ()
                            packBWorker wR wPackB wBBatch wP0 wJ0 wCurKc wCurNc npLo npHi =
                              let readBW kI nI =
                                    let off =
                                          wBBatch
                                            + linearizeComposite verts (bsK meta) rhsStrides kI
                                            + linearizeComposite verts (bsN meta) rhsStrides nI
                                     in readPtrWithLayout mLayB wR off
                               in packBPanelRangeSIMD
                                    (Proxy @v)
                                    0
                                    bContigN
                                    bStrideK
                                    wBBatch
                                    wR
                                    wCurKc
                                    wCurNc
                                    wP0
                                    wJ0
                                    npLo
                                    npHi
                                    readBW
                                    wPackB
                        -- 1. Pack shared packB (parallelize when >= 512 KB to avoid MESI forwarding overhead on small panels)
                        if parInner && kc * nc * elemBytes >= 524288
                          then do
                            let packGrain =
                                  let g = (nJr + numCoresE - 1) `quotient` numCoresE
                                   in ifThenElse (g `lt` 1) 1 g
                                pArgs =
                                  LACons rP
                                    ( LACons packB
                                        ( LACons bBatchOff
                                            ( LACons p0
                                                ( LACons j0
                                                    (LACons curKc (LACons curNc LANil))
                                                )
                                            )
                                        )
                                    )
                            parallelForRangeSIMDM "tensor_blis_packb" 0 nJr packGrain pArgs $
                              \_ npLo npHi (LACons wR (LACons wPB (LACons wBB (LACons wP0 (LACons wJ0 (LACons wKC (LACons wNC LANil))))))) ->
                                case shape of
                                  BLISFloat16 -> packBWorker wR wPB wBB wP0 wJ0 wKC wNC npLo npHi
                                  BLISFloat8 -> packBWorker wR wPB wBB wP0 wJ0 wKC wNC npLo npHi
                                  BLISFloat4 -> packBWorker wR wPB wBB wP0 wJ0 wKC wNC npLo npHi
                                  BLISDouble8 -> packBWorker wR wPB wBB wP0 wJ0 wKC wNC npLo npHi
                                  BLISDouble4 -> packBWorker wR wPB wBB wP0 wJ0 wKC wNC npLo npHi
                                  BLISDouble2 -> packBWorker wR wPB wBB wP0 wJ0 wKC wNC npLo npHi
                          else packBWorker rP packB bBatchOff p0 j0 curKc curNc 0 nJr

                        -- 2. Macro-kernel over M micro-panels [irLo .. irHi) using pre-allocated
                        -- worker-private L2 packA slice (ZERO malloc/free inside JC/PC!)
                        let runMacroSliceM ::
                              forall mw ew.
                              ( CmdParSIMDWorker mw ew,
                                Num (ew a),
                                JanusTyped ew (SIMDVector ew v a),
                                ExpSIMDVec ew v a,
                                ExpSIMDArith ew v a,
                                ExpSIMDFloat ew v a,
                                CmdSIMDMem mw ew v a
                              ) =>
                              Bool ->
                              ew (Ptr a) ->
                              ew (Ptr a) ->
                              ew (Ptr a) ->
                              ew (Ptr a) ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              mw ()
                            runMacroSliceM accFlag wL wPackA wPackB wO wABatch wCBatch wP0 wJ0 wCurKc wCurNc wNJr irLo irHi =
                              withJanusType @a @ew $
                                withJanusType @Int64 @ew $ do
                                  let mEW = fromIntegral mDim :: ew Int64
                                      mrEW = fromIntegral mr :: ew Int64
                                      nrEW = fromIntegral nr :: ew Int64
                                      cStrideEW = fromIntegral cStrideM :: ew Int64
                                      mcPEW = fromIntegral mcPanels :: ew Int64
                                      minW x y = ifThenElse (x `lt` y) x y
                                      nTotalIr = irHi - irLo
                                      nMcChunks = (nTotalIr + mcPEW - 1) `quotient` mcPEW
                                      readAW mI kI =
                                        let off =
                                              wABatch
                                                + linearizeComposite verts (bsM meta) lhsStrides mI
                                                + linearizeComposite verts (bsK meta) lhsStrides kI
                                         in readPtrWithLayout mLayA wL off
                                  rangeM 0 nMcChunks $ \icChunk -> do
                                    let cIrLo = irLo + icChunk * mcPEW
                                        cIrHi = minW irHi (cIrLo + mcPEW)
                                        nChunkIr = cIrHi - cIrLo
                                    packAPanelRange
                                      mr
                                      0
                                      aContigK
                                      aStrideM
                                      wABatch
                                      wL
                                      mEW
                                      wCurKc
                                      wP0
                                      cIrLo
                                      cIrHi
                                      readAW
                                      wPackA
                                    -- Interior full-tile specialization: zero runtime isFullTile check
                                    -- and zero stack spill buffer on all full MR x NR tiles!
                                    let fullNJr = wCurNc `quotient` nrEW
                                        fullMTiles = mEW `quotient` mrEW
                                        fullIrHi = minW cIrHi fullMTiles
                                        fullChunkIr = ifThenElse (fullIrHi `gt` cIrLo) (fullIrHi - cIrLo) 0
                                    rangeM 0 fullNJr $ \jrIdx -> do
                                      let jr = jrIdx * nrEW
                                          bPanelPtr = ptrIndex wPackB (jrIdx * nrEW * wCurKc)
                                      rangeM 0 fullChunkIr $ \locIr -> do
                                        let irIdx = cIrLo + locIr
                                            iRow = irIdx * mrEW
                                            aPanelPtr = ptrIndex wPackA (locIr * mrEW * wCurKc)
                                            cPtr = ptrIndex wO (wCBatch + iRow * cStrideEW + (wJ0 + jr))
                                        blisSimdMicroKernel
                                          (Proxy @v)
                                          mr
                                          unrollK
                                          prefDist
                                          wCurKc
                                          mrEW
                                          nrEW
                                          aPanelPtr
                                          bPanelPtr
                                          cPtr
                                          cStrideEW
                                          accFlag
                                          True
                                      -- M-boundary tail for full N columns
                                      rangeM fullChunkIr nChunkIr $ \locIr -> do
                                        let irIdx = cIrLo + locIr
                                            iRow = irIdx * mrEW
                                            curMr = minW mrEW (mEW - iRow)
                                            aPanelPtr = ptrIndex wPackA (locIr * mrEW * wCurKc)
                                            cPtr = ptrIndex wO (wCBatch + iRow * cStrideEW + (wJ0 + jr))
                                        blisSimdMicroKernel
                                          (Proxy @v)
                                          mr
                                          unrollK
                                          prefDist
                                          wCurKc
                                          curMr
                                          nrEW
                                          aPanelPtr
                                          bPanelPtr
                                          cPtr
                                          cStrideEW
                                          accFlag
                                          False
                                    -- N-boundary tail across all M panels
                                    rangeM fullNJr wNJr $ \jrIdx -> do
                                      let jr = jrIdx * nrEW
                                          curNr = minW nrEW (wCurNc - jr)
                                          bPanelPtr = ptrIndex wPackB (jrIdx * nrEW * wCurKc)
                                      rangeM 0 nChunkIr $ \locIr -> do
                                        let irIdx = cIrLo + locIr
                                            iRow = irIdx * mrEW
                                            curMr = minW mrEW (mEW - iRow)
                                            aPanelPtr = ptrIndex wPackA (locIr * mrEW * wCurKc)
                                            cPtr = ptrIndex wO (wCBatch + iRow * cStrideEW + (wJ0 + jr))
                                        blisSimdMicroKernel
                                          (Proxy @v)
                                          mr
                                          unrollK
                                          prefDist
                                          wCurKc
                                          curMr
                                          curNr
                                          aPanelPtr
                                          bPanelPtr
                                          cPtr
                                          cStrideEW
                                          accFlag
                                          False

                            -- Skinny-M macro-kernel parallelized over N micro-panels [jrLo .. jrHi)
                            runMacroSliceN ::
                              forall mw ew.
                              ( CmdParSIMDWorker mw ew,
                                Num (ew a),
                                JanusTyped ew (SIMDVector ew v a),
                                ExpSIMDVec ew v a,
                                ExpSIMDArith ew v a,
                                ExpSIMDFloat ew v a,
                                CmdSIMDMem mw ew v a
                              ) =>
                              Bool ->
                              ew (Ptr a) ->
                              ew (Ptr a) ->
                              ew (Ptr a) ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              ew Int64 ->
                              mw ()
                            runMacroSliceN accFlag wPackA wPackB wO wCBatch wJ0 wCurKc wCurNc jrLo jrHi =
                              withJanusType @a @ew $
                                withJanusType @Int64 @ew $ do
                                  let mEW = fromIntegral mDim :: ew Int64
                                      mrEW = fromIntegral mr :: ew Int64
                                      nrEW = fromIntegral nr :: ew Int64
                                      cStrideEW = fromIntegral cStrideM :: ew Int64
                                      minW x y = ifThenElse (x `lt` y) x y
                                      fullNJr = wCurNc `quotient` nrEW
                                      fullJrHi = minW jrHi fullNJr
                                      fullIrCnt = minW (fromIntegral nIrTotal) (mEW `quotient` mrEW)
                                  rangeM jrLo fullJrHi $ \jrIdx -> do
                                    let jr = jrIdx * nrEW
                                        bPanelPtr = ptrIndex wPackB (jrIdx * nrEW * wCurKc)
                                    rangeM 0 fullIrCnt $ \irIdx -> do
                                      let iRow = irIdx * mrEW
                                          aPanelPtr = ptrIndex wPackA (irIdx * mrEW * wCurKc)
                                          cPtr = ptrIndex wO (wCBatch + iRow * cStrideEW + (wJ0 + jr))
                                      blisSimdMicroKernel
                                        (Proxy @v)
                                        mr
                                        unrollK
                                        prefDist
                                        wCurKc
                                        mrEW
                                        nrEW
                                        aPanelPtr
                                        bPanelPtr
                                        cPtr
                                        cStrideEW
                                        accFlag
                                        True
                                    rangeM fullIrCnt (fromIntegral nIrTotal) $ \irIdx -> do
                                      let iRow = irIdx * mrEW
                                          curMr = minW mrEW (mEW - iRow)
                                          aPanelPtr = ptrIndex wPackA (irIdx * mrEW * wCurKc)
                                          cPtr = ptrIndex wO (wCBatch + iRow * cStrideEW + (wJ0 + jr))
                                      blisSimdMicroKernel
                                        (Proxy @v)
                                        mr
                                        unrollK
                                        prefDist
                                        wCurKc
                                        curMr
                                        nrEW
                                        aPanelPtr
                                        bPanelPtr
                                        cPtr
                                        cStrideEW
                                        accFlag
                                        False
                                  let tailJrLo = ifThenElse (jrLo `gt` fullJrHi) jrLo fullJrHi
                                  rangeM tailJrLo jrHi $ \jrIdx -> do
                                    let jr = jrIdx * nrEW
                                        curNr = minW nrEW (wCurNc - jr)
                                        bPanelPtr = ptrIndex wPackB (jrIdx * nrEW * wCurKc)
                                    rangeM 0 (fromIntegral nIrTotal) $ \irIdx -> do
                                      let iRow = irIdx * mrEW
                                          curMr = minW mrEW (mEW - iRow)
                                          aPanelPtr = ptrIndex wPackA (irIdx * mrEW * wCurKc)
                                          cPtr = ptrIndex wO (wCBatch + iRow * cStrideEW + (wJ0 + jr))
                                      blisSimdMicroKernel
                                        (Proxy @v)
                                        mr
                                        unrollK
                                        prefDist
                                        wCurKc
                                        curMr
                                        curNr
                                        aPanelPtr
                                        bPanelPtr
                                        cPtr
                                        cStrideEW
                                        accFlag
                                        False

                            dispatchMacro :: Bool -> m0 ()
                            dispatchMacro accFlag =
                              if parInner && nIrTotal >= numCores
                                then do
                                  let mGrain = fromIntegral (max 1 ((nIrTotal + numCores - 1) `div` numCores)) :: e0 Int64
                                      mArgs =
                                        LACons lP
                                          ( LACons packAAllBuf
                                              ( LACons packB
                                                  ( LACons oP
                                                      ( LACons aBatchOff
                                                          ( LACons cBatchOff
                                                              ( LACons p0
                                                                  ( LACons j0
                                                                      (LACons curKc (LACons curNc (LACons nJr LANil)))
                                                                  )
                                                              )
                                                          )
                                                      )
                                                  )
                                              )
                                          )
                                  parallelForRangeSIMDM "tensor_blis_m" 0 (fromIntegral nIrTotal) mGrain mArgs $
                                    \wid irLo irHi (LACons wL (LACons wPABuf (LACons wPB (LACons wO (LACons wAB (LACons wCB (LACons wP0 (LACons wJ0 (LACons wKC (LACons wNC (LACons wNJr LANil))))))))))) ->
                                      let wid64 = toIntegral wid `remainder` fromIntegral nPackASlots
                                          wPackA = ptrIndex wPABuf (wid64 * fromIntegral packAPerCoreElems)
                                       in case shape of
                                            BLISFloat16 -> runMacroSliceM accFlag wL wPackA wPB wO wAB wCB wP0 wJ0 wKC wNC wNJr irLo irHi
                                            BLISFloat8 -> runMacroSliceM accFlag wL wPackA wPB wO wAB wCB wP0 wJ0 wKC wNC wNJr irLo irHi
                                            BLISFloat4 -> runMacroSliceM accFlag wL wPackA wPB wO wAB wCB wP0 wJ0 wKC wNC wNJr irLo irHi
                                            BLISDouble8 -> runMacroSliceM accFlag wL wPackA wPB wO wAB wCB wP0 wJ0 wKC wNC wNJr irLo irHi
                                            BLISDouble4 -> runMacroSliceM accFlag wL wPackA wPB wO wAB wCB wP0 wJ0 wKC wNC wNJr irLo irHi
                                            BLISDouble2 -> runMacroSliceM accFlag wL wPackA wPB wO wAB wCB wP0 wJ0 wKC wNC wNJr irLo irHi
                                else
                                  if parInner && nIrTotal < numCores
                                    then do
                                      let readA0 mI kI =
                                            let off =
                                                  aBatchOff
                                                    + linearizeComposite verts (bsM meta) lhsStrides mI
                                                    + linearizeComposite verts (bsK meta) lhsStrides kI
                                             in readPtrWithLayout mLayA lP off
                                      packAPanelRange mr 0 aContigK aStrideM aBatchOff lP mE curKc p0 0 (fromIntegral nIrTotal) readA0 packAAllBuf
                                      let nGrain =
                                            let g = (nJr + numCoresE - 1) `quotient` numCoresE
                                             in ifThenElse (g `lt` 1) 1 g
                                          nArgs =
                                            LACons packAAllBuf
                                              ( LACons packB
                                                  ( LACons oP
                                                      ( LACons cBatchOff
                                                          (LACons j0 (LACons curKc (LACons curNc LANil)))
                                                      )
                                                  )
                                              )
                                      parallelForRangeSIMDM "tensor_blis_n" 0 nJr nGrain nArgs $
                                        \_ jrLo jrHi (LACons wPA (LACons wPB (LACons wO (LACons wCB (LACons wJ0 (LACons wKC (LACons wNC LANil))))))) ->
                                          case shape of
                                            BLISFloat16 -> runMacroSliceN accFlag wPA wPB wO wCB wJ0 wKC wNC jrLo jrHi
                                            BLISFloat8 -> runMacroSliceN accFlag wPA wPB wO wCB wJ0 wKC wNC jrLo jrHi
                                            BLISFloat4 -> runMacroSliceN accFlag wPA wPB wO wCB wJ0 wKC wNC jrLo jrHi
                                            BLISDouble8 -> runMacroSliceN accFlag wPA wPB wO wCB wJ0 wKC wNC jrLo jrHi
                                            BLISDouble4 -> runMacroSliceN accFlag wPA wPB wO wCB wJ0 wKC wNC jrLo jrHi
                                            BLISDouble2 -> runMacroSliceN accFlag wPA wPB wO wCB wJ0 wKC wNC jrLo jrHi
                                    else runMacroSliceM accFlag lP packAAllBuf packB oP aBatchOff cBatchOff p0 j0 curKc curNc nJr 0 (fromIntegral nIrTotal)

                        ifThenElseM_
                          (pcIdx `eq` 0)
                          (dispatchMacro False)
                          (dispatchMacro True)

      -- Fallback for non-contiguous multi-axis N output C (stages through mc x nc buffer)
      let runNonContigBatch ::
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
          runNonContigBatch lP rP oP jobLo jobHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let mcPad = ((mc + mr - 1) `div` mr) * mr
                    mE = fromIntegral mDim :: e0 Int64
                    nE = fromIntegral nDim :: e0 Int64
                    kE = fromIntegral kDim :: e0 Int64
                    mcE = fromIntegral mc :: e0 Int64
                    kcE = fromIntegral kc :: e0 Int64
                    ncE = fromIntegral nc :: e0 Int64
                    mrE = fromIntegral mr :: e0 Int64
                    nrE = fromIntegral nr :: e0 Int64
                    nMcTiles = (mDim + mc - 1) `div` mc
                    nMcE = fromIntegral nMcTiles :: e0 Int64
                    minI x y = ifThenElse (x `lt` y) x y
                withPanelBuffer @a (mcPad * kc) $ \packA ->
                  withPanelBuffer @a (kc * ncPad) $ \packB ->
                    withPanelBuffer @a (mc * nc) $ \cStage ->
                      rangeM jobLo jobHi $ \job -> do
                        let bIdx = job `quotient` nMcE
                            icIdx = job `remainder` nMcE
                            i0 = icIdx * mcE
                            curMc = minI mcE (mE - i0)
                            aBatchOff = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                            bBatchOff = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                            cBatchOff = linearizeComposite verts (bsBatch meta) outStrides bIdx
                            readA mI kI =
                              readPtrWithLayout mLayA lP (aBatchOff + linearizeComposite verts (bsM meta) lhsStrides mI + linearizeComposite verts (bsK meta) lhsStrides kI)
                            readB kI nI =
                              readPtrWithLayout mLayB rP (bBatchOff + linearizeComposite verts (bsK meta) rhsStrides kI + linearizeComposite verts (bsN meta) rhsStrides nI)
                        rangeM 0 (fromIntegral nNcTiles) $ \jcIdx -> do
                          let j0 = jcIdx * ncE
                              curNc = minI ncE (nE - j0)
                              nJr = (curNc + nrE - 1) `quotient` nrE
                              nIr = (curMc + mrE - 1) `quotient` mrE
                          rangeM 0 (fromIntegral nKcTiles) $ \pcIdx -> do
                            let p0 = pcIdx * kcE
                                curKc = minI kcE (kE - p0)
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
                                      blisSimdMicroKernel (Proxy @v) mr unrollK prefDist curKc curMr curNr aPanelPtr bPanelPtr (ptrIndex cStage (ir * curNc + jr)) curNc accFlag False
                            ifThenElseM_ (pcIdx `eq` 0) (emitMicro False) (emitMicro True)
                          rangeM 0 curMc $ \r ->
                            rangeM 0 curNc $ \c -> do
                              val <- peekElemOff cStage (r * curNc + c)
                              let outOff =
                                    cBatchOff
                                      + linearizeComposite verts (bsM meta) outStrides (i0 + r)
                                      + linearizeComposite verts (bsN meta) outStrides (j0 + c)
                              writePtrWithLayout mLayC oP val outOff

      let dispatchNC ::
            forall m0 e0.
            (CmdParSIMDWorker m0 e0) =>
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          dispatchNC wL wR wO lo hi = case shape of
            BLISFloat16 -> runNonContigBatch wL wR wO lo hi
            BLISFloat8 -> runNonContigBatch wL wR wO lo hi
            BLISFloat4 -> runNonContigBatch wL wR wO lo hi
            BLISDouble8 -> runNonContigBatch wL wR wO lo hi
            BLISDouble4 -> runNonContigBatch wL wR wO lo hi
            BLISDouble2 -> runNonContigBatch wL wR wO lo hi

      if not cContig
        then
          let nMcTiles = (mDim + mc - 1) `div` mc
              totalJobs = bDim * nMcTiles
           in if doPar && totalJobs >= 2
                then do
                  let grain = fromIntegral (max 1 ((totalJobs + numCores - 1) `div` numCores)) :: e Int64
                      args = LACons lhsPtr (LACons rhsPtr (LACons outPtr LANil))
                  parallelForRangeSIMDM "tensor_blis_nc" 0 (fromIntegral totalJobs) grain args $
                    \_ lo hi (LACons wL (LACons wR (LACons wO LANil))) ->
                      dispatchNC wL wR wO lo hi
                else dispatchNC lhsPtr rhsPtr outPtr 0 (fromIntegral totalJobs)
        else
          if doPar && bDim >= numCores
            then do
              -- Large batch count: parallelize across batches (zero inter-core sync per K-tile!)
              let bGrain = fromIntegral (max 1 ((bDim + numCores - 1) `div` numCores)) :: e Int64
                  bArgs = LACons lhsPtr (LACons rhsPtr (LACons outPtr LANil))
              parallelForRangeSIMDM "tensor_blis_batch" 0 (fromIntegral bDim) bGrain bArgs $
                \_ bLo bHi (LACons wL (LACons wR (LACons wO LANil))) ->
                  rangeM bLo bHi $ \bIdx ->
                    case shape of
                      BLISFloat16 -> runSharedL3Batch False wL wR wO bIdx
                      BLISFloat8 -> runSharedL3Batch False wL wR wO bIdx
                      BLISFloat4 -> runSharedL3Batch False wL wR wO bIdx
                      BLISDouble8 -> runSharedL3Batch False wL wR wO bIdx
                      BLISDouble4 -> runSharedL3Batch False wL wR wO bIdx
                      BLISDouble2 -> runSharedL3Batch False wL wR wO bIdx
            else
              rangeM 0 (fromIntegral bDim) $ \bIdx ->
                case shape of
                  BLISFloat16 -> runSharedL3Batch doPar lhsPtr rhsPtr outPtr bIdx
                  BLISFloat8 -> runSharedL3Batch doPar lhsPtr rhsPtr outPtr bIdx
                  BLISFloat4 -> runSharedL3Batch doPar lhsPtr rhsPtr outPtr bIdx
                  BLISDouble8 -> runSharedL3Batch doPar lhsPtr rhsPtr outPtr bIdx
                  BLISDouble4 -> runSharedL3Batch doPar lhsPtr rhsPtr outPtr bIdx
                  BLISDouble2 -> runSharedL3Batch doPar lhsPtr rhsPtr outPtr bIdx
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
  lowerBLISContractGenericWithLayouts
    usePar
    parThresh
    mSched
    pSR
    verts
    meta
    Nothing
    Nothing
    Nothing
    lhsPtr
    rhsPtr
    outPtr

-- | Layout-aware variant of 'lowerBLISContractGeneric'.
lowerBLISContractGenericWithLayouts ::
  forall sr a m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  Bool ->
  Int ->
  Maybe CPUMicroSchedule ->
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Maybe (TensorLayout, [Int]) ->
  Maybe (TensorLayout, [Int]) ->
  Maybe (TensorLayout, [Int]) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerBLISContractGenericWithLayouts usePar parThresh mSched pSR verts meta mLayA mLayB mLayC lhsPtr rhsPtr outPtr =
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
                      writePtrWithLayout
                        mLayC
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
                        accRef <- newRef =<< readPtrWithLayout mLayC oP cOff
                        rangeHintM kHint p0 pHi $ \k -> do
                          va <- readPtrWithLayout mLayA lP (aBase + linearizeComposite verts (bsK meta) lhsStrides k)
                          vb <- readPtrWithLayout mLayB rP (bNBase + linearizeComposite verts (bsK meta) rhsStrides k)
                          cur <- readRef accRef
                          writeRef accRef (semiringFMA pSR cur va vb)
                        fin <- readRef accRef
                        writePtrWithLayout mLayC oP fin cOff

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
  Int -> -- physical core count
  Int -> -- tile size T (clamped to <= 16 for padded stack-staged L1 buffer)
  Int -> -- src rows (dst cols)
  Int -> -- src cols (dst rows)
  e (Ptr a) -> -- src
  e (Ptr a) -> -- dst
  m ()
lowerTiledTransposeCPU usePar parThresh numCores0 tile0 rows cols srcPtr dstPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let numCores = max 1 numCores0
          t = max 4 (min 32 tile0)
          nRowTiles = (rows + t - 1) `div` t
          nColTiles = (cols + t - 1) `div` t
          totalElems = rows * cols
          doPar = usePar && numCores >= 2 && totalElems >= max 4096 parThresh && nRowTiles >= 2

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
          let grain = fromIntegral (max 1 ((nRowTiles + numCores - 1) `div` numCores)) :: e Int64
              args = LACons srcPtr (LACons dstPtr LANil)
          parallelForRangeM "tensor_tiled_transpose" 0 (fromIntegral nRowTiles) grain args $
            \_ lo hi (LACons wS (LACons wD LANil)) ->
              runTileRows wS wD lo hi
        else runTileRows srcPtr dstPtr 0 (fromIntegral nRowTiles)

--------------------------------------------------------------------------------
-- 5. Work-Efficient O(N) 2-Pass Reduce-Then-Scan Parallel Prefix Scan
--------------------------------------------------------------------------------

-- | Work-efficient \(O(N)\) 2-pass reduce-then-scan parallel inclusive prefix
-- scan over ANY open-world (possibly non-commutative) 'TensorMonoid'.
--
-- Cuts memory traffic from @4N@ (3-pass full intermediate buffer) down to
-- @~2.5N@ across @P = numCores@ physical-core chunks:
-- 1. **Pass 1 (Parallel)**: Chunk @0@ scans @src[0..cSz)@ directly into @dst@
--    and saves @blkTot[0]@; chunks @1..P-2@ reduce in registers ONLY (zero
--    writes to DRAM!) into @blkTot[c]@.
-- 2. **Pass 2 (Serial over @P <= 32@)**: Exclusive prefix of @blkTot@.
-- 3. **Pass 3 (Parallel over chunks @1..P-1@)**: Scans @src[c*cSz..)@
--    starting from @blkTot[c]@ directly into @dst@!
lowerTwoPassAssocScanCPU ::
  forall op a m e.
  (CmdParWorker m e, TensorMonoid op a) =>
  Proxy op ->
  Int -> -- physical core count
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  Int ->
  m ()
lowerTwoPassAssocScanCPU pOp numCores0 srcPtr dstPtr extraBuf nElems =
  withJanusType @a @e $
    withJanusType @(MonoidAcc op a) @e $
      withJanusType @Int64 @e $ do
        let nChunks = max 2 (min 32 (min (max 2 numCores0) (nElems `div` 256)))
            chunkSz = (nElems + nChunks - 1) `div` nChunks
            actualChunks = (nElems + chunkSz - 1) `div` chunkSz
            blkTot = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr (MonoidAcc op a))

        -- Pass 1: Chunk 0 scans directly to dst; chunks 1..(P-2) reduce in registers only!
        let args1 = LACons srcPtr (LACons dstPtr (LACons blkTot LANil))
        parallelForRangeM "tensor_scan_p1" 0 (fromIntegral (actualChunks - 1)) 1 args1 $
          \(_ :: e0 Int32) cLo cHi (LACons wSrc (LACons wDst (LACons wTot LANil))) ->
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
                    accRef <- newRef (monoidEmpty pOp (Proxy @a))
                    ifThenElseM_
                      (c `eq` 0)
                      ( rangeHintM hint iLo iHi $ \i -> do
                          x <- peekElemOff wSrc i
                          cur <- readRef accRef
                          let nxt = monoidCombine @op @a pOp cur (monoidInject @op @a pOp x)
                          writeRef accRef nxt
                          pokeElemOff wDst (monoidFinalize @op @a pOp nxt) i
                      )
                      ( rangeHintM hint iLo iHi $ \i -> do
                          x <- peekElemOff wSrc i
                          cur <- readRef accRef
                          writeRef accRef (monoidCombine @op @a pOp cur (monoidInject @op @a pOp x))
                      )
                    fin <- readRef accRef
                    pokeElemOff wTot fin c

        -- Pass 2: Serial exclusive prefix over actualChunks <= 32 totals
        runRef <- newRef (monoidEmpty pOp (Proxy @a))
        rangeM 0 (fromIntegral (actualChunks - 1)) $ \c -> do
          tot <- peekElemOff blkTot c
          prev <- readRef runRef
          let nxt = monoidCombine @op @a pOp prev tot
          pokeElemOff blkTot nxt (c + 1)
          writeRef runRef nxt

        -- Pass 3: Parallel direct scan of chunks 1..(P-1) seeded with blkTot[c] -> dstPtr
        let args3 = LACons srcPtr (LACons blkTot (LACons dstPtr LANil))
        parallelForRangeM "tensor_scan_p3" 1 (fromIntegral actualChunks) 1 args3 $
          \(_ :: e0 Int32) cLo cHi (LACons wSrc (LACons wOff (LACons wDst LANil))) ->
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
                    accRef <- newRef prefix
                    rangeHintM hint iLo iHi $ \i -> do
                      x <- peekElemOff wSrc i
                      cur <- readRef accRef
                      let nxt = monoidCombine @op @a pOp cur (monoidInject @op @a pOp x)
                      writeRef accRef nxt
                      pokeElemOff wDst (monoidFinalize @op @a pOp nxt) i

--------------------------------------------------------------------------------
-- 6. Level-1 & Level-2 BLIS SIMD Contractions (DOT, GEMV, GEVM, TRACE)
--------------------------------------------------------------------------------

runBLISDotReal ::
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
    ExpSIMDReduce e v a,
    CmdSIMDMem m e v a
  ) =>
  BLISShape v a ->
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
runBLISDotReal shape usePar parThresh numCores verts meta kDim lhsPtr rhsPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let vInt = fromIntegral (natVal (Proxy @v)) :: Int
          lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
          rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
          kAx = case bsK meta of (k0 : _) -> k0; [] -> 0
          aStride = IM.findWithDefault 1 kAx lhsStrides
          bStride = IM.findWithDefault 1 kAx rhsStrides
          contig = aStride == 1 && bStride == 1
          doPar = usePar && numCores >= 2 && kDim >= max 16384 (parThresh * 16) && contig
          runSlice ::
            forall m0 e0.
            ( CmdParSIMDWorker m0 e0,
              Num (e0 a),
              JanusTyped e0 (SIMDVector e0 v a),
              ExpSIMDVec e0 v a,
              ExpSIMDArith e0 v a,
              ExpSIMDFloat e0 v a,
              ExpSIMDReduce e0 v a,
              CmdSIMDMem m0 e0 v a
            ) =>
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 (e0 a)
          runSlice lP rP lo hi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let vE0 = fromIntegral vInt :: e0 Int64
                    len = hi - lo
                    nVec = len `quotient` vE0
                    vecEnd = lo + nVec * vE0
                accV <- newRef (vzero @e0 @v @a)
                rangeHintM (LoopHint (Just 4) True 1) 0 nVec $ \q -> do
                  let idx = lo + q * vE0
                  va <- vload @m0 @e0 @v @a (ptrIndex lP idx)
                  vb <- vload @m0 @e0 @v @a (ptrIndex rP idx)
                  cur <- readRef accV
                  writeRef accV (vfma va vb cur)
                vFin <- readRef accV
                sRef <- newRef (vreduceAdd vFin)
                rangeM vecEnd hi $ \k -> do
                  va <- peekElemOff lP k
                  vb <- peekElemOff rP k
                  cur <- readRef sRef
                  writeRef sRef (cur + va * vb)
                readRef sRef
          runChunkRange ::
            forall m0 e0.
            ( CmdParSIMDWorker m0 e0,
              Num (e0 a),
              JanusTyped e0 (SIMDVector e0 v a),
              ExpSIMDVec e0 v a,
              ExpSIMDArith e0 v a,
              ExpSIMDFloat e0 v a,
              ExpSIMDReduce e0 v a,
              CmdSIMDMem m0 e0 v a
            ) =>
            Int ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runChunkRange cSz lP rP pP cLo cHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let kE0 = fromIntegral kDim :: e0 Int64
                    cSz0 = fromIntegral cSz :: e0 Int64
                rangeM cLo cHi $ \c -> do
                  let lo = c * cSz0
                      hiRaw = lo + cSz0
                      hi = ifThenElse (hiRaw `lt` kE0) hiRaw kE0
                  s <- runSlice lP rP lo hi
                  pokeElemOff pP s c
      if not contig
        then do
          sRef <- newRef 0
          let aS = fromIntegral aStride :: e Int64
              bS = fromIntegral bStride :: e Int64
          rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
            va <- peekElemOff lhsPtr (k * aS)
            vb <- peekElemOff rhsPtr (k * bS)
            cur <- readRef sRef
            writeRef sRef (cur + va * vb)
          s <- readRef sRef
          pokeElemOff outPtr s 0
        else
          if doPar
            then do
              let nChunks = min 32 (max 2 numCores)
                  chunkSz = (kDim + nChunks - 1) `div` nChunks
                  actualC = (kDim + chunkSz - 1) `div` chunkSz
              withPanelBuffer @a actualC $ \partBuf -> do
                let pArgs = LACons lhsPtr (LACons rhsPtr (LACons partBuf LANil))
                parallelForRangeSIMDM "tensor_blis_dot" 0 (fromIntegral actualC) 1 pArgs $
                  \_ cLo cHi (LACons wL (LACons wR (LACons wP LANil))) ->
                    case shape of
                      BLISFloat16 -> runChunkRange chunkSz wL wR wP cLo cHi
                      BLISFloat8 -> runChunkRange chunkSz wL wR wP cLo cHi
                      BLISFloat4 -> runChunkRange chunkSz wL wR wP cLo cHi
                      BLISDouble8 -> runChunkRange chunkSz wL wR wP cLo cHi
                      BLISDouble4 -> runChunkRange chunkSz wL wR wP cLo cHi
                      BLISDouble2 -> runChunkRange chunkSz wL wR wP cLo cHi
                totRef <- newRef 0
                rangeM 0 (fromIntegral actualC) $ \c -> do
                  v <- peekElemOff partBuf c
                  cur <- readRef totRef
                  writeRef totRef (cur + v)
                tot <- readRef totRef
                pokeElemOff outPtr tot 0
            else do
              s <- runSlice lhsPtr rhsPtr 0 (fromIntegral kDim)
              pokeElemOff outPtr s 0

runBLISGemvReal ::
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
    ExpSIMDReduce e v a,
    CmdSIMDMem m e v a
  ) =>
  BLISShape v a ->
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Int ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
runBLISGemvReal shape usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let vInt = fromIntegral (natVal (Proxy @v)) :: Int
          lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
          rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
          outStrides = computeAxisStrides verts (bsOutLabels meta)
          mAx = case bsM meta of (x : _) -> x; [] -> -1
          kAx = case bsK meta of (x : _) -> x; [] -> -1
          aStrideM = IM.findWithDefault kDim mAx lhsStrides
          aStrideK = IM.findWithDefault 1 kAx lhsStrides
          xStrideK = IM.findWithDefault 1 kAx rhsStrides
          yStrideM = IM.findWithDefault 1 mAx outStrides
          fastContig = aStrideK == 1 && xStrideK == 1 && yStrideM == 1
          doPar = usePar && numCores >= 2 && mDim * kDim >= max 8192 (parThresh * 8) && mDim >= 4
          runRowRange ::
            forall m0 e0.
            ( CmdParSIMDWorker m0 e0,
              Num (e0 a),
              JanusTyped e0 (SIMDVector e0 v a),
              ExpSIMDVec e0 v a,
              ExpSIMDArith e0 v a,
              ExpSIMDFloat e0 v a,
              ExpSIMDReduce e0 v a,
              CmdSIMDMem m0 e0 v a
            ) =>
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runRowRange lP rP oP rLo rHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let vE0 = fromIntegral vInt :: e0 Int64
                    kE0 = fromIntegral kDim :: e0 Int64
                    aSM0 = fromIntegral aStrideM :: e0 Int64
                    aSK0 = fromIntegral aStrideK :: e0 Int64
                    xSK0 = fromIntegral xStrideK :: e0 Int64
                    ySM0 = fromIntegral yStrideM :: e0 Int64
                if fastContig
                  then do
                    let nVec = kE0 `quotient` vE0
                        kMain = nVec * vE0
                        nRows = rHi - rLo
                        nRow4 = nRows `quotient` 4
                        rMain = rLo + nRow4 * 4
                    -- 4-row unrolled SIMD dot product reusing each loaded x[k..k+V-1] across 4 rows!
                    rangeM 0 nRow4 $ \q -> do
                      let r0 = rLo + q * 4
                          p0 = ptrIndex lP (r0 * aSM0)
                          p1 = ptrIndex lP ((r0 + 1) * aSM0)
                          p2 = ptrIndex lP ((r0 + 2) * aSM0)
                          p3 = ptrIndex lP ((r0 + 3) * aSM0)
                      a0 <- newRef (vzero @e0 @v @a)
                      a1 <- newRef (vzero @e0 @v @a)
                      a2 <- newRef (vzero @e0 @v @a)
                      a3 <- newRef (vzero @e0 @v @a)
                      rangeHintM (LoopHint (Just 2) True 1) 0 nVec $ \kv -> do
                        let k = kv * vE0
                        xv <- vload @m0 @e0 @v @a (ptrIndex rP k)
                        v0 <- vload @m0 @e0 @v @a (ptrIndex p0 k)
                        v1 <- vload @m0 @e0 @v @a (ptrIndex p1 k)
                        v2 <- vload @m0 @e0 @v @a (ptrIndex p2 k)
                        v3 <- vload @m0 @e0 @v @a (ptrIndex p3 k)
                        c0 <- readRef a0
                        c1 <- readRef a1
                        c2 <- readRef a2
                        c3 <- readRef a3
                        writeRef a0 (vfma v0 xv c0)
                        writeRef a1 (vfma v1 xv c1)
                        writeRef a2 (vfma v2 xv c2)
                        writeRef a3 (vfma v3 xv c3)
                      s0 <- newRef . vreduceAdd =<< readRef a0
                      s1 <- newRef . vreduceAdd =<< readRef a1
                      s2 <- newRef . vreduceAdd =<< readRef a2
                      s3 <- newRef . vreduceAdd =<< readRef a3
                      rangeM kMain kE0 $ \k -> do
                        xk <- peekElemOff rP k
                        e0v <- peekElemOff p0 k
                        e1v <- peekElemOff p1 k
                        e2v <- peekElemOff p2 k
                        e3v <- peekElemOff p3 k
                        readRef s0 >>= \c -> writeRef s0 (c + e0v * xk)
                        readRef s1 >>= \c -> writeRef s1 (c + e1v * xk)
                        readRef s2 >>= \c -> writeRef s2 (c + e2v * xk)
                        readRef s3 >>= \c -> writeRef s3 (c + e3v * xk)
                      readRef s0 >>= \v -> pokeElemOff oP v r0
                      readRef s1 >>= \v -> pokeElemOff oP v (r0 + 1)
                      readRef s2 >>= \v -> pokeElemOff oP v (r0 + 2)
                      readRef s3 >>= \v -> pokeElemOff oP v (r0 + 3)
                    rangeM rMain rHi $ \r -> do
                      let pr = ptrIndex lP (r * aSM0)
                      av <- newRef (vzero @e0 @v @a)
                      rangeHintM (LoopHint (Just 2) True 1) 0 nVec $ \kv -> do
                        let k = kv * vE0
                        xv <- vload @m0 @e0 @v @a (ptrIndex rP k)
                        vr <- vload @m0 @e0 @v @a (ptrIndex pr k)
                        c <- readRef av
                        writeRef av (vfma vr xv c)
                      sr <- newRef . vreduceAdd =<< readRef av
                      rangeM kMain kE0 $ \k -> do
                        xk <- peekElemOff rP k
                        er <- peekElemOff pr k
                        readRef sr >>= \c -> writeRef sr (c + er * xk)
                      readRef sr >>= \v -> pokeElemOff oP v r
                  else
                    rangeM rLo rHi $ \r -> do
                      sr <- newRef 0
                      rangeHintM (LoopHint (Just 4) True 1) 0 kE0 $ \k -> do
                        va <- peekElemOff lP (r * aSM0 + k * aSK0)
                        vx <- peekElemOff rP (k * xSK0)
                        readRef sr >>= \c -> writeRef sr (c + va * vx)
                      readRef sr >>= \v -> pokeElemOff oP v (r * ySM0)
      if doPar
        then do
          let grain = fromIntegral (max 4 ((mDim + numCores * 2 - 1) `div` (numCores * 2))) :: e Int64
              pArgs = LACons lhsPtr (LACons rhsPtr (LACons outPtr LANil))
          parallelForRangeSIMDM "tensor_blis_gemv" 0 (fromIntegral mDim) grain pArgs $
            \_ lo hi (LACons wL (LACons wR (LACons wO LANil))) ->
              case shape of
                BLISFloat16 -> runRowRange wL wR wO lo hi
                BLISFloat8 -> runRowRange wL wR wO lo hi
                BLISFloat4 -> runRowRange wL wR wO lo hi
                BLISDouble8 -> runRowRange wL wR wO lo hi
                BLISDouble4 -> runRowRange wL wR wO lo hi
                BLISDouble2 -> runRowRange wL wR wO lo hi
        else runRowRange lhsPtr rhsPtr outPtr 0 (fromIntegral mDim)

runBLISGevmReal ::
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
  BLISShape v a ->
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Int ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
runBLISGevmReal shape usePar parThresh numCores verts meta nDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let vInt = fromIntegral (natVal (Proxy @v)) :: Int
          lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
          rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
          outStrides = computeAxisStrides verts (bsOutLabels meta)
          kAx = case bsK meta of (x : _) -> x; [] -> -1
          nAx = case bsN meta of (x : _) -> x; [] -> -1
          xStrideK = IM.findWithDefault 1 kAx lhsStrides
          aStrideK = IM.findWithDefault nDim kAx rhsStrides
          aStrideN = IM.findWithDefault 1 nAx rhsStrides
          yStrideN = IM.findWithDefault 1 nAx outStrides
          fastContig = xStrideK == 1 && aStrideN == 1 && yStrideN == 1
          doPar = usePar && numCores >= 2 && nDim * kDim >= max 8192 (parThresh * 8) && nDim >= 2 * vInt
          runColRange ::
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
          runColRange lP rP oP cLo cHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let vE0 = fromIntegral vInt :: e0 Int64
                    kE0 = fromIntegral kDim :: e0 Int64
                    aSK0 = fromIntegral aStrideK :: e0 Int64
                    xSK0 = fromIntegral xStrideK :: e0 Int64
                    aSN0 = fromIntegral aStrideN :: e0 Int64
                    ySN0 = fromIntegral yStrideN :: e0 Int64
                if fastContig
                  then do
                    let len = cHi - cLo
                        nVec = len `quotient` vE0
                        cMain = cLo + nVec * vE0
                    rangeM 0 nVec $ \qv -> do
                      let j = cLo + qv * vE0
                      acc <- newRef (vzero @e0 @v @a)
                      rangeHintM (LoopHint (Just 4) True 1) 0 kE0 $ \k -> do
                        xk <- peekElemOff lP k
                        av <- vload @m0 @e0 @v @a (ptrIndex rP (k * aSK0 + j))
                        cur <- readRef acc
                        writeRef acc (vfma (vsplat @e0 @v @a xk) av cur)
                      fin <- readRef acc
                      vstore @m0 @e0 @v @a (ptrIndex oP j) fin
                    rangeM cMain cHi $ \j -> do
                      acc <- newRef 0
                      rangeHintM (LoopHint (Just 4) True 1) 0 kE0 $ \k -> do
                        xk <- peekElemOff lP k
                        akj <- peekElemOff rP (k * aSK0 + j)
                        readRef acc >>= \c -> writeRef acc (c + xk * akj)
                      readRef acc >>= \v -> pokeElemOff oP v j
                  else
                    rangeM cLo cHi $ \j -> do
                      acc <- newRef 0
                      rangeHintM (LoopHint (Just 4) True 1) 0 kE0 $ \k -> do
                        xk <- peekElemOff lP (k * xSK0)
                        akj <- peekElemOff rP (k * aSK0 + j * aSN0)
                        readRef acc >>= \c -> writeRef acc (c + xk * akj)
                      readRef acc >>= \v -> pokeElemOff oP v (j * ySN0)
      if doPar
        then do
          let grain = fromIntegral (max vInt (((nDim + numCores - 1) `div` numCores + vInt - 1) `div` vInt * vInt)) :: e Int64
              pArgs = LACons lhsPtr (LACons rhsPtr (LACons outPtr LANil))
          parallelForRangeSIMDM "tensor_blis_gevm" 0 (fromIntegral nDim) grain pArgs $
            \_ lo hi (LACons wL (LACons wR (LACons wO LANil))) ->
              case shape of
                BLISFloat16 -> runColRange wL wR wO lo hi
                BLISFloat8 -> runColRange wL wR wO lo hi
                BLISFloat4 -> runColRange wL wR wO lo hi
                BLISDouble8 -> runColRange wL wR wO lo hi
                BLISDouble4 -> runColRange wL wR wO lo hi
                BLISDouble2 -> runColRange wL wR wO lo hi
        else runColRange lhsPtr rhsPtr outPtr 0 (fromIntegral nDim)

runBLISDotComplex ::
  forall r m e.
  ( CmdParSIMDWorker m e,
    TensorScalar r,
    TensorScalar (Complex r),
    Num (e r),
    ExpComplex e r
  ) =>
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Int ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  m ()
runBLISDotComplex _ _ _ verts meta kDim lhsPtr rhsPtr outPtr =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $ do
        let lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
            rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
            kAx = case bsK meta of (k0 : _) -> k0; [] -> 0
            aS = fromIntegral (IM.findWithDefault 1 kAx lhsStrides) :: e Int64
            bS = fromIntegral (IM.findWithDefault 1 kAx rhsStrides) :: e Int64
            lR = fromVoidPtr (toVoidPtr lhsPtr) :: e (Ptr r)
            rR = fromVoidPtr (toVoidPtr rhsPtr) :: e (Ptr r)
            oR = fromVoidPtr (toVoidPtr outPtr) :: e (Ptr r)
        reAcc <- newRef 0
        imAcc <- newRef 0
        rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
          let ai = 2 * k * aS
              bi = 2 * k * bS
          ar <- peekElemOff lR ai
          aim <- peekElemOff lR (ai + 1)
          br <- peekElemOff rR bi
          bim <- peekElemOff rR (bi + 1)
          cr <- readRef reAcc
          ci <- readRef imAcc
          writeRef reAcc (cr + ar * br - aim * bim)
          writeRef imAcc (ci + ar * bim + aim * br)
        finRe <- readRef reAcc
        finIm <- readRef imAcc
        pokeElemOff oR finRe 0
        pokeElemOff oR finIm 1

runBLISGemvComplex ::
  forall r m e.
  ( CmdParSIMDWorker m e,
    TensorScalar r,
    TensorScalar (Complex r),
    Num (e r),
    ExpComplex e r
  ) =>
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Int ->
  Int ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  m ()
runBLISGemvComplex usePar parThresh numCores verts meta mDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $ do
        let lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
            rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
            outStrides = computeAxisStrides verts (bsOutLabels meta)
            mAx = case bsM meta of (x : _) -> x; [] -> -1
            kAx = case bsK meta of (x : _) -> x; [] -> -1
            aSM = IM.findWithDefault kDim mAx lhsStrides
            aSK = IM.findWithDefault 1 kAx lhsStrides
            xSK = IM.findWithDefault 1 kAx rhsStrides
            ySM = IM.findWithDefault 1 mAx outStrides
            doPar = usePar && numCores >= 2 && mDim * kDim >= max 4096 (parThresh * 4) && mDim >= 4
            runRowsC ::
              forall m0 e0.
              (CmdParWorker m0 e0, Num (e0 r)) =>
              e0 (Ptr r) ->
              e0 (Ptr r) ->
              e0 (Ptr r) ->
              e0 Int64 ->
              e0 Int64 ->
              m0 ()
            runRowsC lR rR oR rLo rHi =
              withJanusType @r @e0 $
                withJanusType @Int64 @e0 $ do
                  let aSM0 = fromIntegral aSM :: e0 Int64
                      aSK0 = fromIntegral aSK :: e0 Int64
                      xSK0 = fromIntegral xSK :: e0 Int64
                      ySM0 = fromIntegral ySM :: e0 Int64
                  rangeM rLo rHi $ \row -> do
                    reAcc <- newRef 0
                    imAcc <- newRef 0
                    rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
                      let ai = 2 * (row * aSM0 + k * aSK0)
                          xi = 2 * (k * xSK0)
                      ar <- peekElemOff lR ai
                      aim <- peekElemOff lR (ai + 1)
                      xr <- peekElemOff rR xi
                      xim <- peekElemOff rR (xi + 1)
                      cr <- readRef reAcc
                      ci <- readRef imAcc
                      writeRef reAcc (cr + ar * xr - aim * xim)
                      writeRef imAcc (ci + ar * xim + aim * xr)
                    finRe <- readRef reAcc
                    finIm <- readRef imAcc
                    let yi = 2 * (row * ySM0)
                    pokeElemOff oR finRe yi
                    pokeElemOff oR finIm (yi + 1)
            lRP = fromVoidPtr (toVoidPtr lhsPtr) :: e (Ptr r)
            rRP = fromVoidPtr (toVoidPtr rhsPtr) :: e (Ptr r)
            oRP = fromVoidPtr (toVoidPtr outPtr) :: e (Ptr r)
        if doPar
          then do
            let grain = fromIntegral (max 4 ((mDim + numCores - 1) `div` numCores)) :: e Int64
                pArgs = LACons lRP (LACons rRP (LACons oRP LANil))
            parallelForRangeM "tensor_blis_cgemv" 0 (fromIntegral mDim) grain pArgs $
              \_ lo hi (LACons wL (LACons wR (LACons wO LANil))) ->
                case (eqT @r @Float, eqT @r @Double) of
                  (Just Refl, _) -> runRowsC wL wR wO lo hi
                  (_, Just Refl) -> runRowsC wL wR wO lo hi
                  _ -> pure ()
          else runRowsC lRP rRP oRP 0 (fromIntegral mDim)

-- | Fast strided diagonal trace accumulation @out[0] = sum_{i=0}^{n-1} src[i * stride]@
-- for 'StandardSR' on 'Float', 'Double', 'Complex Float', and 'Complex Double'.
lowerBLISTraceSIMD ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool ->
  Int ->
  Int ->
  Int -> -- n elements
  Int -> -- element stride along diagonal (e.g. n + 1)
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerBLISTraceSIMD _ _ _ nElems stride srcPtr dstPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let sE = fromIntegral stride :: e Int64
          nE = fromIntegral nElems :: e Int64
          goReal :: forall b. (TensorScalar b, Num (e b)) => e (Ptr b) -> e (Ptr b) -> m ()
          goReal sP dP =
            withJanusType @b @e $ do
              a0 <- newRef 0
              a1 <- newRef 0
              a2 <- newRef 0
              a3 <- newRef 0
              let n4 = nE `quotient` 4
                  nMain = n4 * 4
              rangeHintM (LoopHint (Just 2) True 1) 0 n4 $ \q -> do
                let i = q * 4
                v0 <- peekElemOff sP (i * sE)
                v1 <- peekElemOff sP ((i + 1) * sE)
                v2 <- peekElemOff sP ((i + 2) * sE)
                v3 <- peekElemOff sP ((i + 3) * sE)
                readRef a0 >>= \c -> writeRef a0 (c + v0)
                readRef a1 >>= \c -> writeRef a1 (c + v1)
                readRef a2 >>= \c -> writeRef a2 (c + v2)
                readRef a3 >>= \c -> writeRef a3 (c + v3)
              s0 <- readRef a0
              s1 <- readRef a1
              s2 <- readRef a2
              s3 <- readRef a3
              tot <- newRef ((s0 + s1) + (s2 + s3))
              rangeM nMain nE $ \i -> do
                v <- peekElemOff sP (i * sE)
                readRef tot >>= \c -> writeRef tot (c + v)
              readRef tot >>= \v -> pokeElemOff dP v 0
          goComplex :: forall r. (TensorScalar r, TensorScalar (Complex r), Num (e r)) => e (Ptr (Complex r)) -> e (Ptr (Complex r)) -> m ()
          goComplex sP dP =
            withJanusType @r @e $ do
              let sR = fromVoidPtr (toVoidPtr sP) :: e (Ptr r)
                  dR = fromVoidPtr (toVoidPtr dP) :: e (Ptr r)
              reRef <- newRef 0
              imRef <- newRef 0
              rangeHintM (LoopHint (Just 4) True 1) 0 nE $ \i -> do
                let off = 2 * i * sE
                vr <- peekElemOff sR off
                vi <- peekElemOff sR (off + 1)
                readRef reRef >>= \c -> writeRef reRef (c + vr)
                readRef imRef >>= \c -> writeRef imRef (c + vi)
              finR <- readRef reRef
              finI <- readRef imRef
              pokeElemOff dR finR 0
              pokeElemOff dR finI 1
      case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
        (Just Refl, _, _, _) -> goReal srcPtr dstPtr
        (_, Just Refl, _, _) -> goReal srcPtr dstPtr
        (_, _, Just Refl, _) -> goComplex @Float srcPtr dstPtr
        (_, _, _, Just Refl) -> goComplex @Double srcPtr dstPtr
        _ -> error "lowerBLISTraceSIMD: unsupported scalar"

--------------------------------------------------------------------------------
-- 7. Complex 4M SoA BLIS Microkernel & Contraction Engine
--------------------------------------------------------------------------------

-- | Register-resident 4M SoA complex SIMD microkernel operating on split
-- real\/imaginary contiguous panels @packARe\/packAIm@ (@[k * mr + r]@) and
-- @packBRe\/packBIm@ (@[k * nr + c]@, @nr = 2 * V@), updating interleaved
-- complex output @cTilePtr@ (cast to @Ptr r@ with row stride @ldc@ complex
-- elements = @2 * ldc@ real elements).
blisComplex4MMicroKernel ::
  forall v r m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v r,
    KnownNat v,
    TensorScalar r,
    Num (e r),
    JanusTyped e (SIMDVector e v r),
    ExpSIMDVec e v r,
    ExpSIMDArith e v r,
    ExpSIMDFloat e v r,
    CmdSIMDMem m e v r
  ) =>
  Proxy v ->
  Int -> -- mr (e.g. 6 on AVX-512, 3 on AVX2, 2 on SSE2)
  e Int64 -> -- kc
  e Int64 -> -- actualM (<= mr)
  e Int64 -> -- actualN (<= 2*v)
  e (Ptr r) -> -- packARe
  e (Ptr r) -> -- packAIm
  e (Ptr r) -> -- packBRe
  e (Ptr r) -> -- packBIm
  e (Ptr r) -> -- cTileRealPtr (interleaved [re, im] pairs)
  e Int64 -> -- ldc (in complex elements)
  WritebackMode ->
  m ()
blisComplex4MMicroKernel pV mr kc actualM actualN packARe packAIm packBRe packBIm cTileR ldc wbMode =
  withJanusType @r @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let vInt = fromIntegral (natVal pV) :: Int
            nr = 2 * vInt
            vE = fromIntegral vInt :: e Int64
            nrE = fromIntegral nr :: e Int64
            mrE = fromIntegral mr :: e Int64
        accRefs <-
          sequence
            [ do
                re0 <- newRef (vzero @e @v @r)
                re1 <- newRef (vzero @e @v @r)
                im0 <- newRef (vzero @e @v @r)
                im1 <- newRef (vzero @e @v @r)
                pure (re0, re1, im0, im1)
              | _ <- [0 .. mr - 1]
            ]
        rangeHintM (LoopHint Nothing True 1) 0 kc $ \k -> do
          let aBase = k * mrE
              bBase = k * nrE
          br0 <- vloadAligned @m @e @v @r (ptrIndex packBRe bBase)
          br1 <- vloadAligned @m @e @v @r (ptrIndex packBRe (bBase + vE))
          bi0 <- vloadAligned @m @e @v @r (ptrIndex packBIm bBase)
          bi1 <- vloadAligned @m @e @v @r (ptrIndex packBIm (bBase + vE))
          forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (re0, re1, im0, im1)) -> do
            arS <- peekElemOff packARe (aBase + fromIntegral rIdx)
            aiS <- peekElemOff packAIm (aBase + fromIntegral rIdx)
            let arV = vsplat @e @v @r arS
                aiV = vsplat @e @v @r aiS
                naiV = vsplat @e @v @r (negate aiS)
            -- cRe += ar * br - ai * bi
            cr0 <- readRef re0
            cr1 <- readRef re1
            writeRef re0 (vfma naiV bi0 (vfma arV br0 cr0))
            writeRef re1 (vfma naiV bi1 (vfma arV br1 cr1))
            -- cIm += ar * bi + ai * br
            ci0 <- readRef im0
            ci1 <- readRef im1
            writeRef im0 (vfma aiV br0 (vfma arV bi0 ci0))
            writeRef im1 (vfma aiV br1 (vfma arV bi1 ci1))
        -- Spill tiny MR x NR real/imag tile to stack and write interleaved complex pairs to C
        withStackBytes (mr * nr * sizeOf (undefined :: r)) $ \tmpReRaw ->
          withStackBytes (mr * nr * sizeOf (undefined :: r)) $ \tmpImRaw -> do
            let tmpRe = fromVoidPtr (toVoidPtr tmpReRaw) :: e (Ptr r)
                tmpIm = fromVoidPtr (toVoidPtr tmpImRaw) :: e (Ptr r)
            forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (re0, re1, im0, im1)) -> do
              let rowOff = fromIntegral rIdx * nrE
              vstore @m @e @v @r (ptrIndex tmpRe rowOff) =<< readRef re0
              vstore @m @e @v @r (ptrIndex tmpRe (rowOff + vE)) =<< readRef re1
              vstore @m @e @v @r (ptrIndex tmpIm rowOff) =<< readRef im0
              vstore @m @e @v @r (ptrIndex tmpIm (rowOff + vE)) =<< readRef im1
            rangeM 0 actualM $ \r ->
              rangeHintM (LoopHint (Just 4) True 1) 0 actualN $ \c -> do
                vr <- peekElemOff tmpRe (r * nrE + c)
                vi <- peekElemOff tmpIm (r * nrE + c)
                let dst = 2 * (r * ldc + c)
                case wbMode of
                  WBStore -> do
                    pokeElemOff cTileR vr dst
                    pokeElemOff cTileR vi (dst + 1)
                  WBAccumAdd -> do
                    oldR <- peekElemOff cTileR dst
                    oldI <- peekElemOff cTileR (dst + 1)
                    pokeElemOff cTileR (oldR + vr) dst
                    pokeElemOff cTileR (oldI + vi) (dst + 1)
                  WBAccumSub -> do
                    oldR <- peekElemOff cTileR dst
                    oldI <- peekElemOff cTileR (dst + 1)
                    pokeElemOff cTileR (oldR - vr) dst
                    pokeElemOff cTileR (oldI - vi) (dst + 1)

-- | 4M SoA complex BLIS contraction engine for @StandardSR (Complex Float)@
-- and @StandardSR (Complex Double)@.
runBLISComplexContract ::
  forall v r m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v r,
    KnownNat v,
    TensorScalar r,
    TensorScalar (Complex r),
    Num (e r),
    ExpComplex e r,
    JanusTyped e (SIMDVector e v r),
    ExpSIMDVec e v r,
    ExpSIMDArith e v r,
    ExpSIMDFloat e v r,
    CmdSIMDMem m e v r
  ) =>
  BLISShape v r ->
  Bool ->
  Int ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  Maybe (TensorLayout, [Int]) ->
  Maybe (TensorLayout, [Int]) ->
  Maybe (TensorLayout, [Int]) ->
  Int ->
  Int ->
  Int ->
  Int ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  m ()
runBLISComplexContract shape usePar parThresh numCores _l2Bytes verts meta mLayA mLayB mLayC bDim mDim nDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $ do
        let vInt = fromIntegral (natVal (Proxy @v)) :: Int
            nr = 2 * vInt
            elemBytes = sizeOf (undefined :: r)
            isAvx512 = vInt * elemBytes >= 64
            mr = min (if isAvx512 then 6 else if vInt >= 8 then 3 else 2) (max 1 mDim)
            mc = min mDim (max mr ((64 `div` mr) * mr))
            kc = min kDim 128
            nc = min nDim (max nr ((128 `div` nr) * nr))
            mcPad = ((mc + mr - 1) `div` mr) * mr
            ncPad = ((nc + nr - 1) `div` nr) * nr
            nMcTiles = (mDim + mc - 1) `div` mc
            nNcTiles = (nDim + nc - 1) `div` nc
            nKcTiles = (kDim + kc - 1) `div` kc
            lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
            rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
            outStrides = computeAxisStrides verts (bsOutLabels meta)
            totalJobs = bDim * nMcTiles
            doPar = usePar && numCores >= 2 && bDim * mDim * nDim * kDim >= max 4096 (parThresh * 4) && totalJobs >= 2
            runJobs ::
              forall m0 e0.
              ( CmdParSIMDWorker m0 e0,
                Num (e0 r),
                ExpComplex e0 r,
                JanusTyped e0 (SIMDVector e0 v r),
                ExpSIMDVec e0 v r,
                ExpSIMDArith e0 v r,
                ExpSIMDFloat e0 v r,
                CmdSIMDMem m0 e0 v r
              ) =>
              e0 (Ptr (Complex r)) ->
              e0 (Ptr (Complex r)) ->
              e0 (Ptr (Complex r)) ->
              e0 Int64 ->
              e0 Int64 ->
              m0 ()
            runJobs lP rP oP jobLo jobHi =
              withJanusType @r @e0 $
                withJanusType @(Complex r) @e0 $
                  withJanusType @Int64 @e0 $ do
                    let mE = fromIntegral mDim :: e0 Int64
                        nE = fromIntegral nDim :: e0 Int64
                        kE = fromIntegral kDim :: e0 Int64
                        mcE = fromIntegral mc :: e0 Int64
                        kcE = fromIntegral kc :: e0 Int64
                        ncE = fromIntegral nc :: e0 Int64
                        mrE = fromIntegral mr :: e0 Int64
                        nrE = fromIntegral nr :: e0 Int64
                        nMcE = fromIntegral nMcTiles :: e0 Int64
                        minI x y = ifThenElse (x `lt` y) x y
                    withPanelBuffer @r (mcPad * kc) $ \pARe ->
                      withPanelBuffer @r (mcPad * kc) $ \pAIm ->
                        withPanelBuffer @r (kc * ncPad) $ \pBRe ->
                          withPanelBuffer @r (kc * ncPad) $ \pBIm ->
                            withPanelBuffer @r (2 * mc * nc) $ \cStage ->
                              rangeM jobLo jobHi $ \job -> do
                                let bIdx = job `quotient` nMcE
                                    icIdx = job `remainder` nMcE
                                    i0 = icIdx * mcE
                                    curMc = minI mcE (mE - i0)
                                    nIr = (curMc + mrE - 1) `quotient` mrE
                                    aBatchOff = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                                    bBatchOff = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                                    cBatchOff = linearizeComposite verts (bsBatch meta) outStrides bIdx
                                rangeM 0 (fromIntegral nNcTiles) $ \jcIdx -> do
                                  let j0 = jcIdx * ncE
                                      curNc = minI ncE (nE - j0)
                                      nJr = (curNc + nrE - 1) `quotient` nrE
                                  rangeM 0 (fromIntegral nKcTiles) $ \pcIdx -> do
                                    let p0 = pcIdx * kcE
                                        curKc = minI kcE (kE - p0)
                                    -- Pack A into split (pARe, pAIm)
                                    rangeM 0 nIr $ \mp -> do
                                      let ir = mp * mrE
                                          base = mp * mrE * curKc
                                      rangeM 0 curKc $ \k -> do
                                        let dstBase = base + k * mrE
                                            kG = p0 + k
                                        forM_ [0 .. mr - 1] $ \rIdx -> do
                                          let rE = fromIntegral rIdx :: e0 Int64
                                              mL = ir + rE
                                          ifThenElseM_
                                            (mL `lt` curMc)
                                            ( do
                                                let off = aBatchOff + linearizeComposite verts (bsM meta) lhsStrides (i0 + mL) + linearizeComposite verts (bsK meta) lhsStrides kG
                                                z <- readPtrWithLayout mLayA lP off
                                                pokeElemOff pARe (rePart z) (dstBase + rE)
                                                pokeElemOff pAIm (imPart z) (dstBase + rE)
                                            )
                                            ( do
                                                pokeElemOff pARe 0 (dstBase + rE)
                                                pokeElemOff pAIm 0 (dstBase + rE)
                                            )
                                    -- Pack B into split (pBRe, pBIm)
                                    rangeM 0 nJr $ \np -> do
                                      let jr = np * nrE
                                          base = np * nrE * curKc
                                      rangeM 0 curKc $ \k -> do
                                        let dstBase = base + k * nrE
                                            kG = p0 + k
                                        rangeM 0 nrE $ \c -> do
                                          let nL = jr + c
                                          ifThenElseM_
                                            (nL `lt` curNc)
                                            ( do
                                                let off = bBatchOff + linearizeComposite verts (bsK meta) rhsStrides kG + linearizeComposite verts (bsN meta) rhsStrides (j0 + nL)
                                                z <- readPtrWithLayout mLayB rP off
                                                pokeElemOff pBRe (rePart z) (dstBase + c)
                                                pokeElemOff pBIm (imPart z) (dstBase + c)
                                            )
                                            ( do
                                                pokeElemOff pBRe 0 (dstBase + c)
                                                pokeElemOff pBIm 0 (dstBase + c)
                                            )
                                    let runMicro wb =
                                          rangeM 0 nJr $ \jrIdx -> do
                                            let jr = jrIdx * nrE
                                                curNr = minI nrE (curNc - jr)
                                                bReP = ptrIndex pBRe (jrIdx * nrE * curKc)
                                                bImP = ptrIndex pBIm (jrIdx * nrE * curKc)
                                            rangeM 0 nIr $ \irIdx -> do
                                              let ir = irIdx * mrE
                                                  curMr = minI mrE (curMc - ir)
                                                  aReP = ptrIndex pARe (irIdx * mrE * curKc)
                                                  aImP = ptrIndex pAIm (irIdx * mrE * curKc)
                                                  cTile = ptrIndex cStage (2 * (ir * curNc + jr))
                                              blisComplex4MMicroKernel (Proxy @v) mr curKc curMr curNr aReP aImP bReP bImP cTile curNc wb
                                    ifThenElseM_ (pcIdx `eq` 0) (runMicro WBStore) (runMicro WBAccumAdd)
                                  rangeM 0 curMc $ \r ->
                                    rangeM 0 curNc $ \c -> do
                                      vr <- peekElemOff cStage (2 * (r * curNc + c))
                                      vi <- peekElemOff cStage (2 * (r * curNc + c) + 1)
                                      let outOff =
                                            cBatchOff
                                              + linearizeComposite verts (bsM meta) outStrides (i0 + r)
                                              + linearizeComposite verts (bsN meta) outStrides (j0 + c)
                                      writePtrWithLayout mLayC oP (mkComplex vr vi) outOff
        if doPar
          then do
            let grain = fromIntegral (max 1 ((totalJobs + numCores - 1) `div` numCores)) :: e Int64
                args = LACons lhsPtr (LACons rhsPtr (LACons outPtr LANil))
            parallelForRangeSIMDM "tensor_blis_cgemm" 0 (fromIntegral totalJobs) grain args $
              \_ lo hi (LACons wL (LACons wR (LACons wO LANil))) ->
                case shape of
                  BLISFloat16 -> runJobs wL wR wO lo hi
                  BLISFloat8 -> runJobs wL wR wO lo hi
                  BLISFloat4 -> runJobs wL wR wO lo hi
                  BLISDouble8 -> runJobs wL wR wO lo hi
                  BLISDouble4 -> runJobs wL wR wO lo hi
                  BLISDouble2 -> runJobs wL wR wO lo hi
          else runJobs lhsPtr rhsPtr outPtr 0 (fromIntegral totalJobs)

--------------------------------------------------------------------------------
-- 8. In-Place Strided BLIS Level-3 Primitives (GEMM, SYRK/HERK, SYR2K/HER2K)
--------------------------------------------------------------------------------

-- | Register-resident real BLIS microkernel supporting 'WBStore', 'WBAccumAdd',
-- and 'WBAccumSub' (@C -= A * B@) for in-place blocked LAPACK trailing updates.
blisSimdMicroKernelMode ::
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
  Int ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e Int64 ->
  WritebackMode ->
  m ()
blisSimdMicroKernelMode pV mr kc actualM actualN packA packB cTilePtr ldc wbMode =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let vInt = fromIntegral (natVal pV) :: Int
            nr = 2 * vInt
            vE = fromIntegral vInt :: e Int64
            nrE = fromIntegral nr :: e Int64
            mrE = fromIntegral mr :: e Int64
            isFullTile = (actualM `eq` mrE) `land` (actualN `eq` nrE)
        accRefs <-
          sequence
            [ (,) <$> newRef (vzero @e @v @a) <*> newRef (vzero @e @v @a)
              | _ <- [0 .. mr - 1]
            ]
        rangeHintM (LoopHint Nothing True 1) 0 kc $ \k -> do
          let aBase = k * mrE
              bBase = k * nrE
          b0 <- vloadAligned @m @e @v @a (ptrIndex packB bBase)
          b1 <- vloadAligned @m @e @v @a (ptrIndex packB (bBase + vE))
          forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (r0, r1)) -> do
            aScalar <- peekElemOff packA (aBase + fromIntegral rIdx)
            let aVec = vsplat @e @v @a aScalar
            c0 <- readRef r0
            c1 <- readRef r1
            writeRef r0 (vfma aVec b0 c0)
            writeRef r1 (vfma aVec b1 c1)
        let emitFull =
              forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (r0, r1)) -> do
                let rowPtr = ptrIndex cTilePtr (fromIntegral rIdx * ldc)
                v0 <- readRef r0
                v1 <- readRef r1
                case wbMode of
                  WBStore -> do
                    vstore @m @e @v @a rowPtr v0
                    vstore @m @e @v @a (ptrIndex rowPtr vE) v1
                  WBAccumAdd -> do
                    old0 <- vload @m @e @v @a rowPtr
                    old1 <- vload @m @e @v @a (ptrIndex rowPtr vE)
                    vstore @m @e @v @a rowPtr (vadd old0 v0)
                    vstore @m @e @v @a (ptrIndex rowPtr vE) (vadd old1 v1)
                  WBAccumSub -> do
                    old0 <- vload @m @e @v @a rowPtr
                    old1 <- vload @m @e @v @a (ptrIndex rowPtr vE)
                    vstore @m @e @v @a rowPtr (vsub old0 v0)
                    vstore @m @e @v @a (ptrIndex rowPtr vE) (vsub old1 v1)
        ifThenElseM_
          isFullTile
          emitFull
          ( withStackBytes (mr * nr * sizeOf (undefined :: a)) $ \tmpRaw -> do
              let tmpP = fromVoidPtr (toVoidPtr tmpRaw) :: e (Ptr a)
              forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, (r0, r1)) -> do
                let tRow = ptrIndex tmpP (fromIntegral rIdx * nrE)
                vstore @m @e @v @a tRow =<< readRef r0
                vstore @m @e @v @a (ptrIndex tRow vE) =<< readRef r1
              rangeM 0 actualM $ \r ->
                rangeM 0 actualN $ \c -> do
                  val <- peekElemOff tmpP (r * nrE + c)
                  let dstIdx = r * ldc + c
                  case wbMode of
                    WBStore -> pokeElemOff cTilePtr val dstIdx
                    WBAccumAdd -> do
                      old <- peekElemOff cTilePtr dstIdx
                      pokeElemOff cTilePtr (old + val) dstIdx
                    WBAccumSub -> do
                      old <- peekElemOff cTilePtr dstIdx
                      pokeElemOff cTilePtr (old - val) dstIdx
          )

-- | Portable strided in-place Level-3 GEMM update:
-- @C := op(A) * op(B)@ ('WBStore'), @C += op(A) * op(B)@ ('WBAccumAdd'),
-- or @C -= op(A) * op(B)@ ('WBAccumSub') for 'Float', 'Double',
-- 'Complex Float', and 'Complex Double'.
blisGemmUpdateGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriTrans ->
  TriTrans ->
  WritebackMode ->
  e Int64 -> -- m
  e Int64 -> -- n
  e Int64 -> -- k
  e (Ptr a) -> -- A
  e Int64 -> -- lda
  e (Ptr a) -> -- B
  e Int64 -> -- ldb
  e (Ptr a) -> -- C
  e Int64 -> -- ldc
  m ()
blisGemmUpdateGeneric transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let runReal :: forall b. (TensorScalar b, Num (e b)) => e (Ptr b) -> e (Ptr b) -> e (Ptr b) -> m ()
          runReal aP bP cP =
            withJanusType @b @e $
              rangeM 0 mE $ \i ->
                rangeM 0 nE $ \j -> do
                  acc <- newRef 0
                  rangeHintM (LoopHint (Just 4) True 1) 0 kE $ \k -> do
                    let aOff = case transA of NoTrans -> i * lda + k; _ -> k * lda + i
                        bOff = case transB of NoTrans -> k * ldb + j; _ -> j * ldb + k
                    va <- peekElemOff aP aOff
                    vb <- peekElemOff bP bOff
                    readRef acc >>= \cur -> writeRef acc (cur + va * vb)
                  v <- readRef acc
                  let cOff = i * ldc + j
                  case wbMode of
                    WBStore -> pokeElemOff cP v cOff
                    WBAccumAdd -> peekElemOff cP cOff >>= \old -> pokeElemOff cP (old + v) cOff
                    WBAccumSub -> peekElemOff cP cOff >>= \old -> pokeElemOff cP (old - v) cOff
          runComplex :: forall r. (TensorScalar r, TensorScalar (Complex r), Num (e r)) => e (Ptr (Complex r)) -> e (Ptr (Complex r)) -> e (Ptr (Complex r)) -> m ()
          runComplex aP bP cP =
            withJanusType @r @e $ do
              let aR = fromVoidPtr (toVoidPtr aP) :: e (Ptr r)
                  bR = fromVoidPtr (toVoidPtr bP) :: e (Ptr r)
                  cR = fromVoidPtr (toVoidPtr cP) :: e (Ptr r)
                  conjA = transA == ConjTrans
                  conjB = transB == ConjTrans
              rangeM 0 mE $ \i ->
                rangeM 0 nE $ \j -> do
                  accR <- newRef 0
                  accI <- newRef 0
                  rangeHintM (LoopHint (Just 4) True 1) 0 kE $ \k -> do
                    let aOff = 2 * (case transA of NoTrans -> i * lda + k; _ -> k * lda + i)
                        bOff = 2 * (case transB of NoTrans -> k * ldb + j; _ -> j * ldb + k)
                    ar <- peekElemOff aR aOff
                    ai0 <- peekElemOff aR (aOff + 1)
                    let ai = if conjA then negate ai0 else ai0
                    br <- peekElemOff bR bOff
                    bi0 <- peekElemOff bR (bOff + 1)
                    let bi = if conjB then negate bi0 else bi0
                    cr <- readRef accR
                    ci <- readRef accI
                    writeRef accR (cr + ar * br - ai * bi)
                    writeRef accI (ci + ar * bi + ai * br)
                  vr <- readRef accR
                  vi <- readRef accI
                  let cOff = 2 * (i * ldc + j)
                  case wbMode of
                    WBStore -> pokeElemOff cR vr cOff >> pokeElemOff cR vi (cOff + 1)
                    WBAccumAdd -> do
                      oldR <- peekElemOff cR cOff
                      oldI <- peekElemOff cR (cOff + 1)
                      pokeElemOff cR (oldR + vr) cOff
                      pokeElemOff cR (oldI + vi) (cOff + 1)
                    WBAccumSub -> do
                      oldR <- peekElemOff cR cOff
                      oldI <- peekElemOff cR (cOff + 1)
                      pokeElemOff cR (oldR - vr) cOff
                      pokeElemOff cR (oldI - vi) (cOff + 1)
      case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
        (Just Refl, _, _, _) -> runReal aPtr bPtr cPtr
        (_, Just Refl, _, _) -> runReal aPtr bPtr cPtr
        (_, _, Just Refl, _) -> runComplex @Float aPtr bPtr cPtr
        (_, _, _, Just Refl) -> runComplex @Double aPtr bPtr cPtr
        _ -> error "blisGemmUpdateGeneric: unsupported scalar"

-- | SIMD-accelerated, cache-blocked, Argobots-parallel strided in-place
-- Level-3 GEMM update (@WBStore@ \/ @WBAccumAdd@ \/ @WBAccumSub@) for
-- 'Float', 'Double', 'Complex Float', and 'Complex Double'.
blisGemmUpdateSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  Bool -> -- useParallel
  Int -> -- numCores
  Int -> -- vecWidth hint (bytes/elem, e.g. 8/16 for Float, 4/8 for Double)
  TriTrans ->
  TriTrans ->
  WritebackMode ->
  e Int64 -> -- m
  e Int64 -> -- n
  e Int64 -> -- k
  e (Ptr a) -> -- A
  e Int64 -> -- lda
  e (Ptr a) -> -- B
  e Int64 -> -- ldb
  e (Ptr a) -> -- C
  e Int64 -> -- ldc
  m ()
blisGemmUpdateSIMD usePar numCores0 vwHint transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc =
  let numCores = max 1 numCores0
   in case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
        (Just Refl, _, _, _) ->
          if vwHint >= 16
            then runStridedReal BLISFloat16 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
            else
              if vwHint >= 8
                then runStridedReal BLISFloat8 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
                else runStridedReal BLISFloat4 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
        (_, Just Refl, _, _) ->
          if vwHint >= 8
            then runStridedReal BLISDouble8 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
            else
              if vwHint >= 4
                then runStridedReal BLISDouble4 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
                else runStridedReal BLISDouble2 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
        (_, _, Just Refl, _) ->
          if vwHint >= 16
            then runStridedComplex BLISFloat16 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
            else
              if vwHint >= 8
                then runStridedComplex BLISFloat8 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
                else runStridedComplex BLISFloat4 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
        (_, _, _, Just Refl) ->
          if vwHint >= 8
            then runStridedComplex BLISDouble8 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
            else
              if vwHint >= 4
                then runStridedComplex BLISDouble4 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
                else runStridedComplex BLISDouble2 usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
        _ -> blisGemmUpdateGeneric transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc

runStridedReal ::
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
  BLISShape v a ->
  Bool ->
  Int ->
  TriTrans ->
  TriTrans ->
  WritebackMode ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e (Ptr a) ->
  e Int64 ->
  e (Ptr a) ->
  e Int64 ->
  e (Ptr a) ->
  e Int64 ->
  m ()
runStridedReal shape usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let vInt = fromIntegral (natVal (Proxy @v)) :: Int
            nr = 2 * vInt
            elemBytes = sizeOf (undefined :: a)
            isAvx512 = vInt * elemBytes >= 64
            mr = (if isAvx512 then 12 else if vInt >= 8 then 6 else 4) :: Int
            mc = (if isAvx512 then 96 else 72) :: Int
            kc = 128 :: Int
            nc = max nr ((256 `div` nr) * nr)
            mcPad = ((mc + mr - 1) `div` mr) * mr
            ncPad = ((nc + nr - 1) `div` nr) * nr
            mcE = fromIntegral mc :: e Int64
            nMcTiles = (mE + mcE - 1) `quotient` mcE
            runMcSlice ::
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
              e0 Int64 ->
              e0 (Ptr a) ->
              e0 Int64 ->
              e0 (Ptr a) ->
              e0 Int64 ->
              e0 Int64 ->
              e0 Int64 ->
              e0 Int64 ->
              e0 Int64 ->
              e0 Int64 ->
              m0 ()
            runMcSlice aP wLda bP wLdb cP wLdc wM wN wK icLo icHi =
              withJanusType @a @e0 $
                withJanusType @Int64 @e0 $ do
                  let mcE0 = fromIntegral mc :: e0 Int64
                      kcE0 = fromIntegral kc :: e0 Int64
                      ncE0 = fromIntegral nc :: e0 Int64
                      mrE0 = fromIntegral mr :: e0 Int64
                      nrE0 = fromIntegral nr :: e0 Int64
                      nNc0 = (wN + ncE0 - 1) `quotient` ncE0
                      nKc0 = (wK + kcE0 - 1) `quotient` kcE0
                      min0 x y = ifThenElse (x `lt` y) x y
                      readA r k =
                        let off = case transA of NoTrans -> r * wLda + k; _ -> k * wLda + r
                         in peekElemOff aP off
                      readB k c =
                        let off = case transB of NoTrans -> k * wLdb + c; _ -> c * wLdb + k
                         in peekElemOff bP off
                  withPanelBuffer @a (mcPad * kc) $ \packA ->
                    withPanelBuffer @a (kc * ncPad) $ \packB ->
                      rangeM icLo icHi $ \icIdx -> do
                        let i0 = icIdx * mcE0
                            curMc = min0 mcE0 (wM - i0)
                            nIr = (curMc + mrE0 - 1) `quotient` mrE0
                        rangeM 0 nNc0 $ \jcIdx -> do
                          let j0 = jcIdx * ncE0
                              curNc = min0 ncE0 (wN - j0)
                              nJr = (curNc + nrE0 - 1) `quotient` nrE0
                          rangeM 0 nKc0 $ \pcIdx -> do
                            let p0 = pcIdx * kcE0
                                curKc = min0 kcE0 (wK - p0)
                            packAPanel mr 0 curMc curKc i0 p0 readA packA
                            packBPanel nr 0 curKc curNc p0 j0 readB packB
                            let emit wb =
                                  rangeM 0 nJr $ \jrIdx -> do
                                    let jr = jrIdx * nrE0
                                        curNr = min0 nrE0 (curNc - jr)
                                        bPan = ptrIndex packB (jrIdx * nrE0 * curKc)
                                    rangeM 0 nIr $ \irIdx -> do
                                      let ir = irIdx * mrE0
                                          curMr = min0 mrE0 (curMc - ir)
                                          aPan = ptrIndex packA (irIdx * mrE0 * curKc)
                                          cTile = ptrIndex cP ((i0 + ir) * wLdc + (j0 + jr))
                                      blisSimdMicroKernelMode (Proxy @v) mr curKc curMr curNr aPan bPan cTile wLdc wb
                            case wbMode of
                              WBStore -> ifThenElseM_ (pcIdx `eq` 0) (emit WBStore) (emit WBAccumAdd)
                              WBAccumAdd -> emit WBAccumAdd
                              WBAccumSub -> emit WBAccumSub
        whenM_ ((mE `gt` 0) `land` (nE `gt` 0) `land` (kE `gt` 0)) $ do
          if usePar && numCores >= 2
            then
              ifThenElseM_
                ((nMcTiles `ge` 2) `land` ((mE * nE * kE) `ge` 16384))
                ( do
                    let g0 = (nMcTiles + fromIntegral numCores - 1) `quotient` fromIntegral numCores
                        grain = ifThenElse (g0 `lt` 1) 1 g0
                        pArgs =
                          LACons aPtr
                            ( LACons lda
                                ( LACons bPtr
                                    ( LACons ldb
                                        ( LACons cPtr
                                            (LACons ldc (LACons mE (LACons nE (LACons kE LANil))))
                                        )
                                    )
                                )
                            )
                    parallelForRangeSIMDM "tensor_blis_sgemm_upd" 0 nMcTiles grain pArgs $
                      \_ lo hi (LACons wA (LACons wLA (LACons wB (LACons wLB (LACons wC (LACons wLC (LACons wM (LACons wN (LACons wK LANil))))))))) ->
                        case shape of
                          BLISFloat16 -> runMcSlice wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISFloat8 -> runMcSlice wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISFloat4 -> runMcSlice wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISDouble8 -> runMcSlice wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISDouble4 -> runMcSlice wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISDouble2 -> runMcSlice wA wLA wB wLB wC wLC wM wN wK lo hi
                )
                (runMcSlice aPtr lda bPtr ldb cPtr ldc mE nE kE 0 nMcTiles)
            else runMcSlice aPtr lda bPtr ldb cPtr ldc mE nE kE 0 nMcTiles

runStridedComplex ::
  forall v r m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v r,
    KnownNat v,
    TensorScalar r,
    TensorScalar (Complex r),
    Num (e r),
    JanusTyped e (SIMDVector e v r),
    ExpSIMDVec e v r,
    ExpSIMDArith e v r,
    ExpSIMDFloat e v r,
    CmdSIMDMem m e v r
  ) =>
  BLISShape v r ->
  Bool ->
  Int ->
  TriTrans ->
  TriTrans ->
  WritebackMode ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e (Ptr (Complex r)) ->
  e Int64 ->
  e (Ptr (Complex r)) ->
  e Int64 ->
  e (Ptr (Complex r)) ->
  e Int64 ->
  m ()
runStridedComplex shape usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $
        withJanusType @Bool @e $ do
          let vInt = fromIntegral (natVal (Proxy @v)) :: Int
              nr = 2 * vInt
              elemBytes = sizeOf (undefined :: r)
              isAvx512 = vInt * elemBytes >= 64
              mr = (if isAvx512 then 6 else if vInt >= 8 then 3 else 2) :: Int
              mc = (if isAvx512 then 48 else 36) :: Int
              kc = 96 :: Int
              nc = max nr ((128 `div` nr) * nr)
              mcPad = ((mc + mr - 1) `div` mr) * mr
              ncPad = ((nc + nr - 1) `div` nr) * nr
              mcE = fromIntegral mc :: e Int64
              nMcTiles = (mE + mcE - 1) `quotient` mcE
              conjA = transA == ConjTrans
              conjB = transB == ConjTrans
              aRP = fromVoidPtr (toVoidPtr aPtr) :: e (Ptr r)
              bRP = fromVoidPtr (toVoidPtr bPtr) :: e (Ptr r)
              cRP = fromVoidPtr (toVoidPtr cPtr) :: e (Ptr r)
              runMcSliceC ::
                forall m0 e0.
                ( CmdParSIMDWorker m0 e0,
                  Num (e0 r),
                  JanusTyped e0 (SIMDVector e0 v r),
                  ExpSIMDVec e0 v r,
                  ExpSIMDArith e0 v r,
                  ExpSIMDFloat e0 v r,
                  CmdSIMDMem m0 e0 v r
                ) =>
                e0 (Ptr r) ->
                e0 Int64 ->
                e0 (Ptr r) ->
                e0 Int64 ->
                e0 (Ptr r) ->
                e0 Int64 ->
                e0 Int64 ->
                e0 Int64 ->
                e0 Int64 ->
                e0 Int64 ->
                e0 Int64 ->
                m0 ()
              runMcSliceC aR wLda bR wLdb cR wLdc wM wN wK icLo icHi =
                withJanusType @r @e0 $
                  withJanusType @Int64 @e0 $ do
                    let mcE0 = fromIntegral mc :: e0 Int64
                        kcE0 = fromIntegral kc :: e0 Int64
                        ncE0 = fromIntegral nc :: e0 Int64
                        mrE0 = fromIntegral mr :: e0 Int64
                        nrE0 = fromIntegral nr :: e0 Int64
                        nNc0 = (wN + ncE0 - 1) `quotient` ncE0
                        nKc0 = (wK + kcE0 - 1) `quotient` kcE0
                        min0 x y = ifThenElse (x `lt` y) x y
                    withPanelBuffer @r (mcPad * kc) $ \pARe ->
                      withPanelBuffer @r (mcPad * kc) $ \pAIm ->
                        withPanelBuffer @r (kc * ncPad) $ \pBRe ->
                          withPanelBuffer @r (kc * ncPad) $ \pBIm ->
                            rangeM icLo icHi $ \icIdx -> do
                              let i0 = icIdx * mcE0
                                  curMc = min0 mcE0 (wM - i0)
                                  nIr = (curMc + mrE0 - 1) `quotient` mrE0
                              rangeM 0 nNc0 $ \jcIdx -> do
                                let j0 = jcIdx * ncE0
                                    curNc = min0 ncE0 (wN - j0)
                                    nJr = (curNc + nrE0 - 1) `quotient` nrE0
                                rangeM 0 nKc0 $ \pcIdx -> do
                                  let p0 = pcIdx * kcE0
                                      curKc = min0 kcE0 (wK - p0)
                                  -- Pack A
                                  rangeM 0 nIr $ \mp -> do
                                    let ir = mp * mrE0
                                        base = mp * mrE0 * curKc
                                    rangeM 0 curKc $ \k -> do
                                      let dstBase = base + k * mrE0
                                          kG = p0 + k
                                      forM_ [0 .. mr - 1] $ \rIdx -> do
                                        let rE = fromIntegral rIdx :: e0 Int64
                                            mL = ir + rE
                                        ifThenElseM_
                                          (mL `lt` curMc)
                                          ( do
                                              let mG = i0 + mL
                                                  off = 2 * (case transA of NoTrans -> mG * wLda + kG; _ -> kG * wLda + mG)
                                              vr <- peekElemOff aR off
                                              vi0 <- peekElemOff aR (off + 1)
                                              pokeElemOff pARe vr (dstBase + rE)
                                              pokeElemOff pAIm (if conjA then negate vi0 else vi0) (dstBase + rE)
                                          )
                                          ( do
                                              pokeElemOff pARe 0 (dstBase + rE)
                                              pokeElemOff pAIm 0 (dstBase + rE)
                                          )
                                  -- Pack B
                                  rangeM 0 nJr $ \np -> do
                                    let jr = np * nrE0
                                        base = np * nrE0 * curKc
                                    rangeM 0 curKc $ \k -> do
                                      let dstBase = base + k * nrE0
                                          kG = p0 + k
                                      rangeM 0 nrE0 $ \c -> do
                                        let nL = jr + c
                                        ifThenElseM_
                                          (nL `lt` curNc)
                                          ( do
                                              let nG = j0 + nL
                                                  off = 2 * (case transB of NoTrans -> kG * wLdb + nG; _ -> nG * wLdb + kG)
                                              vr <- peekElemOff bR off
                                              vi0 <- peekElemOff bR (off + 1)
                                              pokeElemOff pBRe vr (dstBase + c)
                                              pokeElemOff pBIm (if conjB then negate vi0 else vi0) (dstBase + c)
                                          )
                                          ( do
                                              pokeElemOff pBRe 0 (dstBase + c)
                                              pokeElemOff pBIm 0 (dstBase + c)
                                          )
                                  let emit wb =
                                        rangeM 0 nJr $ \jrIdx -> do
                                          let jr = jrIdx * nrE0
                                              curNr = min0 nrE0 (curNc - jr)
                                              bReP = ptrIndex pBRe (jrIdx * nrE0 * curKc)
                                              bImP = ptrIndex pBIm (jrIdx * nrE0 * curKc)
                                          rangeM 0 nIr $ \irIdx -> do
                                            let ir = irIdx * mrE0
                                                curMr = min0 mrE0 (curMc - ir)
                                                aReP = ptrIndex pARe (irIdx * mrE0 * curKc)
                                                aImP = ptrIndex pAIm (irIdx * mrE0 * curKc)
                                                cTile = ptrIndex cR (2 * ((i0 + ir) * wLdc + (j0 + jr)))
                                            blisComplex4MMicroKernel (Proxy @v) mr curKc curMr curNr aReP aImP bReP bImP cTile wLdc wb
                                  case wbMode of
                                    WBStore -> ifThenElseM_ (pcIdx `eq` 0) (emit WBStore) (emit WBAccumAdd)
                                    WBAccumAdd -> emit WBAccumAdd
                                    WBAccumSub -> emit WBAccumSub
          whenM_ ((mE `gt` 0) `land` (nE `gt` 0) `land` (kE `gt` 0)) $ do
            if usePar && numCores >= 2
              then
                ifThenElseM_
                  ((nMcTiles `ge` 2) `land` ((mE * nE * kE) `ge` 8192))
                  ( do
                      let g0 = (nMcTiles + fromIntegral numCores - 1) `quotient` fromIntegral numCores
                          grain = ifThenElse (g0 `lt` 1) 1 g0
                          pArgs =
                            LACons aRP
                              ( LACons lda
                                  ( LACons bRP
                                      ( LACons ldb
                                          ( LACons cRP
                                              (LACons ldc (LACons mE (LACons nE (LACons kE LANil))))
                                          )
                                      )
                                  )
                              )
                      parallelForRangeSIMDM "tensor_blis_cgemm_upd" 0 nMcTiles grain pArgs $
                        \_ lo hi (LACons wA (LACons wLA (LACons wB (LACons wLB (LACons wC (LACons wLC (LACons wM (LACons wN (LACons wK LANil))))))))) ->
                          case shape of
                            BLISFloat16 -> runMcSliceC wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISFloat8 -> runMcSliceC wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISFloat4 -> runMcSliceC wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISDouble8 -> runMcSliceC wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISDouble4 -> runMcSliceC wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISDouble2 -> runMcSliceC wA wLA wB wLB wC wLC wM wN wK lo hi
                  )
                  (runMcSliceC aRP lda bRP ldb cRP ldc mE nE kE 0 nMcTiles)
              else runMcSliceC aRP lda bRP ldb cRP ldc mE nE kE 0 nMcTiles

-- | Portable symmetric\/Hermitian rank-@k@ update on the active triangle only:
-- * @transA == NoTrans@: @C -= A * A^H@ (when 'WBAccumSub') / @C += A * A^H@
-- * @transA /= NoTrans@: @C -= A^H * A@ (when 'WBAccumSub') / @C += A^H * A@
-- Diagonal imaginary parts are clamped to @0@ for Hermitian preservation.
blisSyrkUpdateGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  TriTrans ->
  WritebackMode ->
  e Int64 -> -- n
  e Int64 -> -- k
  e (Ptr a) -> -- A
  e Int64 -> -- lda
  e (Ptr a) -> -- C (n x n)
  e Int64 -> -- ldc
  m ()
blisSyrkUpdateGeneric uplo transA wbMode nE kE aPtr lda cPtr ldc =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let runReal :: forall b. (TensorScalar b, Num (e b)) => e (Ptr b) -> e (Ptr b) -> m ()
          runReal aP cP =
            withJanusType @b @e $
              rangeM 0 nE $ \i -> do
                let (jLo, jHi) = case uplo of
                      LowerTri -> (0, i + 1)
                      UpperTri -> (i, nE)
                rangeM jLo jHi $ \j -> do
                  acc <- newRef 0
                  rangeHintM (LoopHint (Just 4) True 1) 0 kE $ \k -> do
                    let aOffI = case transA of NoTrans -> i * lda + k; _ -> k * lda + i
                        aOffJ = case transA of NoTrans -> j * lda + k; _ -> k * lda + j
                    vi <- peekElemOff aP aOffI
                    vj <- peekElemOff aP aOffJ
                    readRef acc >>= \cur -> writeRef acc (cur + vi * vj)
                  v <- readRef acc
                  let cOff = i * ldc + j
                  case wbMode of
                    WBStore -> pokeElemOff cP v cOff
                    WBAccumAdd -> peekElemOff cP cOff >>= \old -> pokeElemOff cP (old + v) cOff
                    WBAccumSub -> peekElemOff cP cOff >>= \old -> pokeElemOff cP (old - v) cOff
          runComplex :: forall r. (TensorScalar r, TensorScalar (Complex r), Num (e r)) => e (Ptr (Complex r)) -> e (Ptr (Complex r)) -> m ()
          runComplex aP cP =
            withJanusType @r @e $ do
              let aR = fromVoidPtr (toVoidPtr aP) :: e (Ptr r)
                  cR = fromVoidPtr (toVoidPtr cP) :: e (Ptr r)
              rangeM 0 nE $ \i -> do
                let (jLo, jHi) = case uplo of
                      LowerTri -> (0, i + 1)
                      UpperTri -> (i, nE)
                rangeM jLo jHi $ \j -> do
                  accR <- newRef 0
                  accI <- newRef 0
                  rangeHintM (LoopHint (Just 4) True 1) 0 kE $ \k -> do
                    let aOffI = 2 * (case transA of NoTrans -> i * lda + k; _ -> k * lda + i)
                        aOffJ = 2 * (case transA of NoTrans -> j * lda + k; _ -> k * lda + j)
                    ir <- peekElemOff aR aOffI
                    ii0 <- peekElemOff aR (aOffI + 1)
                    jr <- peekElemOff aR aOffJ
                    ji0 <- peekElemOff aR (aOffJ + 1)
                    -- NoTrans: A * A^H => A[i,k] * conj(A[j,k])
                    -- Trans/ConjTrans: A^H * A => conj(A[k,i]) * A[k,j]
                    let (ai, bi) = case transA of
                          NoTrans -> (ii0, negate ji0)
                          _ -> (negate ii0, ji0)
                    cr <- readRef accR
                    ci <- readRef accI
                    writeRef accR (cr + ir * jr - ai * bi)
                    writeRef accI (ci + ir * bi + ai * jr)
                  vr <- readRef accR
                  vi <- readRef accI
                  let cOff = 2 * (i * ldc + j)
                      isDiag = i `eq` j
                  case wbMode of
                    WBStore -> do
                      pokeElemOff cR vr cOff
                      pokeElemOff cR (ifThenElse isDiag 0 vi) (cOff + 1)
                    WBAccumAdd -> do
                      oldR <- peekElemOff cR cOff
                      oldI <- peekElemOff cR (cOff + 1)
                      pokeElemOff cR (oldR + vr) cOff
                      pokeElemOff cR (ifThenElse isDiag 0 (oldI + vi)) (cOff + 1)
                    WBAccumSub -> do
                      oldR <- peekElemOff cR cOff
                      oldI <- peekElemOff cR (cOff + 1)
                      pokeElemOff cR (oldR - vr) cOff
                      pokeElemOff cR (ifThenElse isDiag 0 (oldI - vi)) (cOff + 1)
      case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
        (Just Refl, _, _, _) -> runReal aPtr cPtr
        (_, Just Refl, _, _) -> runReal aPtr cPtr
        (_, _, Just Refl, _) -> runComplex @Float aPtr cPtr
        (_, _, _, Just Refl) -> runComplex @Double aPtr cPtr
        _ -> error "blisSyrkUpdateGeneric: unsupported scalar"

-- | Cache-blocked SIMD symmetric\/Hermitian rank-@k@ update ('SYRK'/'HERK')
-- updating ONLY the active triangle (@LowerTri@ or @UpperTri@) via block-tiled
-- off-diagonal 'blisGemmUpdateSIMD' + diagonal 'blisSyrkUpdateGeneric' (~2x
-- faster than full GEMM for blocked Cholesky).
blisSyrkUpdateSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  Bool ->
  Int ->
  Int ->
  TriUplo ->
  TriTrans ->
  WritebackMode ->
  e Int64 -> -- n
  e Int64 -> -- k
  e (Ptr a) -> -- A
  e Int64 -> -- lda
  e (Ptr a) -> -- C
  e Int64 -> -- ldc
  m ()
blisSyrkUpdateSIMD usePar numCores vwHint uplo transA wbMode nE kE aPtr lda cPtr ldc =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let nb = 48 :: Int64
          nbE = fromIntegral nb :: e Int64
          nBlks = (nE + nbE - 1) `quotient` nbE
          minI x y = ifThenElse (x `lt` y) x y
          (t1, t2) = case transA of
            NoTrans -> (NoTrans, ConjTrans)
            _ -> (ConjTrans, NoTrans)
          aBlockPtr idx = case transA of
            NoTrans -> ptrIndex aPtr (idx * lda)
            _ -> ptrIndex aPtr idx
      rangeM 0 nBlks $ \bi -> do
        let i0 = bi * nbE
            curI = minI nbE (nE - i0)
            aI = aBlockPtr i0
        -- Diagonal triangle block
        blisSyrkUpdateGeneric uplo transA wbMode curI kE aI lda (ptrIndex cPtr (i0 * ldc + i0)) ldc
        -- Strictly off-diagonal rectangular panels via full BLIS SIMD GEMM!
        case uplo of
          LowerTri ->
            whenM_ (i0 `gt` 0) $
              blisGemmUpdateSIMD usePar numCores vwHint t1 t2 wbMode curI i0 kE aI lda aPtr lda (ptrIndex cPtr (i0 * ldc)) ldc
          UpperTri -> do
            let j0 = i0 + curI
                remN = nE - j0
            whenM_ (remN `gt` 0) $
              blisGemmUpdateSIMD usePar numCores vwHint t1 t2 wbMode curI remN kE aI lda (aBlockPtr j0) lda (ptrIndex cPtr (i0 * ldc + j0)) ldc

-- | Portable symmetric\/Hermitian rank-@2k@ update on the active triangle:
-- @C := C +/- (A * B^H + B * A^H)@ (real: @A * B^T + B * A^T@).
blisSyr2kUpdateGeneric ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  TriUplo ->
  WritebackMode ->
  e Int64 -> -- n
  e Int64 -> -- k
  e (Ptr a) -> -- A (n x k, stride lda)
  e Int64 -> -- lda
  e (Ptr a) -> -- B (n x k, stride ldb)
  e Int64 -> -- ldb
  e (Ptr a) -> -- C (n x n, stride ldc)
  e Int64 -> -- ldc
  m ()
blisSyr2kUpdateGeneric uplo wbMode nE kE aPtr lda bPtr ldb cPtr ldc =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let runReal :: forall b. (TensorScalar b, Num (e b)) => e (Ptr b) -> e (Ptr b) -> e (Ptr b) -> m ()
          runReal aP bP cP =
            withJanusType @b @e $
              rangeM 0 nE $ \i -> do
                let (jLo, jHi) = case uplo of
                      LowerTri -> (0, i + 1)
                      UpperTri -> (i, nE)
                rangeM jLo jHi $ \j -> do
                  acc <- newRef 0
                  rangeHintM (LoopHint (Just 4) True 1) 0 kE $ \k -> do
                    aik <- peekElemOff aP (i * lda + k)
                    bjk <- peekElemOff bP (j * ldb + k)
                    bik <- peekElemOff bP (i * ldb + k)
                    ajk <- peekElemOff aP (j * lda + k)
                    readRef acc >>= \cur -> writeRef acc (cur + aik * bjk + bik * ajk)
                  v <- readRef acc
                  let cOff = i * ldc + j
                  case wbMode of
                    WBStore -> pokeElemOff cP v cOff
                    WBAccumAdd -> peekElemOff cP cOff >>= \old -> pokeElemOff cP (old + v) cOff
                    WBAccumSub -> peekElemOff cP cOff >>= \old -> pokeElemOff cP (old - v) cOff
          runComplex :: forall r. (TensorScalar r, TensorScalar (Complex r), Num (e r)) => e (Ptr (Complex r)) -> e (Ptr (Complex r)) -> e (Ptr (Complex r)) -> m ()
          runComplex aP bP cP =
            withJanusType @r @e $ do
              let aR = fromVoidPtr (toVoidPtr aP) :: e (Ptr r)
                  bR = fromVoidPtr (toVoidPtr bP) :: e (Ptr r)
                  cR = fromVoidPtr (toVoidPtr cP) :: e (Ptr r)
              rangeM 0 nE $ \i -> do
                let (jLo, jHi) = case uplo of
                      LowerTri -> (0, i + 1)
                      UpperTri -> (i, nE)
                rangeM jLo jHi $ \j -> do
                  accR <- newRef 0
                  accI <- newRef 0
                  rangeHintM (LoopHint (Just 4) True 1) 0 kE $ \k -> do
                    let aI = 2 * (i * lda + k)
                        bJ = 2 * (j * ldb + k)
                        bI = 2 * (i * ldb + k)
                        aJ = 2 * (j * lda + k)
                    air <- peekElemOff aR aI
                    aii <- peekElemOff aR (aI + 1)
                    bjr <- peekElemOff bR bJ
                    bji <- peekElemOff bR (bJ + 1)
                    bir <- peekElemOff bR bI
                    bii <- peekElemOff bR (bI + 1)
                    ajr <- peekElemOff aR aJ
                    aji <- peekElemOff aR (aJ + 1)
                    -- A[i,k]*conj(B[j,k]) + B[i,k]*conj(A[j,k])
                    let t1r = air * bjr + aii * bji
                        t1i = aii * bjr - air * bji
                        t2r = bir * ajr + bii * aji
                        t2i = bii * ajr - bir * aji
                    cr <- readRef accR
                    ci <- readRef accI
                    writeRef accR (cr + t1r + t2r)
                    writeRef accI (ci + t1i + t2i)
                  vr <- readRef accR
                  vi <- readRef accI
                  let cOff = 2 * (i * ldc + j)
                      isDiag = i `eq` j
                  case wbMode of
                    WBStore -> do
                      pokeElemOff cR vr cOff
                      pokeElemOff cR (ifThenElse isDiag 0 vi) (cOff + 1)
                    WBAccumAdd -> do
                      oldR <- peekElemOff cR cOff
                      oldI <- peekElemOff cR (cOff + 1)
                      pokeElemOff cR (oldR + vr) cOff
                      pokeElemOff cR (ifThenElse isDiag 0 (oldI + vi)) (cOff + 1)
                    WBAccumSub -> do
                      oldR <- peekElemOff cR cOff
                      oldI <- peekElemOff cR (cOff + 1)
                      pokeElemOff cR (oldR - vr) cOff
                      pokeElemOff cR (ifThenElse isDiag 0 (oldI - vi)) (cOff + 1)
      case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
        (Just Refl, _, _, _) -> runReal aPtr bPtr cPtr
        (_, Just Refl, _, _) -> runReal aPtr bPtr cPtr
        (_, _, Just Refl, _) -> runComplex @Float aPtr bPtr cPtr
        (_, _, _, Just Refl) -> runComplex @Double aPtr bPtr cPtr
        _ -> error "blisSyr2kUpdateGeneric: unsupported scalar"

-- | Cache-blocked SIMD symmetric\/Hermitian rank-@2k@ update ('SYR2K'/'HER2K')
-- updating ONLY the active triangle via block-tiled 'blisGemmUpdateSIMD'.
blisSyr2kUpdateSIMD ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  Bool ->
  Int ->
  Int ->
  TriUplo ->
  WritebackMode ->
  e Int64 -> -- n
  e Int64 -> -- k
  e (Ptr a) -> -- A (n x k)
  e Int64 -> -- lda
  e (Ptr a) -> -- B (n x k)
  e Int64 -> -- ldb
  e (Ptr a) -> -- C (n x n)
  e Int64 -> -- ldc
  m ()
blisSyr2kUpdateSIMD usePar numCores vwHint uplo wbMode nE kE aPtr lda bPtr ldb cPtr ldc =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let nb = 48 :: Int64
          nbE = fromIntegral nb :: e Int64
          nBlks = (nE + nbE - 1) `quotient` nbE
          minI x y = ifThenElse (x `lt` y) x y
          wb2 = case wbMode of
            WBStore -> WBAccumAdd
            other -> other
      rangeM 0 nBlks $ \bi -> do
        let i0 = bi * nbE
            curI = minI nbE (nE - i0)
            aI = ptrIndex aPtr (i0 * lda)
            bI = ptrIndex bPtr (i0 * ldb)
        blisSyr2kUpdateGeneric uplo wbMode curI kE aI lda bI ldb (ptrIndex cPtr (i0 * ldc + i0)) ldc
        case uplo of
          LowerTri ->
            whenM_ (i0 `gt` 0) $ do
              let cBlk = ptrIndex cPtr (i0 * ldc)
              blisGemmUpdateSIMD usePar numCores vwHint NoTrans ConjTrans wbMode curI i0 kE aI lda bPtr ldb cBlk ldc
              blisGemmUpdateSIMD usePar numCores vwHint NoTrans ConjTrans wb2 curI i0 kE bI ldb aPtr lda cBlk ldc
          UpperTri -> do
            let j0 = i0 + curI
                remN = nE - j0
            whenM_ (remN `gt` 0) $ do
              let cBlk = ptrIndex cPtr (i0 * ldc + j0)
              blisGemmUpdateSIMD usePar numCores vwHint NoTrans ConjTrans wbMode curI remN kE aI lda (ptrIndex bPtr (j0 * ldb)) ldb cBlk ldc
              blisGemmUpdateSIMD usePar numCores vwHint NoTrans ConjTrans wb2 curI remN kE bI ldb (ptrIndex aPtr (j0 * lda)) lda cBlk ldc
