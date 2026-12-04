{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | High-performance pure-Janus CUDA kernel templates powering
-- "Janus.Tensor.Lower.CUDA" across native GPU PTX ('JanusCUDAMCSE'),
-- CPU CUDA simulation ('CUDAIOM'), and DejaFu verification ('CUDADejaFuM'):
--
-- * **Generalized 2D Register-Tiled GEMM** ('cudaRegTiledGemmKernel'):
--   arbitrary batched\/transposed strides (@NN@, @NT@, @TN@, @TT@, 3D batched
--   via @blockIdx.z@), @TM × TN@ thread-level register tiling inside @BM × BN@
--   shared-memory CTA tiles with bank-conflict padding, optional 2-stage
--   double buffering, optional Ampere+ @cp.async@ ('CmdAsyncCopy'), Morton Z
--   CTA swizzling, @#pragma unroll@ K-loops, and in-register output epilogues.
-- * **CUDA Tensor Core WMMA GEMM** ('cudaWMMAGemmTF32Kernel',
--   'cudaWMMAMatmulFP16Kernel', 'cudaWMMAMatmulBF16Kernel'): 16×16×8 TF32 and
--   16×16×16 FP16\/BF16 Tensor Core contractions via 'CmdWMMA'.
-- * **Bank-Conflict-Free Shared-Memory Tiled Transpose**
--   ('cudaTiledTransposeKernel'): @sTile[T][T+1]@ eliminating 32-way bank
--   conflicts with optional Morton Z CTA swizzling.
-- * **Real Warp-Shuffle Reduction** ('cudaWarpReduceVal'): @__shfl_down_sync@
--   butterfly reduction across 32-lane warps for scalars AND 'SIMDPair'
--   accumulators (e.g. online single-pass 'LogSumExpOp').
-- * **Coalesced 128-bit Vectorized Copy** ('cudaVecCopyKernel'): @float4@ \/
--   @double2@ global memory streaming with scalar tail.
module Janus.Tensor.Lower.CUDA.Kernels
  ( -- * CTA Grid Swizzling
    cudaSwizzleTileCoords2D,

    -- * Bank-Conflict-Free Tiled 2D Transpose
    cudaTiledTransposeKernel,

    -- * Generalized 2D Register-Tiled / Double-Buffered / cp.async GEMM
    GemmStrides (..),
    cudaRegTiledGemmKernel,
    canUseWarpTiledGemmFP32,
    cudaWarpTiledGemmFP32Kernel,

    -- * CUDA Tensor Core WMMA GEMM Kernels (TF32 / FP16 / BF16)
    cudaWMMAGemmTF32Kernel,
    cudaWMMAMatmulFP16Kernel,
    cudaWMMAMatmulBF16Kernel,

    -- * Real Warp-Shuffle Reductions (Scalars & SIMDPair)
    cudaWarpReduceVal,

    -- * Coalesced 128-bit float4 / double2 Copy
    cudaVecCopyKernel,
  )
where

import Control.Monad (forM_, when)
import Control.Monad.Reader (ask)
import Data.Int (Int32, Int64)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (Refl))
import Data.Typeable (eqT)
import Data.Word (Word16, Word32, Word64)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat)
import Janus.Backend.C.CUDA
  ( CUDAThreadInfo (..),
    CmdAsyncCopy (..),
    CmdCUDA,
    CmdSharedMem (..),
    CmdSync (..),
    CmdWMMA (..),
    CmdWarpShuffle (..),
  )
import Janus.Command.Cond (CmdCond (..), whenM_)
import Janus.Command.Memory (CmdStorable (..), ExpPtr (..))
import Janus.Command.Range (CmdRange (..), LoopHint (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (withJanusType)
import Janus.Data.Half (BFloat16, Half)
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpIntegralCast (..), ExpPtrCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..))
import Janus.Expression.SIMD (CmdSIMDMem (..), ExpSIMD (..), ExpSIMDVec (..))
import Janus.SPMD.Types (ExpPair (..), SIMDPair)
import Janus.Tensor.Algebra (StandardSR, TensorMonoid (..), TensorScalar, TensorSemiring (..))
import Janus.Tensor.Compile.LoopSchedule (TileTraversalOrder (..))
import Janus.Typed (JanusTyped)

--------------------------------------------------------------------------------
-- 1. Morton Z-Order CTA Swizzling for GPU L2 Locality
--------------------------------------------------------------------------------

-- | Remap 2D CTA coordinates @(bx, by)@ in @[0, gX) × [0, gY)@ into 2×2 or 4×4
-- Morton Z-order super-tiles when @trav == TravMortonZ || trav == TravHilbert@
-- (improves L2 hit rate on large GEMMs and transposes without changing grid shape).
cudaSwizzleTileCoords2D ::
  forall e.
  (ExpOrd e Int64, ExpIntegral e Int64, ExpCond e, JanusTyped e Int64, Num (e Int64)) =>
  TileTraversalOrder ->
  Int -> -- gridDimX
  Int -> -- gridDimY
  e Int64 -> -- raw bx
  e Int64 -> -- raw by
  (e Int64, e Int64)
cudaSwizzleTileCoords2D trav gX gY bx by =
  case trav of
    TravRowMajor -> (bx, by)
    TravWavefront -> (bx, by)
    _
      | gX < 4 || gY < 4 -> (bx, by)
      | otherwise ->
          -- Swizzle into 4- or 8-wide vertical groups along M (CUTLASS / Triton L2 swizzle)
          let groupM = if gX >= 8 && gY >= 8 then 8 :: Int else 4 :: Int
              gME = fromIntegral groupM :: e Int64
              gXE = fromIntegral gX :: e Int64
              gYE = fromIntegral gY :: e Int64
              lin = by * gXE + bx
              groupSize = gME * gXE
              groupId = lin `quotient` groupSize
              firstTileM = groupId * gME
              remM = gYE - firstTileM
              curGroupM = ifThenElse (remM `lt` gME) remM gME
              inGroup = lin `remainder` groupSize
              swizBy = firstTileM + (inGroup `remainder` curGroupM)
              swizBx = inGroup `quotient` curGroupM
           in (swizBx, swizBy)

--------------------------------------------------------------------------------
-- 2. Bank-Conflict-Free Shared-Memory Tiled 2D Transpose
--------------------------------------------------------------------------------

-- | Bank-conflict-free shared-memory tiled 2D transpose
-- @dst[j * rows + i] = src[i * cols + j]@ using @sTile[T * (T + 1)]@ padding.
--
-- Launch with @grid = (ceil(cols/T), ceil(rows/T), 1)@, @block = (T, blockRows, 1)@
-- where @blockRows@ divides @T@ (e.g. @T = 16, blockRows = 16@ or @T = 32, blockRows = 8@)
-- and @pSmemElems = Proxy @(T * (T + 1))@.
cudaTiledTransposeKernel ::
  forall a smemElems m e.
  (CmdCUDA m e, TensorScalar a, KnownNat smemElems) =>
  Proxy smemElems ->
  TileTraversalOrder ->
  Int -> -- tile size T (16 or 32)
  Int -> -- blockRows (<= T, e.g. 8 or 16)
  Int -> -- src rows (dst cols)
  Int -> -- src cols (dst rows)
  e (Ptr a) -> -- src
  e (Ptr a) -> -- dst
  m ()
cudaTiledTransposeKernel pSmem trav tDim blkRows rows cols srcPtr dstPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        ti <- ask
        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            ty = toIntegral (_cudaThreadInfoThreadIdxY ti) :: e Int64
            rawBx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
            rawBy = toIntegral (_cudaThreadInfoBlockIdxY ti) :: e Int64
            gX = (cols + tDim - 1) `div` tDim
            gY = (rows + tDim - 1) `div` tDim
            (bx, by) = cudaSwizzleTileCoords2D trav gX gY rawBx rawBy
            tE = fromIntegral tDim :: e Int64
            padStride = fromIntegral (tDim + 1) :: e Int64
            brE = fromIntegral blkRows :: e Int64
            rowsE = fromIntegral rows :: e Int64
            colsE = fromIntegral cols :: e Int64
            steps = (tDim + blkRows - 1) `div` blkRows
            hint = LoopHint {lhUnroll = if steps > 1 then Just steps else Nothing, lhIvdep = True, lhStep = 1}
        withSharedArray pSmem $ \(sTile :: e (Ptr a)) -> do
          -- Coalesced global load into padded shared tile
          let inX = bx * tE + tx
              inY0 = by * tE + ty
          rangeHintM hint 0 (fromIntegral steps) $ \s -> do
            let dy = s * brE
                yLocal = ty + dy
                inY = inY0 + dy
            whenM_ ((yLocal `lt` tE) `land` (inY `lt` rowsE) `land` (inX `lt` colsE)) $ do
              v <- peekElemOff srcPtr (inY * colsE + inX)
              pokeElemOff sTile v (yLocal * padStride + tx)
          syncBlock
          -- Coalesced transposed global store from padded shared tile (zero bank conflicts!)
          let outX = by * tE + tx
              outY0 = bx * tE + ty
          rangeHintM hint 0 (fromIntegral steps) $ \s -> do
            let dy = s * brE
                yLocal = ty + dy
                outY = outY0 + dy
            whenM_ ((yLocal `lt` tE) `land` (outY `lt` colsE) `land` (outX `lt` rowsE)) $ do
              v <- peekElemOff sTile (tx * padStride + yLocal)
              pokeElemOff dstPtr v (outY * rowsE + outX)

--------------------------------------------------------------------------------
-- 3. Generalized 2D Register-Tiled + Double-Buffered + cp.async GEMM
--------------------------------------------------------------------------------

-- | Constant-stride descriptor for arbitrary batched\/transposed GEMMs
-- (@NN@, @NT@, @TN@, @TT@, and 3D batched @BMK × BKN -> BMN@).
data GemmStrides = GemmStrides
  { gsBatch :: !Int,
    gsM :: !Int,
    gsN :: !Int,
    gsK :: !Int,
    gsStrideAB :: !Int,
    gsStrideAM :: !Int,
    gsStrideAK :: !Int,
    gsStrideBB :: !Int,
    gsStrideBK :: !Int,
    gsStrideBN :: !Int,
    gsStrideCB :: !Int,
    gsStrideCM :: !Int,
    gsStrideCN :: !Int
  }
  deriving (Eq, Ord, Show)

-- | Generalized 2D register-tiled semiring GEMM kernel with:
--
-- * Arbitrary batched\/transposed layouts via 'GemmStrides' (@blockIdx.z@ = batch)
-- * @TM × TN@ thread-level register accumulator tile inside @BM × BN@ CTA tile
--   (@BM = BY * TM@, @BN = BX * TN@)
-- * Bank-conflict-padded shared-memory staging @sA[stages * BM * (BK + pad)]@
--   and @sB[stages * BK * (BN + pad)]@
-- * Optional 2-stage double buffering (@useDoubleBuf@) and Ampere+ @cp.async@
--   (@useCpAsync@)
-- * Optional Morton Z CTA swizzling (@trav@)
-- * @#pragma unroll@ on inner @BK@ loop
-- * Direct in-register @writeOut(batchIdx, rowIdx, colIdx, val)@ callback
--   (supports both plain GEMM stores and fused output epilogues!)
cudaRegTiledGemmKernel ::
  forall sr a smemAElems smemBElems m e.
  ( CmdCUDA m e,
    TensorSemiring sr a,
    KnownNat smemAElems,
    KnownNat smemBElems
  ) =>
  Proxy sr ->
  Proxy smemAElems ->
  Proxy smemBElems ->
  TileTraversalOrder ->
  Int -> -- bx (blockDim.x)
  Int -> -- by (blockDim.y)
  Int -> -- tm (thread rows, e.g. 2 or 4)
  Int -> -- tn (thread cols, e.g. 2 or 4)
  Int -> -- bk (K strip width, e.g. 8 or 16)
  Int -> -- smemPad (elements, e.g. 1)
  Bool -> -- useDoubleBuf
  Bool -> -- useCpAsync
  GemmStrides ->
  e (Ptr a) -> -- A pointer
  e (Ptr a) -> -- B pointer
  (e Int64 -> e Int64 -> e Int64 -> e a -> m ()) -> -- writeOut(b, m, n, val)
  m ()
cudaRegTiledGemmKernel pSR pSmemA pSmemB trav bxDim byDim tm tn bk smemPad useDoubleBuf useCpAsync gs aPtr bPtr writeOut =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        ti <- ask
        let tx = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            ty = toIntegral (_cudaThreadInfoThreadIdxY ti) :: e Int64
            rawBx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
            rawBy = toIntegral (_cudaThreadInfoBlockIdxY ti) :: e Int64
            bz = toIntegral (_cudaThreadInfoBlockIdxZ ti) :: e Int64
            bm = byDim * tm
            bn = bxDim * tn
            gX = (gsN gs + bn - 1) `div` bn
            gY = (gsM gs + bm - 1) `div` bm
            (bx, by) = cudaSwizzleTileCoords2D trav gX gY rawBx rawBy
            bxE = fromIntegral bxDim :: e Int64
            bmE = fromIntegral bm :: e Int64
            bnE = fromIntegral bn :: e Int64
            bkE = fromIntegral bk :: e Int64
            tmE = fromIntegral tm :: e Int64
            tnE = fromIntegral tn :: e Int64
            mE = fromIntegral (gsM gs) :: e Int64
            nE = fromIntegral (gsN gs) :: e Int64
            kE = fromIntegral (gsK gs) :: e Int64
            padAE = fromIntegral (bk + smemPad) :: e Int64
            padBE = fromIntegral (bn + smemPad) :: e Int64
            stageASize = bmE * padAE
            stageBSize = bkE * padBE
            tidFlat = ty * bxE + tx
            nThreads = fromIntegral (bxDim * byDim) :: e Int64
            aTileTotal = bm * bk
            bTileTotal = bk * bn
            aLoadsPerThr = (aTileTotal + bxDim * byDim - 1) `div` (bxDim * byDim)
            bLoadsPerThr = (bTileTotal + bxDim * byDim - 1) `div` (bxDim * byDim)
            nKTiles = (gsK gs + bk - 1) `div` bk
            aBatchBase = bz * fromIntegral (gsStrideAB gs)
            bBatchBase = bz * fromIntegral (gsStrideBB gs)
            sAM = fromIntegral (gsStrideAM gs) :: e Int64
            sAK = fromIntegral (gsStrideAK gs) :: e Int64
            sBK = fromIntegral (gsStrideBK gs) :: e Int64
            sBN = fromIntegral (gsStrideBN gs) :: e Int64
            elemBytes = sizeOf (undefined :: a)
            zeroV = semiringZero pSR (Proxy @a)
            canCpAsync = useCpAsync && (elemBytes == 4 || elemBytes == 8)

        withSharedArray pSmemA $ \(sA :: e (Ptr a)) ->
          withSharedArray pSmemB $ \(sB :: e (Ptr a)) -> do
            -- Allocate TM x TN register accumulator array
            accRefs <-
              sequence
                [ sequence [newRef zeroV | _ <- [0 .. tn - 1]]
                  | _ <- [0 .. tm - 1]
                ]

            let loadStage :: e Int64 -> e Int64 -> m ()
                loadStage stageIdx tileIdx = do
                  let aStageOff = stageIdx * stageASize
                      bStageOff = stageIdx * stageBSize
                      kStart = tileIdx * bkE
                      rowBase = by * bmE
                      colBase = bx * bnE
                  -- Cooperative load of A tile [bm, bk]
                  forM_ [0 .. aLoadsPerThr - 1] $ \lIdx -> do
                    let idx = tidFlat + fromIntegral lIdx * nThreads
                    whenM_ (idx `lt` fromIntegral aTileTotal) $ do
                      let r = idx `quotient` bkE
                          c = idx `remainder` bkE
                          gM = rowBase + r
                          gK = kStart + c
                          dstOff = aStageOff + r * padAE + c
                      ifThenElseM_
                        ((gM `lt` mE) `land` (gK `lt` kE))
                        ( do
                            let srcOff = aBatchBase + gM * sAM + gK * sAK
                            if canCpAsync
                              then
                                cpAsyncBytes
                                  (fromVoidPtr (toVoidPtr (ptrIndex sA dstOff)))
                                  (fromVoidPtr (toVoidPtr (ptrIndex aPtr srcOff)))
                                  elemBytes
                              else peekElemOff aPtr srcOff >>= \v -> pokeElemOff sA v dstOff
                        )
                        (pokeElemOff sA zeroV dstOff)
                  -- Cooperative load of B tile [bk, bn]
                  forM_ [0 .. bLoadsPerThr - 1] $ \lIdx -> do
                    let idx = tidFlat + fromIntegral lIdx * nThreads
                    whenM_ (idx `lt` fromIntegral bTileTotal) $ do
                      let r = idx `quotient` bnE
                          c = idx `remainder` bnE
                          gK = kStart + r
                          gN = colBase + c
                          dstOff = bStageOff + r * padBE + c
                      ifThenElseM_
                        ((gK `lt` kE) `land` (gN `lt` nE))
                        ( do
                            let srcOff = bBatchBase + gK * sBK + gN * sBN
                            if canCpAsync
                              then
                                cpAsyncBytes
                                  (fromVoidPtr (toVoidPtr (ptrIndex sB dstOff)))
                                  (fromVoidPtr (toVoidPtr (ptrIndex bPtr srcOff)))
                                  elemBytes
                              else peekElemOff bPtr srcOff >>= \v -> pokeElemOff sB v dstOff
                        )
                        (pokeElemOff sB zeroV dstOff)
                  when canCpAsync cpAsyncCommit

                computeStage :: e Int64 -> m ()
                computeStage stageIdx = do
                  let aStageOff = stageIdx * stageASize
                      bStageOff = stageIdx * stageBSize
                      kHint = LoopHint {lhUnroll = Just (min 8 bk), lhIvdep = True, lhStep = 1}
                  rangeHintM kHint 0 bkE $ \kk -> do
                    -- Out-of-bounds K entries are already zero-padded in loadStage,
                    -- so no branch is needed inside the hot inner loop!
                    aVals <-
                      sequence
                        [ peekElemOff sA (aStageOff + (ty * tmE + fromIntegral r) * padAE + kk)
                          | r <- [0 .. tm - 1]
                        ]
                    bVals <-
                      sequence
                        [ peekElemOff sB (bStageOff + kk * padBE + (tx * tnE + fromIntegral c))
                          | c <- [0 .. tn - 1]
                        ]
                    -- Outer product TM x TN FMA in registers!
                    forM_ (zip aVals accRefs) $ \(av, rowRefs) ->
                      forM_ (zip bVals rowRefs) $ \(bv, accR) -> do
                        cur <- readRef accR
                        writeRef accR (semiringFMA pSR cur av bv)

            if useDoubleBuf && nKTiles >= 2
              then do
                -- Prologue: prefetch tile 0 into stage 0
                loadStage 0 0
                when canCpAsync (cpAsyncWaitGroup 0)
                syncBlock
                -- Software-pipelined main loop
                rangeM 0 (fromIntegral nKTiles) $ \tileIdx -> do
                  let curStage = tileIdx `remainder` 2
                      nxtStage = 1 - curStage
                      hasNext = (tileIdx + 1) `lt` fromIntegral nKTiles
                  whenM_ hasNext $
                    loadStage nxtStage (tileIdx + 1)
                  computeStage curStage
                  whenM_ hasNext $ do
                    when canCpAsync (cpAsyncWaitGroup 0)
                    syncBlock
              else
                rangeM 0 (fromIntegral nKTiles) $ \tileIdx -> do
                  loadStage 0 tileIdx
                  when canCpAsync (cpAsyncWaitGroup 0)
                  syncBlock
                  computeStage 0
                  syncBlock

            -- Write TM x TN register tile back to global memory (or fused epilogue!)
            let rowTileBase = by * bmE + ty * tmE
                colTileBase = bx * bnE + tx * tnE
            forM_ (zip [0 :: Int ..] accRefs) $ \(r, rowRefs) ->
              forM_ (zip [0 :: Int ..] rowRefs) $ \(c, accR) -> do
                let gM = rowTileBase + fromIntegral r
                    gN = colTileBase + fromIntegral c
                whenM_ ((gM `lt` mE) `land` (gN `lt` nE)) $ do
                  fin <- readRef accR
                  writeOut bz gM gN fin

-- | Check whether a 'Float' 'StandardSR' GEMM matches the alignment and stride
-- requirements for 'cudaWarpTiledGemmFP32Kernel' (@128×128×8@ CTA tile,
-- 256 threads, 128-bit @float4@ @LDG.E.128@\/@LDS.128@\/@STS.128@\/@STG.E.128@).
-- Supports all four standard BLAS layouts (@NN@, @NT@, @TN@, @TT@) as well as
-- 3D batched contractions whenever the contiguous inner dimension and outer
-- strides are multiples of 4 floats (16-byte aligned).
canUseWarpTiledGemmFP32 :: GemmStrides -> Bool
canUseWarpTiledGemmFP32 gs =
  let vecAK = gsStrideAK gs == 1 && gsK gs `mod` 4 == 0 && gsStrideAM gs `mod` 4 == 0 && gsStrideAB gs `mod` 4 == 0
      vecAM = gsStrideAM gs == 1 && gsM gs `mod` 4 == 0 && gsStrideAK gs `mod` 4 == 0 && gsStrideAB gs `mod` 4 == 0
      vecBN = gsStrideBN gs == 1 && gsN gs `mod` 4 == 0 && gsStrideBK gs `mod` 4 == 0 && gsStrideBB gs `mod` 4 == 0
      vecBK = gsStrideBK gs == 1 && gsK gs `mod` 4 == 0 && gsStrideBN gs `mod` 4 == 0 && gsStrideBB gs `mod` 4 == 0
   in gsM gs >= 64
        && gsN gs >= 64
        && gsK gs >= 8
        && (vecAK || vecAM)
        && (vecBN || vecBK)

-- | High-throughput pure-Janus warp-tiled, two-level software-pipelined FP32
-- SGEMM kernel (@128×128×8@ CTA tile, 256 threads = 8 warps of @32×64@, @8×8@
-- = 64 FP32 register accumulators per thread):
--
-- * **128-bit @float4@ loads & stores** ('vloadAligned' / 'vstoreAligned'):
--   single @LDG.E.128@ per thread for @A@ and @B@, bank-conflict-free
--   transposed @sA[2][8][132]@ and @sB[2][8][132]@ (16-byte aligned + 4-float
--   skew), @LDS.128@ fragment loads (4 @LDS.128@ feeding 64 @FFMA@ = 16 FMAs
--   per @LDS@), and coalesced @STG.E.128@ writeback when direct-storing.
-- * **Two-level software pipelining**: global @LDG.E.128@ for @tileIdx + 1@ is
--   issued into registers BEFORE computing @curStage@ (overlapping DRAM\/L2
--   latency with 512 @FFMA@s), and inside the unrolled @BK = 8@ loop, @LDS.128@
--   for @kk + 1@ is issued BEFORE the 64 @FFMA@s of @kk@.
-- * **Zero-branch fast path** for exact multiples of @128×128×8@, with exact
--   predicated edge handling for non-multiple dimensions.
--
-- Launch with @grid = (ceil(N/128), ceil(M/128), B)@, @block = (256, 1, 1)@.
cudaWarpTiledGemmFP32Kernel ::
  forall m e.
  (CmdCUDA m e) =>
  TileTraversalOrder ->
  GemmStrides ->
  e (Ptr Float) -> -- A pointer
  e (Ptr Float) -> -- B pointer
  Maybe (e (Ptr Float)) -> -- Direct C pointer (enables STG.E.128 when aligned)
  (e Int64 -> e Int64 -> e Int64 -> e Float -> m ()) -> -- General/epilogue writeOut(b, m, n, val)
  m ()
cudaWarpTiledGemmFP32Kernel trav gs aPtr bPtr mDirectOut writeOut =
  withJanusType @Float @e $
    withJanusType @Int32 @e $
      withJanusType @Int64 @e $
        withJanusType @Bool @e $ do
          ti <- ask
          let tid = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int32
              rawBx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              rawBy = toIntegral (_cudaThreadInfoBlockIdxY ti) :: e Int64
              bz = toIntegral (_cudaThreadInfoBlockIdxZ ti) :: e Int64
              gX = (gsN gs + 127) `div` 128
              gY = (gsM gs + 127) `div` 128
              (bx, by) = cudaSwizzleTileCoords2D trav gX gY rawBx rawBy
              rowBase = by * 128
              colBase = bx * 128
              mE = fromIntegral (gsM gs) :: e Int64
              nE = fromIntegral (gsN gs) :: e Int64
              kE = fromIntegral (gsK gs) :: e Int64
              aBatchBase = bz * fromIntegral (gsStrideAB gs)
              bBatchBase = bz * fromIntegral (gsStrideBB gs)
              cBatchBase = bz * fromIntegral (gsStrideCB gs)
              sAM = fromIntegral (gsStrideAM gs) :: e Int64
              sAK = fromIntegral (gsStrideAK gs) :: e Int64
              sBK = fromIntegral (gsStrideBK gs) :: e Int64
              sBN = fromIntegral (gsStrideBN gs) :: e Int64
              sCM = fromIntegral (gsStrideCM gs) :: e Int64
              nKTiles = (gsK gs + 7) `div` 8
              exactM = gsM gs `mod` 128 == 0
              exactN = gsN gs `mod` 128 == 0
              exactK = gsK gs `mod` 8 == 0
              vecAK = gsStrideAK gs == 1 && gsK gs `mod` 4 == 0 && gsStrideAM gs `mod` 4 == 0 && gsStrideAB gs `mod` 4 == 0
              vecBN = gsStrideBN gs == 1 && gsN gs `mod` 4 == 0 && gsStrideBK gs `mod` 4 == 0 && gsStrideBB gs `mod` 4 == 0
              -- 4x2 warps of 32x64; each warp is 4x8 lanes computing two 4x4 quadrants
              warpId = tid `rshift` 5
              laneId = tid `iand` 31
              warpRow = warpId `rshift` 1
              warpCol = warpId `iand` 1
              laneRow = laneId `rshift` 3
              laneCol = laneId `iand` 7
              m0 = (warpRow `lshift` 5) + (laneRow `lshift` 2)
              m1 = m0 + 16
              n0 = (warpCol `lshift` 6) + (laneCol `lshift` 2)
              n1 = n0 + 32
              -- Cooperative global load coordinates
              aRow = if vecAK then tid `rshift` 1 else (tid `iand` 31) `lshift` 2
              aCol = if vecAK then (tid `iand` 1) `lshift` 2 else tid `rshift` 5
              bRow = if vecBN then tid `rshift` 5 else (tid `iand` 1) `lshift` 2
              bCol = if vecBN then (tid `iand` 31) `lshift` 2 else tid `rshift` 1
              gMA = rowBase + toIntegral aRow
              gNB = colBase + toIntegral bCol
              aThreadBase = ptrIndex aPtr (aBatchBase + gMA * sAM + toIntegral aCol * sAK)
              bThreadBase = ptrIndex bPtr (bBatchBase + toIntegral bRow * sBK + gNB * sBN)
              kStepA = fromIntegral (8 * gsStrideAK gs) :: e Int64
              kStepB = fromIntegral (8 * gsStrideBK gs) :: e Int64
              aRowOk = gMA `lt` mE
              bColOk = gNB `lt` nE
              -- Shared memory stride = 132 (16-byte aligned + 4-float bank skew)
              padS = 132 :: e Int32
              stageElems = 1056 :: e Int32 -- 8 * 132

          withSharedArray (Proxy @2112) $ \(sA :: e (Ptr Float)) ->
            withSharedArray (Proxy @2112) $ \(sB :: e (Ptr Float)) -> do
              -- 8x8 = 64 FP32 register accumulators
              accRefs <-
                sequence
                  [ sequence [newRef (0.0 :: e Float) | _ <- [0 :: Int .. 7]]
                    | _ <- [0 :: Int .. 7]
                  ]

              let loadVec4Guarded :: e Bool -> e (Ptr Float) -> m (e (SIMDVector e 4 Float))
                  loadVec4Guarded cond p = do
                    r0 <- newRef (0.0 :: e Float)
                    r1 <- newRef (0.0 :: e Float)
                    r2 <- newRef (0.0 :: e Float)
                    r3 <- newRef (0.0 :: e Float)
                    whenM_ cond $ do
                      v <- vloadAligned @m @e @4 @Float p
                      writeRef r0 (vextractLane (Proxy @0) v)
                      writeRef r1 (vextractLane (Proxy @1) v)
                      writeRef r2 (vextractLane (Proxy @2) v)
                      writeRef r3 (vextractLane (Proxy @3) v)
                    vfromLanes @e @4 @Float <$> sequence [readRef r0, readRef r1, readRef r2, readRef r3]

                  loadGlobalA :: e Int64 -> m (e (SIMDVector e 4 Float))
                  loadGlobalA t64 =
                    let p = ptrIndex aThreadBase (t64 * kStepA)
                     in if exactM && exactK
                          then vloadAligned @m @e @4 @Float p
                          else
                            let gK = (t64 `lshift` 3) + toIntegral aCol
                                cond =
                                  if exactM
                                    then gK `lt` kE
                                    else if exactK then aRowOk else aRowOk `land` (gK `lt` kE)
                             in loadVec4Guarded cond p

                  loadGlobalB :: e Int64 -> m (e (SIMDVector e 4 Float))
                  loadGlobalB t64 =
                    let p = ptrIndex bThreadBase (t64 * kStepB)
                     in if exactN && exactK
                          then vloadAligned @m @e @4 @Float p
                          else
                            let gK = (t64 `lshift` 3) + toIntegral bRow
                                cond =
                                  if exactN
                                    then gK `lt` kE
                                    else if exactK then bColOk else bColOk `land` (gK `lt` kE)
                             in loadVec4Guarded cond p

                  storeSharedA :: e Int32 -> e (SIMDVector e 4 Float) -> m ()
                  storeSharedA stIdx v =
                    let base = stIdx * stageElems + aCol * padS + aRow
                     in if vecAK
                          then do
                            pokeElemOff sA (vextractLane (Proxy @0) v) (toIntegral base)
                            pokeElemOff sA (vextractLane (Proxy @1) v) (toIntegral (base + padS))
                            pokeElemOff sA (vextractLane (Proxy @2) v) (toIntegral (base + 2 * padS))
                            pokeElemOff sA (vextractLane (Proxy @3) v) (toIntegral (base + 3 * padS))
                          else vstoreAligned @m @e @4 @Float (ptrIndex sA (toIntegral base)) v

                  storeSharedB :: e Int32 -> e (SIMDVector e 4 Float) -> m ()
                  storeSharedB stIdx v =
                    let base = stIdx * stageElems + bRow * padS + bCol
                     in if vecBN
                          then vstoreAligned @m @e @4 @Float (ptrIndex sB (toIntegral base)) v
                          else do
                            pokeElemOff sB (vextractLane (Proxy @0) v) (toIntegral base)
                            pokeElemOff sB (vextractLane (Proxy @1) v) (toIntegral (base + padS))
                            pokeElemOff sB (vextractLane (Proxy @2) v) (toIntegral (base + 2 * padS))
                            pokeElemOff sB (vextractLane (Proxy @3) v) (toIntegral (base + 3 * padS))

                  outerProduct64 ::
                    ( e (SIMDVector e 4 Float),
                      e (SIMDVector e 4 Float),
                      e (SIMDVector e 4 Float),
                      e (SIMDVector e 4 Float)
                    ) ->
                    m ()
                  outerProduct64 (fA0, fA1, fB0, fB1) = do
                    let aLanes =
                          [ vextractLane (Proxy @0) fA0,
                            vextractLane (Proxy @1) fA0,
                            vextractLane (Proxy @2) fA0,
                            vextractLane (Proxy @3) fA0,
                            vextractLane (Proxy @0) fA1,
                            vextractLane (Proxy @1) fA1,
                            vextractLane (Proxy @2) fA1,
                            vextractLane (Proxy @3) fA1
                          ]
                        bLanes =
                          [ vextractLane (Proxy @0) fB0,
                            vextractLane (Proxy @1) fB0,
                            vextractLane (Proxy @2) fB0,
                            vextractLane (Proxy @3) fB0,
                            vextractLane (Proxy @0) fB1,
                            vextractLane (Proxy @1) fB1,
                            vextractLane (Proxy @2) fB1,
                            vextractLane (Proxy @3) fB1
                          ]
                        bIndexed = zip [0 :: Int ..] bLanes
                    -- Snake traversal across columns for register-bank reuse
                    forM_ (zip3 [0 :: Int ..] aLanes accRefs) $ \(rIdx, av, rowRefs) -> do
                      let cols = if even rIdx then zip bIndexed rowRefs else reverse (zip bIndexed rowRefs)
                      forM_ cols $ \((_, bv), accR) -> do
                        cur <- readRef accR
                        writeRef accR (semiringFMA (Proxy @StandardSR) cur av bv)

                  computeStage :: e Int32 -> m ()
                  computeStage stIdx = do
                    let stOff = stIdx * stageElems
                        pA0 = ptrIndex sA (toIntegral (stOff + m0))
                        pA1 = ptrIndex sA (toIntegral (stOff + m1))
                        pB0 = ptrIndex sB (toIntegral (stOff + n0))
                        pB1 = ptrIndex sB (toIntegral (stOff + n1))
                        loadFrags :: Int -> m (e (SIMDVector e 4 Float), e (SIMDVector e 4 Float), e (SIMDVector e 4 Float), e (SIMDVector e 4 Float))
                        loadFrags kk = do
                          let off = fromIntegral (kk * 132) :: e Int64
                          fA0 <- vloadAligned @m @e @4 @Float (ptrIndex pA0 off)
                          fA1 <- vloadAligned @m @e @4 @Float (ptrIndex pA1 off)
                          fB0 <- vloadAligned @m @e @4 @Float (ptrIndex pB0 off)
                          fB1 <- vloadAligned @m @e @4 @Float (ptrIndex pB1 off)
                          pure (fA0, fA1, fB0, fB1)
                        goK :: Int -> (e (SIMDVector e 4 Float), e (SIMDVector e 4 Float), e (SIMDVector e 4 Float), e (SIMDVector e 4 Float)) -> m ()
                        goK kk curFrags
                          | kk < 7 = do
                              nxtFrags <- loadFrags (kk + 1)
                              outerProduct64 curFrags
                              goK (kk + 1) nxtFrags
                          | otherwise = outerProduct64 curFrags
                    frags0 <- loadFrags 0
                    goK 0 frags0

              -- Prologue: load tile 0 into stage 0
              initA <- loadGlobalA 0
              initB <- loadGlobalB 0
              storeSharedA 0 initA
              storeSharedB 0 initB
              syncBlock

              -- Main software-pipelined K-loop (peeled last tile -> ZERO hasNext branch!)
              when (nKTiles >= 2) $
                rangeM (0 :: e Int64) (fromIntegral (nKTiles - 1)) $ \tileIdx -> do
                  let curSt = toIntegral (tileIdx `iand` 1) :: e Int32
                      nxtSt = 1 - curSt
                  -- Issue global LDG.E.128 into registers BEFORE computing curSt!
                  prefA <- loadGlobalA (tileIdx + 1)
                  prefB <- loadGlobalB (tileIdx + 1)
                  computeStage curSt
                  storeSharedA nxtSt prefA
                  storeSharedB nxtSt prefB
                  syncBlock

              -- Epilogue: compute final K-tile
              computeStage (fromIntegral ((nKTiles - 1) `mod` 2))

              -- Write back 8x8 register tile (coalesced STG.E.128 when direct & aligned)
              let rowCoords =
                    [rowBase + toIntegral m0 + fromIntegral r | r <- [0 :: Int .. 3]]
                      ++ [rowBase + toIntegral m1 + fromIntegral r | r <- [0 :: Int .. 3]]
                  col0 = colBase + toIntegral n0
                  col1 = colBase + toIntegral n1
                  canDirectVecC =
                    gsStrideCN gs == 1
                      && gsN gs `mod` 4 == 0
                      && gsStrideCM gs `mod` 4 == 0
                      && gsStrideCB gs `mod` 4 == 0
              case (mDirectOut, canDirectVecC) of
                (Just outPtr, True) ->
                  forM_ (zip rowCoords accRefs) $ \(gM, rowRefs) -> do
                    let doRow = do
                          vals <- mapM readRef rowRefs
                          case vals of
                            [c0, c1, c2, c3, c4, c5, c6, c7] -> do
                              let v0 = vfromLanes @e @4 @Float [c0, c1, c2, c3]
                                  v1 = vfromLanes @e @4 @Float [c4, c5, c6, c7]
                                  rowPtr = ptrIndex outPtr (cBatchBase + gM * sCM)
                              if exactN
                                then do
                                  vstoreAligned @m @e @4 @Float (ptrIndex rowPtr col0) v0
                                  vstoreAligned @m @e @4 @Float (ptrIndex rowPtr col1) v1
                                else do
                                  whenM_ (col0 `lt` nE) $
                                    vstoreAligned @m @e @4 @Float (ptrIndex rowPtr col0) v0
                                  whenM_ (col1 `lt` nE) $
                                    vstoreAligned @m @e @4 @Float (ptrIndex rowPtr col1) v1
                            _ -> pure ()
                    if exactM then doRow else whenM_ (gM `lt` mE) doRow
                _ ->
                  let colCoords =
                        [col0 + fromIntegral c | c <- [0 :: Int .. 3]]
                          ++ [col1 + fromIntegral c | c <- [0 :: Int .. 3]]
                   in forM_ (zip rowCoords accRefs) $ \(gM, rowRefs) ->
                        forM_ (zip colCoords rowRefs) $ \(gN, accR) -> do
                          let doElem = readRef accR >>= writeOut bz gM gN
                          if exactM && exactN
                            then doElem
                            else whenM_ ((gM `lt` mE) `land` (gN `lt` nE)) doElem

--------------------------------------------------------------------------------
-- 4. CUDA Tensor Core WMMA GEMM Kernels (TF32 / FP16 / BF16)
--------------------------------------------------------------------------------

-- | CUDA Tensor Core TF32 (@16×16×8@) GEMM kernel for 'Float' contractions
-- (SM >= 8.0 when 'PrecisionAllowTF32' is enabled; also runs deterministically
-- under 'CUDAIOM' and 'CUDADejaFuM'!).
--
-- Launch with @grid = (ceil(N/16), ceil(M/16), B)@, @block = (32, 1, 1)@ (1 warp/CTA).
cudaWMMAGemmTF32Kernel ::
  forall m e.
  (CmdCUDA m e) =>
  TileTraversalOrder ->
  GemmStrides ->
  e (Ptr Float) ->
  e (Ptr Float) ->
  (e Int64 -> e Int64 -> e Int64 -> e Float -> m ()) ->
  m ()
cudaWMMAGemmTF32Kernel trav gs aPtr bPtr writeOut =
  withJanusType @Float @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        ti <- ask
        let lane = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
            rawBx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
            rawBy = toIntegral (_cudaThreadInfoBlockIdxY ti) :: e Int64
            bz = toIntegral (_cudaThreadInfoBlockIdxZ ti) :: e Int64
            gX = (gsN gs + 15) `div` 16
            gY = (gsM gs + 15) `div` 16
            (bx, by) = cudaSwizzleTileCoords2D trav gX gY rawBx rawBy
            mE = fromIntegral (gsM gs) :: e Int64
            nE = fromIntegral (gsN gs) :: e Int64
            kE = fromIntegral (gsK gs) :: e Int64
            aBatchBase = bz * fromIntegral (gsStrideAB gs)
            bBatchBase = bz * fromIntegral (gsStrideBB gs)
            sAM = fromIntegral (gsStrideAM gs) :: e Int64
            sAK = fromIntegral (gsStrideAK gs) :: e Int64
            sBK = fromIntegral (gsStrideBK gs) :: e Int64
            sBN = fromIntegral (gsStrideBN gs) :: e Int64
            nKTiles = (gsK gs + 7) `div` 8
        withSharedArray (Proxy @128) $ \(sA :: e (Ptr Float)) ->
          withSharedArray (Proxy @128) $ \(sB :: e (Ptr Float)) ->
            withSharedArray (Proxy @256) $ \(sC :: e (Ptr Float)) -> do
              -- Zero sC[16x16] cooperatively across 32 lanes (8 elems/lane)
              forM_ [0 :: Int .. 7] $ \k ->
                pokeElemOff sC 0 (lane + fromIntegral (k * 32))
              syncBlock
              rangeM 0 (fromIntegral nKTiles) $ \tileIdx -> do
                let kStart = tileIdx * 8
                -- Load sA[16x8] (128 elems = 4 elems/lane)
                forM_ [0 :: Int .. 3] $ \k -> do
                  let idx = lane + fromIntegral (k * 32)
                      r = idx `quotient` 8
                      c = idx `remainder` 8
                      gM = by * 16 + r
                      gK = kStart + c
                  ifThenElseM_
                    ((gM `lt` mE) `land` (gK `lt` kE))
                    (peekElemOff aPtr (aBatchBase + gM * sAM + gK * sAK) >>= \v -> pokeElemOff sA v idx)
                    (pokeElemOff sA 0 idx)
                -- Load sB[8x16] (128 elems = 4 elems/lane)
                forM_ [0 :: Int .. 3] $ \k -> do
                  let idx = lane + fromIntegral (k * 32)
                      r = idx `quotient` 16
                      c = idx `remainder` 16
                      gK = kStart + r
                      gN = bx * 16 + c
                  ifThenElseM_
                    ((gK `lt` kE) `land` (gN `lt` nE))
                    (peekElemOff bPtr (bBatchBase + gK * sBK + gN * sBN) >>= \v -> pokeElemOff sB v idx)
                    (pokeElemOff sB 0 idx)
                syncBlock
                -- Execute Tensor Core 16x16x8 TF32 MMA!
                wmmaMmaTileTF32 True sA 8 sB 16 sC 16
                syncBlock
              -- Store sC[16x16] to global memory / fused epilogue (8 elems/lane)
              forM_ [0 :: Int .. 7] $ \k -> do
                let idx = lane + fromIntegral (k * 32)
                    r = idx `quotient` 16
                    c = idx `remainder` 16
                    gM = by * 16 + r
                    gN = bx * 16 + c
                whenM_ ((gM `lt` mE) `land` (gN `lt` nE)) $ do
                  val <- peekElemOff sC idx
                  writeOut bz gM gN val

-- | CUDA Tensor Core FP16 (@16×16×16@ -> FP32) GEMM kernel using
-- 'wmmaMmaTileFP16' (@Numeric.Half.Half@ inputs, @Float@ accumulator/output).
-- Launch with @grid = (ceil(N/16), ceil(M/16), 1)@, @block = (32, 1, 1)@.
cudaWMMAMatmulFP16Kernel ::
  forall m e.
  (CmdCUDA m e) =>
  Int -> -- M
  Int -> -- N
  Int -> -- K
  e (Ptr Half) ->
  e (Ptr Half) ->
  e (Ptr Float) ->
  m ()
cudaWMMAMatmulFP16Kernel mDim nDim kDim aPtr bPtr cPtr =
  withJanusType @Half @e $
    withJanusType @Float @e $
      withJanusType @Int64 @e $
        withJanusType @Word16 @e $
          withJanusType @Bool @e $ do
          ti <- ask
          let lane = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              bx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              by = toIntegral (_cudaThreadInfoBlockIdxY ti) :: e Int64
              mE = fromIntegral mDim :: e Int64
              nE = fromIntegral nDim :: e Int64
              kE = fromIntegral kDim :: e Int64
              nKTiles = (kDim + 15) `div` 16
          withSharedArray (Proxy @256) $ \(sA :: e (Ptr Half)) ->
            withSharedArray (Proxy @256) $ \(sB :: e (Ptr Half)) ->
              withSharedArray (Proxy @256) $ \(sC :: e (Ptr Float)) -> do
                forM_ [0 :: Int .. 7] $ \k ->
                  pokeElemOff sC 0 (lane + fromIntegral (k * 32))
                syncBlock
                rangeM 0 (fromIntegral nKTiles) $ \tileIdx -> do
                  let kStart = tileIdx * 16
                  forM_ [0 :: Int .. 7] $ \k -> do
                    let idx = lane + fromIntegral (k * 32)
                        r = idx `quotient` 16
                        c = idx `remainder` 16
                        gM = by * 16 + r
                        gK = kStart + c
                        gK2 = kStart + r
                        gN = bx * 16 + c
                        sAU16 = fromVoidPtr (toVoidPtr sA) :: e (Ptr Word16)
                        sBU16 = fromVoidPtr (toVoidPtr sB) :: e (Ptr Word16)
                    ifThenElseM_
                      ((gM `lt` mE) `land` (gK `lt` kE))
                      (peekElemOff aPtr (gM * kE + gK) >>= \v -> pokeElemOff sA v idx)
                      (pokeElemOff sAU16 0 idx)
                    ifThenElseM_
                      ((gK2 `lt` kE) `land` (gN `lt` nE))
                      (peekElemOff bPtr (gK2 * nE + gN) >>= \v -> pokeElemOff sB v idx)
                      (pokeElemOff sBU16 0 idx)
                  syncBlock
                  wmmaMmaTileFP16 True sA 16 sB 16 sC 16
                  syncBlock
                forM_ [0 :: Int .. 7] $ \k -> do
                  let idx = lane + fromIntegral (k * 32)
                      r = idx `quotient` 16
                      c = idx `remainder` 16
                      gM = by * 16 + r
                      gN = bx * 16 + c
                  whenM_ ((gM `lt` mE) `land` (gN `lt` nE)) $
                    peekElemOff sC idx >>= \v -> pokeElemOff cPtr v (gM * nE + gN)

-- | CUDA Tensor Core BF16 (@16×16×16@ -> FP32) GEMM kernel using
-- 'wmmaMmaTileBF16' (@BFloat16@ inputs, @Float@ accumulator/output).
cudaWMMAMatmulBF16Kernel ::
  forall m e.
  (CmdCUDA m e) =>
  Int -> -- M
  Int -> -- N
  Int -> -- K
  e (Ptr BFloat16) ->
  e (Ptr BFloat16) ->
  e (Ptr Float) ->
  m ()
cudaWMMAMatmulBF16Kernel mDim nDim kDim aPtr bPtr cPtr =
  withJanusType @BFloat16 @e $
    withJanusType @Float @e $
      withJanusType @Int64 @e $
        withJanusType @Word16 @e $
          withJanusType @Bool @e $ do
          ti <- ask
          let lane = toIntegral (_cudaThreadInfoThreadIdxX ti) :: e Int64
              bx = toIntegral (_cudaThreadInfoBlockIdxX ti) :: e Int64
              by = toIntegral (_cudaThreadInfoBlockIdxY ti) :: e Int64
              mE = fromIntegral mDim :: e Int64
              nE = fromIntegral nDim :: e Int64
              kE = fromIntegral kDim :: e Int64
              nKTiles = (kDim + 15) `div` 16
          withSharedArray (Proxy @256) $ \(sA :: e (Ptr BFloat16)) ->
            withSharedArray (Proxy @256) $ \(sB :: e (Ptr BFloat16)) ->
              withSharedArray (Proxy @256) $ \(sC :: e (Ptr Float)) -> do
                forM_ [0 :: Int .. 7] $ \k ->
                  pokeElemOff sC 0 (lane + fromIntegral (k * 32))
                syncBlock
                rangeM 0 (fromIntegral nKTiles) $ \tileIdx -> do
                  let kStart = tileIdx * 16
                  forM_ [0 :: Int .. 7] $ \k -> do
                    let idx = lane + fromIntegral (k * 32)
                        r = idx `quotient` 16
                        c = idx `remainder` 16
                        gM = by * 16 + r
                        gK = kStart + c
                        gK2 = kStart + r
                        gN = bx * 16 + c
                        sAU16 = fromVoidPtr (toVoidPtr sA) :: e (Ptr Word16)
                        sBU16 = fromVoidPtr (toVoidPtr sB) :: e (Ptr Word16)
                    ifThenElseM_
                      ((gM `lt` mE) `land` (gK `lt` kE))
                      (peekElemOff aPtr (gM * kE + gK) >>= \v -> pokeElemOff sA v idx)
                      (pokeElemOff sAU16 0 idx)
                    ifThenElseM_
                      ((gK2 `lt` kE) `land` (gN `lt` nE))
                      (peekElemOff bPtr (gK2 * nE + gN) >>= \v -> pokeElemOff sB v idx)
                      (pokeElemOff sBU16 0 idx)
                  syncBlock
                  wmmaMmaTileBF16 True sA 16 sB 16 sC 16
                  syncBlock
                forM_ [0 :: Int .. 7] $ \k -> do
                  let idx = lane + fromIntegral (k * 32)
                      r = idx `quotient` 16
                      c = idx `remainder` 16
                      gM = by * 16 + r
                      gN = bx * 16 + c
                  whenM_ ((gM `lt` mE) `land` (gN `lt` nE)) $
                    peekElemOff sC idx >>= \v -> pokeElemOff cPtr v (gM * nE + gN)

--------------------------------------------------------------------------------
-- 5. Real Warp-Shuffle Butterfly Reduction (__shfl_down_sync)
--------------------------------------------------------------------------------

-- | Warp-level synchronous butterfly reduction using @__shfl_down_sync@
-- across all 32 lanes of a warp. Supports all native hardware shuffle scalars
-- ('Float', 'Double', 'Int32', 'Int64', 'Word32', 'Word64') AND composite
-- 'SIMDPair' accumulators (e.g. online 'LogSumExpOp').
--
-- Returns @(didWarpReduce, lane0Value)@: when @True@, lane 0 of every warp
-- holds the reduced warp total across its 32 lanes!
cudaWarpReduceVal ::
  forall op a m e.
  (CmdCUDA m e, TensorMonoid op a) =>
  Proxy op ->
  e (MonoidAcc op a) ->
  m (Bool, e (MonoidAcc op a))
cudaWarpReduceVal pOp v0 =
  case eqT @(MonoidAcc op a) @Float of
    Just Refl -> (,) True <$> shflReduceScalar v0
    Nothing -> case eqT @(MonoidAcc op a) @Double of
      Just Refl -> (,) True <$> shflReduceScalar v0
      Nothing -> case eqT @(MonoidAcc op a) @Int32 of
        Just Refl -> (,) True <$> shflReduceScalar v0
        Nothing -> case eqT @(MonoidAcc op a) @Int64 of
          Just Refl -> (,) True <$> shflReduceScalar v0
          Nothing -> case eqT @(MonoidAcc op a) @Word32 of
            Just Refl -> (,) True <$> shflReduceScalar v0
            Nothing -> case eqT @(MonoidAcc op a) @Word64 of
              Just Refl -> (,) True <$> shflReduceScalar v0
              Nothing -> case eqT @(MonoidAcc op a) @(SIMDPair Float Float) of
                Just Refl -> (,) True <$> shflReducePair @Float v0
                Nothing -> case eqT @(MonoidAcc op a) @(SIMDPair Double Double) of
                  Just Refl -> (,) True <$> shflReducePair @Double v0
                  Nothing -> pure (False, v0)
  where
    fullMask = 0xffffffff :: e Word32
    deltas = [16, 8, 4, 2, 1 :: Int32]

    shflReduceScalar ::
      (CmdWarpShuffle m e (MonoidAcc op a)) =>
      e (MonoidAcc op a) ->
      m (e (MonoidAcc op a))
    shflReduceScalar val0 = go val0 deltas
      where
        go acc [] = pure acc
        go acc (d : ds) = do
          other <- shflDownSync fullMask acc (fromIntegral d)
          go (monoidCombine @op @a pOp acc other) ds

    shflReducePair ::
      forall s.
      (MonoidAcc op a ~ SIMDPair s s, TensorScalar s, CmdWarpShuffle m e s) =>
      e (SIMDPair s s) ->
      m (e (SIMDPair s s))
    shflReducePair val0 =
      withJanusType @s @e $
        let go :: e (SIMDPair s s) -> [Int32] -> m (e (SIMDPair s s))
            go acc [] = pure acc
            go acc (d : ds) = do
              o1 <- shflDownSync fullMask (fstPair acc) (fromIntegral d)
              o2 <- shflDownSync fullMask (sndPair acc) (fromIntegral d)
              go (monoidCombine @op @a pOp acc (mkPair o1 o2)) ds
         in go val0 deltas

--------------------------------------------------------------------------------
-- 6. Coalesced 128-bit Vectorized Global Copy (float4 / double2)
--------------------------------------------------------------------------------

-- | Coalesced 128-bit vectorized copy kernel using @float4@ ('Float') or
-- @double2@ ('Double') when @nElems >= 16@, with exact scalar tail handling.
cudaVecCopyKernel ::
  forall a m e.
  (CmdCUDA m e, TensorScalar a) =>
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
cudaVecCopyKernel nElems srcPtr dstPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      ti <- ask
      let tid0 = toIntegral (_cudaThreadInfoBlockIdxX ti * _cudaThreadInfoBlockDimX ti + _cudaThreadInfoThreadIdxX ti) :: e Int64
          stride = toIntegral (_cudaThreadInfoGridDimX ti * _cudaThreadInfoBlockDimX ti) :: e Int64
      case (nElems >= 16, eqT @a @Float, eqT @a @Double) of
        (True, Just Refl, _) -> do
          let nVec = nElems `div` 4
              nVecE = fromIntegral nVec :: e Int64
              iters = (nVecE + stride - 1) `quotient` stride
              hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
          rangeHintM hint 0 iters $ \k -> do
            let vi = tid0 + k * stride
            whenM_ (vi `lt` nVecE) $ do
              let off = vi * 4
              v <- vload @m @e @4 @Float (ptrIndex srcPtr off)
              vstore @m @e @4 @Float (ptrIndex dstPtr off) v
          -- Scalar tail (0..3 elements)
          let tailStart = fromIntegral (nVec * 4) :: e Int64
              nE = fromIntegral nElems :: e Int64
          whenM_ (tid0 `lt` (nE - tailStart)) $ do
            let idx = tailStart + tid0
            v <- peekElemOff srcPtr idx
            pokeElemOff dstPtr v idx
        (True, _, Just Refl) -> do
          let nVec = nElems `div` 2
              nVecE = fromIntegral nVec :: e Int64
              iters = (nVecE + stride - 1) `quotient` stride
              hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
          rangeHintM hint 0 iters $ \k -> do
            let vi = tid0 + k * stride
            whenM_ (vi `lt` nVecE) $ do
              let off = vi * 2
              v <- vload @m @e @2 @Double (ptrIndex srcPtr off)
              vstore @m @e @2 @Double (ptrIndex dstPtr off) v
          let tailStart = fromIntegral (nVec * 2) :: e Int64
              nE = fromIntegral nElems :: e Int64
          whenM_ (tid0 `lt` (nE - tailStart)) $ do
            let idx = tailStart + tid0
            v <- peekElemOff srcPtr idx
            pokeElemOff dstPtr v idx
        _ -> do
          let nE = fromIntegral nElems :: e Int64
              iters = (nE + stride - 1) `quotient` stride
          rangeM 0 iters $ \k -> do
            let i = tid0 + k * stride
            whenM_ (i `lt` nE) $
              peekElemOff srcPtr i >>= \v -> pokeElemOff dstPtr v i
