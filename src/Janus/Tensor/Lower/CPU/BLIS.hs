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
--   block-prefix pass) over any reified (possibly non-commutative)
--   'Monoid'.
module Janus.Tensor.Lower.CPU.BLIS
  ( -- * BLAS-3 / LAPACK Option Enums
    TriSide (..),
    TriUplo (..),
    TriTrans (..),
    TriDiag (..),
    WritebackMode (..),

    -- * BLIS Virtual Input \/ Output Abstractions (Zero-Materialization Fusion)
    BLISInput (..),
    BLISOutput (..),

    -- * Cooperative Grid vs. Fork-Join BLIS Dispatch
    BLISDispatch (..),
    BLISDispatchSIMD (..),
    forkJoinBLISDispatch,
    forkJoinBLISDispatchSIMD,
    gridDispatchRange,
    gridDispatchRangeNoSync,
    gridBLISDispatch,
    gridBLISDispatchSIMD,

    -- * BLIS 5-Loop Contraction Microkernels (Real & Complex + Level-1/2)
    lowerBLISContractSIMD,
    lowerBLISContractSIMDWithLayouts,
    lowerBLISContractSIMDWithIO,
    lowerBLISContractSIMDWithIODispatch,
    lowerBLISContractGeneric,
    lowerBLISContractGenericWithLayouts,
    lowerBLISContractGenericWithIO,
    lowerBLISContractGenericWithIODispatch,
    lowerBLISTraceSIMD,
    lowerBLISTraceSIMDWithIO,
    lowerBLISTraceSIMDWithIODispatch,

    -- * In-Place Strided Level-3 BLIS Primitives (Real & Complex)
    blisGemmUpdateSIMD,
    blisGemmUpdateSIMDWithBounds,
    blisGemmUpdateSIMDWithBoundsDispatch,
    blisGemmUpdateGeneric,
    blisSyrkUpdateSIMD,
    blisSyrkUpdateSIMDWithBounds,
    blisSyrkUpdateSIMDWithBoundsDispatch,
    blisSyrkUpdateGeneric,
    blisSyr2kUpdateSIMD,
    blisSyr2kUpdateSIMDDispatch,
    blisSyr2kUpdateGeneric,

    -- * Layout-Aware Element Read / Write Helpers
    readPtrWithLayout,
    writePtrWithLayout,

    -- * L1-Tiled 2D / Batched N-D Transpose
    lowerTiledTransposeCPU,
    lowerTiledTransposeCPUWithIO,
    lowerTiledTransposeBatchedCPUWithIO,
    lowerTiledTransposeBatchedCPUWithIODispatch,

    -- * Work-Efficient O(N) Parallel Associative Scan
    lowerTwoPassAssocScanCPU,
    lowerTwoPassAssocScanCPUDispatch,

    -- * Helper Stride Computation
    computeAxisStrides,
    withPanelBuffer,
  )
where

import Control.Monad (forM_, when)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Char8 as BS8
import Data.Complex (Complex)
import Data.Int (Int32, Int64)
import qualified Data.IntMap.Strict as IM
import qualified Data.Kind as K
import Data.Proxy (Proxy (..))
import Data.Typeable ((:~:) (Refl), eqT, typeRep)
import Data.Word (Word64, Word8)
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat, Nat, natVal)
import Janus.Backend.C.CUDA.Types (CmdSync (..))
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
import Janus.Constraints (CmdJanus, CmdLocalFun (emitLocalFunArgsM_), withJanusType)
import Janus.Expression.Bits (ExpBits (..))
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
import Janus.SPMD.Types (ExpPair)
import Janus.Tensor.Algebra
  ( BooleanSR,
    ExpSemiringSIMD (..),
    MaxMinSR,
    MinMaxSR,
    StandardSR,
    TensorScalar (..),
    TensorSemiring (..),
    TropicalMaxSR,
    TropicalMinSR,
  )
import Janus.Tensor.Compile.Layout
  ( HilbertMode (..),
    LayoutAddrE (..),
    MortonMode (..),
    PadSpec (..),
    TensorLayout (..),
    TriOrder (..),
    decomposeFlatRowMajorM,
    evalLayoutAddrM,
    evalLayoutDecodeE,
    layoutPhysicalSize,
    layoutRequiresMasking,
  )
import Janus.Tensor.Compile.LoopSchedule (CPUMicroSchedule (..), TileTraversalOrder (..))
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

-- | Compute exact physical element strides for any affine 'LayoutStrided'
-- (including column-major, transposed N-D, and SIMD-padded row-major layouts)
-- so BLIS packing and writeback skip 'decomposeFlatRowMajorM' completely.
stridedLayoutStrides :: TensorLayout -> [Int] -> Maybe [Int]
stridedLayoutStrides (LayoutStrided perm pads) dims
  | length perm == length dims && not (null dims) =
      let applyPad PadNone n = n
          applyPad (PadAlign k) n = if k <= 1 then n else ((n + k - 1) `div` k) * k
          applyPad (PadExtra k) n = n + max 0 k
          permDims = [dims !! a | a <- perm]
          paddedDims = zipWith applyPad (pads <> repeat PadNone) permDims
          permStrides = drop 1 (scanr (*) 1 paddedDims)
          invMap = zip perm permStrides
       in Just [maybe 1 id (lookup a invMap) | a <- [0 .. length dims - 1]]
stridedLayoutStrides _ _ = Nothing

-- | Witness selecting one of the SIMD-accelerated contraction semirings
-- ('StandardSR', 'TropicalMaxSR', 'TropicalMinSR') inside polymorphic worker
-- callbacks without requiring extra typeclass dictionaries on 'CmdParSIMD'.
data BLISSimdSR sr where
  BLISSRStd :: BLISSimdSR StandardSR
  BLISSRTropMax :: BLISSimdSR TropicalMaxSR
  BLISSRTropMin :: BLISSimdSR TropicalMinSR
  BLISSRMaxMin :: BLISSimdSR MaxMinSR
  BLISSRMinMax :: BLISSimdSR MinMaxSR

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
  (CmdJanus m e, ExpPair e, TensorScalar a) =>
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

-- | Allocate a 64-byte-aligned panel buffer with an explicit stack-size limit:
-- uses stack storage via 'withStackBytes' when @<= stackLimitBytes@, and the
-- persistent mapped scratch pool ('scratchAcquire'\/'scratchRelease') for
-- larger cache panels to eliminate per-call @mmap@\/@munmap@ soft page faults.
withPanelBufferWithLimit ::
  forall a m e r.
  (CmdJanus m e, CmdStackArray m e, Storable a, TensorScalar a) =>
  Int ->
  Int ->
  (e (Ptr a) -> m r) ->
  m r
withPanelBufferWithLimit stackLimitBytes nElems k =
  withJanusType @a @e $ do
    let nBytes = max 64 (nElems * sizeOf (undefined :: a))
    if nBytes <= stackLimitBytes
      then withStackBytes nBytes $ \raw ->
        k (fromVoidPtr (toVoidPtr raw))
      else do
        raw <- scratchAcquire (fromIntegral nBytes)
        res <- k (fromVoidPtr raw)
        scratchRelease raw
        pure res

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
withPanelBuffer = withPanelBufferWithLimit 4096

--------------------------------------------------------------------------------
-- 1B. Cooperative Grid vs. Fork-Join BLIS Dispatch
--------------------------------------------------------------------------------

-- | Parallel dispatch strategy for portable 'CmdParWorker' BLIS kernels,
-- tiled transposes, and 2-pass scans.
data BLISDispatch m e = BLISDispatch
  { bdRunRange ::
      forall ts.
      String ->
      e Int64 ->
      e Int64 ->
      e Int64 ->
      LocalArgs e ts ->
      ( forall m0 e0.
        (CmdParWorker m0 e0) =>
        e0 Int32 ->
        e0 Int64 ->
        e0 Int64 ->
        LocalArgs e0 ts ->
        m0 ()
      ) ->
      m (),
    bdRunRangeNoSync ::
      forall ts.
      String ->
      e Int64 ->
      e Int64 ->
      e Int64 ->
      LocalArgs e ts ->
      ( forall m0 e0.
        (CmdParWorker m0 e0) =>
        e0 Int32 ->
        e0 Int64 ->
        e0 Int64 ->
        LocalArgs e0 ts ->
        m0 ()
      ) ->
      m (),
    bdLeadOnly :: m () -> m (),
    bdLeadOnlyNoSync :: m () -> m (),
    bdAcquireSharedPanel ::
      forall a.
      (Storable a, TensorScalar a) =>
      Int -> -- pointer broadcast slot index (0..7)
      Int -> -- stack limit (used in fork-join mode)
      Int -> -- element count
      (e (Ptr a) -> m ()) ->
      m (),
    bdMaxWorkers :: !Int,
    bdIsCoopGrid :: !Bool
  }

-- | SIMD-capable parallel dispatch strategy for AVX-512\/AVX2\/SSE2 BLIS
-- kernels.
data BLISDispatchSIMD m e = BLISDispatchSIMD
  { bdsBase :: !(BLISDispatch m e),
    bdsRunRangeSIMD ::
      forall ts.
      String ->
      e Int64 ->
      e Int64 ->
      e Int64 ->
      LocalArgs e ts ->
      ( forall m0 e0.
        (CmdParSIMDWorker m0 e0) =>
        e0 Int32 ->
        e0 Int64 ->
        e0 Int64 ->
        LocalArgs e0 ts ->
        m0 ()
      ) ->
      m (),
    bdsRunRangeSIMDNoSync ::
      forall ts.
      String ->
      e Int64 ->
      e Int64 ->
      e Int64 ->
      LocalArgs e ts ->
      ( forall m0 e0.
        (CmdParSIMDWorker m0 e0) =>
        e0 Int32 ->
        e0 Int64 ->
        e0 Int64 ->
        LocalArgs e0 ts ->
        m0 ()
      ) ->
      m ()
  }

forkJoinBLISDispatch ::
  forall m e.
  (CmdParWorker m e) =>
  Int ->
  BLISDispatch m e
forkJoinBLISDispatch maxW =
  BLISDispatch
    { bdRunRange = parallelForRangeM,
      bdRunRangeNoSync = parallelForRangeM,
      bdLeadOnly = id,
      bdLeadOnlyNoSync = id,
      bdAcquireSharedPanel = \_ lim nElems k -> withPanelBufferWithLimit lim nElems k,
      bdMaxWorkers = max 1 maxW,
      bdIsCoopGrid = False
    }

forkJoinBLISDispatchSIMD ::
  forall m e.
  (CmdParSIMDWorker m e) =>
  Int ->
  BLISDispatchSIMD m e
forkJoinBLISDispatchSIMD maxW =
  BLISDispatchSIMD
    { bdsBase = forkJoinBLISDispatch maxW,
      bdsRunRangeSIMD = parallelForRangeSIMDM,
      bdsRunRangeSIMDNoSync = parallelForRangeSIMDM
    }

-- | Partition @[lo, hi)@ into contiguous balanced slices across
-- @(globalTid, nThreads)@ honoring @minGrain@, and execute @body@ in place
-- with ZERO nested launches and NO trailing barrier.
{-# INLINABLE gridDispatchRangeNoSync #-}
gridDispatchRangeNoSync ::
  forall m e.
  (CmdJanus m e) =>
  e Int64 -> -- globalTid
  e Int64 -> -- nThreads
  e Int64 -> -- lo
  e Int64 -> -- hi
  e Int64 -> -- minGrain
  (e Int32 -> e Int64 -> e Int64 -> m ()) ->
  m ()
gridDispatchRangeNoSync gTid nThr lo hi minGrain body =
  withJanusType @Int64 @e $
    withJanusType @Int32 @e $ do
      let total = hi - lo
      whenM_ (total `gt` 0) $ do
        let grain = ifThenElse (minGrain `gt` 0) minGrain 1
            maxChunks = (total + grain - 1) `quotient` grain
            nChunks = ifThenElse (maxChunks `lt` nThr) maxChunks nThr
        whenM_ (gTid `lt` nChunks) $ do
          let baseSz = total `quotient` nChunks
              remSz = total `remainder` nChunks
              hasExtra = gTid `lt` remSz
              extraBefore = ifThenElse hasExtra gTid remSz
              chunkLo = lo + gTid * baseSz + extraBefore
              chunkSz = baseSz + ifThenElse hasExtra 1 0
              chunkHi = chunkLo + chunkSz
          body (toIntegral gTid) chunkLo chunkHi

-- | Partition @[lo, hi)@ into contiguous balanced slices across
-- @(globalTid, nThreads)@ honoring @minGrain@, execute @body@ in place with
-- ZERO nested launches, and synchronize via 'syncGrid'.
{-# INLINABLE gridDispatchRange #-}
gridDispatchRange ::
  forall m e.
  (CmdJanus m e, CmdSync m) =>
  e Int64 -> -- globalTid
  e Int64 -> -- nThreads
  e Int64 -> -- lo
  e Int64 -> -- hi
  e Int64 -> -- minGrain
  (e Int32 -> e Int64 -> e Int64 -> m ()) ->
  m ()
gridDispatchRange gTid nThr lo hi minGrain body = do
  gridDispatchRangeNoSync gTid nThr lo hi minGrain body
  syncGrid

-- | Zero-launch cooperative grid 'BLISDispatch' running inside a single
-- Argobots grid kernel.
gridBLISDispatch ::
  forall m e.
  (CmdParWorker m e, CmdSync m) =>
  Int -> -- max workers (for per-ULT packA slot sizing)
  e Int64 -> -- globalTid
  e Int64 -> -- nThreads
  e (Ptr (Ptr Word8)) -> -- shared pointer broadcast array (8 slots = 64B) in grid scratch tail
  e (Ptr Word8) -> -- static shared BLIS panel arena (3 slots x blisSlotBytes)
  Int -> -- blisSlotBytes (0 disables static arena)
  BLISDispatch m e
gridBLISDispatch maxW gTid nThr ptrSlots blisArena blisSlotBytes =
  BLISDispatch
    { bdRunRange = \_ lo hi grain args body ->
        gridDispatchRange gTid nThr lo hi grain (\wid cLo cHi -> body wid cLo cHi args),
      bdRunRangeNoSync = \_ lo hi grain args body ->
        gridDispatchRangeNoSync gTid nThr lo hi grain (\wid cLo cHi -> body wid cLo cHi args),
      bdLeadOnly = \act -> do
        whenM_ (gTid `eq` 0) act
        syncGrid,
      bdLeadOnlyNoSync = \act ->
        whenM_ (gTid `eq` 0) act,
      bdAcquireSharedPanel = \slotIdx _ nElems (k :: e (Ptr a) -> m ()) ->
        withJanusType @a @e $
          withJanusType @(Ptr Word8) @e $ do
            let nBytes = max 64 (nElems * sizeOf (undefined :: a))
            if slotIdx >= 0 && slotIdx < 3 && nBytes <= blisSlotBytes
              then
                let pOff = ptrAdd blisArena (fromIntegral (slotIdx * blisSlotBytes))
                 in k (fromVoidPtr (toVoidPtr pOff))
              else do
                let slotP = ptrIndex ptrSlots (fromIntegral slotIdx)
                whenM_ (gTid `eq` 0) $ do
                  p <- scratchAcquire (fromIntegral nBytes)
                  poke slotP (fromVoidPtr p)
                syncGrid
                pRaw <- peek slotP
                k (fromVoidPtr (toVoidPtr pRaw))
                syncGrid
                whenM_ (gTid `eq` 0) $
                  scratchRelease (toVoidPtr pRaw),
      bdMaxWorkers = max 1 maxW,
      bdIsCoopGrid = True
    }

-- | Zero-launch cooperative grid 'BLISDispatchSIMD' preserving full
-- AVX-512\/AVX2\/SSE2 BLIS microkernels inside a single Argobots grid kernel.
gridBLISDispatchSIMD ::
  forall m e.
  (CmdParSIMDWorker m e, CmdSync m) =>
  Int ->
  e Int64 ->
  e Int64 ->
  e (Ptr (Ptr Word8)) ->
  e (Ptr Word8) ->
  Int ->
  BLISDispatchSIMD m e
gridBLISDispatchSIMD maxW gTid nThr ptrSlots blisArena blisSlotBytes =
  BLISDispatchSIMD
    { bdsBase = gridBLISDispatch maxW gTid nThr ptrSlots blisArena blisSlotBytes,
      bdsRunRangeSIMD = \_ lo hi grain args body ->
        gridDispatchRange gTid nThr lo hi grain (\wid cLo cHi -> body wid cLo cHi args),
      bdsRunRangeSIMDNoSync = \_ lo hi grain args body ->
        gridDispatchRangeNoSync gTid nThr lo hi grain (\wid cLo cHi -> body wid cLo cHi args)
    }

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
-- | Generalized BLIS SIMD microkernel parameterized over any 'ExpSemiringSIMD'
-- ('StandardSR', 'TropicalMaxSR', 'TropicalMinSR') and supporting either direct
-- vectorized writeback to @cTilePtr@ (@Nothing@) or L1-resident fused epilogue
-- draining (@Just emitCell@) so fused GEMM+epilogue stays on the fast shared-L3 path.
blisSimdMicroKernelCore ::
  forall sr v a m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v a,
    KnownNat v,
    TensorSemiring sr a,
    ExpSemiringSIMD sr e v a,
    JanusTyped e (SIMDVector e v a),
    CmdSIMDMem m e v a
  ) =>
  Proxy sr ->
  Proxy v ->
  Int ->
  Int ->
  Int ->
  Int ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e Int64 ->
  Bool ->
  Bool ->
  Maybe (e Int64 -> e Int64 -> e a -> m ()) ->
  m ()
blisSimdMicroKernelCore pSR pV mr nVecsRaw unrollK prefDist kc actualM actualN packA packB cTilePtr ldc accumC knownFullTile mEpilogue =
  case mEpilogue of
    Just _ ->
      blisSimdMicroKernelCoreInline pSR pV mr nVecsRaw unrollK prefDist kc actualM actualN packA packB cTilePtr ldc accumC knownFullTile mEpilogue
    Nothing ->
      withJanusType @a @e $
        withJanusType @Int64 @e $
          let vInt = fromIntegral (natVal pV) :: Int
              nVecs = max 1 (min 4 nVecsRaw)
              ukKey = show (typeRep pSR, typeRep (Proxy @a), vInt, mr, nVecs, unrollK, prefDist, accumC, knownFullTile)
              ukHash = take 12 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack ukKey))))
              ukName =
                "blis_uk_v"
                  <> show vInt
                  <> "_"
                  <> show mr
                  <> "x"
                  <> show (nVecs * vInt)
                  <> "_"
                  <> (if accumC then "a1" else "a0")
                  <> (if knownFullTile then "f1" else "f0")
                  <> "_"
                  <> ukHash
           in emitLocalFunArgsM_
                ukName
                ( \_ (LACons fKc (LACons fM (LACons fN (LACons fA (LACons fB (LACons fC (LACons fLdc LANil))))))) ->
                    blisSimdMicroKernelCoreInline pSR pV mr nVecsRaw unrollK prefDist fKc fM fN fA fB fC fLdc accumC knownFullTile Nothing
                )
                (LACons kc (LACons actualM (LACons actualN (LACons packA (LACons packB (LACons cTilePtr (LACons ldc LANil)))))))

blisSimdMicroKernelCoreInline ::
  forall sr v a m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v a,
    KnownNat v,
    TensorSemiring sr a,
    ExpSemiringSIMD sr e v a,
    JanusTyped e (SIMDVector e v a),
    CmdSIMDMem m e v a
  ) =>
  Proxy sr ->
  Proxy v ->
  Int ->
  Int ->
  Int ->
  Int ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  e Int64 ->
  Bool ->
  Bool ->
  Maybe (e Int64 -> e Int64 -> e a -> m ()) ->
  m ()
blisSimdMicroKernelCoreInline pSR pV mr nVecsRaw unrollK prefDist kc actualM actualN packA packB cTilePtr ldc accumC knownFullTile mEpilogue =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let vInt = fromIntegral (natVal pV) :: Int
            nVecs = max 1 (min 4 nVecsRaw)
            nr = nVecs * vInt
            vE = fromIntegral vInt :: e Int64
            nrE = fromIntegral nr :: e Int64
            mrE = fromIntegral mr :: e Int64
            isFullTile = (actualM `eq` mrE) `land` (actualN `eq` nrE)
            emitPrefetchC =
              forM_ [0 .. mr - 1] $ \rIdx ->
                prefetchWrite 3 (ptrIndex cTilePtr (fromIntegral rIdx * ldc))
        -- Prefetch C tile rows into L1 before K-loop writeback (skip when pure
        -- non-accumulating epilogue never touches cTilePtr)
        when (prefDist > 0 && (case mEpilogue of Nothing -> True; Just _ -> accumC)) $
          if knownFullTile
            then emitPrefetchC
            else whenM_ isFullTile emitPrefetchC
        -- Allocate nVecs * MR vector accumulator registers initialized to semiring zero
        accRefs <-
          sequence
            [ sequence [newRef (vSrZero pSR pV (Proxy @a)) | _ <- [0 .. nVecs - 1]]
              | _ <- [0 .. mr - 1]
            ]
        -- K-loop keeping all nVecs*MR vector accumulators pinned in hardware
        -- YMM/ZMM registers with Phase-3 K-unrolling and L1 read prefetching.
        let prefE = fromIntegral prefDist :: e Int64
            stepK :: e Int64 -> m ()
            stepK k = do
              let aBase = k * mrE
                  bBase = k * nrE
              when (prefDist > 0) $ do
                let pK = k + prefE
                prefetchRead 0 (ptrIndex packB (pK * nrE))
                prefetchRead 0 (ptrIndex packA (pK * mrE))
              bVecs <-
                sequence
                  [ vload @m @e @v @a (ptrIndex packB (bBase + fromIntegral cIdx * vE))
                    | cIdx <- [0 .. nVecs - 1]
                  ]
              forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, rowRefs) -> do
                aScalar <- peekElemOff packA (aBase + fromIntegral rIdx)
                let aVec = vsplat @e @v @a aScalar
                forM_ (zip rowRefs bVecs) $ \(rRef, bV) -> do
                  cV <- readRef rRef
                  writeRef rRef (vSrFma pSR aVec bV cV)
            kHint =
              LoopHint
                { lhUnroll = if unrollK > 1 then Just unrollK else Nothing,
                  lhIvdep = True,
                  lhStep = 1
                }
        rangeHintM kHint 0 kc stepK

        case mEpilogue of
          Just emitCell ->
            -- L1-hot MR x NR stack spill followed by fused epilogue drain
            withStackBytes (mr * nr * sizeOf (undefined :: a)) $ \tmpRaw -> do
              let tmpP = fromVoidPtr (toVoidPtr tmpRaw) :: e (Ptr a)
              forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, rowRefs) -> do
                let tRow = ptrIndex tmpP (fromIntegral rIdx * nrE)
                forM_ (zip [0 :: Int ..] rowRefs) $ \(cIdx, rRef) -> do
                  v0 <- readRef rRef
                  v <-
                    if accumC && knownFullTile
                      then do
                        let cRow = ptrIndex cTilePtr (fromIntegral rIdx * ldc)
                        old <- vload @m @e @v @a (ptrIndex cRow (fromIntegral cIdx * vE))
                        pure (vSrAdd pSR old v0)
                      else pure v0
                  vstore @m @e @v @a (ptrIndex tRow (fromIntegral cIdx * vE)) v
              rangeM 0 actualM $ \r ->
                rangeM 0 actualN $ \c -> do
                  val0 <- peekElemOff tmpP (r * nrE + c)
                  val <-
                    if accumC && not knownFullTile
                      then do
                        old <- peekElemOff cTilePtr (r * ldc + c)
                        pure (semiringAdd pSR old val0)
                      else pure val0
                  emitCell r c val
          Nothing -> do
            -- Writeback: interior tiles skip the runtime check & stack buffer completely.
            let emitFullWriteback =
                  forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, rowRefs) -> do
                    let rowPtr = ptrIndex cTilePtr (fromIntegral rIdx * ldc)
                    forM_ (zip [0 :: Int ..] rowRefs) $ \(cIdx, rRef) -> do
                      v <- readRef rRef
                      let dstP = ptrIndex rowPtr (fromIntegral cIdx * vE)
                      if accumC
                        then do
                          old <- vload @m @e @v @a dstP
                          vstore @m @e @v @a dstP (vSrAdd pSR old v)
                        else vstore @m @e @v @a dstP v
            if knownFullTile
              then emitFullWriteback
              else
                ifThenElseM_
                  isFullTile
                  emitFullWriteback
                  ( -- Stack-spill tiny MR x NR buffer to scatter boundary edge cleanly
                    withStackBytes (mr * nr * sizeOf (undefined :: a)) $ \tmpRaw -> do
                      let tmpP = fromVoidPtr (toVoidPtr tmpRaw) :: e (Ptr a)
                      forM_ (zip [0 :: Int ..] accRefs) $ \(rIdx, rowRefs) -> do
                        let tRow = ptrIndex tmpP (fromIntegral rIdx * nrE)
                        forM_ (zip [0 :: Int ..] rowRefs) $ \(cIdx, rRef) -> do
                          v <- readRef rRef
                          vstore @m @e @v @a (ptrIndex tRow (fromIntegral cIdx * vE)) v
                      rangeM 0 actualM $ \r ->
                        rangeM 0 actualN $ \c -> do
                          val <- peekElemOff tmpP (r * nrE + c)
                          let dstIdx = r * ldc + c
                          if accumC
                            then do
                              old <- peekElemOff cTilePtr dstIdx
                              pokeElemOff cTilePtr (semiringAdd pSR old val) dstIdx
                            else pokeElemOff cTilePtr val dstIdx
                  )

-- | Branch-free unrolled packing of A micro-panels @[mpLo .. mpHi)@ into
-- @packA[(mp - mpLo) * mr * kc + k * mr + r]@, with pointer-hoisted fast path
-- when @A@ is contiguous along @K@ (standard row-major NN\/NT).
packAPanelRange ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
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
  if aContigK
    then
      withJanusType @a @e $
        withJanusType @Int64 @e $
          let pkKey = show ("packA", typeRep (Proxy @a), mr, aStrideM)
              pkHash = take 12 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack pkKey))))
              pkName = "blis_packa_m" <> show mr <> "_" <> pkHash
           in emitLocalFunArgsM_
                pkName
                ( \_ (LACons fZero (LACons fBatch (LACons fL (LACons fM (LACons fKc (LACons fP0 (LACons fLo (LACons fHi (LACons fPack LANil))))))))) ->
                    let readAContig mG kG = peekElemOff fL (fBatch + mG * fromIntegral aStrideM + kG)
                     in packAPanelRangeInline mr fZero True aStrideM fBatch fL fM fKc fP0 fLo fHi readAContig fPack
                )
                (LACons zeroE (LACons aBatchOff (LACons lP (LACons mDimE (LACons kc (LACons p0 (LACons mpLo (LACons mpHi (LACons packA LANil)))))))))
    else packAPanelRangeInline mr zeroE False aStrideM aBatchOff lP mDimE kc p0 mpLo mpHi readA packA

packAPanelRangeInline ::
  forall a m e.
  (CmdJanus m e, TensorScalar a) =>
  Int ->
  e a ->
  Bool ->
  Int ->
  e Int64 ->
  e (Ptr a) ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  (e Int64 -> e Int64 -> m (e a)) ->
  e (Ptr a) ->
  m ()
packAPanelRangeInline mr zeroE aContigK aStrideM aBatchOff lP mDimE kc p0 mpLo mpHi readA packA =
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
                    rangeM 0 mrE $ \rE -> do
                      v <- readA (iRow + rE) kGlobal
                      pokeElemOff packA v (dstBase + rE)
            )
            ( rangeHintM (LoopHint (Just 2) True 1) 0 kc $ \k -> do
                let dstBase = panelBase + k * mrE
                    kGlobal = p0 + k
                rangeM 0 mrE $ \rE -> do
                  let mGlobal = iRow + rE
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
  Int -> -- nVecs (nr = nVecs * v)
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
packBPanelRangeSIMD pV nVecsRaw zeroE bContigN bStrideK bBatchOff rP kc curNc p0 j0 npLo npHi readB packB =
  if bContigN
    then
      withJanusType @a @e $
        withJanusType @Int64 @e $
          let vInt = fromIntegral (natVal pV) :: Int
              nVecs = max 1 (min 4 nVecsRaw)
              pkKey = show ("packB", typeRep (Proxy @a), vInt, nVecs, bStrideK)
              pkHash = take 12 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack pkKey))))
              pkName = "blis_packb_v" <> show vInt <> "_n" <> show (nVecs * vInt) <> "_" <> pkHash
           in emitLocalFunArgsM_
                pkName
                ( \_ (LACons fZero (LACons fBatch (LACons fR (LACons fKc (LACons fNc (LACons fP0 (LACons fJ0 (LACons fLo (LACons fHi (LACons fPack LANil)))))))))) ->
                    let readBContig kG nG = peekElemOff fR (fBatch + kG * fromIntegral bStrideK + nG)
                     in packBPanelRangeSIMDInline pV nVecsRaw fZero True bStrideK fBatch fR fKc fNc fP0 fJ0 fLo fHi readBContig fPack
                )
                (LACons zeroE (LACons bBatchOff (LACons rP (LACons kc (LACons curNc (LACons p0 (LACons j0 (LACons npLo (LACons npHi (LACons packB LANil))))))))))
    else packBPanelRangeSIMDInline pV nVecsRaw zeroE False bStrideK bBatchOff rP kc curNc p0 j0 npLo npHi readB packB

packBPanelRangeSIMDInline ::
  forall v a m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v a,
    KnownNat v,
    TensorScalar a,
    JanusTyped e (SIMDVector e v a),
    CmdSIMDMem m e v a
  ) =>
  Proxy v ->
  Int ->
  e a ->
  Bool ->
  Int ->
  e Int64 ->
  e (Ptr a) ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  (e Int64 -> e Int64 -> m (e a)) ->
  e (Ptr a) ->
  m ()
packBPanelRangeSIMDInline pV nVecsRaw zeroE bContigN bStrideK bBatchOff rP kc curNc p0 j0 npLo npHi readB packB =
  withJanusType @a @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let vInt = fromIntegral (natVal pV) :: Int
            nVecs = max 1 (min 4 nVecsRaw)
            nr = nVecs * vInt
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
                    forM_ [0 .. nVecs - 1] $ \cIdx -> do
                      let offE = fromIntegral cIdx * vE
                      v <- vload @m @e @v @a (ptrIndex srcP offE)
                      vstoreAligned @m @e @v @a (ptrIndex dstP offE) v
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

-- | Contraction\/transpose operand source for CPU BLIS kernels: either a
-- materialized pointer (optionally with a custom 'TensorLayout') or a virtual
-- element evaluator (e.g. an inlined 'NFor'/'NReindex' prologue) evaluated
-- directly into BLIS's small L1\/L2 panel buffers without materializing the
-- full tensor in DRAM.
data BLISInput (envTs :: [K.Type]) (a :: K.Type)
  = BLISInputPtr !(Maybe (TensorLayout, [Int]))
  | BLISInputVirtual !(forall m0 e0. (CmdParWorker m0 e0) => LocalArgs e0 envTs -> e0 Int64 -> m0 (e0 a))

-- | Contraction\/transpose output sink for CPU BLIS kernels: either a
-- materialized buffer (optionally with a custom 'TensorLayout') or a fused
-- output epilogue callback draining directly from BLIS's L2-hot @cStage@ tile
-- buffer (avoiding full output materialization when non-manifest, or avoiding
-- a second DRAM pass when manifest with fused post-bindings).
data BLISOutput (envTs :: [K.Type]) (a :: K.Type)
  = BLISOutputPtr !(Maybe (TensorLayout, [Int]))
  | BLISOutputEpilogue !(forall m0 e0. (CmdParWorker m0 e0) => LocalArgs e0 envTs -> e0 Int64 -> e0 a -> m0 ())

blisInputIsContigPtr :: BLISInput envTs a -> Bool
blisInputIsContigPtr (BLISInputPtr Nothing) = True
blisInputIsContigPtr _ = False

blisOutputIsContigPtr :: BLISOutput envTs a -> Bool
blisOutputIsContigPtr (BLISOutputPtr Nothing) = True
blisOutputIsContigPtr _ = False

readBLISInput ::
  forall envTs a m0 e0.
  (CmdParWorker m0 e0, TensorScalar a) =>
  BLISInput envTs a ->
  LocalArgs e0 envTs ->
  e0 (Ptr a) ->
  e0 Int64 ->
  m0 (e0 a)
readBLISInput (BLISInputPtr mLay) _ ptr off = readPtrWithLayout mLay ptr off
readBLISInput (BLISInputVirtual evalFn) envArgs _ off = evalFn envArgs off

writeBLISOutput ::
  forall envTs a m0 e0.
  (CmdParWorker m0 e0, TensorScalar a) =>
  BLISOutput envTs a ->
  LocalArgs e0 envTs ->
  e0 (Ptr a) ->
  e0 a ->
  e0 Int64 ->
  m0 ()
writeBLISOutput (BLISOutputPtr mLay) _ ptr val off = writePtrWithLayout mLay ptr val off
writeBLISOutput (BLISOutputEpilogue epFn) envArgs _ val off = epFn envArgs off val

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
    32
    l2Bytes0
    (16 * 1024 * 1024)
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
  Int -> -- hardware SIMD width in bytes (e.g. 64=AVX-512, 32=AVX2, 16=SSE2)
  Int -> -- private L2 cache size in bytes
  Int -> -- shared L3 cache size in bytes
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
lowerBLISContractSIMDWithLayouts usePar parThresh numCores0 simdBytes0 l2Bytes0 l3Bytes0 mSched pSR verts meta mLayA mLayB mLayC lhsPtr rhsPtr outPtr =
  lowerBLISContractSIMDWithIO
    usePar
    parThresh
    numCores0
    simdBytes0
    l2Bytes0
    l3Bytes0
    mSched
    pSR
    verts
    meta
    LANil
    (BLISInputPtr mLayA)
    (BLISInputPtr mLayB)
    (BLISOutputPtr mLayC)
    lhsPtr
    rhsPtr
    outPtr

-- | Full virtual-I\/O BLIS 5-loop contraction engine supporting both
-- pointer-backed (possibly custom-layout) AND virtual 'NFor'/'NReindex'
-- prologue operands packed directly into small L1\/L2 panel buffers, plus
-- fused L1\/L2-tile output epilogues avoiding full-@C@ DRAM materialization.
lowerBLISContractSIMDWithIO ::
  forall sr a envTs m e.
  (CmdParSIMDWorker m e, TensorSemiring sr a) =>
  Bool -> -- useParallel
  Int -> -- parallelThreshold
  Int -> -- physical core count
  Int -> -- hardware SIMD width in bytes (e.g. 64=AVX-512, 32=AVX2, 16=SSE2)
  Int -> -- private L2 cache size in bytes
  Int -> -- shared L3 cache size in bytes
  Maybe CPUMicroSchedule ->
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs -> -- shared worker environment pointers
  BLISInput envTs a -> -- LHS source (ptr or virtual prologue)
  BLISInput envTs a -> -- RHS source (ptr or virtual prologue)
  BLISOutput envTs a -> -- Output sink (ptr or fused epilogue)
  e (Ptr a) -> -- lhsPtr (unused when BLISInputVirtual)
  e (Ptr a) -> -- rhsPtr (unused when BLISInputVirtual)
  e (Ptr a) -> -- outPtr (unused when BLISOutputEpilogue)
  m ()
lowerBLISContractSIMDWithIO usePar parThresh numCores0 =
  lowerBLISContractSIMDWithIODispatch (forkJoinBLISDispatchSIMD (max 1 numCores0)) usePar parThresh numCores0

-- | Dispatch-parameterized variant of 'lowerBLISContractSIMDWithIO' supporting
-- both fork-join ('forkJoinBLISDispatchSIMD') and zero-launch cooperative
-- Argobots grid ('gridBLISDispatchSIMD') execution.
lowerBLISContractSIMDWithIODispatch ::
  forall sr a envTs m e.
  (CmdParSIMDWorker m e, TensorSemiring sr a) =>
  BLISDispatchSIMD m e ->
  Bool -> -- useParallel
  Int -> -- parallelThreshold
  Int -> -- physical core count
  Int -> -- hardware SIMD width in bytes (e.g. 64=AVX-512, 32=AVX2, 16=SSE2)
  Int -> -- private L2 cache size in bytes
  Int -> -- shared L3 cache size in bytes
  Maybe CPUMicroSchedule ->
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs -> -- shared worker environment pointers
  BLISInput envTs a -> -- LHS source (ptr or virtual prologue)
  BLISInput envTs a -> -- RHS source (ptr or virtual prologue)
  BLISOutput envTs a -> -- Output sink (ptr or fused epilogue)
  e (Ptr a) -> -- lhsPtr (unused when BLISInputVirtual)
  e (Ptr a) -> -- rhsPtr (unused when BLISInputVirtual)
  e (Ptr a) -> -- outPtr (unused when BLISOutputEpilogue)
  m ()
lowerBLISContractSIMDWithIODispatch disp usePar parThresh numCores0 simdBytes0 l2Bytes0 l3Bytes0 mSched pSR verts meta envArgs inA inB outC lhsPtr rhsPtr outPtr =
  let bDim = product [IM.findWithDefault 1 v verts | v <- bsBatch meta]
      mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
      nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
      kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
      numCores = max 1 numCores0
      simdBytes = max 16 simdBytes0
      l2Bytes = max 65536 l2Bytes0
      l3Bytes = max l2Bytes l3Bytes0
      -- Derive default SIMD lanes from hardware profile (unlocking AVX-512
      -- under OptClassic and defaultCPUMicroSchedule where cmsVecWidth == 1);
      -- PrecisionIEEE is enforced by the caller in CPU.hs before entering SIMD.
      vwFor elemB =
        let hwDef = max 1 (simdBytes `div` elemB)
         in case mSched of
              Just cs | cmsVecWidth cs > 1 -> cmsVecWidth cs
              _ -> hwDef
      -- Require enough arithmetic work (>= 2048 FMAs) to amortize 5-loop panel
      -- packing & microkernel setup; tiny matrices (e.g. 4x4, 6x6, 6x24x6)
      -- run faster and compile 10x smaller via direct register-accumulated loops.
      canBlisGemm = mDim >= 4 && nDim >= 4 && kDim >= 4 && mDim * nDim * kDim >= 2048
      canBlisComplexGemm = mDim >= 2 && nDim >= 2 && kDim >= 2 && mDim * nDim * kDim >= 1024
      -- Level-1/2 fast paths handle both contiguous pointers AND virtual inputs/epilogues
      -- (custom physical TensorLayouts fall through to generic layout-aware tiling).
      noCustomLayA = case inA of BLISInputPtr (Just _) -> False; _ -> True
      noCustomLayB = case inB of BLISInputPtr (Just _) -> False; _ -> True
      noCustomLayC = case outC of BLISOutputPtr (Just _) -> False; _ -> True
      canBlisL12 = kDim >= 4 && noCustomLayA && noCustomLayB && noCustomLayC
      fallbackGeneric =
        lowerBLISContractGenericWithIODispatch (bdsBase disp) usePar parThresh mSched pSR verts meta envArgs inA inB outC lhsPtr rhsPtr outPtr
      dispatchRealSimd ::
        forall sr'.
        (TensorSemiring sr' a) =>
        BLISSimdSR sr' ->
        Int ->
        (forall v. (SIMDShape v a, KnownNat v, ExpSemiringSIMD sr' e v a, JanusTyped e (SIMDVector e v a), ExpSIMDVec e v a, ExpSIMDArith e v a, ExpSIMDFloat e v a, CmdSIMDMem m e v a) => BLISShape v a -> m ()) ->
        m ()
      dispatchRealSimd srTag elemB kRun =
        let vw = vwFor elemB
         in case (srTag, eqT @a @Float, eqT @a @Double) of
              (BLISSRStd, Just Refl, _) ->
                if vw >= 16 then kRun BLISFloat16 else if vw >= 8 then kRun BLISFloat8 else kRun BLISFloat4
              (BLISSRStd, _, Just Refl) ->
                if vw >= 8 then kRun BLISDouble8 else if vw >= 4 then kRun BLISDouble4 else kRun BLISDouble2
              (BLISSRTropMax, Just Refl, _) ->
                if vw >= 16 then kRun BLISFloat16 else if vw >= 8 then kRun BLISFloat8 else kRun BLISFloat4
              (BLISSRTropMax, _, Just Refl) ->
                if vw >= 8 then kRun BLISDouble8 else if vw >= 4 then kRun BLISDouble4 else kRun BLISDouble2
              (BLISSRTropMin, Just Refl, _) ->
                if vw >= 16 then kRun BLISFloat16 else if vw >= 8 then kRun BLISFloat8 else kRun BLISFloat4
              (BLISSRTropMin, _, Just Refl) ->
                if vw >= 8 then kRun BLISDouble8 else if vw >= 4 then kRun BLISDouble4 else kRun BLISDouble2
              (BLISSRMaxMin, Just Refl, _) ->
                if vw >= 16 then kRun BLISFloat16 else if vw >= 8 then kRun BLISFloat8 else kRun BLISFloat4
              (BLISSRMaxMin, _, Just Refl) ->
                if vw >= 8 then kRun BLISDouble8 else if vw >= 4 then kRun BLISDouble4 else kRun BLISDouble2
              (BLISSRMinMax, Just Refl, _) ->
                if vw >= 16 then kRun BLISFloat16 else if vw >= 8 then kRun BLISFloat8 else kRun BLISFloat4
              (BLISSRMinMax, _, Just Refl) ->
                if vw >= 8 then kRun BLISDouble8 else if vw >= 4 then kRun BLISDouble4 else kRun BLISDouble2
              _ -> fallbackGeneric
   in case (eqT @sr @StandardSR, eqT @sr @TropicalMaxSR, eqT @sr @TropicalMinSR, eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
        (Just Refl, _, _, Just Refl, _, _, _)
          | vwFor 4 <= 1 -> fallbackGeneric
          | canBlisGemm ->
              dispatchRealSimd BLISSRStd 4 $ \sh ->
                runBLISSIMD disp BLISSRStd sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim == 1 && length (bsK meta) == 1 ->
              let vw = vwFor 4
               in if vw >= 16
                    then runBLISDotReal disp BLISFloat16 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISDotReal disp BLISFloat8 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
                        else runBLISDotReal disp BLISFloat4 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && nDim == 1 && mDim >= 1 && length (bsM meta) <= 1 && length (bsK meta) == 1 ->
              let vw = vwFor 4
               in if vw >= 16
                    then runBLISGemvReal disp BLISFloat16 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISGemvReal disp BLISFloat8 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGemvReal disp BLISFloat4 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim >= 4 && length (bsN meta) == 1 && length (bsK meta) == 1 ->
              let vw = vwFor 4
               in if vw >= 16
                    then runBLISGevmReal disp BLISFloat16 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISGevmReal disp BLISFloat8 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGevmReal disp BLISFloat4 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
        (Just Refl, _, _, _, Just Refl, _, _)
          | vwFor 8 <= 1 -> fallbackGeneric
          | canBlisGemm ->
              dispatchRealSimd BLISSRStd 8 $ \sh ->
                runBLISSIMD disp BLISSRStd sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim == 1 && length (bsK meta) == 1 ->
              let vw = vwFor 8
               in if vw >= 8
                    then runBLISDotReal disp BLISDouble8 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISDotReal disp BLISDouble4 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
                        else runBLISDotReal disp BLISDouble2 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && nDim == 1 && mDim >= 1 && length (bsM meta) <= 1 && length (bsK meta) == 1 ->
              let vw = vwFor 8
               in if vw >= 8
                    then runBLISGemvReal disp BLISDouble8 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISGemvReal disp BLISDouble4 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGemvReal disp BLISDouble2 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim >= 4 && length (bsN meta) == 1 && length (bsK meta) == 1 ->
              let vw = vwFor 8
               in if vw >= 8
                    then runBLISGevmReal disp BLISDouble8 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISGevmReal disp BLISDouble4 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGevmReal disp BLISDouble2 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
        -- TropicalMaxSR SIMD BLIS GEMM (Float & Double)
        (_, Just Refl, _, Just Refl, _, _, _)
          | vwFor 4 > 1 && canBlisGemm ->
              dispatchRealSimd BLISSRTropMax 4 $ \sh ->
                runBLISSIMD disp BLISSRTropMax sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
        (_, Just Refl, _, _, Just Refl, _, _)
          | vwFor 8 > 1 && canBlisGemm ->
              dispatchRealSimd BLISSRTropMax 8 $ \sh ->
                runBLISSIMD disp BLISSRTropMax sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
        -- TropicalMinSR SIMD BLIS GEMM (Float & Double)
        (_, _, Just Refl, Just Refl, _, _, _)
          | vwFor 4 > 1 && canBlisGemm ->
              dispatchRealSimd BLISSRTropMin 4 $ \sh ->
                runBLISSIMD disp BLISSRTropMin sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
        (_, _, Just Refl, _, Just Refl, _, _)
          | vwFor 8 > 1 && canBlisGemm ->
              dispatchRealSimd BLISSRTropMin 8 $ \sh ->
                runBLISSIMD disp BLISSRTropMin sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
        -- MaxMinSR / MinMaxSR SIMD BLIS GEMM (Float & Double)
        _
          | Just Refl <- eqT @sr @MaxMinSR,
            Just Refl <- eqT @a @Float,
            vwFor 4 > 1 && canBlisGemm ->
              dispatchRealSimd BLISSRMaxMin 4 $ \sh ->
                runBLISSIMD disp BLISSRMaxMin sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | Just Refl <- eqT @sr @MaxMinSR,
            Just Refl <- eqT @a @Double,
            vwFor 8 > 1 && canBlisGemm ->
              dispatchRealSimd BLISSRMaxMin 8 $ \sh ->
                runBLISSIMD disp BLISSRMaxMin sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | Just Refl <- eqT @sr @MinMaxSR,
            Just Refl <- eqT @a @Float,
            vwFor 4 > 1 && canBlisGemm ->
              dispatchRealSimd BLISSRMinMax 4 $ \sh ->
                runBLISSIMD disp BLISSRMinMax sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | Just Refl <- eqT @sr @MinMaxSR,
            Just Refl <- eqT @a @Double,
            vwFor 8 > 1 && canBlisGemm ->
              dispatchRealSimd BLISSRMinMax 8 $ \sh ->
                runBLISSIMD disp BLISSRMinMax sh usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
        -- Complex Float (GEMM + SIMD DOT/GEMV/GEVM)
        (Just Refl, _, _, _, _, Just Refl, _)
          | vwFor 4 <= 1 -> fallbackGeneric
          | canBlisComplexGemm ->
              let vw = vwFor 4
               in if vw >= 16
                    then runBLISComplexContract disp BLISFloat16 usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISComplexContract disp BLISFloat8 usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISComplexContract disp BLISFloat4 usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim == 1 && length (bsK meta) == 1 ->
              let vw = vwFor 4
               in if vw >= 16
                    then runBLISDotComplex disp BLISFloat16 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISDotComplex disp BLISFloat8 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
                        else runBLISDotComplex disp BLISFloat4 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && nDim == 1 && mDim >= 1 && length (bsM meta) <= 1 && length (bsK meta) == 1 ->
              let vw = vwFor 4
               in if vw >= 16
                    then runBLISGemvComplex disp BLISFloat16 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISGemvComplex disp BLISFloat8 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGemvComplex disp BLISFloat4 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim >= 4 && length (bsN meta) == 1 && length (bsK meta) == 1 ->
              let vw = vwFor 4
               in if vw >= 16
                    then runBLISGevmComplex disp BLISFloat16 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 8
                        then runBLISGevmComplex disp BLISFloat8 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGevmComplex disp BLISFloat4 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
        -- Complex Double (GEMM + SIMD DOT/GEMV/GEVM)
        (Just Refl, _, _, _, _, _, Just Refl)
          | vwFor 8 <= 1 -> fallbackGeneric
          | canBlisComplexGemm ->
              let vw = vwFor 8
               in if vw >= 8
                    then runBLISComplexContract disp BLISDouble8 usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISComplexContract disp BLISDouble4 usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISComplexContract disp BLISDouble2 usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim == 1 && length (bsK meta) == 1 ->
              let vw = vwFor 8
               in if vw >= 8
                    then runBLISDotComplex disp BLISDouble8 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISDotComplex disp BLISDouble4 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
                        else runBLISDotComplex disp BLISDouble2 usePar parThresh numCores verts meta envArgs inA inB outC kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && nDim == 1 && mDim >= 1 && length (bsM meta) <= 1 && length (bsK meta) == 1 ->
              let vw = vwFor 8
               in if vw >= 8
                    then runBLISGemvComplex disp BLISDouble8 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISGemvComplex disp BLISDouble4 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGemvComplex disp BLISDouble2 usePar parThresh numCores verts meta envArgs inA inB outC mDim kDim lhsPtr rhsPtr outPtr
          | canBlisL12 && bDim == 1 && mDim == 1 && nDim >= 4 && length (bsN meta) == 1 && length (bsK meta) == 1 ->
              let vw = vwFor 8
               in if vw >= 8
                    then runBLISGevmComplex disp BLISDouble8 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
                    else
                      if vw >= 4
                        then runBLISGevmComplex disp BLISDouble4 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
                        else runBLISGevmComplex disp BLISDouble2 usePar parThresh numCores verts meta envArgs inA inB outC nDim kDim lhsPtr rhsPtr outPtr
        _ ->
          fallbackGeneric

runBLISSIMD ::
  forall sr v a envTs m e.
  ( CmdParSIMDWorker m e,
    SIMDShape v a,
    KnownNat v,
    TensorSemiring sr a,
    ExpSemiringSIMD sr e v a
  ) =>
  BLISDispatchSIMD m e ->
  BLISSimdSR sr ->
  BLISShape v a ->
  Bool ->
  Int ->
  Int ->
  Int ->
  Int ->
  Maybe CPUMicroSchedule ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  Int ->
  Int ->
  Int ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
runBLISSIMD disp srTag shape usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs0 inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let vInt = fromIntegral (natVal (Proxy @v)) :: Int
          elemBytes = sizeOf (undefined :: a)
          isAvx512Shape = vInt * elemBytes >= 64
          maxVecRegs = if isAvx512Shape then 32 else 16
          -- Select NR = nVecs * V from Phase-3 schedule (clamped to [1..4] and
          -- defaulting to 1 when N <= V to avoid wasted SIMD lanes & edge spills).
          nVecsRaw = case mSched >>= \cs -> case cmsRegTile cs of (_ : nrS : _) -> Just ((nrS + vInt - 1) `div` vInt); _ -> Nothing of
            Just nv -> max 1 (min 4 nv)
            Nothing -> if nDim <= vInt then 1 else 2
          nVecs = max 1 (min 4 nVecsRaw)
          nr = nVecs * vInt
          -- Select MR from Phase-3 schedule, respecting exact register file budget
          -- mr * nVecs + nVecs + 2 <= maxVecRegs:
          maxSafeMr = max 1 ((maxVecRegs - nVecs - 2) `div` nVecs)
          mrSched = case mSched >>= safeHead . cmsRegTile of
            Just r | r >= 1 -> min maxSafeMr r
            _ -> min maxSafeMr (if isAvx512Shape then 12 else if vInt >= 8 then 6 else 4)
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
          -- Cache-optimal L1/L2/L3 blocking honoring Phase-3 schedule:
          -- NC is bounded by shared L3 (l3Bytes / 2) rather than private L2,
          -- and MC is bounded by private L2 (l2Bytes / 2).
          roundUpMult k x = ((x + k - 1) `div` k) * k
          kcCap = if isAvx512Shape && elemBytes >= 8 then 192 else 256
          kc = min kDim (max 8 (min kcCap kcRaw))
          maxNcL3 = max nr ((((l3Bytes `div` 2) `div` max 1 (kc * elemBytes)) `div` nr) * nr)
          nc = min nDim (max nr (min maxNcL3 (roundUpMult nr (max nr ncRaw))))
          mcMaxL2 = min 384 (max mr ((((l2Bytes `div` 2) `div` max 1 (kc * elemBytes)) `div` mr) * mr))
          mc = min mDim (max mr (min mcMaxL2 (roundUpMult mr (max mr mcRaw))))
          unrollK = case mSched >>= lookup 3 . cmsUnroll of
            Just u -> max 1 (min 4 u)
            Nothing -> 4
          prefDist = maybe 4 cmsPrefetchDist mSched
          -- Affine LayoutStrided fast path: compute exact physical strides directly
          -- for ColMajor / PaddedRowMajor / permuted strided tensors so BLIS packing
          -- and SIMD C writeback skip decomposeFlatRowMajorM completely.
          labelDims lbls = [IM.findWithDefault 1 v verts | v <- lbls]
          (inAEff, lhsStrides) = case inA of
            BLISInputPtr (Just (layA, dimsA))
              | dimsA == labelDims (bsLhsLabels meta),
                Just pStridesA <- stridedLayoutStrides layA dimsA ->
                  (BLISInputPtr Nothing, IM.fromListWith (+) (zip (bsLhsLabels meta) pStridesA))
            _ -> (inA, computeAxisStrides verts (bsLhsLabels meta))
          (inBEff, rhsStrides) = case inB of
            BLISInputPtr (Just (layB, dimsB))
              | dimsB == labelDims (bsRhsLabels meta),
                Just pStridesB <- stridedLayoutStrides layB dimsB ->
                  (BLISInputPtr Nothing, IM.fromListWith (+) (zip (bsRhsLabels meta) pStridesB))
            _ -> (inB, computeAxisStrides verts (bsRhsLabels meta))
          (outCEff, outStrides) = case outC of
            BLISOutputPtr (Just (layC, dimsC))
              | dimsC == labelDims (bsOutLabels meta),
                Just pStridesC <- stridedLayoutStrides layC dimsC ->
                  (BLISOutputPtr Nothing, IM.fromListWith (+) (zip (bsOutLabels meta) pStridesC))
            _ -> (outC, computeAxisStrides verts (bsOutLabels meta))
          -- Detect LayoutPackedTriangular on square [M,N] or batched [B,M,N] output
          -- so macro-tiles strictly outside the triangle are skipped completely.
          mTriOut :: Maybe TriOrder
          mTriOut = case outCEff of
            BLISOutputPtr (Just (LayoutPackedTriangular [rAx, cAx] bAxs triOrd _ _, dimsC))
              | mDim == nDim
                  && length (bsM meta) == 1
                  && length (bsN meta) == 1
                  && ( (rAx == 0 && cAx == 1 && null bAxs && length dimsC == 2)
                         || (rAx == 1 && cAx == 2 && bAxs == [0] && length dimsC == 3)
                     ) ->
                  Just triOrd
            _ -> Nothing
          -- Contiguity flags for vectorized packB / pointer-hoisted packA / direct C stores
          aContigK =
            blisInputIsContigPtr inAEff
              && length (bsM meta) <= 1
              && length (bsK meta) <= 1
              && (null (bsK meta) || IM.findWithDefault 0 (headDef 0 (bsK meta)) lhsStrides == 1)
          aStrideM =
            if null (bsM meta)
              then 0
              else IM.findWithDefault kDim (headDef 0 (bsM meta)) lhsStrides
          bContigN =
            blisInputIsContigPtr inBEff
              && length (bsK meta) <= 1
              && length (bsN meta) <= 1
              && (null (bsN meta) || IM.findWithDefault 0 (headDef 0 (bsN meta)) rhsStrides == 1)
          bStrideK =
            if null (bsK meta)
              then 0
              else IM.findWithDefault nDim (headDef 0 (bsK meta)) rhsStrides
          isEpilogueC = case outCEff of
            BLISOutputEpilogue _ -> True
            _ -> False
          cContigGeom =
            length (bsM meta) <= 1
              && length (bsN meta) <= 1
              && (null (bsN meta) || IM.findWithDefault 0 (headDef 0 (bsN meta)) outStrides == 1)
          cStrideM =
            if null (bsM meta)
              then 0
              else IM.findWithDefault nDim (headDef 0 (bsM meta)) outStrides
          totalWork = bDim * mDim * nDim * kDim
          parAxesSched = fmap cmsParallelAxes mSched
          schedDisablesPar = parAxesSched == Just []
          schedPrefersBatchPar = parAxesSched == Just [0] && bDim >= 2
          schedGrain = maybe 0 cmsGrainSize mSched
          schedPackB = maybe True (snd . cmsPackOperands) mSched
          schedTallAOrder = maybe False (\cs -> cmsLoopOrder cs == [0, 1, 3, 2]) mSched
          schedTileTrav = maybe TravRowMajor cmsTileTraversal mSched
          doPar = not schedDisablesPar && usePar && numCores >= 2 && totalWork >= max 16384 (parThresh * 16)
          nIrTotal = (mDim + mr - 1) `div` mr
          mcPanels = max 1 (mc `div` mr)
          ncPad = ((nc + nr - 1) `div` nr) * nr
          nMcTilesTotal = (mDim + mc - 1) `div` mc
          nNcTiles = (nDim + nc - 1) `div` nc
          nKcTiles = (kDim + kc - 1) `div` kc
          hasFullTiles = mDim >= mr && nDim >= nr
          hasMTail = mDim `mod` mr /= 0 && nDim >= nr
          hasNTail = nDim `mod` nr /= 0 || (nNcTiles > 1 && nc `mod` nr /= 0)
          isTinyDirect =
            mDim <= 8
              && nDim <= 8
              && kDim <= 8
              && cContigGeom
              && blisInputIsContigPtr inAEff
              && blisInputIsContigPtr inBEff
              && blisOutputIsContigPtr outCEff
          -- Zero-copy B alias when schedule disables B packing and B is already a single contiguous K x NR panel
          aliasPackB = not schedPackB && bContigN && nDim == nr && nNcTiles == 1 && nKcTiles == 1 && bStrideK == nr
          -- Keep BLISOutputEpilogue on the fast shared-L3 path (zero cStage when
          -- nKcTiles == 1; 1 JC-strip cJcStage <= 4 MiB when nKcTiles > 1)!
          useSharedL3 =
            cContigGeom
              && ( blisOutputIsContigPtr outCEff
                     || (isEpilogueC && (nKcTiles == 1 || mDim * nc * elemBytes <= 4 * 1024 * 1024))
                 )

          -- Bring concrete SIMD + ExpSemiringSIMD worker capabilities into scope
          -- inside polymorphic parallelForRangeSIMDM callbacks via the GADTs.
          withBLISWorkerCaps ::
            forall m0 e0.
            (CmdParSIMDWorker m0 e0) =>
            ( ( ExpSemiringSIMD sr e0 v a,
                Num (e0 a),
                JanusTyped e0 (SIMDVector e0 v a),
                ExpSIMDVec e0 v a,
                ExpSIMDArith e0 v a,
                ExpSIMDFloat e0 v a,
                CmdSIMDMem m0 e0 v a
              ) =>
              m0 ()
            ) ->
            m0 ()
          withBLISWorkerCaps k = case (srTag, shape) of
            (BLISSRStd, BLISFloat16) -> k
            (BLISSRStd, BLISFloat8) -> k
            (BLISSRStd, BLISFloat4) -> k
            (BLISSRStd, BLISDouble8) -> k
            (BLISSRStd, BLISDouble4) -> k
            (BLISSRStd, BLISDouble2) -> k
            (BLISSRTropMax, BLISFloat16) -> k
            (BLISSRTropMax, BLISFloat8) -> k
            (BLISSRTropMax, BLISFloat4) -> k
            (BLISSRTropMax, BLISDouble8) -> k
            (BLISSRTropMax, BLISDouble4) -> k
            (BLISSRTropMax, BLISDouble2) -> k
            (BLISSRTropMin, BLISFloat16) -> k
            (BLISSRTropMin, BLISFloat8) -> k
            (BLISSRTropMin, BLISFloat4) -> k
            (BLISSRTropMin, BLISDouble8) -> k
            (BLISSRTropMin, BLISDouble4) -> k
            (BLISSRTropMin, BLISDouble2) -> k
            (BLISSRMaxMin, BLISFloat16) -> k
            (BLISSRMaxMin, BLISFloat8) -> k
            (BLISSRMaxMin, BLISFloat4) -> k
            (BLISSRMaxMin, BLISDouble8) -> k
            (BLISSRMaxMin, BLISDouble4) -> k
            (BLISSRMaxMin, BLISDouble2) -> k
            (BLISSRMinMax, BLISFloat16) -> k
            (BLISSRMinMax, BLISFloat8) -> k
            (BLISSRMinMax, BLISFloat4) -> k
            (BLISSRMinMax, BLISDouble8) -> k
            (BLISSRMinMax, BLISDouble4) -> k
            (BLISSRMinMax, BLISDouble2) -> k

      -- Shared-L3 multi-core BLIS macro-kernel for contiguous-N output C (99% GEMM / batched GEMM).
      -- Packs B ONCE per (JC, PC) in parallel across all physical cores into shared L3 packB,
      -- then parallelizes the macro-kernel across physical cores over M micro-panels (or N
      -- micro-panels for skinny-M shapes), with each core keeping its private packA in L2!
      let runSharedL3Batch ::
            forall m0 e0.
            ( CmdParSIMDWorker m0 e0,
              ExpSemiringSIMD sr e0 v a,
              Num (e0 a),
              JanusTyped e0 (SIMDVector e0 v a),
              ExpSIMDVec e0 v a,
              ExpSIMDArith e0 v a,
              ExpSIMDFloat e0 v a,
              CmdSIMDMem m0 e0 v a
            ) =>
            BLISDispatchSIMD m0 e0 ->
            Bool -> -- parallelize inside this batch?
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 -> -- bIdx
            m0 ()
          runSharedL3Batch disp0 parInner bEnvArgs lP rP oP bIdx =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let mE = fromIntegral mDim :: e0 Int64
                    nE = fromIntegral nDim :: e0 Int64
                    kE = fromIntegral kDim :: e0 Int64
                    kcE = fromIntegral kc :: e0 Int64
                    ncE = fromIntegral nc :: e0 Int64
                    nrE = fromIntegral nr :: e0 Int64
                    mrE = fromIntegral mr :: e0 Int64
                    mcPE = fromIntegral mcPanels :: e0 Int64
                    numCoresE = fromIntegral numCores :: e0 Int64
                    minI x y = ifThenElse (x `lt` y) x y
                    aBatchOff = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                    bBatchOff = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                    cBatchOff = linearizeComposite verts (bsBatch meta) outStrides bIdx
                let packAPerCoreElems = min nIrTotal mcPanels * mr * kc
                    nPackASlots = if parInner then numCores else 1
                    -- Serial main-thread execution has a full OS stack (avoid
                    -- scratchAcquire/aligned_alloc for small 4-16 KiB BLIS panels);
                    -- inside Argobots ULTs keep the conservative 4 KiB cap.
                    panelStackLim = if parInner || bdIsCoopGrid (bdsBase disp0) then 4096 else 16384
                    withBatchBuf :: Int -> Int -> (e0 (Ptr a) -> m0 ()) -> m0 ()
                    withBatchBuf slotIdx nEl kCont =
                      if parInner
                        then bdAcquireSharedPanel (bdsBase disp0) slotIdx panelStackLim nEl kCont
                        else withPanelBufferWithLimit @a panelStackLim nEl kCont
                    withMaybeCStage :: (e0 (Ptr a) -> m0 ()) -> m0 ()
                    withMaybeCStage kCont =
                      if isEpilogueC && nKcTiles > 1
                        then withBatchBuf 2 (mDim * nc) kCont
                        else kCont oP
                    withPackBBuf :: (e0 (Ptr a) -> m0 ()) -> m0 ()
                    withPackBBuf kCont =
                      if aliasPackB
                        then kCont (ptrIndex rP bBatchOff)
                        else withBatchBuf 0 (kc * ncPad) kCont
                withPackBBuf $ \packB ->
                  withBatchBuf 1 (nPackASlots * packAPerCoreElems) $ \packAAllBuf ->
                    withMaybeCStage $ \cWorkBuf ->
                      if not parInner && not isEpilogueC && schedTallAOrder && nMcTilesTotal > 1 && nNcTiles > 1
                        then do
                          -- IC -> PC -> JC loop order (tall-A schedule [0,1,3,2]):
                          -- Packs each MC x KC panel of A ONCE and reuses it across all JC panels of B.
                          let readA0 mI kI =
                                let off =
                                      aBatchOff
                                        + linearizeComposite verts (bsM meta) lhsStrides mI
                                        + linearizeComposite verts (bsK meta) lhsStrides kI
                                 in readBLISInput inAEff bEnvArgs lP off
                              readB0 kI nI =
                                let off =
                                      bBatchOff
                                        + linearizeComposite verts (bsK meta) rhsStrides kI
                                        + linearizeComposite verts (bsN meta) rhsStrides nI
                                 in readBLISInput inBEff bEnvArgs rP off
                              cStrideOutE0 = fromIntegral cStrideM :: e0 Int64
                              zeroPadE0 = semiringZero (Proxy @sr) (Proxy @a)
                          rangeM 0 (fromIntegral nMcTilesTotal) $ \icIdx -> do
                            let cIrLo = icIdx * mcPE
                                cIrHi = minI (fromIntegral nIrTotal) (cIrLo + mcPE)
                                nChunkIr = cIrHi - cIrLo
                                fullMTiles = mE `quotient` mrE
                                fullIrHi = minI cIrHi fullMTiles
                                fullChunkIr = ifThenElse (fullIrHi `gt` cIrLo) (fullIrHi - cIrLo) 0
                            rangeM 0 (fromIntegral nKcTiles) $ \pcIdx -> do
                              let p0 = pcIdx * kcE
                                  curKc = minI kcE (kE - p0)
                              packAPanelRange mr zeroPadE0 aContigK aStrideM aBatchOff lP mE curKc p0 cIrLo cIrHi readA0 packAAllBuf
                              let runJc accFlag =
                                    rangeM 0 (fromIntegral nNcTiles) $ \jcIdx -> do
                                      let j0 = jcIdx * ncE
                                          curNc = minI ncE (nE - j0)
                                          nJr = (curNc + nrE - 1) `quotient` nrE
                                          fullNJr = curNc `quotient` nrE
                                      when (not aliasPackB) $
                                        packBPanelRangeSIMD (Proxy @v) nVecs zeroPadE0 bContigN bStrideK bBatchOff rP curKc curNc p0 j0 0 nJr readB0 packB
                                      when (nDim >= nr) $
                                        rangeM 0 fullNJr $ \jrIdx -> do
                                          let jr = jrIdx * nrE
                                              bPanelPtr = ptrIndex packB (jrIdx * nrE * curKc)
                                          when hasFullTiles $
                                            rangeM 0 fullChunkIr $ \locIr -> do
                                              let iRow = (cIrLo + locIr) * mrE
                                                  aPanelPtr = ptrIndex packAAllBuf (locIr * mrE * curKc)
                                                  cPtr = ptrIndex cWorkBuf (cBatchOff + iRow * cStrideOutE0 + (j0 + jr))
                                              blisSimdMicroKernelCore (Proxy @sr) (Proxy @v) mr nVecs unrollK prefDist curKc mrE nrE aPanelPtr bPanelPtr cPtr cStrideOutE0 accFlag True Nothing
                                          when hasMTail $
                                            rangeM fullChunkIr nChunkIr $ \locIr -> do
                                              let iRow = (cIrLo + locIr) * mrE
                                                  curMr = minI mrE (mE - iRow)
                                                  aPanelPtr = ptrIndex packAAllBuf (locIr * mrE * curKc)
                                                  cPtr = ptrIndex cWorkBuf (cBatchOff + iRow * cStrideOutE0 + (j0 + jr))
                                              blisSimdMicroKernelCore (Proxy @sr) (Proxy @v) mr nVecs unrollK prefDist curKc curMr nrE aPanelPtr bPanelPtr cPtr cStrideOutE0 accFlag False Nothing
                                      when hasNTail $
                                        rangeM fullNJr nJr $ \jrIdx -> do
                                          let jr = jrIdx * nrE
                                              curNr = minI nrE (curNc - jr)
                                              bPanelPtr = ptrIndex packB (jrIdx * nrE * curKc)
                                          rangeM 0 nChunkIr $ \locIr -> do
                                            let iRow = (cIrLo + locIr) * mrE
                                                curMr = minI mrE (mE - iRow)
                                                aPanelPtr = ptrIndex packAAllBuf (locIr * mrE * curKc)
                                                cPtr = ptrIndex cWorkBuf (cBatchOff + iRow * cStrideOutE0 + (j0 + jr))
                                            blisSimdMicroKernelCore (Proxy @sr) (Proxy @v) mr nVecs unrollK prefDist curKc curMr curNr aPanelPtr bPanelPtr cPtr cStrideOutE0 accFlag False Nothing
                              if nKcTiles == 1
                                then runJc False
                                else ifThenElseM_ (pcIdx `eq` 0) (runJc False) (runJc True)
                        else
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
                                    LocalArgs ew envTs ->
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
                                  packBWorker wEnv wR wPackB wBBatch wP0 wJ0 wCurKc wCurNc npLo npHi =
                                    let readBW kI nI =
                                          let off =
                                                wBBatch
                                                  + linearizeComposite verts (bsK meta) rhsStrides kI
                                                  + linearizeComposite verts (bsN meta) rhsStrides nI
                                           in readBLISInput inBEff wEnv wR off
                                     in packBPanelRangeSIMD
                                          (Proxy @v)
                                          nVecs
                                          (semiringZero (Proxy @sr) (Proxy @a))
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
                              -- 1. Pack shared packB (skipped when aliasPackB; parallelized when >= 512 KB)
                              when (not aliasPackB) $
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
                                                            (LACons curKc (LACons curNc bEnvArgs))
                                                        )
                                                    )
                                                )
                                            )
                                    bdsRunRangeSIMD disp0 "tensor_blis_packb" 0 nJr packGrain pArgs $
                                      \_ npLo npHi (LACons wR (LACons wPB (LACons wBB (LACons wP0 (LACons wJ0 (LACons wKC (LACons wNC wEnv))))))) ->
                                        withBLISWorkerCaps $ packBWorker wEnv wR wPB wBB wP0 wJ0 wKC wNC npLo npHi
                                  else
                                    if parInner
                                      then bdLeadOnly (bdsBase disp0) (packBWorker bEnvArgs rP packB bBatchOff p0 j0 curKc curNc 0 nJr)
                                      else packBWorker bEnvArgs rP packB bBatchOff p0 j0 curKc curNc 0 nJr

                              -- 2. Macro-kernel over M micro-panels [irLo .. irHi) using pre-allocated
                              -- worker-private L2 packA slice (ZERO malloc/free inside JC/PC!)
                              let runMacroSliceM ::
                                    forall mw ew.
                                    ( CmdParSIMDWorker mw ew,
                                      ExpSemiringSIMD sr ew v a,
                                      Num (ew a),
                                      JanusTyped ew (SIMDVector ew v a),
                                      ExpSIMDVec ew v a,
                                      ExpSIMDArith ew v a,
                                      ExpSIMDFloat ew v a,
                                      CmdSIMDMem mw ew v a
                                    ) =>
                                    Bool ->
                                    Bool ->
                                    LocalArgs ew envTs ->
                                    ew (Ptr a) ->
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
                                  runMacroSliceM accFlag drainEpi wEnv wL wPackA wPackB wCWork wO wABatch wCBatch wP0 wJ0 wCurKc wCurNc wNJr irLo irHi =
                                    withJanusType @a @ew $
                                      withJanusType @Int64 @ew $ do
                                        let mEW = fromIntegral mDim :: ew Int64
                                            mrEW = fromIntegral mr :: ew Int64
                                            nrEW = fromIntegral nr :: ew Int64
                                            cStrideOutEW = fromIntegral cStrideM :: ew Int64
                                            cWorkStrideEW = if isEpilogueC && nKcTiles > 1 then fromIntegral nc else cStrideOutEW
                                            mcPEW = fromIntegral mcPanels :: ew Int64
                                            minW x y = ifThenElse (x `lt` y) x y
                                            nTotalIr = irHi - irLo
                                            nMcChunks = (nTotalIr + mcPEW - 1) `quotient` mcPEW
                                            readAW mI kI =
                                              let off =
                                                    wABatch
                                                      + linearizeComposite verts (bsM meta) lhsStrides mI
                                                      + linearizeComposite verts (bsK meta) lhsStrides kI
                                               in readBLISInput inAEff wEnv wL off
                                            mkCWorkPtr iRow jr =
                                              if isEpilogueC && nKcTiles > 1
                                                then ptrIndex wCWork (iRow * cWorkStrideEW + jr)
                                                else ptrIndex wCWork (wCBatch + iRow * cWorkStrideEW + (wJ0 + jr))
                                            mkEpiCb iRow jr =
                                              if drainEpi
                                                then Just (\r c val -> writeBLISOutput outCEff wEnv wO val (wCBatch + (iRow + r) * cStrideOutEW + (wJ0 + jr + c)))
                                                else Nothing
                                        rangeM 0 nMcChunks $ \icChunk -> do
                                          let cIrLo = irLo + icChunk * mcPEW
                                              cIrHi = minW irHi (cIrLo + mcPEW)
                                              nChunkIr = cIrHi - cIrLo
                                          packAPanelRange
                                            mr
                                            (semiringZero (Proxy @sr) (Proxy @a))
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
                                          when (nDim >= nr) $
                                            rangeM 0 fullNJr $ \jrIdx -> do
                                              let jr = jrIdx * nrEW
                                                  bPanelPtr = ptrIndex wPackB (jrIdx * nrEW * wCurKc)
                                              when hasFullTiles $
                                                rangeM 0 fullChunkIr $ \locIr -> do
                                                  let irIdx = cIrLo + locIr
                                                      iRow = irIdx * mrEW
                                                      aPanelPtr = ptrIndex wPackA (locIr * mrEW * wCurKc)
                                                      cPtr = mkCWorkPtr iRow jr
                                                  blisSimdMicroKernelCore
                                                    (Proxy @sr)
                                                    (Proxy @v)
                                                    mr
                                                    nVecs
                                                    unrollK
                                                    prefDist
                                                    wCurKc
                                                    mrEW
                                                    nrEW
                                                    aPanelPtr
                                                    bPanelPtr
                                                    cPtr
                                                    cWorkStrideEW
                                                    accFlag
                                                    True
                                                    (mkEpiCb iRow jr)
                                              -- M-boundary tail for full N columns
                                              when hasMTail $
                                                rangeM fullChunkIr nChunkIr $ \locIr -> do
                                                  let irIdx = cIrLo + locIr
                                                      iRow = irIdx * mrEW
                                                      curMr = minW mrEW (mEW - iRow)
                                                      aPanelPtr = ptrIndex wPackA (locIr * mrEW * wCurKc)
                                                      cPtr = mkCWorkPtr iRow jr
                                                  blisSimdMicroKernelCore
                                                    (Proxy @sr)
                                                    (Proxy @v)
                                                    mr
                                                    nVecs
                                                    unrollK
                                                    prefDist
                                                    wCurKc
                                                    curMr
                                                    nrEW
                                                    aPanelPtr
                                                    bPanelPtr
                                                    cPtr
                                                    cWorkStrideEW
                                                    accFlag
                                                    False
                                                    (mkEpiCb iRow jr)
                                          -- N-boundary tail across all M panels
                                          when hasNTail $
                                            rangeM fullNJr wNJr $ \jrIdx -> do
                                              let jr = jrIdx * nrEW
                                                  curNr = minW nrEW (wCurNc - jr)
                                                  bPanelPtr = ptrIndex wPackB (jrIdx * nrEW * wCurKc)
                                              rangeM 0 nChunkIr $ \locIr -> do
                                                let irIdx = cIrLo + locIr
                                                    iRow = irIdx * mrEW
                                                    curMr = minW mrEW (mEW - iRow)
                                                    aPanelPtr = ptrIndex wPackA (locIr * mrEW * wCurKc)
                                                    cPtr = mkCWorkPtr iRow jr
                                                blisSimdMicroKernelCore
                                                  (Proxy @sr)
                                                  (Proxy @v)
                                                  mr
                                                  nVecs
                                                  unrollK
                                                  prefDist
                                                  wCurKc
                                                  curMr
                                                  curNr
                                                  aPanelPtr
                                                  bPanelPtr
                                                  cPtr
                                                  cWorkStrideEW
                                                  accFlag
                                                  False
                                                  (mkEpiCb iRow jr)

                                  -- Skinny-M macro-kernel parallelized over N micro-panels [jrLo .. jrHi)
                                  runMacroSliceN ::
                                    forall mw ew.
                                    ( CmdParSIMDWorker mw ew,
                                      ExpSemiringSIMD sr ew v a,
                                      Num (ew a),
                                      JanusTyped ew (SIMDVector ew v a),
                                      ExpSIMDVec ew v a,
                                      ExpSIMDArith ew v a,
                                      ExpSIMDFloat ew v a,
                                      CmdSIMDMem mw ew v a
                                    ) =>
                                    Bool ->
                                    Bool ->
                                    LocalArgs ew envTs ->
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
                                    mw ()
                                  runMacroSliceN accFlag drainEpi wEnv wPackA wPackB wCWork wO wCBatch wJ0 wCurKc wCurNc jrLo jrHi =
                                    withJanusType @a @ew $
                                      withJanusType @Int64 @ew $ do
                                        let mEW = fromIntegral mDim :: ew Int64
                                            mrEW = fromIntegral mr :: ew Int64
                                            nrEW = fromIntegral nr :: ew Int64
                                            cStrideOutEW = fromIntegral cStrideM :: ew Int64
                                            cWorkStrideEW = if isEpilogueC && nKcTiles > 1 then fromIntegral nc else cStrideOutEW
                                            minW x y = ifThenElse (x `lt` y) x y
                                            fullNJr = wCurNc `quotient` nrEW
                                            fullJrHi = minW jrHi fullNJr
                                            fullIrCnt = minW (fromIntegral nIrTotal) (mEW `quotient` mrEW)
                                            mkCWorkPtr iRow jr =
                                              if isEpilogueC && nKcTiles > 1
                                                then ptrIndex wCWork (iRow * cWorkStrideEW + jr)
                                                else ptrIndex wCWork (wCBatch + iRow * cWorkStrideEW + (wJ0 + jr))
                                            mkEpiCb iRow jr =
                                              if drainEpi
                                                then Just (\r c val -> writeBLISOutput outCEff wEnv wO val (wCBatch + (iRow + r) * cStrideOutEW + (wJ0 + jr + c)))
                                                else Nothing
                                        when (nDim >= nr) $
                                          rangeM jrLo fullJrHi $ \jrIdx -> do
                                            let jr = jrIdx * nrEW
                                                bPanelPtr = ptrIndex wPackB (jrIdx * nrEW * wCurKc)
                                            when hasFullTiles $
                                              rangeM 0 fullIrCnt $ \irIdx -> do
                                                let iRow = irIdx * mrEW
                                                    aPanelPtr = ptrIndex wPackA (irIdx * mrEW * wCurKc)
                                                    cPtr = mkCWorkPtr iRow jr
                                                blisSimdMicroKernelCore
                                                  (Proxy @sr)
                                                  (Proxy @v)
                                                  mr
                                                  nVecs
                                                  unrollK
                                                  prefDist
                                                  wCurKc
                                                  mrEW
                                                  nrEW
                                                  aPanelPtr
                                                  bPanelPtr
                                                  cPtr
                                                  cWorkStrideEW
                                                  accFlag
                                                  True
                                                  (mkEpiCb iRow jr)
                                            when hasMTail $
                                              rangeM fullIrCnt (fromIntegral nIrTotal) $ \irIdx -> do
                                                let iRow = irIdx * mrEW
                                                    curMr = minW mrEW (mEW - iRow)
                                                    aPanelPtr = ptrIndex wPackA (irIdx * mrEW * wCurKc)
                                                    cPtr = mkCWorkPtr iRow jr
                                                blisSimdMicroKernelCore
                                                  (Proxy @sr)
                                                  (Proxy @v)
                                                  mr
                                                  nVecs
                                                  unrollK
                                                  prefDist
                                                  wCurKc
                                                  curMr
                                                  nrEW
                                                  aPanelPtr
                                                  bPanelPtr
                                                  cPtr
                                                  cWorkStrideEW
                                                  accFlag
                                                  False
                                                  (mkEpiCb iRow jr)
                                        when hasNTail $ do
                                          let tailJrLo = ifThenElse (jrLo `gt` fullJrHi) jrLo fullJrHi
                                          rangeM tailJrLo jrHi $ \jrIdx -> do
                                            let jr = jrIdx * nrEW
                                                curNr = minW nrEW (wCurNc - jr)
                                                bPanelPtr = ptrIndex wPackB (jrIdx * nrEW * wCurKc)
                                            rangeM 0 (fromIntegral nIrTotal) $ \irIdx -> do
                                              let iRow = irIdx * mrEW
                                                  curMr = minW mrEW (mEW - iRow)
                                                  aPanelPtr = ptrIndex wPackA (irIdx * mrEW * wCurKc)
                                                  cPtr = mkCWorkPtr iRow jr
                                              blisSimdMicroKernelCore
                                                (Proxy @sr)
                                                (Proxy @v)
                                                mr
                                                nVecs
                                                unrollK
                                                prefDist
                                                wCurKc
                                                curMr
                                                curNr
                                                aPanelPtr
                                                bPanelPtr
                                                cPtr
                                                cWorkStrideEW
                                                accFlag
                                                False
                                                (mkEpiCb iRow jr)

                                  dispatchMacro :: Bool -> Bool -> m0 ()
                                  dispatchMacro accFlag drainEpi =
                                    if parInner && nIrTotal >= numCores
                                      then do
                                        let mGrainMin = max 1 ((nIrTotal + nPackASlots - 1) `div` nPackASlots)
                                            mGrainMax = max mGrainMin ((nIrTotal + numCores - 1) `div` numCores)
                                            mGrainI =
                                              if schedGrain > 0
                                                then
                                                  if bdIsCoopGrid (bdsBase disp0)
                                                    then max mGrainMin (min mGrainMax schedGrain)
                                                    else min mGrainMax (max 1 schedGrain)
                                                else mGrainMin
                                            mGrain = fromIntegral mGrainI :: e0 Int64
                                            mArgs =
                                              LACons lP
                                                ( LACons packAAllBuf
                                                    ( LACons packB
                                                        ( LACons cWorkBuf
                                                            ( LACons oP
                                                                ( LACons aBatchOff
                                                                    ( LACons cBatchOff
                                                                        ( LACons p0
                                                                            ( LACons j0
                                                                                (LACons curKc (LACons curNc (LACons nJr bEnvArgs)))
                                                                            )
                                                                        )
                                                                    )
                                                                )
                                                            )
                                                        )
                                                    )
                                                )
                                        bdsRunRangeSIMD disp0 "tensor_blis_m" 0 (fromIntegral nIrTotal) mGrain mArgs $
                                          \wid irLo irHi (LACons wL (LACons wPABuf (LACons wPB (LACons wCW (LACons wO (LACons wAB (LACons wCB (LACons wP0 (LACons wJ0 (LACons wKC (LACons wNC (LACons wNJr wEnv)))))))))))) ->
                                            let wid64 = toIntegral wid `remainder` fromIntegral nPackASlots
                                                wPackA = ptrIndex wPABuf (wid64 * fromIntegral packAPerCoreElems)
                                             in withBLISWorkerCaps $ runMacroSliceM accFlag drainEpi wEnv wL wPackA wPB wCW wO wAB wCB wP0 wJ0 wKC wNC wNJr irLo irHi
                                      else
                                        if parInner && nIrTotal < numCores
                                          then do
                                            let readA0 mI kI =
                                                  let off =
                                                        aBatchOff
                                                          + linearizeComposite verts (bsM meta) lhsStrides mI
                                                          + linearizeComposite verts (bsK meta) lhsStrides kI
                                                   in readBLISInput inAEff bEnvArgs lP off
                                            bdLeadOnly (bdsBase disp0) $
                                              packAPanelRange mr (semiringZero (Proxy @sr) (Proxy @a)) aContigK aStrideM aBatchOff lP mE curKc p0 0 (fromIntegral nIrTotal) readA0 packAAllBuf
                                            let nGrainDef =
                                                  let g = (nJr + numCoresE - 1) `quotient` numCoresE
                                                   in ifThenElse (g `lt` 1) 1 g
                                                nGrain =
                                                  if schedGrain > 0
                                                    then
                                                      let sg = fromIntegral schedGrain
                                                       in ifThenElse (sg `lt` nGrainDef) sg nGrainDef
                                                    else nGrainDef
                                                nArgs =
                                                  LACons packAAllBuf
                                                    ( LACons packB
                                                        ( LACons cWorkBuf
                                                            ( LACons oP
                                                                ( LACons cBatchOff
                                                                    (LACons j0 (LACons curKc (LACons curNc bEnvArgs)))
                                                                )
                                                            )
                                                        )
                                                    )
                                            bdsRunRangeSIMD disp0 "tensor_blis_n" 0 nJr nGrain nArgs $
                                              \_ jrLo jrHi (LACons wPA (LACons wPB (LACons wCW (LACons wO (LACons wCB (LACons wJ0 (LACons wKC (LACons wNC wEnv)))))))) ->
                                                withBLISWorkerCaps $ runMacroSliceN accFlag drainEpi wEnv wPA wPB wCW wO wCB wJ0 wKC wNC jrLo jrHi
                                          else
                                            if parInner
                                              then bdLeadOnly (bdsBase disp0) (runMacroSliceM accFlag drainEpi bEnvArgs lP packAAllBuf packB cWorkBuf oP aBatchOff cBatchOff p0 j0 curKc curNc nJr 0 (fromIntegral nIrTotal))
                                              else runMacroSliceM accFlag drainEpi bEnvArgs lP packAAllBuf packB cWorkBuf oP aBatchOff cBatchOff p0 j0 curKc curNc nJr 0 (fromIntegral nIrTotal)

                              if nKcTiles == 1
                                then dispatchMacro False isEpilogueC
                                else
                                  if not isEpilogueC
                                    then
                                      ifThenElseM_
                                        (pcIdx `eq` 0)
                                        (dispatchMacro False False)
                                        (dispatchMacro True False)
                                    else
                                      ifThenElseM_
                                        (pcIdx `eq` 0)
                                        (dispatchMacro False False)
                                        ( ifThenElseM_
                                            (pcIdx `eq` fromIntegral (nKcTiles - 1))
                                            (dispatchMacro True True)
                                            (dispatchMacro True False)
                                        )

      -- Fallback for non-contiguous multi-axis N output C, packed triangular outputs,
      -- OR large fused BLISOutputEpilogue (stages each MC x NC tile in L2-hot cStage
      -- across all PC strips, skipping off-triangle tiles when LayoutPackedTriangular
      -- and honoring Morton-Z / Hilbert tile traversal when requested).
      let runNonContigBatch ::
            forall m0 e0.
            ( CmdParSIMDWorker m0 e0,
              ExpSemiringSIMD sr e0 v a,
              Num (e0 a),
              JanusTyped e0 (SIMDVector e0 v a),
              ExpSIMDVec e0 v a,
              ExpSIMDArith e0 v a,
              ExpSIMDFloat e0 v a,
              CmdSIMDMem m0 e0 v a
            ) =>
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runNonContigBatch wEnv lP rP oP jobLo jobHi =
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
                    nMcTiles = nMcTilesTotal
                    nMcE = fromIntegral nMcTiles :: e0 Int64
                    minI x y = ifThenElse (x `lt` y) x y
                    zeroPadE0 = semiringZero (Proxy @sr) (Proxy @a)
                    runOneMacroTile packA packB cStage bIdx icIdx jcIdx = do
                      let i0 = icIdx * mcE
                          curMc = minI mcE (mE - i0)
                          j0 = jcIdx * ncE
                          curNc = minI ncE (nE - j0)
                          tileActive = case mTriOut of
                            Nothing -> true
                            Just TriUpper -> i0 `lt` (j0 + curNc)
                            Just TriLower -> j0 `lt` (i0 + curMc)
                      whenM_ tileActive $ do
                        let aBatchOff = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                            bBatchOff = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                            cBatchOff = linearizeComposite verts (bsBatch meta) outStrides bIdx
                            readA mI kI =
                              readBLISInput inAEff wEnv lP (aBatchOff + linearizeComposite verts (bsM meta) lhsStrides mI + linearizeComposite verts (bsK meta) lhsStrides kI)
                            readB kI nI =
                              readBLISInput inBEff wEnv rP (bBatchOff + linearizeComposite verts (bsK meta) rhsStrides kI + linearizeComposite verts (bsN meta) rhsStrides nI)
                            nJr = (curNc + nrE - 1) `quotient` nrE
                            nIr = (curMc + mrE - 1) `quotient` mrE
                        rangeM 0 (fromIntegral nKcTiles) $ \pcIdx -> do
                          let p0 = pcIdx * kcE
                              curKc = minI kcE (kE - p0)
                          packAPanel mr zeroPadE0 curMc curKc i0 p0 readA packA
                          packBPanel nr zeroPadE0 curKc curNc p0 j0 readB packB
                          let emitMicro accFlag =
                                rangeM 0 nJr $ \jrIdx -> do
                                  let jr = jrIdx * nrE
                                      curNr = minI nrE (curNc - jr)
                                      bPanelPtr = ptrIndex packB (jrIdx * nrE * curKc)
                                  rangeM 0 nIr $ \irIdx -> do
                                    let ir = irIdx * mrE
                                        curMr = minI mrE (curMc - ir)
                                        aPanelPtr = ptrIndex packA (irIdx * mrE * curKc)
                                        microActive = case mTriOut of
                                          Nothing -> true
                                          Just TriUpper -> (i0 + ir) `lt` (j0 + jr + curNr)
                                          Just TriLower -> (j0 + jr) `lt` (i0 + ir + curMr)
                                    whenM_ microActive $
                                      blisSimdMicroKernelCore (Proxy @sr) (Proxy @v) mr nVecs unrollK prefDist curKc curMr curNr aPanelPtr bPanelPtr (ptrIndex cStage (ir * curNc + jr)) curNc accFlag False Nothing
                          if nKcTiles == 1
                            then emitMicro False
                            else ifThenElseM_ (pcIdx `eq` 0) (emitMicro False) (emitMicro True)
                        rangeM 0 curMc $ \r ->
                          rangeM 0 curNc $ \c -> do
                            let cellActive = case mTriOut of
                                  Nothing -> true
                                  Just TriUpper -> (i0 + r) `le` (j0 + c)
                                  Just TriLower -> (i0 + r) `ge` (j0 + c)
                            whenM_ cellActive $ do
                              val <- peekElemOff cStage (r * curNc + c)
                              let outOff =
                                    cBatchOff
                                      + linearizeComposite verts (bsM meta) outStrides (i0 + r)
                                      + linearizeComposite verts (bsN meta) outStrides (j0 + c)
                              writeBLISOutput outCEff wEnv oP val outOff
                withPanelBuffer @a (mcPad * kc) $ \packA ->
                  withPanelBuffer @a (kc * ncPad) $ \packB ->
                    withPanelBuffer @a (mc * nc) $ \cStage ->
                      if not doPar && nMcTiles >= 2 && nNcTiles >= 2 && (schedTileTrav == TravMortonZ || schedTileTrav == TravHilbert)
                        then do
                          let gridLay =
                                if schedTileTrav == TravMortonZ
                                  then LayoutMorton [0, 1] [] MortonCompact
                                  else LayoutHilbert [0, 1] [] HilbertSkillingPow2
                              gridDims = [nMcTiles, nNcTiles]
                              physTiles = layoutPhysicalSize gridDims gridLay
                          rangeM 0 (fromIntegral bDim) $ \bIdx ->
                            rangeM 0 (fromIntegral physTiles) $ \tOrd ->
                              case evalLayoutDecodeE gridDims gridLay tOrd of
                                [icIdx, jcIdx] ->
                                  whenM_ ((icIdx `lt` nMcE) `land` (jcIdx `lt` fromIntegral nNcTiles)) $
                                    runOneMacroTile packA packB cStage bIdx icIdx jcIdx
                                _ -> pure ()
                        else
                          rangeM jobLo jobHi $ \job -> do
                            let bIdx = job `quotient` nMcE
                                icIdx = job `remainder` nMcE
                            rangeM 0 (fromIntegral nNcTiles) $ \jcIdx ->
                              runOneMacroTile packA packB cStage bIdx icIdx jcIdx

      let dispatchNC ::
            forall m0 e0.
            (CmdParSIMDWorker m0 e0) =>
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          dispatchNC wEnv wL wR wO lo hi = withBLISWorkerCaps $ runNonContigBatch wEnv wL wR wO lo hi

      let runTinyDirectBatch ::
            forall m0 e0.
            (CmdParSIMDWorker m0 e0) =>
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            m0 ()
          runTinyDirectBatch wEnv lP rP oP bIdx =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let aBatchOff = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                    bBatchOff = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                    cBatchOff = linearizeComposite verts (bsBatch meta) outStrides bIdx
                    cStrideOutE0 = fromIntegral cStrideM :: e0 Int64
                rangeM 0 (fromIntegral mDim) $ \i ->
                  rangeM 0 (fromIntegral nDim) $ \j -> do
                    accRef <- newRef (semiringZero (Proxy @sr) (Proxy @a))
                    rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
                      va <- readBLISInput inAEff wEnv lP (aBatchOff + linearizeComposite verts (bsM meta) lhsStrides i + linearizeComposite verts (bsK meta) lhsStrides k)
                      vb <- readBLISInput inBEff wEnv rP (bBatchOff + linearizeComposite verts (bsK meta) rhsStrides k + linearizeComposite verts (bsN meta) rhsStrides j)
                      cur <- readRef accRef
                      writeRef accRef (semiringFMA (Proxy @sr) cur va vb)
                    val <- readRef accRef
                    pokeElemOff oP val (cBatchOff + i * cStrideOutE0 + j)

      if isTinyDirect
        then
          if doPar && (bDim >= numCores || schedPrefersBatchPar)
            then do
              let bGrainDef = max 1 ((bDim + numCores - 1) `div` numCores)
                  bGrain = fromIntegral (if schedGrain > 0 then min bGrainDef schedGrain else bGrainDef) :: e Int64
                  bArgs = LACons lhsPtr (LACons rhsPtr (LACons outPtr envArgs0))
              bdsRunRangeSIMDNoSync disp "tensor_blis_tiny_batch" 0 (fromIntegral bDim) bGrain bArgs $
                \_ bLo bHi (LACons wL (LACons wR (LACons wO wEnv))) ->
                  rangeM bLo bHi $ \bIdx ->
                    runTinyDirectBatch wEnv wL wR wO bIdx
            else
              bdLeadOnlyNoSync (bdsBase disp) $
                rangeM 0 (fromIntegral bDim) $ \bIdx ->
                  runTinyDirectBatch envArgs0 lhsPtr rhsPtr outPtr bIdx
        else
          if not useSharedL3
        then
          let totalJobs = bDim * nMcTilesTotal
           in if doPar && totalJobs >= 2
                then do
                  let grainDef = max 1 ((totalJobs + numCores - 1) `div` numCores)
                      grain = fromIntegral (if schedGrain > 0 then min grainDef schedGrain else grainDef) :: e Int64
                      args = LACons lhsPtr (LACons rhsPtr (LACons outPtr envArgs0))
                  bdsRunRangeSIMDNoSync disp "tensor_blis_nc" 0 (fromIntegral totalJobs) grain args $
                    \_ lo hi (LACons wL (LACons wR (LACons wO wEnv))) ->
                      dispatchNC wEnv wL wR wO lo hi
                else bdLeadOnlyNoSync (bdsBase disp) (dispatchNC envArgs0 lhsPtr rhsPtr outPtr 0 (fromIntegral totalJobs))
        else
          let canOutlineSerialBatch =
                blisInputIsContigPtr inAEff
                  && blisInputIsContigPtr inBEff
                  && blisOutputIsContigPtr outCEff
              serialBatchHelperName =
                let srName :: forall sr'. BLISSimdSR sr' -> String
                    srName = \case
                      BLISSRStd -> "std"
                      BLISSRTropMax -> "tmax"
                      BLISSRTropMin -> "tmin"
                      BLISSRMaxMin -> "maxmin"
                      BLISSRMinMax -> "minmax"
                    shName :: forall w b. BLISShape w b -> String
                    shName = \case
                      BLISFloat16 -> "f16"
                      BLISFloat8 -> "f8"
                      BLISFloat4 -> "f4"
                      BLISDouble8 -> "d8"
                      BLISDouble4 -> "d4"
                      BLISDouble2 -> "d2"
                    axisDesc vs =
                      [ ( IM.findWithDefault 1 v verts,
                          IM.findWithDefault 0 v lhsStrides,
                          IM.findWithDefault 0 v rhsStrides,
                          IM.findWithDefault 0 v outStrides
                        )
                        | v <- vs
                      ]
                    payload =
                      unwords
                        [ srName srTag,
                          shName shape,
                          show (bDim, mDim, nDim, kDim),
                          show (axisDesc (bsBatch meta), axisDesc (bsM meta), axisDesc (bsN meta), axisDesc (bsK meta)),
                          show (mr, nr, mc, nc, kc, unrollK, prefDist, aliasPackB, mTriOut)
                        ]
                    h16 = take 16 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack payload))))
                 in "blis_c_" <> srName srTag <> "_" <> shName shape <> "_" <> h16
              runSerialBatchOut ::
                forall m0 e0.
                (CmdParSIMDWorker m0 e0) =>
                LocalArgs e0 envTs ->
                e0 (Ptr a) ->
                e0 (Ptr a) ->
                e0 (Ptr a) ->
                e0 Int64 ->
                m0 ()
              runSerialBatchOut wEnv lP rP oP bIdx =
                if canOutlineSerialBatch
                  then
                    withJanusType @a @e0 $
                      withJanusType @Int64 @e0 $
                        emitLocalFunArgsM_
                          serialBatchHelperName
                          ( \_ (LACons fL (LACons fR (LACons fO (LACons fB LANil)))) ->
                              withBLISWorkerCaps $
                                case (inAEff, inBEff, outCEff) of
                                  (BLISInputPtr Nothing, BLISInputPtr Nothing, BLISOutputPtr Nothing) ->
                                    runSharedL3Batch (forkJoinBLISDispatchSIMD 1) False (error "unused envArgs for plain ptr BLIS") fL fR fO fB
                                  _ -> pure ()
                          )
                          (LACons lP (LACons rP (LACons oP (LACons bIdx LANil))))
                  else withBLISWorkerCaps $ runSharedL3Batch (forkJoinBLISDispatchSIMD 1) False wEnv lP rP oP bIdx
           in if doPar && (bDim >= numCores || schedPrefersBatchPar)
                then do
                  -- Batch parallelism: zero inter-core sync per K-tile!
                  let bGrainDef = max 1 ((bDim + numCores - 1) `div` numCores)
                      bGrain = fromIntegral (if schedGrain > 0 then min bGrainDef schedGrain else bGrainDef) :: e Int64
                      bArgs = LACons lhsPtr (LACons rhsPtr (LACons outPtr envArgs0))
                  bdsRunRangeSIMDNoSync disp "tensor_blis_batch" 0 (fromIntegral bDim) bGrain bArgs $
                    \_ bLo bHi (LACons wL (LACons wR (LACons wO wEnv))) ->
                      rangeM bLo bHi $ \bIdx ->
                        runSerialBatchOut wEnv wL wR wO bIdx
                else
                  if doPar
                    then
                      rangeM 0 (fromIntegral bDim) $ \bIdx ->
                        withBLISWorkerCaps $ runSharedL3Batch disp True envArgs0 lhsPtr rhsPtr outPtr bIdx
                    else
                      bdLeadOnlyNoSync (bdsBase disp) $
                        rangeM 0 (fromIntegral bDim) $ \bIdx ->
                          runSerialBatchOut envArgs0 lhsPtr rhsPtr outPtr bIdx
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
  lowerBLISContractGenericWithIO
    usePar
    parThresh
    mSched
    pSR
    verts
    meta
    LANil
    (BLISInputPtr mLayA)
    (BLISInputPtr mLayB)
    (BLISOutputPtr mLayC)
    lhsPtr
    rhsPtr
    outPtr

-- | Virtual-I\/O generic semiring contraction engine working on ANY
-- 'CmdParWorker' (including 'PortableC') and ANY 'TensorSemiring'. When either
-- operand is 'BLISInputVirtual' or output is 'BLISOutputEpilogue', packs each
-- active @(TM x TK)@ \/ @(TK x TN)@ tile into small L1-resident panel buffers
-- (evaluating each virtual element ONCE per tile instead of per output element)
-- and drains the converged @(TM x TN)@ tile straight into 'writeBLISOutput'
-- without materializing the full @A@, @B@, or @C@ tensors.
lowerBLISContractGenericWithIO ::
  forall sr a envTs m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  Bool ->
  Int ->
  Maybe CPUMicroSchedule ->
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerBLISContractGenericWithIO =
  lowerBLISContractGenericWithIODispatch (forkJoinBLISDispatch 16)

-- | Dispatch-parameterized variant of 'lowerBLISContractGenericWithIO'.
lowerBLISContractGenericWithIODispatch ::
  forall sr a envTs m e.
  (CmdParWorker m e, TensorSemiring sr a) =>
  BLISDispatch m e ->
  Bool ->
  Int ->
  Maybe CPUMicroSchedule ->
  Proxy sr ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerBLISContractGenericWithIODispatch disp usePar parThresh mSched pSR verts meta envArgs0 inA inB outC lhsPtr rhsPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let bDim = product [IM.findWithDefault 1 v verts | v <- bsBatch meta]
          mDim = product [IM.findWithDefault 1 v verts | v <- bsM meta]
          nDim = product [IM.findWithDefault 1 v verts | v <- bsN meta]
          kDim = product [IM.findWithDefault 1 v verts | v <- bsK meta]
          lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
          rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
          outStrides = computeAxisStrides verts (bsOutLabels meta)
          tileM = max 1 (min mDim 32)
          tileN = max 1 (min nDim 32)
          tileK = max 1 (min kDim 64)
          unrollK = case mSched >>= lookup 3 . cmsUnroll of
            Just u -> max 1 (min 4 u)
            Nothing -> 4
          nMTiles = (mDim + tileM - 1) `div` tileM
          nNTiles = (nDim + tileN - 1) `div` tileN
          nKTiles = (kDim + tileK - 1) `div` tileK
          totalJobs = bDim * nMTiles
          doPar = usePar && bDim * mDim * nDim >= max 256 parThresh && totalJobs >= 2
          isVirtualA = case inA of BLISInputVirtual _ -> True; _ -> False
          isVirtualB = case inB of BLISInputVirtual _ -> True; _ -> False
          isEpilogueC = case outC of BLISOutputEpilogue _ -> True; _ -> False
          useTilePack = isVirtualA || isVirtualB || isEpilogueC

          runJobs ::
            forall m0 e0.
            (CmdParWorker m0 e0) =>
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runJobs wEnv lP rP oP jobLo jobHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let mE = fromIntegral mDim :: e0 Int64
                    nE = fromIntegral nDim :: e0 Int64
                    kE = fromIntegral kDim :: e0 Int64
                    tME = fromIntegral tileM :: e0 Int64
                    tNE = fromIntegral tileN :: e0 Int64
                    tKE = fromIntegral tileK :: e0 Int64
                    nME = fromIntegral nMTiles :: e0 Int64
                    minI x y = ifThenElse (x `lt` y) x y
                    kHint = LoopHint {lhUnroll = if unrollK > 1 then Just unrollK else Nothing, lhIvdep = True, lhStep = 1}
                    zeroV = semiringZero pSR (Proxy @a)
                if mDim == 1 && nDim == 1
                  then
                    -- Dot-product fast path (M=1, N=1): zero reuse of A or B, so evaluate
                    -- inputs directly into a scalar accumulator with zero panel buffers.
                    rangeM jobLo jobHi $ \bIdx -> do
                      let aBatch = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                          bBatch = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                          cBatch = linearizeComposite verts (bsBatch meta) outStrides bIdx
                      accRef <- newRef zeroV
                      rangeHintM kHint 0 kE $ \k -> do
                        va <- readBLISInput inA wEnv lP (aBatch + linearizeComposite verts (bsK meta) lhsStrides k)
                        vb <- readBLISInput inB wEnv rP (bBatch + linearizeComposite verts (bsK meta) rhsStrides k)
                        cur <- readRef accRef
                        writeRef accRef (semiringFMA pSR cur va vb)
                      fin <- readRef accRef
                      writeBLISOutput outC wEnv oP fin cBatch
                  else
                    if nMTiles == 1 && nNTiles == 1 && nKTiles == 1 && not isVirtualA && not isVirtualB
                      then
                        -- Direct register-accumulated small-GEMM fast path (zero stack panels,
                        -- zero zero-fill pass, zero C reload; supports BLISOutputEpilogue too!).
                        rangeM jobLo jobHi $ \bIdx -> do
                          let aBatch = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                              bBatch = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                              cBatch = linearizeComposite verts (bsBatch meta) outStrides bIdx
                          rangeM 0 mE $ \mIdx -> do
                            let aBase = aBatch + linearizeComposite verts (bsM meta) lhsStrides mIdx
                                cBase = cBatch + linearizeComposite verts (bsM meta) outStrides mIdx
                            rangeM 0 nE $ \j -> do
                              let bNBase = bBatch + linearizeComposite verts (bsN meta) rhsStrides j
                                  cOff = cBase + linearizeComposite verts (bsN meta) outStrides j
                              accRef <- newRef zeroV
                              rangeHintM kHint 0 kE $ \k -> do
                                va <- readBLISInput inA wEnv lP (aBase + linearizeComposite verts (bsK meta) lhsStrides k)
                                vb <- readBLISInput inB wEnv rP (bNBase + linearizeComposite verts (bsK meta) rhsStrides k)
                                cur <- readRef accRef
                                writeRef accRef (semiringFMA pSR cur va vb)
                              fin <- readRef accRef
                              writeBLISOutput outC wEnv oP fin cOff
                    else
                    if useTilePack
                  then
                    -- On the main OS thread (not doPar), allow up to 16 KiB stack panels to
                    -- avoid per-iteration heap acquire/release inside iterative training loops.
                    let panelStackLim = if doPar || bdIsCoopGrid disp then 4096 else 16384
                     in withPanelBufferWithLimit @a panelStackLim (tileM * tileK) $ \pA ->
                          withPanelBufferWithLimit @a panelStackLim (tileK * tileN) $ \pB ->
                            if nKTiles == 1
                              then
                                rangeM jobLo jobHi $ \job -> do
                                  let bIdx = job `quotient` nME
                                      mTile = job `remainder` nME
                                      i0 = mTile * tME
                                      curM = minI tME (mE - i0)
                                      aBatch = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                                      bBatch = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                                      cBatch = linearizeComposite verts (bsBatch meta) outStrides bIdx
                                  -- Pack A[i0..i0+curM, 0..kDim] once into L1 pA (unit-stride in k)
                                  rangeM 0 curM $ \r -> do
                                    let aRow = aBatch + linearizeComposite verts (bsM meta) lhsStrides (i0 + r)
                                    rangeM 0 kE $ \k -> do
                                      va <- readBLISInput inA wEnv lP (aRow + linearizeComposite verts (bsK meta) lhsStrides k)
                                      pokeElemOff pA va (r * kE + k)
                                  rangeM 0 (fromIntegral nNTiles) $ \jn -> do
                                    let j0 = jn * tNE
                                        curN = minI tNE (nE - j0)
                                    -- Pack B transposed [curN, kDim] into L1 pB so inner k-loop is unit-stride in BOTH pA and pB!
                                    rangeM 0 kE $ \k -> do
                                      let bRow = bBatch + linearizeComposite verts (bsK meta) rhsStrides k
                                      rangeM 0 curN $ \c -> do
                                        vb <- readBLISInput inB wEnv rP (bRow + linearizeComposite verts (bsN meta) rhsStrides (j0 + c))
                                        pokeElemOff pB vb (c * kE + k)
                                    -- Accumulate directly from unit-stride L1 pA & pB and write straight to outC (zero cBuf!)
                                    rangeM 0 curM $ \r -> do
                                      let cRow = cBatch + linearizeComposite verts (bsM meta) outStrides (i0 + r)
                                      rangeM 0 curN $ \c -> do
                                        accRef <- newRef zeroV
                                        rangeHintM kHint 0 kE $ \k -> do
                                          va <- peekElemOff pA (r * kE + k)
                                          vb <- peekElemOff pB (c * kE + k)
                                          cur <- readRef accRef
                                          writeRef accRef (semiringFMA pSR cur va vb)
                                        fin <- readRef accRef
                                        writeBLISOutput outC wEnv oP fin (cRow + linearizeComposite verts (bsN meta) outStrides (j0 + c))
                              else
                                withPanelBufferWithLimit @a panelStackLim (tileM * tileN) $ \cBuf ->
                                  rangeM jobLo jobHi $ \job -> do
                                    let bIdx = job `quotient` nME
                                        mTile = job `remainder` nME
                                        i0 = mTile * tME
                                        curM = minI tME (mE - i0)
                                        aBatch = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                                        bBatch = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                                        cBatch = linearizeComposite verts (bsBatch meta) outStrides bIdx
                                    rangeM 0 (fromIntegral nNTiles) $ \jn -> do
                                      let j0 = jn * tNE
                                          curN = minI tNE (nE - j0)
                                      rangeM 0 (curM * curN) $ \idx ->
                                        pokeElemOff cBuf zeroV idx
                                      rangeM 0 (fromIntegral nKTiles) $ \pk -> do
                                        let p0 = pk * tKE
                                            curK = minI tKE (kE - p0)
                                        -- Pack A[i0..i0+curM, p0..p0+curK] once into L1 pA
                                        rangeM 0 curM $ \r -> do
                                          let aRow = aBatch + linearizeComposite verts (bsM meta) lhsStrides (i0 + r)
                                          rangeM 0 curK $ \k -> do
                                            va <- readBLISInput inA wEnv lP (aRow + linearizeComposite verts (bsK meta) lhsStrides (p0 + k))
                                            pokeElemOff pA va (r * curK + k)
                                        -- Pack B transposed [curN, curK] into L1 pB for unit-stride inner k-loop!
                                        rangeM 0 curK $ \k -> do
                                          let bRow = bBatch + linearizeComposite verts (bsK meta) rhsStrides (p0 + k)
                                          rangeM 0 curN $ \c -> do
                                            vb <- readBLISInput inB wEnv rP (bRow + linearizeComposite verts (bsN meta) rhsStrides (j0 + c))
                                            pokeElemOff pB vb (c * curK + k)
                                        -- Accumulate from unit-stride L1-resident pA & pB into L1-resident cBuf
                                        rangeM 0 curM $ \r ->
                                          rangeM 0 curN $ \c -> do
                                            accRef <- newRef =<< peekElemOff cBuf (r * curN + c)
                                            rangeHintM kHint 0 curK $ \k -> do
                                              va <- peekElemOff pA (r * curK + k)
                                              vb <- peekElemOff pB (c * curK + k)
                                              cur <- readRef accRef
                                              writeRef accRef (semiringFMA pSR cur va vb)
                                            fin <- readRef accRef
                                            pokeElemOff cBuf fin (r * curN + c)
                                      -- Drain final tile directly into outC / fused epilogue!
                                      rangeM 0 curM $ \r -> do
                                        let cRow = cBatch + linearizeComposite verts (bsM meta) outStrides (i0 + r)
                                        rangeM 0 curN $ \c -> do
                                          val <- peekElemOff cBuf (r * curN + c)
                                          writeBLISOutput outC wEnv oP val (cRow + linearizeComposite verts (bsN meta) outStrides (j0 + c))
                  else
                    -- Cache-friendly outer-product (i -> jTile -> k -> jj) loop with a
                    -- contiguous L1 accumulator cTile[0..tileN-1]: keeps B[k, j0+jj] and
                    -- cTile[jj] unit-stride so GCC auto-vectorizes Int64 and custom semirings!
                    let jTileN = max 1 (min nDim 64)
                        nJTiles = (nDim + jTileN - 1) `div` jTileN
                        jTileNE = fromIntegral jTileN :: e0 Int64
                        jHint = LoopHint {lhUnroll = Nothing, lhIvdep = True, lhStep = 1}
                     in withPanelBufferWithLimit @a 4096 jTileN $ \cTile ->
                          rangeM jobLo jobHi $ \job -> do
                            let bIdx = job `quotient` nME
                                mTile = job `remainder` nME
                                i0 = mTile * tME
                                iHi = minI mE (i0 + tME)
                                aBatch = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                                bBatch = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                                cBatch = linearizeComposite verts (bsBatch meta) outStrides bIdx
                            rangeM i0 iHi $ \mIdx -> do
                              let aBase = aBatch + linearizeComposite verts (bsM meta) lhsStrides mIdx
                                  cBase = cBatch + linearizeComposite verts (bsM meta) outStrides mIdx
                              rangeM 0 (fromIntegral nJTiles) $ \jn -> do
                                let j0 = jn * jTileNE
                                    curN = minI jTileNE (nE - j0)
                                rangeHintM jHint 0 curN $ \jj ->
                                  pokeElemOff cTile zeroV jj
                                rangeM 0 kE $ \k -> do
                                  va <- readBLISInput inA wEnv lP (aBase + linearizeComposite verts (bsK meta) lhsStrides k)
                                  let bKBase = bBatch + linearizeComposite verts (bsK meta) rhsStrides k
                                  rangeHintM jHint 0 curN $ \jj -> do
                                    vb <- readBLISInput inB wEnv rP (bKBase + linearizeComposite verts (bsN meta) rhsStrides (j0 + jj))
                                    cur <- peekElemOff cTile jj
                                    pokeElemOff cTile (semiringFMA pSR cur va vb) jj
                                rangeM 0 curN $ \jj -> do
                                  fin <- peekElemOff cTile jj
                                  writeBLISOutput outC wEnv oP fin (cBase + linearizeComposite verts (bsN meta) outStrides (j0 + jj))

      -- Bit-packed 64-bit word parallel fast path for BooleanSR Bool contractions:
      -- packs B into (K x ceil(N/64)) Word64 bitsets so each true A[i,k] ORs 64 columns
      -- per cycle (and auto-vectorizes across words with AVX-512 vporq).
      case (eqT @sr @BooleanSR, eqT @a @Bool) of
        (Just Refl, Just Refl)
          | bDim * mDim * nDim * kDim >= 4096 && mDim >= 1 && nDim >= 1 && kDim >= 1 && kDim * ((nDim + 63) `div` 64) <= 1024 * 1024 ->
              withJanusType @Word64 @e $ do
                let nWords = (nDim + 63) `div` 64
                    nWordsE = fromIntegral nWords :: e Int64
                    nE = fromIntegral nDim :: e Int64
                    mE = fromIntegral mDim :: e Int64
                    kE = fromIntegral kDim :: e Int64
                    panelStackLim = if doPar || bdIsCoopGrid disp then 4096 else 16384
                    packRows ::
                      forall m0 e0.
                      (CmdParWorker m0 e0) =>
                      LocalArgs e0 envTs ->
                      e0 (Ptr a) ->
                      e0 (Ptr Word64) ->
                      e0 Int64 ->
                      e0 Int64 ->
                      e0 Int64 ->
                      m0 ()
                    packRows wEnv rP bPack bIdx kLo kHi =
                      withJanusType @Bool @e0 $
                        withJanusType @Word64 @e0 $
                          withJanusType @Int64 @e0 $ do
                            let bBatch = linearizeComposite verts (bsBatch meta) rhsStrides bIdx
                                nW0 = fromIntegral nWords :: e0 Int64
                                nE0 = fromIntegral nDim :: e0 Int64
                                minI0 x y = ifThenElse (x `lt` y) x y
                            rangeM kLo kHi $ \k -> do
                              let bKBase = bBatch + linearizeComposite verts (bsK meta) rhsStrides k
                              rangeM 0 nW0 $ \w -> do
                                let jStart = w * 64
                                    nBits = minI0 64 (nE0 - jStart)
                                wordRef <- newRef (0 :: e0 Word64)
                                rangeM 0 nBits $ \bit -> do
                                  vb <- readBLISInput inB wEnv rP (bKBase + linearizeComposite verts (bsN meta) rhsStrides (jStart + bit))
                                  whenM_ vb $ do
                                    cur <- readRef wordRef
                                    writeRef wordRef (cur `ior` ((1 :: e0 Word64) `lshift` toIntegral bit))
                                finW <- readRef wordRef
                                pokeElemOff bPack finW (k * nW0 + w)
                    computeRows ::
                      forall m0 e0.
                      (CmdParWorker m0 e0) =>
                      LocalArgs e0 envTs ->
                      e0 (Ptr a) ->
                      e0 (Ptr Word64) ->
                      e0 (Ptr a) ->
                      e0 Int64 ->
                      e0 Int64 ->
                      e0 Int64 ->
                      m0 ()
                    computeRows wEnv lP bPack oP bIdx mLo mHi =
                      withJanusType @Bool @e0 $
                        withJanusType @Word64 @e0 $
                          withJanusType @Int64 @e0 $ do
                            let aBatch = linearizeComposite verts (bsBatch meta) lhsStrides bIdx
                                cBatch = linearizeComposite verts (bsBatch meta) outStrides bIdx
                                nW0 = fromIntegral nWords :: e0 Int64
                                nE0 = fromIntegral nDim :: e0 Int64
                                kE0 = fromIntegral kDim :: e0 Int64
                                minI0 x y = ifThenElse (x `lt` y) x y
                                ivdepHint = LoopHint {lhUnroll = Nothing, lhIvdep = True, lhStep = 1}
                            withPanelBufferWithLimit @Word64 4096 nWords $ \cBits ->
                              rangeM mLo mHi $ \mIdx -> do
                                let aBase = aBatch + linearizeComposite verts (bsM meta) lhsStrides mIdx
                                    cBase = cBatch + linearizeComposite verts (bsM meta) outStrides mIdx
                                rangeHintM ivdepHint 0 nW0 $ \w ->
                                  pokeElemOff cBits (0 :: e0 Word64) w
                                rangeM 0 kE0 $ \k -> do
                                  va <- readBLISInput inA wEnv lP (aBase + linearizeComposite verts (bsK meta) lhsStrides k)
                                  whenM_ va $ do
                                    let bOff = k * nW0
                                    rangeHintM ivdepHint 0 nW0 $ \w -> do
                                      cur <- peekElemOff cBits w
                                      bw <- peekElemOff bPack (bOff + w)
                                      pokeElemOff cBits (cur `ior` bw) w
                                rangeM 0 nW0 $ \w -> do
                                  let jStart = w * 64
                                      nBits = minI0 64 (nE0 - jStart)
                                  cw <- peekElemOff cBits w
                                  rangeM 0 nBits $ \bit -> do
                                    let isSet = ((cw `rshift` toIntegral bit) `iand` (1 :: e0 Word64)) `ne` (0 :: e0 Word64)
                                    writeBLISOutput outC wEnv oP isSet (cBase + linearizeComposite verts (bsN meta) outStrides (jStart + bit))
                bdAcquireSharedPanel disp 0 panelStackLim (kDim * nWords) $ \(bPacked :: e (Ptr Word64)) -> do
                  let _ = (nWordsE, nE)
                  rangeM 0 (fromIntegral bDim) $ \bIdx -> do
                    if doPar && kDim >= 16
                      then do
                        let pGrain = fromIntegral (max 1 (kDim `div` 16)) :: e Int64
                            pArgs = LACons rhsPtr (LACons bPacked (LACons bIdx envArgs0))
                        bdRunRange disp "tensor_blis_bool_pack" 0 kE pGrain pArgs $
                          \_ lo hi (LACons wR (LACons wBP (LACons wB wEnv))) ->
                            packRows wEnv wR wBP wB lo hi
                      else bdLeadOnly disp (packRows envArgs0 rhsPtr bPacked bIdx 0 kE)
                    if doPar && mDim >= 16
                      then do
                        let mGrain = fromIntegral (max 1 (mDim `div` 16)) :: e Int64
                            cArgs = LACons lhsPtr (LACons bPacked (LACons outPtr (LACons bIdx envArgs0)))
                            runCompute = if bDim > 1 then bdRunRange disp else bdRunRangeNoSync disp
                        runCompute "tensor_blis_bool_gemm" 0 mE mGrain cArgs $
                          \_ lo hi (LACons wL (LACons wBP (LACons wO (LACons wB wEnv)))) ->
                            computeRows wEnv wL wBP wO wB lo hi
                      else
                        let runLead = if bDim > 1 then bdLeadOnly disp else bdLeadOnlyNoSync disp
                         in runLead (computeRows envArgs0 lhsPtr bPacked outPtr bIdx 0 mE)
        _ ->
          if doPar
            then do
              let grain = fromIntegral (max 1 (totalJobs `div` 16)) :: e Int64
                  args = LACons lhsPtr (LACons rhsPtr (LACons outPtr envArgs0))
              bdRunRangeNoSync disp "tensor_blis_gen" 0 (fromIntegral totalJobs) grain args $
                \_ lo hi (LACons wL (LACons wR (LACons wO wEnv))) ->
                  runJobs wEnv wL wR wO lo hi
            else bdLeadOnlyNoSync disp (runJobs envArgs0 lhsPtr rhsPtr outPtr 0 (fromIntegral totalJobs))

--------------------------------------------------------------------------------
-- 4. L1-Cache-Blocked 2D Transpose (Pointer & Virtual Producer/Consumer)
--------------------------------------------------------------------------------

-- | L1-cache-blocked 2D transpose @dst[j * rows + i] = src[i * cols + j]@.
lowerTiledTransposeCPU ::
  forall a m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool ->
  Int ->
  Int -> -- physical core count
  Int -> -- tile size T
  Int -> -- src rows (dst cols)
  Int -> -- src cols (dst rows)
  e (Ptr a) -> -- src
  e (Ptr a) -> -- dst
  m ()
lowerTiledTransposeCPU usePar parThresh numCores0 tile0 rows cols srcPtr dstPtr =
  lowerTiledTransposeCPUWithIO
    usePar
    parThresh
    numCores0
    tile0
    rows
    cols
    LANil
    (BLISInputPtr Nothing)
    (BLISOutputPtr Nothing)
    srcPtr
    dstPtr

-- | Generalized L1-staged 2D transpose supporting a virtual 'NFor' producer
-- ('BLISInputVirtual') and\/or fused output epilogue ('BLISOutputEpilogue')
-- via a tiny stack-allocated @T × (T + 1)@ L1 tile buffer (zero intermediate
-- matrix materialization and fully coalesced sequential reads & writes!).
lowerTiledTransposeCPUWithIO ::
  forall a envTs m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool ->
  Int ->
  Int -> -- physical core count
  Int -> -- tile size T (clamped to [4..16] for stack-staged L1 buffer)
  Int -> -- src rows (dst cols)
  Int -> -- src cols (dst rows)
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  e (Ptr a) -> -- src (unused when BLISInputVirtual)
  e (Ptr a) -> -- dst (unused when BLISOutputEpilogue)
  m ()
lowerTiledTransposeCPUWithIO usePar parThresh numCores0 tile0 rows cols envArgs0 inSrc outDst srcPtr dstPtr =
  lowerTiledTransposeBatchedCPUWithIO usePar parThresh numCores0 TravRowMajor Nothing tile0 1 rows cols envArgs0 inSrc outDst srcPtr dstPtr

-- | Generalized batched N-D L1-staged transpose @dst[b, j, i] = src[b, i, j]@
-- supporting virtual 'NFor' producers, fused output epilogues, Morton-Z \/
-- Hilbert tile traversal, and Phase-3 parallelism \/ grain controls.
lowerTiledTransposeBatchedCPUWithIO ::
  forall a envTs m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool ->
  Int ->
  Int -> -- physical core count
  TileTraversalOrder ->
  Maybe CPUMicroSchedule ->
  Int -> -- tile size T
  Int -> -- batchDim (>= 1)
  Int -> -- src rows (dst cols)
  Int -> -- src cols (dst rows)
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  e (Ptr a) -> -- src (unused when BLISInputVirtual)
  e (Ptr a) -> -- dst (unused when BLISOutputEpilogue)
  m ()
lowerTiledTransposeBatchedCPUWithIO usePar parThresh numCores0 =
  lowerTiledTransposeBatchedCPUWithIODispatch (forkJoinBLISDispatch (max 1 numCores0)) usePar parThresh numCores0

-- | Dispatch-parameterized variant of 'lowerTiledTransposeBatchedCPUWithIO'.
lowerTiledTransposeBatchedCPUWithIODispatch ::
  forall a envTs m e.
  (CmdParWorker m e, TensorScalar a) =>
  BLISDispatch m e ->
  Bool ->
  Int ->
  Int -> -- physical core count
  TileTraversalOrder ->
  Maybe CPUMicroSchedule ->
  Int -> -- tile size T
  Int -> -- batchDim (>= 1)
  Int -> -- src rows (dst cols)
  Int -> -- src cols (dst rows)
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  e (Ptr a) -> -- src (unused when BLISInputVirtual)
  e (Ptr a) -> -- dst (unused when BLISOutputEpilogue)
  m ()
lowerTiledTransposeBatchedCPUWithIODispatch disp usePar parThresh numCores0 trav mSched tile0 batchDim0 rows cols envArgs0 inSrc outDst srcPtr dstPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let numCores = max 1 numCores0
          batchDim = max 1 batchDim0
          maxTile = if sizeOf (undefined :: a) <= 4 then 64 else 32
          t = max 4 (min maxTile tile0)
          tPad = t + 1
          nRowTiles = (rows + t - 1) `div` t
          nColTiles = (cols + t - 1) `div` t
          totalJobs = batchDim * nRowTiles
          totalElems = batchDim * rows * cols
          schedDisablesPar = fmap cmsParallelAxes mSched == Just []
          schedGrain = maybe 0 cmsGrainSize mSched
          doPar = not schedDisablesPar && usePar && numCores >= 2 && totalElems >= max 4096 parThresh && totalJobs >= 2

          runJobs ::
            forall m0 e0.
            (CmdParWorker m0 e0) =>
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runJobs wEnv sP dP jobLo jobHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let tE = fromIntegral t :: e0 Int64
                    tPadE = fromIntegral tPad :: e0 Int64
                    rE = fromIntegral rows :: e0 Int64
                    cE = fromIntegral cols :: e0 Int64
                    rcE = rE * cE
                    nRtE = fromIntegral nRowTiles :: e0 Int64
                    nCtE = fromIntegral nColTiles :: e0 Int64
                    minI x y = ifThenElse (x `lt` y) x y
                    hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
                    stackLim = if doPar || bdIsCoopGrid disp then 4096 else 16384
                    runOneTile tileBuf bIdx rt ct = do
                      let bOff = bIdx * rcE
                          i0 = rt * tE
                          curR = minI tE (rE - i0)
                          j0 = ct * tE
                          curC = minI tE (cE - j0)
                      rangeM 0 curR $ \r -> do
                        let srcRow = bOff + (i0 + r) * cE + j0
                            tileRow = r * tPadE
                        rangeHintM hint 0 curC $ \c -> do
                          v <- readBLISInput inSrc wEnv sP (srcRow + c)
                          pokeElemOff tileBuf v (tileRow + c)
                      rangeM 0 curC $ \c -> do
                        let dstRow = bOff + (j0 + c) * rE + i0
                        rangeHintM hint 0 curR $ \r -> do
                          v <- peekElemOff tileBuf (r * tPadE + c)
                          writeBLISOutput outDst wEnv dP v (dstRow + r)
                withPanelBufferWithLimit @a stackLim (t * tPad) $ \tileBuf ->
                  if not doPar && nRowTiles >= 2 && nColTiles >= 2 && (trav == TravMortonZ || trav == TravHilbert)
                    then do
                      let gridLay =
                            if trav == TravMortonZ
                              then LayoutMorton [0, 1] [] MortonCompact
                              else LayoutHilbert [0, 1] [] HilbertSkillingPow2
                          gridDims = [nRowTiles, nColTiles]
                          physTiles = layoutPhysicalSize gridDims gridLay
                      rangeM 0 (fromIntegral batchDim) $ \bIdx ->
                        rangeM 0 (fromIntegral physTiles) $ \tOrd ->
                          case evalLayoutDecodeE gridDims gridLay tOrd of
                            [rt, ct] ->
                              whenM_ ((rt `lt` nRtE) `land` (ct `lt` nCtE)) $
                                runOneTile tileBuf bIdx rt ct
                            _ -> pure ()
                    else
                      rangeM jobLo jobHi $ \job -> do
                        let bIdx = job `quotient` nRtE
                            rt = job `remainder` nRtE
                        rangeM 0 nCtE $ \ct ->
                          runOneTile tileBuf bIdx rt ct

      if doPar
        then do
          let grainDef = max 1 ((totalJobs + numCores - 1) `div` numCores)
              -- cmsGrainSize on elementwise schedules is in elements, not row-tiles;
              -- convert to row-tiles and clamp to grainDef so transposes never serialize.
              tileGrain =
                if schedGrain > 0
                  then max 1 (min grainDef (schedGrain `div` max 1 (t * cols)))
                  else grainDef
              grain = fromIntegral tileGrain :: e Int64
              args = LACons srcPtr (LACons dstPtr envArgs0)
          bdRunRangeNoSync disp "tensor_tiled_transpose" 0 (fromIntegral totalJobs) grain args $
            \_ lo hi (LACons wS (LACons wD wEnv)) ->
              runJobs wEnv wS wD lo hi
        else bdLeadOnlyNoSync disp (runJobs envArgs0 srcPtr dstPtr 0 (fromIntegral totalJobs))

--------------------------------------------------------------------------------
-- 5. Work-Efficient O(N) 2-Pass Reduce-Then-Scan Parallel Prefix Scan
--------------------------------------------------------------------------------

-- | Work-efficient \(O(N)\) 2-pass reduce-then-scan parallel inclusive prefix
-- scan over ANY open-world (possibly non-commutative) 'Monoid'.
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
  forall a acc m e.
  (CmdParWorker m e, TensorScalar a, TensorScalar acc) =>
  Proxy acc ->
  (forall m0 e0. (CmdParWorker m0 e0) => m0 (e0 acc)) ->
  (forall m0 e0. (CmdParWorker m0 e0) => e0 a -> m0 (e0 acc)) ->
  (forall m0 e0. (CmdParWorker m0 e0) => e0 acc -> e0 acc -> m0 (e0 acc)) ->
  (forall m0 e0. (CmdParWorker m0 e0) => e0 acc -> m0 (e0 a)) ->
  Int -> -- physical core count
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  Int ->
  m ()
lowerTwoPassAssocScanCPU pAcc emptyM injectM combineM finalizeM numCores0 =
  lowerTwoPassAssocScanCPUDispatch (forkJoinBLISDispatch (max 2 numCores0)) pAcc emptyM injectM combineM finalizeM numCores0

-- | Dispatch-parameterized variant of 'lowerTwoPassAssocScanCPU'.
lowerTwoPassAssocScanCPUDispatch ::
  forall a acc m e.
  (CmdParWorker m e, TensorScalar a, TensorScalar acc) =>
  BLISDispatch m e ->
  Proxy acc ->
  (forall m0 e0. (CmdParWorker m0 e0) => m0 (e0 acc)) ->
  (forall m0 e0. (CmdParWorker m0 e0) => e0 a -> m0 (e0 acc)) ->
  (forall m0 e0. (CmdParWorker m0 e0) => e0 acc -> e0 acc -> m0 (e0 acc)) ->
  (forall m0 e0. (CmdParWorker m0 e0) => e0 acc -> m0 (e0 a)) ->
  Int -> -- physical core count
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr Word8) ->
  Int ->
  m ()
lowerTwoPassAssocScanCPUDispatch disp _ emptyM injectM combineM finalizeM numCores0 srcPtr dstPtr extraBuf nElems =
  withJanusType @a @e $
    withJanusType @acc @e $
      withJanusType @Int64 @e $ do
        let nChunks = max 2 (min 32 (min (max 2 numCores0) (nElems `div` 256)))
            chunkSz = (nElems + nChunks - 1) `div` nChunks
            actualChunks = (nElems + chunkSz - 1) `div` chunkSz
            blkTot = fromVoidPtr (toVoidPtr extraBuf) :: e (Ptr acc)

        -- Pass 1: Chunk 0 scans directly to dst; chunks 1..(P-2) reduce in registers only!
        let args1 = LACons srcPtr (LACons dstPtr (LACons blkTot LANil))
        bdRunRange disp "tensor_scan_p1" 0 (fromIntegral (actualChunks - 1)) 1 args1 $
          \(_ :: e0 Int32) cLo cHi (LACons wSrc (LACons wDst (LACons wTot LANil))) ->
            withJanusType @a @e0 $
              withJanusType @acc @e0 $
                withJanusType @Int64 @e0 $ do
                  let nE0 = fromIntegral nElems :: e0 Int64
                      cSz0 = fromIntegral chunkSz :: e0 Int64
                      hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
                  rangeM cLo cHi $ \c -> do
                    let iLo = c * cSz0
                        iHiRaw = iLo + cSz0
                        iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                    accRef <- emptyM >>= newRef
                    ifThenElseM_
                      (c `eq` 0)
                      ( rangeHintM hint iLo iHi $ \i -> do
                          x <- peekElemOff wSrc i
                          cur <- readRef accRef
                          inj <- injectM x
                          nxt <- combineM cur inj
                          writeRef accRef nxt
                          finOut <- finalizeM nxt
                          pokeElemOff wDst finOut i
                      )
                      ( rangeHintM hint iLo iHi $ \i -> do
                          x <- peekElemOff wSrc i
                          cur <- readRef accRef
                          inj <- injectM x
                          nxt <- combineM cur inj
                          writeRef accRef nxt
                      )
                    fin <- readRef accRef
                    pokeElemOff wTot fin c

        -- Pass 2: Serial in-place inclusive prefix over actualChunks - 1 <= 31 totals
        -- (writing at `c`, never `c + 1`, so we never clobber `blkTot[c + 1]` before reading it!)
        bdLeadOnly disp $ do
          runRef <- emptyM >>= newRef
          rangeM 0 (fromIntegral (actualChunks - 1)) $ \c -> do
            tot <- peekElemOff blkTot c
            prev <- readRef runRef
            nxt <- combineM prev tot
            pokeElemOff blkTot nxt c
            writeRef runRef nxt

        -- Pass 3: Parallel direct scan of chunks 1..(P-1) seeded with blkTot[c - 1] -> dstPtr
        let args3 = LACons srcPtr (LACons blkTot (LACons dstPtr LANil))
        bdRunRangeNoSync disp "tensor_scan_p3" 1 (fromIntegral actualChunks) 1 args3 $
          \(_ :: e0 Int32) cLo cHi (LACons wSrc (LACons wOff (LACons wDst LANil))) ->
            withJanusType @a @e0 $
              withJanusType @acc @e0 $
                withJanusType @Int64 @e0 $ do
                  let nE0 = fromIntegral nElems :: e0 Int64
                      cSz0 = fromIntegral chunkSz :: e0 Int64
                      hint = LoopHint {lhUnroll = Just 4, lhIvdep = True, lhStep = 1}
                  rangeM cLo cHi $ \c -> do
                    let iLo = c * cSz0
                        iHiRaw = iLo + cSz0
                        iHi = ifThenElse (iHiRaw `lt` nE0) iHiRaw nE0
                    prefix <- peekElemOff wOff (c - 1)
                    accRef <- newRef prefix
                    rangeHintM hint iLo iHi $ \i -> do
                      x <- peekElemOff wSrc i
                      cur <- readRef accRef
                      inj <- injectM x
                      nxt <- combineM cur inj
                      writeRef accRef nxt
                      finOut <- finalizeM nxt
                      pokeElemOff wDst finOut i

--------------------------------------------------------------------------------
-- 6. Level-1 & Level-2 BLIS SIMD Contractions (DOT, GEMV, GEVM, TRACE)
--------------------------------------------------------------------------------

runBLISDotReal ::
  forall v a envTs m e.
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
  BLISDispatchSIMD m e ->
  BLISShape v a ->
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
runBLISDotReal disp shape usePar parThresh numCores verts meta envArgs0 inA inB outC kDim lhsPtr rhsPtr outPtr =
  withJanusType @a @e $
    withJanusType @Int64 @e $ do
      let vInt = fromIntegral (natVal (Proxy @v)) :: Int
          lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
          rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
          kAx = case bsK meta of (k0 : _) -> k0; [] -> 0
          aStride = IM.findWithDefault 1 kAx lhsStrides
          bStride = IM.findWithDefault 1 kAx rhsStrides
          contigPtrs = blisInputIsContigPtr inA && blisInputIsContigPtr inB && aStride == 1 && bStride == 1
          doPar = usePar && numCores >= 2 && kDim >= max 16384 (parThresh * 16)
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
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 (e0 a)
          runSlice wEnv lP rP lo hi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                if contigPtrs
                  then do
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
                  else do
                    let aS = fromIntegral aStride :: e0 Int64
                        bS = fromIntegral bStride :: e0 Int64
                    sRef <- newRef 0
                    rangeHintM (LoopHint (Just 4) True 1) lo hi $ \k -> do
                      va <- readBLISInput inA wEnv lP (k * aS)
                      vb <- readBLISInput inB wEnv rP (k * bS)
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
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runChunkRange cSz wEnv lP rP pP cLo cHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let kE0 = fromIntegral kDim :: e0 Int64
                    cSz0 = fromIntegral cSz :: e0 Int64
                rangeM cLo cHi $ \c -> do
                  let lo = c * cSz0
                      hiRaw = lo + cSz0
                      hi = ifThenElse (hiRaw `lt` kE0) hiRaw kE0
                  s <- runSlice wEnv lP rP lo hi
                  pokeElemOff pP s c
      if doPar
        then do
          let nChunks = min 32 (max 2 numCores)
              chunkSz = (kDim + nChunks - 1) `div` nChunks
              actualC = (kDim + chunkSz - 1) `div` chunkSz
          bdAcquireSharedPanel (bdsBase disp) 0 4096 actualC $ \partBuf -> do
            let pArgs = LACons lhsPtr (LACons rhsPtr (LACons partBuf envArgs0))
            bdsRunRangeSIMD disp "tensor_blis_dot" 0 (fromIntegral actualC) 1 pArgs $
              \_ cLo cHi (LACons wL (LACons wR (LACons wP wEnv))) ->
                case shape of
                  BLISFloat16 -> runChunkRange chunkSz wEnv wL wR wP cLo cHi
                  BLISFloat8 -> runChunkRange chunkSz wEnv wL wR wP cLo cHi
                  BLISFloat4 -> runChunkRange chunkSz wEnv wL wR wP cLo cHi
                  BLISDouble8 -> runChunkRange chunkSz wEnv wL wR wP cLo cHi
                  BLISDouble4 -> runChunkRange chunkSz wEnv wL wR wP cLo cHi
                  BLISDouble2 -> runChunkRange chunkSz wEnv wL wR wP cLo cHi
            bdLeadOnlyNoSync (bdsBase disp) $ do
              totRef <- newRef 0
              rangeM 0 (fromIntegral actualC) $ \c -> do
                v <- peekElemOff partBuf c
                cur <- readRef totRef
                writeRef totRef (cur + v)
              tot <- readRef totRef
              writeBLISOutput outC envArgs0 outPtr tot 0
        else
          bdLeadOnlyNoSync (bdsBase disp) $ do
            s <- runSlice envArgs0 lhsPtr rhsPtr 0 (fromIntegral kDim)
            writeBLISOutput outC envArgs0 outPtr s 0

runBLISGemvReal ::
  forall v a envTs m e.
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
  BLISDispatchSIMD m e ->
  BLISShape v a ->
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  Int ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
runBLISGemvReal disp shape usePar parThresh numCores verts meta envArgs0 inA inB outC mDim kDim lhsPtr rhsPtr outPtr =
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
          fastContig =
            blisInputIsContigPtr inA
              && blisInputIsContigPtr inB
              && blisOutputIsContigPtr outC
              && aStrideK == 1
              && xStrideK == 1
              && yStrideM == 1
          packVirtX = not (blisInputIsContigPtr inB) && mDim >= 2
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
            Bool -> -- xPackedContig
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runRowRange xPacked wEnv lP rP oP rLo rHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let vE0 = fromIntegral vInt :: e0 Int64
                    kE0 = fromIntegral kDim :: e0 Int64
                    aSM0 = fromIntegral aStrideM :: e0 Int64
                    aSK0 = fromIntegral aStrideK :: e0 Int64
                    xSK0 = fromIntegral xStrideK :: e0 Int64
                    ySM0 = fromIntegral yStrideM :: e0 Int64
                if fastContig || (blisInputIsContigPtr inA && aStrideK == 1 && xPacked)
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
                      readRef s0 >>= \v -> writeBLISOutput outC wEnv oP v (r0 * ySM0)
                      readRef s1 >>= \v -> writeBLISOutput outC wEnv oP v ((r0 + 1) * ySM0)
                      readRef s2 >>= \v -> writeBLISOutput outC wEnv oP v ((r0 + 2) * ySM0)
                      readRef s3 >>= \v -> writeBLISOutput outC wEnv oP v ((r0 + 3) * ySM0)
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
                      readRef sr >>= \v -> writeBLISOutput outC wEnv oP v (r * ySM0)
                  else
                    rangeM rLo rHi $ \r -> do
                      sr <- newRef 0
                      rangeHintM (LoopHint (Just 4) True 1) 0 kE0 $ \k -> do
                        va <- readBLISInput inA wEnv lP (r * aSM0 + k * aSK0)
                        vx <- if xPacked then peekElemOff rP k else readBLISInput inB wEnv rP (k * xSK0)
                        readRef sr >>= \c -> writeRef sr (c + va * vx)
                      readRef sr >>= \v -> writeBLISOutput outC wEnv oP v (r * ySM0)
          runRowRangeOut ::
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
            Bool ->
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runRowRangeOut xPacked wEnv wL wR wO lo hi =
            if not xPacked && blisInputIsContigPtr inA && blisInputIsContigPtr inB && blisOutputIsContigPtr outC
              then
                let shTag :: forall w b. BLISShape w b -> String
                    shTag = \case
                      BLISFloat16 -> "f16"; BLISFloat8 -> "f8"; BLISFloat4 -> "f4"
                      BLISDouble8 -> "d8"; BLISDouble4 -> "d4"; BLISDouble2 -> "d2"
                    h16 = take 16 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack (show (shTag shape, mDim, kDim, aStrideM, aStrideK, xStrideK, yStrideM))))))
                 in withJanusType @a @e0 $
                      withJanusType @Int64 @e0 $
                        emitLocalFunArgsM_
                          ("blis_gemv_" <> shTag shape <> "_" <> h16)
                          ( \_ (LACons fL (LACons fR (LACons fO (LACons fLo (LACons fHi LANil))))) ->
                              case (inA, inB, outC) of
                                (BLISInputPtr Nothing, BLISInputPtr Nothing, BLISOutputPtr Nothing) ->
                                  runRowRange False (error "unused envArgs for plain ptr GEMV") fL fR fO fLo fHi
                                _ -> pure ()
                          )
                          (LACons wL (LACons wR (LACons wO (LACons lo (LACons hi LANil)))))
              else runRowRange xPacked wEnv wL wR wO lo hi
          dispatchRowsPar :: Bool -> e (Ptr a) -> m ()
          dispatchRowsPar xPacked xBufPtr = do
            let grain = fromIntegral (max 4 ((mDim + numCores * 2 - 1) `div` (numCores * 2))) :: e Int64
                pArgs = LACons lhsPtr (LACons xBufPtr (LACons outPtr envArgs0))
            bdsRunRangeSIMDNoSync disp "tensor_blis_gemv" 0 (fromIntegral mDim) grain pArgs $
              \_ lo hi (LACons wL (LACons wR (LACons wO wEnv))) ->
                case shape of
                  BLISFloat16 -> runRowRangeOut xPacked wEnv wL wR wO lo hi
                  BLISFloat8 -> runRowRangeOut xPacked wEnv wL wR wO lo hi
                  BLISFloat4 -> runRowRangeOut xPacked wEnv wL wR wO lo hi
                  BLISDouble8 -> runRowRangeOut xPacked wEnv wL wR wO lo hi
                  BLISDouble4 -> runRowRangeOut xPacked wEnv wL wR wO lo hi
                  BLISDouble2 -> runRowRangeOut xPacked wEnv wL wR wO lo hi
      if doPar
        then
          if packVirtX
            then bdAcquireSharedPanel (bdsBase disp) 0 4096 kDim $ \xPackBuf -> do
              bdLeadOnly (bdsBase disp) $ do
                let xSK = fromIntegral xStrideK :: e Int64
                rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
                  vx <- readBLISInput inB envArgs0 rhsPtr (k * xSK)
                  pokeElemOff xPackBuf vx k
              dispatchRowsPar True xPackBuf
            else dispatchRowsPar False rhsPtr
        else
          bdLeadOnlyNoSync (bdsBase disp) $
            if packVirtX
              then withPanelBuffer @a kDim $ \xPackBuf -> do
                let xSK = fromIntegral xStrideK :: e Int64
                rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
                  vx <- readBLISInput inB envArgs0 rhsPtr (k * xSK)
                  pokeElemOff xPackBuf vx k
                runRowRangeOut True envArgs0 lhsPtr xPackBuf outPtr 0 (fromIntegral mDim)
              else runRowRangeOut False envArgs0 lhsPtr rhsPtr outPtr 0 (fromIntegral mDim)

runBLISGevmReal ::
  forall v a envTs m e.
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
  BLISDispatchSIMD m e ->
  BLISShape v a ->
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  Int ->
  Int ->
  e (Ptr a) ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
runBLISGevmReal disp shape usePar parThresh numCores verts meta envArgs0 inA inB outC nDim kDim lhsPtr rhsPtr outPtr =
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
          fastContig =
            blisInputIsContigPtr inA
              && blisInputIsContigPtr inB
              && blisOutputIsContigPtr outC
              && xStrideK == 1
              && aStrideN == 1
              && yStrideN == 1
          packVirtX = not (blisInputIsContigPtr inA) && nDim >= 2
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
            Bool -> -- xPackedContig
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runColRange xPacked wEnv lP rP oP cLo cHi =
            withJanusType @a @e0 $
              withJanusType @Int64 @e0 $ do
                let vE0 = fromIntegral vInt :: e0 Int64
                    kE0 = fromIntegral kDim :: e0 Int64
                    aSK0 = fromIntegral aStrideK :: e0 Int64
                    xSK0 = fromIntegral xStrideK :: e0 Int64
                    aSN0 = fromIntegral aStrideN :: e0 Int64
                    ySN0 = fromIntegral yStrideN :: e0 Int64
                if fastContig || (blisInputIsContigPtr inB && aStrideN == 1 && xPacked && blisOutputIsContigPtr outC && yStrideN == 1)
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
                        xk <- if xPacked then peekElemOff lP k else readBLISInput inA wEnv lP (k * xSK0)
                        akj <- readBLISInput inB wEnv rP (k * aSK0 + j * aSN0)
                        readRef acc >>= \c -> writeRef acc (c + xk * akj)
                      readRef acc >>= \v -> writeBLISOutput outC wEnv oP v (j * ySN0)
          runColRangeOut ::
            forall m0 e0.
            ( CmdParSIMDWorker m0 e0,
              Num (e0 a),
              JanusTyped e0 (SIMDVector e0 v a),
              ExpSIMDVec e0 v a,
              ExpSIMDArith e0 v a,
              ExpSIMDFloat e0 v a,
              CmdSIMDMem m0 e0 v a
            ) =>
            Bool ->
            LocalArgs e0 envTs ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 (Ptr a) ->
            e0 Int64 ->
            e0 Int64 ->
            m0 ()
          runColRangeOut xPacked wEnv wL wR wO lo hi =
            if not xPacked && blisInputIsContigPtr inA && blisInputIsContigPtr inB && blisOutputIsContigPtr outC
              then
                let shTag :: forall w b. BLISShape w b -> String
                    shTag = \case
                      BLISFloat16 -> "f16"; BLISFloat8 -> "f8"; BLISFloat4 -> "f4"
                      BLISDouble8 -> "d8"; BLISDouble4 -> "d4"; BLISDouble2 -> "d2"
                    h16 = take 16 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack (show (shTag shape, nDim, kDim, xStrideK, aStrideK, aStrideN, yStrideN))))))
                 in withJanusType @a @e0 $
                      withJanusType @Int64 @e0 $
                        emitLocalFunArgsM_
                          ("blis_gevm_" <> shTag shape <> "_" <> h16)
                          ( \_ (LACons fL (LACons fR (LACons fO (LACons fLo (LACons fHi LANil))))) ->
                              case (inA, inB, outC) of
                                (BLISInputPtr Nothing, BLISInputPtr Nothing, BLISOutputPtr Nothing) ->
                                  runColRange False (error "unused envArgs for plain ptr GEVM") fL fR fO fLo fHi
                                _ -> pure ()
                          )
                          (LACons wL (LACons wR (LACons wO (LACons lo (LACons hi LANil)))))
              else runColRange xPacked wEnv wL wR wO lo hi
          dispatchColsPar :: Bool -> e (Ptr a) -> m ()
          dispatchColsPar xPacked xBufPtr = do
            let grain = fromIntegral (max vInt (((nDim + numCores - 1) `div` numCores + vInt - 1) `div` vInt * vInt)) :: e Int64
                pArgs = LACons xBufPtr (LACons rhsPtr (LACons outPtr envArgs0))
            bdsRunRangeSIMDNoSync disp "tensor_blis_gevm" 0 (fromIntegral nDim) grain pArgs $
              \_ lo hi (LACons wL (LACons wR (LACons wO wEnv))) ->
                case shape of
                  BLISFloat16 -> runColRangeOut xPacked wEnv wL wR wO lo hi
                  BLISFloat8 -> runColRangeOut xPacked wEnv wL wR wO lo hi
                  BLISFloat4 -> runColRangeOut xPacked wEnv wL wR wO lo hi
                  BLISDouble8 -> runColRangeOut xPacked wEnv wL wR wO lo hi
                  BLISDouble4 -> runColRangeOut xPacked wEnv wL wR wO lo hi
                  BLISDouble2 -> runColRangeOut xPacked wEnv wL wR wO lo hi
      if doPar
        then
          if packVirtX
            then bdAcquireSharedPanel (bdsBase disp) 0 4096 kDim $ \xPackBuf -> do
              bdLeadOnly (bdsBase disp) $ do
                let xSK = fromIntegral xStrideK :: e Int64
                rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
                  vx <- readBLISInput inA envArgs0 lhsPtr (k * xSK)
                  pokeElemOff xPackBuf vx k
              dispatchColsPar True xPackBuf
            else dispatchColsPar False lhsPtr
        else
          bdLeadOnlyNoSync (bdsBase disp) $
            if packVirtX
              then withPanelBuffer @a kDim $ \xPackBuf -> do
                let xSK = fromIntegral xStrideK :: e Int64
                rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
                  vx <- readBLISInput inA envArgs0 lhsPtr (k * xSK)
                  pokeElemOff xPackBuf vx k
                runColRangeOut True envArgs0 xPackBuf rhsPtr outPtr 0 (fromIntegral nDim)
              else runColRangeOut False envArgs0 lhsPtr rhsPtr outPtr 0 (fromIntegral nDim)

runBLISDotComplex ::
  forall v r envTs m e.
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
    ExpSIMDReduce e v r,
    CmdSIMDMem m e v r
  ) =>
  BLISDispatchSIMD m e ->
  BLISShape v r ->
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs (Complex r) ->
  BLISInput envTs (Complex r) ->
  BLISOutput envTs (Complex r) ->
  Int ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  m ()
runBLISDotComplex disp shape usePar parThresh numCores verts meta envArgs0 inA inB outC kDim lhsPtr rhsPtr outPtr =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $ do
        let vInt = fromIntegral (natVal (Proxy @v)) :: Int
            lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
            rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
            kAx = case bsK meta of (k0 : _) -> k0; [] -> 0
            aStride = IM.findWithDefault 1 kAx lhsStrides
            bStride = IM.findWithDefault 1 kAx rhsStrides
            blk = 64 :: Int
            doPar = usePar && numCores >= 2 && kDim >= max 8192 (parThresh * 8)
            runSliceC ::
              forall m0 e0.
              ( CmdParSIMDWorker m0 e0,
                Num (e0 r),
                ExpComplex e0 r,
                JanusTyped e0 (SIMDVector e0 v r),
                ExpSIMDVec e0 v r,
                ExpSIMDArith e0 v r,
                ExpSIMDFloat e0 v r,
                ExpSIMDReduce e0 v r,
                CmdSIMDMem m0 e0 v r
              ) =>
              LocalArgs e0 envTs ->
              e0 (Ptr (Complex r)) ->
              e0 (Ptr (Complex r)) ->
              e0 Int64 ->
              e0 Int64 ->
              m0 (e0 r, e0 r)
            runSliceC wEnv lP rP lo hi =
              withJanusType @r @e0 $
                withJanusType @(Complex r) @e0 $
                  withJanusType @Int64 @e0 $ do
                    let aS = fromIntegral aStride :: e0 Int64
                        bS = fromIntegral bStride :: e0 Int64
                        vE0 = fromIntegral vInt :: e0 Int64
                        blkE0 = fromIntegral blk :: e0 Int64
                        lR = fromVoidPtr (toVoidPtr lP) :: e0 (Ptr r)
                        rR = fromVoidPtr (toVoidPtr rP) :: e0 (Ptr r)
                        len = hi - lo
                        nBlks = len `quotient` blkE0
                        blkEnd = lo + nBlks * blkE0
                    withStackBytes (blk * sizeOf (undefined :: r)) $ \aReRaw ->
                      withStackBytes (blk * sizeOf (undefined :: r)) $ \aImRaw ->
                        withStackBytes (blk * sizeOf (undefined :: r)) $ \bReRaw ->
                          withStackBytes (blk * sizeOf (undefined :: r)) $ \bImRaw -> do
                            let aRe = fromVoidPtr (toVoidPtr aReRaw) :: e0 (Ptr r)
                                aIm = fromVoidPtr (toVoidPtr aImRaw) :: e0 (Ptr r)
                                bRe = fromVoidPtr (toVoidPtr bReRaw) :: e0 (Ptr r)
                                bIm = fromVoidPtr (toVoidPtr bImRaw) :: e0 (Ptr r)
                            reVec <- newRef (vzero @e0 @v @r)
                            imVec <- newRef (vzero @e0 @v @r)
                            rangeM 0 nBlks $ \bIdx -> do
                              let k0 = lo + bIdx * blkE0
                              rangeHintM (LoopHint (Just 4) True 1) 0 blkE0 $ \t -> do
                                let k = k0 + t
                                (ar, aim) <-
                                  if blisInputIsContigPtr inA
                                    then do
                                      let ai = 2 * k * aS
                                      (,) <$> peekElemOff lR ai <*> peekElemOff lR (ai + 1)
                                    else do
                                      za <- readBLISInput inA wEnv lP (k * aS)
                                      pure (rePart za, imPart za)
                                (br, bim) <-
                                  if blisInputIsContigPtr inB
                                    then do
                                      let bi = 2 * k * bS
                                      (,) <$> peekElemOff rR bi <*> peekElemOff rR (bi + 1)
                                    else do
                                      zb <- readBLISInput inB wEnv rP (k * bS)
                                      pure (rePart zb, imPart zb)
                                pokeElemOff aRe ar t
                                pokeElemOff aIm aim t
                                pokeElemOff bRe br t
                                pokeElemOff bIm bim t
                              rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral (blk `div` vInt)) $ \q -> do
                                let off = q * vE0
                                varV <- vload @m0 @e0 @v @r (ptrIndex aRe off)
                                vaiV <- vload @m0 @e0 @v @r (ptrIndex aIm off)
                                vbrV <- vload @m0 @e0 @v @r (ptrIndex bRe off)
                                vbiV <- vload @m0 @e0 @v @r (ptrIndex bIm off)
                                cr <- readRef reVec
                                ci <- readRef imVec
                                writeRef reVec (vfnma vaiV vbiV (vfma varV vbrV cr))
                                writeRef imVec (vfma vaiV vbrV (vfma varV vbiV ci))
                            reAcc <- newRef . vreduceAdd =<< readRef reVec
                            imAcc <- newRef . vreduceAdd =<< readRef imVec
                            rangeHintM (LoopHint (Just 4) True 1) blkEnd hi $ \k -> do
                              (ar, aim) <-
                                if blisInputIsContigPtr inA
                                  then do
                                    let ai = 2 * k * aS
                                    (,) <$> peekElemOff lR ai <*> peekElemOff lR (ai + 1)
                                  else do
                                    za <- readBLISInput inA wEnv lP (k * aS)
                                    pure (rePart za, imPart za)
                              (br, bim) <-
                                if blisInputIsContigPtr inB
                                  then do
                                    let bi = 2 * k * bS
                                    (,) <$> peekElemOff rR bi <*> peekElemOff rR (bi + 1)
                                  else do
                                    zb <- readBLISInput inB wEnv rP (k * bS)
                                    pure (rePart zb, imPart zb)
                              cr <- readRef reAcc
                              ci <- readRef imAcc
                              writeRef reAcc (cr + ar * br - aim * bim)
                              writeRef imAcc (ci + ar * bim + aim * br)
                            (,) <$> readRef reAcc <*> readRef imAcc
            runChunkC ::
              forall m0 e0.
              ( CmdParSIMDWorker m0 e0,
                Num (e0 r),
                ExpComplex e0 r,
                JanusTyped e0 (SIMDVector e0 v r),
                ExpSIMDVec e0 v r,
                ExpSIMDArith e0 v r,
                ExpSIMDFloat e0 v r,
                ExpSIMDReduce e0 v r,
                CmdSIMDMem m0 e0 v r
              ) =>
              Int ->
              LocalArgs e0 envTs ->
              e0 (Ptr (Complex r)) ->
              e0 (Ptr (Complex r)) ->
              e0 (Ptr r) ->
              e0 (Ptr r) ->
              e0 Int64 ->
              e0 Int64 ->
              m0 ()
            runChunkC cSz wEnv lP rP pRe pIm cLo cHi =
              withJanusType @r @e0 $
                withJanusType @Int64 @e0 $ do
                  let kE0 = fromIntegral kDim :: e0 Int64
                      cSz0 = fromIntegral cSz :: e0 Int64
                  rangeM cLo cHi $ \c -> do
                    let lo = c * cSz0
                        hiRaw = lo + cSz0
                        hi = ifThenElse (hiRaw `lt` kE0) hiRaw kE0
                    (sr, si) <- runSliceC wEnv lP rP lo hi
                    pokeElemOff pRe sr c
                    pokeElemOff pIm si c
        if doPar
          then do
            let nChunks = min 32 (max 2 numCores)
                chunkSz = (kDim + nChunks - 1) `div` nChunks
                actualC = (kDim + chunkSz - 1) `div` chunkSz
            bdAcquireSharedPanel (bdsBase disp) 0 4096 actualC $ \partRe ->
              bdAcquireSharedPanel (bdsBase disp) 1 4096 actualC $ \partIm -> do
                let pArgs = LACons lhsPtr (LACons rhsPtr (LACons partRe (LACons partIm envArgs0)))
                bdsRunRangeSIMD disp "tensor_blis_cdot" 0 (fromIntegral actualC) 1 pArgs $
                  \_ cLo cHi (LACons wL (LACons wR (LACons wPR (LACons wPI wEnv)))) ->
                    case shape of
                      BLISFloat16 -> runChunkC chunkSz wEnv wL wR wPR wPI cLo cHi
                      BLISFloat8 -> runChunkC chunkSz wEnv wL wR wPR wPI cLo cHi
                      BLISFloat4 -> runChunkC chunkSz wEnv wL wR wPR wPI cLo cHi
                      BLISDouble8 -> runChunkC chunkSz wEnv wL wR wPR wPI cLo cHi
                      BLISDouble4 -> runChunkC chunkSz wEnv wL wR wPR wPI cLo cHi
                      BLISDouble2 -> runChunkC chunkSz wEnv wL wR wPR wPI cLo cHi
                bdLeadOnlyNoSync (bdsBase disp) $ do
                  totR <- newRef 0
                  totI <- newRef 0
                  rangeM 0 (fromIntegral actualC) $ \c -> do
                    vr <- peekElemOff partRe c
                    vi <- peekElemOff partIm c
                    readRef totR >>= \x -> writeRef totR (x + vr)
                    readRef totI >>= \x -> writeRef totI (x + vi)
                  finRe <- readRef totR
                  finIm <- readRef totI
                  writeBLISOutput outC envArgs0 outPtr (mkComplex finRe finIm) 0
          else
            bdLeadOnlyNoSync (bdsBase disp) $ do
              (finRe, finIm) <- runSliceC envArgs0 lhsPtr rhsPtr 0 (fromIntegral kDim)
              writeBLISOutput outC envArgs0 outPtr (mkComplex finRe finIm) 0

runBLISGemvComplex ::
  forall v r envTs m e.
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
    ExpSIMDReduce e v r,
    CmdSIMDMem m e v r
  ) =>
  BLISDispatchSIMD m e ->
  BLISShape v r ->
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs (Complex r) ->
  BLISInput envTs (Complex r) ->
  BLISOutput envTs (Complex r) ->
  Int ->
  Int ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  m ()
runBLISGemvComplex disp shape usePar parThresh numCores verts meta envArgs0 inA inB outC mDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $ do
        let vInt = fromIntegral (natVal (Proxy @v)) :: Int
            lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
            rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
            outStrides = computeAxisStrides verts (bsOutLabels meta)
            mAx = case bsM meta of (x : _) -> x; [] -> -1
            kAx = case bsK meta of (x : _) -> x; [] -> -1
            aSM = IM.findWithDefault kDim mAx lhsStrides
            aSK = IM.findWithDefault 1 kAx lhsStrides
            xSK = IM.findWithDefault 1 kAx rhsStrides
            ySM = IM.findWithDefault 1 mAx outStrides
            blk = 64 :: Int
            kPad = ((kDim + vInt - 1) `div` vInt) * vInt
            doPar = usePar && numCores >= 2 && mDim * kDim >= max 4096 (parThresh * 4) && mDim >= 4
            runRowsC ::
              forall m0 e0.
              ( CmdParSIMDWorker m0 e0,
                Num (e0 r),
                ExpComplex e0 r,
                JanusTyped e0 (SIMDVector e0 v r),
                ExpSIMDVec e0 v r,
                ExpSIMDArith e0 v r,
                ExpSIMDFloat e0 v r,
                ExpSIMDReduce e0 v r,
                CmdSIMDMem m0 e0 v r
              ) =>
              LocalArgs e0 envTs ->
              e0 (Ptr (Complex r)) ->
              e0 (Ptr r) ->
              e0 (Ptr r) ->
              e0 (Ptr (Complex r)) ->
              e0 Int64 ->
              e0 Int64 ->
              m0 ()
            runRowsC wEnv lP xReP xImP oP rLo rHi =
              withJanusType @r @e0 $
                withJanusType @(Complex r) @e0 $
                  withJanusType @Int64 @e0 $ do
                    let aSM0 = fromIntegral aSM :: e0 Int64
                        aSK0 = fromIntegral aSK :: e0 Int64
                        ySM0 = fromIntegral ySM :: e0 Int64
                        vE0 = fromIntegral vInt :: e0 Int64
                        kE0 = fromIntegral kDim :: e0 Int64
                        blkE0 = fromIntegral blk :: e0 Int64
                        nBlks = kE0 `quotient` blkE0
                        blkEnd = nBlks * blkE0
                        lR = fromVoidPtr (toVoidPtr lP) :: e0 (Ptr r)
                    withStackBytes (blk * sizeOf (undefined :: r)) $ \aReRaw ->
                      withStackBytes (blk * sizeOf (undefined :: r)) $ \aImRaw -> do
                        let aRe = fromVoidPtr (toVoidPtr aReRaw) :: e0 (Ptr r)
                            aIm = fromVoidPtr (toVoidPtr aImRaw) :: e0 (Ptr r)
                        rangeM rLo rHi $ \row -> do
                          reVec <- newRef (vzero @e0 @v @r)
                          imVec <- newRef (vzero @e0 @v @r)
                          let rowBase = row * aSM0
                          rangeM 0 nBlks $ \bIdx -> do
                            let k0 = bIdx * blkE0
                            rangeHintM (LoopHint (Just 4) True 1) 0 blkE0 $ \t -> do
                              let k = k0 + t
                              (ar, aim) <-
                                if blisInputIsContigPtr inA
                                  then do
                                    let ai = 2 * (rowBase + k * aSK0)
                                    (,) <$> peekElemOff lR ai <*> peekElemOff lR (ai + 1)
                                  else do
                                    za <- readBLISInput inA wEnv lP (rowBase + k * aSK0)
                                    pure (rePart za, imPart za)
                              pokeElemOff aRe ar t
                              pokeElemOff aIm aim t
                            rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral (blk `div` vInt)) $ \q -> do
                              let off = q * vE0
                              varV <- vload @m0 @e0 @v @r (ptrIndex aRe off)
                              vaiV <- vload @m0 @e0 @v @r (ptrIndex aIm off)
                              vxrV <- vload @m0 @e0 @v @r (ptrIndex xReP (k0 + off))
                              vxiV <- vload @m0 @e0 @v @r (ptrIndex xImP (k0 + off))
                              cr <- readRef reVec
                              ci <- readRef imVec
                              writeRef reVec (vfnma vaiV vxiV (vfma varV vxrV cr))
                              writeRef imVec (vfma vaiV vxrV (vfma varV vxiV ci))
                          reAcc <- newRef . vreduceAdd =<< readRef reVec
                          imAcc <- newRef . vreduceAdd =<< readRef imVec
                          rangeHintM (LoopHint (Just 4) True 1) blkEnd kE0 $ \k -> do
                            (ar, aim) <-
                              if blisInputIsContigPtr inA
                                then do
                                  let ai = 2 * (rowBase + k * aSK0)
                                  (,) <$> peekElemOff lR ai <*> peekElemOff lR (ai + 1)
                                else do
                                  za <- readBLISInput inA wEnv lP (rowBase + k * aSK0)
                                  pure (rePart za, imPart za)
                            xr <- peekElemOff xReP k
                            xim <- peekElemOff xImP k
                            cr <- readRef reAcc
                            ci <- readRef imAcc
                            writeRef reAcc (cr + ar * xr - aim * xim)
                            writeRef imAcc (ci + ar * xim + aim * xr)
                          finRe <- readRef reAcc
                          finIm <- readRef imAcc
                          writeBLISOutput outC wEnv oP (mkComplex finRe finIm) (row * ySM0)
        -- Pack x ONCE into contiguous split SoA (xRe, xIm) reused across all M rows!
        let packX xReBuf xImBuf = do
              let xSK0 = fromIntegral xSK :: e Int64
                  rR = fromVoidPtr (toVoidPtr rhsPtr) :: e (Ptr r)
              rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
                (xr, xim) <-
                  if blisInputIsContigPtr inB
                    then do
                      let xi = 2 * (k * xSK0)
                      (,) <$> peekElemOff rR xi <*> peekElemOff rR (xi + 1)
                    else do
                      zx <- readBLISInput inB envArgs0 rhsPtr (k * xSK0)
                      pure (rePart zx, imPart zx)
                pokeElemOff xReBuf xr k
                pokeElemOff xImBuf xim k
        if doPar
          then
            bdAcquireSharedPanel (bdsBase disp) 0 4096 kPad $ \xReBuf ->
              bdAcquireSharedPanel (bdsBase disp) 1 4096 kPad $ \xImBuf -> do
                bdLeadOnly (bdsBase disp) (packX xReBuf xImBuf)
                let grain = fromIntegral (max 4 ((mDim + numCores - 1) `div` numCores)) :: e Int64
                    pArgs = LACons lhsPtr (LACons xReBuf (LACons xImBuf (LACons outPtr envArgs0)))
                bdsRunRangeSIMDNoSync disp "tensor_blis_cgemv" 0 (fromIntegral mDim) grain pArgs $
                  \_ lo hi (LACons wL (LACons wXR (LACons wXI (LACons wO wEnv)))) ->
                    case shape of
                      BLISFloat16 -> runRowsC wEnv wL wXR wXI wO lo hi
                      BLISFloat8 -> runRowsC wEnv wL wXR wXI wO lo hi
                      BLISFloat4 -> runRowsC wEnv wL wXR wXI wO lo hi
                      BLISDouble8 -> runRowsC wEnv wL wXR wXI wO lo hi
                      BLISDouble4 -> runRowsC wEnv wL wXR wXI wO lo hi
                      BLISDouble2 -> runRowsC wEnv wL wXR wXI wO lo hi
          else
            bdLeadOnlyNoSync (bdsBase disp) $
              withPanelBuffer @r kPad $ \xReBuf ->
                withPanelBuffer @r kPad $ \xImBuf -> do
                  packX xReBuf xImBuf
                  runRowsC envArgs0 lhsPtr xReBuf xImBuf outPtr 0 (fromIntegral mDim)

runBLISGevmComplex ::
  forall v r envTs m e.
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
  BLISDispatchSIMD m e ->
  BLISShape v r ->
  Bool ->
  Int ->
  Int ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs (Complex r) ->
  BLISInput envTs (Complex r) ->
  BLISOutput envTs (Complex r) ->
  Int ->
  Int ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  m ()
runBLISGevmComplex disp shape usePar parThresh numCores verts meta envArgs0 inA inB outC nDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $ do
        let vInt = fromIntegral (natVal (Proxy @v)) :: Int
            lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
            rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
            outStrides = computeAxisStrides verts (bsOutLabels meta)
            kAx = case bsK meta of (x : _) -> x; [] -> -1
            nAx = case bsN meta of (x : _) -> x; [] -> -1
            xSK = IM.findWithDefault 1 kAx lhsStrides
            aSK = IM.findWithDefault nDim kAx rhsStrides
            aSN = IM.findWithDefault 1 nAx rhsStrides
            ySN = IM.findWithDefault 1 nAx outStrides
            blkN = 64 :: Int
            doPar = usePar && numCores >= 2 && nDim * kDim >= max 4096 (parThresh * 4) && nDim >= 2 * vInt
            runColsC ::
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
              LocalArgs e0 envTs ->
              e0 (Ptr r) ->
              e0 (Ptr r) ->
              e0 (Ptr (Complex r)) ->
              e0 (Ptr (Complex r)) ->
              e0 Int64 ->
              e0 Int64 ->
              m0 ()
            runColsC wEnv xReP xImP rP oP cLo cHi =
              withJanusType @r @e0 $
                withJanusType @(Complex r) @e0 $
                  withJanusType @Int64 @e0 $ do
                    let aSK0 = fromIntegral aSK :: e0 Int64
                        aSN0 = fromIntegral aSN :: e0 Int64
                        ySN0 = fromIntegral ySN :: e0 Int64
                        vE0 = fromIntegral vInt :: e0 Int64
                        kE0 = fromIntegral kDim :: e0 Int64
                        blkE0 = fromIntegral blkN :: e0 Int64
                        len = cHi - cLo
                        nBlks = len `quotient` blkE0
                        blkEnd = cLo + nBlks * blkE0
                        rR = fromVoidPtr (toVoidPtr rP) :: e0 (Ptr r)
                    withStackBytes (blkN * sizeOf (undefined :: r)) $ \yReRaw ->
                      withStackBytes (blkN * sizeOf (undefined :: r)) $ \yImRaw ->
                        withStackBytes (blkN * sizeOf (undefined :: r)) $ \aReRaw ->
                          withStackBytes (blkN * sizeOf (undefined :: r)) $ \aImRaw -> do
                            let yRe = fromVoidPtr (toVoidPtr yReRaw) :: e0 (Ptr r)
                                yIm = fromVoidPtr (toVoidPtr yImRaw) :: e0 (Ptr r)
                                aRe = fromVoidPtr (toVoidPtr aReRaw) :: e0 (Ptr r)
                                aIm = fromVoidPtr (toVoidPtr aImRaw) :: e0 (Ptr r)
                            rangeM 0 nBlks $ \bIdx -> do
                              let j0 = cLo + bIdx * blkE0
                              rangeM 0 (fromIntegral (blkN `div` vInt)) $ \q -> do
                                let off = q * vE0
                                vstore @m0 @e0 @v @r (ptrIndex yRe off) (vzero @e0 @v @r)
                                vstore @m0 @e0 @v @r (ptrIndex yIm off) (vzero @e0 @v @r)
                              rangeM 0 kE0 $ \k -> do
                                xr <- peekElemOff xReP k
                                xi <- peekElemOff xImP k
                                let xrV = vsplat @e0 @v @r xr
                                    xiV = vsplat @e0 @v @r xi
                                    kBase = k * aSK0
                                rangeHintM (LoopHint (Just 4) True 1) 0 blkE0 $ \t -> do
                                  let j = j0 + t
                                  (ar, aim) <-
                                    if blisInputIsContigPtr inB
                                      then do
                                        let ai = 2 * (kBase + j * aSN0)
                                        (,) <$> peekElemOff rR ai <*> peekElemOff rR (ai + 1)
                                      else do
                                        za <- readBLISInput inB wEnv rP (kBase + j * aSN0)
                                        pure (rePart za, imPart za)
                                  pokeElemOff aRe ar t
                                  pokeElemOff aIm aim t
                                rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral (blkN `div` vInt)) $ \q -> do
                                  let off = q * vE0
                                  yrV <- vload @m0 @e0 @v @r (ptrIndex yRe off)
                                  yiV <- vload @m0 @e0 @v @r (ptrIndex yIm off)
                                  arV <- vload @m0 @e0 @v @r (ptrIndex aRe off)
                                  aiV <- vload @m0 @e0 @v @r (ptrIndex aIm off)
                                  vstore @m0 @e0 @v @r (ptrIndex yRe off) (vfnma xiV aiV (vfma xrV arV yrV))
                                  vstore @m0 @e0 @v @r (ptrIndex yIm off) (vfma xiV arV (vfma xrV aiV yiV))
                              rangeHintM (LoopHint (Just 4) True 1) 0 blkE0 $ \t -> do
                                vr <- peekElemOff yRe t
                                vi <- peekElemOff yIm t
                                writeBLISOutput outC wEnv oP (mkComplex vr vi) ((j0 + t) * ySN0)
                            rangeM blkEnd cHi $ \j -> do
                              reAcc <- newRef 0
                              imAcc <- newRef 0
                              rangeHintM (LoopHint (Just 4) True 1) 0 kE0 $ \k -> do
                                xr <- peekElemOff xReP k
                                xi <- peekElemOff xImP k
                                (ar, aim) <-
                                  if blisInputIsContigPtr inB
                                    then do
                                      let ai = 2 * (k * aSK0 + j * aSN0)
                                      (,) <$> peekElemOff rR ai <*> peekElemOff rR (ai + 1)
                                    else do
                                      za <- readBLISInput inB wEnv rP (k * aSK0 + j * aSN0)
                                      pure (rePart za, imPart za)
                                cr <- readRef reAcc
                                ci <- readRef imAcc
                                writeRef reAcc (cr + xr * ar - xi * aim)
                                writeRef imAcc (ci + xr * aim + xi * ar)
                              finR <- readRef reAcc
                              finI <- readRef imAcc
                              writeBLISOutput outC wEnv oP (mkComplex finR finI) (j * ySN0)
        let packX xReBuf xImBuf = do
              let xSK0 = fromIntegral xSK :: e Int64
                  lR = fromVoidPtr (toVoidPtr lhsPtr) :: e (Ptr r)
              rangeHintM (LoopHint (Just 4) True 1) 0 (fromIntegral kDim) $ \k -> do
                (xr, xi) <-
                  if blisInputIsContigPtr inA
                    then do
                      let off = 2 * (k * xSK0)
                      (,) <$> peekElemOff lR off <*> peekElemOff lR (off + 1)
                    else do
                      zx <- readBLISInput inA envArgs0 lhsPtr (k * xSK0)
                      pure (rePart zx, imPart zx)
                pokeElemOff xReBuf xr k
                pokeElemOff xImBuf xi k
        if doPar
          then
            bdAcquireSharedPanel (bdsBase disp) 0 4096 kDim $ \xReBuf ->
              bdAcquireSharedPanel (bdsBase disp) 1 4096 kDim $ \xImBuf -> do
                bdLeadOnly (bdsBase disp) (packX xReBuf xImBuf)
                let grain = fromIntegral (max blkN (((nDim + numCores - 1) `div` numCores + blkN - 1) `div` blkN * blkN)) :: e Int64
                    pArgs = LACons xReBuf (LACons xImBuf (LACons rhsPtr (LACons outPtr envArgs0)))
                bdsRunRangeSIMDNoSync disp "tensor_blis_cgevm" 0 (fromIntegral nDim) grain pArgs $
                  \_ lo hi (LACons wXR (LACons wXI (LACons wR (LACons wO wEnv)))) ->
                    case shape of
                      BLISFloat16 -> runColsC wEnv wXR wXI wR wO lo hi
                      BLISFloat8 -> runColsC wEnv wXR wXI wR wO lo hi
                      BLISFloat4 -> runColsC wEnv wXR wXI wR wO lo hi
                      BLISDouble8 -> runColsC wEnv wXR wXI wR wO lo hi
                      BLISDouble4 -> runColsC wEnv wXR wXI wR wO lo hi
                      BLISDouble2 -> runColsC wEnv wXR wXI wR wO lo hi
          else
            bdLeadOnlyNoSync (bdsBase disp) $
              withPanelBuffer @r kDim $ \xReBuf ->
                withPanelBuffer @r kDim $ \xImBuf -> do
                  packX xReBuf xImBuf
                  runColsC envArgs0 xReBuf xImBuf rhsPtr outPtr 0 (fromIntegral nDim)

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
lowerBLISTraceSIMD usePar parThresh numCores nElems stride srcPtr dstPtr =
  lowerBLISTraceSIMDWithIO
    usePar
    parThresh
    numCores
    nElems
    stride
    LANil
    (BLISInputPtr Nothing)
    (BLISOutputPtr Nothing)
    srcPtr
    dstPtr

-- | Virtual-I\/O diagonal trace accumulation supporting virtual 'NFor' inputs
-- and fused output epilogues with zero intermediate buffer allocation.
lowerBLISTraceSIMDWithIO ::
  forall a envTs m e.
  (CmdParWorker m e, TensorScalar a) =>
  Bool ->
  Int ->
  Int ->
  Int ->
  Int ->
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerBLISTraceSIMDWithIO =
  lowerBLISTraceSIMDWithIODispatch (forkJoinBLISDispatch 1)

-- | Dispatch-parameterized variant of 'lowerBLISTraceSIMDWithIO'.
lowerBLISTraceSIMDWithIODispatch ::
  forall a envTs m e.
  (CmdParWorker m e, TensorScalar a) =>
  BLISDispatch m e ->
  Bool ->
  Int ->
  Int ->
  Int ->
  Int ->
  LocalArgs e envTs ->
  BLISInput envTs a ->
  BLISOutput envTs a ->
  e (Ptr a) ->
  e (Ptr a) ->
  m ()
lowerBLISTraceSIMDWithIODispatch disp _ _ _ nElems stride envArgs0 inSrc outDst srcPtr dstPtr =
  bdLeadOnlyNoSync disp $
    withJanusType @a @e $
      withJanusType @Int64 @e $ do
        let sE = fromIntegral stride :: e Int64
            nE = fromIntegral nElems :: e Int64
            goReal :: forall b. (TensorScalar b, Num (e b)) => BLISInput envTs b -> BLISOutput envTs b -> e (Ptr b) -> e (Ptr b) -> m ()
            goReal iS oD sP dP =
              withJanusType @b @e $ do
                a0 <- newRef 0
                a1 <- newRef 0
                a2 <- newRef 0
                a3 <- newRef 0
                let n4 = nE `quotient` 4
                    nMain = n4 * 4
                rangeHintM (LoopHint (Just 2) True 1) 0 n4 $ \q -> do
                  let i = q * 4
                  v0 <- readBLISInput iS envArgs0 sP (i * sE)
                  v1 <- readBLISInput iS envArgs0 sP ((i + 1) * sE)
                  v2 <- readBLISInput iS envArgs0 sP ((i + 2) * sE)
                  v3 <- readBLISInput iS envArgs0 sP ((i + 3) * sE)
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
                  v <- readBLISInput iS envArgs0 sP (i * sE)
                  readRef tot >>= \c -> writeRef tot (c + v)
                readRef tot >>= \v -> writeBLISOutput oD envArgs0 dP v 0
            goComplex ::
              forall r.
              (TensorScalar r, TensorScalar (Complex r), Num (e r), ExpComplex e r) =>
              BLISInput envTs (Complex r) ->
              BLISOutput envTs (Complex r) ->
              e (Ptr (Complex r)) ->
              e (Ptr (Complex r)) ->
              m ()
            goComplex iS oD sP dP =
              withJanusType @r @e $
                withJanusType @(Complex r) @e $ do
                  let sR = fromVoidPtr (toVoidPtr sP) :: e (Ptr r)
                  reRef <- newRef 0
                  imRef <- newRef 0
                  rangeHintM (LoopHint (Just 4) True 1) 0 nE $ \i -> do
                    (vr, vi) <-
                      if blisInputIsContigPtr iS
                        then do
                          let off = 2 * i * sE
                          (,) <$> peekElemOff sR off <*> peekElemOff sR (off + 1)
                        else do
                          z <- readBLISInput iS envArgs0 sP (i * sE)
                          pure (rePart z, imPart z)
                    readRef reRef >>= \c -> writeRef reRef (c + vr)
                    readRef imRef >>= \c -> writeRef imRef (c + vi)
                  finR <- readRef reRef
                  finI <- readRef imRef
                  writeBLISOutput oD envArgs0 dP (mkComplex finR finI) 0
        case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
          (Just Refl, _, _, _) -> goReal inSrc outDst srcPtr dstPtr
          (_, Just Refl, _, _) -> goReal inSrc outDst srcPtr dstPtr
          (_, _, Just Refl, _) -> goComplex @Float inSrc outDst srcPtr dstPtr
          (_, _, _, Just Refl) -> goComplex @Double inSrc outDst srcPtr dstPtr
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
  blisComplex4MMicroKernelOpt pV mr 2 4 kc actualM actualN packARe packAIm packBRe packBIm cTileR ldc wbMode

blisComplex4MMicroKernelOpt ::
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
  Int -> -- unrollK
  Int -> -- prefDist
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
blisComplex4MMicroKernelOpt pV mr unrollK prefDist kc actualM actualN packARe packAIm packBRe packBIm cTileR ldc wbMode =
  withJanusType @r @e $
    withJanusType @Int64 @e $
      let vInt = fromIntegral (natVal pV) :: Int
          wbTag = case wbMode of
            WBStore -> "st"
            WBAccumAdd -> "add"
            WBAccumSub -> "sub"
          ukKey = show ("c4m", typeRep (Proxy @r), vInt, mr, unrollK, prefDist, wbTag)
          ukHash = take 12 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack ukKey))))
          ukName = "blis_cuk_v" <> show vInt <> "_" <> show mr <> "_" <> wbTag <> "_" <> ukHash
       in emitLocalFunArgsM_
            ukName
            ( \_ (LACons fKc (LACons fM (LACons fN (LACons fARe (LACons fAIm (LACons fBRe (LACons fBIm (LACons fC (LACons fLdc LANil))))))))) ->
                blisComplex4MMicroKernelOptInline pV mr unrollK prefDist fKc fM fN fARe fAIm fBRe fBIm fC fLdc wbMode
            )
            (LACons kc (LACons actualM (LACons actualN (LACons packARe (LACons packAIm (LACons packBRe (LACons packBIm (LACons cTileR (LACons ldc LANil)))))))))

blisComplex4MMicroKernelOptInline ::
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
  Int ->
  Int ->
  Int ->
  e Int64 ->
  e Int64 ->
  e Int64 ->
  e (Ptr r) ->
  e (Ptr r) ->
  e (Ptr r) ->
  e (Ptr r) ->
  e (Ptr r) ->
  e Int64 ->
  WritebackMode ->
  m ()
blisComplex4MMicroKernelOptInline pV mr unrollK prefDist kc actualM actualN packARe packAIm packBRe packBIm cTileR ldc wbMode =
  withJanusType @r @e $
    withJanusType @Int64 @e $
      withJanusType @Bool @e $ do
        let vInt = fromIntegral (natVal pV) :: Int
            nr = 2 * vInt
            vE = fromIntegral vInt :: e Int64
            nrE = fromIntegral nr :: e Int64
            mrE = fromIntegral mr :: e Int64
            uK = max 1 (min 4 unrollK)
            pDistE = fromIntegral prefDist :: e Int64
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
        rangeHintM (LoopHint (if uK > 1 then Just uK else Nothing) True 1) 0 kc $ \k -> do
          when (prefDist > 0) $ do
            let kPref = k + pDistE
            prefetchRead 0 (ptrIndex packARe (kPref * mrE))
            prefetchRead 0 (ptrIndex packBRe (kPref * nrE))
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
-- and @StandardSR (Complex Double)@, supporting virtual 'NFor' leaf prologues
-- packed directly into tiny split @(pARe, pAIm)@ \/ @(pBRe, pBIm)@ panels and
-- direct L2 @cStage@ output epilogue draining.
runBLISComplexContract ::
  forall v r envTs m e.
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
  BLISDispatchSIMD m e ->
  BLISShape v r ->
  Bool ->
  Int ->
  Int ->
  Int ->
  Int ->
  Maybe CPUMicroSchedule ->
  IM.IntMap Int ->
  BinaryStepMeta ->
  LocalArgs e envTs ->
  BLISInput envTs (Complex r) ->
  BLISInput envTs (Complex r) ->
  BLISOutput envTs (Complex r) ->
  Int ->
  Int ->
  Int ->
  Int ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  e (Ptr (Complex r)) ->
  m ()
runBLISComplexContract disp shape usePar parThresh numCores l2Bytes l3Bytes mSched verts meta envArgs0 inA inB outC bDim mDim nDim kDim lhsPtr rhsPtr outPtr =
  withJanusType @r @e $
    withJanusType @(Complex r) @e $
      withJanusType @Int64 @e $ do
        let vInt = fromIntegral (natVal (Proxy @v)) :: Int
            nr = 2 * vInt
            elemBytes = sizeOf (undefined :: r)
            cElemBytes = 2 * elemBytes
            isAvx512 = vInt * elemBytes >= 64
            maxComplexMr = if isAvx512 then 6 else if vInt >= 8 then 3 else 2
            headMaybe [] = Nothing
            headMaybe (x : _) = Just x
            mrSched = case mSched >>= headMaybe . cmsRegTile of
              Just r | r >= 1 -> min maxComplexMr r
              _ -> maxComplexMr
            mr = min mrSched (max 1 mDim)
            kcRaw = case mSched >>= headMaybe . cmsTileL1 of
              Just x | x >= 8 -> x
              _ -> 128
            kc = min kDim (max 8 (min 192 kcRaw))
            mcRaw = case mSched >>= headMaybe . cmsTileL2 of
              Just x | x >= mr -> x
              _ -> 64
            mcMaxL2 = min 192 (max mr ((((l2Bytes `div` 2) `div` max 1 (kc * cElemBytes)) `div` mr) * mr))
            mc = min mDim (max mr (min mcMaxL2 ((max mr mcRaw `div` mr) * mr)))
            ncRaw = case mSched >>= headMaybe . cmsTileL3 of
              Just x | x >= nr -> x
              _ -> 128
            ncMaxL3 = max nr ((((l3Bytes `div` 2) `div` max 1 (kc * cElemBytes)) `div` nr) * nr)
            nc = min nDim (max nr (min ncMaxL3 ((max nr ncRaw `div` nr) * nr)))
            mcPad = ((mc + mr - 1) `div` mr) * mr
            ncPad = ((nc + nr - 1) `div` nr) * nr
            nMcTiles = (mDim + mc - 1) `div` mc
            nNcTiles = (nDim + nc - 1) `div` nc
            nKcTiles = (kDim + kc - 1) `div` kc
            lhsStrides = computeAxisStrides verts (bsLhsLabels meta)
            rhsStrides = computeAxisStrides verts (bsRhsLabels meta)
            outStrides = computeAxisStrides verts (bsOutLabels meta)
            unrollK = case mSched >>= lookup 3 . cmsUnroll of
              Just u -> max 1 (min 4 u)
              Nothing -> 2
            prefDist = maybe 4 cmsPrefetchDist mSched
            schedDisablesPar = fmap cmsParallelAxes mSched == Just []
            schedGrain = maybe 0 cmsGrainSize mSched
            totalJobs = bDim * nMcTiles
            doPar = not schedDisablesPar && usePar && numCores >= 2 && bDim * mDim * nDim * kDim >= max 4096 (parThresh * 4) && totalJobs >= 2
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
              LocalArgs e0 envTs ->
              e0 (Ptr (Complex r)) ->
              e0 (Ptr (Complex r)) ->
              e0 (Ptr (Complex r)) ->
              e0 Int64 ->
              e0 Int64 ->
              m0 ()
            runJobs wEnv lP rP oP jobLo jobHi =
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
                                    -- Pack A (pointer or virtual prologue) into split (pARe, pAIm)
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
                                                z <- readBLISInput inA wEnv lP off
                                                pokeElemOff pARe (rePart z) (dstBase + rE)
                                                pokeElemOff pAIm (imPart z) (dstBase + rE)
                                            )
                                            ( do
                                                pokeElemOff pARe 0 (dstBase + rE)
                                                pokeElemOff pAIm 0 (dstBase + rE)
                                            )
                                    -- Pack B (pointer or virtual prologue) into split (pBRe, pBIm)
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
                                                z <- readBLISInput inB wEnv rP off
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
                                              blisComplex4MMicroKernelOpt (Proxy @v) mr unrollK prefDist curKc curMr curNr aReP aImP bReP bImP cTile curNc wb
                                    if nKcTiles == 1
                                      then runMicro WBStore
                                      else ifThenElseM_ (pcIdx `eq` 0) (runMicro WBStore) (runMicro WBAccumAdd)
                                  rangeM 0 curMc $ \r ->
                                    rangeM 0 curNc $ \c -> do
                                      vr <- peekElemOff cStage (2 * (r * curNc + c))
                                      vi <- peekElemOff cStage (2 * (r * curNc + c) + 1)
                                      let outOff =
                                            cBatchOff
                                              + linearizeComposite verts (bsM meta) outStrides (i0 + r)
                                              + linearizeComposite verts (bsN meta) outStrides (j0 + c)
                                      writeBLISOutput outC wEnv oP (mkComplex vr vi) outOff
        if doPar
          then do
            let grainDef = max 1 ((totalJobs + numCores - 1) `div` numCores)
                grain = fromIntegral (if schedGrain > 0 then min grainDef schedGrain else grainDef) :: e Int64
                args = LACons lhsPtr (LACons rhsPtr (LACons outPtr envArgs0))
            bdsRunRangeSIMDNoSync disp "tensor_blis_cgemm" 0 (fromIntegral totalJobs) grain args $
              \_ lo hi (LACons wL (LACons wR (LACons wO wEnv))) ->
                case shape of
                  BLISFloat16 -> runJobs wEnv wL wR wO lo hi
                  BLISFloat8 -> runJobs wEnv wL wR wO lo hi
                  BLISFloat4 -> runJobs wEnv wL wR wO lo hi
                  BLISDouble8 -> runJobs wEnv wL wR wO lo hi
                  BLISDouble4 -> runJobs wEnv wL wR wO lo hi
                  BLISDouble2 -> runJobs wEnv wL wR wO lo hi
          else bdLeadOnlyNoSync (bdsBase disp) (runJobs envArgs0 lhsPtr rhsPtr outPtr 0 (fromIntegral totalJobs))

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
      let vInt = fromIntegral (natVal pV) :: Int
          wbTag = case wbMode of
            WBStore -> "st"
            WBAccumAdd -> "add"
            WBAccumSub -> "sub"
          ukKey = show ("mode", typeRep (Proxy @a), vInt, mr, wbTag)
          ukHash = take 12 (BS8.unpack (B16.encode (SHA256.hash (BS8.pack ukKey))))
          ukName = "blis_muk_v" <> show vInt <> "_" <> show mr <> "_" <> wbTag <> "_" <> ukHash
       in emitLocalFunArgsM_
            ukName
            ( \_ (LACons fKc (LACons fM (LACons fN (LACons fA (LACons fB (LACons fC (LACons fLdc LANil))))))) ->
                blisSimdMicroKernelModeInline pV mr fKc fM fN fA fB fC fLdc wbMode
            )
            (LACons kc (LACons actualM (LACons actualN (LACons packA (LACons packB (LACons cTilePtr (LACons ldc LANil)))))))

blisSimdMicroKernelModeInline ::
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
blisSimdMicroKernelModeInline pV mr kc actualM actualN packA packB cTilePtr ldc wbMode =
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
blisGemmUpdateSIMD = blisGemmUpdateSIMDWithBounds (Nothing, Nothing, Nothing)

-- | Variant of 'blisGemmUpdateSIMD' accepting optional static upper bounds
-- @(mMaxM, mMaxN, mMaxK)@ to statically prune unreachable parallel worker TUs
-- and shrink L2\/L3 packing panel allocations for small matrices.
blisGemmUpdateSIMDWithBounds ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  (Maybe Int, Maybe Int, Maybe Int) ->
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
blisGemmUpdateSIMDWithBounds bounds usePar numCores0 =
  blisGemmUpdateSIMDWithBoundsDispatch (forkJoinBLISDispatchSIMD (max 1 numCores0)) bounds usePar numCores0

-- | Dispatch-parameterized variant of 'blisGemmUpdateSIMDWithBounds'.
blisGemmUpdateSIMDWithBoundsDispatch ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  BLISDispatchSIMD m e ->
  (Maybe Int, Maybe Int, Maybe Int) ->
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
blisGemmUpdateSIMDWithBoundsDispatch disp bounds usePar numCores0 vwHint transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc =
  let numCores = max 1 numCores0
   in case (eqT @a @Float, eqT @a @Double, eqT @a @(Complex Float), eqT @a @(Complex Double)) of
        (Just Refl, _, _, _) ->
          if vwHint >= 16
            then runStridedReal disp BLISFloat16 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
            else
              if vwHint >= 8
                then runStridedReal disp BLISFloat8 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
                else runStridedReal disp BLISFloat4 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
        (_, Just Refl, _, _) ->
          if vwHint >= 8
            then runStridedReal disp BLISDouble8 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
            else
              if vwHint >= 4
                then runStridedReal disp BLISDouble4 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
                else runStridedReal disp BLISDouble2 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
        (_, _, Just Refl, _) ->
          if vwHint >= 16
            then runStridedComplex disp BLISFloat16 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
            else
              if vwHint >= 8
                then runStridedComplex disp BLISFloat8 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
                else runStridedComplex disp BLISFloat4 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
        (_, _, _, Just Refl) ->
          if vwHint >= 8
            then runStridedComplex disp BLISDouble8 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
            else
              if vwHint >= 4
                then runStridedComplex disp BLISDouble4 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
                else runStridedComplex disp BLISDouble2 bounds usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc
        _ -> bdLeadOnlyNoSync (bdsBase disp) (blisGemmUpdateGeneric transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc)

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
  BLISDispatchSIMD m e ->
  BLISShape v a ->
  (Maybe Int, Maybe Int, Maybe Int) ->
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
runStridedReal disp shape (mMaxM, mMaxN, mMaxK) usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc =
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
            effMcPad = maybe mcPad (\mm -> ((max 1 (min mc mm) + mr - 1) `div` mr) * mr) mMaxM
            effNcPad = maybe ncPad (\nn -> ((max 1 (min nc nn) + nr - 1) `div` nr) * nr) mMaxN
            effKc = maybe kc (max 1 . min kc) mMaxK
            singleKcTile = maybe False (<= kc) mMaxK
            blisShapeTag :: forall w b. BLISShape w b -> String
            blisShapeTag = \case
              BLISFloat16 -> "f16"
              BLISFloat8 -> "f8"
              BLISFloat4 -> "f4"
              BLISDouble8 -> "d8"
              BLISDouble4 -> "d4"
              BLISDouble2 -> "d2"
            blisTransTag = \case NoTrans -> "N"; Trans -> "T"; ConjTrans -> "H"
            blisWBTag = \case WBStore -> "st"; WBAccumAdd -> "add"; WBAccumSub -> "sub"
            blisHelperName =
              "blis_gemm_"
                <> blisShapeTag shape
                <> "_"
                <> blisTransTag transA
                <> blisTransTag transB
                <> "_"
                <> blisWBTag wbMode
                <> (if singleKcTile then "_k1" else "_km")
                <> "_p"
                <> show effMcPad
                <> "x"
                <> show effNcPad
                <> "x"
                <> show effKc
                <> "_s"
                <> show panelStackLim
            canParStatic =
              usePar
                && numCores >= 2
                && maybe True (> mc) mMaxM
                && maybe True (>= 16384) ((\mm nn kk -> mm * nn * kk) <$> mMaxM <*> mMaxN <*> mMaxK)
            panelStackLim = (if canParStatic || bdIsCoopGrid (bdsBase disp) then 4096 else 16384) :: Int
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
                  withPanelBufferWithLimit @a panelStackLim (effMcPad * effKc) $ \packA ->
                    withPanelBufferWithLimit @a panelStackLim (effKc * effNcPad) $ \packB ->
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
                              WBStore | singleKcTile -> emit WBStore
                              WBStore -> ifThenElseM_ (pcIdx `eq` 0) (emit WBStore) (emit WBAccumAdd)
                              WBAccumAdd -> emit WBAccumAdd
                              WBAccumSub -> emit WBAccumSub
            runMcSliceOut ::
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
            runMcSliceOut aP wLda bP wLdb cP wLdc wM wN wK icLo icHi =
              withJanusType @a @e0 $
                withJanusType @Int64 @e0 $
                  emitLocalFunArgsM_
                    blisHelperName
                    ( \_ (LACons fA (LACons fLA (LACons fB (LACons fLB (LACons fC (LACons fLC (LACons fM (LACons fN (LACons fK (LACons fLo (LACons fHi LANil))))))))))) ->
                        runMcSlice fA fLA fB fLB fC fLC fM fN fK fLo fHi
                    )
                    (LACons aP (LACons wLda (LACons bP (LACons wLdb (LACons cP (LACons wLdc (LACons wM (LACons wN (LACons wK (LACons icLo (LACons icHi LANil)))))))))))
        whenM_ ((mE `gt` 0) `land` (nE `gt` 0) `land` (kE `gt` 0)) $ do
          if canParStatic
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
                    bdsRunRangeSIMDNoSync disp "tensor_blis_sgemm_upd" 0 nMcTiles grain pArgs $
                      \_ lo hi (LACons wA (LACons wLA (LACons wB (LACons wLB (LACons wC (LACons wLC (LACons wM (LACons wN (LACons wK LANil))))))))) ->
                        case shape of
                          BLISFloat16 -> runMcSliceOut wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISFloat8 -> runMcSliceOut wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISFloat4 -> runMcSliceOut wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISDouble8 -> runMcSliceOut wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISDouble4 -> runMcSliceOut wA wLA wB wLB wC wLC wM wN wK lo hi
                          BLISDouble2 -> runMcSliceOut wA wLA wB wLB wC wLC wM wN wK lo hi
                )
                (bdLeadOnlyNoSync (bdsBase disp) (runMcSliceOut aPtr lda bPtr ldb cPtr ldc mE nE kE 0 nMcTiles))
            else bdLeadOnlyNoSync (bdsBase disp) (runMcSliceOut aPtr lda bPtr ldb cPtr ldc mE nE kE 0 nMcTiles)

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
  BLISDispatchSIMD m e ->
  BLISShape v r ->
  (Maybe Int, Maybe Int, Maybe Int) ->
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
runStridedComplex disp shape (mMaxM, mMaxN, mMaxK) usePar numCores transA transB wbMode mE nE kE aPtr lda bPtr ldb cPtr ldc =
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
              effMcPad = maybe mcPad (\mm -> ((max 1 (min mc mm) + mr - 1) `div` mr) * mr) mMaxM
              effNcPad = maybe ncPad (\nn -> ((max 1 (min nc nn) + nr - 1) `div` nr) * nr) mMaxN
              effKc = maybe kc (max 1 . min kc) mMaxK
              canParStatic =
                usePar
                  && numCores >= 2
                  && maybe True (> mc) mMaxM
                  && maybe True (>= 8192) ((\mm nn kk -> mm * nn * kk) <$> mMaxM <*> mMaxN <*> mMaxK)
              panelStackLim = (if canParStatic || bdIsCoopGrid (bdsBase disp) then 4096 else 16384) :: Int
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
                    withPanelBufferWithLimit @r panelStackLim (effMcPad * effKc) $ \pARe ->
                      withPanelBufferWithLimit @r panelStackLim (effMcPad * effKc) $ \pAIm ->
                        withPanelBufferWithLimit @r panelStackLim (effKc * effNcPad) $ \pBRe ->
                          withPanelBufferWithLimit @r panelStackLim (effKc * effNcPad) $ \pBIm ->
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
                                    WBStore | maybe False (<= kc) mMaxK -> emit WBStore
                                    WBStore -> ifThenElseM_ (pcIdx `eq` 0) (emit WBStore) (emit WBAccumAdd)
                                    WBAccumAdd -> emit WBAccumAdd
                                    WBAccumSub -> emit WBAccumSub
              runMcSliceCOut ::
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
              runMcSliceCOut aR wLda bR wLdb cR wLdc wM wN wK icLo icHi =
                let cShapeTag :: forall w b. BLISShape w b -> String
                    cShapeTag = \case
                      BLISFloat16 -> "cf16"
                      BLISFloat8 -> "cf8"
                      BLISFloat4 -> "cf4"
                      BLISDouble8 -> "cd8"
                      BLISDouble4 -> "cd4"
                      BLISDouble2 -> "cd2"
                    cTransTag = \case NoTrans -> "N"; Trans -> "T"; ConjTrans -> "H"
                    cWBTag = \case WBStore -> "st"; WBAccumAdd -> "add"; WBAccumSub -> "sub"
                    cSingleKc = maybe False (<= kc) mMaxK
                    cHelperName =
                      "blis_cgemm_"
                        <> cShapeTag shape
                        <> "_"
                        <> cTransTag transA
                        <> cTransTag transB
                        <> "_"
                        <> cWBTag wbMode
                        <> (if cSingleKc then "_k1" else "_km")
                        <> "_p"
                        <> show effMcPad
                        <> "x"
                        <> show effNcPad
                        <> "x"
                        <> show effKc
                        <> "_s"
                        <> show panelStackLim
                 in withJanusType @r @e0 $
                      withJanusType @Int64 @e0 $
                        emitLocalFunArgsM_
                          cHelperName
                          ( \_ (LACons fA (LACons fLA (LACons fB (LACons fLB (LACons fC (LACons fLC (LACons fM (LACons fN (LACons fK (LACons fLo (LACons fHi LANil))))))))))) ->
                              runMcSliceC fA fLA fB fLB fC fLC fM fN fK fLo fHi
                          )
                          (LACons aR (LACons wLda (LACons bR (LACons wLdb (LACons cR (LACons wLdc (LACons wM (LACons wN (LACons wK (LACons icLo (LACons icHi LANil)))))))))))
          whenM_ ((mE `gt` 0) `land` (nE `gt` 0) `land` (kE `gt` 0)) $ do
            if canParStatic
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
                      bdsRunRangeSIMDNoSync disp "tensor_blis_cgemm_upd" 0 nMcTiles grain pArgs $
                        \_ lo hi (LACons wA (LACons wLA (LACons wB (LACons wLB (LACons wC (LACons wLC (LACons wM (LACons wN (LACons wK LANil))))))))) ->
                          case shape of
                            BLISFloat16 -> runMcSliceCOut wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISFloat8 -> runMcSliceCOut wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISFloat4 -> runMcSliceCOut wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISDouble8 -> runMcSliceCOut wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISDouble4 -> runMcSliceCOut wA wLA wB wLB wC wLC wM wN wK lo hi
                            BLISDouble2 -> runMcSliceCOut wA wLA wB wLB wC wLC wM wN wK lo hi
                  )
                  (bdLeadOnlyNoSync (bdsBase disp) (runMcSliceCOut aRP lda bRP ldb cRP ldc mE nE kE 0 nMcTiles))
              else bdLeadOnlyNoSync (bdsBase disp) (runMcSliceCOut aRP lda bRP ldb cRP ldc mE nE kE 0 nMcTiles)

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
blisSyrkUpdateSIMD = blisSyrkUpdateSIMDWithBounds (Nothing, Nothing)

-- | Variant of 'blisSyrkUpdateSIMD' accepting optional static upper bounds
-- @(mMaxN, mMaxK)@ to prune dead parallel worker TUs and shrink panel buffers.
blisSyrkUpdateSIMDWithBounds ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  (Maybe Int, Maybe Int) ->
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
blisSyrkUpdateSIMDWithBounds bounds usePar numCores =
  blisSyrkUpdateSIMDWithBoundsDispatch (forkJoinBLISDispatchSIMD (max 1 numCores)) bounds usePar numCores

-- | Dispatch-parameterized variant of 'blisSyrkUpdateSIMDWithBounds'.
blisSyrkUpdateSIMDWithBoundsDispatch ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  BLISDispatchSIMD m e ->
  (Maybe Int, Maybe Int) ->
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
blisSyrkUpdateSIMDWithBoundsDispatch disp (mMaxN, mMaxK) usePar numCores vwHint uplo transA wbMode nE kE aPtr lda cPtr ldc =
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
          subBounds = (Just (maybe (fromIntegral nb) (min (fromIntegral nb)) mMaxN), mMaxN, mMaxK)
      rangeM 0 nBlks $ \bi -> do
        let i0 = bi * nbE
            curI = minI nbE (nE - i0)
            aI = aBlockPtr i0
        -- Diagonal triangle block
        bdLeadOnlyNoSync (bdsBase disp) $
          blisSyrkUpdateGeneric uplo transA wbMode curI kE aI lda (ptrIndex cPtr (i0 * ldc + i0)) ldc
        -- Strictly off-diagonal rectangular panels via full BLIS SIMD GEMM!
        case uplo of
          LowerTri ->
            whenM_ (i0 `gt` 0) $
              blisGemmUpdateSIMDWithBoundsDispatch disp subBounds usePar numCores vwHint t1 t2 wbMode curI i0 kE aI lda aPtr lda (ptrIndex cPtr (i0 * ldc)) ldc
          UpperTri -> do
            let j0 = i0 + curI
                remN = nE - j0
            whenM_ (remN `gt` 0) $
              blisGemmUpdateSIMDWithBoundsDispatch disp subBounds usePar numCores vwHint t1 t2 wbMode curI remN kE aI lda (aBlockPtr j0) lda (ptrIndex cPtr (i0 * ldc + j0)) ldc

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
blisSyr2kUpdateSIMD usePar numCores =
  blisSyr2kUpdateSIMDDispatch (forkJoinBLISDispatchSIMD (max 1 numCores)) usePar numCores

-- | Dispatch-parameterized variant of 'blisSyr2kUpdateSIMD'.
blisSyr2kUpdateSIMDDispatch ::
  forall a m e.
  (CmdParSIMDWorker m e, TensorScalar a) =>
  BLISDispatchSIMD m e ->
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
blisSyr2kUpdateSIMDDispatch disp usePar numCores vwHint uplo wbMode nE kE aPtr lda bPtr ldb cPtr ldc =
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
            subBounds = (Just (fromIntegral nb), Nothing, Nothing)
        bdLeadOnlyNoSync (bdsBase disp) $
          blisSyr2kUpdateGeneric uplo wbMode curI kE aI lda bI ldb (ptrIndex cPtr (i0 * ldc + i0)) ldc
        case uplo of
          LowerTri ->
            whenM_ (i0 `gt` 0) $ do
              let cBlk = ptrIndex cPtr (i0 * ldc)
              blisGemmUpdateSIMDWithBoundsDispatch disp subBounds usePar numCores vwHint NoTrans ConjTrans wbMode curI i0 kE aI lda bPtr ldb cBlk ldc
              blisGemmUpdateSIMDWithBoundsDispatch disp subBounds usePar numCores vwHint NoTrans ConjTrans wb2 curI i0 kE bI ldb aPtr lda cBlk ldc
          UpperTri -> do
            let j0 = i0 + curI
                remN = nE - j0
            whenM_ (remN `gt` 0) $ do
              let cBlk = ptrIndex cPtr (i0 * ldc + j0)
              blisGemmUpdateSIMDWithBoundsDispatch disp subBounds usePar numCores vwHint NoTrans ConjTrans wbMode curI remN kE aI lda (ptrIndex bPtr (j0 * ldb)) ldb cBlk ldc
              blisGemmUpdateSIMDWithBoundsDispatch disp subBounds usePar numCores vwHint NoTrans ConjTrans wb2 curI remN kE bI ldb (ptrIndex aPtr (j0 * lda)) lda cBlk ldc
