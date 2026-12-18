{-# OPTIONS_GHC -Wno-unused-imports #-}

-- |
-- Module      : Janus.Tutorial.SIMD
-- Description : Portable explicit SIMD, SLEEF vector math, and ISPC-style SPMD-on-SIMD
--
-- Previous: "Janus.Tutorial.Control" | Next: "Janus.Tutorial.Data"
--
-- Janus offers two complementary layers of data-parallelism:
--
-- 1. __Explicit Portable SIMD__ ("Janus.Expression.SIMD" and
--    "Janus.Command.Parallel.SIMD"): direct access to typed vector registers
--    ('SIMDVector'), masks ('SIMDMask'), masked loads\/gathers, shuffles,
--    horizontal reductions, SLEEF transcendentals, and multi-register 'Wide'
--    unrolling—running identically across host FFI, pure CPU emulation
--    ('Janus.Backend.C.CUDA.CUDAIO' \/ 'Janus.Backend.C.CUDA.CUDADejaFu'),
--    x86-64 SSE2\/AVX2\/AVX-512 C codegen, and CUDA per-thread vector types.
-- 2. __SPMD-on-SIMD__ ("Janus.SPMD"): an ISPC-inspired execution transformer
--    @('SPMDM' n m e, 'SPMD' n e)@ that implements 'ExpJanus' and 'CmdJanus'
--    directly. Write ordinary scalar-looking loops, branches, and data
--    structures, and execute them lock-step across @n@ SIMD lanes with
--    automatic divergence masking, safe masked division, and one-pass affine
--    alignment inference.
module Janus.Tutorial.SIMD
  ( -- * 1. Explicit Portable SIMD (Vectors, Masks, Memory, & Wide)
    -- $explicit_simd

    -- * 2. SLEEF Vector Transcendentals & Parallel SIMD Loops
    -- $sleef_parallel

    -- * 3. SPMD-on-SIMD: Scalar Code Across Vector Lanes
    -- $spmd_basics

    -- * 4. Affine Alignment, Horizontal Reductions, & Target-Optimal Strip-Mining
    -- $spmd_optimal
  )
where

import Janus.Backend.C (withJanusC)
import Janus.Backend.C.LinuxX86_64 (LinuxX86_64, LinuxX86_64CCSE, LinuxX86_64CMCSE)
import Janus.Backend.C.Target (withHostX86Features, x86AVX2, x86Baseline)
import Janus.Command.Parallel.SIMD (CPUSIMDCaps, CmdParSIMD (..), CmdParSIMDWorker)
import Janus.Constraints (CmdJanus, ExpJanus)
import Janus.Expression.Integral (quotient, remainder)
import Janus.Expression.SIMD
  ( CmdSIMDMem (..),
    ExpSIMD (..),
    ExpSIMDArith (..),
    ExpSIMDBits (..),
    ExpSIMDCast (..),
    ExpSIMDCmp (..),
    ExpSIMDDot (..),
    ExpSIMDFloat (..),
    ExpSIMDMask (..),
    ExpSIMDReduce (..),
    ExpSIMDSat (..),
    ExpSIMDShuffle (..),
    ExpSIMDSplit (..),
    ExpSIMDVec (..),
    HostSIMDValue (..),
    SIMDShape,
    Wide (..),
    wideTreeReduce,
  )
import Janus.SPMD
  ( CmdOptimalGang (..),
    HostSPMDValue (..),
    SPMD (..),
    SPMDM (..),
    batchTensors,
    foldForeachOptimalTensorM,
    foreachOptimal0M,
    foreachOptimalTensorM,
    gangAny,
    gangReduceAdd,
    liftTensor,
    programCount,
    programIndex,
    runSPMD,
    runSPMDM,
    spmdReduceAdd,
    uniform,
    withSPMD,
  )

-- $setup
-- >>> :set -XDataKinds -XFlexibleContexts -XGADTs -XRankNTypes -XScopedTypeVariables -XTypeApplications -XTypeOperators
-- >>> import Data.Functor.Identity (Identity (..))
-- >>> import Data.Int (Int32, Int64)
-- >>> import Data.List (isInfixOf)
-- >>> import Data.Proxy (Proxy (..))
-- >>> import Foreign.Marshal.Array (peekArray, withArray)
-- >>> import Foreign.Ptr (Ptr)
-- >>> import Janus
-- >>> import Janus.Backend.C (showJanusCWith, withJanusC)
-- >>> import Janus.Backend.C.Build (defaultCBuildConfig)
-- >>> import Janus.Backend.C.LinuxX86_64 (LinuxX86_64, LinuxX86_64CCSE, LinuxX86_64CMCSE)
-- >>> import Janus.Backend.C.Target (withHostX86Features, x86AVX2, x86Baseline)
-- >>> import Janus.Command.Cond (CmdCond, ifThenElseM_)
-- >>> import qualified Janus.Command.Memory as M
-- >>> import Janus.Command.Parallel (ParallelDejaFu (..), ParallelDejaFuM, runParallelDejaFuM)
-- >>> import Janus.Command.Parallel.SIMD (CmdParSIMD (..))
-- >>> import Janus.Command.Range (rangeM)
-- >>> import Janus.Command.Ref (CmdRef, modifyRef, newRef, readRef, writeRef)
-- >>> import Janus.Command.While (CmdWhile, whileM)
-- >>> import Janus.Data.Tensor (Tensor (..), readTensor, reifyTensorBounds, writeTensor)
-- >>> import Janus.Expression.Bool (ExpBool, false)
-- >>> import Janus.Expression.Cast (toIntegral)
-- >>> import Janus.Expression.Cond (ExpCond, ifThenElse)
-- >>> import Janus.Expression.Integral (ExpIntegral, quotient)
-- >>> import Janus.Expression.Math (fma, hypot)
-- >>> import Janus.Expression.Ord (ExpOrd, gt, lt)
-- >>> import Janus.Expression.SIMD (CmdSIMDMem (..), ExpSIMD (..), ExpSIMDArith (..), ExpSIMDCast (..), ExpSIMDCmp (..), ExpSIMDFloat (..), ExpSIMDMask (..), ExpSIMDReduce (..), ExpSIMDShuffle (..), ExpSIMDVec (..), HostSIMDValue (..))
-- >>> import Janus.SPMD (CmdOptimalGang, HostSPMDValue (..), SPMD, SPMDM, foldForeachOptimalTensorM, foreachOptimalTensorM, gangReduceAdd, liftTensor, programIndex, runSPMDM, uniform)

-- $explicit_simd
-- 'ExpSIMD' introduces two backend-specialized associated data families:
-- @'SIMDVector' e n a@ and @'SIMDMask' e n a@, validated by @'SIMDShape' n a@
-- across 10 hardware scalar types (@Int8..Int64@, @Word8..Word64@, @Float@,
-- @Double@) and register widths from 32-bit up to 512-bit (AVX-512).
--
-- Capabilities are decomposed into focused classes:
--
-- * Construction & masks: 'ExpSIMDVec' ('vzero', 'vsplat', 'viota',
--   'vextractLane', 'vinsertLane'), 'ExpSIMDMask' ('vselect', 'mmovemask',
--   'mpopcount', 'mfirstTrue', 'mallOf', 'manyOf'), 'ExpSIMDCmp' ('veq',
--   'vlt', ...).
-- * Arithmetic & bitwise: 'ExpSIMDArith' (+ lifted 'Num'), 'ExpSIMDSat'
--   (saturating ops), 'ExpSIMDFloat' ('vfma', 'vsqrt', 'vroundNearest' +
--   'Fractional'\/'Floating'), 'ExpSIMDBits'.
-- * Rearrangement & reductions: 'ExpSIMDShuffle' ('vshuffleLanes',
--   'vpermuteVar', 'vzipLo'\/'vzipHi'), 'ExpSIMDSplit' ('vsplit'\/'vconcat'),
--   'ExpSIMDReduce' ('vreduceAdd', 'vreduceMin', 'vreduceMax'), 'ExpSIMDDot'
--   ('vdp4aS', 'vsad8'), 'ExpSIMDCast' ('vbitcast', 'vcvt', 'vnarrowSat').
-- * Memory & unrolling: 'CmdSIMDMem' ('vload', 'vloadAligned', 'vstore',
--   'vloadMasked', 'vstoreMasked', 'vgather', 'vgatherMasked') and 'Wide' for
--   fixed-multiplicity multi-register unrolling.
--
-- Here is a portable 4-lane masked FMA + ReLU transform with horizontal
-- sum reduction—identical on host FFI (@IO@\/@Identity@) and compiled
-- @LinuxX86_64@ C:
--
-- >>> :{
-- let simdFmaRelu4 ::
--       forall m e.
--       ( CmdJanus m e,
--         ExpSIMDVec e 4 Float,
--         ExpSIMDVec e 4 Int32,
--         ExpSIMDCmp e 4 Int32,
--         ExpSIMDCmp e 4 Float,
--         ExpSIMDMask e 4 Int32,
--         ExpSIMDMask e 4 Float,
--         ExpSIMDArith e 4 Int32,
--         ExpSIMDArith e 4 Float,
--         ExpSIMDFloat e 4 Float,
--         ExpSIMDReduce e 4 Float,
--         ExpSIMDCast e,
--         CmdSIMDMem m e 4 Float
--       ) =>
--       e Int32 -> e Float -> e (Ptr Float) -> e (Ptr Float) -> e (Ptr Float) -> m (e Float)
--     simdFmaRelu4 n alpha px py pout = do
--       let lanes = viota @e @4 @Int32
--           inBoundsInt = lanes `vlt` vsplat n
--           inBoundsVec :: e (SIMDVector e 4 Float)
--           inBoundsVec = vbitcast (vselect inBoundsInt (vsplat (-1 :: e Int32)) (vsplat 0))
--           inBoundsMask = inBoundsVec `vne` vzero
--       vx <- vloadMasked inBoundsMask vzero px
--       vy <- vloadMasked inBoundsMask vzero py
--       let z = vfma (vsplat alpha) vx vy
--           clipped = vselect (z `vlt` vzero) vzero z
--       vstoreMasked inBoundsMask pout clipped
--       pure (vreduceAdd clipped)
-- :}
--
-- >>> :{
-- withArray ([-2.0, 1.0, 3.0, 99.0] :: [Float]) $ \px ->
--   withArray ([1.0, 2.0, -1.0, 99.0] :: [Float]) $ \py ->
--     withArray ([0, 0, 0, 0] :: [Float]) $ \pout -> do
--       sIO <- runIdentity <$> simdFmaRelu4 @IO @Identity 3 2.0 (Identity px) (Identity py) (Identity pout)
--       outIO <- peekArray 4 pout
--       sC <- withJanusC defaultCBuildConfig (simdFmaRelu4 @LinuxX86_64CMCSE @LinuxX86_64CCSE) (\f -> f 3 2.0 px py pout)
--       outC <- peekArray 4 pout
--       pure (sIO, outIO, sIO == sC && outIO == outC)
-- :}
-- (9.0,[0.0,4.0,5.0,0.0],True)

-- $sleef_parallel
-- === SLEEF Vector Transcendentals
--
-- 'Floating' and 'Janus.Expression.Math.Hypot' on @'SIMDVector'@ emit calls to
-- @\<sleef.h\>@ on @LinuxX86_64@ (automatically choosing @sse2@, @sse4@,
-- @avx@, or @avx2@ suffixes from 'Janus.Backend.C.Target.X86Features' and
-- splitting 512-bit vectors into two 256-bit SLEEF calls), and per-lane device
-- math on CUDA.
--
-- Compare generated SLEEF calls across ISA targets using 'showJanusCWith':
--
-- >>> :{
-- let vecMath :: (Floating v) => v -> v -> v
--     vecMath x y = sin x + exp (y * 0.5)
-- :}
--
-- >>> let srcSSE2 = showJanusCWith @LinuxX86_64 x86Baseline "vec_math" (vecMath @(LinuxX86_64CCSE (SIMDVector LinuxX86_64CCSE 8 Float)))
-- >>> let srcAVX2 = showJanusCWith @LinuxX86_64 x86AVX2     "vec_math" (vecMath @(LinuxX86_64CCSE (SIMDVector LinuxX86_64CCSE 8 Float)))
-- >>> ("Sleef_expf4_u10sse2" `isInfixOf` srcSSE2, "Sleef_expf8_u10avx2" `isInfixOf` srcAVX2)
-- (True,True)
--
-- === Multi-Threaded Parallel SIMD Loops (@CmdParSIMD@)
--
-- 'parallelForRangeSIMDM' ("Janus.Command.Parallel.SIMD") gives each parallel
-- worker full 128\/256\/512-bit floating-point SIMD capabilities ('CPUSIMDCaps'),
-- running across 'IO', 'ParallelDejaFuM', and Argobots @LinuxX86_64@ C:
--
-- >>> :{
-- let parSimdScale ::
--       (CmdJanus m e, CmdParSIMD m e) =>
--       e Int64 -> e Float -> e (Ptr Float) -> m ()
--     parSimdScale nVecs alpha ptr =
--       parallelForRangeSIMDM "par_simd_scale" 0 nVecs 1 (LACons alpha (LACons ptr LANil)) $
--         \_tid lo hi (LACons a (LACons p LANil)) ->
--           rangeM lo hi $ \vi -> do
--             let elemPtr = M.ptrIndex p (vi * 4)
--             v <- vload @_ @_ @4 @Float elemPtr
--             vstore elemPtr (v * vsplat a)
-- :}
--
-- >>> :{
-- withArray ([1..8] :: [Float]) $ \p -> do
--   (res, _) <- runParallelDejaFuM 2 (parSimdScale @ParallelDejaFuM @ParallelDejaFu 2 3.0 (ParallelDejaFu p))
--   xsDF <- peekArray 8 p
--   withJanusC defaultCBuildConfig (parSimdScale @LinuxX86_64CMCSE @LinuxX86_64CCSE) (\f -> f 2 2.0 p)
--   xsC <- peekArray 8 p
--   pure (res, xsDF, xsC)
-- :}
-- (Right (),[3.0,6.0,9.0,12.0,15.0,18.0,21.0,24.0],[6.0,12.0,18.0,24.0,30.0,36.0,42.0,48.0])

-- $spmd_basics
-- Writing explicit SIMD masks for nested branches and variable-trip loops is
-- tedious. "Janus.SPMD" solves this by implementing Janus's expression and
-- command classes (@ExpBool@, @ExpCond@, @ExpOrd@, @ExpIntegral@, @Num@,
-- @Floating@, @CmdRef@, @CmdCond@, @CmdWhile@, @CmdRange@, @CmdCase@,
-- @CmdComputedGoto@, @CmdMem@, @CmdStorable@, ...) directly on
-- @('SPMDM' n m e, 'SPMD' n e)@ for gang widths @n ∈ {2, 4, 8, 16, 32}@:
--
-- * Every expression carries an implicit active-lane mask via @Reader@.
-- * 'ifThenElseM_', 'whileM', 'rangeM', and 'Janus.Command.Case.switchCase_'
--   partition the active mask automatically and skip empty coherent branches
--   via @manyOf@.
-- * 'writeRef' blends active lanes with previous lane values via @vselect@
--   (and skips blending completely when statically unmasked).
-- * 'quotient' and 'remainder' automatically replace inactive lanes with
--   @(0, 1)@ and guard signed @minBound / (-1)@ so masked-off lanes never
--   trigger @SIGFPE@.
-- * 'withJanusC' natively marshals @'SPMD' n e a@ parameters and return values
--   as plain Haskell lists @[a]@ via 'HostSPMDValue'!
--
-- Below is an /unmodified scalar/ Mandelbrot escape-time loop with divergent
-- @whileM@ and @ifThenElseM_@—executed across 8 lanes on both host 'IO' and
-- compiled x86-64 C:
--
-- >>> :{
-- let mandelbrot ::
--       forall m e.
--       ( Monad m,
--         CmdRef m e,
--         CmdWhile m e,
--         CmdCond m e,
--         ExpBool e,
--         ExpOrd e Float,
--         ExpOrd e Int32,
--         Num (e Float),
--         Fractional (e Float),
--         Num (e Int32),
--         JanusTyped e Float,
--         JanusTyped e Int32,
--         JanusTyped e Bool
--       ) =>
--       e Int32 -> e Float -> e Float -> m (e Int32)
--     mandelbrot maxIter cx cy = do
--       zr <- newRef (0 :: e Float)
--       zi <- newRef (0 :: e Float)
--       iter <- newRef (0 :: e Int32)
--       i0 <- readRef iter
--       whileM (i0 `lt` maxIter) $ \go -> do
--         r <- readRef zr
--         im <- readRef zi
--         let r2 = r * r
--             i2 = im * im
--         ifThenElseM_ ((r2 + i2) `gt` 4.0)
--           (writeRef go false)
--           (do writeRef zr (r2 - i2 + cx)
--               writeRef zi (2.0 * r * im + cy)
--               modifyRef iter (+ 1)
--               it' <- readRef iter
--               writeRef go (it' `lt` maxIter))
--       readRef iter
-- :}
--
-- >>> let maxIters = replicate 8 (10 :: Int32)
-- >>> let cxs = [0.0, 2.5, -1.0, 0.25, 3.0, -0.5, 1.5, 0.0 :: Float]
-- >>> let cys = [0.0, 0.0,  0.0, 0.0,  0.0,  0.0, 0.0, 2.5 :: Float]
-- >>> outIO <- spmdHostToList <$> runSPMDM (mandelbrot @(SPMDM 8 IO Identity) @(SPMD 8 Identity) (spmdHostFromList maxIters) (spmdHostFromList cxs) (spmdHostFromList cys))
-- >>> outC  <- withJanusC defaultCBuildConfig (mandelbrot @(SPMDM 8 LinuxX86_64CMCSE LinuxX86_64CCSE) @(SPMD 8 LinuxX86_64CCSE)) (\f -> f maxIters cxs cys)
-- >>> (outIO, outIO == outC)
-- ([10,1,10,10,1,10,2,1],True)
--
-- Safe masked integer division (lanes where @d == 0@ are masked off and never
-- fault):
--
-- >>> :{
-- let safeDiv :: (ExpCond e, ExpOrd e Int32, ExpIntegral e Int32, JanusTyped e Int32) => e Int32 -> e Int32 -> e Int32
--     safeDiv x d = ifThenElse (d `gt` 0) (x `quotient` d) (-1)
-- :}
--
-- >>> withJanusC defaultCBuildConfig (safeDiv @(SPMD 4 LinuxX86_64CCSE)) (\f -> pure (f [10, 20, 30, 40] [2, 0, 5, 0]))
-- [5,-1,6,-1]

-- $spmd_optimal
-- === Affine Alignment Provenance & Target-Optimal Strip-Mining
--
-- Internally, SPMD @Int64@ and @Ptr@ values track whether they are uniform,
-- unit-stride aligned, unit-stride unaligned, or varying. When you iterate
-- with 'foreachOptimalTensorM' or 'foldForeachOptimalTensorM'
-- ('CmdOptimalGang'):
--
-- * Janus selects the widest single-register gang width for the target ISA
--   without struct splitting (e.g., for @Float@: 4 on SSE2\/CUDA, 8 on
--   AVX\/AVX2; for @Int32@: 4 on SSE2\/AVX1, 8 on AVX2).
-- * The main unmasked loop emits aligned vector loads\/stores
--   (@_mm256_load_ps@ \/ @_mm256_store_ps@); the remainder tail executes under
--   a masked gang (and is eliminated statically when the length is a compile-time
--   multiple of the gang width!).
-- * Horizontal reductions ('gangReduceAdd', 'spmdReduceAdd',
--   'Janus.SPMD.gangReduceMin', 'Janus.SPMD.gangReduceMax') collapse lane
--   accumulators back to a scalar outside the loop.
--
-- >>> :{
-- let fmaReluAndDot ::
--       (CmdJanus m e, CmdOptimalGang m e) =>
--       e Float -> e (Ptr Float) -> e (Ptr Float) -> e (Ptr Float) -> m (e Float)
--     fmaReluAndDot alpha px py pout = do
--       let bds = reifyTensorBounds (Proxy @'[11])
--           vx   = Tensor bds px
--           vy   = Tensor bds py
--           vout = Tensor bds pout
--       foreachOptimalTensorM (Proxy @Float) vx $ \idx -> do
--         x <- readTensor (liftTensor vx) idx
--         y <- readTensor (liftTensor vy) idx
--         let z = fma (uniform alpha) x y
--         writeTensor (liftTensor vout) idx (ifThenElse (z `lt` 0) 0 z)
--       foldForeachOptimalTensorM (Proxy @Float) vout 0
--         (\acc idx -> do
--            o <- readTensor (liftTensor vout) idx
--            x <- readTensor (liftTensor vx) idx
--            pure (acc + o * x))
--         gangReduceAdd
-- :}
--
-- >>> :{
-- M.withAlignedArray ([-1, 2, -3, 4, 5, -6, 7, 8, -9, 10, 11] :: [Float]) $ \px ->
--   M.withAlignedArray ([0, 1, 2, -10, 1, 20, -1, 0, 5, 1, -2] :: [Float]) $ \py ->
--     M.withAlignedArray (replicate 11 (0 :: Float)) $ \pout -> do
--       dIO <- runIdentity <$> fmaReluAndDot @IO @Identity 2.0 (Identity px) (Identity py) (Identity pout)
--       dC  <- withJanusC defaultCBuildConfig (fmaReluAndDot @LinuxX86_64CMCSE @LinuxX86_64CCSE) (\f -> f 2.0 px py pout)
--       pure (dIO, abs (dIO - dC) < 1e-4)
-- :}
-- (666.0,True)
--
-- Inspecting the AVX2 C output confirms 8-wide aligned vector intrinsics:
--
-- >>> let src = showJanusCWith @LinuxX86_64 x86AVX2 "fma_relu_dot" (fmaReluAndDot @LinuxX86_64CMCSE @LinuxX86_64CCSE)
-- >>> "_mm256_load_ps" `isInfixOf` src && "_mm256_fmadd_ps" `isInfixOf` src
-- True
--
-- Next: "Janus.Tutorial.Data" shows how Higher-Kinded Data layouts (@SoA@,
-- @AoSoA@, @SOAOA@), composable allocators, and 35 data structures integrate
-- directly with both 'Janus.Control.Stream.Stream' and SPMD!
