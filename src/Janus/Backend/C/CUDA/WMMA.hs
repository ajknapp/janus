{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | CUDA Tensor Core Warp Matrix Multiply-Accumulate ('CmdWMMA') primitives
-- emitting @nvcuda::wmma@ (@<mma.h>@) on 'JanusCUDAM' and exact warp-synchronized
-- software simulation on 'CUDAIOM' and 'CUDADejaFuM' (enabling full DejaFu race
-- verification of Tensor Core kernels without requiring an Ampere/Hopper GPU!).
module Janus.Backend.C.CUDA.WMMA
  ( CmdWMMA (..),
  )
where

import Control.Lens ((%~), (&))
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (ask, lift)
import Data.Coerce (coerce)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.Kind as K
import Data.Loc (noLoc)
import qualified Data.Map.Strict as Map
import Foreign.Marshal.Alloc (callocBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable (peekElemOff, pokeElemOff))
import Janus.Backend.C.CUDA.Runtime (CUDAM (..), CUDADejaFuM (..), CUDAIOM (..), Thread (..))
import Janus.Backend.C.CUDA.Types (CUDADejaFu (..), CUDAIO (..), CUDAThreadInfo (..), CmdSync (..), JanusCUDA (..), JanusCUDAM (..))
import Janus.Backend.C.Quote (freshCId)
import Janus.Backend.C.Raw
  ( JanusCT (..),
    RVal (..),
    addHeader,
    appendBlock,
    jcfBlock,
    modifyFunction,
  )
import Janus.Data.Half (BFloat16, Half, fromBFloat16, fromHalf, roundToTF32)
import Language.C.Syntax (BlockItem (..), Stm (..))
import Text.PrettyPrint.Mainland (pretty)
import Text.PrettyPrint.Mainland.Class (ppr)
import qualified Control.Concurrent.Classy as CC
import Test.DejaFu.Conc (ConcIO)

-- | Warp-level synchronous matrix-multiply-accumulate on row-major shared or
-- global memory tiles:
--
-- @C[0..15, 0..15] = (if accum then C else 0) + A[0..15, 0..K-1] * B[0..K-1, 0..15]@
--
-- Must be called uniformly by all 32 lanes in a warp.
class (Monad m) => CmdWMMA (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) | m -> e, e -> m where
  -- | FP16 @16x16x16@ Tensor Core MMA (SM >= 7.0), FP32 accumulator.
  wmmaMmaTileFP16 ::
    Bool -> -- ^ Accumulate into existing @cPtr@ (@False@ = zero-initialize)?
    e (Ptr Half) -> -- ^ Row-major @A[16, 16]@ pointer
    e Int64 -> -- ^ Leading dimension @ldA@ (elements)
    e (Ptr Half) -> -- ^ Row-major @B[16, 16]@ pointer
    e Int64 -> -- ^ Leading dimension @ldB@ (elements)
    e (Ptr Float) -> -- ^ Row-major @C[16, 16]@ pointer
    e Int64 -> -- ^ Leading dimension @ldC@ (elements)
    m ()

  -- | BF16 @16x16x16@ Tensor Core MMA (SM >= 8.0), FP32 accumulator.
  wmmaMmaTileBF16 ::
    Bool ->
    e (Ptr BFloat16) ->
    e Int64 ->
    e (Ptr BFloat16) ->
    e Int64 ->
    e (Ptr Float) ->
    e Int64 ->
    m ()

  -- | TF32 @16x16x8@ Tensor Core MMA on 'Float' inputs (SM >= 8.0), FP32 accumulator.
  wmmaMmaTileTF32 ::
    Bool ->
    e (Ptr Float) ->
    e Int64 ->
    e (Ptr Float) ->
    e Int64 ->
    e (Ptr Float) ->
    e Int64 ->
    m ()

  -- | Declare and zero-initialize a warp-private register-resident @16x16@ FP32
  -- WMMA accumulator fragment slot (@slotId@, @kDim@ = 8 for TF32 or 16 for
  -- FP16\/BF16) before a K-loop so the accumulator stays in Tensor Core
  -- registers across the entire K reduction (zero shared-memory C round-trips!).
  wmmaAccInit ::
    Int -> -- ^ Fragment slot ID (0..7)
    Int -> -- ^ WMMA K dimension (8 for TF32, 16 for FP16\/BF16)
    m ()

  -- | Accumulate one FP16 @16x16x16@ tile directly into register fragment @slotId@.
  wmmaAccMmaFP16 ::
    Int ->
    e (Ptr Half) ->
    e Int64 ->
    e (Ptr Half) ->
    e Int64 ->
    m ()

  -- | Accumulate one BF16 @16x16x16@ tile directly into register fragment @slotId@.
  wmmaAccMmaBF16 ::
    Int ->
    e (Ptr BFloat16) ->
    e Int64 ->
    e (Ptr BFloat16) ->
    e Int64 ->
    m ()

  -- | Accumulate one TF32 @16x16x8@ tile directly into register fragment @slotId@.
  wmmaAccMmaTF32 ::
    Int ->
    e (Ptr Float) ->
    e Int64 ->
    e (Ptr Float) ->
    e Int64 ->
    m ()

  -- | Store the completed register-resident @16x16@ FP32 accumulator fragment
  -- @slotId@ into row-major shared\/global memory @cPtr@ with stride @ldC@.
  wmmaAccStore ::
    Int ->
    e (Ptr Float) ->
    e Int64 ->
    m ()

emitCUDAWmma ::
  String -> -- WMMA element type ("__half", "__nv_bfloat16", "nvcuda::wmma::precision::tf32")
  String -> -- Header ("cuda_fp16.h", "cuda_bf16.h", or "")
  Int -> -- K dimension (16 or 8)
  Bool -> -- Accumulate?
  JanusCUDA (Ptr a) ->
  JanusCUDA Int64 ->
  JanusCUDA (Ptr a) ->
  JanusCUDA Int64 ->
  JanusCUDA (Ptr Float) ->
  JanusCUDA Int64 ->
  JanusCUDAM ()
emitCUDAWmma wmmaTy extraHdr kDim doAccum (JanusCUDA (JanusCT ma)) (JanusCUDA (JanusCT mlda)) (JanusCUDA (JanusCT mb)) (JanusCUDA (JanusCT mldb)) (JanusCUDA (JanusCT mc)) (JanusCUDA (JanusCT mldc)) =
  JanusCUDAM $ lift $ do
    addHeader "mma.h"
    when (not (null extraHdr)) (addHeader extraHdr)
    RVal ea <- ma
    RVal elda <- mlda
    RVal eb <- mb
    RVal eldb <- mldb
    RVal ec <- mc
    RVal eldc <- mldc
    fragAId <- freshCId "wmma_a"
    fragBId <- freshCId "wmma_b"
    fragCId <- freshCId "wmma_c"
    let fragA = pretty 200 (ppr fragAId)
        fragB = pretty 200 (ppr fragBId)
        fragC = pretty 200 (ppr fragCId)
        sa = pretty 200 (ppr ea)
        slda = pretty 200 (ppr elda)
        sb = pretty 200 (ppr eb)
        sldb = pretty 200 (ppr eldb)
        sc = pretty 200 (ppr ec)
        sldc = pretty 200 (ppr eldc)
        initCStr =
          if doAccum
            then "nvcuda::wmma::load_matrix_sync(" <> fragC <> ", " <> sc <> ", (unsigned)(" <> sldc <> "), nvcuda::wmma::mem_row_major);"
            else "nvcuda::wmma::fill_fragment(" <> fragC <> ", 0.0f);"
        code =
          unlines
            [ "{",
              "  nvcuda::wmma::fragment<nvcuda::wmma::matrix_a, 16, 16, " <> show kDim <> ", " <> wmmaTy <> ", nvcuda::wmma::row_major> " <> fragA <> ";",
              "  nvcuda::wmma::fragment<nvcuda::wmma::matrix_b, 16, 16, " <> show kDim <> ", " <> wmmaTy <> ", nvcuda::wmma::row_major> " <> fragB <> ";",
              "  nvcuda::wmma::fragment<nvcuda::wmma::accumulator, 16, 16, " <> show kDim <> ", float> " <> fragC <> ";",
              "  " <> initCStr,
              "  nvcuda::wmma::load_matrix_sync(" <> fragA <> ", " <> sa <> ", (unsigned)(" <> slda <> "));",
              "  nvcuda::wmma::load_matrix_sync(" <> fragB <> ", " <> sb <> ", (unsigned)(" <> sldb <> "));",
              "  nvcuda::wmma::mma_sync(" <> fragC <> ", " <> fragA <> ", " <> fragB <> ", " <> fragC <> ");",
              "  nvcuda::wmma::store_matrix_sync(" <> sc <> ", " <> fragC <> ", (unsigned)(" <> sldc <> "), nvcuda::wmma::mem_row_major);",
              "}"
            ]
    modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])

emitCUDAWmmaAccInit :: Int -> Int -> JanusCUDAM ()
emitCUDAWmmaAccInit slot kDim =
  JanusCUDAM $ lift $ do
    addHeader "mma.h"
    let fragC = "_janus_wmma_c_" <> show slot
        code =
          unlines
            [ "nvcuda::wmma::fragment<nvcuda::wmma::accumulator, 16, 16, " <> show kDim <> ", float> " <> fragC <> ";",
              "nvcuda::wmma::fill_fragment(" <> fragC <> ", 0.0f);"
            ]
    modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])

emitCUDAWmmaAccMma ::
  String ->
  String ->
  Int ->
  Int ->
  JanusCUDA (Ptr a) ->
  JanusCUDA Int64 ->
  JanusCUDA (Ptr a) ->
  JanusCUDA Int64 ->
  JanusCUDAM ()
emitCUDAWmmaAccMma wmmaTy extraHdr kDim slot (JanusCUDA (JanusCT ma)) (JanusCUDA (JanusCT mlda)) (JanusCUDA (JanusCT mb)) (JanusCUDA (JanusCT mldb)) =
  JanusCUDAM $ lift $ do
    addHeader "mma.h"
    when (not (null extraHdr)) (addHeader extraHdr)
    RVal ea <- ma
    RVal elda <- mlda
    RVal eb <- mb
    RVal eldb <- mldb
    fragAId <- freshCId "wmma_a"
    fragBId <- freshCId "wmma_b"
    let fragA = pretty 200 (ppr fragAId)
        fragB = pretty 200 (ppr fragBId)
        fragC = "_janus_wmma_c_" <> show slot
        sa = pretty 200 (ppr ea)
        slda = pretty 200 (ppr elda)
        sb = pretty 200 (ppr eb)
        sldb = pretty 200 (ppr eldb)
        code =
          unlines
            [ "{",
              "  nvcuda::wmma::fragment<nvcuda::wmma::matrix_a, 16, 16, " <> show kDim <> ", " <> wmmaTy <> ", nvcuda::wmma::row_major> " <> fragA <> ";",
              "  nvcuda::wmma::fragment<nvcuda::wmma::matrix_b, 16, 16, " <> show kDim <> ", " <> wmmaTy <> ", nvcuda::wmma::row_major> " <> fragB <> ";",
              "  nvcuda::wmma::load_matrix_sync(" <> fragA <> ", " <> sa <> ", (unsigned)(" <> slda <> "));",
              "  nvcuda::wmma::load_matrix_sync(" <> fragB <> ", " <> sb <> ", (unsigned)(" <> sldb <> "));",
              "  nvcuda::wmma::mma_sync(" <> fragC <> ", " <> fragA <> ", " <> fragB <> ", " <> fragC <> ");",
              "}"
            ]
    modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])

emitCUDAWmmaAccStore :: Int -> JanusCUDA (Ptr Float) -> JanusCUDA Int64 -> JanusCUDAM ()
emitCUDAWmmaAccStore slot (JanusCUDA (JanusCT mc)) (JanusCUDA (JanusCT mldc)) =
  JanusCUDAM $ lift $ do
    addHeader "mma.h"
    RVal ec <- mc
    RVal eldc <- mldc
    let fragC = "_janus_wmma_c_" <> show slot
        sc = pretty 200 (ppr ec)
        sldc = pretty 200 (ppr eldc)
        code = "nvcuda::wmma::store_matrix_sync(" <> sc <> ", " <> fragC <> ", (unsigned)(" <> sldc <> "), nvcuda::wmma::mem_row_major);"
    modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])

instance CmdWMMA JanusCUDAM JanusCUDA where
  wmmaMmaTileFP16 = emitCUDAWmma "__half" "cuda_fp16.h" 16
  wmmaMmaTileBF16 = emitCUDAWmma "__nv_bfloat16" "cuda_bf16.h" 16
  wmmaMmaTileTF32 = emitCUDAWmma "nvcuda::wmma::precision::tf32" "" 8
  wmmaAccInit = emitCUDAWmmaAccInit
  wmmaAccMmaFP16 = emitCUDAWmmaAccMma "__half" "cuda_fp16.h" 16
  wmmaAccMmaBF16 = emitCUDAWmmaAccMma "__nv_bfloat16" "cuda_bf16.h" 16
  wmmaAccMmaTF32 = emitCUDAWmmaAccMma "nvcuda::wmma::precision::tf32" "" 8
  wmmaAccStore = emitCUDAWmmaAccStore

wmmaSimKey :: Thread m -> Int -> Int
wmmaSimKey th slot =
  let ti = _threadInfo th
      tx = fromIntegral (runIdentity (_cudaThreadInfoThreadIdxX ti)) :: Int
      ty = fromIntegral (runIdentity (_cudaThreadInfoThreadIdxY ti)) :: Int
      tz = fromIntegral (runIdentity (_cudaThreadInfoThreadIdxZ ti)) :: Int
      bx = fromIntegral (runIdentity (_cudaThreadInfoBlockDimX ti)) :: Int
      by = fromIntegral (runIdentity (_cudaThreadInfoBlockDimY ti)) :: Int
      flatTid = (tz * by + ty) * bx + tx
      warpId = flatTid `quot` max 1 (_threadWarpSize th)
   in -(100000 + warpId * 16 + slot)

simWmmaAccInit :: (CC.MonadConc m, MonadIO m) => Int -> Int -> CUDAM m ()
simWmmaAccInit slot _ = do
  syncWarp
  th <- ask
  when (_threadLaneId th == 0) $ do
    let key = wmmaSimKey th slot
    p <- lift $ CC.modifyMVar (_threadSharedMem th) $ \mp ->
      case Map.lookup key mp of
        Just ptr -> pure (mp, castPtr ptr :: Ptr Float)
        Nothing -> do
          raw <- liftIO (callocBytes (256 * 4))
          pure (Map.insert key raw mp, castPtr raw :: Ptr Float)
    liftIO $ forM_ [0 .. 255 :: Int] $ \i -> pokeElemOff p i 0.0
  syncWarp

simWmmaAccMma ::
  forall a m.
  (CC.MonadConc m, MonadIO m, Storable a) =>
  Int ->
  (a -> Float) ->
  Int ->
  Identity (Ptr a) ->
  Identity Int64 ->
  Identity (Ptr a) ->
  Identity Int64 ->
  CUDAM m ()
simWmmaAccMma kDim toF32 slot (Identity pa) (Identity lda) (Identity pb) (Identity ldb) = do
  syncWarp
  th <- ask
  when (_threadLaneId th == 0) $ do
    let key = wmmaSimKey th slot
    mp <- lift $ CC.readMVar (_threadSharedMem th)
    case Map.lookup key mp of
      Nothing -> error "simWmmaAccMma: uninitialized WMMA accumulator slot"
      Just raw -> do
        let pc = castPtr raw :: Ptr Float
        liftIO $
          forM_ [0 .. 15 :: Int] $ \r ->
            forM_ [0 .. 15 :: Int] $ \c -> do
              let cOff = r * 16 + c
              acc0 <- peekElemOff pc cOff
              acc <- goK 0 acc0 r c
              pokeElemOff pc cOff acc
  syncWarp
  where
    goK k !acc r c
      | k >= kDim = pure acc
      | otherwise = do
          av <- toF32 <$> peekElemOff pa (r * fromIntegral lda + k)
          bv <- toF32 <$> peekElemOff pb (k * fromIntegral ldb + c)
          goK (k + 1) (acc + av * bv) r c

simWmmaAccStore ::
  (CC.MonadConc m, MonadIO m) =>
  Int ->
  Identity (Ptr Float) ->
  Identity Int64 ->
  CUDAM m ()
simWmmaAccStore slot (Identity pc) (Identity ldc) = do
  syncWarp
  th <- ask
  when (_threadLaneId th == 0) $ do
    let key = wmmaSimKey th slot
    mp <- lift $ CC.readMVar (_threadSharedMem th)
    case Map.lookup key mp of
      Nothing -> error "simWmmaAccStore: uninitialized WMMA accumulator slot"
      Just raw -> do
        let pSrc = castPtr raw :: Ptr Float
        liftIO $
          forM_ [0 .. 15 :: Int] $ \r ->
            forM_ [0 .. 15 :: Int] $ \c -> do
              v <- peekElemOff pSrc (r * 16 + c)
              pokeElemOff pc (r * fromIntegral ldc + c) v
  syncWarp

simWmmaTile ::
  forall a m.
  (CC.MonadConc m, MonadIO m, Storable a) =>
  Int ->
  (a -> Float) ->
  Bool ->
  Identity (Ptr a) ->
  Identity Int64 ->
  Identity (Ptr a) ->
  Identity Int64 ->
  Identity (Ptr Float) ->
  Identity Int64 ->
  CUDAM m ()
simWmmaTile kDim toF32 doAccum (Identity pa) (Identity lda) (Identity pb) (Identity ldb) (Identity pc) (Identity ldc) = do
  syncWarp
  th <- ask
  when (_threadLaneId th == 0) $
    liftIO $
      forM_ [0 .. 15 :: Int] $ \r ->
        forM_ [0 .. 15 :: Int] $ \c -> do
          let cOff = r * fromIntegral ldc + c
          acc0 <- if doAccum then peekElemOff pc cOff else pure 0.0
          acc <- goK 0 acc0 r c
          pokeElemOff pc cOff acc
  syncWarp
  where
    goK k !acc r c
      | k >= kDim = pure acc
      | otherwise = do
          av <- toF32 <$> peekElemOff pa (r * fromIntegral lda + k)
          bv <- toF32 <$> peekElemOff pb (k * fromIntegral ldb + c)
          goK (k + 1) (acc + av * bv) r c

instance CmdWMMA CUDAIOM CUDAIO where
  wmmaMmaTileFP16 acc pa lda pb ldb pc ldc =
    coerce (simWmmaTile @Half @IO 16 fromHalf acc) pa lda pb ldb pc ldc
  wmmaMmaTileBF16 acc pa lda pb ldb pc ldc =
    coerce (simWmmaTile @BFloat16 @IO 16 fromBFloat16 acc) pa lda pb ldb pc ldc
  wmmaMmaTileTF32 acc pa lda pb ldb pc ldc =
    coerce (simWmmaTile @Float @IO 8 roundToTF32 acc) pa lda pb ldb pc ldc
  wmmaAccInit slot k = CUDAIOM (simWmmaAccInit @IO slot k)
  wmmaAccMmaFP16 slot pa lda pb ldb = coerce (simWmmaAccMma @Half @IO 16 fromHalf slot) pa lda pb ldb
  wmmaAccMmaBF16 slot pa lda pb ldb = coerce (simWmmaAccMma @BFloat16 @IO 16 fromBFloat16 slot) pa lda pb ldb
  wmmaAccMmaTF32 slot pa lda pb ldb = coerce (simWmmaAccMma @Float @IO 8 roundToTF32 slot) pa lda pb ldb
  wmmaAccStore slot pc ldc = coerce (simWmmaAccStore @IO slot) pc ldc

instance CmdWMMA CUDADejaFuM CUDADejaFu where
  wmmaMmaTileFP16 acc pa lda pb ldb pc ldc =
    coerce (simWmmaTile @Half @ConcIO 16 fromHalf acc) pa lda pb ldb pc ldc
  wmmaMmaTileBF16 acc pa lda pb ldb pc ldc =
    coerce (simWmmaTile @BFloat16 @ConcIO 16 fromBFloat16 acc) pa lda pb ldb pc ldc
  wmmaMmaTileTF32 acc pa lda pb ldb pc ldc =
    coerce (simWmmaTile @Float @ConcIO 8 roundToTF32 acc) pa lda pb ldb pc ldc
  wmmaAccInit slot k = CUDADejaFuM (simWmmaAccInit @ConcIO slot k)
  wmmaAccMmaFP16 slot pa lda pb ldb = coerce (simWmmaAccMma @Half @ConcIO 16 fromHalf slot) pa lda pb ldb
  wmmaAccMmaBF16 slot pa lda pb ldb = coerce (simWmmaAccMma @BFloat16 @ConcIO 16 fromBFloat16 slot) pa lda pb ldb
  wmmaAccMmaTF32 slot pa lda pb ldb = coerce (simWmmaAccMma @Float @ConcIO 8 roundToTF32 slot) pa lda pb ldb
  wmmaAccStore slot pc ldc = coerce (simWmmaAccStore @ConcIO slot) pc ldc
