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
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable (peekElemOff, pokeElemOff))
import Janus.Backend.C.CUDA.Runtime (CUDAM (..), CUDADejaFuM (..), CUDAIOM (..), Thread (..))
import Janus.Backend.C.CUDA.Types (CUDADejaFu (..), CUDAIO (..), CmdSync (..), JanusCUDA (..), JanusCUDAM (..))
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

instance CmdWMMA JanusCUDAM JanusCUDA where
  wmmaMmaTileFP16 = emitCUDAWmma "__half" "cuda_fp16.h" 16
  wmmaMmaTileBF16 = emitCUDAWmma "__nv_bfloat16" "cuda_bf16.h" 16
  wmmaMmaTileTF32 = emitCUDAWmma "nvcuda::wmma::precision::tf32" "" 8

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

instance CmdWMMA CUDADejaFuM CUDADejaFu where
  wmmaMmaTileFP16 acc pa lda pb ldb pc ldc =
    coerce (simWmmaTile @Half @ConcIO 16 fromHalf acc) pa lda pb ldb pc ldc
  wmmaMmaTileBF16 acc pa lda pb ldb pc ldc =
    coerce (simWmmaTile @BFloat16 @ConcIO 16 fromBFloat16 acc) pa lda pb ldb pc ldc
  wmmaMmaTileTF32 acc pa lda pb ldb pc ldc =
    coerce (simWmmaTile @Float @ConcIO 8 roundToTF32 acc) pa lda pb ldb pc ldc
