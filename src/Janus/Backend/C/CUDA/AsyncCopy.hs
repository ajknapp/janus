{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Asynchronous global-to-shared memory copy primitives ('CmdAsyncCopy':
-- @cp.async@ / @__pipeline_memcpy_async@ on CUDA SM >= 8.0, with synchronous
-- fallback on SM < 8.0 and CPU simulators 'CUDAIOM' / 'CUDADejaFuM').
module Janus.Backend.C.CUDA.AsyncCopy
  ( CmdAsyncCopy (..),
  )
where

import Control.Lens ((%~), (&))
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (lift)
import Data.Coerce (coerce)
import Data.Functor.Identity (Identity (..))
import qualified Data.Kind as K
import Data.Loc (noLoc)
import Data.Word (Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr)
import Janus.Backend.C.CUDA.Runtime (CUDAM (..), CUDADejaFuM (..), CUDAIOM (..))
import Janus.Backend.C.CUDA.Types (CUDADejaFu (..), CUDAIO (..), JanusCUDA (..), JanusCUDAM (..))
import Janus.Backend.C.Raw
  ( JanusCT (..),
    MonadTargetFeatures (..),
    RVal (..),
    addHeader,
    appendBlock,
    jcfBlock,
    modifyFunction,
  )
import Janus.Backend.C.Target (cudaFeatureKey, cudaHasCpAsync)
import Language.C.Syntax (BlockItem (..), Stm (..))
import Text.PrettyPrint.Mainland (pretty)
import Text.PrettyPrint.Mainland.Class (ppr)
import Test.DejaFu.Conc (ConcIO)

class (Monad m) => CmdAsyncCopy (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) | m -> e, e -> m where
  -- | Copy @nBytes@ (4, 8, or 16 bytes for hardware @cp.async@) from global
  -- pointer @src@ into shared memory pointer @dst@.
  cpAsyncBytes :: e (Ptr Word8) -> e (Ptr Word8) -> Int -> m ()

  -- | Commit previously issued 'cpAsyncBytes' operations into a pipeline group.
  cpAsyncCommit :: m ()

  -- | Wait until at most @nPending@ committed groups remain in flight
  -- (@0@ waits for all committed async copies to complete).
  cpAsyncWaitGroup :: Int -> m ()

instance CmdAsyncCopy JanusCUDAM JanusCUDA where
  cpAsyncBytes (JanusCUDA (JanusCT mdst)) (JanusCUDA (JanusCT msrc)) nBytes =
    JanusCUDAM $ lift $ do
      fs <- askTargetFeature cudaFeatureKey
      RVal edst <- mdst
      RVal esrc <- msrc
      let sdst = pretty 200 (ppr edst)
          ssrc = pretty 200 (ppr esrc)
      if cudaHasCpAsync fs && nBytes `elem` [4, 8, 16]
        then do
          addHeader "cuda_pipeline.h"
          let code = "__pipeline_memcpy_async(" <> sdst <> ", " <> ssrc <> ", " <> show nBytes <> ");"
          modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])
        else do
          addHeader "string.h"
          let code = "memcpy(" <> sdst <> ", " <> ssrc <> ", " <> show nBytes <> ");"
          modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])

  cpAsyncCommit =
    JanusCUDAM $ lift $ do
      fs <- askTargetFeature cudaFeatureKey
      if cudaHasCpAsync fs
        then do
          addHeader "cuda_pipeline.h"
          modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm "__pipeline_commit();" noLoc)])
        else pure ()

  cpAsyncWaitGroup nPending =
    JanusCUDAM $ lift $ do
      fs <- askTargetFeature cudaFeatureKey
      if cudaHasCpAsync fs
        then do
          addHeader "cuda_pipeline.h"
          let code = "__pipeline_wait_prior(" <> show (max 0 nPending) <> ");"
          modifyFunction (\fn -> fn & jcfBlock %~ flip appendBlock [BlockStm (EscStm code noLoc)])
        else pure ()

simCpAsync :: (MonadIO m) => Identity (Ptr Word8) -> Identity (Ptr Word8) -> Int -> CUDAM m ()
simCpAsync (Identity dst) (Identity src) nBytes =
  liftIO (copyBytes dst src nBytes)

instance CmdAsyncCopy CUDAIOM CUDAIO where
  cpAsyncBytes dst src n = coerce (simCpAsync @IO) dst src n
  cpAsyncCommit = pure ()
  cpAsyncWaitGroup _ = pure ()

instance CmdAsyncCopy CUDADejaFuM CUDADejaFu where
  cpAsyncBytes dst src n = coerce (simCpAsync @ConcIO) dst src n
  cpAsyncCommit = pure ()
  cpAsyncWaitGroup _ = pure ()
