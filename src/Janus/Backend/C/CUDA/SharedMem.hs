{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Block-scoped CUDA @__shared__@ array allocation ('CmdSharedMem'), with
-- native CUDA codegen ('JanusCUDAM') and faithful per-block CPU emulation
-- ('CUDAIOM' and DejaFu-verifiable 'CUDADejaFuM').
module Janus.Backend.C.CUDA.SharedMem
  ( CmdSharedMem (..),
  )
where

import Control.Lens ((%~), (&), (.~), (^.))
import qualified Control.Concurrent.Classy as CC
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (ask, lift)
import Data.Coerce (Coercible, coerce)
import Data.Functor.Identity (Identity (..))
import Data.IORef (atomicModifyIORef')
import qualified Data.Kind as K
import Data.Loc (noLoc)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Typeable (Typeable)
import Foreign.Marshal.Alloc (callocBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable (sizeOf))
import GHC.TypeNats (KnownNat, Nat, natVal)
import Janus.Backend.C.CUDA.Runtime (CUDAM (..), CUDADejaFuM (..), CUDAIOM (..), Thread (..))
import Janus.Backend.C.CUDA.Types (CUDADejaFu (..), CUDAIO (..), JanusCUDA (..), JanusCUDAM (..))
import Janus.Backend.C.Quote (freshCVar, getCType, jcStms)
import Janus.Backend.C.Raw
  ( JanusCT (..),
    JanusCTyped,
    RVal (..),
    addHeader,
    getFunction,
    jcfEmitCudaSharedArena,
    jcfSharedCurOff,
    jcfSharedPeakBytes,
    modifyFunction,
  )
import Janus.Command.Memory (allocaAligned)
import Language.C.Syntax (Exp (..))
import Test.DejaFu.Conc (ConcIO)
import Text.PrettyPrint.Mainland (pretty)
import Text.PrettyPrint.Mainland.Class (ppr)

class (Monad m) => CmdSharedMem (m :: K.Type -> K.Type) (e :: K.Type -> K.Type) | m -> e, e -> m where
  -- | Allocate a statically-sized block-shared array of @n@ elements of type @a@
  -- (@__shared__ a s_k[n];@ in CUDA; per-block shared buffer in CPU/DejaFu emulation).
  withSharedArray ::
    forall (n :: Nat) a r.
    (KnownNat n, Typeable a, Storable a, JanusCTyped a) =>
    Proxy n ->
    (e (Ptr a) -> m r) ->
    m r

instance CmdSharedMem JanusCUDAM JanusCUDA where
  withSharedArray ::
    forall (n :: Nat) a r.
    (KnownNat n, Typeable a, Storable a, JanusCTyped a) =>
    Proxy n ->
    (JanusCUDA (Ptr a) -> JanusCUDAM r) ->
    JanusCUDAM r
  withSharedArray pn k = do
    let len = max 1 (fromIntegral (natVal pn) :: Int)
        elemBytes = max 1 (sizeOf (undefined :: a))
        nBytes = ((len * elemBytes + 15) `div` 16) * 16
    elemTy <- getCType (Proxy @a)
    (vid, vexp) <- freshCVar "smem"
    curOff <- JanusCUDAM $ lift $ do
      addHeader "stdint.h"
      fn <- getFunction
      let off0 = fn ^. jcfSharedCurOff
          off1 = off0 + nBytes
      modifyFunction (\f -> f & jcfSharedCurOff .~ off1 & jcfSharedPeakBytes %~ max off1 & jcfEmitCudaSharedArena .~ True)
      pure off0
    let tyStr = pretty 200 (ppr elemTy)
        initCode = "(" <> tyStr <> " *)(void *)(janus_smem_arena + " <> show curOff <> ")"
        initExp = EscExp initCode noLoc
    [jcStms| $ty:elemTy *$id:vid = $exp:initExp; |]
    res <- k (JanusCUDA (JanusCT (pure (RVal vexp))))
    JanusCUDAM $ lift $ modifyFunction (\f -> f & jcfSharedCurOff .~ curOff)
    pure res

cudaWithSharedArray ::
  forall baseM e (n :: Nat) a r.
  ( CC.MonadConc baseM,
    MonadIO baseM,
    Coercible (Identity (Ptr a)) (e (Ptr a)),
    KnownNat n,
    Storable a
  ) =>
  Proxy n ->
  (e (Ptr a) -> CUDAM baseM r) ->
  CUDAM baseM r
cudaWithSharedArray pn k = do
  th <- CUDAM ask
  slotId <- liftIO $ atomicModifyIORef' (_threadSharedCounter th) (\i -> (i + 1, i))
  let len = max 1 (fromIntegral (natVal pn) :: Int)
      nbytes = len * max 1 (sizeOf (undefined :: a))
  rawPtr <- CUDAM $ lift $ CC.modifyMVar (_threadSharedMem th) $ \mp ->
    case Map.lookup slotId mp of
      Just p -> pure (mp, p)
      Nothing -> do
        p <- liftIO (callocBytes nbytes)
        pure (Map.insert slotId p mp, p)
  k (coerce (Identity (castPtr rawPtr :: Ptr a)))

instance CmdSharedMem CUDAIOM CUDAIO where
  withSharedArray pn k = CUDAIOM (cudaWithSharedArray @IO @CUDAIO pn (getCUDAIOM . k))

instance CmdSharedMem CUDADejaFuM CUDADejaFu where
  withSharedArray pn k = CUDADejaFuM (cudaWithSharedArray @ConcIO @CUDADejaFu pn (getCUDADejaFuM . k))

instance CmdSharedMem IO Identity where
  withSharedArray pn k =
    let len = max 1 (fromIntegral (natVal pn) :: Int)
     in allocaAligned len (k . Identity)
