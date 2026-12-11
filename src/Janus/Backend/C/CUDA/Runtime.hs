{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Janus.Backend.C.CUDA.Runtime where

import Control.Concurrent
  ( forkIOWithUnmask,
    killThread,
    newEmptyMVar,
    takeMVar,
    tryPutMVar,
  )
import qualified Control.Concurrent.Classy as CC
import qualified Control.Concurrent.Classy.Async as CCA
import Control.Exception (SomeException, finally, throwIO, try)
import Control.Lens ((^.))
import Control.Monad (forM, forM_, void, when)
import qualified Control.Monad.Catch as Catch
import Control.Monad.Fix (MonadFix)
import Control.Monad.Reader (MonadIO (..), MonadReader (..), MonadTrans (..), ReaderT (..), asks)
import Data.Coerce (Coercible, coerce)
import Data.Functor.Identity (Identity (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int32, Int64)
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Data.Word (Word64, Word8)
import Foreign.C (CChar, CFile, CInt, CString, newCString)
import qualified Foreign.Marshal.Alloc
import Foreign.Marshal.Alloc (callocBytes, malloc)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (Storable (peek, poke))
import Janus.Backend.C.CUDA.Foreign
import Janus.Backend.C.CUDA.Types
import Janus.Backend.C.Target
import qualified Janus.Command.Memory as M
import Janus.Command.Format (hformat, hputString)
import Janus.Command.IO (fclose, fopen)
import Janus.Command.Range (LoopHint (..))
import Janus.Command.TicToc (Tic (..), Toc (..), tic, toc)
import qualified System.IO as SIO
import Test.DejaFu.Conc (ConcIO, Condition, MemType, Trace, runConcurrent)
import Test.DejaFu.Schedule (Scheduler, roundRobinSched)
import Test.DejaFu.Settings (defaultMemType)

data Barrier m = Barrier
  { _barrierMVar :: CC.MVar m (Int, [CC.MVar m ()]),
    _barrierResetCount :: Int
  }

newBarrier :: (CC.MonadConc m) => Int -> m (Barrier m)
newBarrier n = flip Barrier n <$> CC.newMVar (n, [])

syncBarrier :: (CC.MonadConc m) => Barrier m -> m ()
syncBarrier (Barrier b reset) = do
  m <- CC.modifyMVarMasked b \case
    (0, _) -> pure ((0, []), Nothing)
    (1, ms) -> forM_ ms (flip CC.putMVar ()) >> pure ((reset, []), Nothing)
    (n, ms) -> do
      m <- CC.newEmptyMVar
      pure ((n - 1, m : ms), Just m)
  case m of
    Just m' -> CC.takeMVar m'
    Nothing -> pure ()

data Thread m = Thread
  { _threadWarpBarrier :: Barrier m,
    _threadBlockBarrier :: Barrier m,
    _threadGridBarrier :: Barrier m,
    _threadActive :: Bool,
    _threadInfo :: CUDAThreadInfo Identity,
    _threadFeatures :: CUDAFeatures,
    _threadSharedMem :: CC.MVar m (Map.Map Int (Ptr ())),
    _threadSharedCounter :: IORef Int,
    _threadWarpBuf :: Ptr Word64,
    _threadLaneId :: Int,
    _threadWarpSize :: Int,
    _threadAtomicLock :: CC.MVar m ()
  }

newtype CUDAM (m :: K.Type -> K.Type) a = CUDAM {runCUDAM :: ReaderT (Thread m) m a}
  deriving newtype
    ( Functor,
      Applicative,
      Monad,
      MonadFix,
      MonadReader (Thread m),
      MonadIO,
      Catch.MonadThrow,
      Catch.MonadCatch,
      Catch.MonadMask
    )

instance MonadTrans CUDAM where
  lift = CUDAM . lift

instance (CC.MonadConc m) => CmdSync (CUDAM m) where
  syncWarp = ask >>= lift . syncBarrier . _threadWarpBarrier
  syncBlock = ask >>= lift . syncBarrier . _threadBlockBarrier
  syncGrid = ask >>= lift . syncBarrier . _threadGridBarrier

foo :: (CC.MonadConc m, MonadIO m) => CUDAM m ()
foo = do
  info <- _threadInfo <$> ask
  liftIO $
    print
      ( runIdentity $ _cudaThreadInfoThreadIdxX info,
        runIdentity $ _cudaThreadInfoThreadIdxY info,
        runIdentity $ _cudaThreadInfoThreadIdxZ info,
        runIdentity $ _cudaThreadInfoBlockIdxX info,
        runIdentity $ _cudaThreadInfoBlockIdxY info,
        runIdentity $ _cudaThreadInfoBlockIdxZ info
      )
  syncWarp
  liftIO $
    print
      ( runIdentity $ _cudaThreadInfoThreadIdxX info,
        runIdentity $ _cudaThreadInfoThreadIdxY info,
        runIdentity $ _cudaThreadInfoThreadIdxZ info,
        runIdentity $ _cudaThreadInfoBlockIdxX info,
        runIdentity $ _cudaThreadInfoBlockIdxY info,
        runIdentity $ _cudaThreadInfoBlockIdxZ info
      )
  syncWarp

launchCUDAMWithFeatures :: (CC.MonadConc m, Catch.MonadMask m, MonadIO m) => CUDAFeatures -> CUlaunchConfig -> CUDAM m () -> m ()
launchCUDAMWithFeatures fs conf (CUDAM m) = do
  liftIO $ SIO.hSetBuffering SIO.stdout SIO.LineBuffering
  let gridDimX = fromIntegral (conf ^. cuLaunchConfigGridDimX) :: Int
      gridDimY = fromIntegral (conf ^. cuLaunchConfigGridDimY) :: Int
      gridDimZ = fromIntegral (conf ^. cuLaunchConfigGridDimZ) :: Int
      blockDimX = fromIntegral (conf ^. cuLaunchConfigBlockDimX) :: Int
      blockDimY = fromIntegral (conf ^. cuLaunchConfigBlockDimY) :: Int
      blockDimZ = fromIntegral (conf ^. cuLaunchConfigBlockDimZ) :: Int
      blockCount = gridDimX * gridDimY * gridDimZ
      blockSize = blockDimX * blockDimY * blockDimZ
      warpsPerBlock = (blockSize + cudaWarpSize - 1) `quot` cudaWarpSize
  gridBarrier <- newBarrier (blockCount * blockSize)
  blockBarriers <- V.generateM blockCount $ \_ -> newBarrier blockSize
  blockSharedMems <- V.generateM blockCount $ \_ -> CC.newMVar Map.empty
  warpBarriers <- V.generateM blockCount $ \_ ->
    V.generateM warpsPerBlock $ \w ->
      newBarrier (min cudaWarpSize (blockSize - w * cudaWarpSize))
  warpBufs <- V.generateM blockCount $ \_ ->
    V.generateM warpsPerBlock $ \_ ->
      liftIO (callocBytes (cudaWarpSize * 8))
  atomicLock <- CC.newMVar ()
  let cleanup = do
        V.forM_ blockSharedMems $ \mv -> do
          mp <- CC.readMVar mv
          liftIO $ mapM_ Foreign.Marshal.Alloc.free (Map.elems mp)
        V.forM_ warpBufs $ \wb ->
          V.forM_ wb (liftIO . Foreign.Marshal.Alloc.free)
  Catch.finally
    ( CCA.forConcurrently_ [(b, t) | b <- [0 .. blockCount - 1], t <- [0 .. blockSize - 1]] $ \(b, t) -> do
        let w = t `quot` cudaWarpSize
            lane = t `rem` cudaWarpSize
            wSize = min cudaWarpSize (blockSize - w * cudaWarpSize)
            info =
              CUDAThreadInfo
                { _cudaThreadInfoBlockIdxX = Identity $ fromIntegral (b `rem` gridDimX),
                  _cudaThreadInfoBlockIdxY = Identity $ fromIntegral ((b `quot` gridDimX) `rem` gridDimY),
                  _cudaThreadInfoBlockIdxZ = Identity $ fromIntegral ((b `quot` (gridDimX * gridDimY)) `rem` gridDimZ),
                  _cudaThreadInfoBlockDimX = Identity $ fromIntegral blockDimX,
                  _cudaThreadInfoBlockDimY = Identity $ fromIntegral blockDimY,
                  _cudaThreadInfoBlockDimZ = Identity $ fromIntegral blockDimZ,
                  _cudaThreadInfoThreadIdxX = Identity $ fromIntegral (t `rem` blockDimX),
                  _cudaThreadInfoThreadIdxY = Identity $ fromIntegral ((t `quot` blockDimX) `rem` blockDimY),
                  _cudaThreadInfoThreadIdxZ = Identity $ fromIntegral ((t `quot` (blockDimX * blockDimY)) `rem` blockDimZ),
                  _cudaThreadInfoGridDimX = Identity $ fromIntegral gridDimX,
                  _cudaThreadInfoGridDimY = Identity $ fromIntegral gridDimY,
                  _cudaThreadInfoGridDimZ = Identity $ fromIntegral gridDimZ
                }
        sharedCtr <- liftIO (newIORef 0)
        let thread =
              Thread
                { _threadWarpBarrier = (warpBarriers V.! b) V.! w,
                  _threadBlockBarrier = blockBarriers V.! b,
                  _threadGridBarrier = gridBarrier,
                  _threadActive = True,
                  _threadInfo = info,
                  _threadFeatures = fs,
                  _threadSharedMem = blockSharedMems V.! b,
                  _threadSharedCounter = sharedCtr,
                  _threadWarpBuf = (warpBufs V.! b) V.! w,
                  _threadLaneId = lane,
                  _threadWarpSize = wSize,
                  _threadAtomicLock = atomicLock
                }
        runReaderT m thread
    )
    cleanup

launchCUDAM :: (CC.MonadConc m, Catch.MonadMask m, MonadIO m) => CUlaunchConfig -> CUDAM m () -> m ()
launchCUDAM = launchCUDAMWithFeatures cudaSM80

--------------------------------------------------------------------------------
-- Shared CUDAM Command Helpers

cudaAskThreadInfo :: forall m e. (Monad m, Coercible (Identity Int32) (e Int32)) => CUDAM m (CUDAThreadInfo e)
cudaAskThreadInfo = asks (mapCUDAThreadInfo (coerce :: Identity Int32 -> e Int32) . _threadInfo)

cudaLocalThreadInfo ::
  forall m e a.
  (Monad m, Coercible (Identity Int32) (e Int32)) =>
  (CUDAThreadInfo e -> CUDAThreadInfo e) ->
  CUDAM m a ->
  CUDAM m a
cudaLocalThreadInfo f =
  local
    ( \th ->
        th
          { _threadInfo =
              mapCUDAThreadInfo
                (coerce :: e Int32 -> Identity Int32)
                (f (mapCUDAThreadInfo (coerce :: Identity Int32 -> e Int32) (_threadInfo th)))
          }
    )

cudaMalloc :: (MonadIO m) => Identity Int64 -> CUDAM m (Identity (Ptr ()))
cudaMalloc = liftIO . M.malloc @IO @Identity

cudaCalloc :: (MonadIO m) => Identity Int64 -> Identity Int64 -> CUDAM m (Identity (Ptr ()))
cudaCalloc n s = liftIO $ M.calloc @IO @Identity n s

cudaRealloc :: (MonadIO m) => Identity (Ptr ()) -> Identity Int64 -> CUDAM m (Identity (Ptr ()))
cudaRealloc p n = liftIO $ M.realloc @IO @Identity p n

cudaFree :: (MonadIO m) => Identity (Ptr ()) -> CUDAM m ()
cudaFree = liftIO . M.free @IO @Identity

cudaAlignedMalloc :: (MonadIO m) => Identity Int64 -> Identity Int64 -> CUDAM m (Identity (Ptr ()))
cudaAlignedMalloc sz al = liftIO $ M.alignedMalloc @IO @Identity sz al

cudaMemcpy :: (MonadIO m) => Identity (Ptr ()) -> Identity (Ptr ()) -> Identity Int64 -> CUDAM m ()
cudaMemcpy dst src n = liftIO $ M.cmdMemcpy @IO @Identity dst src n

cudaMemmove :: (MonadIO m) => Identity (Ptr ()) -> Identity (Ptr ()) -> Identity Int64 -> CUDAM m ()
cudaMemmove dst src n = liftIO $ M.cmdMemmove @IO @Identity dst src n

cudaMemset :: (MonadIO m) => Identity (Ptr ()) -> Identity Word8 -> Identity Int64 -> CUDAM m ()
cudaMemset dst val n = liftIO $ M.cmdMemset @IO @Identity dst val n

cudaPeek :: (MonadIO m, Storable a) => Identity (Ptr a) -> CUDAM m (Identity a)
cudaPeek = liftIO . M.peek @IO @Identity

cudaPoke :: (MonadIO m, Storable a) => Identity (Ptr a) -> Identity a -> CUDAM m ()
cudaPoke p a = liftIO $ M.poke @IO @Identity p a

cudaPeekElemOff :: (MonadIO m, Storable a) => Identity (Ptr a) -> Identity Int64 -> CUDAM m (Identity a)
cudaPeekElemOff p i = liftIO $ M.peekElemOff @IO @Identity p i

cudaPokeElemOff :: (MonadIO m, Storable a) => Identity (Ptr a) -> Identity a -> Identity Int64 -> CUDAM m ()
cudaPokeElemOff p a i = liftIO $ M.pokeElemOff @IO @Identity p a i

cudaWithRefPtr ::
  (Catch.MonadMask m, MonadIO m, Storable a) =>
  IORef a ->
  (Identity (Ptr a) -> CUDAM m b) ->
  CUDAM m b
cudaWithRefPtr r f = do
  r' <- liftIO $ readIORef r
  Catch.bracket (liftIO malloc) (liftIO . Foreign.Marshal.Alloc.free) $ \p -> do
    liftIO $ poke p r'
    b <- f (Identity p)
    liftIO (peek p >>= writeIORef r)
    pure b

cudaWithStackBytes ::
  (Catch.MonadMask m, MonadIO m) =>
  Int ->
  (Identity (Ptr Word8) -> CUDAM m b) ->
  CUDAM m b
cudaWithStackBytes nBytes f = do
  let sz = fromIntegral (max 64 (((max 1 nBytes + 63) `div` 64) * 64)) :: Int64
  Catch.bracket
    (liftIO (M.alignedMalloc @IO @Identity (Identity sz) (Identity 64)))
    (liftIO . M.free @IO @Identity)
    (\(Identity p) -> f (Identity (castPtr p)))

cudaSwitchCase_ :: (Monad m) => Identity Int64 -> [(Int, CUDAM m ())] -> CUDAM m () -> CUDAM m ()
cudaSwitchCase_ _ [] def = def
cudaSwitchCase_ i' ((i, c) : cs) def =
  if fromIntegral (runIdentity i') == i
    then c
    else cudaSwitchCase_ i' cs def

cudaComputedGoto :: (Monad m) => Identity Int64 -> [CUDAM m (Identity Int64)] -> CUDAM m ()
cudaComputedGoto (Identity initIdx) blocks = go (fromIntegral initIdx)
  where
    n = length blocks
    go idx
      | idx < 0 || idx >= n = pure ()
      | otherwise = do
          Identity nxt <- blocks !! idx
          go (fromIntegral nxt)

cudaIfThenElseM_ :: (Monad m) => Identity Bool -> CUDAM m () -> CUDAM m () -> CUDAM m ()
cudaIfThenElseM_ (Identity p) a b = if p then a else b

cudaFopen :: (MonadIO m) => Identity (Ptr CChar) -> Identity (Ptr CChar) -> CUDAM m (Identity (Ptr CFile))
cudaFopen h mode = liftIO $ fopen @IO @Identity h mode

cudaFclose :: (MonadIO m) => Identity (Ptr CFile) -> CUDAM m (Identity CInt)
cudaFclose = liftIO . fclose @IO @Identity

cudaWithString :: (Catch.MonadMask m, MonadIO m) => String -> (Identity CString -> CUDAM m a) -> CUDAM m a
cudaWithString s f =
  Catch.bracket (liftIO $ newCString s) (liftIO . Foreign.Marshal.Alloc.free) (f . Identity)

cudaHputString :: (MonadIO m) => Identity (Ptr CFile) -> Identity CString -> CUDAM m ()
cudaHputString h s = liftIO $ hputString @IO @Identity h s

cudaHformat :: (MonadIO m, Show a) => Identity (Ptr CFile) -> Identity a -> String -> CUDAM m ()
cudaHformat h a term = liftIO $ hformat @IO @Identity h a term

cudaNewRef :: (MonadIO m) => Identity a -> CUDAM m (IORef a)
cudaNewRef (Identity a) = liftIO $ newIORef a

cudaNewRef' :: (MonadIO m) => CUDAM m (IORef a)
cudaNewRef' = liftIO $ newIORef undefined

cudaReadRef :: (MonadIO m) => IORef a -> CUDAM m (Identity a)
cudaReadRef r = Identity <$> liftIO (readIORef r)

cudaWriteRef :: (MonadIO m) => IORef a -> Identity a -> CUDAM m ()
cudaWriteRef r (Identity a) = liftIO $ writeIORef r a

cudaWhileM :: (MonadIO m) => Identity Bool -> (IORef Bool -> CUDAM m ()) -> CUDAM m ()
cudaWhileM (Identity c) body = do
  r <- liftIO $ newIORef c
  let go = do
        r' <- liftIO $ readIORef r
        when r' $ body r >> go
  go

cudaRangeM :: (Monad m) => Identity Int64 -> Identity Int64 -> (Identity Int64 -> CUDAM m ()) -> CUDAM m ()
cudaRangeM (Identity l0) (Identity u0) body = go l0
  where
    go !i
      | i < u0 = body (Identity i) >> go (i + 1)
      | otherwise = pure ()
{-# INLINE cudaRangeM #-}

cudaRangeHintM :: (Monad m) => LoopHint -> Identity Int64 -> Identity Int64 -> (Identity Int64 -> CUDAM m ()) -> CUDAM m ()
cudaRangeHintM hint (Identity l0) (Identity u0) body = go l0
  where
    !st = max 1 (lhStep hint)
    go !i
      | i < u0 = body (Identity i) >> go (i + st)
      | otherwise = pure ()
{-# INLINE cudaRangeHintM #-}

cudaTic :: (MonadIO m) => CUDAM m Word64
cudaTic = runIdentity . getTic <$> liftIO (tic @IO @Identity)

cudaToc :: (MonadIO m) => CUDAM m Word64
cudaToc = runIdentity . getToc <$> liftIO (toc @IO @Identity)

--------------------------------------------------------------------------------
-- Concrete IO and DejaFu CPU CUDA Monads & Launchers

newtype CUDAIOM a = CUDAIOM {getCUDAIOM :: CUDAM IO a}
  deriving newtype
    ( Functor,
      Applicative,
      Monad,
      MonadFix,
      MonadIO,
      Catch.MonadThrow,
      Catch.MonadCatch,
      Catch.MonadMask,
      CmdSync
    )

newtype CUDADejaFuM a = CUDADejaFuM {getCUDADejaFuM :: CUDAM ConcIO a}
  deriving newtype
    ( Functor,
      Applicative,
      Monad,
      MonadIO,
      Catch.MonadThrow,
      Catch.MonadCatch,
      Catch.MonadMask,
      CmdSync
    )

launchCUDAIOMWithFeatures :: CUDAFeatures -> CUlaunchConfig -> CUDAIOM () -> IO ()
launchCUDAIOMWithFeatures fs conf (CUDAIOM (CUDAM m)) = do
  SIO.hSetBuffering SIO.stdout SIO.LineBuffering
  let gridDimX = fromIntegral (conf ^. cuLaunchConfigGridDimX) :: Int
      gridDimY = fromIntegral (conf ^. cuLaunchConfigGridDimY) :: Int
      gridDimZ = fromIntegral (conf ^. cuLaunchConfigGridDimZ) :: Int
      blockDimX = fromIntegral (conf ^. cuLaunchConfigBlockDimX) :: Int
      blockDimY = fromIntegral (conf ^. cuLaunchConfigBlockDimY) :: Int
      blockDimZ = fromIntegral (conf ^. cuLaunchConfigBlockDimZ) :: Int
      blockCount = gridDimX * gridDimY * gridDimZ
      blockSize = blockDimX * blockDimY * blockDimZ
      warpsPerBlock = (blockSize + cudaWarpSize - 1) `quot` cudaWarpSize
  when (blockCount > 0 && blockSize > 0) $ do
    blockBarrier <- newBarrier blockSize
    blockSharedMem <- CC.newMVar Map.empty
    warpBarriers <-
      V.generateM warpsPerBlock $ \w ->
        newBarrier (min cudaWarpSize (blockSize - w * cudaWarpSize))
    warpBufs <-
      V.generateM warpsPerBlock $ \_ ->
        callocBytes (cudaWarpSize * 8)
    atomicLock <- CC.newMVar ()
    let freeBlockShared =
          CC.modifyMVar_ blockSharedMem $ \mp -> do
            mapM_ Foreign.Marshal.Alloc.free (Map.elems mp)
            pure Map.empty
        cleanupAll = do
          freeBlockShared
          V.forM_ warpBufs Foreign.Marshal.Alloc.free
    finally
      ( forM_ [0 .. blockCount - 1] $ \b -> do
          let bx = Identity (fromIntegral (b `rem` gridDimX))
              by = Identity (fromIntegral ((b `quot` gridDimX) `rem` gridDimY))
              bz = Identity (fromIntegral (b `quot` (gridDimX * gridDimY)))
              mkThread t = do
                let w = t `quot` cudaWarpSize
                    lane = t `rem` cudaWarpSize
                    wSize = min cudaWarpSize (blockSize - w * cudaWarpSize)
                    info =
                      CUDAThreadInfo
                        { _cudaThreadInfoBlockIdxX = bx,
                          _cudaThreadInfoBlockIdxY = by,
                          _cudaThreadInfoBlockIdxZ = bz,
                          _cudaThreadInfoBlockDimX = Identity (fromIntegral blockDimX),
                          _cudaThreadInfoBlockDimY = Identity (fromIntegral blockDimY),
                          _cudaThreadInfoBlockDimZ = Identity (fromIntegral blockDimZ),
                          _cudaThreadInfoThreadIdxX = Identity (fromIntegral (t `rem` blockDimX)),
                          _cudaThreadInfoThreadIdxY = Identity (fromIntegral ((t `quot` blockDimX) `rem` blockDimY)),
                          _cudaThreadInfoThreadIdxZ = Identity (fromIntegral (t `quot` (blockDimX * blockDimY))),
                          _cudaThreadInfoGridDimX = Identity (fromIntegral gridDimX),
                          _cudaThreadInfoGridDimY = Identity (fromIntegral gridDimY),
                          _cudaThreadInfoGridDimZ = Identity (fromIntegral gridDimZ)
                        }
                sharedCtr <- newIORef 0
                pure
                  Thread
                    { _threadWarpBarrier = warpBarriers V.! w,
                      _threadBlockBarrier = blockBarrier,
                      _threadGridBarrier = blockBarrier,
                      _threadActive = True,
                      _threadInfo = info,
                      _threadFeatures = fs,
                      _threadSharedMem = blockSharedMem,
                      _threadSharedCounter = sharedCtr,
                      _threadWarpBuf = warpBufs V.! w,
                      _threadLaneId = lane,
                      _threadWarpSize = wSize,
                      _threadAtomicLock = atomicLock
                    }
          finally
            ( if blockSize == 1
                then mkThread 0 >>= runReaderT m
                else do
                  done <- newEmptyMVar
                  remRef <- newIORef blockSize
                  errRef <- newIORef (Nothing :: Maybe SomeException)
                  tids <- forM [0 .. blockSize - 1] $ \t -> do
                    thread <- mkThread t
                    forkIOWithUnmask $ \unmask -> do
                      res <- try (unmask (runReaderT m thread))
                      case res of
                        Left ex -> do
                          atomicModifyIORef' errRef (\cur -> (case cur of Nothing -> Just ex; Just _ -> cur, ()))
                          void (tryPutMVar done ())
                        Right () -> do
                          nLeft <- atomicModifyIORef' remRef (\k -> let k' = k - 1 in (k', k'))
                          when (nLeft == 0) (void (tryPutMVar done ()))
                  takeMVar done
                  mErr <- readIORef errRef
                  case mErr of
                    Just ex -> mapM_ killThread tids >> throwIO ex
                    Nothing -> pure ()
            )
            freeBlockShared
      )
      cleanupAll

launchCUDAIOM :: CUlaunchConfig -> CUDAIOM () -> IO ()
launchCUDAIOM conf m = do
  fs <- observeDefaultCUDAFeatures
  launchCUDAIOMWithFeatures fs conf m

-- | Cooperative CPU-CUDA simulator launcher where all @(block, thread)@ pairs
-- execute concurrently and share a grid-wide barrier ('syncGrid').
launchCUDAIOMCooperativeWithFeatures :: CUDAFeatures -> CUlaunchConfig -> CUDAIOM () -> IO ()
launchCUDAIOMCooperativeWithFeatures fs conf (CUDAIOM (CUDAM m)) = do
  SIO.hSetBuffering SIO.stdout SIO.LineBuffering
  let gridDimX = fromIntegral (conf ^. cuLaunchConfigGridDimX) :: Int
      gridDimY = fromIntegral (conf ^. cuLaunchConfigGridDimY) :: Int
      gridDimZ = fromIntegral (conf ^. cuLaunchConfigGridDimZ) :: Int
      blockDimX = fromIntegral (conf ^. cuLaunchConfigBlockDimX) :: Int
      blockDimY = fromIntegral (conf ^. cuLaunchConfigBlockDimY) :: Int
      blockDimZ = fromIntegral (conf ^. cuLaunchConfigBlockDimZ) :: Int
      blockCount = gridDimX * gridDimY * gridDimZ
      blockSize = blockDimX * blockDimY * blockDimZ
      totalThreads = blockCount * blockSize
      warpsPerBlock = (blockSize + cudaWarpSize - 1) `quot` cudaWarpSize
  when (totalThreads > 0) $ do
    gridBarrier <- newBarrier totalThreads
    blockBarriers <- V.generateM blockCount $ \_ -> newBarrier blockSize
    blockSharedMems <- V.generateM blockCount $ \_ -> CC.newMVar Map.empty
    warpBarriers <- V.generateM blockCount $ \_ ->
      V.generateM warpsPerBlock $ \w ->
        newBarrier (min cudaWarpSize (blockSize - w * cudaWarpSize))
    warpBufs <- V.generateM blockCount $ \_ ->
      V.generateM warpsPerBlock $ \_ ->
        callocBytes (cudaWarpSize * 8)
    atomicLock <- CC.newMVar ()
    let cleanupAll = do
          V.forM_ blockSharedMems $ \mv -> do
            mp <- CC.readMVar mv
            mapM_ Foreign.Marshal.Alloc.free (Map.elems mp)
          V.forM_ warpBufs $ \wb ->
            V.forM_ wb Foreign.Marshal.Alloc.free
    finally
      ( if totalThreads == 1
          then do
            let info =
                  CUDAThreadInfo
                    { _cudaThreadInfoBlockIdxX = Identity 0,
                      _cudaThreadInfoBlockIdxY = Identity 0,
                      _cudaThreadInfoBlockIdxZ = Identity 0,
                      _cudaThreadInfoBlockDimX = Identity (fromIntegral blockDimX),
                      _cudaThreadInfoBlockDimY = Identity (fromIntegral blockDimY),
                      _cudaThreadInfoBlockDimZ = Identity (fromIntegral blockDimZ),
                      _cudaThreadInfoThreadIdxX = Identity 0,
                      _cudaThreadInfoThreadIdxY = Identity 0,
                      _cudaThreadInfoThreadIdxZ = Identity 0,
                      _cudaThreadInfoGridDimX = Identity (fromIntegral gridDimX),
                      _cudaThreadInfoGridDimY = Identity (fromIntegral gridDimY),
                      _cudaThreadInfoGridDimZ = Identity (fromIntegral gridDimZ)
                    }
            sharedCtr <- newIORef 0
            runReaderT
              m
              Thread
                { _threadWarpBarrier = (warpBarriers V.! 0) V.! 0,
                  _threadBlockBarrier = blockBarriers V.! 0,
                  _threadGridBarrier = gridBarrier,
                  _threadActive = True,
                  _threadInfo = info,
                  _threadFeatures = fs,
                  _threadSharedMem = blockSharedMems V.! 0,
                  _threadSharedCounter = sharedCtr,
                  _threadWarpBuf = (warpBufs V.! 0) V.! 0,
                  _threadLaneId = 0,
                  _threadWarpSize = 1,
                  _threadAtomicLock = atomicLock
                }
          else do
            done <- newEmptyMVar
            remRef <- newIORef totalThreads
            errRef <- newIORef (Nothing :: Maybe SomeException)
            tids <- forM [(b, t) | b <- [0 .. blockCount - 1], t <- [0 .. blockSize - 1]] $ \(b, t) -> do
              let bx = Identity (fromIntegral (b `rem` gridDimX))
                  by = Identity (fromIntegral ((b `quot` gridDimX) `rem` gridDimY))
                  bz = Identity (fromIntegral (b `quot` (gridDimX * gridDimY)))
                  w = t `quot` cudaWarpSize
                  lane = t `rem` cudaWarpSize
                  wSize = min cudaWarpSize (blockSize - w * cudaWarpSize)
                  info =
                    CUDAThreadInfo
                      { _cudaThreadInfoBlockIdxX = bx,
                        _cudaThreadInfoBlockIdxY = by,
                        _cudaThreadInfoBlockIdxZ = bz,
                        _cudaThreadInfoBlockDimX = Identity (fromIntegral blockDimX),
                        _cudaThreadInfoBlockDimY = Identity (fromIntegral blockDimY),
                        _cudaThreadInfoBlockDimZ = Identity (fromIntegral blockDimZ),
                        _cudaThreadInfoThreadIdxX = Identity (fromIntegral (t `rem` blockDimX)),
                        _cudaThreadInfoThreadIdxY = Identity (fromIntegral ((t `quot` blockDimX) `rem` blockDimY)),
                        _cudaThreadInfoThreadIdxZ = Identity (fromIntegral (t `quot` (blockDimX * blockDimY))),
                        _cudaThreadInfoGridDimX = Identity (fromIntegral gridDimX),
                        _cudaThreadInfoGridDimY = Identity (fromIntegral gridDimY),
                        _cudaThreadInfoGridDimZ = Identity (fromIntegral gridDimZ)
                      }
              sharedCtr <- newIORef 0
              let thread =
                    Thread
                      { _threadWarpBarrier = (warpBarriers V.! b) V.! w,
                        _threadBlockBarrier = blockBarriers V.! b,
                        _threadGridBarrier = gridBarrier,
                        _threadActive = True,
                        _threadInfo = info,
                        _threadFeatures = fs,
                        _threadSharedMem = blockSharedMems V.! b,
                        _threadSharedCounter = sharedCtr,
                        _threadWarpBuf = (warpBufs V.! b) V.! w,
                        _threadLaneId = lane,
                        _threadWarpSize = wSize,
                        _threadAtomicLock = atomicLock
                      }
              forkIOWithUnmask $ \unmask -> do
                res <- try (unmask (runReaderT m thread))
                case res of
                  Left ex -> do
                    atomicModifyIORef' errRef (\cur -> (case cur of Nothing -> Just ex; Just _ -> cur, ()))
                    void (tryPutMVar done ())
                  Right () -> do
                    nLeft <- atomicModifyIORef' remRef (\k -> let k' = k - 1 in (k', k'))
                    when (nLeft == 0) (void (tryPutMVar done ()))
            takeMVar done
            mErr <- readIORef errRef
            case mErr of
              Just ex -> mapM_ killThread tids >> throwIO ex
              Nothing -> pure ()
      )
      cleanupAll

launchCUDAIOMCooperative :: CUlaunchConfig -> CUDAIOM () -> IO ()
launchCUDAIOMCooperative conf m = do
  fs <- observeDefaultCUDAFeatures
  launchCUDAIOMCooperativeWithFeatures fs conf m

-- | Fast direct CPU-CUDA simulator launcher for strictly sync-free kernels
-- (no 'syncBlock', 'syncWarp', shared memory, or warp shuffles) with a
-- thread-independent @setup@ phase that executes ONCE per launch and returns
-- the per-thread body action. Executes every @(block, thread)@ sequentially
-- on the calling thread with zero 'forkIO' threads, zero barrier 'MVar's,
-- zero per-thread setup overhead, and O(1) memory.
launchCUDAIOMSyncFreeSetupWithFeatures :: CUDAFeatures -> CUlaunchConfig -> CUDAIOM (CUDAIOM ()) -> IO ()
launchCUDAIOMSyncFreeSetupWithFeatures fs conf (CUDAIOM (CUDAM setupM)) = do
  let !gridDimX = fromIntegral (conf ^. cuLaunchConfigGridDimX) :: Int
      !gridDimY = fromIntegral (conf ^. cuLaunchConfigGridDimY) :: Int
      !gridDimZ = fromIntegral (conf ^. cuLaunchConfigGridDimZ) :: Int
      !blockDimX = fromIntegral (conf ^. cuLaunchConfigBlockDimX) :: Int
      !blockDimY = fromIntegral (conf ^. cuLaunchConfigBlockDimY) :: Int
      !blockDimZ = fromIntegral (conf ^. cuLaunchConfigBlockDimZ) :: Int
      !blockCount = gridDimX * gridDimY * gridDimZ
      !blockSize = blockDimX * blockDimY * blockDimZ
      !bDimX = Identity (fromIntegral blockDimX)
      !bDimY = Identity (fromIntegral blockDimY)
      !bDimZ = Identity (fromIntegral blockDimZ)
      !gDimX = Identity (fromIntegral gridDimX)
      !gDimY = Identity (fromIntegral gridDimY)
      !gDimZ = Identity (fromIntegral gridDimZ)
      !gDimXY = gridDimX * gridDimY
      !bDimXY = blockDimX * blockDimY
  when (blockCount > 0 && blockSize > 0) $ do
    dummyBarrier <- newBarrier 1
    blockSharedMem <- CC.newMVar Map.empty
    atomicLock <- CC.newMVar ()
    sharedCtr <- newIORef 0
    let cleanup =
          CC.modifyMVar_ blockSharedMem $ \mp -> do
            mapM_ Foreign.Marshal.Alloc.free (Map.elems mp)
            pure Map.empty
        !setupInfo =
          CUDAThreadInfo
            { _cudaThreadInfoBlockIdxX = Identity 0,
              _cudaThreadInfoBlockIdxY = Identity 0,
              _cudaThreadInfoBlockIdxZ = Identity 0,
              _cudaThreadInfoBlockDimX = bDimX,
              _cudaThreadInfoBlockDimY = bDimY,
              _cudaThreadInfoBlockDimZ = bDimZ,
              _cudaThreadInfoThreadIdxX = Identity 0,
              _cudaThreadInfoThreadIdxY = Identity 0,
              _cudaThreadInfoThreadIdxZ = Identity 0,
              _cudaThreadInfoGridDimX = gDimX,
              _cudaThreadInfoGridDimY = gDimY,
              _cudaThreadInfoGridDimZ = gDimZ
            }
        !setupThread =
          Thread
            { _threadWarpBarrier = dummyBarrier,
              _threadBlockBarrier = dummyBarrier,
              _threadGridBarrier = dummyBarrier,
              _threadActive = True,
              _threadInfo = setupInfo,
              _threadFeatures = fs,
              _threadSharedMem = blockSharedMem,
              _threadSharedCounter = sharedCtr,
              _threadWarpBuf = nullPtr,
              _threadLaneId = 0,
              _threadWarpSize = min cudaWarpSize blockSize,
              _threadAtomicLock = atomicLock
            }
    finally
      ( do
          CUDAIOM (CUDAM bodyM) <- runReaderT setupM setupThread
          let goB !b
                | b >= blockCount = pure ()
                | otherwise = do
                    let !bx = Identity (fromIntegral (b `rem` gridDimX))
                        !by = Identity (fromIntegral ((b `quot` gridDimX) `rem` gridDimY))
                        !bz = Identity (fromIntegral (b `quot` gDimXY))
                        goT !t
                          | t >= blockSize = pure ()
                          | otherwise = do
                              let !w = t `quot` cudaWarpSize
                                  !lane = t `rem` cudaWarpSize
                                  !wSize = min cudaWarpSize (blockSize - w * cudaWarpSize)
                                  !info =
                                    CUDAThreadInfo
                                      { _cudaThreadInfoBlockIdxX = bx,
                                        _cudaThreadInfoBlockIdxY = by,
                                        _cudaThreadInfoBlockIdxZ = bz,
                                        _cudaThreadInfoBlockDimX = bDimX,
                                        _cudaThreadInfoBlockDimY = bDimY,
                                        _cudaThreadInfoBlockDimZ = bDimZ,
                                        _cudaThreadInfoThreadIdxX = Identity (fromIntegral (t `rem` blockDimX)),
                                        _cudaThreadInfoThreadIdxY = Identity (fromIntegral ((t `quot` blockDimX) `rem` blockDimY)),
                                        _cudaThreadInfoThreadIdxZ = Identity (fromIntegral (t `quot` bDimXY)),
                                        _cudaThreadInfoGridDimX = gDimX,
                                        _cudaThreadInfoGridDimY = gDimY,
                                        _cudaThreadInfoGridDimZ = gDimZ
                                      }
                                  !thread =
                                    Thread
                                      { _threadWarpBarrier = dummyBarrier,
                                        _threadBlockBarrier = dummyBarrier,
                                        _threadGridBarrier = dummyBarrier,
                                        _threadActive = True,
                                        _threadInfo = info,
                                        _threadFeatures = fs,
                                        _threadSharedMem = blockSharedMem,
                                        _threadSharedCounter = sharedCtr,
                                        _threadWarpBuf = nullPtr,
                                        _threadLaneId = lane,
                                        _threadWarpSize = wSize,
                                        _threadAtomicLock = atomicLock
                                      }
                              runReaderT bodyM thread
                              goT (t + 1)
                    goT 0
                    goB (b + 1)
          goB 0
      )
      cleanup

launchCUDAIOMSyncFreeSetup :: CUlaunchConfig -> CUDAIOM (CUDAIOM ()) -> IO ()
launchCUDAIOMSyncFreeSetup conf m = do
  fs <- observeDefaultCUDAFeatures
  launchCUDAIOMSyncFreeSetupWithFeatures fs conf m

-- | Fast direct CPU-CUDA simulator launcher for strictly sync-free kernels
-- (no 'syncBlock', 'syncWarp', shared memory, or warp shuffles). Executes
-- every @(block, thread)@ sequentially on the calling thread with zero
-- 'forkIO' threads, zero barrier 'MVar's, and O(1) memory.
launchCUDAIOMSyncFreeWithFeatures :: CUDAFeatures -> CUlaunchConfig -> CUDAIOM () -> IO ()
launchCUDAIOMSyncFreeWithFeatures fs conf act =
  launchCUDAIOMSyncFreeSetupWithFeatures fs conf (pure act)

launchCUDAIOMSyncFree :: CUlaunchConfig -> CUDAIOM () -> IO ()
launchCUDAIOMSyncFree conf m = do
  fs <- observeDefaultCUDAFeatures
  launchCUDAIOMSyncFreeWithFeatures fs conf m

launchCUDADejaFuMWithFeatures ::
  CUDAFeatures ->
  Scheduler s ->
  MemType ->
  s ->
  CUlaunchConfig ->
  CUDADejaFuM () ->
  IO (Either Condition (), s, Trace)
launchCUDADejaFuMWithFeatures fs sched mem s conf (CUDADejaFuM m) =
  runConcurrent sched mem s (launchCUDAMWithFeatures fs conf m)

launchCUDADejaFuMWith ::
  Scheduler s ->
  MemType ->
  s ->
  CUlaunchConfig ->
  CUDADejaFuM () ->
  IO (Either Condition (), s, Trace)
launchCUDADejaFuMWith = launchCUDADejaFuMWithFeatures cudaSM80

launchCUDADejaFuM :: CUlaunchConfig -> CUDADejaFuM () -> IO (Either Condition (), Trace)
launchCUDADejaFuM conf m = do
  (res, (), trace) <- launchCUDADejaFuMWith roundRobinSched defaultMemType () conf m
  pure (res, trace)

askCUDAIOFeatures :: CUDAIOM CUDAFeatures
askCUDAIOFeatures = CUDAIOM (asks _threadFeatures)

askCUDADejaFuFeatures :: CUDADejaFuM CUDAFeatures
askCUDADejaFuFeatures = CUDADejaFuM (asks _threadFeatures)
