{-# LANGUAGE ForeignFunctionInterface #-}

-- | Low-level FFI bindings to Janus's Argobots execution-stream pool
-- (@cbits/janus_abt.c@).
module Janus.CBits.Argobots
  ( JanusAbtWorkerFn,
    JanusAbtGridFn,
    janusAbtInit,
    janusAbtFinalize,
    janusAbtSetNumXstreams,
    janusAbtNumXstreams,
    withArgobotsXstreams,
    c_janus_abt_parallel_for,
    c_janus_abt_parallel_for_addr,
    c_janus_abt_launch_grid_addr,
    c_janus_abt_sync_warp_addr,
    c_janus_abt_sync_block_addr,
    c_janus_abt_sync_grid_addr,
    c_janus_abt_num_xstreams_addr,
    getAbtGridLaunchCount,
    resetAbtGridLaunchCount,
    getAbtPforLaunchCount,
    resetAbtPforLaunchCount,
    withAbtGridLaunchCount,
    withAbtLaunchCounts,
    c_janus_abt_query_libdir,
    c_janus_abt_scratch_acquire,
    c_janus_abt_scratch_release,
    c_janus_abt_scratch_acquire_addr,
    c_janus_abt_scratch_release_addr,
  )
where

import Control.Concurrent (rtsSupportsBoundThreads, runInBoundThread)
import Control.Exception (bracket)
import Data.Int (Int32, Int64)
import Data.Word (Word64)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Ptr (FunPtr, Ptr)

type JanusAbtWorkerFn = Int32 -> Int64 -> Int64 -> Ptr () -> IO ()

type JanusAbtGridFn = Ptr () -> Ptr () -> IO ()

foreign import ccall safe "janus_abt_init"
  c_janus_abt_init :: CInt -> IO CInt

foreign import ccall safe "janus_abt_finalize"
  c_janus_abt_finalize :: IO ()

foreign import ccall safe "janus_abt_set_num_xstreams"
  c_janus_abt_set_num_xstreams :: CInt -> IO CInt

foreign import ccall unsafe "janus_abt_num_xstreams"
  c_janus_abt_num_xstreams :: IO CInt

foreign import ccall "&janus_abt_num_xstreams"
  c_janus_abt_num_xstreams_addr :: FunPtr (IO CInt)

foreign import ccall safe "janus_abt_parallel_for"
  c_janus_abt_parallel_for ::
    Int64 ->
    Int64 ->
    Int64 ->
    Ptr () ->
    FunPtr JanusAbtWorkerFn ->
    IO ()

foreign import ccall "&janus_abt_parallel_for"
  c_janus_abt_parallel_for_addr ::
    FunPtr (Int64 -> Int64 -> Int64 -> Ptr () -> FunPtr JanusAbtWorkerFn -> IO ())

foreign import ccall "&janus_abt_launch_grid"
  c_janus_abt_launch_grid_addr ::
    FunPtr (Ptr () -> Ptr () -> FunPtr JanusAbtGridFn -> IO ())

foreign import ccall "&janus_abt_sync_warp"
  c_janus_abt_sync_warp_addr :: FunPtr (Ptr () -> IO ())

foreign import ccall "&janus_abt_sync_block"
  c_janus_abt_sync_block_addr :: FunPtr (Ptr () -> IO ())

foreign import ccall "&janus_abt_sync_grid"
  c_janus_abt_sync_grid_addr :: FunPtr (Ptr () -> IO ())

foreign import ccall unsafe "janus_abt_get_grid_launch_count"
  c_janus_abt_get_grid_launch_count :: IO Word64

foreign import ccall unsafe "janus_abt_reset_grid_launch_count"
  c_janus_abt_reset_grid_launch_count :: IO ()

foreign import ccall unsafe "janus_abt_get_pfor_launch_count"
  c_janus_abt_get_pfor_launch_count :: IO Word64

foreign import ccall unsafe "janus_abt_reset_pfor_launch_count"
  c_janus_abt_reset_pfor_launch_count :: IO ()

foreign import ccall unsafe "janus_abt_get_thread_grid_launch_count"
  c_janus_abt_get_thread_grid_launch_count :: IO Word64

foreign import ccall unsafe "janus_abt_get_thread_pfor_launch_count"
  c_janus_abt_get_thread_pfor_launch_count :: IO Word64

foreign import ccall unsafe "janus_abt_query_libdir"
  c_janus_abt_query_libdir :: CString -> CInt -> IO CInt

foreign import ccall unsafe "janus_abt_scratch_acquire"
  c_janus_abt_scratch_acquire :: CSize -> IO (Ptr ())

foreign import ccall unsafe "janus_abt_scratch_release"
  c_janus_abt_scratch_release :: Ptr () -> IO ()

foreign import ccall "&janus_abt_scratch_acquire"
  c_janus_abt_scratch_acquire_addr :: FunPtr (CSize -> IO (Ptr ()))

foreign import ccall "&janus_abt_scratch_release"
  c_janus_abt_scratch_release_addr :: FunPtr (Ptr () -> IO ())

janusAbtInit :: Int -> IO Int
janusAbtInit n = fromIntegral <$> c_janus_abt_init (fromIntegral n)

janusAbtFinalize :: IO ()
janusAbtFinalize = c_janus_abt_finalize

janusAbtSetNumXstreams :: Int -> IO Int
janusAbtSetNumXstreams n = fromIntegral <$> c_janus_abt_set_num_xstreams (fromIntegral n)

janusAbtNumXstreams :: IO Int
janusAbtNumXstreams = fromIntegral <$> c_janus_abt_num_xstreams

getAbtGridLaunchCount :: IO Word64
getAbtGridLaunchCount = c_janus_abt_get_grid_launch_count

resetAbtGridLaunchCount :: IO ()
resetAbtGridLaunchCount = c_janus_abt_reset_grid_launch_count

getAbtPforLaunchCount :: IO Word64
getAbtPforLaunchCount = c_janus_abt_get_pfor_launch_count

resetAbtPforLaunchCount :: IO ()
resetAbtPforLaunchCount = c_janus_abt_reset_pfor_launch_count

runPinnedThread :: IO a -> IO a
runPinnedThread act
  | rtsSupportsBoundThreads = runInBoundThread act
  | otherwise = act

-- | Measure the delta in Argobots grid launches performed during an action on
-- the calling OS thread (safe under concurrent threaded test runners).
withAbtGridLaunchCount :: IO a -> IO (a, Word64)
withAbtGridLaunchCount act = runPinnedThread $ do
  g0 <- c_janus_abt_get_thread_grid_launch_count
  res <- act
  g1 <- c_janus_abt_get_thread_grid_launch_count
  pure (res, g1 - g0)

-- | Measure both Argobots grid launches and legacy @parallel_for@ launches
-- performed during an action on the calling OS thread:
-- @(result, gridLaunches, pforLaunches)@.
withAbtLaunchCounts :: IO a -> IO (a, Word64, Word64)
withAbtLaunchCounts act = runPinnedThread $ do
  g0 <- c_janus_abt_get_thread_grid_launch_count
  p0 <- c_janus_abt_get_thread_pfor_launch_count
  res <- act
  g1 <- c_janus_abt_get_thread_grid_launch_count
  p1 <- c_janus_abt_get_thread_pfor_launch_count
  pure (res, g1 - g0, p1 - p0)

-- | Temporarily configure the Argobots execution-stream count for the duration
-- of an action, restoring the previous count afterwards.
withArgobotsXstreams :: Int -> IO a -> IO a
withArgobotsXstreams n act = do
  prev <- janusAbtNumXstreams
  bracket
    (janusAbtSetNumXstreams n)
    (\_ -> janusAbtSetNumXstreams prev >> pure ())
    (\_ -> act)
