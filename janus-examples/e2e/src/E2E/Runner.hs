{-# LANGUAGE ScopedTypeVariables #-}

module E2E.Runner
  ( withTempDir
  , withReadOnlyDir
  , runProcessWithTimeout
  , runBinaryRaw
  , runExample
  , runExampleCached
  , runExampleWithCustomDirs
  , runExampleNoOutFlag
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (modifyMVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, catch, finally, throwIO)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import GHC.IO.Exception (IOErrorType(UnsupportedOperation))
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removePathForcibly
  )
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (Handle, hClose)
import System.IO.Error (ioeGetErrorType)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Process
  ( CreateProcess(cwd, std_in, std_out, std_err, create_group)
  , StdStream(..)
  , createProcess
  , interruptProcessGroupOf
  , proc
  , terminateProcess
  , waitForProcess
  )
import System.Timeout (timeout)
import E2E.Discovery (discoverBinary, loadArtifacts)
import E2E.Types (LoadedArtifacts(..), RunResult(..), TestEnv(..))

{-# NOINLINE tempCounter #-}
tempCounter :: IORef Int
tempCounter = unsafePerformIO (newIORef 0)

nextUniqueId :: IO Int
nextUniqueId = atomicModifyIORef' tempCounter (\n -> (n + 1, n + 1))

createDirSafe :: FilePath -> IO ()
createDirSafe dir = go (3 :: Int)
  where
    go retries =
      createDirectoryIfMissing True dir `catch` \(e :: IOError) ->
        if ioeGetErrorType e == UnsupportedOperation && retries > 0
          then threadDelay 10000 >> go (retries - 1)
          else throwIO e

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir prefix action = do
  baseTmp <- getTemporaryDirectory
  pid <- getProcessID
  uid <- nextUniqueId
  let dir = baseTmp </> (prefix ++ "-" ++ show pid ++ "-" ++ show uid)
  bracket
    (createDirSafe dir >> pure dir)
    cleanupDir
    action
  where
    cleanupDir d = do
      restorePermsRecursive d `catch` ignoreErr
      removePathForcibly d `catch` (\(_ :: SomeException) -> removeDirectoryRecursive d `catch` ignoreErr)
    restorePermsRecursive p = do
      isDir <- doesDirectoryExist p
      if isDir
        then do
          setFileMode p 0o755 `catch` ignoreErr
          entries <- listDirectory p `catch` (\(_ :: SomeException) -> pure [])
          mapM_ (\e -> restorePermsRecursive (p </> e)) entries
        else pure ()
    ignoreErr :: SomeException -> IO ()
    ignoreErr _ = pure ()

withReadOnlyDir :: FilePath -> IO a -> IO a
withReadOnlyDir dir action =
  bracket
    (createDirSafe dir >> setFileMode dir 0o555)
    (\() -> setFileMode dir 0o755 `catch` (\(_ :: SomeException) -> pure ()))
    (\() -> action)

readHandleStrict :: Handle -> IO BS.ByteString
readHandleStrict h = BS.hGetContents h `finally` (hClose h `catch` (\(_ :: SomeException) -> pure ()))

runProcessWithTimeout :: Int -> Maybe FilePath -> FilePath -> [String] -> IO RunResult
runProcessWithTimeout timeoutSecs mCwd exePath args = do
  let cp =
        (proc exePath args)
          { cwd = mCwd
          , std_in = NoStream
          , std_out = CreatePipe
          , std_err = CreatePipe
          , create_group = True
          }
  (_, mOutH, mErrH, ph) <- createProcess cp
  outVar <- newEmptyMVar
  errVar <- newEmptyMVar
  case mOutH of
    Just h -> do
      _ <- forkIO (readHandleStrict h >>= putMVar outVar)
      pure ()
    Nothing -> putMVar outVar BS.empty
  case mErrH of
    Just h -> do
      _ <- forkIO (readHandleStrict h >>= putMVar errVar)
      pure ()
    Nothing -> putMVar errVar BS.empty
  mExit <- timeout (max 1 timeoutSecs * 1000000) (waitForProcess ph)
  (ec, timedOut) <- case mExit of
    Just code -> pure (code, False)
    Nothing -> do
      interruptProcessGroupOf ph `catch` (\(_ :: SomeException) -> pure ())
      terminateProcess ph `catch` (\(_ :: SomeException) -> pure ())
      _ <- timeout 2000000 (waitForProcess ph)
      pure (ExitFailure 124, True)
  outBs <- takeMVar outVar
  errBs <- takeMVar errVar
  let outTxt = TE.decodeUtf8With TEE.lenientDecode outBs
      errTxt = TE.decodeUtf8With TEE.lenientDecode errBs
  pure
    RunResult
      { rrExitCode = ec
      , rrStdout = outTxt
      , rrStderr = if timedOut then T.pack "TIMEOUT\n" <> errTxt else errTxt
      , rrTimedOut = timedOut
      }

runBinaryRaw :: TestEnv -> Maybe FilePath -> String -> [String] -> IO (Either String RunResult)
runBinaryRaw env mCwd slug args = do
  disc <- discoverBinary env slug
  case disc of
    Left err -> pure (Left err)
    Right (exePath, prefixArgs) -> do
      rr <- runProcessWithTimeout (envTimeoutSecs env) mCwd exePath (prefixArgs ++ args)
      pure (Right rr)

runExample :: TestEnv -> String -> [String] -> IO (Either String (RunResult, LoadedArtifacts))
runExample env slug extraArgs =
  withTempDir ("janus-e2e-" ++ slug) $ \tmpDir -> do
    let outDir = tmpDir </> "out"
        cacheDir = tmpDir </> "cache"
    createDirSafe outDir
    createDirSafe cacheDir
    runExampleWithCustomDirs env Nothing outDir cacheDir slug extraArgs

runExampleCached :: TestEnv -> String -> [String] -> IO (Either String (RunResult, LoadedArtifacts))
runExampleCached env slug extraArgs =
  modifyMVar (envRunCache env) $ \cacheMap ->
    case Map.lookup (slug, extraArgs) cacheMap of
      Just cached -> pure (cacheMap, cached)
      Nothing -> do
        res <- runExample env slug extraArgs
        pure (Map.insert (slug, extraArgs) res cacheMap, res)

runExampleWithCustomDirs
  :: TestEnv
  -> Maybe FilePath
  -> FilePath
  -> FilePath
  -> String
  -> [String]
  -> IO (Either String (RunResult, LoadedArtifacts))
runExampleWithCustomDirs env mCwd outDir cacheDir slug extraArgs = do
  disc <- discoverBinary env slug
  case disc of
    Left err -> pure (Left err)
    Right (exePath, prefixArgs) -> do
      let fullArgs = prefixArgs ++ ["--output-dir", outDir, "--cache-dir", cacheDir] ++ extraArgs
      rr <- runProcessWithTimeout (envTimeoutSecs env) mCwd exePath fullArgs
      arts <- loadArtifacts outDir
      pure (Right (rr, arts))

runExampleNoOutFlag :: TestEnv -> FilePath -> FilePath -> String -> [String] -> IO (Either String (RunResult, LoadedArtifacts))
runExampleNoOutFlag env cwdDir cacheDir slug extraArgs = do
  disc <- discoverBinary env slug
  case disc of
    Left err -> pure (Left err)
    Right (exePath, prefixArgs) -> do
      let fullArgs = prefixArgs ++ ["--cache-dir", cacheDir] ++ extraArgs
      rr <- runProcessWithTimeout (envTimeoutSecs env) (Just cwdDir) exePath fullArgs
      arts <- loadArtifacts cwdDir
      pure (Right (rr, arts))
