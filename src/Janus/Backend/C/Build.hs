{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Janus.Backend.C.Build where

import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Lens
import Control.Monad (unless)
import Control.Monad.Reader
import Control.Monad.Trans.Control
import Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BS
import qualified Data.ByteString.Base16 as B16
import Data.ByteString.Char8 (unpack)
import qualified Data.Dependent.HashMap as DHM
import Data.Foldable
import Data.GADT.Compare
import Data.GADT.Compare.TH (deriveGEq)
import Data.Hashable
import Data.IORef
import Data.List (isPrefixOf)
import Data.Maybe
import Data.Some
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Traversable
import Foreign.C
import qualified Foreign.Concurrent as FC
import Foreign.ForeignPtr (ForeignPtr)
import Foreign.Marshal.Alloc
import Foreign.Marshal.Array
import Foreign.Ptr
import Foreign.Storable
import GHC.Generics
import Janus.Backend.C.CUDA.Foreign
import Janus.Backend.C.Target
import Janus.CBits.Argobots
  ( c_janus_abt_launch_grid_addr,
    c_janus_abt_num_xstreams_addr,
    c_janus_abt_parallel_for_addr,
    c_janus_abt_scratch_acquire_addr,
    c_janus_abt_scratch_release_addr,
    c_janus_abt_sync_block_addr,
    c_janus_abt_sync_grid_addr,
    c_janus_abt_sync_warp_addr,
  )
import qualified Rock
import System.Directory
import System.Exit
import System.FilePath
import System.IO (hClose, hPutStrLn, openBinaryTempFile, openTempFile)
import System.Posix hiding (createDirectory)
import System.Process

data JanusCC = Clang | GCC
  deriving (Eq, Ord, Show, Generic)

instance Hashable JanusCC

data CBuildConfig = CBuildConfig
  { _cBuildConfigCacheDir :: FilePath,
    _cBuildConfigUseTempDir :: Bool,
    _cBuildConfigCC :: JanusCC,
    _cBuildConfigCFlags :: [String],
    _cBuildConfigSharedCFlags :: [String],
    _cBuildConfigLDFlags :: [String],
    _cBuildConfigNVCCFlags :: [String],
    _cBuildConfigTargetFeatures :: TargetFeatureMap
  }
  deriving (Eq, Ord, Show, Generic)

$(makeLenses ''CBuildConfig)

cBuildConfigTargetFeature :: TargetFeatureKey f -> Lens' CBuildConfig (Maybe f)
cBuildConfigTargetFeature k =
  cBuildConfigTargetFeatures
    . lens
      (fmap runIdentity . DHM.lookup k)
      (\m mv -> DHM.alter (const (Identity <$> mv)) k m)

defaultCBuildConfig :: CBuildConfig
defaultCBuildConfig =
  CBuildConfig
    { _cBuildConfigCacheDir = "_cache",
      _cBuildConfigUseTempDir = False,
      _cBuildConfigCC = GCC,
      _cBuildConfigCFlags = ["-O3", "-fPIC"],
      _cBuildConfigSharedCFlags = ["-flto"],
      _cBuildConfigLDFlags = ["-shared"],
      _cBuildConfigNVCCFlags = [],
      _cBuildConfigTargetFeatures = DHM.empty
    }

defaultTHBuildConfig :: CBuildConfig
defaultTHBuildConfig = defaultCBuildConfig & cBuildConfigUseTempDir .~ True

ccName :: JanusCC -> String
ccName Clang = "clang"
ccName GCC = "gcc"

data Query a where
  CacheDir :: FilePath -> Query (Maybe FilePath)
  CObjectFile :: FilePath -> JanusCC -> FilePath -> [String] -> Query (Maybe FilePath)
  CSharedLibrary :: FilePath -> JanusCC -> FilePath -> [FilePath] -> [String] -> [String] -> Query (Maybe FilePath)
  CUPTXFile :: FilePath -> FilePath -> Int -> Int -> [String] -> Query (Maybe FilePath)
  CUBinFile :: FilePath -> FilePath -> [FilePath] -> Int -> Int -> [String] -> Query (Maybe FilePath)

deriving instance Show (Query a)

deriving instance Eq (Query a)

deriveGEq ''Query

instance Hashable (Query a) where
  hashWithSalt salt query =
    case query of
      CacheDir fp -> hashWithSalt salt fp
      CObjectFile dir cc fp cflags ->
        hashWithSalt salt (hashWithSalt (hashWithSalt (hashWithSalt salt (dir </> fp)) cc) cflags + 1)
      CSharedLibrary dir cc sofile fps cflags ldflags ->
        hashWithSalt salt (hashWithSalt (hashWithSalt (hashWithSalt (hashWithSalt salt (dir : sofile : fps)) cc) cflags) ldflags + 2)
      CUPTXFile dir ptxfile major minor nvFlags ->
        let h1 = hashWithSalt salt (dir : ptxfile : nvFlags)
            h2 = hashWithSalt salt (hashWithSalt h1 major)
        in hashWithSalt salt (hashWithSalt h2 minor)
      CUBinFile dir cubinfile ptxfiles major minor nvFlags ->
        let h1 = hashWithSalt salt (dir : cubinfile : ptxfiles <> nvFlags)
            h2 = hashWithSalt salt (hashWithSalt h1 major)
        in hashWithSalt salt (hashWithSalt h2 minor)

instance Hashable (Some Query) where
  hashWithSalt salt (Some query) = hashWithSalt salt query

getCUDAComputeVersion :: CUdevice -> IO (Int, Int)
getCUDAComputeVersion dev = bracket malloc free $ \ip -> do
  major <- cuDeviceGetAttribute ip CU_DEVICE_ATTRIBUTE_COMPUTE_CAPABILITY_MAJOR dev >> peek ip
  minor <- cuDeviceGetAttribute ip CU_DEVICE_ATTRIBUTE_COMPUTE_CAPABILITY_MINOR dev >> peek ip
  pure (fromIntegral major, fromIntegral minor)

janusRules :: Rock.Rules Query
janusRules key = do
  case key of
    CacheDir dir -> do
      liftIO $ createDirectoryIfMissing True dir
      pure (Just dir)

    CObjectFile dir cc cfile cflags -> do
      Rock.fetch (CacheDir dir) >>= \case
        Just _ -> do
          let (root, _) = splitExtension cfile
              flagsPayload = unwords (ccName cc : cflags)
              flagsSuffix =
                "_" <> unpack (B16.encode (SHA256.hash (Text.encodeUtf8 (Text.pack flagsPayload))))
              ofile = root <> flagsSuffix <> ".o"
              ofilePath = dir </> ofile
          liftIO $ do
            ofileExists <- doesPathExist ofilePath
            if ofileExists
              then pure (Just ofilePath)
              else
                bracketOnError
                  (openTempFile dir "janus_obj.o")
                  (\(tmpPath, hndl) -> hClose hndl >> removePathForcibly tmpPath)
                  $ \(tmpPath, hndl) -> do
                    hClose hndl
                    p <- spawnProcess (ccName cc) (cflags <> ["-o", tmpPath, "-c", dir </> cfile])
                    waitForProcess p >>= \case
                      ExitSuccess -> renameFile tmpPath ofilePath >> pure (Just ofilePath)
                      _exitFailure -> removePathForcibly tmpPath >> pure Nothing
        Nothing -> pure Nothing

    CSharedLibrary dir cc sofile cfiles cflags ldflags -> do
      let sofilePath = dir </> sofile
      case cfiles of
        [singleC] ->
          Rock.fetch (CacheDir dir) >>= \case
            Nothing -> pure Nothing
            Just _ -> liftIO $ do
              sofileExists <- doesPathExist sofilePath
              if sofileExists
                then pure (Just sofilePath)
                else
                  bracketOnError
                    (openTempFile dir "janus_lib.so")
                    (\(tmpPath, hndl) -> hClose hndl >> removePathForcibly tmpPath)
                    $ \(tmpPath, hndl) -> do
                      hClose hndl
                      p <- spawnProcess (ccName cc) (cflags <> ["-o", tmpPath, dir </> singleC] <> ldflags)
                      waitForProcess p >>= \case
                        ExitSuccess -> renameFile tmpPath sofilePath >> pure (Just sofilePath)
                        _exitFailure -> removePathForcibly tmpPath >> pure Nothing
        _ -> do
          ofiles <- fetchConcurrently (fmap (\cf -> CObjectFile dir cc cf cflags) cfiles)
          let success = all isJust ofiles
          if not success
            then pure Nothing
            else liftIO $ do
              let ofiles' = catMaybes ofiles
              sofileExists <- liftIO $ doesPathExist sofilePath
              if sofileExists then pure (Just sofilePath) else
                bracketOnError
                  (openTempFile dir "janus_lib.so")
                  (\(tmpPath, hndl) -> hClose hndl >> removePathForcibly tmpPath)
                  $ \(tmpPath, hndl) -> do
                    hClose hndl
                    p <- spawnProcess (ccName cc) $ cflags <> ["-o", tmpPath] <> ofiles' <> ldflags
                    waitForProcess p >>= \case
                      ExitSuccess -> renameFile tmpPath sofilePath >> pure (Just sofilePath)
                      _exitFailure -> removePathForcibly tmpPath >> pure Nothing

    CUPTXFile dir cufile major minor nvFlags -> do
      Rock.fetch (CacheDir dir) >>= \case
        Just _ -> do
          let (root, _) = splitExtension cufile
              flagTag = if null nvFlags then "" else "_" <> unpack (B16.encode (SHA256.hash (Text.encodeUtf8 (Text.pack (unwords nvFlags)))))
              ptxfile = root <> "_sm_" <> show major <> show minor <> flagTag <> ".ptx"
              ptxfilePath = dir </> ptxfile
          liftIO $ do
            ptxFileExists <- doesPathExist ptxfilePath
            if ptxFileExists
              then pure (Just ptxfilePath)
              else
                bracketOnError
                  (openTempFile dir "janus_ptx.ptx")
                  (\(tmpPath, hndl) -> hClose hndl >> removePathForcibly tmpPath)
                  $ \(tmpPath, hndl) -> do
                    hClose hndl
                    let arch = "-arch=sm_" <> show major <> show minor
                    p <- spawnProcess "nvcc" (["-O3", "-rdc=true", "--ptx", arch] <> nvFlags <> ["-o", tmpPath, dir </> cufile])
                    waitForProcess p >>= \case
                      ExitSuccess -> renameFile tmpPath ptxfilePath >> pure (Just ptxfilePath)
                      _exitFailure -> removePathForcibly tmpPath >> pure Nothing
        Nothing -> pure Nothing

    CUBinFile dir cubinfile cufiles major minor nvFlags -> do
      let cubinfilePath = dir </> cubinfile
      case cufiles of
        [singleCu] ->
          Rock.fetch (CacheDir dir) >>= \case
            Nothing -> pure Nothing
            Just _ -> liftIO $ do
              cubinExists <- doesPathExist cubinfilePath
              if cubinExists
                then pure (Just cubinfilePath)
                else
                  bracketOnError
                    (openBinaryTempFile dir "janus_cubin.cubin")
                    (\(tmpPath, hndl) -> hClose hndl >> removePathForcibly tmpPath)
                    $ \(tmpPath, hndl) -> do
                      hClose hndl
                      let arch = "-arch=sm_" <> show major <> show minor
                      -- Single-TU CUDA kernels avoid -rdc=true ABI register-spill overhead.
                      p <- spawnProcess "nvcc" (["-O3", "--cubin", arch] <> nvFlags <> ["-o", tmpPath, dir </> singleCu])
                      waitForProcess p >>= \case
                        ExitSuccess -> renameFile tmpPath cubinfilePath >> pure (Just cubinfilePath)
                        _exitFailure -> removePathForcibly tmpPath >> pure Nothing
        _ -> do
          ptxfiles <- fetchConcurrently (fmap (\cf -> CUPTXFile dir cf major minor nvFlags) cufiles)
          let success = all isJust ptxfiles
          if not success then pure Nothing else liftIO $ do
            cubinExists <- doesPathExist cubinfilePath
            if cubinExists then pure (Just cubinfilePath) else do
              let arch = "sm_" <> show major <> show minor
              bracket malloc free $ \h -> withCString "-O3" $ \o3 -> withCString ("-arch=" <> arch) $ \arch' -> withArray [o3,arch'] $ \nvargs -> do
                withNvJitLink h 2 nvargs $ \nvjh -> do
                  traverse_ (\s -> withCString s $ \s' -> nvJitLinkAddFile nvjh NVJITLINK_INPUT_PTX s') (catMaybes ptxfiles)
                  nvJitLinkComplete nvjh
                  sz <- nvJitLinkGetLinkedCubinSize nvjh
                  bracket (mallocBytes (fromIntegral sz)) free $ \cubin -> do
                    nvJitLinkGetLinkedCubin nvjh cubin
                    bs <- BS.unsafePackCStringLen (castPtr cubin, fromIntegral sz)
                    bracketOnError
                      (openBinaryTempFile dir "janus_cubin.cubin")
                      (\(tmpPath, hndl) -> hClose hndl >> removePathForcibly tmpPath)
                      $ \(tmpPath, hndl) -> do
                        BS.hPut hndl bs
                        hClose hndl
                        renameFile tmpPath cubinfilePath
                    pure (Just cubinfilePath)

fetchConcurrently :: (Traversable g, Hashable (Some f), GEq f) => g (f a) -> Rock.Task f (g a)
fetchConcurrently queries = do
  workQueue <- liftIO newTQueueIO
  jobs <- for queries $ \q -> liftIO $ do
    r <- newIORef $ error "fetchConcurrently: query not evaluated"
    pure (q, r)
  liftIO . atomically $ for_ jobs (writeTQueue workQueue)
  liftBaseWith $ \runInIO -> do
    let workerThread =
          atomically (tryReadTQueue workQueue) >>= \case
            Just (fa, r) -> do
              a <- runInIO $ Rock.fetch fa
              writeIORef r a
              workerThread
            Nothing -> pure ()
    n <- getNumCapabilities
    replicateConcurrently_ (max n 8) workerThread
    for jobs (readIORef . snd)

compileJanusCSourceToObject :: JanusCC -> [String] -> FilePath -> FilePath -> IO ()
compileJanusCSourceToObject cc cflags cPath objPath = do
  let args = cflags <> ["-o", objPath, "-c", cPath]
  (ec, _out, err) <- readProcessWithExitCode (ccName cc) args ""
  case ec of
    ExitSuccess -> pure ()
    ExitFailure code ->
      ioError $
        userError $
          "compileJanusCSourceToObject: "
            <> ccName cc
            <> " exited with code "
            <> show code
            <> " (args: "
            <> unwords args
            <> ")\n"
            <> err

buildCachedJanusObject :: CBuildConfig -> [String] -> String -> IO FilePath
buildCachedJanusObject config extraCFlags cSource = do
  let dir = config ^. cBuildConfigCacheDir
      cc = config ^. cBuildConfigCC
      cflags = (config ^. cBuildConfigCFlags) <> extraCFlags
      sha = SHA256.hash (Text.encodeUtf8 (Text.pack cSource))
      cfile = unpack (B16.encode sha) <> ".c"
      cpath = dir </> cfile
  _ <- Rock.runTask janusRules (Rock.fetch (CacheDir dir))
  exist <- fileExist cpath
  unless exist $
    bracketOnError
      (openTempFile dir "janus_src.c")
      (\(tmpPath, hndl) -> hClose hndl >> removePathForcibly tmpPath)
      $ \(tmpPath, hndl) -> do
        hPutStrLn hndl cSource
        hClose hndl
        renameFile tmpPath cpath
  memoVar <- newIORef mempty
  result <- Rock.runTask (Rock.memoise memoVar janusRules) . Rock.fetch $ CObjectFile dir cc cfile cflags
  case result of
    Just ofile -> makeAbsolute ofile
    Nothing ->
      ioError $
        userError $
          "buildCachedJanusObject: failed to compile "
            <> cpath
            <> " with "
            <> ccName cc
            <> " "
            <> unwords cflags

acquireJanusCDLWithConfig :: CBuildConfig -> [String] -> [String] -> [FilePath] -> IO DL
acquireJanusCDLWithConfig config extraCFlags extraLDFlags cfiles = do
  memoVar <- newIORef mempty
  let dir = config ^. cBuildConfigCacheDir
      cc = config ^. cBuildConfigCC
      isLtoFlag f = f == "-flto" || "-flto=" `isPrefixOf` f
      sharedFlags =
        if length cfiles <= 1
          then filter (not . isLtoFlag) (config ^. cBuildConfigSharedCFlags)
          else config ^. cBuildConfigSharedCFlags
      cflags = (config ^. cBuildConfigCFlags) <> sharedFlags <> extraCFlags
      ldflags = (config ^. cBuildConfigLDFlags) <> extraLDFlags
      hashPayload =
        foldMap Text.pack cfiles
          <> Text.pack ("|" <> ccName cc <> "|" <> unwords cflags <> "|" <> unwords ldflags)
      filesHash = B16.encode (SHA256.hash $ Text.encodeUtf8 hashPayload)
      sofile_ = unpack filesHash <> ".so"
  result <- Rock.runTask (Rock.memoise memoVar janusRules) . Rock.fetch $ CSharedLibrary dir cc sofile_ cfiles cflags ldflags
  case result of
    Just sofile -> do
      dl <- dlopen sofile [RTLD_LAZY, RTLD_LOCAL]
      -- If the compiled shared object uses Argobots `CmdParallel` or the
      -- persistent scratch buffer pool, bind its weak hook slots to `janus-cbits`
      -- so runtime `dlopen` works even when the host executable lacks `-rdynamic`.
      let bindWeakHook :: String -> FunPtr a -> IO ()
          bindWeakHook symName targetAddr = do
            mHook <- try @SomeException (dlsym dl symName)
            case mHook of
              Right fp | fp /= nullFunPtr ->
                poke (castFunPtrToPtr fp :: Ptr (Ptr ())) (castFunPtrToPtr targetAddr)
              _ -> pure ()
      bindWeakHook "janus_abt_pfor_hook" c_janus_abt_parallel_for_addr
      bindWeakHook "janus_abt_scratch_acquire_hook" c_janus_abt_scratch_acquire_addr
      bindWeakHook "janus_abt_scratch_release_hook" c_janus_abt_scratch_release_addr
      bindWeakHook "janus_abt_launch_grid_hook" c_janus_abt_launch_grid_addr
      bindWeakHook "janus_abt_sync_warp_hook" c_janus_abt_sync_warp_addr
      bindWeakHook "janus_abt_sync_block_hook" c_janus_abt_sync_block_addr
      bindWeakHook "janus_abt_sync_grid_hook" c_janus_abt_sync_grid_addr
      bindWeakHook "janus_abt_num_xstreams_hook" c_janus_abt_num_xstreams_addr
      pure dl
    Nothing -> error "withJanusDL: compilation failed!"

acquireJanusCDLWithFlags :: FilePath -> [String] -> [String] -> [FilePath] -> IO DL
acquireJanusCDLWithFlags dir =
  acquireJanusCDLWithConfig (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

acquireJanusCDL :: FilePath -> [FilePath] -> IO DL
acquireJanusCDL dir = acquireJanusCDLWithFlags dir [] []

releaseJanusCDL :: DL -> IO ()
releaseJanusCDL = dlclose

acquireJanusCFunPtrWithConfig :: CBuildConfig -> [String] -> [String] -> [FilePath] -> String -> IO (ForeignPtr ())
acquireJanusCFunPtrWithConfig config extraCFlags extraLDFlags cfiles sym =
  mask $ \restore -> do
    dl <- restore (acquireJanusCDLWithConfig config extraCFlags extraLDFlags cfiles)
    ( do
        fp <- dlsym dl sym
        if fp == nullFunPtr
          then error ("acquireJanusCFunPtrWithConfig: null function pointer for " <> sym)
          else FC.newForeignPtr (castFunPtrToPtr fp) (releaseJanusCDL dl)
      )
      `onException` releaseJanusCDL dl

acquireJanusCFunPtrWithFlags :: FilePath -> [String] -> [String] -> [FilePath] -> String -> IO (ForeignPtr ())
acquireJanusCFunPtrWithFlags dir =
  acquireJanusCFunPtrWithConfig (defaultCBuildConfig & cBuildConfigCacheDir .~ dir)

acquireJanusCFunPtr :: FilePath -> [FilePath] -> String -> IO (ForeignPtr ())
acquireJanusCFunPtr dir = acquireJanusCFunPtrWithFlags dir [] []

acquireJanusCUmoduleWithFeatures :: CUDAFeatures -> CUdevice -> CUctx -> FilePath -> [FilePath] -> IO (Ptr CUmodule)
acquireJanusCUmoduleWithFeatures reqFeatures dev ctx dir cfiles =
  acquireJanusCUmoduleWithFlags reqFeatures [] dev ctx dir cfiles

acquireJanusCUmoduleWithFlags :: CUDAFeatures -> [String] -> CUdevice -> CUctx -> FilePath -> [FilePath] -> IO (Ptr CUmodule)
acquireJanusCUmoduleWithFlags reqFeatures nvFlags dev _ctx dir cfiles = do
  observed <- observeCUDAFeatures dev
  ensureCUDAAdmitted observed reqFeatures
  let major = cudaSMMajor reqFeatures
      minor = cudaSMMinor reqFeatures
  memoVar <- newIORef mempty
  let hashPayload = foldMap Text.pack cfiles <> Text.pack ("|sm_" <> show major <> show minor <> "|" <> unwords nvFlags)
      filesHash = B16.encode (SHA256.hash $ Text.encodeUtf8 hashPayload)
      cubinfile_ = unpack filesHash <> ".cubin"
  result <- Rock.runTask (Rock.memoise memoVar janusRules) . Rock.fetch $ CUBinFile dir cubinfile_ cfiles major minor nvFlags
  case result of
    Just cubinfile -> do
      cubin <- BS.readFile cubinfile
      pmod <- malloc
      handle (\(e :: SomeException) -> free pmod >> throwIO e) $ BS.unsafeUseAsCString cubin $ \p ->
        cuModuleLoadData pmod (castPtr p) >> pure pmod
    Nothing -> error "withJanusCUmodule: compilation failed!"

-- for use with tasty
acquireJanusCUmodule :: CUdevice -> CUctx -> FilePath -> [FilePath] -> IO (Ptr CUmodule)
acquireJanusCUmodule dev ctx dir cfiles = do
  observed <- observeCUDAFeatures dev
  acquireJanusCUmoduleWithFeatures observed dev ctx dir cfiles

-- for use with tasty
releaseJanusCUmodule :: Ptr CUmodule -> IO ()
releaseJanusCUmodule p = peek p >>= cuModuleUnload >> free p

withJanusCUmoduleWithFeatures :: CUDAFeatures -> CUdevice -> CUctx -> FilePath -> [FilePath] -> (Ptr CUmodule -> IO a) -> IO a
withJanusCUmoduleWithFeatures fs dev ctx path cufiles =
  bracket (acquireJanusCUmoduleWithFeatures fs dev ctx path cufiles) releaseJanusCUmodule

withJanusCUmodule :: CUdevice -> CUctx -> FilePath -> [FilePath] -> (Ptr CUmodule -> IO a) -> IO a
withJanusCUmodule dev ctx path cufiles = bracket (acquireJanusCUmodule dev ctx path cufiles) releaseJanusCUmodule
