module E2E.Discovery
  ( discoverRepoRoot
  , discoverBinary
  , loadArtifacts
  ) where

import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.List (sortOn)
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , executable
  , findExecutable
  , getCurrentDirectory
  , getPermissions
  , listDirectory
  , pathIsSymbolicLink
  )
import System.FilePath (makeRelative, takeDirectory, takeExtension, takeFileName, (</>))
import E2E.Types (LoadedArtifacts(..), LoadedFile(..), TestEnv(..))

discoverRepoRoot :: Maybe FilePath -> IO FilePath
discoverRepoRoot (Just p) = canonicalizePath p
discoverRepoRoot Nothing = do
  cwd <- getCurrentDirectory >>= canonicalizePath
  go cwd
  where
    go dir = do
      hasJanus <- doesFileExist (dir </> "janus.cabal")
      if hasJanus
        then pure dir
        else
          let parent = takeDirectory dir
           in if parent == dir
                then getCurrentDirectory
                else go parent

findBinaryRecursive :: FilePath -> String -> IO [FilePath]
findBinaryRecursive root targetName = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else go root
  where
    go dir = do
      entries <- listDirectory dir
      fmap concat $ forM entries $ \name -> do
        let p = dir </> name
        isSym <- pathIsSymbolicLink p
        if isSym
          then pure []
          else do
            isDir <- doesDirectoryExist p
            if isDir
              then go p
              else
                if takeFileName p == targetName
                  then do
                    isFile <- doesFileExist p
                    if isFile
                      then do
                        perms <- getPermissions p
                        pure [p | executable perms]
                      else pure []
                  else pure []

discoverBinary :: TestEnv -> String -> IO (Either String (FilePath, [String]))
discoverBinary env slug =
  case envCommandOverride env of
    Just mkCmd -> pure (Right (mkCmd slug))
    Nothing -> do
      let binName = "janus-example-" ++ slug
      fromBinDir <- case envBinDir env of
        Nothing -> pure Nothing
        Just bd -> do
          let candidate = bd </> binName
          exists <- doesFileExist candidate
          if exists
            then do
              perms <- getPermissions candidate
              pure (if executable perms then Just candidate else Nothing)
            else pure Nothing
      case fromBinDir of
        Just p -> pure (Right (p, []))
        Nothing -> do
          let distDir = envRepoRoot env </> "dist-newstyle"
          distMatches <- findBinaryRecursive distDir binName
          case distMatches of
            (p : _) -> pure (Right (p, []))
            [] -> do
              onPath <- findExecutable binName
              case onPath of
                Just p -> pure (Right (p, []))
                Nothing ->
                  pure
                    ( Left
                        ( "Executable not found: "
                            ++ binName
                            ++ " (checked --bin-dir, "
                            ++ distDir
                            ++ ", and PATH)"
                        )
                    )

collectFilesRecursive :: FilePath -> IO [FilePath]
collectFilesRecursive root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else go root
  where
    go dir = do
      entries <- listDirectory dir
      fmap concat $ forM entries $ \name -> do
        let p = dir </> name
        isDir <- doesDirectoryExist p
        if isDir
          then go p
          else do
            isFile <- doesFileExist p
            pure [p | isFile]

loadArtifacts :: FilePath -> IO LoadedArtifacts
loadArtifacts outDir = do
  files <- sortOn id <$> collectFilesRecursive outDir
  loaded <- forM files $ \fp -> do
    bs <- BS.readFile fp
    pure
      LoadedFile
        { lfName = takeFileName fp
        , lfRelPath = makeRelative outDir fp
        , lfBytes = bs
        }
  let classify (pngs, ppms, svgs, csvs, others) lf =
        case map toLower (takeExtension (lfName lf)) of
          ".png" -> (lf : pngs, ppms, svgs, csvs, others)
          ".ppm" -> (pngs, lf : ppms, svgs, csvs, others)
          ".svg" -> (pngs, ppms, lf : svgs, csvs, others)
          ".csv" -> (pngs, ppms, svgs, lf : csvs, others)
          _ -> (pngs, ppms, svgs, csvs, lf : others)
      (rPngs, rPpms, rSvgs, rCsvs, rOthers) = foldl classify ([], [], [], [], []) loaded
  pure
    LoadedArtifacts
      { laPngs = reverse rPngs
      , laPpms = reverse rPpms
      , laSvgs = reverse rSvgs
      , laCsvs = reverse rCsvs
      , laOthers = reverse rOthers
      }
