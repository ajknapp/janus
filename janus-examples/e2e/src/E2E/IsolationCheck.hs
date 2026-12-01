module E2E.IsolationCheck
  ( CabalStanza(..)
  , parseCabalStanzas
  , stripCabalComments
  , checkJanusCabal
  , checkJanusCabalNoExamples
  , checkJanusCabalDepsClean
  , checkRootCabalProject
  , checkExamplesCabal
  , checkExamplesLibDeps
  , stripNixComments
  , checkFlakeJanusClean
  , checkFlakeExamplesDerivation
  , checkFlakePackagesAttr
  , checkFlakeDevShell
  , checkFlakeHasExamples
  , checkFlakeNix
  , stripHaskellComments
  , extractHaskellImports
  , isJanusCoreModule
  , checkJanusImports
  , checkCommonPRNG
  , checkExamplesJanusUsage
  ) where

import Control.Monad (forM)
import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (takeExtension, (</>))

data CabalStanza = CabalStanza
  { csKind :: !String
  , csName :: !String
  , csLines :: ![String]
  } deriving (Eq, Show)

stripCabalComments :: Text -> Text
stripCabalComments = T.unlines . map stripLine . T.lines
  where
    stripLine ln =
      let s = T.unpack ln
       in T.pack (go s)
    go [] = []
    go ('-' : '-' : _) = []
    go (c : cs) = c : go cs

isStanzaHeader :: String -> Maybe (String, String)
isStanzaHeader ln@(c0 : _) =
  case words ln of
    (kw : rest)
      | not (isSpace c0)
          && kwLower `elem` ["common", "library", "executable", "test-suite", "benchmark", "flag", "source-repository"] ->
          Just (kwLower, unwords rest)
      where
        kwLower = map toLower kw
    _ -> Nothing
isStanzaHeader [] = Nothing

parseCabalStanzas :: Text -> ([String], [CabalStanza])
parseCabalStanzas raw =
  let lns = lines (T.unpack (stripCabalComments raw))
      go [] curTop curStanzas =
        (reverse curTop, reverse curStanzas)
      go (l : ls) curTop curStanzas =
        case isStanzaHeader l of
          Just (k, n) -> go ls curTop (CabalStanza k n [] : curStanzas)
          Nothing ->
            case curStanzas of
              [] -> go ls (l : curTop) []
              (st : sts) -> go ls curTop (st {csLines = csLines st ++ [l]} : sts)
   in go lns [] []

extractBuildDependsFromLines :: [String] -> [String]
extractBuildDependsFromLines lns =
  let collect [] _ = []
      collect (l : ls) inDeps =
        let trimmed = dropWhile isSpace l
            lowerTrim = map toLower trimmed
            indent = length (takeWhile isSpace l)
         in if null trimmed
              then collect ls inDeps
              else
                if "build-depends:" `isPrefixOf` lowerTrim
                  then
                    let rhs = drop (length ("build-depends:" :: String)) trimmed
                     in parseDepTokens rhs ++ collect ls (Just indent)
                  else case inDeps of
                    Just depIndent
                      | indent > depIndent || (indent == depIndent && "," `isPrefixOf` trimmed) ->
                          parseDepTokens trimmed ++ collect ls inDeps
                    _ -> collect ls Nothing
   in collect lns Nothing
  where
    parseDepTokens s =
      mapMaybe leadingPkg (splitOnComma s)
    splitOnComma [] = []
    splitOnComma str =
      let (a, b) = break (== ',') str
       in a : case b of
            [] -> []
            (_ : rest) -> splitOnComma rest
    leadingPkg seg =
      let tok = takeWhile (\c -> isAlphaNum c || c == '-' || c == '_') (dropWhile (\c -> isSpace c || c == ',') seg)
       in if null tok then Nothing else Just tok

extractImportsFromLines :: [String] -> [String]
extractImportsFromLines lns =
  let collect [] _ = []
      collect (l : ls) inImp =
        let trimmed = dropWhile isSpace l
            lowerTrim = map toLower trimmed
            indent = length (takeWhile isSpace l)
         in if null trimmed
              then collect ls inImp
              else
                if "import:" `isPrefixOf` lowerTrim
                  then
                    let rhs = drop (length ("import:" :: String)) trimmed
                     in parseImportTokens rhs ++ collect ls (Just indent)
                  else case inImp of
                    Just impIndent
                      | indent > impIndent || (indent == impIndent && "," `isPrefixOf` trimmed) ->
                          parseImportTokens trimmed ++ collect ls inImp
                    _ -> collect ls Nothing
   in collect lns Nothing
  where
    parseImportTokens s =
      mapMaybe cleanTok (splitOnComma s)
    splitOnComma [] = []
    splitOnComma str =
      let (a, b) = break (== ',') str
       in a : case b of
            [] -> []
            (_ : rest) -> splitOnComma rest
    cleanTok seg =
      let tok = takeWhile (\c -> isAlphaNum c || c == '-' || c == '_') (dropWhile (\c -> isSpace c || c == ',') seg)
       in if null tok then Nothing else Just tok

resolveStanzaBuildDepends :: [CabalStanza] -> CabalStanza -> [String]
resolveStanzaBuildDepends allStanzas rootStanza = go Set.empty rootStanza
  where
    commonMap =
      Map.fromList
        [ (map toLower (trim (csName s)), s)
        | s <- allStanzas
        , csKind s == "common"
        ]
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    go visited st =
      let directDeps = extractBuildDependsFromLines (csLines st)
          impNames = extractImportsFromLines (csLines st)
          impDeps = concatMap (visitCommon visited) impNames
       in directDeps ++ impDeps
    visitCommon visited name =
      let key = map toLower name
       in if key `Set.member` visited
            then []
            else case Map.lookup key commonMap of
              Just cst -> go (Set.insert key visited) cst
              Nothing -> []

baselineJanusLibDeps :: Set.Set String
baselineJanusLibDeps =
  Set.fromList
    [ "base"
    , "janus-cbits"
    , "adjunctions"
    , "async"
    , "base16-bytestring"
    , "bytestring"
    , "concurrency"
    , "constraints"
    , "constraints-extras"
    , "containers"
    , "cryptohash-sha256"
    , "dejafu"
    , "dependent-hashmap"
    , "dependent-sum"
    , "dependent-sum-template"
    , "directory"
    , "distributive"
    , "exceptions"
    , "hashable"
    , "hkd"
    , "filepath"
    , "kan-extensions"
    , "language-c-quote"
    , "lens"
    , "libffi"
    , "linear"
    , "mtl"
    , "mainland-pretty"
    , "monad-control"
    , "process"
    , "profunctors"
    , "semigroupoids"
    , "rock"
    , "semilattices"
    , "some"
    , "srcloc"
    , "stm"
    , "template-haskell"
    , "text"
    , "transformers"
    , "unix"
    , "vector"
    ]

forbiddenExampleDeps :: [String]
forbiddenExampleDeps =
  [ "zlib"
  , "optparse-applicative"
  , "JuicyPixels"
  , "hip"
  , "friday"
  , "repa"
  , "massiv"
  , "gloss"
  , "random"
  , "mwc-random"
  , "time"
  , "png"
  , "codec-bmp"
  , "svg-builder"
  , "janus-examples"
  ]

forbiddenExamplePrefixes :: [String]
forbiddenExamplePrefixes = ["diagrams", "Chart"]

isForbiddenExampleDep :: String -> Bool
isForbiddenExampleDep pkg =
  let low = map toLower pkg
   in low `elem` map (map toLower) forbiddenExampleDeps
        || any (\p -> map toLower p `isPrefixOf` low) forbiddenExamplePrefixes

checkJanusCabalDepsClean :: Text -> Either [String] ()
checkJanusCabalDepsClean raw =
  let stripped = stripCabalComments raw
      (topLines, stanzas) = parseCabalStanzas raw
      pkgNameOk =
        any
          (\l ->
             let t = map toLower (dropWhile isSpace l)
              in "name:" `isPrefixOf` t && "janus" == dropWhile isSpace (drop 5 t))
          topLines
      execStanzas = [csName s | s <- stanzas, csKind s == "executable"]
      allDeps = concatMap (\s -> map (\d -> (csKind s ++ " " ++ csName s, d)) (resolveStanzaBuildDepends stanzas s)) stanzas
      badForbidden = [(st, d) | (st, d) <- allDeps, isForbiddenExampleDep d]
      mainLibs = [s | s <- stanzas, csKind s == "library" && null (csName s)]
      cbitsLibs = [s | s <- stanzas, csKind s == "library" && csName s == "janus-cbits"]
      unexpectedMainDeps =
        [ d
        | s <- mainLibs
        , d <- resolveStanzaBuildDepends stanzas s
        , not (d `Set.member` baselineJanusLibDeps)
        ]
      unexpectedCbitsDeps =
        [ d
        | s <- cbitsLibs
        , d <- resolveStanzaBuildDepends stanzas s
        , d `notElem` ["base", "lens", "vector"]
        ]
      errs =
        (["janus.cabal package name is not 'janus'" | not pkgNameOk])
          ++ ["janus.cabal contains unexpected executable stanza: " ++ n | n <- execStanzas]
          ++ ["janus.cabal stanza '" ++ st ++ "' contains forbidden example dep: " ++ d | (st, d) <- badForbidden]
          ++ ["janus.cabal library stanza contains non-baseline dependency: " ++ d | d <- unexpectedMainDeps]
          ++ ["janus.cabal library janus-cbits contains non-baseline dependency: " ++ d | d <- unexpectedCbitsDeps]
          ++ (["janus.cabal references 'janus-examples'" | "janus-examples" `isInfixOf` T.unpack stripped])
   in if null errs then Right () else Left errs

checkJanusCabalNoExamples :: Text -> Either [String] ()
checkJanusCabalNoExamples raw =
  let stripped = T.unpack (stripCabalComments raw)
      errs =
        ["janus.cabal contains reference to Janus.Examples" | "Janus.Examples" `isInfixOf` stripped]
          ++ ["janus.cabal contains reference to janus-examples" | "janus-examples" `isInfixOf` stripped]
   in if null errs then Right () else Left errs

checkJanusCabal :: Text -> Either [String] ()
checkJanusCabal raw =
  case (checkJanusCabalDepsClean raw, checkJanusCabalNoExamples raw) of
    (Right (), Right ()) -> Right ()
    (Left e1, Right ()) -> Left e1
    (Right (), Left e2) -> Left e2
    (Left e1, Left e2) -> Left (e1 ++ e2)

checkRootCabalProject :: Text -> Either [String] ()
checkRootCabalProject raw =
  let stripped = T.unpack (stripCabalComments raw)
      toks = words stripped
      hasDot = "." `elem` toks
      hasExamples = "janus-examples" `elem` toks || "./janus-examples" `elem` toks
      pullsE2E = any (\t -> "janus-examples/e2e" `isInfixOf` t || t == "e2e") toks
      errs =
        (["root cabal.project missing '.' package" | not hasDot])
          ++ (["root cabal.project missing 'janus-examples' package" | not hasExamples])
          ++ (["root cabal.project must NOT include janus-examples/e2e" | pullsE2E])
   in if null errs then Right () else Left errs

checkExamplesLibDeps :: Text -> Either [String] ()
checkExamplesLibDeps raw =
  let (_, stanzas) = parseCabalStanzas raw
      libs = [s | s <- stanzas, csKind s == "library"]
      libDeps = Set.fromList (concatMap (resolveStanzaBuildDepends stanzas) libs)
      missingLibDeps = [d | d <- ["janus", "zlib", "bytestring", "vector"], not (d `Set.member` libDeps)]
      errs =
        (["janus-examples.cabal missing library stanza" | null libs])
          ++ ["janus-examples.cabal library missing dependency: " ++ d | d <- missingLibDeps]
   in if null errs then Right () else Left errs

checkExamplesCabal :: [String] -> Text -> Either [String] ()
checkExamplesCabal slugs raw =
  let (topLines, stanzas) = parseCabalStanzas raw
      pkgNameOk =
        any
          (\l ->
             let t = map toLower (dropWhile isSpace l)
              in "name:" `isPrefixOf` t && "janus-examples" == dropWhile isSpace (drop 5 t))
          topLines
      libs = [s | s <- stanzas, csKind s == "library"]
      libDeps = Set.fromList (concatMap (resolveStanzaBuildDepends stanzas) libs)
      missingLibDeps = [d | d <- ["janus", "zlib", "bytestring", "vector"], not (d `Set.member` libDeps)]
      execNames = Set.fromList [csName s | s <- stanzas, csKind s == "executable"]
      missingExecs = ["janus-example-" ++ slug | slug <- slugs, not (("janus-example-" ++ slug) `Set.member` execNames)]
      errs =
        (["janus-examples.cabal name is not 'janus-examples'" | not pkgNameOk])
          ++ (["janus-examples.cabal missing library stanza" | null libs])
          ++ ["janus-examples.cabal library missing dependency: " ++ d | d <- missingLibDeps]
          ++ ["janus-examples.cabal missing executable stanza: " ++ e | e <- missingExecs]
   in if null errs then Right () else Left errs

stripNixComments :: Text -> Text
stripNixComments = T.pack . goNormal . T.unpack
  where
    goNormal [] = []
    goNormal ('#' : rest) = goLineComment rest
    goNormal ('/' : '*' : rest) = goBlockComment rest
    goNormal ('\'' : '\'' : rest) = '\'' : '\'' : goIndentedStr rest
    goNormal ('"' : rest) = '"' : goDoubleStr rest
    goNormal (c : rest) = c : goNormal rest

    goLineComment [] = []
    goLineComment ('\n' : rest) = '\n' : goNormal rest
    goLineComment (_ : rest) = goLineComment rest

    goBlockComment [] = []
    goBlockComment ('*' : '/' : rest) = ' ' : goNormal rest
    goBlockComment (_ : rest) = goBlockComment rest

    goDoubleStr [] = []
    goDoubleStr ('\\' : c : rest) = '\\' : c : goDoubleStr rest
    goDoubleStr ('"' : rest) = '"' : goNormal rest
    goDoubleStr (c : rest) = c : goDoubleStr rest

    goIndentedStr [] = []
    goIndentedStr ('\'' : '\'' : '\'' : rest) = '\'' : '\'' : '\'' : goNormal rest
    goIndentedStr ('\'' : '\'' : '$' : '{' : rest) = '\'' : '\'' : '$' : '{' : goIndentedStr rest
    goIndentedStr ('\'' : '\'' : rest) = '\'' : '\'' : goNormal rest
    goIndentedStr (c : rest) = c : goIndentedStr rest

extractBalanced :: Char -> Char -> String -> Maybe String
extractBalanced openCh closeCh = findOpen
  where
    findOpen [] = Nothing
    findOpen (c : cs)
      | c == openCh = collect (1 :: Int) [] cs
      | otherwise = findOpen cs
    collect :: Int -> String -> String -> Maybe String
    collect _ acc [] = Just (reverse acc)
    collect depth acc (c : cs)
      | c == openCh = collect (depth + 1) (c : acc) cs
      | c == closeCh =
          if depth == 1
            then Just (reverse acc)
            else collect (depth - 1) (c : acc) cs
      | otherwise = collect depth (c : acc) cs

findAfterMarker :: String -> String -> Maybe String
findAfterMarker marker hay = go hay
  where
    go [] = Nothing
    go s@(_ : rest)
      | marker `isPrefixOf` s = Just (drop (length marker) s)
      | otherwise = go rest

isNixIdentChar :: Char -> Bool
isNixIdentChar c = isAlphaNum c || c == '_' || c == '-' || c == '\''

trimStr :: String -> String
trimStr = reverse . dropWhile isSpace . reverse . dropWhile isSpace

skipNixDoubleStr :: String -> (String, String)
skipNixDoubleStr [] = ([], [])
skipNixDoubleStr ('\\' : x : xs) =
  let (l, r) = skipNixDoubleStr xs
   in ('\\' : x : l, r)
skipNixDoubleStr ('"' : xs) = ([], xs)
skipNixDoubleStr (x : xs) =
  let (l, r) = skipNixDoubleStr xs
   in (x : l, r)

skipNixIndentedStr :: String -> (String, String)
skipNixIndentedStr [] = ([], [])
skipNixIndentedStr ('\'' : '\'' : '\'' : xs) =
  let (l, r) = skipNixIndentedStr xs
   in ('\'' : '\'' : '\'' : l, r)
skipNixIndentedStr ('\'' : '\'' : '$' : '{' : xs) =
  let (l, r) = skipNixIndentedStr xs
   in ('\'' : '\'' : '$' : '{' : l, r)
skipNixIndentedStr ('\'' : '\'' : xs) = ([], xs)
skipNixIndentedStr (x : xs) =
  let (l, r) = skipNixIndentedStr xs
   in (x : l, r)

extractAttrRhs :: String -> String -> Maybe String
extractAttrRhs attrName = go Nothing
  where
    go _ [] = Nothing
    go _ ('"' : rest) =
      let (_, after) = skipNixDoubleStr rest
       in go (Just '"') after
    go _ ('\'' : '\'' : rest) =
      let (_, after) = skipNixIndentedStr rest
       in go (Just '\'') after
    go prev s@(c : cs)
      | maybe True (\p -> not (isNixIdentChar p) && p /= '.') prev
          && attrName `isPrefixOf` s =
          let afterName = dropWhile isSpace (drop (length attrName) s)
           in case afterName of
                ('=' : next : rhs)
                  | next /= '=' -> Just (consumeRhs (next : rhs))
                ('=' : []) -> Just ""
                _ -> go (Just c) cs
      | otherwise = go (Just c) cs

    consumeRhs = scanRhs (0 :: Int) []
    scanRhs _ acc [] = trimStr (reverse acc)
    scanRhs d acc ('"' : rest) =
      let (lit, after) = skipNixDoubleStr rest
       in scanRhs d ('"' : reverse lit ++ ('"' : acc)) after
    scanRhs d acc ('\'' : '\'' : rest) =
      let (lit, after) = skipNixIndentedStr rest
       in scanRhs d ('\'' : '\'' : reverse lit ++ ('\'' : '\'' : acc)) after
    scanRhs d acc (c : cs)
      | c `elem` ("([{" :: String) = scanRhs (d + 1) (c : acc) cs
      | c `elem` (")]}" :: String) = scanRhs (max 0 (d - 1)) (c : acc) cs
      | d == 0 && c == ';' = trimStr (reverse acc)
      | otherwise = scanRhs d (c : acc) cs

splitDepth0PlusPlus :: String -> [String]
splitDepth0PlusPlus = go (0 :: Int) [] []
  where
    go _ cur acc [] = reverse (trimStr (reverse cur) : acc)
    go d cur acc ('"' : rest) =
      let (lit, after) = skipNixDoubleStr rest
       in go d ('"' : reverse lit ++ ('"' : cur)) acc after
    go d cur acc ('\'' : '\'' : rest) =
      let (lit, after) = skipNixIndentedStr rest
       in go d ('\'' : '\'' : reverse lit ++ ('\'' : '\'' : cur)) acc after
    go d cur acc ('+' : '+' : rest)
      | d == 0 = go 0 [] (trimStr (reverse cur) : acc) rest
    go d cur acc (c : cs)
      | c `elem` ("([{" :: String) = go (d + 1) (c : cur) acc cs
      | c `elem` (")]}" :: String) = go (max 0 (d - 1)) (c : cur) acc cs
      | otherwise = go d (c : cur) acc cs

resolveNixDepsFor :: String -> String -> String -> Either String [String]
resolveNixDepsFor attrName fullNix block =
  case extractAttrRhs attrName block of
    Nothing -> Right []
    Just rhs -> resolveExpr Set.empty rhs
  where
    resolveExpr visited exprStr =
      let parts = filter (not . null) (splitDepth0PlusPlus exprStr)
       in if null parts
            then Left ("empty dependency expression for " ++ attrName)
            else concat <$> mapM (resolvePart visited) parts
    resolvePart visited part =
      case part of
        ('[' : _) | last part == ']' ->
          case extractBalanced '[' ']' part of
            Just inside -> Right (words (map (\c -> if c `elem` [',', ';', '(', ')'] then ' ' else c) inside))
            Nothing -> Left ("unbalanced list in " ++ attrName)
        (c0 : _) | (isAlpha c0 || c0 == '_') && all isNixIdentChar part ->
          if part `Set.member` visited
            then Left ("cycle in Nix binding '" ++ part ++ "'")
            else case extractAttrRhs part fullNix of
              Just boundRhs -> resolveExpr (Set.insert part visited) boundRhs
              Nothing -> Left ("unresolved Nix identifier '" ++ part ++ "'")
        _ -> Left ("unresolved non-inline expression in " ++ attrName ++ ": " ++ take 60 part)

isForbiddenNixDep :: [String] -> String -> Bool
isForbiddenNixDep forbidden tok =
  tok `elem` forbidden || lastDotSeg tok `elem` forbidden
  where
    lastDotSeg s = case break (== '.') s of
      (a, []) -> a
      (_, _ : rest) -> lastDotSeg rest

extractJanusDerivationBlock :: String -> Maybe String
extractJanusDerivationBlock nixStr =
  case findAfterMarker "derivation =" nixStr of
    Just after ->
      case findAfterMarker "mkDerivation" after of
        Just mkBody -> extractBalanced '{' '}' mkBody
        Nothing -> Just (takeUntilPackages after)
    Nothing ->
      case findAfterMarker "pname = \"janus\"" nixStr of
        Just after -> Just (takeUntilPackages after)
        Nothing -> Nothing
  where
    takeUntilPackages [] = []
    takeUntilPackages s@(c : cs)
      | "packages =" `isPrefixOf` s = []
      | otherwise = c : takeUntilPackages cs

checkFlakeJanusClean :: Text -> Either [String] ()
checkFlakeJanusClean raw =
  let cleaned = T.unpack (stripNixComments raw)
   in case extractJanusDerivationBlock cleaned of
        Nothing -> Left ["flake.nix: could not locate main janus derivation block"]
        Just janusBlock ->
          let forbiddenNix = ["zlib", "optparse-applicative", "JuicyPixels", "janus-examples", "time", "random"]
              inspectAttr attr = case resolveNixDepsFor attr cleaned janusBlock of
                Left err -> ["flake.nix janus " ++ attr ++ " non-inline/unresolved: " ++ err]
                Right deps ->
                  ["flake.nix janus " ++ attr ++ " contaminated with: " ++ d | d <- deps, isForbiddenNixDep forbiddenNix d]
              errs =
                concatMap
                  inspectAttr
                  [ "libraryHaskellDepends"
                  , "executableHaskellDepends"
                  , "librarySystemDepends"
                  , "testHaskellDepends"
                  ]
           in if null errs then Right () else Left errs

extractPackagesBlock :: String -> Maybe String
extractPackagesBlock nixStr = do
  afterPkg <- findAttrEq "packages" nixStr
  extractBalanced '{' '}' afterPkg
  where
    findAttrEq _ [] = Nothing
    findAttrEq name s@(_ : cs)
      | name `isPrefixOf` s =
          let afterName = dropWhile isSpace (drop (length name) s)
           in case afterName of
                ('=' : rhs) -> Just rhs
                _ -> findAttrEq name cs
      | otherwise = findAttrEq name cs

extractDevShellBlock :: String -> Maybe String
extractDevShellBlock nixStr = do
  afterShell <- findAfterMarker "devShell" nixStr
  let trimmed = dropWhile (\c -> isSpace c || c == '=') afterShell
   in if null trimmed then Nothing else Just trimmed

checkFlakeExamplesDerivation :: Text -> Either [String] ()
checkFlakeExamplesDerivation raw =
  let cleaned = T.unpack (stripNixComments raw)
      hasRefExamplesDir = "./janus-examples" `isInfixOf` cleaned
      hasExamplesPname = "pname = \"janus-examples\"" `isInfixOf` cleaned || "janus-examples" `isInfixOf` cleaned
      errs =
        (["flake.nix missing './janus-examples' derivation source reference" | not hasRefExamplesDir])
          ++ (["flake.nix missing janus-examples derivation definition" | not hasExamplesPname])
   in if null errs then Right () else Left errs

checkFlakePackagesAttr :: Text -> Either [String] ()
checkFlakePackagesAttr raw =
  let cleaned = T.unpack (stripNixComments raw)
      errs = case extractPackagesBlock cleaned of
        Nothing -> ["flake.nix: missing 'packages = { ... }' block"]
        Just pkgBlock ->
          let hasJanusAttr =
                "${packageName}" `isInfixOf` pkgBlock
                  || "janus =" `isInfixOf` pkgBlock
                  || "janus=" `isInfixOf` pkgBlock
              hasExamplesAttr = "janus-examples" `isInfixOf` pkgBlock
           in (["flake.nix packages block missing janus attribute" | not hasJanusAttr])
                ++ (["flake.nix packages block missing janus-examples attribute" | not hasExamplesAttr])
   in if null errs then Right () else Left errs

checkFlakeDevShell :: Text -> Either [String] ()
checkFlakeDevShell raw =
  let cleaned = T.unpack (stripNixComments raw)
      errs = case extractDevShellBlock cleaned of
        Nothing -> ["flake.nix: missing 'devShell' block"]
        Just dsBlock ->
          (["flake.nix devShell missing 'zlib'" | not ("zlib" `isInfixOf` dsBlock)])
            ++ (["flake.nix devShell missing 'cabal-install'" | not ("cabal-install" `isInfixOf` dsBlock)])
   in if null errs then Right () else Left errs

checkFlakeHasExamples :: Text -> Either [String] ()
checkFlakeHasExamples raw =
  let errs =
        either id (const []) (checkFlakeExamplesDerivation raw)
          ++ either id (const []) (checkFlakePackagesAttr raw)
          ++ either id (const []) (checkFlakeDevShell raw)
   in if null errs then Right () else Left errs

checkFlakeNix :: Text -> Either [String] ()
checkFlakeNix raw =
  case (checkFlakeJanusClean raw, checkFlakeHasExamples raw) of
    (Right (), Right ()) -> Right ()
    (Left e1, Right ()) -> Left e1
    (Right (), Left e2) -> Left e2
    (Left e1, Left e2) -> Left (e1 ++ e2)

stripHaskellComments :: Text -> Text
stripHaskellComments = T.pack . goNormal . T.unpack
  where
    goNormal [] = []
    goNormal ('{' : '-' : '#' : rest) = '{' : '-' : '#' : goPragma rest
    goNormal ('{' : '-' : rest) = goBlock 1 rest
    goNormal ('-' : '-' : rest) = goLine rest
    goNormal ('"' : rest) = '"' : goString rest
    goNormal (c : rest) = c : goNormal rest

    goPragma [] = []
    goPragma ('#' : '-' : '}' : rest) = '#' : '-' : '}' : goNormal rest
    goPragma (c : rest) = c : goPragma rest

    goBlock :: Int -> String -> String
    goBlock _ [] = []
    goBlock n ('{' : '-' : rest) = goBlock (n + 1) rest
    goBlock n ('-' : '}' : rest)
      | n <= 1 = ' ' : goNormal rest
      | otherwise = goBlock (n - 1) rest
    goBlock n ('\n' : rest) = '\n' : goBlock n rest
    goBlock n (_ : rest) = goBlock n rest

    goLine [] = []
    goLine ('\n' : rest) = '\n' : goNormal rest
    goLine (_ : rest) = goLine rest

    goString [] = []
    goString ('\\' : c : rest) = '\\' : c : goString rest
    goString ('"' : rest) = '"' : goNormal rest
    goString (c : rest) = c : goString rest

extractHaskellImports :: Text -> [String]
extractHaskellImports raw =
  let cleaned = stripHaskellComments raw
      lns = lines (T.unpack cleaned)
   in mapMaybe parseImportLine lns
  where
    parseImportLine ln =
      case words ln of
        ("import" : rest) -> extractModName rest
        _ -> Nothing
    extractModName [] = Nothing
    extractModName (tok : rest)
      | tok == "qualified" = extractModName rest
      | tok == "{-#" = extractModName (dropAfterPragma rest)
      | "\"" `isPrefixOf` tok = extractModName rest
      | otherwise =
          let modName = takeWhile (\c -> isAlphaNum c || c == '.' || c == '_') tok
           in if null modName then Nothing else Just modName
    dropAfterPragma [] = []
    dropAfterPragma ("#-}" : xs) = xs
    dropAfterPragma (_ : xs) = dropAfterPragma xs

isJanusCoreModule :: String -> Bool
isJanusCoreModule modName =
  modName == "Janus"
    || ("Janus." `isPrefixOf` modName && not ("Janus.Examples" `isPrefixOf` modName))

checkJanusImports :: Text -> Either String [String]
checkJanusImports raw =
  let imps = extractHaskellImports raw
      coreImps = filter isJanusCoreModule imps
   in if null coreImps
        then Left ("No core Janus.* import found (found imports: " ++ show imps ++ ")")
        else Right coreImps

checkCommonPRNG :: Text -> Either String ()
checkCommonPRNG raw =
  let cleaned = T.unpack (stripHaskellComments raw)
      imps = extractHaskellImports raw
      usesSysRandom = "System.Random" `elem` imps
      usesJanusPrim =
        "ScalarPrimSpec" `isInfixOf` cleaned
          || "ExpBits" `isInfixOf` cleaned
          || "ExpMurmurHash" `isInfixOf` cleaned
   in if usesSysRandom
        then Left "Common/PRNG.hs must not import System.Random"
        else
          if not usesJanusPrim
            then Left "Common/PRNG.hs must use Janus ScalarPrimSpec / ExpBits / ExpMurmurHash"
            else Right ()

checkExamplesJanusUsage :: FilePath -> IO (Either [String] Int)
checkExamplesJanusUsage repoRoot = do
  let exDir = repoRoot </> "janus-examples" </> "src" </> "Janus" </> "Examples"
  exists <- doesDirectoryExist exDir
  if not exists
    then pure (Left ["Directory missing: " ++ exDir])
    else do
      entries <- listDirectory exDir
      hsFiles <- fmap concat $ forM entries $ \e -> do
        let p = exDir </> e
        isFile <- doesFileExist p
        if isFile && takeExtension e == ".hs"
          then pure [p]
          else pure []
      if null hsFiles
        then pure (Left ["No .hs example modules found in " ++ exDir])
        else do
          results <- forM hsFiles $ \fp -> do
            txt <- TIO.readFile fp
            case checkJanusImports txt of
              Left err -> pure (Just (fp ++ ": " ++ err))
              Right _ -> pure Nothing
          let errs = [e | Just e <- results]
          if null errs
            then pure (Right (length hsFiles))
            else pure (Left errs)
