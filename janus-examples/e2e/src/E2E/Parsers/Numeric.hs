module E2E.Parsers.Numeric
  ( StdoutData(..)
  , extractStdout
  , lookupKeyFuzzy
  , containsNaNOrInfToken
  , extractDoubles
  , parseDoubleToken
  ) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, toLower)
import Data.List (isInfixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

data StdoutData = StdoutData
  { sdRaw :: !Text
  , sdHasNaNOrInf :: !Bool
  , sdKeyValues :: !(Map Text [Double])
  , sdOrderedKVs :: ![(Text, [Double])]
  , sdPairs :: ![(Double, Double)]
  , sdVectors :: ![[Double]]
  , sdMatrices :: ![[[Double]]]
  , sdLines :: ![(Text, [Double])]
  , sdAllNumbers :: ![Double]
  } deriving (Eq, Show)

isBoundaryBeforeNum :: Maybe Char -> Bool
isBoundaryBeforeNum Nothing = True
isBoundaryBeforeNum (Just c) = not (isAlphaNum c || c == '_' || c == '.')

isBoundaryAfterNumRest :: String -> Bool
isBoundaryAfterNumRest [] = True
isBoundaryAfterNumRest ('.' : next : _) = not (isAlphaNum next || next == '.')
isBoundaryAfterNumRest ('.' : []) = True
isBoundaryAfterNumRest (c : _) = not (isAlphaNum c || c == '_')

-- | Check case-insensitively for standalone NaN / Inf / -Inf / +Inf / Infinity tokens.
containsNaNOrInfToken :: Text -> Bool
containsNaNOrInfToken txt =
  any isBadToken (tokenize (T.unpack txt))
  where
    isSep c =
      isSpace c
        || c `elem` [',', ';', ':', '=', '(', ')', '[', ']', '{', '}', '"', '\'', '|', '<', '>']
    tokenize [] = []
    tokenize s =
      let s' = dropWhile isSep s
       in if null s'
            then []
            else
              let (tok, rest) = break isSep s'
               in map toLower tok : tokenize rest
    isBadToken t =
      t `elem` ["nan", "+nan", "-nan", "inf", "+inf", "-inf", "infinity", "+infinity", "-infinity"]

-- | Parse a single strict finite double token (no NaN/Inf).
parseDoubleToken :: String -> Maybe Double
parseDoubleToken s =
  case readMaybeFixed s of
    Just d | not (isNaN d || isInfinite d) -> Just d
    _ -> Nothing
  where
    readMaybeFixed str =
      case str of
        '+' : '.' : rest -> readMaybe ("0." ++ rest)
        '+' : rest -> case rest of
          (d : _) | isDigit d -> readMaybe rest
          _ -> Nothing
        '-' : '.' : rest -> readMaybe ("-0." ++ rest)
        '.' : rest -> readMaybe ("0." ++ rest)
        _ -> readMaybe str

-- | Extract all finite numbers from arbitrary text, skipping identifiers like L2 or x0.
extractDoubles :: Text -> [Double]
extractDoubles = scanNums Nothing . T.unpack
  where
    scanNums _ [] = []
    scanNums prev s@(c : cs)
      | isBoundaryBeforeNum prev && startsNumber s =
          let (numStr, rest) = consumeNumber s
           in if isBoundaryAfterNumRest rest
                then case parseDoubleToken numStr of
                  Just d -> d : scanNums (lastChar numStr) rest
                  Nothing -> scanNums (Just c) cs
                else scanNums (Just c) cs
      | otherwise = scanNums (Just c) cs

    lastChar [] = Nothing
    lastChar xs = Just (last xs)

    startsNumber (d : _) | isDigit d = True
    startsNumber ('.' : d : _) | isDigit d = True
    startsNumber (s : d : _) | (s == '-' || s == '+') && isDigit d = True
    startsNumber (s : '.' : d : _) | (s == '-' || s == '+') && isDigit d = True
    startsNumber _ = False

    consumeNumber s =
      let (signPart, r1) = case s of
            (sg : rest) | sg == '-' || sg == '+' -> ([sg], rest)
            _ -> ([], s)
          (intPart, r2) = span isDigit r1
          (fracPart, r3) = case r2 of
            ('.' : d : rest) | isDigit d ->
              let (ds, r') = span isDigit (d : rest)
               in ('.' : ds, r')
            _ -> ([], r2)
          (expPart, r4) = case r3 of
            (e : rest) | e == 'e' || e == 'E' ->
              case rest of
                (sg : d : r') | (sg == '+' || sg == '-') && isDigit d ->
                  let (ds, r'') = span isDigit (d : r')
                   in (e : sg : ds, r'')
                (d : r') | isDigit d ->
                  let (ds, r'') = span isDigit (d : r')
                   in (e : ds, r'')
                _ -> ([], r3)
            _ -> ([], r3)
       in (signPart ++ intPart ++ fracPart ++ expPart, r4)

normalizeKey :: Text -> Text
normalizeKey = T.toLower . T.unwords . T.words

splitDepth0Delims :: String -> [String]
splitDepth0Delims = go (0 :: Int) [] []
  where
    updDepth c d
      | c `elem` ("([{" :: String) = d + 1
      | c `elem` (")]}" :: String) = max 0 (d - 1)
      | otherwise = d
    go _ cur acc [] = reverse (reverse cur : acc)
    go d cur acc (c : cs)
      | d == 0 && (c == ':' || c == '=') = go 0 [] (reverse cur : acc) cs
      | otherwise = go (updDepth c d) (c : cur) acc cs

cleanLeadingKey :: String -> Text
cleanLeadingKey rawKey =
  let parts = splitDepth0Sep rawKey
      picked = case reverse parts of
        (lastSeg : _) | any isAlpha lastSeg -> lastSeg
        _ -> rawKey
   in normalizeKey (T.pack picked)
  where
    splitDepth0Sep = go (0 :: Int) [] []
    updDepth c d
      | c `elem` ("([{" :: String) = d + 1
      | c `elem` (")]}" :: String) = max 0 (d - 1)
      | otherwise = d
    go _ cur acc [] = reverse (reverse cur : acc)
    go d cur acc (c : cs)
      | d == 0 && (c == ',' || c == ';') = go 0 [] (reverse cur : acc) cs
      | otherwise = go (updDepth c d) (c : cur) acc cs

isKeyStartChar :: Char -> Bool
isKeyStartChar c = isAlpha c || c `elem` ("_|*(" :: String)

-- | Split an intermediate segment between two key=value delimiters into (valuePart, nextKeyPart).
splitValAndNextKey :: String -> Maybe (String, String)
splitValAndNextKey seg =
  case findCommaSplit seg of
    Just res -> Just res
    Nothing -> findSpaceSplit seg
  where
    updDepth c d
      | c `elem` ("([{" :: String) = d + 1
      | c `elem` (")]}" :: String) = max 0 (d - 1)
      | otherwise = d

    -- Try rightmost depth-0 ',' or ';' where suffix starts with a key char and prefix has numbers
    findCommaSplit s =
      let idxs = [i | (i, c, d) <- indexedDepth s, d == 0 && (c == ',' || c == ';')]
       in firstValid [splitAt i s | i <- reverse idxs]

    indexedDepth s = go (0 :: Int) (0 :: Int) s
      where
        go _ _ [] = []
        go i d (c : cs) =
          let d' = updDepth c d
           in (i, c, d) : go (i + 1) d' cs

    firstValid [] = Nothing
    firstValid ((lhs, _ : rhs) : rest) =
      let trimmedR = dropWhile isSpace rhs
       in case trimmedR of
            (c0 : _)
              | isKeyStartChar c0
                  && any isAlpha trimmedR
                  && not (null (extractDoubles (T.pack lhs))) ->
                  Just (lhs, trimmedR)
            _ -> firstValid rest
    firstValid (_ : rest) = firstValid rest

    -- Fallback: whitespace gap at depth 0 after at least one number/closing bracket
    findSpaceSplit s = goSpace (0 :: Int) False [] s
      where
        goSpace _ _ _ [] = Nothing
        goSpace d seenVal acc (c : cs)
          | d == 0 && seenVal && isSpace c =
              let trimmedR = dropWhile isSpace cs
               in case trimmedR of
                    (c0 : _)
                      | isKeyStartChar c0 && any isAlpha trimmedR ->
                          let lhs = reverse acc
                           in if null (extractDoubles (T.pack lhs))
                                then goSpace d seenVal (c : acc) cs
                                else Just (lhs, trimmedR)
                    _ -> goSpace d seenVal (c : acc) cs
          | otherwise =
              let d' = updDepth c d
                  seen' = seenVal || isDigit c || (d' == 0 && c `elem` (")]" :: String))
               in goSpace d' seen' (c : acc) cs

parsePrefixLabel :: String -> Maybe (Text, [Double])
parsePrefixLabel raw =
  case words raw of
    [lbl, numTok]
      | all (\c -> isAlpha c || c == '_') lbl ->
          case parseDoubleToken numTok of
            Just n -> Just (normalizeKey (T.pack lbl), [n])
            Nothing -> Nothing
    _ -> Nothing

parseKeyValuePairs :: Text -> [(Text, [Double])]
parseKeyValuePairs ln =
  case splitDepth0Delims (T.unpack ln) of
    [] -> []
    [_] -> []
    (s0 : restSegs) -> go (cleanLeadingKey s0) (Just s0) restSegs
  where
    go _ _ [] = []
    go curKey _ [lastSeg] =
      let vals = extractDoubles (T.pack lastSeg)
       in [(curKey, vals) | not (T.null curKey) && not (null vals)]
    go curKey rawCur (seg : segs) =
      let nums = extractDoubles (T.pack seg)
       in if null nums
            then
              let prefixKV = case rawCur of
                    Just r -> maybe [] (: []) (parsePrefixLabel r)
                    Nothing -> []
               in prefixKV ++ go (cleanLeadingKey seg) (Just seg) segs
            else case splitValAndNextKey seg of
              Just (valPart, nextKeyPart) ->
                let vals = extractDoubles (T.pack valPart)
                    emitted = [(curKey, vals) | not (T.null curKey) && not (null vals)]
                 in emitted ++ go (cleanLeadingKey nextKeyPart) (Just nextKeyPart) segs
              Nothing ->
                -- Could not isolate a trailing key; treat entire remaining tail as value for curKey
                let vals = extractDoubles (T.pack (seg ++ concatMap (':' :) segs))
                 in [(curKey, vals) | not (T.null curKey) && not (null vals)]

extractPairs :: String -> [(Double, Double)]
extractPairs [] = []
extractPairs ('(' : rest) =
  let (inside, after) = break (\c -> c == ')' || c == '(') rest
   in case after of
        (')' : tailStr)
          | '[' `notElem` inside && ']' `notElem` inside ->
              case extractDoubles (T.pack inside) of
                [a, b] -> (a, b) : extractPairs tailStr
                _ -> extractPairs rest
        _ -> extractPairs rest
extractPairs (_ : rest) = extractPairs rest

consumeBracketedBody :: String -> Int -> String -> Maybe (String, String)
consumeBracketedBody [] _ _ = Nothing
consumeBracketedBody (c : cs) depth acc
  | c == '[' = consumeBracketedBody cs (depth + 1) (c : acc)
  | c == ']' =
      if depth == 1
        then Just (reverse acc, cs)
        else consumeBracketedBody cs (depth - 1) (c : acc)
  | otherwise = consumeBracketedBody cs depth (c : acc)

extractFlatVectors :: String -> [[Double]]
extractFlatVectors [] = []
extractFlatVectors ('[' : rest) =
  case dropWhile isSpace rest of
    ('[' : _) ->
      case consumeBracketedBody rest (1 :: Int) [] of
        Just (_, tailStr) -> extractFlatVectors tailStr
        Nothing -> extractFlatVectors rest
    _ ->
      let (inside, after) = break (\c -> c == ']' || c == '[') rest
       in case after of
            (']' : tailStr) ->
              let nums = extractDoubles (T.pack inside)
               in if null nums
                    then extractFlatVectors tailStr
                    else nums : extractFlatVectors tailStr
            _ -> extractFlatVectors rest
extractFlatVectors (_ : rest) = extractFlatVectors rest

extractMatrices :: String -> [[[Double]]]
extractMatrices [] = []
extractMatrices ('[' : rest) =
  case dropWhile isSpace rest of
    ('[' : _) ->
      case consumeBracketedBody rest (1 :: Int) [] of
        Just (body, tailStr) ->
          let rows = extractFlatVectors body
           in if length rows >= 2
                then rows : extractMatrices tailStr
                else extractMatrices rest
        Nothing -> extractMatrices rest
    _ -> extractMatrices rest
extractMatrices (_ : rest) = extractMatrices rest

extractStdout :: Text -> StdoutData
extractStdout raw =
  let lns = T.lines raw
      lineNums = [(ln, extractDoubles ln) | ln <- lns]
      rawKVs = concatMap parseKeyValuePairs lns
      kvs = Map.fromListWith (\new old -> old ++ new) rawKVs
      orderedKeys = reverse (dedupKeys (reverse (map fst rawKVs)))
      orderedKVs = [(k, kvs Map.! k) | k <- orderedKeys]
      rawStr = T.unpack raw
      allNums = concatMap snd lineNums
   in StdoutData
        { sdRaw = raw
        , sdHasNaNOrInf = containsNaNOrInfToken raw
        , sdKeyValues = kvs
        , sdOrderedKVs = orderedKVs
        , sdPairs = extractPairs rawStr
        , sdVectors = extractFlatVectors rawStr
        , sdMatrices = extractMatrices rawStr
        , sdLines = lineNums
        , sdAllNumbers = allNums
        }
  where
    dedupKeys [] = []
    dedupKeys (x : xs) = x : dedupKeys (filter (/= x) xs)

lookupKeyFuzzy :: [Text] -> StdoutData -> Maybe [Double]
lookupKeyFuzzy needles sd =
  let normNeedles = map normalizeKey needles
      entries = sdOrderedKVs sd
      matchExact n = lookup n entries
      matchSub n =
        case [vs | (k, vs) <- entries, T.unpack n `isInfixOf` T.unpack k] of
          [] -> Nothing
          xs -> Just (last xs)
   in case firstJust (map matchExact normNeedles) of
        Just v -> Just v
        Nothing -> firstJust (map matchSub normNeedles)
  where
    firstJust [] = Nothing
    firstJust (Just x : _) = Just x
    firstJust (Nothing : xs) = firstJust xs
