module E2E.Parsers.SVG
  ( SvgCircle(..)
  , SvgRect(..)
  , SvgLine(..)
  , SvgPath(..)
  , SvgDoc(..)
  , parseSVG
  , svgPrimitiveCount
  , svgAllPoints
  ) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, toLower)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import E2E.Parsers.Numeric (containsNaNOrInfToken, extractDoubles, parseDoubleToken)

data SvgCircle = SvgCircle
  { scCx :: !Double
  , scCy :: !Double
  , scR :: !Double
  } deriving (Eq, Show)

data SvgRect = SvgRect
  { srX :: !Double
  , srY :: !Double
  , srW :: !Double
  , srH :: !Double
  } deriving (Eq, Show)

data SvgLine = SvgLine
  { slX1 :: !Double
  , slY1 :: !Double
  , slX2 :: !Double
  , slY2 :: !Double
  } deriving (Eq, Show)

data SvgPath = SvgPath
  { spCommandCount :: !Int
  , spCoords :: ![(Double, Double)]
  } deriving (Eq, Show)

data SvgDoc = SvgDoc
  { svgWidth :: !(Maybe Double)
  , svgHeight :: !(Maybe Double)
  , svgViewBox :: !(Maybe (Double, Double, Double, Double))
  , svgCircles :: ![SvgCircle]
  , svgRects :: ![SvgRect]
  , svgLines :: ![SvgLine]
  , svgPolylines :: ![[(Double, Double)]]
  , svgPolygons :: ![[(Double, Double)]]
  , svgPaths :: ![SvgPath]
  } deriving (Eq, Show)

svgPrimitiveCount :: SvgDoc -> Int
svgPrimitiveCount doc =
  length (svgCircles doc)
    + length (svgRects doc)
    + length (svgLines doc)
    + length (svgPolylines doc)
    + length (svgPolygons doc)
    + length (svgPaths doc)

svgAllPoints :: SvgDoc -> [(Double, Double)]
svgAllPoints doc =
  [(scCx c, scCy c) | c <- svgCircles doc]
    ++ concat [[(slX1 l, slY1 l), (slX2 l, slY2 l)] | l <- svgLines doc]
    ++ concat (svgPolylines doc)
    ++ concat (svgPolygons doc)
    ++ concatMap spCoords (svgPaths doc)

data Tag
  = OpenTag !String !(Map String String) !Bool
  | CloseTag !String
  deriving (Eq, Show)

scanTags :: String -> Either String [Tag]
scanTags = go
  where
    go [] = Right []
    go ('<' : '!' : '-' : '-' : rest) =
      case dropComment rest of
        Nothing -> Left "SVG unclosed XML comment"
        Just after -> go after
    go ('<' : '?' : rest) =
      case dropPI rest of
        Nothing -> Left "SVG unclosed processing instruction"
        Just after -> go after
    go ('<' : '!' : rest) =
      case dropDecl rest of
        Nothing -> Left "SVG unclosed DOCTYPE/declaration"
        Just after -> go after
    go ('<' : rest) = do
      (tagContent, after) <- readTagContent rest
      tag <- parseTag tagContent
      more <- go after
      Right (tag : more)
    go ('>' : _) = Left "SVG stray '>' outside tag"
    go (_ : rest) = go rest

    dropComment [] = Nothing
    dropComment ('-' : '-' : '>' : xs) = Just xs
    dropComment (_ : xs) = dropComment xs

    dropPI [] = Nothing
    dropPI ('?' : '>' : xs) = Just xs
    dropPI (_ : xs) = dropPI xs

    dropDecl [] = Nothing
    dropDecl ('>' : xs) = Just xs
    dropDecl (_ : xs) = dropDecl xs

readTagContent :: String -> Either String (String, String)
readTagContent = go Nothing []
  where
    go (Just _) _ [] = Left "SVG unclosed quote inside tag"
    go Nothing _ [] = Left "SVG unclosed '<' tag"
    go Nothing acc ('<' : _) = Left ("SVG nested '<' inside tag: " ++ reverse acc)
    go Nothing acc ('>' : rest) = Right (reverse acc, rest)
    go Nothing acc (q : rest)
      | q == '"' || q == '\'' = go (Just q) (q : acc) rest
      | otherwise = go Nothing (q : acc) rest
    go (Just q) acc (c : rest)
      | c == q = go Nothing (c : acc) rest
      | otherwise = go (Just q) (c : acc) rest

parseTag :: String -> Either String Tag
parseTag raw =
  let s = dropWhile isSpace raw
   in case s of
        ('/' : rest) ->
          let name = map toLower (takeWhile (\c -> isAlphaNum c || c == ':' || c == '-' || c == '_') (dropWhile isSpace rest))
           in if null name
                then Left "SVG empty closing tag"
                else Right (CloseTag name)
        _ ->
          let revTrimmed = dropWhile isSpace (reverse s)
              (selfClose, body) =
                case revTrimmed of
                  ('/' : revRest) -> (True, reverse revRest)
                  _ -> (False, reverse revTrimmed)
              (nameRaw, attrStr) = break (\c -> isSpace c) body
              name = map toLower nameRaw
           in if null name
                then Left "SVG empty opening tag"
                else do
                  attrs <- parseAttrs attrStr
                  Right (OpenTag name attrs selfClose)

parseAttrs :: String -> Either String (Map String String)
parseAttrs = go Map.empty
  where
    go acc s =
      let s' = dropWhile isSpace s
       in if null s'
            then Right acc
            else
              let (kRaw, r1) = break (\c -> c == '=' || isSpace c) s'
                  k = map toLower kRaw
                  r2 = dropWhile isSpace r1
               in case r2 of
                    ('=' : r3) ->
                      let r4 = dropWhile isSpace r3
                       in case r4 of
                            (q : r5)
                              | q == '"' || q == '\'' ->
                                  let (v, r6) = break (== q) r5
                                   in case r6 of
                                        (_ : r7) -> go (Map.insert k v acc) r7
                                        [] -> Left ("SVG unclosed quote in attribute " ++ k)
                            _ -> Left ("SVG expected quoted value for attribute " ++ k)
                    _ -> Left ("SVG malformed attribute near: " ++ take 20 s')

parseAttrDouble :: String -> Map String String -> Either String (Maybe Double)
parseAttrDouble key attrs =
  case Map.lookup key attrs of
    Nothing -> Right Nothing
    Just val ->
      if containsNaNOrInfToken (T.pack val)
        then Left ("SVG attribute " ++ key ++ " contains NaN/Inf: " ++ val)
        else
          let trimmed = stripUnit (dropWhile isSpace (reverse (dropWhile isSpace (reverse val))))
           in case parseDoubleToken trimmed of
                Just d -> Right (Just d)
                Nothing -> Left ("SVG invalid numeric attribute " ++ key ++ "=" ++ val)
  where
    stripUnit s
      | "px" `isPrefixOf` reverse s = reverse (drop 2 (reverse s))
      | "pt" `isPrefixOf` reverse s = reverse (drop 2 (reverse s))
      | otherwise = s

parseAttrDoubleReq :: String -> Double -> Map String String -> Either String Double
parseAttrDoubleReq key defVal attrs = do
  m <- parseAttrDouble key attrs
  Right (maybe defVal id m)

parsePointsList :: String -> Either String [(Double, Double)]
parsePointsList str =
  if containsNaNOrInfToken (T.pack str)
    then Left ("SVG points contains NaN/Inf: " ++ take 40 str)
    else
      let nums = extractDoubles (T.pack str)
       in if odd (length nums)
            then Left "SVG points attribute has odd number of coordinates"
            else Right (pairUp nums)
  where
    pairUp [] = []
    pairUp (x : y : xs) = (x, y) : pairUp xs
    pairUp [_] = []

extractPathDoubles :: String -> [Double]
extractPathDoubles [] = []
extractPathDoubles s@(_ : cs)
  | startsPathNum s =
      let (numStr, rest) = consumePathNum s
       in case parseDoubleToken numStr of
            Just d -> d : extractPathDoubles rest
            Nothing -> extractPathDoubles cs
  | otherwise = extractPathDoubles cs
  where
    startsPathNum (d : _) | isDigit d = True
    startsPathNum ('.' : d : _) | isDigit d = True
    startsPathNum (sg : d : _) | (sg == '-' || sg == '+') && isDigit d = True
    startsPathNum (sg : '.' : d : _) | (sg == '-' || sg == '+') && isDigit d = True
    startsPathNum _ = False

    consumePathNum str =
      let (signPart, r1) = case str of
            (sg : rest) | sg == '-' || sg == '+' -> ([sg], rest)
            _ -> ([], str)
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

parsePathData :: String -> Either String SvgPath
parsePathData dStr =
  if containsNaNOrInfToken (T.pack dStr)
    then Left "SVG path d attribute contains NaN/Inf"
    else
      let cmds = length [c | c <- dStr, isAlpha c && toLower c `elem` ("mlhvcsqtaz" :: String)]
          nums = extractPathDoubles dStr
       in if cmds == 0
            then Left "SVG path d attribute has no commands"
            else Right (SvgPath cmds (pairPrefix nums))
  where
    pairPrefix (x : y : xs) = (x, y) : pairPrefix xs
    pairPrefix _ = []

parseSVG :: Text -> Either String SvgDoc
parseSVG raw = do
  tags <- scanTags (T.unpack raw)
  let (beforeSvg, fromSvg) = break isOpenSvg tags
  if CloseTag "svg" `elem` beforeSvg
    then Left "SVG closing </svg> tag appears before <svg> opening tag"
    else case fromSvg of
      [] -> Left "SVG missing <svg> root opening tag"
      (OpenTag _ _ selfClosedSvg : afterOpenSvg) ->
        if not selfClosedSvg && CloseTag "svg" `notElem` afterOpenSvg
          then Left "SVG missing </svg> closing tag after <svg>"
          else do
            (mw, mh, mvb) <- extractRootAttrs tags
            let initDoc = SvgDoc mw mh mvb [] [] [] [] [] []
            finalDoc <- foldTags initDoc tags
            if svgPrimitiveCount finalDoc == 0
              then Left "SVG contains zero geometric primitives"
              else Right finalDoc
      (_ : _) -> Left "SVG missing <svg> root opening tag"
  where
    isOpenSvg (OpenTag "svg" _ _) = True
    isOpenSvg _ = False

    extractRootAttrs tags =
      case [attrs | OpenTag "svg" attrs _ <- tags] of
        (attrs : _) -> do
          w <- parseAttrDouble "width" attrs
          h <- parseAttrDouble "height" attrs
          vb <- case Map.lookup "viewbox" attrs of
            Nothing -> Right Nothing
            Just vbStr ->
              if containsNaNOrInfToken (T.pack vbStr)
                then Left "SVG viewBox contains NaN/Inf"
                else case extractDoubles (T.pack vbStr) of
                  [a, b, c, d] -> Right (Just (a, b, c, d))
                  _ -> Left ("SVG invalid viewBox: " ++ vbStr)
          Right (w, h, vb)
        [] -> Left "SVG missing <svg> attributes"

    foldTags doc [] = Right doc
    foldTags doc (CloseTag _ : rest) = foldTags doc rest
    foldTags doc (OpenTag tagName attrs _ : rest) = do
      doc' <- case tagName of
        "circle" -> do
          cx <- parseAttrDoubleReq "cx" 0.0 attrs
          cy <- parseAttrDoubleReq "cy" 0.0 attrs
          r <- parseAttrDoubleReq "r" 0.0 attrs
          Right doc {svgCircles = svgCircles doc ++ [SvgCircle cx cy r]}
        "rect" -> do
          x <- parseAttrDoubleReq "x" 0.0 attrs
          y <- parseAttrDoubleReq "y" 0.0 attrs
          w <- parseAttrDoubleReq "width" 0.0 attrs
          h <- parseAttrDoubleReq "height" 0.0 attrs
          Right doc {svgRects = svgRects doc ++ [SvgRect x y w h]}
        "line" -> do
          x1 <- parseAttrDoubleReq "x1" 0.0 attrs
          y1 <- parseAttrDoubleReq "y1" 0.0 attrs
          x2 <- parseAttrDoubleReq "x2" 0.0 attrs
          y2 <- parseAttrDoubleReq "y2" 0.0 attrs
          Right doc {svgLines = svgLines doc ++ [SvgLine x1 y1 x2 y2]}
        "polyline" ->
          case Map.lookup "points" attrs of
            Nothing -> Left "SVG <polyline> missing points attribute"
            Just pStr -> do
              pts <- parsePointsList pStr
              Right doc {svgPolylines = svgPolylines doc ++ [pts]}
        "polygon" ->
          case Map.lookup "points" attrs of
            Nothing -> Left "SVG <polygon> missing points attribute"
            Just pStr -> do
              pts <- parsePointsList pStr
              Right doc {svgPolygons = svgPolygons doc ++ [pts]}
        "path" ->
          case Map.lookup "d" attrs of
            Nothing -> Left "SVG <path> missing d attribute"
            Just dStr -> do
              p <- parsePathData dStr
              Right doc {svgPaths = svgPaths doc ++ [p]}
        _ -> Right doc
      foldTags doc' rest
