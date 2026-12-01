module E2E.Parsers.CSV
  ( CsvTable(..)
  , parseCSV
  , parseCSVMinRows
  , csvCol
  , csvColByIdx
  , csvColRaw
  ) where

import Data.List (elemIndex)
import Data.Text (Text)
import qualified Data.Text as T
import E2E.Parsers.Numeric (parseDoubleToken)

data CsvTable = CsvTable
  { csvHeaders :: ![Text]
  , csvRows :: ![[Text]]
  , csvNumRows :: ![[Maybe Double]]
  } deriving (Eq, Show)

splitCsvLine :: String -> Either String [Text]
splitCsvLine = goStart
  where
    goStart s =
      let s' = dropWhile (\c -> c == ' ' || c == '\t') s
       in case s' of
            [] -> Right [T.empty]
            ('"' : rest) -> goQuoted rest []
            _ -> goUnquoted s []

    goUnquoted [] acc = Right [T.strip (T.pack (reverse acc))]
    goUnquoted (',' : rest) acc = do
      more <- goStart rest
      Right (T.strip (T.pack (reverse acc)) : more)
    goUnquoted ('"' : _) _ = Left "CSV unexpected quote inside unquoted field"
    goUnquoted (c : rest) acc = goUnquoted rest (c : acc)

    goQuoted [] _ = Left "CSV unclosed quoted field"
    goQuoted ('"' : '"' : rest) acc = goQuoted rest ('"' : acc)
    goQuoted ('"' : rest) acc =
      let rest' = dropWhile (\c -> c == ' ' || c == '\t') rest
       in case rest' of
            [] -> Right [T.pack (reverse acc)]
            (',' : more) -> do
              tailFields <- goStart more
              Right (T.pack (reverse acc) : tailFields)
            _ -> Left "CSV unexpected character after closing quote"
    goQuoted (c : rest) acc = goQuoted rest (c : acc)

parseCSV :: Text -> Either String CsvTable
parseCSV = parseCSVMinRows 1

parseCSVMinRows :: Int -> Text -> Either String CsvTable
parseCSVMinRows minDataRows raw =
  let rawLines = map (T.dropWhileEnd (== '\r')) (T.lines raw)
      nonEmpty = filter (not . T.null . T.strip) rawLines
   in case nonEmpty of
        [] -> Left "CSV is empty"
        (hdrLine : dataLines) -> do
          headers <- splitCsvLine (T.unpack hdrLine)
          if null headers || all T.null headers
            then Left "CSV header row is empty"
            else
              if length dataLines < minDataRows
                then
                  Left
                    ( "CSV requires at least "
                        ++ show minDataRows
                        ++ " data row(s), got "
                        ++ show (length dataLines)
                    )
                else do
                  let nCols = length headers
                  parsedRows <- mapM (parseDataRow nCols) (zip [2 ..] dataLines)
                  let numRows = map (map (parseDoubleToken . T.unpack . T.strip)) parsedRows
                  Right
                    CsvTable
                      { csvHeaders = headers
                      , csvRows = parsedRows
                      , csvNumRows = numRows
                      }
  where
    parseDataRow expectedCols (lineNo, ln) = do
      fields <- splitCsvLine (T.unpack ln)
      if length fields /= expectedCols
        then
          Left
            ( "CSV rectangularity error on line "
                ++ show (lineNo :: Int)
                ++ ": expected "
                ++ show expectedCols
                ++ " columns, got "
                ++ show (length fields)
            )
        else Right fields

csvColRaw :: Text -> CsvTable -> Either String [Text]
csvColRaw colName tbl =
  let needle = T.toLower (T.strip colName)
      normHdrs = map (T.toLower . T.strip) (csvHeaders tbl)
   in case elemIndex needle normHdrs of
        Nothing -> Left ("CSV column not found: " ++ T.unpack colName)
        Just idx -> Right [row !! idx | row <- csvRows tbl]

csvCol :: Text -> CsvTable -> Either String [Double]
csvCol colName tbl = do
  let needle = T.toLower (T.strip colName)
      normHdrs = map (T.toLower . T.strip) (csvHeaders tbl)
  case elemIndex needle normHdrs of
    Nothing -> Left ("CSV column not found: " ++ T.unpack colName)
    Just idx -> csvColByIdx idx tbl

csvColByIdx :: Int -> CsvTable -> Either String [Double]
csvColByIdx idx tbl
  | idx < 0 || idx >= length (csvHeaders tbl) =
      Left ("CSV column index out of bounds: " ++ show idx)
  | otherwise =
      traverse
        (\(rowIdx, mVal) ->
           case mVal of
             Just d -> Right d
             Nothing -> Left ("CSV non-numeric value in column " ++ show idx ++ " row " ++ show (rowIdx :: Int)))
        (zip [1 ..] [row !! idx | row <- csvNumRows tbl])
