module E2E.Parsers.PPM
  ( PpmImage(..)
  , decodePPM
  , encodeP6
  , encodeP3
  , ppmPixelRGB
  , ppmIntensityAt
  , ppmStats
  ) where

import Data.Bits (shiftL)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit)
import qualified Data.Vector.Storable as VS
import Data.Word (Word8)
import E2E.Parsers.PNG (ImageStats, computeImageStats)
import Text.Read (readMaybe)

data PpmImage = PpmImage
  { ppmFormat :: !String
  , ppmWidth :: !Int
  , ppmHeight :: !Int
  , ppmMaxVal :: !Int
  , ppmPixels :: !(VS.Vector Word8)
  } deriving (Eq, Show)

isPpmSpace :: Word8 -> Bool
isPpmSpace b = b == 32 || b == 9 || b == 10 || b == 13

skipWsAndComments :: BS.ByteString -> BS.ByteString
skipWsAndComments bs =
  case BS.uncons bs of
    Nothing -> BS.empty
    Just (b, rest)
      | isPpmSpace b -> skipWsAndComments rest
      | b == 35 -> skipWsAndComments (BS.drop 1 (BS.dropWhile (/= 10) rest))
      | otherwise -> bs

readHeaderToken :: BS.ByteString -> Either String (String, BS.ByteString)
readHeaderToken bs0 =
  let bs1 = skipWsAndComments bs0
   in if BS.null bs1
        then Left "PPM unexpected EOF in header"
        else
          let (tok, rest) = BS.break (\b -> isPpmSpace b || b == 35) bs1
           in Right (BC.unpack tok, rest)

parsePosInt :: String -> String -> Either String Int
parsePosInt label s =
  case readMaybe s of
    Just n | n > 0 -> Right n
    _ -> Left ("PPM invalid " ++ label ++ ": " ++ s)

scaleToWord8 :: Int -> Int -> Word8
scaleToWord8 maxVal v =
  if maxVal == 255
    then fromIntegral v
    else
      let scaled = round (fromIntegral v * 255.0 / fromIntegral maxVal :: Double) :: Int
       in fromIntegral (max 0 (min 255 scaled))

decodePPM :: BS.ByteString -> Either String PpmImage
decodePPM bs = do
  (magic, r1) <- readHeaderToken bs
  if magic /= "P6" && magic /= "P3"
    then Left ("Invalid PPM magic header: " ++ magic)
    else do
      (wStr, r2) <- readHeaderToken r1
      (hStr, r3) <- readHeaderToken r2
      (mStr, r4) <- readHeaderToken r3
      w <- parsePosInt "width" wStr
      h <- parsePosInt "height" hStr
      maxVal <- parsePosInt "maxVal" mStr
      if maxVal > 65535
        then Left ("PPM maxVal exceeds 65535: " ++ show maxVal)
        else
          if magic == "P6"
            then decodeP6 w h maxVal r4
            else decodeP3 w h maxVal r4

decodeP6 :: Int -> Int -> Int -> BS.ByteString -> Either String PpmImage
decodeP6 w h maxVal afterMax =
  case BS.uncons afterMax of
    Nothing -> Left "PPM P6 missing whitespace separator after maxVal"
    Just (sep, payload)
      | not (isPpmSpace sep) ->
          Left "PPM P6 expected single whitespace byte after maxVal"
      | otherwise ->
          let bps = if maxVal > 255 then 2 else 1
              expectedBytes = w * h * 3 * bps
           in if BS.length payload /= expectedBytes
                then
                  Left
                    ( "PPM P6 byte count mismatch: expected "
                        ++ show expectedBytes
                        ++ ", got "
                        ++ show (BS.length payload)
                    )
                else
                  let vec =
                        if bps == 1
                          then
                            if maxVal == 255
                              then VS.generate (w * h * 3) (BS.index payload)
                              else VS.generate (w * h * 3) (\i -> scaleToWord8 maxVal (fromIntegral (BS.index payload i)))
                          else
                            VS.generate (w * h * 3) $ \i ->
                              let hi = fromIntegral (BS.index payload (2 * i)) :: Int
                                  lo = fromIntegral (BS.index payload (2 * i + 1)) :: Int
                                  val = (hi `shiftL` 8) + lo
                               in scaleToWord8 maxVal val
                   in Right
                        PpmImage
                          { ppmFormat = "P6"
                          , ppmWidth = w
                          , ppmHeight = h
                          , ppmMaxVal = maxVal
                          , ppmPixels = vec
                          }

decodeP3 :: Int -> Int -> Int -> BS.ByteString -> Either String PpmImage
decodeP3 w h maxVal afterMax = do
  let needed = w * h * 3
  vals <- parseAsciiTokens needed afterMax []
  let vec = VS.fromList (map (scaleToWord8 maxVal) vals)
  Right
    PpmImage
      { ppmFormat = "P3"
      , ppmWidth = w
      , ppmHeight = h
      , ppmMaxVal = maxVal
      , ppmPixels = vec
      }
  where
    parseAsciiTokens 0 rest acc =
      let trailing = skipWsAndComments rest
       in if BS.null trailing
            then Right (reverse acc)
            else Left "PPM P3 trailing extra tokens after pixel data"
    parseAsciiTokens n rest acc = do
      (tok, next) <- readHeaderToken rest
      if null tok || not (all isDigit tok)
        then Left ("PPM P3 invalid integer token: " ++ tok)
        else case readMaybe tok of
          Just v | v >= 0 && v <= maxVal -> parseAsciiTokens (n - 1) next (v : acc)
          _ -> Left ("PPM P3 pixel value out of range [0.." ++ show maxVal ++ "]: " ++ tok)

encodeP6 :: Int -> Int -> VS.Vector Word8 -> BS.ByteString
encodeP6 w h pixels =
  let header = BC.pack ("P6\n" ++ show w ++ " " ++ show h ++ "\n255\n")
      body = BS.pack (VS.toList pixels)
   in header <> body

encodeP3 :: Int -> Int -> Int -> [Int] -> BS.ByteString
encodeP3 w h maxVal vals =
  let header = "P3\n" ++ show w ++ " " ++ show h ++ "\n" ++ show maxVal ++ "\n"
      body = unwords (map show vals) ++ "\n"
   in BC.pack (header ++ body)

ppmPixelRGB :: PpmImage -> Int -> Int -> (Word8, Word8, Word8)
ppmPixelRGB img x y =
  let base = (y * ppmWidth img + x) * 3
      px = ppmPixels img
   in (px VS.! base, px VS.! (base + 1), px VS.! (base + 2))

ppmIntensityAt :: PpmImage -> Int -> Int -> Double
ppmIntensityAt img x y =
  let (r, g, b) = ppmPixelRGB img x y
   in (0.2126 * fromIntegral r + 0.7152 * fromIntegral g + 0.0722 * fromIntegral b) / 255.0

ppmStats :: PpmImage -> ImageStats
ppmStats img = computeImageStats (ppmWidth img) (ppmHeight img) (ppmPixelRGB img)
