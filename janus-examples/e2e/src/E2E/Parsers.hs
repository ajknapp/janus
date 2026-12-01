module E2E.Parsers
  ( module E2E.Parsers.PNG
  , module E2E.Parsers.PPM
  , module E2E.Parsers.SVG
  , module E2E.Parsers.CSV
  , module E2E.Parsers.Numeric
  , ImageData(..)
  , decodeImageFileBytes
  , decodeAllImages
  , imgWidth
  , imgHeight
  , imgChannels
  , imgPixelRGB
  , imgIntensityAt
  , imgStats
  ) where

import qualified Data.ByteString as BS
import Data.Word (Word8)
import E2E.Parsers.CSV
import E2E.Parsers.Numeric
import E2E.Parsers.PNG
import E2E.Parsers.PPM
import E2E.Parsers.SVG
import E2E.Types (LoadedArtifacts(..), LoadedFile(..))

data ImageData
  = ImgPNG !PngImage
  | ImgPPM !PpmImage
  deriving (Eq, Show)

imgWidth :: ImageData -> Int
imgWidth (ImgPNG p) = pngWidth p
imgWidth (ImgPPM p) = ppmWidth p

imgHeight :: ImageData -> Int
imgHeight (ImgPNG p) = pngHeight p
imgHeight (ImgPPM p) = ppmHeight p

imgChannels :: ImageData -> Int
imgChannels (ImgPNG p) = pngChannels p
imgChannels (ImgPPM _) = 3

imgPixelRGB :: ImageData -> Int -> Int -> (Word8, Word8, Word8)
imgPixelRGB (ImgPNG p) = pngPixelRGB p
imgPixelRGB (ImgPPM p) = ppmPixelRGB p

imgIntensityAt :: ImageData -> Int -> Int -> Double
imgIntensityAt (ImgPNG p) = pngIntensityAt p
imgIntensityAt (ImgPPM p) = ppmIntensityAt p

imgStats :: ImageData -> ImageStats
imgStats (ImgPNG p) = pngStats p
imgStats (ImgPPM p) = ppmStats p

decodeImageFileBytes :: Bool -> BS.ByteString -> Either String ImageData
decodeImageFileBytes isPng bs =
  if isPng
    then ImgPNG <$> decodePNG bs
    else ImgPPM <$> decodePPM bs

decodeAllImages :: LoadedArtifacts -> Either String [(LoadedFile, ImageData)]
decodeAllImages arts = do
  pngPairs <- mapM (\lf -> (\im -> (lf, ImgPNG im)) <$> decodePNG (lfBytes lf)) (laPngs arts)
  ppmPairs <- mapM (\lf -> (\im -> (lf, ImgPPM im)) <$> decodePPM (lfBytes lf)) (laPpms arts)
  Right (pngPairs ++ ppmPairs)
