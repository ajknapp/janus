module Janus.Examples.Common.Image
  ( writePNGGray,
    writePNGRGB,
    writePNGGray8,
    writePNGRGB8,
    encodePNGGray8,
    encodePNGRGB8,
    writePNGViridis,
    writePPM,
    writePPMTriples,
    viridisColor,
    viridisColorRGB8,
    clamp01,
    toByte01,
  )
where

import qualified Codec.Compression.Zlib as Zlib
import Data.Bits (complement, shiftR, xor, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Lazy as BL
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32, Word8)

-- | Clamp a 'Double' to @[0, 1]@, mapping @NaN@ to @0.0@.
clamp01 :: Double -> Double
clamp01 x
  | isNaN x = 0.0
  | x <= 0.0 = 0.0
  | x >= 1.0 = 1.0
  | otherwise = x

-- | Convert a scalar in @[0, 1]@ (clamped, @NaN@-safe) to an 8-bit pixel byte.
toByte01 :: Double -> Word8
toByte01 x = round (clamp01 x * 255.0)

-- | 9-stop Viridis colormap normalized to @[0, 1]@ RGB triples.
viridisStops :: VU.Vector (Double, Double, Double)
viridisStops =
  VU.fromList
    [ (68.0 / 255.0, 1.0 / 255.0, 84.0 / 255.0),
      (71.0 / 255.0, 44.0 / 255.0, 122.0 / 255.0),
      (59.0 / 255.0, 81.0 / 255.0, 139.0 / 255.0),
      (44.0 / 255.0, 113.0 / 255.0, 142.0 / 255.0),
      (33.0 / 255.0, 144.0 / 255.0, 141.0 / 255.0),
      (39.0 / 255.0, 173.0 / 255.0, 129.0 / 255.0),
      (92.0 / 255.0, 200.0 / 255.0, 99.0 / 255.0),
      (170.0 / 255.0, 220.0 / 255.0, 50.0 / 255.0),
      (253.0 / 255.0, 231.0 / 255.0, 37.0 / 255.0)
    ]

-- | Map a scalar value (clamped to @[0, 1]@) to normalized Viridis RGB in @[0, 1]^3@.
viridisColor :: Double -> (Double, Double, Double)
viridisColor raw =
  let t = clamp01 raw
      nStops = VU.length viridisStops
      scaled = t * fromIntegral (nStops - 1)
      idx0 = min (nStops - 2) (floor scaled)
      frac = scaled - fromIntegral idx0
      (r0, g0, b0) = viridisStops VU.! idx0
      (r1, g1, b1) = viridisStops VU.! (idx0 + 1)
      lerp a b = a + frac * (b - a)
   in (lerp r0 r1, lerp g0 g1, lerp b0 b1)

-- | Map a scalar value (clamped to @[0, 1]@) to 8-bit Viridis RGB.
viridisColorRGB8 :: Double -> (Word8, Word8, Word8)
viridisColorRGB8 t =
  let (r, g, b) = viridisColor t
   in (toByte01 r, toByte01 g, toByte01 b)

-- | IEEE 802.3 CRC-32 lookup table (polynomial @0xedb88320@).
crc32Table :: VU.Vector Word32
crc32Table = VU.generate 256 (step8 . fromIntegral)
  where
    step8 :: Word32 -> Word32
    step8 c0 = iterate stepBit c0 !! 8
    stepBit :: Word32 -> Word32
    stepBit c
      | (c .&. 1) /= 0 = (c `shiftR` 1) `xor` 0xedb88320
      | otherwise = c `shiftR` 1

-- | Compute IEEE 802.3 CRC-32 over a lazy 'BL.ByteString'.
crc32Lazy :: BL.ByteString -> Word32
crc32Lazy bs =
  complement (BL.foldl' step 0xffffffff bs)
  where
    step :: Word32 -> Word8 -> Word32
    step crc b =
      let idx = fromIntegral ((crc `xor` fromIntegral b) .&. 0xff)
       in (crc `shiftR` 8) `xor` (crc32Table VU.! idx)

-- | Build a single PNG chunk (length, 4-byte type tag, payload, CRC-32).
mkPNGChunk :: BS.ByteString -> BL.ByteString -> BSB.Builder
mkPNGChunk tag payload =
  let len = fromIntegral (BL.length payload) :: Word32
      crc = crc32Lazy (BL.fromStrict tag <> payload)
   in BSB.word32BE len
        <> BSB.byteString tag
        <> BSB.lazyByteString payload
        <> BSB.word32BE crc

pngSignature :: BS.ByteString
pngSignature = BS.pack [137, 80, 78, 71, 13, 10, 26, 10]

tagIHDR, tagIDAT, tagIEND :: BS.ByteString
tagIHDR = BS.pack [73, 72, 68, 82] -- "IHDR"
tagIDAT = BS.pack [73, 68, 65, 84] -- "IDAT"
tagIEND = BS.pack [73, 69, 78, 68] -- "IEND"

validateDims :: String -> Int -> Int -> Int -> Int -> Either String ()
validateDims fn w h channels actualLen
  | w <= 0 || h <= 0 =
      Left (fn ++ ": image dimensions must be positive, got " ++ show w ++ "x" ++ show h)
  | toInteger w > maxDim || toInteger h > maxDim =
      Left (fn ++ ": image dimensions exceed 32-bit limit (" ++ show w ++ "x" ++ show h ++ ")")
  | toInteger actualLen /= expected =
      Left
        ( fn
            ++ ": expected "
            ++ show expected
            ++ " elements for "
            ++ show w
            ++ "x"
            ++ show h
            ++ "x"
            ++ show channels
            ++ ", got "
            ++ show actualLen
        )
  | otherwise = Right ()
  where
    maxDim = toInteger (maxBound :: Word32)
    expected = toInteger w * toInteger h * toInteger channels

validateDimsIO :: String -> Int -> Int -> Int -> Int -> IO ()
validateDimsIO fn w h channels actualLen =
  case validateDims fn w h channels actualLen of
    Left msg -> ioError (userError msg)
    Right () -> pure ()

encodePNGInternal :: String -> Word8 -> Int -> Int -> Int -> VS.Vector Word8 -> BL.ByteString
encodePNGInternal fn colorType channels w h pix =
  case validateDims fn w h channels (VS.length pix) of
    Left msg -> error msg
    Right () ->
      let rowBytes = w * channels
          (fp, off, len) = VS.unsafeToForeignPtr pix
          rawBS = BSI.fromForeignPtr fp off len
          ihdrPayload =
            BSB.toLazyByteString
              ( BSB.word32BE (fromIntegral w)
                  <> BSB.word32BE (fromIntegral h)
                  <> BSB.word8 8
                  <> BSB.word8 colorType
                  <> BSB.word8 0
                  <> BSB.word8 0
                  <> BSB.word8 0
              )
          scanlines =
            BSB.toLazyByteString $
              foldMap
                ( \y ->
                    BSB.word8 0
                      <> BSB.byteString (BS.take rowBytes (BS.drop (y * rowBytes) rawBS))
                )
                [0 .. h - 1]
          idatPayload = Zlib.compress scanlines
       in BSB.toLazyByteString
            ( BSB.byteString pngSignature
                <> mkPNGChunk tagIHDR ihdrPayload
                <> mkPNGChunk tagIDAT idatPayload
                <> mkPNGChunk tagIEND BL.empty
            )

-- | Purely encode an 8-bit grayscale PNG from @[H, W]@ 'Word8' pixels.
encodePNGGray8 :: Int -> Int -> VS.Vector Word8 -> BL.ByteString
encodePNGGray8 = encodePNGInternal "encodePNGGray8" 0 1

-- | Purely encode an 8-bit RGB PNG from @[H, W, 3]@ row-major 'Word8' pixels.
encodePNGRGB8 :: Int -> Int -> VS.Vector Word8 -> BL.ByteString
encodePNGRGB8 = encodePNGInternal "encodePNGRGB8" 2 3

-- | Write an 8-bit grayscale PNG from @[H, W]@ 'Word8' pixels.
writePNGGray8 :: FilePath -> Int -> Int -> VS.Vector Word8 -> IO ()
writePNGGray8 path w h pix = do
  validateDimsIO "writePNGGray8" w h 1 (VS.length pix)
  BL.writeFile path (encodePNGGray8 w h pix)

-- | Write an 8-bit RGB PNG from @[H, W, 3]@ row-major 'Word8' pixels.
writePNGRGB8 :: FilePath -> Int -> Int -> VS.Vector Word8 -> IO ()
writePNGRGB8 path w h pix = do
  validateDimsIO "writePNGRGB8" w h 3 (VS.length pix)
  BL.writeFile path (encodePNGRGB8 w h pix)

-- | Write an 8-bit grayscale PNG from @[H, W]@ @[0, 1]@ 'Double' intensities (clamped).
writePNGGray :: FilePath -> Int -> Int -> VS.Vector Double -> IO ()
writePNGGray path w h vals = do
  validateDimsIO "writePNGGray" w h 1 (VS.length vals)
  let bytes = VS.map toByte01 vals
  BL.writeFile path (encodePNGGray8 w h bytes)

-- | Write an 8-bit RGB PNG from @[H, W, 3]@ row-major @[0, 1]@ 'Double' pixels (clamped).
writePNGRGB :: FilePath -> Int -> Int -> VS.Vector Double -> IO ()
writePNGRGB path w h vals = do
  validateDimsIO "writePNGRGB" w h 3 (VS.length vals)
  let bytes = VS.map toByte01 vals
  BL.writeFile path (encodePNGRGB8 w h bytes)

-- | Write an 8-bit Viridis-colormapped RGB PNG from @[H, W]@ @[0, 1]@ 'Double' values.
writePNGViridis :: FilePath -> Int -> Int -> VS.Vector Double -> IO ()
writePNGViridis path w h vals = do
  validateDimsIO "writePNGViridis" w h 1 (VS.length vals)
  let n = w * h
      rgbBytes =
        VS.create $ do
          mv <- VSM.unsafeNew (3 * n)
          let go i
                | i >= n = pure mv
                | otherwise = do
                    let (r, g, b) = viridisColorRGB8 (vals VS.! i)
                        base = 3 * i
                    VSM.unsafeWrite mv base r
                    VSM.unsafeWrite mv (base + 1) g
                    VSM.unsafeWrite mv (base + 2) b
                    go (i + 1)
          go 0
  BL.writeFile path (encodePNGRGB8 w h rgbBytes)

-- | Write a binary PPM (P6) image from @[H, W, 3]@ row-major 'Word8' pixels.
writePPM :: FilePath -> Int -> Int -> VS.Vector Word8 -> IO ()
writePPM path w h pix = do
  validateDimsIO "writePPM" w h 3 (VS.length pix)
  let (fp, off, len) = VS.unsafeToForeignPtr pix
      rawBS = BSI.fromForeignPtr fp off len
      headerStr = "P6\n" ++ show w ++ " " ++ show h ++ "\n255\n"
      headerBS = BSB.string7 headerStr
  BL.writeFile path (BSB.toLazyByteString (headerBS <> BSB.byteString rawBS))

-- | Write a binary PPM (P6) image from a list of @(R, G, B)@ 'Word8' triples.
writePPMTriples :: FilePath -> Int -> Int -> [(Word8, Word8, Word8)] -> IO ()
writePPMTriples path w h triples = do
  let expected = toInteger w * toInteger h
      maxDim = toInteger (maxBound :: Word32)
  if w <= 0 || h <= 0
    then ioError (userError ("writePPMTriples: dimensions must be positive, got " ++ show w ++ "x" ++ show h))
    else pure ()
  if toInteger w > maxDim || toInteger h > maxDim
    then ioError (userError ("writePPMTriples: image dimensions exceed 32-bit limit (" ++ show w ++ "x" ++ show h ++ ")"))
    else pure ()
  let flat = concatMap (\(r, g, b) -> [r, g, b]) triples
      vec = VS.fromList flat
  if toInteger (VS.length vec) /= 3 * expected
    then
      ioError
        ( userError
            ( "writePPMTriples: expected "
                ++ show expected
                ++ " RGB triples for "
                ++ show w
                ++ "x"
                ++ show h
                ++ ", got "
                ++ show (length triples)
            )
        )
    else writePPM path w h vec
