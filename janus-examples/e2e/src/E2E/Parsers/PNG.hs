{-# LANGUAGE BangPatterns #-}

module E2E.Parsers.PNG
  ( PngImage(..)
  , ImageStats(..)
  , decodePNG
  , encodePNG
  , encodePNGWithFilter
  , pngToPixelList
  , pngPixelRGB
  , pngIntensityAt
  , pngStats
  , computeImageStats
  , crc32
  ) where

import qualified Codec.Compression.Zlib as Z
import qualified Codec.Compression.Zlib.Internal as ZI
import Control.Monad (when)
import Control.Monad.ST (runST)
import Data.Bits (shiftL, shiftR, xor, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import qualified Data.Set as Set
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32, Word8)

data PngImage = PngImage
  { pngWidth :: !Int
  , pngHeight :: !Int
  , pngBitDepth :: !Int
  , pngColorType :: !Word8
  , pngChannels :: !Int
  , pngPixels :: !(VS.Vector Word8)
  } deriving (Eq, Show)

data ImageStats = ImageStats
  { stWidth :: !Int
  , stHeight :: !Int
  , stMeanRGB :: !(Double, Double, Double)
  , stVarRGB :: !(Double, Double, Double)
  , stMeanLuma :: !Double
  , stVarLuma :: !Double
  , stMinLuma :: !Double
  , stMaxLuma :: !Double
  , stUniqueColors :: !Int
  , stNonZeroFrac :: !Double
  , stChannelColorfulness :: !Double
  } deriving (Eq, Show)

pngSignature :: BS.ByteString
pngSignature = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]

crcTable :: VU.Vector Word32
crcTable = VU.generate 256 $ \n ->
  let step c =
        if (c .&. 1) /= 0
          then 0xEDB88320 `xor` (c `shiftR` 1)
          else c `shiftR` 1
   in iterate step (fromIntegral n) !! 8
{-# NOINLINE crcTable #-}

crc32 :: BS.ByteString -> Word32
crc32 bs =
  let finalCrc = BS.foldl' step 0xFFFFFFFF bs
   in finalCrc `xor` 0xFFFFFFFF
  where
    step :: Word32 -> Word8 -> Word32
    step !c !b =
      let idx = fromIntegral ((c `xor` fromIntegral b) .&. 0xFF)
       in (crcTable VU.! idx) `xor` (c `shiftR` 8)

readWord32BE :: BS.ByteString -> Int -> Word32
readWord32BE bs off =
  (fromIntegral (BS.index bs off) `shiftL` 24)
    + (fromIntegral (BS.index bs (off + 1)) `shiftL` 16)
    + (fromIntegral (BS.index bs (off + 2)) `shiftL` 8)
    + fromIntegral (BS.index bs (off + 3))

writeWord32BE :: Word32 -> BS.ByteString
writeWord32BE w =
  BS.pack
    [ fromIntegral ((w `shiftR` 24) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral (w .&. 0xFF)
    ]

data RawChunk = RawChunk
  { rcType :: !BS.ByteString
  , rcData :: !BS.ByteString
  }

parseChunks :: BS.ByteString -> Either String [RawChunk]
parseChunks = go
  where
    go bs
      | BS.null bs = Right []
      | BS.length bs < 12 = Left "PNG truncated chunk header"
      | otherwise =
          let len32 = readWord32BE bs 0
              len64 = fromIntegral len32 :: Int64
              remLen = fromIntegral (BS.length bs) :: Int64
           in if len32 > 0x7FFFFFFF || 12 + len64 > remLen
                then Left "PNG chunk length exceeds remaining bytes"
                else
                  let len = fromIntegral len32
                      ctype = BS.take 4 (BS.drop 4 bs)
                      cdata = BS.take len (BS.drop 8 bs)
                      expectedCrc = readWord32BE bs (8 + len)
                      actualCrc = crc32 (ctype <> cdata)
                      rest = BS.drop (12 + len) bs
                   in if actualCrc /= expectedCrc
                        then Left ("PNG CRC32 mismatch in chunk " ++ show ctype)
                        else
                          if ctype == BS.pack [73, 69, 78, 68] -- IEND
                            then
                              if len /= 0
                                then Left "PNG IEND chunk must have zero length"
                                else
                                  if BS.null rest
                                    then Right [RawChunk ctype cdata]
                                    else Left "PNG trailing bytes after IEND chunk"
                            else do
                              more <- go rest
                              Right (RawChunk ctype cdata : more)

channelsForColorType :: Word8 -> Either String Int
channelsForColorType 0 = Right 1
channelsForColorType 2 = Right 3
channelsForColorType 4 = Right 2
channelsForColorType 6 = Right 4
channelsForColorType ct = Left ("Unsupported PNG color type: " ++ show ct)

decompressZlibPure :: BS.ByteString -> Either String BS.ByteString
decompressZlibPure compressed =
  fmap (BL.toStrict . BL.fromChunks) $
    ZI.foldDecompressStreamWithInput
      (\chunk rest -> fmap (chunk :) rest)
      (\unconsumed ->
         if BL.null unconsumed
           then Right []
           else Left "zlib error: trailing unconsumed bytes after stream end")
      (\err -> Left ("zlib error: " ++ showErr err))
      (ZI.decompressST ZI.zlibFormat ZI.defaultDecompressParams)
      (BL.fromStrict compressed)
  where
    showErr ZI.TruncatedInput = "truncated input"
    showErr ZI.DictionaryRequired = "dictionary required"
    showErr ZI.DictionaryMismatch = "dictionary mismatch"
    showErr (ZI.DataFormatError msg) = "data format error: " ++ msg

paethPredictor :: Word8 -> Word8 -> Word8 -> Word8
paethPredictor a0 b0 c0 =
  let a = fromIntegral a0 :: Int
      b = fromIntegral b0 :: Int
      c = fromIntegral c0 :: Int
      p = a + b - c
      pa = abs (p - a)
      pb = abs (p - b)
      pc = abs (p - c)
   in if pa <= pb && pa <= pc
        then a0
        else if pb <= pc then b0 else c0

unfilterScanlines :: Int -> Int -> Int -> BS.ByteString -> Either String (VS.Vector Word8)
unfilterScanlines w h bpp raw =
  let stride = w * bpp
      expectedLen = h * (1 + stride)
   in if BS.length raw /= expectedLen
        then
          Left
            ( "PNG decompressed size mismatch: expected "
                ++ show expectedLen
                ++ " bytes, got "
                ++ show (BS.length raw)
            )
        else runST $ do
          out <- VSM.new (h * stride)
          let goRow !y
                | y >= h = Right <$> VS.unsafeFreeze out
                | otherwise = do
                    let rowStart = y * (1 + stride)
                        fByte = BS.index raw rowStart
                        outRow = y * stride
                        prevRow = (y - 1) * stride
                    case fByte of
                      0 -> do
                        let fill !i
                              | i >= stride = pure (Right ())
                              | otherwise = do
                                  VSM.write out (outRow + i) (BS.index raw (rowStart + 1 + i))
                                  fill (i + 1)
                        res <- fill 0
                        either (pure . Left) (\() -> goRow (y + 1)) res
                      1 -> do
                        let fill !i
                              | i >= stride = pure (Right ())
                              | otherwise = do
                                  a <- if i >= bpp then VSM.read out (outRow + i - bpp) else pure 0
                                  let x = BS.index raw (rowStart + 1 + i)
                                  VSM.write out (outRow + i) (x + a)
                                  fill (i + 1)
                        res <- fill 0
                        either (pure . Left) (\() -> goRow (y + 1)) res
                      2 -> do
                        let fill !i
                              | i >= stride = pure (Right ())
                              | otherwise = do
                                  b <- if y > 0 then VSM.read out (prevRow + i) else pure 0
                                  let x = BS.index raw (rowStart + 1 + i)
                                  VSM.write out (outRow + i) (x + b)
                                  fill (i + 1)
                        res <- fill 0
                        either (pure . Left) (\() -> goRow (y + 1)) res
                      3 -> do
                        let fill !i
                              | i >= stride = pure (Right ())
                              | otherwise = do
                                  a <- if i >= bpp then VSM.read out (outRow + i - bpp) else pure 0
                                  b <- if y > 0 then VSM.read out (prevRow + i) else pure 0
                                  let x = BS.index raw (rowStart + 1 + i)
                                      avg = fromIntegral ((fromIntegral a + fromIntegral b :: Int) `div` 2)
                                  VSM.write out (outRow + i) (x + avg)
                                  fill (i + 1)
                        res <- fill 0
                        either (pure . Left) (\() -> goRow (y + 1)) res
                      4 -> do
                        let fill !i
                              | i >= stride = pure (Right ())
                              | otherwise = do
                                  a <- if i >= bpp then VSM.read out (outRow + i - bpp) else pure 0
                                  b <- if y > 0 then VSM.read out (prevRow + i) else pure 0
                                  c <- if y > 0 && i >= bpp then VSM.read out (prevRow + i - bpp) else pure 0
                                  let x = BS.index raw (rowStart + 1 + i)
                                  VSM.write out (outRow + i) (x + paethPredictor a b c)
                                  fill (i + 1)
                        res <- fill 0
                        either (pure . Left) (\() -> goRow (y + 1)) res
                      _ -> pure (Left ("Invalid PNG filter byte: " ++ show fByte))
          goRow 0

decodePNG :: BS.ByteString -> Either String PngImage
decodePNG bs
  | BS.length bs < 8 = Left "PNG input shorter than 8-byte signature"
  | BS.take 8 bs /= pngSignature = Left "Invalid PNG signature"
  | otherwise = do
      chunks <- parseChunks (BS.drop 8 bs)
      case chunks of
        [] -> Left "PNG missing IHDR chunk"
        (ihdr : rest) -> do
          when (rcType ihdr /= BS.pack [73, 72, 68, 82]) $
            Left "PNG first chunk is not IHDR"
          let d = rcData ihdr
          when (BS.length d /= 13) $
            Left "PNG IHDR chunk must be 13 bytes"
          let w32 = readWord32BE d 0
              h32 = readWord32BE d 4
              bitDepth = BS.index d 8
              colorType = BS.index d 9
              compression = BS.index d 10
              filterM = BS.index d 11
              interlace = BS.index d 12
          when (w32 == 0 || h32 == 0) $
            Left "PNG dimensions must be positive"
          when (w32 > 65536 || h32 > 65536) $
            Left "PNG dimensions exceed maximum supported bound"
          when (bitDepth /= 8) $
            Left ("Unsupported PNG bit depth (expected 8): " ++ show bitDepth)
          ch <- channelsForColorType colorType
          when (compression /= 0) $
            Left ("Unsupported PNG compression method: " ++ show compression)
          when (filterM /= 0) $
            Left ("Unsupported PNG filter method: " ++ show filterM)
          when (interlace /= 0) $
            Left ("Unsupported PNG interlace method: " ++ show interlace)
          let w = fromIntegral w32 :: Int
              h = fromIntegral h32 :: Int
              totalBytes = fromIntegral w * fromIntegral h * fromIntegral ch :: Int64
          when (totalBytes > 256 * 1024 * 1024) $
            Left "PNG image buffer exceeds 256 MiB safety limit"
          let iendType = BS.pack [73, 69, 78, 68]
              idatType = BS.pack [73, 68, 65, 84]
          when (null rest || rcType (last rest) /= iendType) $
            Left "PNG missing IEND chunk"
          let idatBytes = BS.concat [rcData c | c <- rest, rcType c == idatType]
          when (BS.null idatBytes) $
            Left "PNG contains no IDAT data"
          decompressed <- decompressZlibPure idatBytes
          pixels <- unfilterScanlines w h ch decompressed
          Right
            PngImage
              { pngWidth = w
              , pngHeight = h
              , pngBitDepth = fromIntegral bitDepth
              , pngColorType = colorType
              , pngChannels = ch
              , pngPixels = pixels
              }

mkChunk :: BS.ByteString -> BS.ByteString -> BS.ByteString
mkChunk ctype cdata =
  let len = writeWord32BE (fromIntegral (BS.length cdata))
      crc = writeWord32BE (crc32 (ctype <> cdata))
   in len <> ctype <> cdata <> crc

encodePNG :: Int -> Int -> Word8 -> VS.Vector Word8 -> BS.ByteString
encodePNG = encodePNGWithFilter 0

encodePNGWithFilter :: Word8 -> Int -> Int -> Word8 -> VS.Vector Word8 -> BS.ByteString
encodePNGWithFilter ftype w h colorType pixels =
  let ch = case colorType of
        0 -> 1
        2 -> 3
        4 -> 2
        6 -> 4
        _ -> error ("encodePNGWithFilter: unsupported color type " ++ show colorType)
      stride = w * ch
      ihdrData =
        writeWord32BE (fromIntegral w)
          <> writeWord32BE (fromIntegral h)
          <> BS.pack [8, colorType, 0, 0, 0]
      filteredRows = BS.concat [encodeRow y | y <- [0 .. h - 1]]
      encodeRow y =
        let rowOff = y * stride
            prevOff = (y - 1) * stride
            pixAt idx = pixels VS.! idx
            getByte i =
              let x = pixAt (rowOff + i)
                  a = if i >= ch then pixAt (rowOff + i - ch) else 0
                  b = if y > 0 then pixAt (prevOff + i) else 0
                  c = if y > 0 && i >= ch then pixAt (prevOff + i - ch) else 0
               in case ftype of
                    0 -> x
                    1 -> x - a
                    2 -> x - b
                    3 -> x - fromIntegral ((fromIntegral a + fromIntegral b :: Int) `div` 2)
                    4 -> x - paethPredictor a b c
                    _ -> error ("encodePNGWithFilter: invalid filter type " ++ show ftype)
         in BS.cons ftype (BS.pack [getByte i | i <- [0 .. stride - 1]])
      compressed = BL.toStrict (Z.compress (BL.fromStrict filteredRows))
   in pngSignature
        <> mkChunk (BS.pack [73, 72, 68, 82]) ihdrData
        <> mkChunk (BS.pack [73, 68, 65, 84]) compressed
        <> mkChunk (BS.pack [73, 69, 78, 68]) BS.empty

pngToPixelList :: PngImage -> (Int, Int, Word8, [Word8])
pngToPixelList img =
  (pngWidth img, pngHeight img, pngColorType img, VS.toList (pngPixels img))

pngPixelRGB :: PngImage -> Int -> Int -> (Word8, Word8, Word8)
pngPixelRGB img x y =
  let w = pngWidth img
      ch = pngChannels img
      px = pngPixels img
      base = (y * w + x) * ch
   in case pngColorType img of
        0 ->
          let g = px VS.! base
           in (g, g, g)
        4 ->
          let g = px VS.! base
           in (g, g, g)
        2 -> (px VS.! base, px VS.! (base + 1), px VS.! (base + 2))
        6 -> (px VS.! base, px VS.! (base + 1), px VS.! (base + 2))
        _ -> (0, 0, 0)

pngIntensityAt :: PngImage -> Int -> Int -> Double
pngIntensityAt img x y =
  let (r, g, b) = pngPixelRGB img x y
   in (0.2126 * fromIntegral r + 0.7152 * fromIntegral g + 0.0722 * fromIntegral b) / 255.0

pngStats :: PngImage -> ImageStats
pngStats img = computeImageStats (pngWidth img) (pngHeight img) (pngPixelRGB img)

computeImageStats :: Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> ImageStats
computeImageStats w h pixelAt =
  let n = fromIntegral (max 1 (w * h)) :: Double
      coords = [(x, y) | y <- [0 .. h - 1], x <- [0 .. w - 1]]
      step (!sr, !sg, !sb, !sr2, !sg2, !sb2, !sl, !sl2, !minL, !maxL, !nz, !maxCol, !uniq) (x, y) =
        let (r8, g8, b8) = pixelAt x y
            r = fromIntegral r8 / 255.0
            g = fromIntegral g8 / 255.0
            b = fromIntegral b8 / 255.0
            l = 0.2126 * r + 0.7152 * g + 0.0722 * b
            colDiff = fromIntegral (max (abs (fromIntegral r8 - fromIntegral g8 :: Int)) (max (abs (fromIntegral g8 - fromIntegral b8 :: Int)) (abs (fromIntegral r8 - fromIntegral b8 :: Int)))) :: Double
            nzInc = if r8 > 0 || g8 > 0 || b8 > 0 then 1 else 0
            key = (fromIntegral r8 `shiftL` 16) + (fromIntegral g8 `shiftL` 8) + fromIntegral b8 :: Int
         in ( sr + r
            , sg + g
            , sb + b
            , sr2 + r * r
            , sg2 + g * g
            , sb2 + b * b
            , sl + l
            , sl2 + l * l
            , min minL l
            , max maxL l
            , nz + nzInc
            , max maxCol colDiff
            , Set.insert key uniq
            )
      (totR, totG, totB, totR2, totG2, totB2, totL, totL2, outMinL, outMaxL, outNz, outMaxCol, outUniq) =
        foldl' step (0, 0, 0, 0, 0, 0, 0, 0, 1.0, 0.0, 0 :: Int, 0.0, Set.empty) coords
      mr = totR / n
      mg = totG / n
      mb = totB / n
      ml = totL / n
      vr = max 0.0 (totR2 / n - mr * mr)
      vg = max 0.0 (totG2 / n - mg * mg)
      vb = max 0.0 (totB2 / n - mb * mb)
      vl = max 0.0 (totL2 / n - ml * ml)
   in ImageStats
        { stWidth = w
        , stHeight = h
        , stMeanRGB = (mr, mg, mb)
        , stVarRGB = (vr, vg, vb)
        , stMeanLuma = ml
        , stVarLuma = vl
        , stMinLuma = outMinL
        , stMaxLuma = outMaxL
        , stUniqueColors = Set.size outUniq
        , stNonZeroFrac = fromIntegral outNz / n
        , stChannelColorfulness = outMaxCol
        }
