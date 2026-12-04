{-# LANGUAGE ForeignFunctionInterface #-}

module Janus.CBits.Hardware
  ( CPUHwInfo (..),
    queryHostCPUHwInfo,
  )
where

import Data.Int (Int32)
import Foreign.C.String (peekCString)
import Foreign.C.Types (CChar, CDouble (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peekByteOff)

data CPUHwInfo = CPUHwInfo
  { hwNumLogicalCPUs :: !Int,
    hwNumPhysicalCores :: !Int,
    hwL1dSizeBytes :: !Int,
    hwL1dLineBytes :: !Int,
    hwL2SizeBytes :: !Int,
    hwL2LineBytes :: !Int,
    hwL3SizeBytes :: !Int,
    hwL3LineBytes :: !Int,
    hwClockGHz :: !Double,
    hwModelName :: !String
  }
  deriving (Eq, Ord, Show)

foreign import ccall unsafe "janus_hw_query_cpu"
  c_janus_hw_query_cpu :: Ptr () -> IO ()

-- Layout of struct JanusCPUHwInfo (8 * int32_t = 32 bytes, double at 32, char[128] at 40 => 168 bytes)
queryHostCPUHwInfo :: IO CPUHwInfo
queryHostCPUHwInfo =
  allocaBytes 176 $ \p -> do
    c_janus_hw_query_cpu p
    nLog <- peekByteOff p 0 :: IO Int32
    nPhy <- peekByteOff p 4 :: IO Int32
    l1Sz <- peekByteOff p 8 :: IO Int32
    l1Ln <- peekByteOff p 12 :: IO Int32
    l2Sz <- peekByteOff p 16 :: IO Int32
    l2Ln <- peekByteOff p 20 :: IO Int32
    l3Sz <- peekByteOff p 24 :: IO Int32
    l3Ln <- peekByteOff p 28 :: IO Int32
    CDouble clk <- peekByteOff p 32 :: IO CDouble
    name <- peekCString (castPtr (p `plusPtr` 40) :: Ptr CChar)
    pure
      CPUHwInfo
        { hwNumLogicalCPUs = fromIntegral nLog,
          hwNumPhysicalCores = fromIntegral nPhy,
          hwL1dSizeBytes = fromIntegral l1Sz,
          hwL1dLineBytes = fromIntegral l1Ln,
          hwL2SizeBytes = fromIntegral l2Sz,
          hwL2LineBytes = fromIntegral l2Ln,
          hwL3SizeBytes = fromIntegral l3Sz,
          hwL3LineBytes = fromIntegral l3Ln,
          hwClockGHz = clk,
          hwModelName = name
        }
