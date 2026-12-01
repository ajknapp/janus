{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Low-level safe Haskell FFI bindings to the HiGHS LP/MILP solver via
-- @cbits/janus_highs.c@.
module Janus.CBits.HiGHS
  ( HighsSense (..),
    HighsVarType (..),
    HighsSolveStatus (..),
    HighsOptions (..),
    defaultHighsOptions,
    HighsRawProblem (..),
    HighsRawSolution (..),
    highsVersion,
    solveHighsMip,
  )
where

import Data.Int (Int32)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CDouble (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peekByteOff)
import GHC.Generics (Generic)

data HighsSense
  = HighsMinimize
  | HighsMaximize
  deriving stock (Eq, Ord, Show, Generic)

data HighsVarType
  = HighsContinuous
  | HighsInteger
  deriving stock (Eq, Ord, Show, Generic)

data HighsSolveStatus
  = HighsOptimal
  | HighsTimeLimitFeasible
  | HighsInfeasible
  | HighsUnbounded
  | HighsTimeLimitNoSolution
  | HighsError !Int32
  deriving stock (Eq, Ord, Show, Generic)

data HighsOptions = HighsOptions
  { hoTimeLimitSec :: !Double,
    hoMipRelGap :: !Double,
    hoThreads :: !Int,
    hoQuiet :: !Bool
  }
  deriving stock (Eq, Ord, Show, Generic)

defaultHighsOptions :: HighsOptions
defaultHighsOptions =
  HighsOptions
    { hoTimeLimitSec = 0.5,
      hoMipRelGap = 1.0e-3,
      hoThreads = 1,
      hoQuiet = True
    }

data HighsRawProblem = HighsRawProblem
  { hrpNumCol :: !Int,
    hrpNumRow :: !Int,
    hrpSense :: !HighsSense,
    hrpOffset :: !Double,
    hrpColCost :: !(VS.Vector Double),
    hrpColLower :: !(VS.Vector Double),
    hrpColUpper :: !(VS.Vector Double),
    hrpRowLower :: !(VS.Vector Double),
    hrpRowUpper :: !(VS.Vector Double),
    hrpRowStart :: !(VS.Vector Int32),
    hrpColIndex :: !(VS.Vector Int32),
    hrpNzValue :: !(VS.Vector Double),
    hrpIntegrality :: !(VS.Vector Int32),
    hrpInitSolIndex :: !(VS.Vector Int32),
    hrpInitSolValue :: !(VS.Vector Double)
  }
  deriving stock (Eq, Show)

data HighsRawSolution = HighsRawSolution
  { hrsStatus :: !HighsSolveStatus,
    hrsModelStatus :: !Int32,
    hrsObjective :: !Double,
    hrsColValues :: !(VS.Vector Double)
  }
  deriving stock (Eq, Show)

foreign import ccall unsafe "janus_highs_version"
  c_janus_highs_version :: IO CString

foreign import ccall safe "janus_highs_solve_mip"
  c_janus_highs_solve_mip ::
    Int32 -> -- num_col
    Int32 -> -- num_row
    Int32 -> -- num_nz
    Int32 -> -- sense
    CDouble -> -- offset
    Ptr Double -> -- col_cost
    Ptr Double -> -- col_lower
    Ptr Double -> -- col_upper
    Ptr Double -> -- row_lower
    Ptr Double -> -- row_upper
    Ptr Int32 -> -- a_start
    Ptr Int32 -> -- a_index
    Ptr Double -> -- a_value
    Ptr Int32 -> -- integrality
    Int32 -> -- num_init_sol
    Ptr Int32 -> -- init_sol_idx
    Ptr Double -> -- init_sol_val
    CDouble -> -- time_limit_sec
    CDouble -> -- mip_rel_gap
    Int32 -> -- num_threads
    Int32 -> -- quiet
    Ptr Double -> -- out_col_value
    Ptr () -> -- out_result (struct janus_highs_result: int32, int32, double = 16 bytes)
    IO Int32

highsVersion :: IO String
highsVersion = c_janus_highs_version >>= peekCString

withOptVec :: (VS.Storable a) => VS.Vector a -> (Ptr a -> IO r) -> IO r
withOptVec v k
  | VS.null v = k nullPtr
  | otherwise = VS.unsafeWith v k

decodeStatus :: Int32 -> HighsSolveStatus
decodeStatus 0 = HighsOptimal
decodeStatus 1 = HighsTimeLimitFeasible
decodeStatus 2 = HighsInfeasible
decodeStatus 3 = HighsUnbounded
decodeStatus 4 = HighsTimeLimitNoSolution
decodeStatus code = HighsError code

solveHighsMip :: HighsOptions -> HighsRawProblem -> IO HighsRawSolution
solveHighsMip opts prob = do
  let nCol = hrpNumCol prob
      nRow = hrpNumRow prob
      nNz = VS.length (hrpNzValue prob)
      nInit = min (VS.length (hrpInitSolIndex prob)) (VS.length (hrpInitSolValue prob))
      senseCode :: Int32
      senseCode = case hrpSense prob of
        HighsMinimize -> 1
        HighsMaximize -> -1
  outMut <- VSM.replicate (max 1 nCol) (0.0 :: Double)
  withOptVec (hrpColCost prob) $ \pCost ->
    withOptVec (hrpColLower prob) $ \pColLo ->
      withOptVec (hrpColUpper prob) $ \pColHi ->
        withOptVec (hrpRowLower prob) $ \pRowLo ->
          withOptVec (hrpRowUpper prob) $ \pRowHi ->
            withOptVec (hrpRowStart prob) $ \pStart ->
              withOptVec (hrpColIndex prob) $ \pIdx ->
                withOptVec (hrpNzValue prob) $ \pVal ->
                  withOptVec (hrpIntegrality prob) $ \pInteg ->
                    withOptVec (hrpInitSolIndex prob) $ \pInitIdx ->
                      withOptVec (hrpInitSolValue prob) $ \pInitVal ->
                        VSM.unsafeWith outMut $ \pOut ->
                          allocaBytes 16 $ \pRes -> do
                            _ <-
                              c_janus_highs_solve_mip
                                (fromIntegral nCol)
                                (fromIntegral nRow)
                                (fromIntegral nNz)
                                senseCode
                                (CDouble (hrpOffset prob))
                                pCost
                                pColLo
                                pColHi
                                pRowLo
                                pRowHi
                                pStart
                                pIdx
                                pVal
                                pInteg
                                (fromIntegral nInit)
                                pInitIdx
                                pInitVal
                                (CDouble (hoTimeLimitSec opts))
                                (CDouble (hoMipRelGap opts))
                                (fromIntegral (hoThreads opts))
                                (if hoQuiet opts then 1 else 0)
                                pOut
                                pRes
                            stCode <- peekByteOff pRes 0 :: IO Int32
                            mStatus <- peekByteOff pRes 4 :: IO Int32
                            objVal <- peekByteOff pRes 8 :: IO Double
                            frozen <- VS.unsafeFreeze outMut
                            let vals = if nCol <= 0 then VS.empty else VS.take nCol frozen
                            pure
                              HighsRawSolution
                                { hrsStatus = decodeStatus stCode,
                                  hrsModelStatus = mStatus,
                                  hrsObjective = objVal,
                                  hrsColValues = vals
                                }
