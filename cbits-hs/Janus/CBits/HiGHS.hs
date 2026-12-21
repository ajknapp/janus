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
    solveHighsMipTopK,
  )
where

import Data.Int (Int32, Int64)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CDouble (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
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
  | HighsWorkLimitFeasible
  | HighsInfeasible
  | HighsUnbounded
  | HighsTimeLimitNoSolution
  | HighsWorkLimitNoSolution
  | HighsError !Int32
  deriving stock (Eq, Ord, Show, Generic)

data HighsOptions = HighsOptions
  { hoTimeLimitSec :: !Double,
    hoMipRelGap :: !Double,
    hoMaxMipNodes :: !(Maybe Int),
    hoMaxSimplexIters :: !(Maybe Int),
    hoThreads :: !Int,
    hoQuiet :: !Bool
  }
  deriving stock (Eq, Ord, Show, Generic)

defaultHighsOptions :: HighsOptions
defaultHighsOptions =
  HighsOptions
    { hoTimeLimitSec = 5.0,
      hoMipRelGap = 1.0e-3,
      hoMaxMipNodes = Just 2000,
      hoMaxSimplexIters = Just 100000,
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
    hrsMipGap :: !Double,
    hrsSolveTimeMs :: !Double,
    hrsMipNodes :: !Int64,
    hrsColValues :: !(VS.Vector Double)
  }
  deriving stock (Show)

-- | Mathematical solution equality (ignoring wall-clock 'hrsSolveTimeMs').
instance Eq HighsRawSolution where
  a == b =
    hrsStatus a == hrsStatus b
      && hrsModelStatus a == hrsModelStatus b
      && hrsObjective a == hrsObjective b
      && hrsColValues a == hrsColValues b

foreign import ccall unsafe "janus_highs_version"
  c_janus_highs_version :: IO CString

foreign import ccall safe "janus_highs_solve_mip"
  c_janus_highs_solve_mip ::
    Int32 -> Int32 -> Int32 -> Int32 -> CDouble ->
    Ptr Double -> Ptr Double -> Ptr Double -> Ptr Double -> Ptr Double ->
    Ptr Int32 -> Ptr Int32 -> Ptr Double -> Ptr Int32 ->
    Int32 -> Ptr Int32 -> Ptr Double ->
    CDouble -> CDouble -> Int32 -> Int32 -> Int32 -> Int32 ->
    Ptr Double -> Ptr () -> IO Int32

foreign import ccall safe "janus_highs_solve_mip_topk"
  c_janus_highs_solve_mip_topk ::
    Int32 -> Int32 -> Int32 -> Int32 -> CDouble ->
    Ptr Double -> Ptr Double -> Ptr Double -> Ptr Double -> Ptr Double ->
    Ptr Int32 -> Ptr Int32 -> Ptr Double -> Ptr Int32 ->
    Int32 -> Ptr Int32 -> Ptr Double ->
    Int32 -> Int32 -> Ptr Int32 ->
    CDouble -> CDouble -> Int32 -> Int32 -> Int32 -> Int32 ->
    Ptr Double -> Ptr () -> IO Int32

highsVersion :: IO String
highsVersion = c_janus_highs_version >>= peekCString

withOptVec :: (VS.Storable a) => VS.Vector a -> (Ptr a -> IO r) -> IO r
withOptVec v k
  | VS.null v = k nullPtr
  | otherwise = VS.unsafeWith v k

data HighsMarshaled = HighsMarshaled
  { hmNumCol :: !Int32,
    hmNumRow :: !Int32,
    hmNumNz :: !Int32,
    hmSense :: !Int32,
    hmOffset :: !CDouble,
    hmCost :: !(Ptr Double),
    hmColLo :: !(Ptr Double),
    hmColHi :: !(Ptr Double),
    hmRowLo :: !(Ptr Double),
    hmRowHi :: !(Ptr Double),
    hmRowStart :: !(Ptr Int32),
    hmColIdx :: !(Ptr Int32),
    hmNzVal :: !(Ptr Double),
    hmInteg :: !(Ptr Int32),
    hmNumInit :: !Int32,
    hmInitIdx :: !(Ptr Int32),
    hmInitVal :: !(Ptr Double)
  }

withHighsProblem :: HighsRawProblem -> (HighsMarshaled -> IO r) -> IO r
withHighsProblem prob k =
  let nNz = VS.length (hrpNzValue prob)
      nInit = min (VS.length (hrpInitSolIndex prob)) (VS.length (hrpInitSolValue prob))
      senseCode = case hrpSense prob of
        HighsMinimize -> 1 :: Int32
        HighsMaximize -> -1
   in withOptVec (hrpColCost prob) $ \pCost ->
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
                            k
                              HighsMarshaled
                                { hmNumCol = fromIntegral (hrpNumCol prob),
                                  hmNumRow = fromIntegral (hrpNumRow prob),
                                  hmNumNz = fromIntegral nNz,
                                  hmSense = senseCode,
                                  hmOffset = CDouble (hrpOffset prob),
                                  hmCost = pCost,
                                  hmColLo = pColLo,
                                  hmColHi = pColHi,
                                  hmRowLo = pRowLo,
                                  hmRowHi = pRowHi,
                                  hmRowStart = pStart,
                                  hmColIdx = pIdx,
                                  hmNzVal = pVal,
                                  hmInteg = pInteg,
                                  hmNumInit = fromIntegral nInit,
                                  hmInitIdx = pInitIdx,
                                  hmInitVal = pInitVal
                                }

decodeStatus :: Int32 -> HighsSolveStatus
decodeStatus 0 = HighsOptimal
decodeStatus 1 = HighsTimeLimitFeasible
decodeStatus 2 = HighsInfeasible
decodeStatus 3 = HighsUnbounded
decodeStatus 4 = HighsTimeLimitNoSolution
decodeStatus 5 = HighsWorkLimitFeasible
decodeStatus 6 = HighsWorkLimitNoSolution
decodeStatus code = HighsError code

highsResultSize :: Int
highsResultSize = 40

peekHighsResult :: Ptr () -> VS.Vector Double -> IO HighsRawSolution
peekHighsResult pRes vals = do
  stCode <- peekByteOff pRes 0 :: IO Int32
  mStatus <- peekByteOff pRes 4 :: IO Int32
  objVal <- peekByteOff pRes 8 :: IO Double
  mipGap <- peekByteOff pRes 16 :: IO Double
  solveMs <- peekByteOff pRes 24 :: IO Double
  mipNodes <- peekByteOff pRes 32 :: IO Int64
  pure
    HighsRawSolution
      { hrsStatus = decodeStatus stCode,
        hrsModelStatus = mStatus,
        hrsObjective = objVal,
        hrsMipGap = mipGap,
        hrsSolveTimeMs = solveMs,
        hrsMipNodes = mipNodes,
        hrsColValues = vals
      }

optNodes :: Maybe Int -> Int32
optNodes = maybe 0 (fromIntegral . max 1)

solveHighsMip :: HighsOptions -> HighsRawProblem -> IO HighsRawSolution
solveHighsMip opts prob = do
  let nCol = hrpNumCol prob
  outMut <- VSM.replicate (max 1 nCol) (0.0 :: Double)
  withHighsProblem prob $ \hm ->
    VSM.unsafeWith outMut $ \pOut ->
      allocaBytes highsResultSize $ \pRes -> do
        _ <-
          c_janus_highs_solve_mip
            (hmNumCol hm) (hmNumRow hm) (hmNumNz hm) (hmSense hm) (hmOffset hm)
            (hmCost hm) (hmColLo hm) (hmColHi hm) (hmRowLo hm) (hmRowHi hm)
            (hmRowStart hm) (hmColIdx hm) (hmNzVal hm) (hmInteg hm)
            (hmNumInit hm) (hmInitIdx hm) (hmInitVal hm)
            (CDouble (hoTimeLimitSec opts))
            (CDouble (hoMipRelGap opts))
            (optNodes (hoMaxMipNodes opts))
            (optNodes (hoMaxSimplexIters opts))
            (fromIntegral (hoThreads opts))
            (if hoQuiet opts then 1 else 0)
            pOut
            pRes
        frozen <- VS.unsafeFreeze outMut
        let vals = if nCol <= 0 then VS.empty else VS.take nCol frozen
        peekHighsResult pRes vals

-- | Incrementally solve for up to @maxK@ distinct solutions over binary
-- variables @cutVarIdx@ by adding binary no-good cuts via @Highs_addRow@ on
-- a single HiGHS model instance.
solveHighsMipTopK ::
  HighsOptions ->
  Int ->
  VS.Vector Int32 ->
  HighsRawProblem ->
  IO [HighsRawSolution]
solveHighsMipTopK opts maxKRaw cutVarIdx prob = do
  let maxK = max 1 maxKRaw
      nCol = hrpNumCol prob
  outMut <- VSM.replicate (max 1 (maxK * max 1 nCol)) (0.0 :: Double)
  withHighsProblem prob $ \hm ->
    withOptVec cutVarIdx $ \pCutIdx ->
      VSM.unsafeWith outMut $ \pOut ->
        allocaBytes (maxK * highsResultSize) $ \pResArr -> do
          nFound <-
            c_janus_highs_solve_mip_topk
              (hmNumCol hm) (hmNumRow hm) (hmNumNz hm) (hmSense hm) (hmOffset hm)
              (hmCost hm) (hmColLo hm) (hmColHi hm) (hmRowLo hm) (hmRowHi hm)
              (hmRowStart hm) (hmColIdx hm) (hmNzVal hm) (hmInteg hm)
              (hmNumInit hm) (hmInitIdx hm) (hmInitVal hm)
              (fromIntegral maxK) (fromIntegral (VS.length cutVarIdx)) pCutIdx
              (CDouble (hoTimeLimitSec opts))
              (CDouble (hoMipRelGap opts))
              (optNodes (hoMaxMipNodes opts))
              (optNodes (hoMaxSimplexIters opts))
              (fromIntegral (hoThreads opts))
              (if hoQuiet opts then 1 else 0)
              pOut
              pResArr
          frozen <- VS.unsafeFreeze outMut
          let cnt = max 0 (min maxK (fromIntegral nFound))
          sequence
            [ let vals = if nCol <= 0 then VS.empty else VS.slice (k * nCol) nCol frozen
               in peekHighsResult (plusPtr pResArr (k * highsResultSize)) vals
              | k <- [0 .. cnt - 1]
            ]
