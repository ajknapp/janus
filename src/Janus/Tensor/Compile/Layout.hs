{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Composable $N$-dimensional physical tensor memory layout algebra for
-- @Janus.Tensor@, covering both matrices and arbitrary rank-@d@ tensors:
--
-- * 'LayoutStrided': arbitrary axis permutation + per-axis alignment/bank padding
--   (row-major, column-major, NHWC, NCHW, SIMD-aligned rows).
-- * 'LayoutTiled': single-level $N$-D hyper-brick tiling with independent outer
--   and inner layouts.
-- * 'LayoutMorton': $N$-D Morton Z-order space-filling curve ('MortonCompact'
--   variable-bit-width and 'MortonPaddedPow2').
-- * 'LayoutHilbert': $N$-D Hilbert space-filling curve via Skilling's exact
--   branch-free Gray-code bijection for arbitrary rank @k >= 2@.
-- * 'LayoutDiagonal': $N$-D diagonal-major ('DiagDiff'), anti-diagonal /
--   wavefront ('DiagAntiSum'), and compact banded storage.
-- * 'LayoutPackedTriangular': $N$-D packed triangular & totally-symmetric
--   simplex storage using the exact combinatorial number system bijection
--   @C(D + k - 1, k)@ (@2x@ for 2D, @6x@ for 3D, @24x@ for 4D!).
-- * 'LayoutInterleaved': AoS, AoSoA (@NCHWc8@), and cyclic XOR bank-swizzled
--   interleaving.
-- * 'LayoutHierarchical': arbitrary @K@-level recursive composition matching
--   hardware memory hierarchies (e.g., Morton/Hilbert outer tiles -> L2 cache
--   blocks -> unit-stride SIMD/BLIS micro-panels!).
module Janus.Tensor.Compile.Layout
  ( -- * Layout Algebra Types
    MortonMode (..),
    HilbertMode (..),
    DiagKind (..),
    TriOrder (..),
    DiagMode (..),
    PadSpec (..),
    InterleaveStyle (..),
    LayoutLevelSpec (..),
    TensorLayout (..),

    -- * Smart Constructors
    rowMajorLayout,
    colMajorLayout,
    permutedLayout,
    paddedRowMajorLayout,
    bankPadded2DLayout,
    tiledLayout,
    mortonLayout,
    hilbertLayout,
    diagonalLayout,
    bandedDiagonalLayout,
    packedUpperTriLayout,
    packedLowerTriLayout,
    packedSymmetricLayout,
    aosoaLayout,
    bankSwizzleLayout,
    mortonOfTilesLayout,
    hilbertOfTilesLayout,

    -- * Physical Sizing & Metadata
    layoutPhysicalSize,
    layoutInnermostUnitAxis,
    layoutRequiresMasking,
    layoutIsRowMajor,
    layoutDigestTag,

    -- * Host Reference Encode / Decode (Exact Bijections & Masked Reads)
    LayoutAddr (..),
    evalLayoutAddr,
    evalLayoutOrd,
    evalLayoutDecode,

    -- * Embedded Janus Codegen (`ExpJanus e` & Linear-AST `CmdJanus m e`)
    LayoutAddrE (..),
    evalLayoutAddrE,
    evalLayoutAddrM,
    evalLayoutOrdE,
    evalLayoutDecodeE,
    decomposeFlatRowMajorE,
    decomposeFlatRowMajorM,

    -- * N-D Space-Filling Primitives (Host & Embedded)
    mortonEncodeHost,
    mortonDecodeHost,
    hilbertEncodeHost,
    hilbertDecodeHost,
    simplexEncodeHost,
    simplexDecodeHost,
    binomialInt,

    -- * User Layout Annotation Key & Candidate Generator for Phase-1 MILP
    layoutHintAttrKey,
    candidateLayoutsForShape,
    candidateLayoutsForShapeWithPrefs,
  )
where

import Control.Monad (forM_, when)
import Data.Bits (Bits (..))
import Data.Hashable (Hashable)
import Data.Int (Int64)
import Data.List (sort)
import qualified Data.Text as Text
import Data.Word (Word64)
import GHC.Generics (Generic)
import Janus.Backend.C.Hardware (HardwareProfile (..), CPUProfile (..), CacheLevel (..), GPUProfile (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (CmdJanus, ExpJanus, withJanusType)
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpIntegralCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..), max', min')
import Janus.Tensor.Types (PrimAttrKey, PrimAttrOf, primAttrKey)

--------------------------------------------------------------------------------
-- 1. Composable N-Dimensional Layout Algebra
--------------------------------------------------------------------------------

data MortonMode
  = -- | Variable bit-width interleaving: stops interleaving axes once their
    -- bits are exhausted, avoiding wasted power-of-2 padding on skewed shapes.
    MortonCompact
  | -- | Pads every curve axis to the next power-of-2 (classic Z-order).
    MortonPaddedPow2
  deriving stock (Eq, Ord, Show, Read, Generic)

instance Hashable MortonMode

data HilbertMode
  = -- | Skilling's exact N-D Gray-code Hilbert curve on @[0, 2^p)^k@.
    HilbertSkillingPow2
  | -- | Power-of-2 Hilbert over coarse blocks with compact inner indexing.
    HilbertCompactBlock
  deriving stock (Eq, Ord, Show, Read, Generic)

instance Hashable HilbertMode

data DiagKind
  = -- | Constant-offset diagonals: @(i_1 - i_0, ..., i_{k-1} - i_0)@ (2D: @j - i@).
    DiagDiff
  | -- | Constant-sum wavefront hyperplanes: @sum_r i_r = s@ (2D anti-diagonal @i + j@).
    DiagAntiSum
  deriving stock (Eq, Ord, Show, Read, Generic)

instance Hashable DiagKind

data TriOrder
  = -- | Ascending canonical simplex: @i_{a_0} <= i_{a_1} <= ... <= i_{a_{k-1}}@.
    TriUpper
  | -- | Descending canonical simplex: @i_{a_0} >= i_{a_1} >= ... >= i_{a_{k-1}}@.
    TriLower
  deriving stock (Eq, Ord, Show, Read, Generic)

instance Hashable TriOrder

data DiagMode
  = -- | Diagonal elements explicitly stored (inclusive @<=@ / @>=@).
    DiagStored
  | -- | Strict simplex (@<@ / @>@); off-simplex & diagonal read as @0@.
    DiagImplicitZero
  | -- | Strict simplex (@<@ / @>@); diagonal reads as @1@, strictly off-simplex as @0@.
    DiagImplicitUnit
  deriving stock (Eq, Ord, Show, Read, Generic)

instance Hashable DiagMode

data PadSpec
  = PadNone
  | -- | Round physical extent up to a multiple of @k@ elements (e.g. SIMD width / 128B sector).
    PadAlign !Int
  | -- | Add @+k@ extra padding elements (e.g. @+1@ GPU shared-memory bank padding).
    PadExtra !Int
  deriving stock (Eq, Ord, Show, Read, Generic)

instance Hashable PadSpec

data InterleaveStyle
  = -- | Move chosen axis innermost (Array-of-Structures).
    InterleaveAoS
  | -- | Strip-mine chosen axis by vector width @W@ and place inner @W@ innermost (AoSoA / @NCHWc8@).
    InterleaveAoSoA !Int
  | -- | Cyclic XOR bank swizzle @(stripeWidth, numBanks)@ eliminating bank/cache-set conflicts.
    InterleaveBankStripe !Int !Int
  deriving stock (Eq, Ord, Show, Read, Generic)

instance Hashable InterleaveStyle

data LayoutLevelSpec = LayoutLevelSpec
  { -- | Tile divisor per axis for this hierarchy level (empty = full remaining extents).
    llTileExtents :: ![(Int, Int)],
    -- | Layout applied to the coordinates at this hierarchy level.
    llLevelLayout :: !TensorLayout
  }
  deriving stock (Eq, Ord, Show, Read, Generic)

instance Hashable LayoutLevelSpec

data TensorLayout
  = LayoutStrided
      { lsAxisPerm :: ![Int],
        lsAxisPads :: ![PadSpec]
      }
  | LayoutTiled
      { ltTileDims :: ![(Int, Int)],
        ltOuterLayout :: !TensorLayout,
        ltInnerLayout :: !TensorLayout
      }
  | LayoutMorton
      { lmCurveAxes :: ![Int],
        lmBatchAxes :: ![Int],
        lmMode :: !MortonMode
      }
  | LayoutHilbert
      { lhCurveAxes :: ![Int],
        lhBatchAxes :: ![Int],
        lhMode :: !HilbertMode
      }
  | LayoutDiagonal
      { ldDiagAxes :: ![Int],
        ldBatchAxes :: ![Int],
        ldKind :: !DiagKind,
        ldBand :: !(Maybe (Int, Int))
      }
  | LayoutPackedTriangular
      { lptSymAxes :: ![Int],
        lptBatchAxes :: ![Int],
        lptOrder :: !TriOrder,
        lptDiagMode :: !DiagMode,
        lptSymmetric :: !Bool
      }
  | LayoutInterleaved
      { liAxis :: !Int,
        liStyle :: !InterleaveStyle,
        liBase :: !TensorLayout
      }
  | LayoutHierarchical
      { lhiLevels :: ![LayoutLevelSpec]
      }
  deriving stock (Eq, Ord, Show, Read, Generic)

instance Hashable TensorLayout

-- | Open-world 'PrimAttrOf' tag so users can attach layout hints via 'NAnnotate'.
type instance PrimAttrOf "tensor-layout" = TensorLayout

layoutHintAttrKey :: PrimAttrKey TensorLayout
layoutHintAttrKey = primAttrKey @"tensor-layout"

--------------------------------------------------------------------------------
-- 2. Smart Constructors
--------------------------------------------------------------------------------

rowMajorLayout :: Int -> TensorLayout
rowMajorLayout d = LayoutStrided [0 .. d - 1] (replicate d PadNone)

colMajorLayout :: Int -> TensorLayout
colMajorLayout d = LayoutStrided (reverse [0 .. d - 1]) (replicate d PadNone)

permutedLayout :: [Int] -> TensorLayout
permutedLayout perm = LayoutStrided perm (replicate (length perm) PadNone)

paddedRowMajorLayout :: Int -> Int -> TensorLayout
paddedRowMajorLayout d alignW
  | d <= 0 = LayoutStrided [] []
  | otherwise = LayoutStrided [0 .. d - 1] (replicate (d - 1) PadNone <> [PadAlign (max 1 alignW)])

bankPadded2DLayout :: TensorLayout
bankPadded2DLayout = LayoutStrided [0, 1] [PadNone, PadExtra 1]

tiledLayout :: Int -> [(Int, Int)] -> TensorLayout
tiledLayout d tiles =
  LayoutTiled tiles (rowMajorLayout d) (rowMajorLayout (length tiles))

mortonLayout :: [Int] -> [Int] -> MortonMode -> TensorLayout
mortonLayout = LayoutMorton

hilbertLayout :: [Int] -> [Int] -> HilbertMode -> TensorLayout
hilbertLayout = LayoutHilbert

diagonalLayout :: [Int] -> [Int] -> DiagKind -> TensorLayout
diagonalLayout dAxes bAxes kind = LayoutDiagonal dAxes bAxes kind Nothing

bandedDiagonalLayout :: [Int] -> [Int] -> Int -> Int -> TensorLayout
bandedDiagonalLayout dAxes bAxes lo hi = LayoutDiagonal dAxes bAxes DiagDiff (Just (lo, hi))

packedUpperTriLayout :: [Int] -> [Int] -> DiagMode -> TensorLayout
packedUpperTriLayout sAxes bAxes dm = LayoutPackedTriangular sAxes bAxes TriUpper dm False

packedLowerTriLayout :: [Int] -> [Int] -> DiagMode -> TensorLayout
packedLowerTriLayout sAxes bAxes dm = LayoutPackedTriangular sAxes bAxes TriLower dm False

packedSymmetricLayout :: [Int] -> [Int] -> TensorLayout
packedSymmetricLayout sAxes bAxes = LayoutPackedTriangular sAxes bAxes TriUpper DiagStored True

aosoaLayout :: Int -> Int -> Int -> TensorLayout
aosoaLayout d axis w = LayoutInterleaved axis (InterleaveAoSoA (max 1 w)) (rowMajorLayout d)

bankSwizzleLayout :: Int -> Int -> Int -> Int -> TensorLayout
bankSwizzleLayout d axis stripeW nBanks =
  LayoutInterleaved axis (InterleaveBankStripe (max 1 stripeW) (max 1 nBanks)) (rowMajorLayout d)

-- | Hybrid cache-oblivious + SIMD layout: outer tiles ordered along an N-D
-- Morton Z-curve, inner tiles laid out row-major for unit-stride vectorization!
mortonOfTilesLayout :: Int -> [(Int, Int)] -> TensorLayout
mortonOfTilesLayout d tiles =
  let tiledAxes = map fst tiles
      untiledAxes = [a | a <- [0 .. d - 1], a `notElem` tiledAxes]
   in LayoutHierarchical
        [ LayoutLevelSpec tiles (LayoutMorton tiledAxes untiledAxes MortonCompact),
          LayoutLevelSpec [] (rowMajorLayout (length tiles))
        ]

-- | Hybrid cache-oblivious + SIMD layout: outer tiles ordered along an N-D
-- Hilbert space-filling curve, inner tiles laid out row-major for vectorization!
hilbertOfTilesLayout :: Int -> [(Int, Int)] -> TensorLayout
hilbertOfTilesLayout d tiles =
  let tiledAxes = map fst tiles
      untiledAxes = [a | a <- [0 .. d - 1], a `notElem` tiledAxes]
   in LayoutHierarchical
        [ LayoutLevelSpec tiles (LayoutHilbert tiledAxes untiledAxes HilbertSkillingPow2),
          LayoutLevelSpec [] (rowMajorLayout (length tiles))
        ]

--------------------------------------------------------------------------------
-- 3. Combinatorial & Bit-Manipulation Math Helpers
--------------------------------------------------------------------------------

ceilLog2 :: Int -> Int
ceilLog2 n
  | n <= 1 = 0
  | otherwise = go 0 (n - 1)
  where
    go !b 0 = b
    go !b x = go (b + 1) (x `shiftR` 1)

applyPadSpec :: PadSpec -> Int -> Int
applyPadSpec PadNone n = n
applyPadSpec (PadAlign k) n
  | k <= 1 = n
  | otherwise = ((n + k - 1) `div` k) * k
applyPadSpec (PadExtra k) n = n + max 0 k

-- | Exact binomial coefficient @C(n, k)@ for @k >= 0@.
binomialInt :: Int -> Int -> Int
binomialInt n k
  | k < 0 || k > n = 0
  | k == 0 || k == n = 1
  | otherwise =
      let k' = min k (n - k)
       in foldl' (\acc i -> (acc * (n - k' + i)) `div` i) 1 [1 .. k']

-- | Embedded Janus exact binomial coefficient @C(x + offset, k)@ for compile-time
-- constant @k@ (uses @k@ multiplies and one constant division by @k!@).
binomialE :: forall e. (ExpJanus e) => e Int64 -> Int -> Int -> e Int64
binomialE x off k
  | k <= 0 = 1
  | k == 1 = x + fromIntegral off
  | otherwise =
      let num = foldl' (\acc j -> acc * (x + fromIntegral (off - j))) (x + fromIntegral off) [1 .. k - 1]
          factK = product [1 .. k]
       in num `quotient` fromIntegral factK

--------------------------------------------------------------------------------
-- 4. N-D Morton Z-Order Encode / Decode (Host & Embedded Janus)
--------------------------------------------------------------------------------

-- | Bit-position schedule for N-D Morton interleaving: returns list of
-- @(axisIdx, srcBit, dstBit)@ pairs so both encode and decode are O(totalBits)
-- compile-time unrolled shifts!
mortonBitSchedule :: [Int] -> MortonMode -> [(Int, Int, Int)]
mortonBitSchedule curveDims mode =
  let k = length curveDims
      widths = case mode of
        MortonCompact -> map ceilLog2 curveDims
        MortonPaddedPow2 ->
          let maxW = foldl' max 0 (map ceilLog2 curveDims)
           in replicate k maxW
      maxB = foldl' max 0 widths
      -- LSB-first round-robin across axes (axis k-1 gets bit 0 so last axis varies fastest)
      revAxes = reverse [0 .. k - 1]
      rawPairs =
        [ (ax, b)
          | b <- [0 .. maxB - 1],
            ax <- revAxes,
            b < (widths !! ax)
        ]
   in [(ax, srcB, dstB) | (dstB, (ax, srcB)) <- zip [0 ..] rawPairs]

mortonPhysicalSize :: [Int] -> MortonMode -> Int
mortonPhysicalSize curveDims mode =
  let sched = mortonBitSchedule curveDims mode
   in if null sched then 1 else 1 `shiftL` length sched

mortonEncodeHost :: [Int] -> MortonMode -> [Int] -> Int
mortonEncodeHost curveDims mode coords =
  foldl'
    ( \acc (ax, srcB, dstB) ->
        let c = coords !! ax
         in if testBit c srcB then acc .|. bit dstB else acc
    )
    0
    (mortonBitSchedule curveDims mode)

mortonDecodeHost :: [Int] -> MortonMode -> Int -> [Int]
mortonDecodeHost curveDims mode idx =
  let k = length curveDims
      sched = mortonBitSchedule curveDims mode
   in [ foldl'
          ( \acc (ax, srcB, dstB) ->
              if ax == a && testBit idx dstB then acc .|. bit srcB else acc
          )
          0
          sched
        | a <- [0 .. k - 1]
      ]

mortonEncodeE :: forall e. (ExpJanus e) => [Int] -> MortonMode -> [e Int64] -> e Int64
mortonEncodeE curveDims mode coords =
  let uCoords = map (toIntegral :: e Int64 -> e Word64) coords
      sched = mortonBitSchedule curveDims mode
      resU =
        foldl'
          ( \acc (ax, srcB, dstB) ->
              let bVal = ((uCoords !! ax) `rshift` fromIntegral srcB) `iand` 1
               in acc `ior` (bVal `lshift` fromIntegral dstB)
          )
          (0 :: e Word64)
          sched
   in toIntegral resU

mortonDecodeE :: forall e. (ExpJanus e) => [Int] -> MortonMode -> e Int64 -> [e Int64]
mortonDecodeE curveDims mode idx =
  let k = length curveDims
      uIdx = toIntegral idx :: e Word64
      sched = mortonBitSchedule curveDims mode
   in [ toIntegral $
          foldl'
            ( \acc (ax, srcB, dstB) ->
                if ax == a
                  then
                    let bVal = (uIdx `rshift` fromIntegral dstB) `iand` 1
                     in acc `ior` (bVal `lshift` fromIntegral srcB)
                  else acc
            )
            (0 :: e Word64)
            sched
        | a <- [0 .. k - 1]
      ]

--------------------------------------------------------------------------------
-- 5. N-D Skilling Gray-Code Hilbert Curve Encode / Decode (Host & Embedded)
--------------------------------------------------------------------------------

hilbertBitDepth :: [Int] -> Int
hilbertBitDepth curveDims = max 1 (foldl' max 0 (map ceilLog2 curveDims))

hilbertPhysicalSize :: [Int] -> Int
hilbertPhysicalSize curveDims
  | null curveDims = 1
  | otherwise =
      let p = hilbertBitDepth curveDims
          k = length curveDims
       in 1 `shiftL` (p * k)

-- | Exact N-D Skilling Gray-code Hilbert encoding (host reference):
-- maps @coords :: [Int]@ in @[0, 2^p)^k@ to a unique index in @[0, 2^(p*k))@
-- with strict unit-L1 distance between consecutive Hilbert indices!
hilbertEncodeHost :: [Int] -> [Int] -> Int
hilbertEncodeHost curveDims coords0
  | null curveDims = 0
  | [c0] <- coords0, length curveDims == 1 = c0
  | otherwise =
      let k = length curveDims
          p = hilbertBitDepth curveDims
          mMax = 1 `shiftL` (p - 1) :: Int
          -- Step 1: Inverse Undo (axes -> Gray-transposed X)
          stepQ xs q =
            let maskP = q - 1
                stepI curXs i =
                  let x0 = curXs !! 0
                      xi = curXs !! i
                   in if (xi .&. q) /= 0
                        then replaceAt 0 (x0 `xor` maskP) curXs
                        else
                          let t = (x0 `xor` xi) .&. maskP
                              xsA = replaceAt 0 (x0 `xor` t) curXs
                           in replaceAt i (xi `xor` t) xsA
             in foldl' stepI xs [0 .. k - 1]
          qsDown = takeWhile (>= 2) (iterate (`shiftR` 1) mMax)
          xs1 = foldl' stepQ coords0 qsDown
          -- Step 2: Gray encode
          xs2 = foldl' (\acc i -> replaceAt i ((acc !! i) `xor` (acc !! (i - 1))) acc) xs1 [1 .. k - 1]
          tFin =
            foldl'
              (\tAcc q -> if ((xs2 !! (k - 1)) .&. q) /= 0 then tAcc `xor` (q - 1) else tAcc)
              0
              qsDown
          xsTrans = map (`xor` tFin) xs2
          -- Step 3: Pack transposed bitplanes MSB-first into flat Hilbert index
          -- (bit b of axis 0 is above axis 1 ... axis k-1 at bitplane b)
          packBit acc (b, a) =
            let dstBit = b * k + (k - 1 - a)
             in if testBit (xsTrans !! a) b then acc .|. bit dstBit else acc
       in foldl' packBit 0 [(b, a) | b <- [0 .. p - 1], a <- [0 .. k - 1]]

-- | Exact N-D Skilling Gray-code Hilbert decoding (exact inverse of 'hilbertEncodeHost').
hilbertDecodeHost :: [Int] -> Int -> [Int]
hilbertDecodeHost curveDims hIdx
  | null curveDims = []
  | length curveDims == 1 = [hIdx]
  | otherwise =
      let k = length curveDims
          p = hilbertBitDepth curveDims
          mMax = 1 `shiftL` (p - 1) :: Int
          -- Step 1: Unpack bitplanes into transposed X
          xs0 =
            [ foldl'
                ( \acc b ->
                    let srcBit = b * k + (k - 1 - a)
                     in if testBit hIdx srcBit then acc .|. bit b else acc
                )
                0
                [0 .. p - 1]
              | a <- [0 .. k - 1]
            ]
          -- Step 2: Gray decode
          t0 = (xs0 !! (k - 1)) `shiftR` 1
          xs1 = foldl' (\acc i -> replaceAt i ((acc !! i) `xor` (acc !! (i - 1))) acc) xs0 (reverse [1 .. k - 1])
          xs2 = replaceAt 0 ((xs1 !! 0) `xor` t0) xs1
          -- Step 3: Undo excess work
          qsUp = takeWhile (<= mMax) (iterate (`shiftL` 1) 2)
          stepQ xs q =
            let maskP = q - 1
                stepI curXs i =
                  let x0 = curXs !! 0
                      xi = curXs !! i
                   in if (xi .&. q) /= 0
                        then replaceAt 0 (x0 `xor` maskP) curXs
                        else
                          let t = (x0 `xor` xi) .&. maskP
                              xsA = replaceAt 0 (x0 `xor` t) curXs
                           in replaceAt i (xi `xor` t) xsA
             in foldl' stepI xs (reverse [0 .. k - 1])
       in foldl' stepQ xs2 qsUp

-- | Branch-free embedded Janus N-D Skilling Hilbert encoder.
hilbertEncodeE :: forall e. (ExpJanus e) => [Int] -> [e Int64] -> e Int64
hilbertEncodeE curveDims coords0
  | null curveDims = 0
  | [c0] <- coords0, length curveDims == 1 = c0
  | otherwise =
      let k = length curveDims
          p = hilbertBitDepth curveDims
          mMax = 1 `shiftL` (p - 1) :: Int
          xsInit = map (toIntegral :: e Int64 -> e Word64) coords0
          qsDown = takeWhile (>= 2) (iterate (`shiftR` 1) mMax)
          stepQ xs q =
            let qE = fromIntegral q :: e Word64
                pE = fromIntegral (q - 1) :: e Word64
                stepI curXs i =
                  let x0 = curXs !! 0
                      xi = curXs !! i
                      cond = (xi `iand` qE) `ne` 0
                      t = (x0 `ieor` xi) `iand` pE
                      x0' = ifThenElse cond (x0 `ieor` pE) (x0 `ieor` t)
                      xi' = ifThenElse cond xi (xi `ieor` t)
                   in if i == 0
                        then replaceAt 0 x0' curXs
                        else replaceAt i xi' (replaceAt 0 x0' curXs)
             in foldl' stepI xs [0 .. k - 1]
          xs1 = foldl' stepQ xsInit qsDown
          xs2 = foldl' (\acc i -> replaceAt i ((acc !! i) `ieor` (acc !! (i - 1))) acc) xs1 [1 .. k - 1]
          tFin =
            foldl'
              ( \tAcc q ->
                  let qE = fromIntegral q :: e Word64
                      pE = fromIntegral (q - 1) :: e Word64
                   in ifThenElse (((xs2 !! (k - 1)) `iand` qE) `ne` 0) (tAcc `ieor` pE) tAcc
              )
              (0 :: e Word64)
              qsDown
          xsTrans = map (`ieor` tFin) xs2
          resU =
            foldl'
              ( \acc (b, a) ->
                  let dstBit = b * k + (k - 1 - a)
                      bVal = ((xsTrans !! a) `rshift` fromIntegral b) `iand` 1
                   in acc `ior` (bVal `lshift` fromIntegral dstBit)
              )
              (0 :: e Word64)
              [(b, a) | b <- [0 .. p - 1], a <- [0 .. k - 1]]
       in toIntegral resU

-- | Branch-free embedded Janus N-D Skilling Hilbert decoder.
hilbertDecodeE :: forall e. (ExpJanus e) => [Int] -> e Int64 -> [e Int64]
hilbertDecodeE curveDims hIdx
  | null curveDims = []
  | length curveDims == 1 = [hIdx]
  | otherwise =
      let k = length curveDims
          p = hilbertBitDepth curveDims
          mMax = 1 `shiftL` (p - 1) :: Int
          uIdx = toIntegral hIdx :: e Word64
          xs0 =
            [ foldl'
                ( \acc b ->
                    let srcBit = b * k + (k - 1 - a)
                        bVal = (uIdx `rshift` fromIntegral srcBit) `iand` 1
                     in acc `ior` (bVal `lshift` fromIntegral b)
                )
                (0 :: e Word64)
                [0 .. p - 1]
              | a <- [0 .. k - 1]
            ]
          t0 = (xs0 !! (k - 1)) `rshift` 1
          xs1 = foldl' (\acc i -> replaceAt i ((acc !! i) `ieor` (acc !! (i - 1))) acc) xs0 (reverse [1 .. k - 1])
          xs2 = replaceAt 0 ((xs1 !! 0) `ieor` t0) xs1
          qsUp = takeWhile (<= mMax) (iterate (`shiftL` 1) 2)
          stepQ xs q =
            let qE = fromIntegral q :: e Word64
                pE = fromIntegral (q - 1) :: e Word64
                stepI curXs i =
                  let x0 = curXs !! 0
                      xi = curXs !! i
                      cond = (xi `iand` qE) `ne` 0
                      t = (x0 `ieor` xi) `iand` pE
                      x0' = ifThenElse cond (x0 `ieor` pE) (x0 `ieor` t)
                      xi' = ifThenElse cond xi (xi `ieor` t)
                   in if i == 0
                        then replaceAt 0 x0' curXs
                        else replaceAt i xi' (replaceAt 0 x0' curXs)
             in foldl' stepI xs (reverse [0 .. k - 1])
          xsFin = foldl' stepQ xs2 qsUp
       in map toIntegral xsFin

replaceAt :: Int -> a -> [a] -> [a]
replaceAt idx val xs =
  case splitAt idx xs of
    (pre, _ : post) -> pre <> (val : post)
    _ -> xs

--------------------------------------------------------------------------------
-- 6. N-D Packed Triangular / Totally-Symmetric Simplex Bijection
--------------------------------------------------------------------------------

-- | Exact combinatorial number system encoding for non-decreasing @k@-tuple
-- @0 <= c_0 <= c_1 <= ... <= c_{k-1} < D@ into @[0, C(D + k - 1, k))@.
simplexEncodeHost :: [Int] -> Int
simplexEncodeHost sortedCs =
  sum [binomialInt (c + r) (r + 1) | (r, c) <- zip [0 ..] sortedCs]

-- | Exact inverse of 'simplexEncodeHost': recovers sorted @k@-tuple in
-- @[0, D)^k@ from flat simplex ordinal @ord@.
simplexDecodeHost :: Int -> Int -> Int -> [Int]
simplexDecodeHost k d ord0 = reverse (go k ord0)
  where
    go 0 _ = []
    go r remOrd =
      -- Find largest c in [0..d-1] with C(c + r - 1, r) <= remOrd
      let c = last [x | x <- [0 .. max 0 (d - 1)], binomialInt (x + r - 1) r <= remOrd]
       in c : go (r - 1) (remOrd - binomialInt (c + r - 1) r)

-- | Branchless sorting network for sorting a small list of Janus @e Int64@
-- coordinates into ascending order (used for symmetric packed-tensor reads!).
sortNetAscE :: (ExpJanus e) => [e Int64] -> [e Int64]
sortNetAscE xs = foldl' pass xs [0 .. length xs - 1]
  where
    pass cur _ = bubble cur
    bubble [] = []
    bubble [a] = [a]
    bubble (a : b : rest) =
      let lo = min' a b
          hi = max' a b
       in lo : bubble (hi : rest)

simplexEncodeE :: (ExpJanus e) => [e Int64] -> e Int64
simplexEncodeE sortedCs =
  foldl'
    (\acc (r, c) -> acc + binomialE c r (r + 1))
    0
    (zip [0 ..] sortedCs)

--------------------------------------------------------------------------------
-- 7. N-D Diagonal-Major & Wavefront Hyperplane Indexing
--------------------------------------------------------------------------------

-- | Number of elements on hyperplane @sum_{r=0}^{k-1} c_r = s@ inside box @dims@.
-- Uses compile-time inclusion-exclusion / DP over @dims@ (small exact table).
antiDiagHyperplaneCounts :: [Int] -> [Int]
antiDiagHyperplaneCounts [] = [1]
antiDiagHyperplaneCounts (d : ds) =
  let sub = antiDiagHyperplaneCounts ds
      maxS = (d - 1) + length sub - 1
   in [ sum [sub !! (s - c) | c <- [0 .. d - 1], s - c >= 0, s - c < length sub]
        | s <- [0 .. maxS]
      ]

-- | Exact bijection for N-D anti-diagonal wavefront layout (host):
-- orders tuples by @(sum coords, lex coords)@.
antiDiagEncodeHost :: [Int] -> [Int] -> Int
antiDiagEncodeHost dims coords =
  let s = sum coords
      counts = antiDiagHyperplaneCounts dims
      prefix = sum (take s counts)
      within = go dims s coords
   in prefix + within
  where
    go [] _ _ = 0
    go [_] _ _ = 0
    go (_ : ds) remS (c : cs) =
      let subCounts = antiDiagHyperplaneCounts ds
          before =
            sum
              [ subCounts !! (remS - c')
                | c' <- [0 .. c - 1],
                  remS - c' >= 0,
                  remS - c' < length subCounts
              ]
       in before + go ds (remS - c) cs
    go _ _ _ = 0

antiDiagDecodeHost :: [Int] -> Int -> [Int]
antiDiagDecodeHost dims idx =
  let counts = antiDiagHyperplaneCounts dims
      (s, remInSlice) = findSlice 0 idx counts
   in go dims s remInSlice
  where
    findSlice !s remI [] = (s, remI)
    findSlice !s remI (cnt : rest)
      | remI < cnt = (s, remI)
      | otherwise = findSlice (s + 1) (remI - cnt) rest
    go [] _ _ = []
    go [_] remS _ = [remS]
    go (d : ds) remS remI =
      let subCounts = antiDiagHyperplaneCounts ds
          pickC c accI
            | c >= d - 1 = (c, accI)
            | otherwise =
                let rem' = remS - c
                    cnt = if rem' >= 0 && rem' < length subCounts then subCounts !! rem' else 0
                 in if accI < cnt
                      then (c, accI)
                      else pickC (c + 1) (accI - cnt)
          (cChosen, nextRemI) = pickC 0 remI
       in cChosen : go ds (remS - cChosen) nextRemI

-- | Embedded Janus 2D closed-form anti-diagonal encoder (O(1) arithmetic!) and
-- general N-D compile-time table lookup for @k >= 3@.
antiDiagEncodeE :: forall e. (ExpJanus e) => [Int] -> [e Int64] -> e Int64
antiDiagEncodeE [m, n] [i, j] =
  let s = i + j
      mE = fromIntegral m :: e Int64
      nE = fromIntegral n :: e Int64
      minMN = fromIntegral (min m n) :: e Int64
      maxMN = fromIntegral (max m n) :: e Int64
      -- Number of elements with sum < s in [0..m-1] x [0..n-1]
      pref1 = (s * (s + 1)) `quotient` 2
      pref2 = (minMN * (minMN + 1)) `quotient` 2 + (s - minMN) * minMN
      remTail = (mE + nE - 1) - s
      pref3 = mE * nE - (remTail * (remTail + 1)) `quotient` 2
      prefix =
        ifThenElse
          (s `le` minMN)
          pref1
          (ifThenElse (s `le` maxMN) pref2 pref3)
      iMin = max' 0 (s - (nE - 1))
   in prefix + (i - iMin)
antiDiagEncodeE dims coords =
  -- General N-D: compile-time slice prefix lookup via nested select (exact for any rank)
  let total = product dims
      s = foldl' (+) 0 coords
      counts = antiDiagHyperplaneCounts dims
      prefixes = scanl (+) 0 counts
      prefE = lookupTableE prefixes s
      withinE = go dims s coords
   in min' (fromIntegral (max 0 (total - 1))) (prefE + withinE)
  where
    lookupTableE [] _ = 0
    lookupTableE [v] _ = fromIntegral v
    lookupTableE vs idxE =
      foldr
        (\(k, v) acc -> ifThenElse (idxE `eq` fromIntegral k) (fromIntegral v) acc)
        (fromIntegral (last vs))
        (zip [0 :: Int ..] vs)
    go [] _ _ = 0
    go [_] _ _ = 0
    go (d : ds) remS (c : cs) =
      let subCounts = antiDiagHyperplaneCounts ds
          -- Prefix sum over c' in [0..c-1] of subCounts[remS - c']
          before =
            foldl'
              ( \acc cVal ->
                  let cntE =
                        lookupTableE
                          (0 : subCounts)
                          (ifThenElse (remS `ge` fromIntegral cVal) (remS - fromIntegral cVal + 1) 0)
                   in acc + ifThenElse (fromIntegral cVal `lt` c) cntE 0
              )
              0
              [0 .. d - 1]
       in before + go ds (remS - c) cs
    go _ _ _ = 0

-- | N-D diagonal-difference ('DiagDiff') offset:
-- @(d_1, ..., d_{k-1}) = (i_1 - i_0, ..., i_{k-1} - i_0)@, with position @p = i_0@.
-- For unbanded 2D @M x N@, uses compact exact storage of size @M * N@.
-- For banded @[lo, hi]@, stores @(hi - lo + 1)^(k-1) * d0@ elements!
diagDiffPhysicalSize :: [Int] -> Maybe (Int, Int) -> Int
diagDiffPhysicalSize [] _ = 1
diagDiffPhysicalSize [d0] _ = d0
diagDiffPhysicalSize (d0 : ds) (Just (lo, hi)) =
  let bandW = max 1 (hi - lo + 1)
      nDiags = bandW ^ length ds
   in nDiags * d0
diagDiffPhysicalSize [m, n] Nothing = m * n
diagDiffPhysicalSize (d0 : ds) Nothing =
  -- Unbanded N-D (k >= 3): store shifted offsets d_r + (d0 - 1) in [0 .. d0 + d_r - 2]
  let nDiags = product [d0 + dr - 1 | dr <- ds]
   in nDiags * d0

diagDiff2DPrefix :: Int -> Int -> Int -> Int
diagDiff2DPrefix m n d
  | d <= -(m - 1) = 0
  | otherwise = sum [diagLen k | k <- [-(m - 1) .. d - 1]]
  where
    diagLen k =
      let iLo = max 0 (-k)
          iHi = min (m - 1) (n - 1 - k)
       in max 0 (iHi - iLo + 1)

--------------------------------------------------------------------------------
-- 8. Physical Storage Sizing & Metadata Queries
--------------------------------------------------------------------------------

layoutPhysicalSize :: [Int] -> TensorLayout -> Int
layoutPhysicalSize dims = \case
  LayoutStrided perm pads ->
    let permDims = [if a < length dims then dims !! a else 1 | a <- perm]
        paddedDims = zipWith applyPadSpec (pads <> repeat PadNone) permDims
     in product (if null paddedDims then [1] else paddedDims)
  LayoutTiled tiles outerL innerL ->
    let outerDims =
          [ case lookup a tiles of
              Just t | t > 0 -> (d + t - 1) `div` t
              _ -> d
            | (a, d) <- zip [0 ..] dims
          ]
        innerDims = [max 1 t | (_, t) <- tiles]
     in layoutPhysicalSize outerDims outerL * layoutPhysicalSize innerDims innerL
  LayoutMorton cAxes bAxes mode ->
    let cDims = [dims !! a | a <- cAxes]
        bDims = [dims !! a | a <- bAxes]
     in product bDims * mortonPhysicalSize cDims mode
  LayoutHilbert cAxes bAxes _ ->
    let cDims = [dims !! a | a <- cAxes]
        bDims = [dims !! a | a <- bAxes]
     in product bDims * hilbertPhysicalSize cDims
  LayoutDiagonal dAxes bAxes kind mBand ->
    let dDims = [dims !! a | a <- dAxes]
        bDims = [dims !! a | a <- bAxes]
        innerSz = case kind of
          DiagDiff -> diagDiffPhysicalSize dDims mBand
          DiagAntiSum -> product dDims
     in product bDims * innerSz
  LayoutPackedTriangular sAxes bAxes _ dMode _ ->
    let k = length sAxes
        d = if null sAxes then 1 else minimum [dims !! a | a <- sAxes]
        bDims = [dims !! a | a <- bAxes]
        simpSz = case dMode of
          DiagStored -> binomialInt (d + k - 1) k
          DiagImplicitZero -> binomialInt d k
          DiagImplicitUnit -> binomialInt d k
     in product bDims * max 1 simpSz
  LayoutInterleaved ax style baseL ->
    case style of
      InterleaveAoS ->
        layoutPhysicalSize dims baseL
      InterleaveAoSoA w ->
        let w' = max 1 w
            dAx = if ax < length dims then dims !! ax else 1
            outerDims = replaceAt ax ((dAx + w' - 1) `div` w') dims
         in layoutPhysicalSize outerDims baseL * w'
      InterleaveBankStripe _ _ ->
        layoutPhysicalSize dims baseL
  LayoutHierarchical [] -> product dims
  LayoutHierarchical [LayoutLevelSpec [] lay] -> layoutPhysicalSize dims lay
  LayoutHierarchical (LayoutLevelSpec tiles lay : rest) ->
    if null tiles
      then layoutPhysicalSize dims lay
      else
        let outerDims =
              [ case lookup a tiles of
                  Just t | t > 0 -> (d + t - 1) `div` t
                  _ -> d
                | (a, d) <- zip [0 ..] dims
              ]
            innerDims = [max 1 t | (_, t) <- tiles]
         in layoutPhysicalSize outerDims lay * layoutPhysicalSize innerDims (LayoutHierarchical rest)

-- | Which logical axis (if any) is contiguous unit-stride at the innermost level?
layoutInnermostUnitAxis :: Int -> TensorLayout -> Maybe Int
layoutInnermostUnitAxis d = \case
  LayoutStrided perm _ -> if null perm then Nothing else Just (last perm)
  LayoutTiled tiles _ innerL ->
    case layoutInnermostUnitAxis (length tiles) innerL of
      Just pos | pos < length tiles -> Just (fst (tiles !! pos))
      _ -> Nothing
  LayoutInterleaved ax InterleaveAoS _ -> Just ax
  LayoutInterleaved ax (InterleaveAoSoA _) _ -> Just ax
  LayoutInterleaved _ (InterleaveBankStripe _ _) baseL -> layoutInnermostUnitAxis d baseL
  LayoutHierarchical lvls ->
    case reverse lvls of
      (LayoutLevelSpec [] innerL : LayoutLevelSpec prevTiles _ : _) ->
        case layoutInnermostUnitAxis (length prevTiles) innerL of
          Just pos | pos < length prevTiles -> Just (fst (prevTiles !! pos))
          _ -> Nothing
      (LayoutLevelSpec _ innerL : _) -> layoutInnermostUnitAxis d innerL
      [] -> Nothing
  _ -> Nothing

-- | Does reading this layout require an in-bounds / diagonal mask check
-- (banded diagonal or non-symmetric packed triangular)?
layoutRequiresMasking :: TensorLayout -> Bool
layoutRequiresMasking = \case
  LayoutDiagonal _ _ _ (Just _) -> True
  LayoutPackedTriangular _ _ _ dMode isSym -> not isSym || dMode /= DiagStored
  LayoutTiled _ o i -> layoutRequiresMasking o || layoutRequiresMasking i
  LayoutInterleaved _ _ b -> layoutRequiresMasking b
  LayoutHierarchical lvls -> any (layoutRequiresMasking . llLevelLayout) lvls
  _ -> False

layoutIsRowMajor :: Int -> TensorLayout -> Bool
layoutIsRowMajor d (LayoutStrided perm pads) =
  perm == [0 .. d - 1] && all (== PadNone) (take d pads)
layoutIsRowMajor _ _ = False

layoutDigestTag :: TensorLayout -> Text.Text
layoutDigestTag = Text.pack . show

--------------------------------------------------------------------------------
-- 9. Host Reference Address Evaluation & Exact Inverse Decoding
--------------------------------------------------------------------------------

-- | Result of mapping logical coordinates to a physical buffer slot.
data LayoutAddr
  = -- | Read/write physical offset @off@.
    AddrSlot !Int
  | -- | Implicit zero (outside triangular simplex or outside band).
    AddrImplicitZero
  | -- | Implicit unit (on diagonal of 'DiagImplicitUnit' triangular tensor).
    AddrImplicitUnit
  deriving stock (Eq, Ord, Show)

evalLayoutAddr :: [Int] -> TensorLayout -> [Int] -> LayoutAddr
evalLayoutAddr dims lay coords = case lay of
  LayoutStrided perm pads ->
    let permDims = [dims !! a | a <- perm]
        paddedDims = zipWith applyPadSpec (pads <> repeat PadNone) permDims
        permCoords = [coords !! a | a <- perm]
     in AddrSlot (rowMajorIndex paddedDims permCoords)
  LayoutTiled tiles outerL innerL ->
    let outerDims =
          [ case lookup a tiles of
              Just t | t > 0 -> (d + t - 1) `div` t
              _ -> d
            | (a, d) <- zip [0 ..] dims
          ]
        outerCoords =
          [ case lookup a tiles of
              Just t | t > 0 -> c `div` t
              _ -> c
            | (a, c) <- zip [0 ..] coords
          ]
        innerDims = [max 1 t | (_, t) <- tiles]
        innerCoords = [coords !! a `mod` max 1 t | (a, t) <- tiles]
        innerSz = layoutPhysicalSize innerDims innerL
     in case (evalLayoutAddr outerDims outerL outerCoords, evalLayoutAddr innerDims innerL innerCoords) of
          (AddrSlot o, AddrSlot i) -> AddrSlot (o * innerSz + i)
          (AddrImplicitZero, _) -> AddrImplicitZero
          (_, AddrImplicitZero) -> AddrImplicitZero
          _ -> AddrImplicitUnit
  LayoutMorton cAxes bAxes mode ->
    let bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cCoords = [coords !! a | a <- cAxes]
        cSz = mortonPhysicalSize cDims mode
     in AddrSlot (rowMajorIndex bDims bCoords * cSz + mortonEncodeHost cDims mode cCoords)
  LayoutHilbert cAxes bAxes _ ->
    let bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cCoords = [coords !! a | a <- cAxes]
        cSz = hilbertPhysicalSize cDims
     in AddrSlot (rowMajorIndex bDims bCoords * cSz + hilbertEncodeHost cDims cCoords)
  LayoutDiagonal dAxes bAxes kind mBand ->
    let bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        dDims = [dims !! a | a <- dAxes]
        dCoords = [coords !! a | a <- dAxes]
        bOrd = rowMajorIndex bDims bCoords
     in case kind of
          DiagAntiSum ->
            let innerSz = product dDims
             in AddrSlot (bOrd * innerSz + antiDiagEncodeHost dDims dCoords)
          DiagDiff ->
            let innerSz = diagDiffPhysicalSize dDims mBand
             in case (dDims, dCoords, mBand) of
                  ([m, n], [i, j], Nothing) ->
                    let d = j - i
                        pref = diagDiff2DPrefix m n d
                        pos = i - max 0 (-d)
                     in AddrSlot (bOrd * innerSz + pref + pos)
                  (d0 : ds, c0 : cs, Just (lo, hi)) ->
                    let diffs = map (\c -> c - c0) cs
                        inBand = all (\df -> df >= lo && df <= hi) diffs
                        bandW = max 1 (hi - lo + 1)
                        shifted = map (\df -> df - lo) diffs
                        diagId = rowMajorIndex (replicate (length ds) bandW) shifted
                     in if inBand
                          then AddrSlot (bOrd * innerSz + diagId * d0 + c0)
                          else AddrImplicitZero
                  (d0 : ds, c0 : cs, Nothing) ->
                    let shiftedDims = [d0 + dr - 1 | dr <- ds]
                        shifted = [c - c0 + (d0 - 1) | c <- cs]
                        diagId = rowMajorIndex shiftedDims shifted
                     in AddrSlot (bOrd * innerSz + diagId * d0 + c0)
                  _ -> AddrSlot (bOrd * innerSz)
  LayoutPackedTriangular sAxes bAxes triOrd dMode isSym ->
    let k = length sAxes
        d = if null sAxes then 1 else minimum [dims !! a | a <- sAxes]
        bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        sCoords = [coords !! a | a <- sAxes]
        bOrd = rowMajorIndex bDims bCoords
        simpSz = case dMode of
          DiagStored -> binomialInt (d + k - 1) k
          _ -> max 1 (binomialInt d k)
        allEqual = case sCoords of
          [] -> True
          (c0 : rest) -> all (== c0) rest
        isAsc xs = and (zipWith (<=) xs (drop 1 xs))
        isStrictAsc xs = and (zipWith (<) xs (drop 1 xs))
        canon0 = case triOrd of
          TriUpper -> sCoords
          TriLower -> reverse sCoords
        sortedC = sort sCoords
     in case dMode of
          DiagStored ->
            if isSym
              then AddrSlot (bOrd * simpSz + simplexEncodeHost sortedC)
              else
                if isAsc canon0
                  then AddrSlot (bOrd * simpSz + simplexEncodeHost canon0)
                  else AddrImplicitZero
          DiagImplicitZero ->
            if isSym
              then
                if isStrictAsc sortedC
                  then AddrSlot (bOrd * simpSz + simplexEncodeHost (zipWith (-) sortedC [0 ..]))
                  else AddrImplicitZero
              else
                if isStrictAsc canon0
                  then AddrSlot (bOrd * simpSz + simplexEncodeHost (zipWith (-) canon0 [0 ..]))
                  else AddrImplicitZero
          DiagImplicitUnit ->
            if allEqual
              then AddrImplicitUnit
              else
                if isSym
                  then
                    if isStrictAsc sortedC
                      then AddrSlot (bOrd * simpSz + simplexEncodeHost (zipWith (-) sortedC [0 ..]))
                      else AddrImplicitZero
                  else
                    if isStrictAsc canon0
                      then AddrSlot (bOrd * simpSz + simplexEncodeHost (zipWith (-) canon0 [0 ..]))
                      else AddrImplicitZero
  LayoutInterleaved ax style baseL ->
    case style of
      InterleaveAoS ->
        let otherAxes = [a | a <- [0 .. length dims - 1], a /= ax]
            perm = otherAxes <> [ax]
         in evalLayoutAddr dims (LayoutStrided perm (replicate (length dims) PadNone)) coords
      InterleaveAoSoA w ->
        let w' = max 1 w
            dAx = dims !! ax
            outerDims = replaceAt ax ((dAx + w' - 1) `div` w') dims
            outerCoords = replaceAt ax ((coords !! ax) `div` w') coords
            lane = (coords !! ax) `mod` w'
         in case evalLayoutAddr outerDims baseL outerCoords of
              AddrSlot o -> AddrSlot (o * w' + lane)
              other -> other
      InterleaveBankStripe stripeW nBanks ->
        let sw = max 1 stripeW
            nb = max 1 nBanks
            -- XOR-swizzle the bank-stripe bits of axis @ax@ using the preceding axis (if any)
            rowAx = if ax > 0 then ax - 1 else if length dims > 1 then 1 else 0
            rowVal = if rowAx < length coords then coords !! rowAx else 0
            cVal = coords !! ax
            blk = cVal `div` sw
            inBlk = cVal `mod` sw
            dAx = dims !! ax
            nBlks = dAx `div` sw
            swizzledC =
              if nb > 1 && nBlks >= nb && (nb .&. (nb - 1)) == 0 && blk < (nBlks `div` nb) * nb
                then ((blk `xor` (rowVal .&. (nb - 1))) * sw) + inBlk
                else cVal
         in evalLayoutAddr dims baseL (replaceAt ax swizzledC coords)
  LayoutHierarchical [] -> AddrSlot (rowMajorIndex dims coords)
  LayoutHierarchical [LayoutLevelSpec [] subLay] -> evalLayoutAddr dims subLay coords
  LayoutHierarchical (LayoutLevelSpec tiles subLay : rest) ->
    if null tiles
      then evalLayoutAddr dims subLay coords
      else evalLayoutAddr dims (LayoutTiled tiles subLay (LayoutHierarchical rest)) coords

evalLayoutOrd :: [Int] -> TensorLayout -> [Int] -> Int
evalLayoutOrd dims lay coords =
  case evalLayoutAddr dims lay coords of
    AddrSlot o -> o
    _ -> 0

-- | Exact host inverse decoder mapping a physical buffer ordinal back to
-- logical coordinates (for all bijective layouts and canonical simplex slots).
evalLayoutDecode :: [Int] -> TensorLayout -> Int -> [Int]
evalLayoutDecode dims lay idx = case lay of
  LayoutStrided perm pads ->
    let permDims = [dims !! a | a <- perm]
        paddedDims = zipWith applyPadSpec (pads <> repeat PadNone) permDims
        permCoords = decodeRowMajor paddedDims idx
        invMap = zip perm permCoords
     in [maybe 0 id (lookup a invMap) | a <- [0 .. length dims - 1]]
  LayoutTiled tiles outerL innerL ->
    let outerDims =
          [ case lookup a tiles of
              Just t | t > 0 -> (d + t - 1) `div` t
              _ -> d
            | (a, d) <- zip [0 ..] dims
          ]
        innerDims = [max 1 t | (_, t) <- tiles]
        innerSz = layoutPhysicalSize innerDims innerL
        outerIdx = idx `div` innerSz
        innerIdx = idx `mod` innerSz
        outerCoords = evalLayoutDecode outerDims outerL outerIdx
        innerCoords = evalLayoutDecode innerDims innerL innerIdx
        innerMap = zip (map fst tiles) innerCoords
     in [ case lookup a tiles of
            Just t | t > 0 -> (outerCoords !! a) * t + maybe 0 id (lookup a innerMap)
            _ -> outerCoords !! a
          | a <- [0 .. length dims - 1]
        ]
  LayoutMorton cAxes bAxes mode ->
    let bDims = [dims !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cSz = mortonPhysicalSize cDims mode
        bCoords = decodeRowMajor bDims (idx `div` cSz)
        cCoords = mortonDecodeHost cDims mode (idx `mod` cSz)
        coordMap = zip bAxes bCoords <> zip cAxes cCoords
     in [maybe 0 id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutHilbert cAxes bAxes _ ->
    let bDims = [dims !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cSz = hilbertPhysicalSize cDims
        bCoords = decodeRowMajor bDims (idx `div` cSz)
        cCoords = hilbertDecodeHost cDims (idx `mod` cSz)
        coordMap = zip bAxes bCoords <> zip cAxes cCoords
     in [maybe 0 id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutDiagonal dAxes bAxes kind mBand ->
    let bDims = [dims !! a | a <- bAxes]
        dDims = [dims !! a | a <- dAxes]
        innerSz = case kind of
          DiagDiff -> diagDiffPhysicalSize dDims mBand
          DiagAntiSum -> product dDims
        bCoords = decodeRowMajor bDims (idx `div` innerSz)
        remI = idx `mod` innerSz
        dCoords = case kind of
          DiagAntiSum -> antiDiagDecodeHost dDims remI
          DiagDiff -> case (dDims, mBand) of
            ([m, n], Nothing) -> decodeDiagDiff2D m n remI
            (d0 : ds, Just (lo, hi)) ->
              let bandW = max 1 (hi - lo + 1)
                  diagId = remI `div` d0
                  c0 = remI `mod` d0
                  shifted = decodeRowMajor (replicate (length ds) bandW) diagId
               in c0 : [c0 + s + lo | s <- shifted]
            (d0 : ds, Nothing) ->
              let shiftedDims = [d0 + dr - 1 | dr <- ds]
                  diagId = remI `div` d0
                  c0 = remI `mod` d0
                  shifted = decodeRowMajor shiftedDims diagId
               in c0 : [c0 + s - (d0 - 1) | s <- shifted]
            _ -> []
        coordMap = zip bAxes bCoords <> zip dAxes dCoords
     in [maybe 0 id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutPackedTriangular sAxes bAxes triOrd dMode _ ->
    let k = length sAxes
        d = if null sAxes then 1 else minimum [dims !! a | a <- sAxes]
        bDims = [dims !! a | a <- bAxes]
        simpSz = case dMode of
          DiagStored -> binomialInt (d + k - 1) k
          _ -> max 1 (binomialInt d k)
        bCoords = decodeRowMajor bDims (idx `div` simpSz)
        remI = idx `mod` simpSz
        rawSimp = case dMode of
          DiagStored -> simplexDecodeHost k d remI
          _ -> zipWith (+) (simplexDecodeHost k (max 1 (d - k + 1)) remI) [0 ..]
        sCoords = case triOrd of
          TriUpper -> rawSimp
          TriLower -> reverse rawSimp
        coordMap = zip bAxes bCoords <> zip sAxes sCoords
     in [maybe 0 id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutInterleaved ax style baseL ->
    case style of
      InterleaveAoS ->
        let otherAxes = [a | a <- [0 .. length dims - 1], a /= ax]
            perm = otherAxes <> [ax]
         in evalLayoutDecode dims (LayoutStrided perm (replicate (length dims) PadNone)) idx
      InterleaveAoSoA w ->
        let w' = max 1 w
            dAx = dims !! ax
            outerDims = replaceAt ax ((dAx + w' - 1) `div` w') dims
            outerCoords = evalLayoutDecode outerDims baseL (idx `div` w')
            lane = idx `mod` w'
         in replaceAt ax ((outerCoords !! ax) * w' + lane) outerCoords
      InterleaveBankStripe stripeW nBanks ->
        let sw = max 1 stripeW
            nb = max 1 nBanks
            baseCoords = evalLayoutDecode dims baseL idx
            rowAx = if ax > 0 then ax - 1 else if length dims > 1 then 1 else 0
            rowVal = if rowAx < length baseCoords then baseCoords !! rowAx else 0
            cVal = baseCoords !! ax
            blk = cVal `div` sw
            inBlk = cVal `mod` sw
            dAx = dims !! ax
            nBlks = dAx `div` sw
            origC =
              if nb > 1 && nBlks >= nb && (nb .&. (nb - 1)) == 0 && blk < (nBlks `div` nb) * nb
                then ((blk `xor` (rowVal .&. (nb - 1))) * sw) + inBlk
                else cVal
         in replaceAt ax origC baseCoords
  LayoutHierarchical [] -> decodeRowMajor dims idx
  LayoutHierarchical [LayoutLevelSpec [] subLay] -> evalLayoutDecode dims subLay idx
  LayoutHierarchical (LayoutLevelSpec tiles subLay : rest) ->
    if null tiles
      then evalLayoutDecode dims subLay idx
      else evalLayoutDecode dims (LayoutTiled tiles subLay (LayoutHierarchical rest)) idx

decodeDiagDiff2D :: Int -> Int -> Int -> [Int]
decodeDiagDiff2D m n target = go (-(m - 1)) 0
  where
    go d acc
      | d >= n = [0, 0]
      | otherwise =
          let iLo = max 0 (-d)
              iHi = min (m - 1) (n - 1 - d)
              len = max 0 (iHi - iLo + 1)
           in if target < acc + len
                then let i = iLo + (target - acc) in [i, i + d]
                else go (d + 1) (acc + len)

rowMajorIndex :: [Int] -> [Int] -> Int
rowMajorIndex dims coords =
  foldl' (\acc (d, c) -> acc * d + c) 0 (zip dims coords)

decodeRowMajor :: [Int] -> Int -> [Int]
decodeRowMajor dims0 idx0 = reverse (go (reverse dims0) idx0)
  where
    go [] _ = []
    go (d : ds) remI = (remI `mod` max 1 d) : go ds (remI `div` max 1 d)

--------------------------------------------------------------------------------
-- 10. Embedded Janus Codegen (`ExpJanus e`)
--------------------------------------------------------------------------------

-- | Embedded Janus address result supporting masked/implicit-diagonal layouts
-- (such as banded diagonals and packed triangular tensors).
data LayoutAddrE e = LayoutAddrE
  { laeOffset :: !(e Int64),
    laeInMemory :: !(e Bool),
    laeIsImplicitUnit :: !(e Bool)
  }

rowMajorIndexE :: (ExpJanus e) => [Int] -> [e Int64] -> e Int64
rowMajorIndexE dims coords =
  foldl' (\acc (d, c) -> acc * fromIntegral d + c) 0 (zip dims coords)

-- | Decompose a flat row-major @e Int64@ ordinal into multi-dimensional
-- coordinates @[e Int64]@ for shape @dims@.
decomposeFlatRowMajorE :: (ExpJanus e) => [Int] -> e Int64 -> [e Int64]
decomposeFlatRowMajorE dims flatOrd =
  let strides = drop 1 (scanr (*) 1 dims)
   in [ if d <= 1
          then 0
          else (flatOrd `quotient` fromIntegral st) `remainder` fromIntegral d
        | (d, st) <- zip dims strides
      ]

-- | Emit embedded Janus index arithmetic mapping logical multi-indices
-- @coords :: [e Int64]@ to a physical buffer slot + mask predicate.
evalLayoutAddrE :: forall e. (ExpJanus e) => [Int] -> TensorLayout -> [e Int64] -> LayoutAddrE e
evalLayoutAddrE dims lay coords = case lay of
  LayoutStrided perm pads ->
    let permDims = [dims !! a | a <- perm]
        paddedDims = zipWith applyPadSpec (pads <> repeat PadNone) permDims
        permCoords = [coords !! a | a <- perm]
     in LayoutAddrE (rowMajorIndexE paddedDims permCoords) true false
  LayoutTiled tiles outerL innerL ->
    let outerDims =
          [ case lookup a tiles of
              Just t | t > 0 -> (d + t - 1) `div` t
              _ -> d
            | (a, d) <- zip [0 ..] dims
          ]
        outerCoords =
          [ case lookup a tiles of
              Just t | t > 0 -> c `quotient` fromIntegral t
              _ -> c
            | (a, c) <- zip [0 ..] coords
          ]
        innerDims = [max 1 t | (_, t) <- tiles]
        innerCoords = [(coords !! a) `remainder` fromIntegral (max 1 t) | (a, t) <- tiles]
        innerSz = fromIntegral (layoutPhysicalSize innerDims innerL) :: e Int64
        oA = evalLayoutAddrE outerDims outerL outerCoords
        iA = evalLayoutAddrE innerDims innerL innerCoords
     in LayoutAddrE
          (laeOffset oA * innerSz + laeOffset iA)
          (laeInMemory oA `land` laeInMemory iA)
          (laeIsImplicitUnit oA `lor` laeIsImplicitUnit iA)
  LayoutMorton cAxes bAxes mode ->
    let bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cCoords = [coords !! a | a <- cAxes]
        cSz = fromIntegral (mortonPhysicalSize cDims mode) :: e Int64
     in LayoutAddrE
          (rowMajorIndexE bDims bCoords * cSz + mortonEncodeE cDims mode cCoords)
          true
          false
  LayoutHilbert cAxes bAxes _ ->
    let bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cCoords = [coords !! a | a <- cAxes]
        cSz = fromIntegral (hilbertPhysicalSize cDims) :: e Int64
     in LayoutAddrE
          (rowMajorIndexE bDims bCoords * cSz + hilbertEncodeE cDims cCoords)
          true
          false
  LayoutDiagonal dAxes bAxes kind mBand ->
    let bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        dDims = [dims !! a | a <- dAxes]
        dCoords = [coords !! a | a <- dAxes]
        bOrd = rowMajorIndexE bDims bCoords
     in case kind of
          DiagAntiSum ->
            let innerSz = fromIntegral (product dDims) :: e Int64
             in LayoutAddrE (bOrd * innerSz + antiDiagEncodeE dDims dCoords) true false
          DiagDiff ->
            let innerSz = fromIntegral (diagDiffPhysicalSize dDims mBand) :: e Int64
             in case (dDims, dCoords, mBand) of
                  ([m, n], [i, j], Nothing) ->
                    let d = j - i
                        -- Closed-form 2D diagonal prefix count for d in [-(m-1), n-1]
                        mE = fromIntegral m :: e Int64
                        nE = fromIntegral n :: e Int64
                        -- Map d to u = d + (m - 1) in [0 .. m + n - 2]
                        u = d + (mE - 1)
                        minMN = fromIntegral (min m n) :: e Int64
                        maxMN = fromIntegral (max m n) :: e Int64
                        p1 = (u * (u + 1)) `quotient` 2
                        p2 = (minMN * (minMN + 1)) `quotient` 2 + (u - minMN) * minMN
                        remT = (mE + nE - 1) - u
                        p3 = mE * nE - (remT * (remT + 1)) `quotient` 2
                        pref = ifThenElse (u `le` minMN) p1 (ifThenElse (u `le` maxMN) p2 p3)
                        pos = i - max' 0 (0 - d)
                     in LayoutAddrE (bOrd * innerSz + pref + pos) true false
                  (d0 : ds, c0 : cs, Just (lo, hi)) ->
                    let diffs = map (\c -> c - c0) cs
                        inBand = foldl' (\acc df -> acc `land` (df `ge` fromIntegral lo) `land` (df `le` fromIntegral hi)) true diffs
                        bandW = max 1 (hi - lo + 1)
                        shifted = map (\df -> df - fromIntegral lo) diffs
                        diagId = rowMajorIndexE (replicate (length ds) bandW) shifted
                     in LayoutAddrE (bOrd * innerSz + diagId * fromIntegral d0 + c0) inBand false
                  (d0 : ds, c0 : cs, Nothing) ->
                    let shiftedDims = [d0 + dr - 1 | dr <- ds]
                        shifted = [c - c0 + fromIntegral (d0 - 1) | c <- cs]
                        diagId = rowMajorIndexE shiftedDims shifted
                     in LayoutAddrE (bOrd * innerSz + diagId * fromIntegral d0 + c0) true false
                  _ -> LayoutAddrE (bOrd * innerSz) true false
  LayoutPackedTriangular sAxes bAxes triOrd dMode isSym ->
    let k = length sAxes
        d = if null sAxes then 1 else minimum [dims !! a | a <- sAxes]
        bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        sCoords = [coords !! a | a <- sAxes]
        bOrd = rowMajorIndexE bDims bCoords
        simpSz = fromIntegral $ case dMode of
          DiagStored -> binomialInt (d + k - 1) k
          _ -> max 1 (binomialInt d k)
        allEqual = case sCoords of
          [] -> true
          (c0 : rest) -> foldl' (\acc c -> acc `land` (c `eq` c0)) true rest
        isAscE xs = foldl' (\acc (a, b) -> acc `land` (a `le` b)) true (zip xs (drop 1 xs))
        isStrictAscE xs = foldl' (\acc (a, b) -> acc `land` (a `lt` b)) true (zip xs (drop 1 xs))
        canon0 = case triOrd of
          TriUpper -> sCoords
          TriLower -> reverse sCoords
        sortedC = sortNetAscE sCoords
     in case dMode of
          DiagStored ->
            if isSym
              then LayoutAddrE (bOrd * simpSz + simplexEncodeE sortedC) true false
              else LayoutAddrE (bOrd * simpSz + simplexEncodeE canon0) (isAscE canon0) false
          DiagImplicitZero ->
            let cs = if isSym then sortedC else canon0
                shifted = [c - fromIntegral r | (r, c) <- zip [0 :: Int ..] cs]
             in LayoutAddrE (bOrd * simpSz + simplexEncodeE shifted) (isStrictAscE cs) false
          DiagImplicitUnit ->
            let cs = if isSym then sortedC else canon0
                shifted = [c - fromIntegral r | (r, c) <- zip [0 :: Int ..] cs]
             in LayoutAddrE (bOrd * simpSz + simplexEncodeE shifted) (isStrictAscE cs) allEqual
  LayoutInterleaved ax style baseL ->
    case style of
      InterleaveAoS ->
        let otherAxes = [a | a <- [0 .. length dims - 1], a /= ax]
            perm = otherAxes <> [ax]
         in evalLayoutAddrE dims (LayoutStrided perm (replicate (length dims) PadNone)) coords
      InterleaveAoSoA w ->
        let w' = max 1 w
            dAx = dims !! ax
            outerDims = replaceAt ax ((dAx + w' - 1) `div` w') dims
            outerCoords = replaceAt ax ((coords !! ax) `quotient` fromIntegral w') coords
            lane = (coords !! ax) `remainder` fromIntegral w'
            oA = evalLayoutAddrE outerDims baseL outerCoords
         in oA {laeOffset = laeOffset oA * fromIntegral w' + lane}
      InterleaveBankStripe stripeW nBanks ->
        let sw = max 1 stripeW
            nb = max 1 nBanks
            rowAx = if ax > 0 then ax - 1 else if length dims > 1 then 1 else 0
            rowVal = if rowAx < length coords then coords !! rowAx else 0
            cVal = coords !! ax
            dAx = dims !! ax
            nBlks = dAx `div` sw
            swizzledC =
              if nb > 1 && nBlks >= nb && (nb .&. (nb - 1)) == 0
                then
                  let blk = cVal `quotient` fromIntegral sw
                      inBlk = cVal `remainder` fromIntegral sw
                      fullBlks = (nBlks `div` nb) * nb
                      swBlk = blk `ieor` (rowVal `iand` fromIntegral (nb - 1))
                   in ifThenElse (blk `lt` fromIntegral fullBlks) (swBlk * fromIntegral sw + inBlk) cVal
                else cVal
         in evalLayoutAddrE dims baseL (replaceAt ax swizzledC coords)
  LayoutHierarchical [] -> LayoutAddrE (rowMajorIndexE dims coords) true false
  LayoutHierarchical [LayoutLevelSpec [] subLay] -> evalLayoutAddrE dims subLay coords
  LayoutHierarchical (LayoutLevelSpec tiles subLay : rest) ->
    if null tiles
      then evalLayoutAddrE dims subLay coords
      else evalLayoutAddrE dims (LayoutTiled tiles subLay (LayoutHierarchical rest)) coords

evalLayoutOrdE :: (ExpJanus e) => [Int] -> TensorLayout -> [e Int64] -> e Int64
evalLayoutOrdE dims lay = laeOffset . evalLayoutAddrE dims lay

-- | Linear-AST monadic decomposition of a flat row-major ordinal into
-- Ref-bound multi-dimensional coordinates so downstream layouts never duplicate
-- quotient/remainder sub-expressions.
decomposeFlatRowMajorM ::
  forall m e.
  (CmdJanus m e) =>
  [Int] ->
  e Int64 ->
  m [e Int64]
decomposeFlatRowMajorM dims flatOrd =
  withJanusType @Int64 @e $ do
    ordRef <- newRef flatOrd
    ordV <- readRef ordRef
    let strides = drop 1 (scanr (*) 1 dims)
    mapM
      ( \(d, st) ->
          if d <= 1
            then pure 0
            else do
              r <- newRef ((ordV `quotient` fromIntegral st) `remainder` fromIntegral d)
              readRef r
      )
      (zip dims strides)

-- | Linear-AST monadic N-D Morton encoder ($O(p \cdot k)$ statements).
mortonEncodeM ::
  forall m e.
  (CmdJanus m e) =>
  [Int] ->
  MortonMode ->
  [e Int64] ->
  m (e Int64)
mortonEncodeM curveDims mode coords =
  withJanusType @Word64 @e $
    withJanusType @Int64 @e $ do
      let sched = mortonBitSchedule curveDims mode
      uVals <- mapM (\c -> newRef (toIntegral c :: e Word64) >>= readRef) coords
      resRef <- newRef (0 :: e Word64)
      forM_ sched $ \(ax, srcB, dstB) -> do
        let bVal = ((uVals !! ax) `rshift` fromIntegral srcB) `iand` 1
        cur <- readRef resRef
        writeRef resRef (cur `ior` (bVal `lshift` fromIntegral dstB))
      toIntegral <$> readRef resRef

-- | Linear-AST monadic N-D Skilling Gray-code Hilbert encoder ($O(p \cdot k)$
-- statements, completely avoiding the $O(5^{p \cdot k})$ pure expression-tree
-- blowup on large bit depths $p \ge 4$).
hilbertEncodeM ::
  forall m e.
  (CmdJanus m e) =>
  [Int] ->
  [e Int64] ->
  m (e Int64)
hilbertEncodeM curveDims coords0
  | null curveDims = pure 0
  | [c0] <- coords0, length curveDims == 1 = pure c0
  | otherwise =
      withJanusType @Word64 @e $
        withJanusType @Int64 @e $ do
          let k = length curveDims
              p = hilbertBitDepth curveDims
              mMax = 1 `shiftL` (p - 1) :: Int
              qsDown = takeWhile (>= 2) (iterate (`shiftR` 1) mMax)
          refs <- mapM (\c -> newRef (toIntegral c :: e Word64)) coords0
          let r0 = case refs of (x : _) -> x; [] -> error "hilbertEncodeM: empty coords"
          forM_ qsDown $ \q -> do
            let qE = fromIntegral q :: e Word64
                pE = fromIntegral (q - 1) :: e Word64
            forM_ (zip [0 .. k - 1] refs) $ \(i, ri) -> do
              x0 <- readRef r0
              xi <- readRef ri
              let cond = (xi `iand` qE) `ne` 0
              tRef <- newRef ((x0 `ieor` xi) `iand` pE)
              t <- readRef tRef
              writeRef r0 (ifThenElse cond (x0 `ieor` pE) (x0 `ieor` t))
              when (i /= 0) $
                writeRef ri (ifThenElse cond xi (xi `ieor` t))
          forM_ [1 .. k - 1] $ \i -> do
            prev <- readRef (refs !! (i - 1))
            cur <- readRef (refs !! i)
            writeRef (refs !! i) (cur `ieor` prev)
          lastX <- readRef (refs !! (k - 1))
          tFinRef <- newRef (0 :: e Word64)
          forM_ qsDown $ \q -> do
            let qE = fromIntegral q :: e Word64
                pE = fromIntegral (q - 1) :: e Word64
            tCur <- readRef tFinRef
            writeRef tFinRef (ifThenElse ((lastX `iand` qE) `ne` 0) (tCur `ieor` pE) tCur)
          tFin <- readRef tFinRef
          xsTrans <- mapM (\r -> do v <- readRef r; nr <- newRef (v `ieor` tFin); readRef nr) refs
          resRef <- newRef (0 :: e Word64)
          forM_ [0 .. p - 1] $ \b ->
            forM_ (zip [0 .. k - 1] xsTrans) $ \(a, xa) -> do
              let dstBit = b * k + (k - 1 - a)
                  bVal = (xa `rshift` fromIntegral b) `iand` 1
              curRes <- readRef resRef
              writeRef resRef (curRes `ior` (bVal `lshift` fromIntegral dstBit))
          toIntegral <$> readRef resRef

-- | Linear-AST monadic variant of 'evalLayoutAddrE'. Binds intermediate
-- coordinates and space-filling curve states in local 'Ref's so Morton,
-- Hilbert, and hierarchical Morton/Hilbert-of-Tiles layouts generate compact
-- $O(p \cdot k)$ C/CUDA statements with zero AST blowup at any tensor size.
evalLayoutAddrM ::
  forall m e.
  (CmdJanus m e) =>
  [Int] ->
  TensorLayout ->
  [e Int64] ->
  m (LayoutAddrE e)
evalLayoutAddrM dims lay coords = case lay of
  LayoutStrided {} -> pure (evalLayoutAddrE dims lay coords)
  LayoutTiled tiles outerL innerL ->
    withJanusType @Int64 @e $ do
      let outerDims =
            [ case lookup a tiles of
                Just t | t > 0 -> (d + t - 1) `div` t
                _ -> d
              | (a, d) <- zip [0 ..] dims
            ]
          innerDims = [max 1 t | (_, t) <- tiles]
          innerSz = fromIntegral (layoutPhysicalSize innerDims innerL) :: e Int64
      outerCoords <-
        mapM
          ( \(a, c) ->
              case lookup a tiles of
                Just t | t > 0 -> newRef (c `quotient` fromIntegral t) >>= readRef
                _ -> pure c
          )
          (zip [0 ..] coords)
      innerCoords <-
        mapM
          (\(a, t) -> newRef ((coords !! a) `remainder` fromIntegral (max 1 t)) >>= readRef)
          tiles
      oA <- evalLayoutAddrM outerDims outerL outerCoords
      iA <- evalLayoutAddrM innerDims innerL innerCoords
      pure $
        LayoutAddrE
          (laeOffset oA * innerSz + laeOffset iA)
          (laeInMemory oA `land` laeInMemory iA)
          (laeIsImplicitUnit oA `lor` laeIsImplicitUnit iA)
  LayoutMorton cAxes bAxes mode -> do
    let bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cCoords = [coords !! a | a <- cAxes]
        cSz = fromIntegral (mortonPhysicalSize cDims mode) :: e Int64
    mOrd <- mortonEncodeM cDims mode cCoords
    pure (LayoutAddrE (rowMajorIndexE bDims bCoords * cSz + mOrd) true false)
  LayoutHilbert cAxes bAxes _ -> do
    let bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cCoords = [coords !! a | a <- cAxes]
        cSz = fromIntegral (hilbertPhysicalSize cDims) :: e Int64
    hOrd <- hilbertEncodeM cDims cCoords
    pure (LayoutAddrE (rowMajorIndexE bDims bCoords * cSz + hOrd) true false)
  LayoutInterleaved ax style baseL ->
    case style of
      InterleaveAoS ->
        let otherAxes = [a | a <- [0 .. length dims - 1], a /= ax]
            perm = otherAxes <> [ax]
         in pure (evalLayoutAddrE dims (LayoutStrided perm (replicate (length dims) PadNone)) coords)
      InterleaveAoSoA w ->
        withJanusType @Int64 @e $ do
          let w' = max 1 w
              dAx = dims !! ax
              outerDims = replaceAt ax ((dAx + w' - 1) `div` w') dims
          qC <- newRef ((coords !! ax) `quotient` fromIntegral w') >>= readRef
          lane <- newRef ((coords !! ax) `remainder` fromIntegral w') >>= readRef
          oA <- evalLayoutAddrM outerDims baseL (replaceAt ax qC coords)
          pure (oA {laeOffset = laeOffset oA * fromIntegral w' + lane})
      InterleaveBankStripe stripeW nBanks ->
        withJanusType @Int64 @e $ do
          let sw = max 1 stripeW
              nb = max 1 nBanks
              rowAx = if ax > 0 then ax - 1 else if length dims > 1 then 1 else 0
              rowVal = if rowAx < length coords then coords !! rowAx else 0
              cVal = coords !! ax
              dAx = dims !! ax
              nBlks = dAx `div` sw
          swizzledC <-
            if nb > 1 && nBlks >= nb && (nb .&. (nb - 1)) == 0
              then do
                blk <- newRef (cVal `quotient` fromIntegral sw) >>= readRef
                inBlk <- newRef (cVal `remainder` fromIntegral sw) >>= readRef
                let fullBlks = (nBlks `div` nb) * nb
                    swBlk = blk `ieor` (rowVal `iand` fromIntegral (nb - 1))
                newRef (ifThenElse (blk `lt` fromIntegral fullBlks) (swBlk * fromIntegral sw + inBlk) cVal) >>= readRef
              else pure cVal
          evalLayoutAddrM dims baseL (replaceAt ax swizzledC coords)
  LayoutHierarchical [] -> pure (LayoutAddrE (rowMajorIndexE dims coords) true false)
  LayoutHierarchical [LayoutLevelSpec [] subLay] -> evalLayoutAddrM dims subLay coords
  LayoutHierarchical (LayoutLevelSpec tiles subLay : rest) ->
    if null tiles
      then evalLayoutAddrM dims subLay coords
      else evalLayoutAddrM dims (LayoutTiled tiles subLay (LayoutHierarchical rest)) coords
  _ -> pure (evalLayoutAddrE dims lay coords)

-- | Embedded Janus decoder mapping a physical buffer index back to logical coordinates
-- (supports Strided, Tiled, Morton, Hilbert, Interleaved, and Hierarchical layouts!).
evalLayoutDecodeE :: forall e. (ExpJanus e) => [Int] -> TensorLayout -> e Int64 -> [e Int64]
evalLayoutDecodeE dims lay idx = case lay of
  LayoutStrided perm pads ->
    let permDims = [dims !! a | a <- perm]
        paddedDims = zipWith applyPadSpec (pads <> repeat PadNone) permDims
        permCoords = decomposeFlatRowMajorE paddedDims idx
        invMap = zip perm permCoords
     in [maybe 0 id (lookup a invMap) | a <- [0 .. length dims - 1]]
  LayoutTiled tiles outerL innerL ->
    let outerDims =
          [ case lookup a tiles of
              Just t | t > 0 -> (d + t - 1) `div` t
              _ -> d
            | (a, d) <- zip [0 ..] dims
          ]
        innerDims = [max 1 t | (_, t) <- tiles]
        innerSz = fromIntegral (layoutPhysicalSize innerDims innerL) :: e Int64
        outerCoords = evalLayoutDecodeE outerDims outerL (idx `quotient` innerSz)
        innerCoords = evalLayoutDecodeE innerDims innerL (idx `remainder` innerSz)
        innerMap = zip (map fst tiles) innerCoords
     in [ case lookup a tiles of
            Just t | t > 0 -> (outerCoords !! a) * fromIntegral t + maybe 0 id (lookup a innerMap)
            _ -> outerCoords !! a
          | a <- [0 .. length dims - 1]
        ]
  LayoutMorton cAxes bAxes mode ->
    let bDims = [dims !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cSz = fromIntegral (mortonPhysicalSize cDims mode) :: e Int64
        bCoords = decomposeFlatRowMajorE bDims (idx `quotient` cSz)
        cCoords = mortonDecodeE cDims mode (idx `remainder` cSz)
        coordMap = zip bAxes bCoords <> zip cAxes cCoords
     in [maybe 0 id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutHilbert cAxes bAxes _ ->
    let bDims = [dims !! a | a <- bAxes]
        cDims = [dims !! a | a <- cAxes]
        cSz = fromIntegral (hilbertPhysicalSize cDims) :: e Int64
        bCoords = decomposeFlatRowMajorE bDims (idx `quotient` cSz)
        cCoords = hilbertDecodeE cDims (idx `remainder` cSz)
        coordMap = zip bAxes bCoords <> zip cAxes cCoords
     in [maybe 0 id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutInterleaved ax style baseL ->
    case style of
      InterleaveAoS ->
        let otherAxes = [a | a <- [0 .. length dims - 1], a /= ax]
            perm = otherAxes <> [ax]
         in evalLayoutDecodeE dims (LayoutStrided perm (replicate (length dims) PadNone)) idx
      InterleaveAoSoA w ->
        let w' = max 1 w
            dAx = dims !! ax
            outerDims = replaceAt ax ((dAx + w' - 1) `div` w') dims
            outerCoords = evalLayoutDecodeE outerDims baseL (idx `quotient` fromIntegral w')
            lane = idx `remainder` fromIntegral w'
         in replaceAt ax ((outerCoords !! ax) * fromIntegral w' + lane) outerCoords
      InterleaveBankStripe stripeW nBanks ->
        let sw = max 1 stripeW
            nb = max 1 nBanks
            baseCoords = evalLayoutDecodeE dims baseL idx
            rowAx = if ax > 0 then ax - 1 else if length dims > 1 then 1 else 0
            rowVal = if rowAx < length baseCoords then baseCoords !! rowAx else 0
            cVal = baseCoords !! ax
            dAx = dims !! ax
            nBlks = dAx `div` sw
            origC =
              if nb > 1 && nBlks >= nb && (nb .&. (nb - 1)) == 0
                then
                  let blk = cVal `quotient` fromIntegral sw
                      inBlk = cVal `remainder` fromIntegral sw
                      fullBlks = (nBlks `div` nb) * nb
                      swBlk = blk `ieor` (rowVal `iand` fromIntegral (nb - 1))
                   in ifThenElse (blk `lt` fromIntegral fullBlks) (swBlk * fromIntegral sw + inBlk) cVal
                else cVal
         in replaceAt ax origC baseCoords
  LayoutHierarchical [] -> decomposeFlatRowMajorE dims idx
  LayoutHierarchical [LayoutLevelSpec [] subLay] -> evalLayoutDecodeE dims subLay idx
  LayoutHierarchical (LayoutLevelSpec tiles subLay : rest) ->
    if null tiles
      then evalLayoutDecodeE dims subLay idx
      else evalLayoutDecodeE dims (LayoutTiled tiles subLay (LayoutHierarchical rest)) idx
  LayoutDiagonal dAxes bAxes kind mBand ->
    let bDims = [dims !! a | a <- bAxes]
        dDims = [dims !! a | a <- dAxes]
        innerSzI = case kind of
          DiagDiff -> diagDiffPhysicalSize dDims mBand
          DiagAntiSum -> product dDims
        innerSz = fromIntegral (max 1 innerSzI) :: e Int64
        bCoords = decomposeFlatRowMajorE bDims (idx `quotient` innerSz)
        remI = idx `remainder` innerSz
        dCoords = case kind of
          DiagAntiSum -> antiDiagDecodeE dDims remI
          DiagDiff -> case (dDims, mBand) of
            ([m, n], Nothing) -> decodeDiagDiff2DE m n remI
            (d0 : ds, Just (lo, hi)) ->
              let bandW = max 1 (hi - lo + 1)
                  d0E = fromIntegral (max 1 d0) :: e Int64
                  diagId = remI `quotient` d0E
                  c0 = remI `remainder` d0E
                  shifted = decomposeFlatRowMajorE (replicate (length ds) bandW) diagId
               in c0 : [c0 + s + fromIntegral lo | s <- shifted]
            (d0 : ds, Nothing) ->
              let shiftedDims = [d0 + dr - 1 | dr <- ds]
                  d0E = fromIntegral (max 1 d0) :: e Int64
                  diagId = remI `quotient` d0E
                  c0 = remI `remainder` d0E
                  shifted = decomposeFlatRowMajorE shiftedDims diagId
               in c0 : [c0 + s - fromIntegral (d0 - 1) | s <- shifted]
            _ -> []
        coordMap = zip bAxes bCoords <> zip dAxes dCoords
     in [maybe 0 id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutPackedTriangular sAxes bAxes triOrd dMode _ ->
    let k = length sAxes
        d = if null sAxes then 1 else minimum [dims !! a | a <- sAxes]
        bDims = [dims !! a | a <- bAxes]
        simpSzI = case dMode of
          DiagStored -> max 1 (binomialInt (d + k - 1) k)
          _ -> max 1 (binomialInt d k)
        simpSz = fromIntegral simpSzI :: e Int64
        bCoords = decomposeFlatRowMajorE bDims (idx `quotient` simpSz)
        remI = idx `remainder` simpSz
        rawSimp = case dMode of
          DiagStored -> simplexDecodeE k d remI
          _ -> zipWith (\c r -> c + fromIntegral r) (simplexDecodeE k (max 1 (d - k + 1)) remI) [0 :: Int ..]
        sCoords = case triOrd of
          TriUpper -> rawSimp
          TriLower -> reverse rawSimp
        coordMap = zip bAxes bCoords <> zip sAxes sCoords
     in [maybe 0 id (lookup a coordMap) | a <- [0 .. length dims - 1]]

-- | Balanced binary search over a sorted @(value, threshold)@ table:
-- returns the largest @value@ whose @threshold <= x@.
bsearchTableE :: (ExpJanus e) => [(Int, Int)] -> e Int64 -> e Int64
bsearchTableE [] _ = 0
bsearchTableE [(v, _)] _ = fromIntegral v
bsearchTableE xs x =
  let mid = length xs `div` 2
      (lo, hi) = splitAt mid xs
   in case hi of
        [] -> bsearchTableE lo x
        ((_, midThresh) : _) ->
          ifThenElse (x `lt` fromIntegral midThresh) (bsearchTableE lo x) (bsearchTableE hi x)

-- | Embedded Janus exact inverse of 'simplexEncodeE' for k-dimensional simplex.
simplexDecodeE :: forall e. (ExpJanus e) => Int -> Int -> e Int64 -> [e Int64]
simplexDecodeE k d ord0 = reverse (go k ord0)
  where
    go 0 _ = []
    go 1 remOrd = [remOrd]
    go r remOrd =
      let tbl = [(x, binomialInt (x + r - 1) r) | x <- [0 .. max 0 (d - 1)]]
          c = bsearchTableE tbl remOrd
          rem' = remOrd - binomialE c (r - 1) r
       in c : go (r - 1) rem'

-- | Embedded Janus exact inverse of 2D unbanded diagonal-difference encoding.
decodeDiagDiff2DE :: forall e. (ExpJanus e) => Int -> Int -> e Int64 -> [e Int64]
decodeDiagDiff2DE m n remI =
  let tbl = [(d, diagDiff2DPrefix m n d) | d <- [-(m - 1) .. n - 1]]
      dE = bsearchTableE tbl remI
      mE = fromIntegral m :: e Int64
      nE = fromIntegral n :: e Int64
      u = dE + (mE - 1)
      minMN = fromIntegral (min m n) :: e Int64
      maxMN = fromIntegral (max m n) :: e Int64
      p1 = (u * (u + 1)) `quotient` 2
      p2 = (minMN * (minMN + 1)) `quotient` 2 + (u - minMN) * minMN
      remT = (mE + nE - 1) - u
      p3 = mE * nE - (remT * (remT + 1)) `quotient` 2
      pref = ifThenElse (u `le` minMN) p1 (ifThenElse (u `le` maxMN) p2 p3)
      pos = remI - pref
      i = max' 0 (0 - dE) + pos
      j = i + dE
   in [i, j]

-- | Embedded Janus exact inverse of N-D anti-diagonal wavefront encoding.
antiDiagDecodeE :: forall e. (ExpJanus e) => [Int] -> e Int64 -> [e Int64]
antiDiagDecodeE [] _ = []
antiDiagDecodeE [_] idx = [idx]
antiDiagDecodeE [m, n] remI =
  let counts = antiDiagHyperplaneCounts [m, n]
      prefixes = scanl (+) 0 counts
      tbl = zip [0 .. length counts - 1] prefixes
      sE = bsearchTableE tbl remI
      mE = fromIntegral m :: e Int64
      nE = fromIntegral n :: e Int64
      minMN = fromIntegral (min m n) :: e Int64
      maxMN = fromIntegral (max m n) :: e Int64
      pref1 = (sE * (sE + 1)) `quotient` 2
      pref2 = (minMN * (minMN + 1)) `quotient` 2 + (sE - minMN) * minMN
      remTail = (mE + nE - 1) - sE
      pref3 = mE * nE - (remTail * (remTail + 1)) `quotient` 2
      pref = ifThenElse (sE `le` minMN) pref1 (ifThenElse (sE `le` maxMN) pref2 pref3)
      iMin = max' 0 (sE - (nE - 1))
      i = iMin + (remI - pref)
      j = sE - i
   in [i, j]
antiDiagDecodeE dims remI =
  let total = product dims
      tbl = [antiDiagDecodeHost dims k | k <- [0 .. max 0 (total - 1)]]
      lookupCoord ax =
        bsearchOrLookup ax remI
      bsearchOrLookup ax x =
        go [(k, row !! ax) | (k, row) <- zip [0 :: Int ..] tbl] x
      go [] _ = 0
      go [(_, v)] _ = fromIntegral v
      go xs x =
        let mid = length xs `div` 2
            (lo, hi) = splitAt mid xs
         in case hi of
              [] -> go lo x
              ((midK, _) : _) ->
                ifThenElse (x `lt` fromIntegral midK) (go lo x) (go hi x)
   in [lookupCoord ax | ax <- [0 .. length dims - 1]]

--------------------------------------------------------------------------------
-- 11. Compact Candidate Layout Generator for Phase-1 Joint Fusion + Layout MILP
--------------------------------------------------------------------------------

-- | Generate a compact hardware-calibrated candidate set @L(u)@ of physical
-- layouts for an intermediate tensor of shape @dims@ and element size @elemB@,
-- given the target 'HardwareProfile', whether it feeds transposed/multi-axis
-- consumers, and any explicit user layout hint.
candidateLayoutsForShape ::
  HardwareProfile ->
  [Int] ->
  Int ->
  Bool -> -- ^ Has transposed / IsoSwap / multi-axis consumer?
  Bool -> -- ^ Feeds contraction operand?
  Maybe TensorLayout -> -- ^ Optional explicit user hint
  [TensorLayout]
candidateLayoutsForShape hw dims elemB hasMultiAxis feedsContract =
  candidateLayoutsForShapeWithPrefs hw dims elemB hasMultiAxis feedsContract []

-- | Like 'candidateLayoutsForShape', additionally accepting consumer-preferred
-- innermost axes (e.g. from contraction operands or gathers on 3D/4D tensors)
-- and proposing cache-blocked 'LayoutTiled' candidates for multi-axis tensors.
candidateLayoutsForShapeWithPrefs ::
  HardwareProfile ->
  [Int] ->
  Int ->
  Bool -> -- ^ Has transposed / IsoSwap / multi-axis consumer?
  Bool -> -- ^ Feeds contraction operand?
  [Int] -> -- ^ Consumer-preferred innermost axes (0 <= ax < rank)
  Maybe TensorLayout -> -- ^ Optional explicit user hint
  [TensorLayout]
candidateLayoutsForShapeWithPrefs hw dims elemB hasMultiAxis feedsContract prefAxes mHint =
  case mHint of
    Just pinned -> [pinned]
    Nothing ->
      let d = length dims
          rm = rowMajorLayout d
          simdW = case hw of
            HWProfileCPU cp -> max 1 (cpuSimdBytes cp `div` max 1 elemB)
            HWProfileGPU _ -> max 1 (16 `div` max 1 elemB)
          l2Bytes = case hw of
            HWProfileCPU cp -> max (64 * 1024) (clSizeBytes (cpuL2 cp))
            HWProfileGPU gp -> gpuL2Bytes gp
          totalBytes = product dims * elemB
          -- 1. Consumer-preferred axis permutations (placing each preferred axis innermost)
          prefPerms =
            [ permutedLayout ([a | a <- [0 .. d - 1], a /= ax] <> [ax])
              | ax <- prefAxes,
                ax >= 0 && ax < d && ax /= d - 1
            ]
          -- 1b. Column-major / swapped inner-2 axes for 2D/3D transposes & contractions
          transCand =
            if d == 2 && (hasMultiAxis || feedsContract)
              then [colMajorLayout 2]
              else
                if d >= 3 && (hasMultiAxis || feedsContract)
                  then [permutedLayout ([0 .. d - 3] <> [d - 1, d - 2])]
                  else []
          -- 2. SIMD-padded row-major when innermost dim is unaligned
          padCand =
            if d >= 2 && last dims > simdW && (last dims `mod` simdW) /= 0
              then [paddedRowMajorLayout d simdW]
              else []
          -- 3. AoSoA SIMD-interleaved layout for 3D/4D channel tensors
          aosoaCand =
            if d >= 3 && (dims !! 1) >= simdW
              then [aosoaLayout d 1 simdW]
              else []
          -- 4. Single-level cache-blocked LayoutTiled for multi-axis tensors >= 4 KiB
          tiledCand =
            if d >= 2
              && hasMultiAxis
              && totalBytes >= 4096
              && dims !! (d - 2) > 4
              && dims !! (d - 1) > 4
              then
                let tTile = if elemB >= 8 then 16 else 32
                    last2 = [(d - 2, min tTile (dims !! (d - 2))), (d - 1, min tTile (dims !! (d - 1)))]
                 in [tiledLayout d last2]
              else []
          -- 5. Hierarchical Morton-of-Tiles / Hilbert-of-Tiles for large multi-axis tensors (> L2/2)
          spaceFillCand =
            if d >= 2 && hasMultiAxis && totalBytes >= (l2Bytes `div` 2)
              then
                let tTile = if elemB >= 8 then 16 else 32
                    last2 = [(d - 2, min tTile (dims !! (d - 2))), (d - 1, min tTile (dims !! (d - 1)))]
                 in [mortonOfTilesLayout d last2, hilbertOfTilesLayout d last2]
              else []
       in dedupList (rm : prefPerms <> transCand <> padCand <> aosoaCand <> tiledCand <> spaceFillCand)
  where
    dedupList = go []
      where
        go seen [] = reverse seen
        go seen (x : xs)
          | x `elem` seen = go seen xs
          | otherwise = go (x : seen) xs
