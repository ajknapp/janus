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
    LayoutAddrMask (..),
    layoutAddrMask,
    LayoutAddr (..),
    evalLayoutAddr,
    evalLayoutOrd,
    evalLayoutDecode,

    -- * Layout Validation (Static Witness)
    LayoutError (..),
    ValidatedLayout,
    validateLayout,
    vlDims,
    vlLayout,
    validatedLayoutPhysicalSize,
    evalValidatedLayoutAddr,
    evalValidatedLayoutOrd,
    evalValidatedLayoutDecode,
    evalValidatedLayoutAddrE,
    evalValidatedLayoutAddrM,
    evalValidatedLayoutDecodeE,

    -- * Unified Final-Tagless Layout Interpreters
    LayoutDict (..),
    evalLayoutGeneric,
    LayoutDecodeDict (..),
    evalLayoutDecodeGeneric,

    -- * Embedded Janus Codegen (`ExpJanus e` & Linear-AST `CmdJanus m e`)
    LayoutAddrE (..),
    evalLayoutAddrE,
    evalLayoutAddrM,
    evalLayoutOrdE,
    evalLayoutDecodeE,
    decomposeFlatRowMajorE,
    decomposeFlatRowMajorM,

    -- * User Layout Annotation Key & Candidate Generator for Phase-1 MILP
    layoutHintAttrKey,
    candidateLayoutsForShape,
    candidateLayoutsForShapeWithPrefs,
  )
where

import Control.Monad (forM_, when)
import Data.Bits (Bits (..))
import Data.Functor.Identity (Identity (..))
import Data.Hashable (Hashable)
import Data.Int (Int64)
import Data.List (sort)
import Data.Semilattice.Join (Join (..))
import Data.Semilattice.Lower (Lower (..))
import Data.Semilattice.Meet (Meet (..))
import Data.Semilattice.Upper (Upper (..))
import qualified Data.Text as Text
import Data.Word (Word64)
import GHC.Generics (Generic)
import Janus.Backend.C.Hardware (HardwareProfile (..), CPUProfile (..))
import Janus.Command.Ref (CmdRef (..))
import Janus.Constraints (CmdJanus, ExpJanus, withJanusType)
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Bool (ExpBool (..))
import Janus.Expression.Cast (ExpIntegralCast (..))
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Integral (ExpIntegral (..))
import Janus.Expression.Ord (ExpOrd (..), max', min')
import Janus.Tensor.Compile.Algebra.Lattice (Widening (..))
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

-- | Exact binomial coefficient @C(n, k)@ for @k >= 0@ (overflow-safe via 'Integer').
binomialInt :: Int -> Int -> Int
binomialInt n k
  | k < 0 || k > n = 0
  | k == 0 || k == n = 1
  | otherwise =
      let k' = min k (n - k)
          nI = fromIntegral n :: Integer
          kI = fromIntegral k' :: Integer
       in fromIntegral $
            foldl' (\acc i -> (acc * (nI - kI + i)) `div` i) (1 :: Integer) [1 .. kI]

-- | Embedded Janus exact binomial coefficient @C(x + offset, k)@ for compile-time
-- constant @k@. Divides step-by-step by @1, 2, ..., k@ (each prefix product of
-- @j@ consecutive integers is an exact multiple of @j@) to prevent intermediate
-- @Int64@ overflow.
binomialE :: forall e. (ExpJanus e) => e Int64 -> Int -> Int -> e Int64
binomialE x off k
  | k <= 0 = 1
  | k == 1 = x + fromIntegral off
  | otherwise =
      foldl'
        (\acc j -> (acc * (x + fromIntegral (off - j + 1))) `quotient` fromIntegral j)
        (x + fromIntegral off)
        [2 .. k]

-- | Compute @(outerDims, innerDims)@ for a single level of tiling.
tiledOuterInnerDims :: [Int] -> [(Int, Int)] -> ([Int], [Int])
tiledOuterInnerDims dims tiles =
  let outerDims =
        [ case lookup a tiles of
            Just t | t > 0 -> (d + t - 1) `div` t
            _ -> d
          | (a, d) <- zip [0 ..] dims
        ]
      innerDims = [max 1 t | (_, t) <- tiles]
   in (outerDims, innerDims)

-- | Canonical AoS strided layout moving @ax@ innermost with no padding.
aosLayout :: [Int] -> Int -> TensorLayout
aosLayout dims ax =
  let otherAxes = [a | a <- [0 .. length dims - 1], a /= ax]
   in LayoutStrided (otherAxes <> [ax]) (replicate (length dims) PadNone)

-- | Shared 2D diagonal / anti-diagonal triangular prefix count for hyperplane
-- index @u@ in an @m x n@ rectangle, polymorphic over host 'Int' and embedded
-- @e Int64@.
tri2DPrefixDict ::
  (Int -> i) ->
  (i -> i -> i) ->
  (i -> i -> i) ->
  (i -> i -> i) ->
  (i -> i -> i) ->
  (i -> i -> b) ->
  (b -> i -> i -> i) ->
  Int ->
  Int ->
  i ->
  i
tri2DPrefixDict lit add sub mul quotFn leFn ifFn m n u =
  let mE = lit m
      nE = lit n
      minMN = lit (min m n)
      maxMN = lit (max m n)
      p1 = quotFn (mul u (add u (lit 1))) (lit 2)
      p2 =
        add
          (quotFn (mul minMN (add minMN (lit 1))) (lit 2))
          (mul (sub u minMN) minMN)
      remT = sub (sub (add mE nE) (lit 1)) u
      p3 = sub (mul mE nE) (quotFn (mul remT (add remT (lit 1))) (lit 2))
   in ifFn (leFn u minMN) p1 (ifFn (leFn u maxMN) p2 p3)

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
      -- Find largest c in [0..d-1] with C(c + r - 1, r) <= remOrd (total even if d == 0)
      let c =
            foldl'
              (\acc x -> if binomialInt (x + r - 1) r <= remOrd then x else acc)
              0
              [0 .. max 0 (d - 1)]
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
      nE = fromIntegral n :: e Int64
      prefix = tri2DPrefixDict fromIntegral (+) (-) (*) quotient le ifThenElse m n s
      iMin = max' 0 (s - (nE - 1))
   in prefix + (i - iMin)
antiDiagEncodeE dims coords =
  -- General N-D: compile-time slice prefix lookup via nested select (exact for any rank).
  -- Out-of-range table indices default to 0 (never @last vs@) so hyperplane counts
  -- outside [0 .. maxSubSum] contribute 0.
  let total = product dims
      s = foldl' (+) 0 coords
      counts = antiDiagHyperplaneCounts dims
      prefixes = scanl (+) 0 counts
      prefE = lookupTableE prefixes s
      withinE = go dims s coords
   in min' (fromIntegral (max 0 (total - 1))) (prefE + withinE)
  where
    lookupTableE :: [Int] -> e Int64 -> e Int64
    lookupTableE vs idxE =
      foldr
        (\(k, v) acc -> ifThenElse (idxE `eq` fromIntegral k) (fromIntegral v) acc)
        0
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

--------------------------------------------------------------------------------
-- 8. Physical Storage Sizing & Metadata Queries
--------------------------------------------------------------------------------

-- | Safe list indexing with default fallback (prevents partial @(!!)@ crashes).
atDef :: a -> [a] -> Int -> a
atDef def xs i
  | i < 0 = def
  | otherwise = case drop i xs of
      (x : _) -> x
      [] -> def

layoutPhysicalSize :: [Int] -> TensorLayout -> Int
layoutPhysicalSize dims = \case
  LayoutStrided perm pads ->
    let permDims = [atDef 1 dims a | a <- perm]
        paddedDims = zipWith applyPadSpec (pads <> repeat PadNone) permDims
     in product (if null paddedDims then [1] else paddedDims)
  LayoutTiled tiles outerL innerL ->
    let (outerDims, innerDims) = tiledOuterInnerDims dims tiles
     in layoutPhysicalSize outerDims outerL * layoutPhysicalSize innerDims innerL
  LayoutMorton cAxes bAxes mode ->
    let cDims = [atDef 1 dims a | a <- cAxes]
        bDims = [atDef 1 dims a | a <- bAxes]
     in product bDims * mortonPhysicalSize cDims mode
  LayoutHilbert cAxes bAxes _ ->
    let cDims = [atDef 1 dims a | a <- cAxes]
        bDims = [atDef 1 dims a | a <- bAxes]
     in product bDims * hilbertPhysicalSize cDims
  LayoutDiagonal dAxes bAxes kind mBand ->
    let dDims = [atDef 1 dims a | a <- dAxes]
        bDims = [atDef 1 dims a | a <- bAxes]
        innerSz = case kind of
          DiagDiff -> diagDiffPhysicalSize dDims mBand
          DiagAntiSum -> product dDims
     in product bDims * innerSz
  LayoutPackedTriangular sAxes bAxes _ dMode _ ->
    let k = length sAxes
        d = if null sAxes then 1 else minimum [atDef 1 dims a | a <- sAxes]
        bDims = [atDef 1 dims a | a <- bAxes]
        simpSz = case dMode of
          DiagStored -> binomialInt (d + k - 1) k
          DiagImplicitZero -> binomialInt d k
          DiagImplicitUnit -> binomialInt d k
     in product bDims * max 1 simpSz
  LayoutInterleaved ax style baseL ->
    case style of
      InterleaveAoS ->
        layoutPhysicalSize dims (aosLayout dims ax)
      InterleaveAoSoA w ->
        let w' = max 1 w
            dAx = atDef 1 dims ax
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
        let (outerDims, innerDims) = tiledOuterInnerDims dims tiles
         in layoutPhysicalSize outerDims lay * layoutPhysicalSize innerDims (LayoutHierarchical rest)

-- | Which logical axis (if any) is contiguous unit-stride at the innermost level?
layoutInnermostUnitAxis :: Int -> TensorLayout -> Maybe Int
layoutInnermostUnitAxis d = \case
  LayoutStrided perm _ -> case reverse perm of
    (a : _) -> Just a
    [] -> Nothing
  LayoutTiled tiles _ innerL ->
    case layoutInnermostUnitAxis (length tiles) innerL of
      Just pos | pos >= 0 && pos < length tiles -> Just (fst (tiles !! pos))
      _ -> Nothing
  LayoutInterleaved ax InterleaveAoS _ -> Just ax
  LayoutInterleaved ax (InterleaveAoSoA _) _ -> Just ax
  LayoutInterleaved _ (InterleaveBankStripe _ _) baseL -> layoutInnermostUnitAxis d baseL
  LayoutHierarchical lvls -> goHier [0 .. d - 1] lvls
  _ -> Nothing
  where
    goHier axMap [] = case reverse axMap of
      (a : _) -> Just a
      [] -> Nothing
    goHier axMap [LayoutLevelSpec [] innerL] =
      case layoutInnermostUnitAxis (length axMap) innerL of
        Just pos | pos >= 0 && pos < length axMap -> Just (axMap !! pos)
        _ -> Nothing
    goHier axMap (LayoutLevelSpec tiles innerL : rest)
      | null tiles =
          case layoutInnermostUnitAxis (length axMap) innerL of
            Just pos | pos >= 0 && pos < length axMap -> Just (axMap !! pos)
            _ -> Nothing
      | otherwise =
          let nextAxMap = [axMap !! a | (a, _) <- tiles, a >= 0 && a < length axMap]
           in if length nextAxMap == length tiles
                then goHier nextAxMap rest
                else Nothing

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
-- 9. Layout Mask Semilattice, Static Validation & Unified Interpreter
--------------------------------------------------------------------------------

-- | 3-element commutative bounded lattice governing hierarchical composition of
-- masked layouts (e.g., tiled banded or packed-triangular layouts):
--
-- @MaskInMem ⊑ MaskImplicitUnit ⊑ MaskImplicitZero@
--
-- Under join ('\/'):
--
-- * @MaskInMem \/ m = m@ (stored slot yields to any mask)
-- * @MaskImplicitUnit \/ MaskImplicitUnit = MaskImplicitUnit@
-- * @MaskImplicitZero \/ _ = MaskImplicitZero@ (absorbing element: out-of-band
--   or out-of-simplex always dominates an inner implicit unit diagonal).
data LayoutAddrMask
  = MaskInMem
  | MaskImplicitUnit
  | MaskImplicitZero
  deriving stock (Eq, Ord, Enum, Bounded, Show, Read, Generic)

instance Join LayoutAddrMask where
  (\/) = max
  {-# INLINE (\/) #-}

instance Lower LayoutAddrMask where
  lowerBound = MaskInMem
  {-# INLINE lowerBound #-}

instance Meet LayoutAddrMask where
  (/\) = min
  {-# INLINE (/\) #-}

instance Upper LayoutAddrMask where
  upperBound = MaskImplicitZero
  {-# INLINE upperBound #-}

instance Widening LayoutAddrMask where
  widen = (\/)
  {-# INLINE widen #-}

-- | Result of mapping logical coordinates to a physical buffer slot.
data LayoutAddr
  = -- | Read/write physical offset @off@.
    AddrSlot !Int
  | -- | Implicit zero (outside triangular simplex or outside band).
    AddrImplicitZero
  | -- | Implicit unit (on diagonal of 'DiagImplicitUnit' triangular tensor).
    AddrImplicitUnit
  deriving stock (Eq, Ord, Show)

-- | Extract the 'LayoutAddrMask' from a 'LayoutAddr'.
layoutAddrMask :: LayoutAddr -> LayoutAddrMask
layoutAddrMask = \case
  AddrSlot _ -> MaskInMem
  AddrImplicitUnit -> MaskImplicitUnit
  AddrImplicitZero -> MaskImplicitZero

-- | Validation errors for a 'TensorLayout' paired with concrete logical extents.
data LayoutError
  = LayoutInvalidDims ![Int]
  | LayoutInvalidPerm !Int ![Int]
  | LayoutInvalidAxisPartition !Int ![Int] ![Int]
  | LayoutInvalidTileAxis !Int !Int
  | LayoutInvalidTileSize !Int !Int
  | LayoutInvalidInterleaveAxis !Int !Int
  | LayoutInvalidBand !Int !Int
  | LayoutNonSquareSimplex ![Int] ![Int]
  | LayoutInvalidBankStripe !Int !Int !Int
  | LayoutInvalidSubLayout !String !LayoutError
  deriving stock (Eq, Show)

-- | Kiselyov-style static witness that a 'TensorLayout' has valid axis
-- permutations, partitions, positive tile sizes, equal simplex extents,
-- valid bank-stripe dimensions, and valid sub-layouts for 'vlDims'.
-- Only constructible via 'validateLayout'.
data ValidatedLayout = ValidatedLayout
  { vlDims :: ![Int],
    vlLayout :: !TensorLayout
  }
  deriving stock (Eq, Show)

-- | Validate that @lay@ is well-formed for shape @dims@.
validateLayout :: [Int] -> TensorLayout -> Either LayoutError ValidatedLayout
validateLayout dims lay
  | any (< 0) dims = Left (LayoutInvalidDims dims)
  | otherwise = ValidatedLayout dims lay <$ go dims lay
  where
    checkPerm rank perm
      | length perm == rank && sort perm == [0 .. rank - 1] = Right ()
      | otherwise = Left (LayoutInvalidPerm rank perm)
    checkPartition rank xs ys
      | sort (xs <> ys) == [0 .. rank - 1] && length xs + length ys == rank = Right ()
      | otherwise = Left (LayoutInvalidAxisPartition rank xs ys)
    go ds l =
      let rank = length ds
       in case l of
            LayoutStrided perm _ -> checkPerm rank perm
            LayoutTiled tiles outerL innerL -> do
              let seenAxes = map fst tiles
              mapM_
                ( \(a, t) -> do
                    when (a < 0 || a >= rank) $ Left (LayoutInvalidTileAxis rank a)
                    when (t <= 0) $ Left (LayoutInvalidTileSize a t)
                )
                tiles
              when (length (sort seenAxes) /= length (dedupSorted (sort seenAxes))) $
                Left (LayoutInvalidPerm rank seenAxes)
              let (outerDims, innerDims) = tiledOuterInnerDims ds tiles
              mapLeft (LayoutInvalidSubLayout "tiled-outer") (go outerDims outerL)
              mapLeft (LayoutInvalidSubLayout "tiled-inner") (go innerDims innerL)
            LayoutMorton cAxes bAxes _ -> checkPartition rank cAxes bAxes
            LayoutHilbert cAxes bAxes _ -> checkPartition rank cAxes bAxes
            LayoutDiagonal dAxes bAxes _ mBand -> do
              checkPartition rank dAxes bAxes
              case mBand of
                Just (lo, hi) | lo > hi -> Left (LayoutInvalidBand lo hi)
                _ -> Right ()
            LayoutPackedTriangular sAxes bAxes _ _ _ -> do
              checkPartition rank sAxes bAxes
              let sDims = [ds !! a | a <- sAxes]
              case sDims of
                (d0 : rest)
                  | any (/= d0) rest -> Left (LayoutNonSquareSimplex sAxes sDims)
                _ -> Right ()
            LayoutInterleaved ax style baseL -> do
              when (ax < 0 || ax >= rank) $ Left (LayoutInvalidInterleaveAxis rank ax)
              case style of
                InterleaveAoS ->
                  mapLeft (LayoutInvalidSubLayout "interleave-aos") (go ds baseL)
                InterleaveAoSoA w ->
                  let w' = max 1 w
                      dAx = ds !! ax
                      outerDims = replaceAt ax ((dAx + w' - 1) `div` w') ds
                   in mapLeft (LayoutInvalidSubLayout "interleave-aosoa") (go outerDims baseL)
                InterleaveBankStripe stripeW nBanks -> do
                  when (rank < 2 || stripeW <= 0 || nBanks <= 0) $
                    Left (LayoutInvalidBankStripe rank stripeW nBanks)
                  mapLeft (LayoutInvalidSubLayout "interleave-swizzle") (go ds baseL)
            LayoutHierarchical [] -> Right ()
            LayoutHierarchical [LayoutLevelSpec [] subLay] ->
              mapLeft (LayoutInvalidSubLayout "hierarchical-leaf") (go ds subLay)
            LayoutHierarchical (LayoutLevelSpec tiles subLay : rest) ->
              if null tiles
                then mapLeft (LayoutInvalidSubLayout "hierarchical-level") (go ds subLay)
                else go ds (LayoutTiled tiles subLay (LayoutHierarchical rest))
    mapLeft f = either (Left . f) Right

dedupSorted :: (Eq a) => [a] -> [a]
dedupSorted [] = []
dedupSorted [x] = [x]
dedupSorted (x : y : rest)
  | x == y = dedupSorted (y : rest)
  | otherwise = x : dedupSorted (y : rest)

-- | Physical size of a statically validated layout.
validatedLayoutPhysicalSize :: ValidatedLayout -> Int
validatedLayoutPhysicalSize vl = layoutPhysicalSize (vlDims vl) (vlLayout vl)

-- | Host address evaluation on a statically validated layout.
evalValidatedLayoutAddr :: ValidatedLayout -> [Int] -> LayoutAddr
evalValidatedLayoutAddr vl = evalLayoutAddr (vlDims vl) (vlLayout vl)

-- | Host physical ordinal evaluation on a statically validated layout.
evalValidatedLayoutOrd :: ValidatedLayout -> [Int] -> Int
evalValidatedLayoutOrd vl = evalLayoutOrd (vlDims vl) (vlLayout vl)

-- | Host inverse decode on a statically validated layout.
evalValidatedLayoutDecode :: ValidatedLayout -> Int -> [Int]
evalValidatedLayoutDecode vl = evalLayoutDecode (vlDims vl) (vlLayout vl)

-- | Pure embedded address evaluation on a statically validated layout.
evalValidatedLayoutAddrE :: (ExpJanus e) => ValidatedLayout -> [e Int64] -> LayoutAddrE e
evalValidatedLayoutAddrE vl = evalLayoutAddrE (vlDims vl) (vlLayout vl)

-- | Linear-AST monadic address evaluation on a statically validated layout.
evalValidatedLayoutAddrM :: (CmdJanus m e) => ValidatedLayout -> [e Int64] -> m (LayoutAddrE e)
evalValidatedLayoutAddrM vl = evalLayoutAddrM (vlDims vl) (vlLayout vl)

-- | Embedded inverse decode on a statically validated layout.
evalValidatedLayoutDecodeE :: (ExpJanus e) => ValidatedLayout -> e Int64 -> [e Int64]
evalValidatedLayoutDecodeE vl = evalLayoutDecodeE (vlDims vl) (vlLayout vl)

-- | Unified final-tagless algebra dictionary parameterized over monad @m@,
-- index type @i@, and boolean mask type @b@. Host ('evalLayoutAddr'), pure
-- embedded ('evalLayoutAddrE'), and linear-AST monadic ('evalLayoutAddrM')
-- evaluators all execute through 'evalLayoutGeneric' so host and embedded
-- semantics can never diverge.
data LayoutDict m i b = LayoutDict
  { laLit :: !(Int -> i),
    laAdd :: !(i -> i -> i),
    laSub :: !(i -> i -> i),
    laMul :: !(i -> i -> i),
    laQuot :: !(i -> i -> i),
    laRem :: !(i -> i -> i),
    laMax :: !(i -> i -> i),
    laEq :: !(i -> i -> b),
    laLe :: !(i -> i -> b),
    laLt :: !(i -> i -> b),
    laGe :: !(i -> i -> b),
    laTrue :: !b,
    laFalse :: !b,
    laAnd :: !(b -> b -> b),
    laOr :: !(b -> b -> b),
    laIf :: !(b -> i -> i -> i),
    laXor :: !(i -> i -> i),
    laAndBits :: !(i -> i -> i),
    laBind :: !(i -> m i),
    laMorton :: !([Int] -> MortonMode -> [i] -> m i),
    laHilbert :: !([Int] -> [i] -> m i),
    laAntiDiag :: !([Int] -> [i] -> m i),
    laSimplex :: !([i] -> m i),
    laSortAsc :: !([i] -> m [i])
  }

rowMajorIndexDict :: LayoutDict m i b -> [Int] -> [i] -> i
rowMajorIndexDict d dims coords =
  foldl' (\acc (dim, c) -> laAdd d (laMul d acc (laLit d dim)) c) (laLit d 0) (zip dims coords)

-- | Single authoritative layout address evaluator shared by host, pure
-- embedded, and monadic embedded backends. Returns @(offset, inMemory, isUnit)@,
-- combining tiled masks via the exact 'LayoutAddrMask' join semilattice:
--
-- @
-- inMem'  = oInMem && iInMem
-- isUnit' = (oIsUnit && (iInMem || iIsUnit)) || (iIsUnit && oInMem)
-- @
evalLayoutGeneric ::
  (Monad m) =>
  LayoutDict m i b ->
  [Int] ->
  TensorLayout ->
  [i] ->
  m (i, b, b)
evalLayoutGeneric d dims lay coords = case lay of
  LayoutStrided perm pads ->
    let permDims = [atDef 1 dims a | a <- perm]
        paddedDims = zipWith applyPadSpec (pads <> repeat PadNone) permDims
        permCoords = [atDef (laLit d 0) coords a | a <- perm]
     in pure (rowMajorIndexDict d paddedDims permCoords, laTrue d, laFalse d)
  LayoutTiled tiles outerL innerL -> do
    let (outerDims, innerDims) = tiledOuterInnerDims dims tiles
        innerSz = laLit d (layoutPhysicalSize innerDims innerL)
    outerCoords <-
      mapM
        ( \(a, c) ->
            case lookup a tiles of
              Just t | t > 0 -> laBind d (laQuot d c (laLit d t))
              _ -> pure c
        )
        (zip [0 ..] coords)
    innerCoords <-
      mapM
        (\(a, t) -> laBind d (laRem d (atDef (laLit d 0) coords a) (laLit d (max 1 t))))
        tiles
    (oOff, oInMem, oIsUnit) <- evalLayoutGeneric d outerDims outerL outerCoords
    (iOff, iInMem, iIsUnit) <- evalLayoutGeneric d innerDims innerL innerCoords
    let off' = laAdd d (laMul d oOff innerSz) iOff
        -- Exact boolean encoding of LayoutAddrMask join:
        --   MaskInMem ⊑ MaskImplicitUnit ⊑ MaskImplicitZero
        -- MaskImplicitZero (inMem=F, isUnit=F) absorbs MaskImplicitUnit!
        inMem' = laAnd d oInMem iInMem
        isUnit' =
          laOr
            d
            (laAnd d oIsUnit (laOr d iInMem iIsUnit))
            (laAnd d iIsUnit oInMem)
    pure (off', inMem', isUnit')
  LayoutMorton cAxes bAxes mode -> do
    let bDims = [atDef 1 dims a | a <- bAxes]
        bCoords = [atDef (laLit d 0) coords a | a <- bAxes]
        cDims = [atDef 1 dims a | a <- cAxes]
        cCoords = [atDef (laLit d 0) coords a | a <- cAxes]
        cSz = laLit d (mortonPhysicalSize cDims mode)
    mOrd <- laMorton d cDims mode cCoords
    pure (laAdd d (laMul d (rowMajorIndexDict d bDims bCoords) cSz) mOrd, laTrue d, laFalse d)
  LayoutHilbert cAxes bAxes _ -> do
    let bDims = [atDef 1 dims a | a <- bAxes]
        bCoords = [atDef (laLit d 0) coords a | a <- bAxes]
        cDims = [atDef 1 dims a | a <- cAxes]
        cCoords = [atDef (laLit d 0) coords a | a <- cAxes]
        cSz = laLit d (hilbertPhysicalSize cDims)
    hOrd <- laHilbert d cDims cCoords
    pure (laAdd d (laMul d (rowMajorIndexDict d bDims bCoords) cSz) hOrd, laTrue d, laFalse d)
  LayoutDiagonal dAxes bAxes kind mBand -> do
    let bDims = [atDef 1 dims a | a <- bAxes]
        bCoords = [atDef (laLit d 0) coords a | a <- bAxes]
        dDims = [atDef 1 dims a | a <- dAxes]
        dCoords = [atDef (laLit d 0) coords a | a <- dAxes]
        bOrd = rowMajorIndexDict d bDims bCoords
    case kind of
      DiagAntiSum -> do
        let innerSz = laLit d (product dDims)
        aOrd <- laAntiDiag d dDims dCoords
        pure (laAdd d (laMul d bOrd innerSz) aOrd, laTrue d, laFalse d)
      DiagDiff ->
        let innerSz = laLit d (diagDiffPhysicalSize dDims mBand)
         in case (dDims, dCoords, mBand) of
              ([m, n], [i, j], Nothing) ->
                let diff = laSub d j i
                    u = laAdd d diff (laLit d (m - 1))
                    pref =
                      tri2DPrefixDict
                        (laLit d)
                        (laAdd d)
                        (laSub d)
                        (laMul d)
                        (laQuot d)
                        (laLe d)
                        (laIf d)
                        m
                        n
                        u
                    pos = laSub d i (laMax d (laLit d 0) (laSub d (laLit d 0) diff))
                 in pure (laAdd d (laAdd d (laMul d bOrd innerSz) pref) pos, laTrue d, laFalse d)
              (d0 : ds, c0 : cs, Just (lo, hi)) ->
                let diffs = map (\c -> laSub d c c0) cs
                    inBand =
                      foldl'
                        (\acc df -> laAnd d (laAnd d acc (laGe d df (laLit d lo))) (laLe d df (laLit d hi)))
                        (laTrue d)
                        diffs
                    bandW = max 1 (hi - lo + 1)
                    shifted = map (\df -> laSub d df (laLit d lo)) diffs
                    diagId = rowMajorIndexDict d (replicate (length ds) bandW) shifted
                 in pure (laAdd d (laAdd d (laMul d bOrd innerSz) (laMul d diagId (laLit d d0))) c0, inBand, laFalse d)
              (d0 : ds, c0 : cs, Nothing) ->
                let shiftedDims = [d0 + dr - 1 | dr <- ds]
                    shifted = [laAdd d (laSub d c c0) (laLit d (d0 - 1)) | c <- cs]
                    diagId = rowMajorIndexDict d shiftedDims shifted
                 in pure (laAdd d (laAdd d (laMul d bOrd innerSz) (laMul d diagId (laLit d d0))) c0, laTrue d, laFalse d)
              _ -> pure (laMul d bOrd innerSz, laTrue d, laFalse d)
  LayoutPackedTriangular sAxes bAxes triOrd dMode isSym -> do
    let k = length sAxes
        minD = if null sAxes then 1 else minimum [dims !! a | a <- sAxes]
        bDims = [dims !! a | a <- bAxes]
        bCoords = [coords !! a | a <- bAxes]
        sCoords = [coords !! a | a <- sAxes]
        bOrd = rowMajorIndexDict d bDims bCoords
        simpSz = laLit d $ case dMode of
          DiagStored -> binomialInt (minD + k - 1) k
          _ -> max 1 (binomialInt minD k)
        allEqual = case sCoords of
          [] -> laTrue d
          (c0 : rest) -> foldl' (\acc c -> laAnd d acc (laEq d c c0)) (laTrue d) rest
        isAsc xs = foldl' (\acc (a, b) -> laAnd d acc (laLe d a b)) (laTrue d) (zip xs (drop 1 xs))
        isStrictAsc xs = foldl' (\acc (a, b) -> laAnd d acc (laLt d a b)) (laTrue d) (zip xs (drop 1 xs))
        canon0 = case triOrd of
          TriUpper -> sCoords
          TriLower -> reverse sCoords
    sortedC <- laSortAsc d sCoords
    case dMode of
      DiagStored ->
        if isSym
          then do
            sOrd <- laSimplex d sortedC
            pure (laAdd d (laMul d bOrd simpSz) sOrd, laTrue d, laFalse d)
          else do
            sOrd <- laSimplex d canon0
            pure (laAdd d (laMul d bOrd simpSz) sOrd, isAsc canon0, laFalse d)
      DiagImplicitZero -> do
        let cs = if isSym then sortedC else canon0
            shifted = [laSub d c (laLit d r) | (r, c) <- zip [0 :: Int ..] cs]
        sOrd <- laSimplex d shifted
        pure (laAdd d (laMul d bOrd simpSz) sOrd, isStrictAsc cs, laFalse d)
      DiagImplicitUnit -> do
        let cs = if isSym then sortedC else canon0
            shifted = [laSub d c (laLit d r) | (r, c) <- zip [0 :: Int ..] cs]
        sOrd <- laSimplex d shifted
        pure (laAdd d (laMul d bOrd simpSz) sOrd, isStrictAsc cs, allEqual)
  LayoutInterleaved ax style baseL ->
    case style of
      InterleaveAoS ->
        evalLayoutGeneric d dims (aosLayout dims ax) coords
      InterleaveAoSoA w -> do
        let w' = max 1 w
            dAx = atDef 1 dims ax
            outerDims = replaceAt ax ((dAx + w' - 1) `div` w') dims
            cAx = atDef (laLit d 0) coords ax
        qC <- laBind d (laQuot d cAx (laLit d w'))
        lane <- laBind d (laRem d cAx (laLit d w'))
        (oOff, oInMem, oIsUnit) <- evalLayoutGeneric d outerDims baseL (replaceAt ax qC coords)
        pure (laAdd d (laMul d oOff (laLit d w')) lane, oInMem, oIsUnit)
      InterleaveBankStripe stripeW nBanks -> do
        let sw = max 1 stripeW
            nb = max 1 nBanks
            rowAx = if ax > 0 then ax - 1 else 1
            rowVal = atDef (laLit d 0) coords rowAx
            cVal = atDef (laLit d 0) coords ax
            dAx = atDef 1 dims ax
            nBlks = dAx `div` sw
        swizzledC <-
          if length dims >= 2 && nb > 1 && nBlks >= nb && (nb .&. (nb - 1)) == 0
            then do
              blk <- laBind d (laQuot d cVal (laLit d sw))
              inBlk <- laBind d (laRem d cVal (laLit d sw))
              let fullBlks = (nBlks `div` nb) * nb
                  swBlk = laXor d blk (laAndBits d rowVal (laLit d (nb - 1)))
              laBind d (laIf d (laLt d blk (laLit d fullBlks)) (laAdd d (laMul d swBlk (laLit d sw)) inBlk) cVal)
            else pure cVal
        evalLayoutGeneric d dims baseL (replaceAt ax swizzledC coords)
  LayoutHierarchical [] -> pure (rowMajorIndexDict d dims coords, laTrue d, laFalse d)
  LayoutHierarchical [LayoutLevelSpec [] subLay] -> evalLayoutGeneric d dims subLay coords
  LayoutHierarchical (LayoutLevelSpec tiles subLay : rest) ->
    if null tiles
      then evalLayoutGeneric d dims subLay coords
      else evalLayoutGeneric d dims (LayoutTiled tiles subLay (LayoutHierarchical rest)) coords

hostLayoutDict :: LayoutDict Identity Int Bool
hostLayoutDict =
  LayoutDict
    { laLit = id,
      laAdd = (+),
      laSub = (-),
      laMul = (*),
      laQuot = quot,
      laRem = rem,
      laMax = max,
      laEq = (==),
      laLe = (<=),
      laLt = (<),
      laGe = (>=),
      laTrue = True,
      laFalse = False,
      laAnd = (&&),
      laOr = (||),
      laIf = \c t f -> if c then t else f,
      laXor = xor,
      laAndBits = (.&.),
      laBind = pure,
      laMorton = \ds mode cs -> pure (mortonEncodeHost ds mode cs),
      laHilbert = \ds cs -> pure (hilbertEncodeHost ds cs),
      laAntiDiag = \ds cs -> pure (antiDiagEncodeHost ds cs),
      laSimplex = \cs -> pure (simplexEncodeHost cs),
      laSortAsc = \cs -> pure (sort cs)
    }

evalLayoutAddr :: [Int] -> TensorLayout -> [Int] -> LayoutAddr
evalLayoutAddr dims lay coords =
  let (off, inMem, isUnit) = runIdentity (evalLayoutGeneric hostLayoutDict dims lay coords)
   in if inMem
        then AddrSlot off
        else if isUnit then AddrImplicitUnit else AddrImplicitZero

evalLayoutOrd :: [Int] -> TensorLayout -> [Int] -> Int
evalLayoutOrd dims lay coords =
  case evalLayoutAddr dims lay coords of
    AddrSlot o -> o
    _ -> 0

-- | Unified final-tagless inverse-decoder dictionary shared by host
-- ('evalLayoutDecode') and embedded Janus ('evalLayoutDecodeE') decoders.
data LayoutDecodeDict i b = LayoutDecodeDict
  { ldLit :: !(Int -> i),
    ldAdd :: !(i -> i -> i),
    ldSub :: !(i -> i -> i),
    ldMul :: !(i -> i -> i),
    ldQuot :: !(i -> i -> i),
    ldRem :: !(i -> i -> i),
    ldLt :: !(i -> i -> b),
    ldIf :: !(b -> i -> i -> i),
    ldXor :: !(i -> i -> i),
    ldAndBits :: !(i -> i -> i),
    ldDecodeRowMajor :: !([Int] -> i -> [i]),
    ldMortonDecode :: !([Int] -> MortonMode -> i -> [i]),
    ldHilbertDecode :: !([Int] -> i -> [i]),
    ldAntiDiagDecode :: !([Int] -> i -> [i]),
    ldDiagDiff2DDecode :: !(Int -> Int -> i -> [i]),
    ldSimplexDecode :: !(Int -> Int -> i -> [i])
  }

-- | Single authoritative layout inverse decoder shared by host and embedded
-- Janus backends (guarded against zero-sized dimensions with @max 1@).
evalLayoutDecodeGeneric ::
  LayoutDecodeDict i b ->
  [Int] ->
  TensorLayout ->
  i ->
  [i]
evalLayoutDecodeGeneric d dims lay idx = case lay of
  LayoutStrided perm pads ->
    let permDims = [atDef 1 dims a | a <- perm]
        paddedDims = zipWith applyPadSpec (pads <> repeat PadNone) permDims
        permCoords = ldDecodeRowMajor d paddedDims idx
        invMap = zip perm permCoords
     in [maybe (ldLit d 0) id (lookup a invMap) | a <- [0 .. length dims - 1]]
  LayoutTiled tiles outerL innerL ->
    let (outerDims, innerDims) = tiledOuterInnerDims dims tiles
        innerSz = ldLit d (max 1 (layoutPhysicalSize innerDims innerL))
        outerCoords = evalLayoutDecodeGeneric d outerDims outerL (ldQuot d idx innerSz)
        innerCoords = evalLayoutDecodeGeneric d innerDims innerL (ldRem d idx innerSz)
        innerMap = zip (map fst tiles) innerCoords
     in [ case lookup a tiles of
            Just t | t > 0 ->
              ldAdd
                d
                (ldMul d (atDef (ldLit d 0) outerCoords a) (ldLit d t))
                (maybe (ldLit d 0) id (lookup a innerMap))
            _ -> atDef (ldLit d 0) outerCoords a
          | a <- [0 .. length dims - 1]
        ]
  LayoutMorton cAxes bAxes mode ->
    let bDims = [atDef 1 dims a | a <- bAxes]
        cDims = [atDef 1 dims a | a <- cAxes]
        cSz = ldLit d (max 1 (mortonPhysicalSize cDims mode))
        bCoords = ldDecodeRowMajor d bDims (ldQuot d idx cSz)
        cCoords = ldMortonDecode d cDims mode (ldRem d idx cSz)
        coordMap = zip bAxes bCoords <> zip cAxes cCoords
     in [maybe (ldLit d 0) id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutHilbert cAxes bAxes _ ->
    let bDims = [atDef 1 dims a | a <- bAxes]
        cDims = [atDef 1 dims a | a <- cAxes]
        cSz = ldLit d (max 1 (hilbertPhysicalSize cDims))
        bCoords = ldDecodeRowMajor d bDims (ldQuot d idx cSz)
        cCoords = ldHilbertDecode d cDims (ldRem d idx cSz)
        coordMap = zip bAxes bCoords <> zip cAxes cCoords
     in [maybe (ldLit d 0) id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutDiagonal dAxes bAxes kind mBand ->
    let bDims = [atDef 1 dims a | a <- bAxes]
        dDims = [atDef 1 dims a | a <- dAxes]
        innerSzI = case kind of
          DiagDiff -> diagDiffPhysicalSize dDims mBand
          DiagAntiSum -> product dDims
        innerSz = ldLit d (max 1 innerSzI)
        bCoords = ldDecodeRowMajor d bDims (ldQuot d idx innerSz)
        remI = ldRem d idx innerSz
        dCoords = case kind of
          DiagAntiSum -> ldAntiDiagDecode d dDims remI
          DiagDiff -> case (dDims, mBand) of
            ([m, n], Nothing) -> ldDiagDiff2DDecode d m n remI
            (d0 : ds, Just (lo, hi)) ->
              let bandW = max 1 (hi - lo + 1)
                  d0E = ldLit d (max 1 d0)
                  diagId = ldQuot d remI d0E
                  c0 = ldRem d remI d0E
                  shifted = ldDecodeRowMajor d (replicate (length ds) bandW) diagId
               in c0 : [ldAdd d (ldAdd d c0 s) (ldLit d lo) | s <- shifted]
            (d0 : ds, Nothing) ->
              let shiftedDims = [d0 + dr - 1 | dr <- ds]
                  d0E = ldLit d (max 1 d0)
                  diagId = ldQuot d remI d0E
                  c0 = ldRem d remI d0E
                  shifted = ldDecodeRowMajor d shiftedDims diagId
               in c0 : [ldSub d (ldAdd d c0 s) (ldLit d (d0 - 1)) | s <- shifted]
            _ -> []
        coordMap = zip bAxes bCoords <> zip dAxes dCoords
     in [maybe (ldLit d 0) id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutPackedTriangular sAxes bAxes triOrd dMode _ ->
    let k = length sAxes
        d0 = if null sAxes then 1 else minimum [atDef 1 dims a | a <- sAxes]
        bDims = [atDef 1 dims a | a <- bAxes]
        simpSzI = case dMode of
          DiagStored -> max 1 (binomialInt (d0 + k - 1) k)
          _ -> max 1 (binomialInt d0 k)
        simpSz = ldLit d simpSzI
        bCoords = ldDecodeRowMajor d bDims (ldQuot d idx simpSz)
        remI = ldRem d idx simpSz
        rawSimp = case dMode of
          DiagStored -> ldSimplexDecode d k d0 remI
          _ -> zipWith (\c r -> ldAdd d c (ldLit d r)) (ldSimplexDecode d k (max 1 (d0 - k + 1)) remI) [0 ..]
        sCoords = case triOrd of
          TriUpper -> rawSimp
          TriLower -> reverse rawSimp
        coordMap = zip bAxes bCoords <> zip sAxes sCoords
     in [maybe (ldLit d 0) id (lookup a coordMap) | a <- [0 .. length dims - 1]]
  LayoutInterleaved ax style baseL ->
    case style of
      InterleaveAoS ->
        evalLayoutDecodeGeneric d dims (aosLayout dims ax) idx
      InterleaveAoSoA w ->
        let w' = max 1 w
            dAx = atDef 1 dims ax
            outerDims = replaceAt ax ((dAx + w' - 1) `div` w') dims
            outerCoords = evalLayoutDecodeGeneric d outerDims baseL (ldQuot d idx (ldLit d w'))
            lane = ldRem d idx (ldLit d w')
         in replaceAt ax (ldAdd d (ldMul d (atDef (ldLit d 0) outerCoords ax) (ldLit d w')) lane) outerCoords
      InterleaveBankStripe stripeW nBanks ->
        let sw = max 1 stripeW
            nb = max 1 nBanks
            baseCoords = evalLayoutDecodeGeneric d dims baseL idx
            rowAx = if ax > 0 then ax - 1 else 1
            rowVal = atDef (ldLit d 0) baseCoords rowAx
            cVal = atDef (ldLit d 0) baseCoords ax
            dAx = atDef 1 dims ax
            nBlks = dAx `div` sw
            origC =
              if length dims >= 2 && nb > 1 && nBlks >= nb && (nb .&. (nb - 1)) == 0
                then
                  let blk = ldQuot d cVal (ldLit d sw)
                      inBlk = ldRem d cVal (ldLit d sw)
                      fullBlks = (nBlks `div` nb) * nb
                      swBlk = ldXor d blk (ldAndBits d rowVal (ldLit d (nb - 1)))
                   in ldIf d (ldLt d blk (ldLit d fullBlks)) (ldAdd d (ldMul d swBlk (ldLit d sw)) inBlk) cVal
                else cVal
         in replaceAt ax origC baseCoords
  LayoutHierarchical [] -> ldDecodeRowMajor d dims idx
  LayoutHierarchical [LayoutLevelSpec [] subLay] -> evalLayoutDecodeGeneric d dims subLay idx
  LayoutHierarchical (LayoutLevelSpec tiles subLay : rest) ->
    if null tiles
      then evalLayoutDecodeGeneric d dims subLay idx
      else evalLayoutDecodeGeneric d dims (LayoutTiled tiles subLay (LayoutHierarchical rest)) idx

hostLayoutDecodeDict :: LayoutDecodeDict Int Bool
hostLayoutDecodeDict =
  LayoutDecodeDict
    { ldLit = id,
      ldAdd = (+),
      ldSub = (-),
      ldMul = (*),
      ldQuot = quot,
      ldRem = rem,
      ldLt = (<),
      ldIf = \c t f -> if c then t else f,
      ldXor = xor,
      ldAndBits = (.&.),
      ldDecodeRowMajor = decodeRowMajor,
      ldMortonDecode = mortonDecodeHost,
      ldHilbertDecode = hilbertDecodeHost,
      ldAntiDiagDecode = antiDiagDecodeHost,
      ldDiagDiff2DDecode = decodeDiagDiff2D,
      ldSimplexDecode = simplexDecodeHost
    }

-- | Exact host inverse decoder mapping a physical buffer ordinal back to
-- logical coordinates (for all bijective layouts and canonical simplex slots).
evalLayoutDecode :: [Int] -> TensorLayout -> Int -> [Int]
evalLayoutDecode = evalLayoutDecodeGeneric hostLayoutDecodeDict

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

-- | Pure embedded Janus layout dictionary.
expLayoutDict :: (ExpJanus e) => LayoutDict Identity (e Int64) (e Bool)
expLayoutDict =
  LayoutDict
    { laLit = fromIntegral,
      laAdd = (+),
      laSub = (-),
      laMul = (*),
      laQuot = quotient,
      laRem = remainder,
      laMax = max',
      laEq = eq,
      laLe = le,
      laLt = lt,
      laGe = ge,
      laTrue = true,
      laFalse = false,
      laAnd = land,
      laOr = lor,
      laIf = ifThenElse,
      laXor = ieor,
      laAndBits = iand,
      laBind = pure,
      laMorton = \ds mode cs -> pure (mortonEncodeE ds mode cs),
      laHilbert = \ds cs -> pure (hilbertEncodeE ds cs),
      laAntiDiag = \ds cs -> pure (antiDiagEncodeE ds cs),
      laSimplex = \cs -> pure (simplexEncodeE cs),
      laSortAsc = \cs -> pure (sortNetAscE cs)
    }

-- | Emit embedded Janus index arithmetic mapping logical multi-indices
-- @coords :: [e Int64]@ to a physical buffer slot + mask predicate.
evalLayoutAddrE :: forall e. (ExpJanus e) => [Int] -> TensorLayout -> [e Int64] -> LayoutAddrE e
evalLayoutAddrE dims lay coords =
  let (off, inMem, isUnit) = runIdentity (evalLayoutGeneric expLayoutDict dims lay coords)
   in LayoutAddrE off inMem isUnit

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

-- | Linear-AST monadic layout dictionary binding intermediate coordinates and
-- space-filling curve states in local 'Ref's.
cmdLayoutDict :: forall m e. (CmdJanus m e) => LayoutDict m (e Int64) (e Bool)
cmdLayoutDict =
  LayoutDict
    { laLit = fromIntegral,
      laAdd = (+),
      laSub = (-),
      laMul = (*),
      laQuot = quotient,
      laRem = remainder,
      laMax = max',
      laEq = eq,
      laLe = le,
      laLt = lt,
      laGe = ge,
      laTrue = true,
      laFalse = false,
      laAnd = land,
      laOr = lor,
      laIf = ifThenElse,
      laXor = ieor,
      laAndBits = iand,
      laBind = \x -> withJanusType @Int64 @e (newRef x >>= readRef),
      laMorton = mortonEncodeM,
      laHilbert = hilbertEncodeM,
      laAntiDiag = \ds cs -> pure (antiDiagEncodeE ds cs),
      laSimplex = \cs -> pure (simplexEncodeE cs),
      laSortAsc = \cs -> pure (sortNetAscE cs)
    }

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
evalLayoutAddrM dims lay coords = do
  (off, inMem, isUnit) <- evalLayoutGeneric cmdLayoutDict dims lay coords
  pure (LayoutAddrE off inMem isUnit)

expLayoutDecodeDict :: (ExpJanus e) => LayoutDecodeDict (e Int64) (e Bool)
expLayoutDecodeDict =
  LayoutDecodeDict
    { ldLit = fromIntegral,
      ldAdd = (+),
      ldSub = (-),
      ldMul = (*),
      ldQuot = quotient,
      ldRem = remainder,
      ldLt = lt,
      ldIf = ifThenElse,
      ldXor = ieor,
      ldAndBits = iand,
      ldDecodeRowMajor = decomposeFlatRowMajorE,
      ldMortonDecode = mortonDecodeE,
      ldHilbertDecode = hilbertDecodeE,
      ldAntiDiagDecode = antiDiagDecodeE,
      ldDiagDiff2DDecode = decodeDiagDiff2DE,
      ldSimplexDecode = simplexDecodeE
    }

-- | Embedded Janus decoder mapping a physical buffer index back to logical coordinates
-- (supports Strided, Tiled, Morton, Hilbert, Diagonal, PackedTriangular, Interleaved,
-- and Hierarchical layouts via 'evalLayoutDecodeGeneric').
evalLayoutDecodeE :: forall e. (ExpJanus e) => [Int] -> TensorLayout -> e Int64 -> [e Int64]
evalLayoutDecodeE = evalLayoutDecodeGeneric expLayoutDecodeDict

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

-- | Prefix sum of element counts on diagonals @< d@ in an @m x n@ matrix.
diagDiff2DPrefix :: Int -> Int -> Int -> Int
diagDiff2DPrefix m n d =
  tri2DPrefixDict id (+) (-) (*) div (<=) (\c t f -> if c then t else f) m n (d + (m - 1))

-- | Embedded Janus exact inverse of 2D unbanded diagonal-difference encoding.
decodeDiagDiff2DE :: forall e. (ExpJanus e) => Int -> Int -> e Int64 -> [e Int64]
decodeDiagDiff2DE m n remI =
  let tbl = [(d, diagDiff2DPrefix m n d) | d <- [-(m - 1) .. n - 1]]
      dE = bsearchTableE tbl remI
      u = dE + fromIntegral (m - 1)
      pref = tri2DPrefixDict fromIntegral (+) (-) (*) quotient le ifThenElse m n u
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
      nE = fromIntegral n :: e Int64
      pref = tri2DPrefixDict fromIntegral (+) (-) (*) quotient le ifThenElse m n sE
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
          -- 3. AoSoA SIMD-interleaved layout for 3D/4D channel tensors (only when
          -- not feeding a BLIS/tiled contraction that expects strided matrices)
          aosoaCand =
            if not feedsContract && d >= 3 && (dims !! 1) >= simdW
              then [aosoaLayout d 1 simdW]
              else []
          -- 4. Single-level cache-blocked LayoutTiled for multi-axis tensors >= 4 KiB
          -- (skip when feeding contractions so BLIS/CUDA GEMM stays on fast strided paths)
          tiledCand =
            if not feedsContract
              && d >= 2
              && hasMultiAxis
              && totalBytes >= 4096
              && dims !! (d - 2) > 4
              && dims !! (d - 1) > 4
              then
                let tTile = if elemB >= 8 then 16 else 32
                    last2 = [(d - 2, min tTile (dims !! (d - 2))), (d - 1, min tTile (dims !! (d - 1)))]
                 in [tiledLayout d last2]
              else []
        in dedupPreserveOrder (rm : prefPerms <> transCand <> padCand <> aosoaCand <> tiledCand)
  where
    dedupPreserveOrder = go []
      where
        go seen [] = reverse seen
        go seen (x : xs)
          | x `elem` seen = go seen xs
          | otherwise = go (x : seen) xs
