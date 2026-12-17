{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Public, AD-agnostic, differentially closed, content-addressed (Merkle
-- SHA-256) typed DAG IR for @Janus.Tensor@.
--
-- All core constructors—@For@, @Index@, @Reindex@ (stratified optics),
-- @Reduce@ ('MonoidSpec' reified from any Haskell 'Monoid'), @Scatter@ /
-- @RunAccum@ ('CommutativeMonoid'), @RunST@ (rank-2 local state), @Scan@,
-- @AssocScan@, @Contract@ (unplanned N-ary open 'TensorSemiring' hypergraph),
-- @Select@, @CustomPrim@, and @Annotate@—are exposed so downstream libraries
-- (such as an automatic differentiation package) can inspect and transform IR
-- graphs before @Janus.Tensor@ plans contractions, fuses loops, and lowers to
-- Janus CPU/CUDA code.
module Janus.Tensor.IR
  ( -- * Content-Addressed Merkle Digests
    Digest (..),
    mkIRDigest,

    -- * Reified Monoid IR & Carrier Bridge
    MonoidFastKind (..),
    MonoidSpec (..),
    monoidSpecDigest,
    monoidSpecAccBytes,
    mkMonoidSpec,
    mkMonoidSpecWithKind,
    TensorStorage,
    TensorCarrier (..),
    GCarrier (..),
    reifyMonoid,

    -- * Index Expressions
    IxExpr (..),
    Ix,
    ixExprShape,
    ixExprDigest,

    -- * Scalar Expressions (`RawExpr` & Level-Indexed `Expr`)
    ScalarUnOp (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    HExprArgs (..),
    RawExpr (..),
    rawExprDigest,
    Expr (..),
    mkExprOpen,
    unExpr,
    buildExpr,
    liftRawExpr,
    mapExpr1,
    mapExpr2,
    mapExpr3,
    logAddExpT,

    -- * Composite Pair & `JanusStruct` Expression Helpers
    HExprsDSL (..),
    evalHExprsDSL,
    evalHExprsDSLConst,
    mkPairE,
    fstPairE,
    sndPairE,
    GStructPackDSL (..),
    GStructUnpackDSL (..),
    packStructE,
    unpackStructE,

    -- * Table Nodes (`RawNode` & Level-Indexed `TNode`)
    HNodeArgs (..),
    hNodeArgsLen,
    SomeRawNode (..),
    KernelCall (..),
    mkKernelCall,
    kernelOutDigest,
    kernelAllOutDigests,
    ContractOperand (..),
    ContractSpec (..),
    STUpdateMode (..),
    STSliceOp (..),
    STTriMask (..),
    STMTabSlice (..),
    STStmt (..),
    STProgram (..),
    STValidationError (..),
    validateSTProgram,
    validateSTScalarProgram,
    validateSTStmts,
    assertValidSTStmts,
    assertValidSTScalarProgram,
    STOutSpecs (..),
    stOutSpecsShapes,
    stOutSpecsIds,
    STMultiCall (..),
    mkSTMultiCall,
    stMultiOutDigest,
    stMultiAllOutDigests,
    AccumStmt (..),
    AccumProgram (..),
    RawNode (..),
    rawNodeDigest,
    rawNodeShape,
    TNode (..),
    buildNode,
    liftRawNode,

    -- * Representable Surface Table (`Tab i a`)
    Tab (..),
    ScalarTab,
    VectorTab,
    MatrixTab,
    Tensor3Tab,
    Tensor4Tab,
    Tensor5Tab,
    Tensor6Tab,
    Tensor7Tab,
    Tensor8Tab,
    Tensor9Tab,
    TensorTab,
    fromNode,
    materialize,
    nodeIsClosed,
    memoClosedNode,

    -- * Smart Constructors (Merkle-Hashed & Beta-Eta Simplifying)
    mkLit,
    mkScalarVar,
    mkOrd,
    mkShapeSize,
    mkUnOp,
    mkBinOp,
    mkCmp,
    mkSelect,
    mkIf,
    mkLet,
    mkCast,
    mkRealPart,
    mkImagPart,
    mkMkComplex,
    mkIndex,
    mkReduce,
    mkScalarPrim,
    mkAnnotateExpr,
    mkReadSTRef,
    mkReadMTab,
    mkRunSTScalar,
    mkGuardedAffine,
    mkInput,
    mkFor,
    mkReindex,
    mkScatter,
    mkRunAccum,
    mkRunST,
    mkRunSTOut,
    mkScan,
    mkAssocScan,
    mkContract,
    mkKernelPrimOut,
    mkKernelPrimNode,
    mkIterate,
    iterStepInputName,
    iterStateInputName,
    iterCtxInputName,
    mkAnnotateNode,
    AffineScanAttr (..),
    affineScanAttrKey,
    structPackFieldsKey,
    structFieldNameKey,
  )
where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Bits (shiftL, shiftR, testBit, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Char8 as BS8
import Data.Complex (Complex)
import Data.Distributive (Distributive (..))
import Data.Functor.Identity (Identity (..))
import Data.Functor.Rep (Representable (..), distributeRep)
import Data.Int (Int32, Int64)
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Data.Word (Word32, Word64)
import Foreign.Storable (Storable (sizeOf))
import qualified GHC.Generics as G
import GHC.TypeLits (KnownSymbol, symbolVal)
import GHC.TypeNats (Nat)
import Janus.Constraints (ExpJanus, withJanusType)
import Janus.Data.HKD
  ( CStruct (..),
    ExpStructVal (..),
    GJanusStructBuild (..),
    GStructPackTypes,
    HStructFields (..),
    JanusStruct,
  )
import Janus.SPMD.Types (ExpPair (..), SIMDPair)
import Janus.Tensor.Algebra
  ( AllT (..),
    AnyT (..),
    CommutativeMonoid,
    LogAddExp (..),
    LogSumExp (..),
    MaxT (..),
    MinT (..),
    SomeSemiring,
    TensorScalar (..),
    XorT (..),
    semiringDigest,
  )
import Janus.Tensor.Custom
  ( HExprs (..),
    HShapes (..),
    KernelPrimSpec (..),
    OutIdx (..),
    ScalarPrimSpec (..),
    outIdxInt,
    outIdxShape,
  )
import qualified Janus.Tensor.Custom as Custom
import Janus.Tensor.Index
  ( Dim (..),
    DimSpec (..),
    DimsToIx,
    IxAffine,
    IxIso,
    IxKind (..),
    IxMorph,
    IxPrism,
    IxSet (..),
    SIx (..),
    affineDigest,
    eqSIx,
    isoDigest,
    isoDst,
    morphDigest,
    morphSrc,
    prismDigest,
    prismDst,
    sixDigest,
    sixStaticSize,
  )
import Janus.Tensor.Types (PrimAttrKey, PrimAttrMap, PrimAttrOf, emptyPrimAttrs, insertPrimAttr, lookupPrimAttr, primAttrKey, primAttrKeys, primTagAttrKey)
import Linear.Conjugate (Conjugate (..))

--------------------------------------------------------------------------------
-- 1. Merkle SHA-256 Digests
--------------------------------------------------------------------------------

newtype Digest = Digest {getDigest :: BS.ByteString}
  deriving stock (Eq, Ord)

instance Show Digest where
  show (Digest bs) = "TDigest:" <> take 16 (BS8.unpack (B16.encode bs))

frame :: BS.ByteString -> BSB.Builder
frame bs = BSB.int64LE (fromIntegral (BS.length bs)) <> BSB.byteString bs

encInt :: Int -> BS.ByteString
encInt n = BS.toStrict (BSB.toLazyByteString (BSB.int64LE (fromIntegral n)))

encText :: Text.Text -> BS.ByteString
encText = Text.encodeUtf8

mkIRDigest :: BS.ByteString -> [BS.ByteString] -> [Digest] -> Digest
mkIRDigest tag imms kids =
  Digest . SHA256.hashlazy . BSB.toLazyByteString $
    frame tag
      <> BSB.int64LE (fromIntegral (length imms))
      <> foldMap frame imms
      <> BSB.int64LE (fromIntegral (length kids))
      <> foldMap (frame . getDigest) kids

--------------------------------------------------------------------------------
-- 2. Index Expressions (`IxExpr`)
--------------------------------------------------------------------------------

-- | Internal first-order index expression GADT. Surface DSL code should match
-- and construct indices via the bidirectional pattern synonyms bundled on
-- 'IxExpr' in "Janus.Tensor.DSL" ('IxNil', '(:.)', 'IxUnit', 'IxPair',
-- 'IxTriple', 'IxQuad', 'IxTag', 'IxOrd', 'IxConst', 'IxInL', 'IxInR').
data IxExpr (i :: IxKind) where
  RIxVar :: !Int -> !(SIx i) -> IxExpr i
  RIxConst :: !Int -> !(SIx i) -> IxExpr i
  RIxPair :: !(IxExpr i) -> !(IxExpr j) -> IxExpr (IxProd i j)
  RIxFst :: !(IxExpr (IxProd i j)) -> IxExpr i
  RIxSnd :: !(IxExpr (IxProd i j)) -> IxExpr j
  RIxInL :: !(SIx j) -> !(IxExpr i) -> IxExpr (IxSum i j)
  RIxInR :: !(SIx i) -> !(IxExpr j) -> IxExpr (IxSum i j)
  RIxTag :: (KnownSymbol s) => !(Proxy s) -> !(IxExpr i) -> IxExpr (IxTagged s i)
  RIxUntag :: !(IxExpr (IxTagged s i)) -> IxExpr i
  RIxApplyIso :: !(IxIso i j) -> !(IxExpr i) -> IxExpr j
  RIxApplyPrism :: !(IxPrism i j) -> !(IxExpr i) -> IxExpr j
  RIxFromOrd :: !(SIx i) -> !(RawExpr Int64) -> IxExpr i

-- | N-dimensional tensor index over a mixed static/dynamic axis list, e.g.
-- @Ix [Sta 5, Sta 6, Dyn "n"]@ for an index whose axes lie in
-- @[0, 5) × [0, 6) × [0, n)@.
type Ix (ds :: [Dim]) = IxExpr (DimsToIx ds)

ixExprShape :: IxExpr i -> SIx i
ixExprShape = \case
  RIxVar _ s -> s
  RIxConst _ s -> s
  RIxPair a b -> SIxProd (ixExprShape a) (ixExprShape b)
  RIxFst p -> case ixExprShape p of SIxProd a _ -> a
  RIxSnd p -> case ixExprShape p of SIxProd _ b -> b
  RIxInL sb a -> SIxSum (ixExprShape a) sb
  RIxInR sa b -> SIxSum sa (ixExprShape b)
  RIxTag p a -> SIxTagged p (ixExprShape a)
  RIxUntag a -> case ixExprShape a of SIxTagged _ s -> s
  RIxApplyIso iso _ -> isoDst iso
  RIxApplyPrism pr _ -> prismDst pr
  RIxFromOrd s _ -> s

ixExprDigest :: IxExpr i -> Digest
ixExprDigest = \case
  RIxVar v s -> mkIRDigest "IxVar" [encInt v, sixDigest s] []
  RIxConst c s -> mkIRDigest "IxConst" [encInt c, sixDigest s] []
  RIxPair a b -> mkIRDigest "IxPair" [] [ixExprDigest a, ixExprDigest b]
  RIxFst a -> mkIRDigest "IxFst" [] [ixExprDigest a]
  RIxSnd a -> mkIRDigest "IxSnd" [] [ixExprDigest a]
  RIxInL sb a -> mkIRDigest "IxInL" [sixDigest sb] [ixExprDigest a]
  RIxInR sa b -> mkIRDigest "IxInR" [sixDigest sa] [ixExprDigest b]
  RIxTag p a -> mkIRDigest "IxTag" [encText (Text.pack (symbolVal p))] [ixExprDigest a]
  RIxUntag a -> mkIRDigest "IxUntag" [] [ixExprDigest a]
  RIxApplyIso iso a -> mkIRDigest "IxIso" [isoDigest iso] [ixExprDigest a]
  RIxApplyPrism pr a -> mkIRDigest "IxPr" [prismDigest pr] [ixExprDigest a]
  RIxFromOrd s e -> mkIRDigest "IxOrd" [sixDigest s] [rawExprDigest e]

--------------------------------------------------------------------------------
-- 3. Scalar Operations & Expressions (`RawExpr`, `Expr`)
--------------------------------------------------------------------------------

data ScalarUnOp a where
  UNeg :: (Num a) => ScalarUnOp a
  UAbs :: (Num a) => ScalarUnOp a
  USignum :: (Num a) => ScalarUnOp a
  URecip :: (Fractional a) => ScalarUnOp a
  UExp :: (Floating a) => ScalarUnOp a
  ULog :: (Floating a) => ScalarUnOp a
  USqrt :: (Floating a) => ScalarUnOp a
  USin :: (Floating a) => ScalarUnOp a
  UCos :: (Floating a) => ScalarUnOp a
  UTan :: (Floating a) => ScalarUnOp a
  UAsin :: (Floating a) => ScalarUnOp a
  UAcos :: (Floating a) => ScalarUnOp a
  UAtan :: (Floating a) => ScalarUnOp a
  USinh :: (Floating a) => ScalarUnOp a
  UCosh :: (Floating a) => ScalarUnOp a
  UTanh :: (Floating a) => ScalarUnOp a
  UAsinh :: (Floating a) => ScalarUnOp a
  UAcosh :: (Floating a) => ScalarUnOp a
  UAtanh :: (Floating a) => ScalarUnOp a
  ULGamma :: (Floating a) => ScalarUnOp a
  UDigamma :: (Floating a) => ScalarUnOp a
  UTrigamma :: (Floating a) => ScalarUnOp a
  UErf :: (Floating a) => ScalarUnOp a
  UErfc :: (Floating a) => ScalarUnOp a
  UErfInv :: (Floating a) => ScalarUnOp a
  ULog1p :: (Floating a) => ScalarUnOp a
  UExpm1 :: (Floating a) => ScalarUnOp a
  URsqrt :: (Floating a) => ScalarUnOp a
  UFloor :: (Floating a) => ScalarUnOp a
  UCeil :: (Floating a) => ScalarUnOp a
  UTrunc :: (Floating a) => ScalarUnOp a
  URound :: (Floating a) => ScalarUnOp a
  UConj :: (TensorScalar a) => ScalarUnOp a
  UNot :: ScalarUnOp Bool

unOpTag :: ScalarUnOp a -> BS.ByteString
unOpTag = \case
  UNeg -> "neg"
  UAbs -> "abs"
  USignum -> "signum"
  URecip -> "recip"
  UExp -> "exp"
  ULog -> "log"
  USqrt -> "sqrt"
  USin -> "sin"
  UCos -> "cos"
  UTan -> "tan"
  UAsin -> "asin"
  UAcos -> "acos"
  UAtan -> "atan"
  USinh -> "sinh"
  UCosh -> "cosh"
  UTanh -> "tanh"
  UAsinh -> "asinh"
  UAcosh -> "acosh"
  UAtanh -> "atanh"
  ULGamma -> "lgamma"
  UDigamma -> "digamma"
  UTrigamma -> "trigamma"
  UErf -> "erf"
  UErfc -> "erfc"
  UErfInv -> "erfinv"
  ULog1p -> "log1p"
  UExpm1 -> "expm1"
  URsqrt -> "rsqrt"
  UFloor -> "floor"
  UCeil -> "ceil"
  UTrunc -> "trunc"
  URound -> "round"
  UConj -> "conj"
  UNot -> "not"

data ScalarBinOp a where
  BAdd :: (Num a) => ScalarBinOp a
  BSub :: (Num a) => ScalarBinOp a
  BMul :: (Num a) => ScalarBinOp a
  BDiv :: (Fractional a) => ScalarBinOp a
  BPow :: (Floating a) => ScalarBinOp a
  BFMod :: (Floating a) => ScalarBinOp a
  BQuot :: (Integral a) => ScalarBinOp a
  BRem :: (Integral a) => ScalarBinOp a
  BAnd :: ScalarBinOp Bool
  BOr :: ScalarBinOp Bool

binOpTag :: ScalarBinOp a -> BS.ByteString
binOpTag = \case
  BAdd -> "add"
  BSub -> "sub"
  BMul -> "mul"
  BDiv -> "div"
  BPow -> "pow"
  BFMod -> "fmod"
  BQuot -> "quot"
  BRem -> "rem"
  BAnd -> "and"
  BOr -> "or"

data ScalarCmpOp = CEq | CNe | CLt | CLe | CGt | CGe
  deriving stock (Eq, Ord, Show)

cmpOpTag :: ScalarCmpOp -> BS.ByteString
cmpOpTag = \case
  CEq -> "eq"
  CNe -> "ne"
  CLt -> "lt"
  CLe -> "le"
  CGt -> "gt"
  CGe -> "ge"

data HExprArgs (ts :: [K.Type]) where
  HANil :: HExprArgs '[]
  HACons :: (TensorScalar a) => !(RawExpr a) -> !(HExprArgs ts) -> HExprArgs (a ': ts)

hExprArgsDigests :: HExprArgs ts -> [Digest]
hExprArgsDigests HANil = []
hExprArgsDigests (HACons e rest) = rawExprDigest e : hExprArgsDigests rest

-- | Recognized canonical monoid pattern for hardware fast paths (AVX-512\/AVX2
-- horizontal reductions, native @atomicAdd@\/@atomicMax@\/@atomicMin@, online
-- @(runningMax, sumExp)@ strength reduction, N-ary Einstein contraction
-- recognition, and closed-form parallel AD\/inverse rules).
data MonoidFastKind
  = MonoidFastAdd
  | MonoidFastMul
  | MonoidFastMax
  | MonoidFastMin
  | MonoidFastLogAddExp
  | MonoidFastAnd
  | MonoidFastOr
  | MonoidFastXor
  | MonoidFastCustom
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

-- | First-order reified associative monoid specification over a 'TensorScalar'
-- storage type @a@, derived automatically from any standard Haskell 'Monoid'.
data MonoidSpec (a :: K.Type) = MonoidSpec
  { msDigest :: !Digest,
    msEmpty :: !(RawExpr a),
    msLhsVar :: !Int,
    msRhsVar :: !Int,
    msCombine :: !(RawExpr a),
    msShareLhs :: !Bool,
    msShareRhs :: !Bool,
    msFastKind :: !MonoidFastKind
  }

monoidSpecDigest :: MonoidSpec a -> BS.ByteString
monoidSpecDigest = getDigest . msDigest

-- | Byte width of the runtime accumulator used by parallel associative scans
-- (accounts for the 2-component online @(runningMax, sumExp)@ 'SIMDPair'
-- accumulator used when strength-reducing 'MonoidFastLogAddExp').
monoidSpecAccBytes :: forall a. (TensorScalar a) => MonoidSpec a -> Int
monoidSpecAccBytes ms =
  case msFastKind ms of
    MonoidFastLogAddExp
      | Just Refl <- eqT @a @Float -> 2 * sizeOf (undefined :: Float)
      | Just Refl <- eqT @a @Double -> 2 * sizeOf (undefined :: Double)
    _ -> sizeOf (undefined :: a)

-- | First-order, Merkle-hashed scalar expression IR.
data RawExpr (a :: K.Type) where
  ELit :: (TensorScalar a, Show a) => !Digest -> !a -> RawExpr a
  EScalarVar :: (TensorScalar a) => !Digest -> !Int -> !Text.Text -> RawExpr a
  EOrd :: !Digest -> !(IxExpr i) -> RawExpr Int64
  EShapeSize :: !Digest -> !(SIx i) -> RawExpr Int64
  EUnOp :: (TensorScalar a) => !Digest -> !(ScalarUnOp a) -> !(RawExpr a) -> RawExpr a
  EBinOp :: (TensorScalar a) => !Digest -> !(ScalarBinOp a) -> !(RawExpr a) -> !(RawExpr a) -> RawExpr a
  ECmp :: (TensorScalar a, Ord a) => !Digest -> !ScalarCmpOp -> !(RawExpr a) -> !(RawExpr a) -> RawExpr Bool
  ESelect :: (TensorScalar a) => !Digest -> !(RawExpr Bool) -> !(RawExpr a) -> !(RawExpr a) -> RawExpr a
  -- | Short-circuiting conditional: evaluates @cond@ first and only executes
  -- the taken branch (safe for division-by-zero, @log(<=0)@, and AD guards).
  EIf :: (TensorScalar a) => !Digest -> !(RawExpr Bool) -> !(RawExpr a) -> !(RawExpr a) -> RawExpr a
  -- | Scoped scalar let-binding: evaluates @rhs@ once, binds it to scalar
  -- variable @vid@ (referenced via 'EScalarVar'), and evaluates @body@.
  ELet :: (TensorScalar a, TensorScalar b) => !Digest -> !Int -> !(RawExpr a) -> !(RawExpr b) -> RawExpr b
  ECast :: (TensorScalar a, TensorScalar b) => !Digest -> !(RawExpr a) -> RawExpr b
  ERealPart :: (TensorScalar (Complex a), TensorScalar a) => !Digest -> !(RawExpr (Complex a)) -> RawExpr a
  EImagPart :: (TensorScalar (Complex a), TensorScalar a) => !Digest -> !(RawExpr (Complex a)) -> RawExpr a
  EMkComplex :: (TensorScalar (Complex a), TensorScalar a) => !Digest -> !(RawExpr a) -> !(RawExpr a) -> RawExpr (Complex a)
  EIndex :: (TensorScalar a) => !Digest -> !(RawNode i a) -> !(IxExpr i) -> RawExpr a
  EReduce :: (TensorScalar a) => !Digest -> !(MonoidSpec a) -> !(SIx i) -> !Int -> !(RawExpr a) -> RawExpr a
  EScalarPrim :: (TensorScalar ret) => !Digest -> !(ScalarPrimSpec args ret) -> !(HExprArgs args) -> RawExpr ret
  EAnnotate :: (TensorScalar a) => !Digest -> !PrimAttrMap -> !(RawExpr a) -> RawExpr a
  EReadSTRef :: (TensorScalar a) => !Digest -> !Int -> RawExpr a
  EReadMTab :: (TensorScalar a) => !Digest -> !Int -> !(SIx i) -> !(IxExpr i) -> RawExpr a
  ERunSTScalar :: (TensorScalar a) => !Digest -> !(STProgram (RawExpr a)) -> RawExpr a
  -- | Memory-safe short-circuiting affine gather: evaluates @(ok, dstOrd) = evalAffineForwardOrdE aff ix@.
  -- When @ok@ is true, binds @dstVar := dstOrd@ and evaluates @body@; otherwise returns @scalarZeroE@
  -- without evaluating @body@ (preventing out-of-bounds memory reads when fusing stencils/windows).
  EGuardedAffine :: (TensorScalar a) => !Digest -> !(IxAffine i j) -> !(IxExpr i) -> !Int -> !(RawExpr a) -> RawExpr a

rawExprDigest :: RawExpr a -> Digest
rawExprDigest = \case
  ELit d _ -> d
  EScalarVar d _ _ -> d
  EOrd d _ -> d
  EShapeSize d _ -> d
  EUnOp d _ _ -> d
  EBinOp d _ _ _ -> d
  ECmp d _ _ _ -> d
  ESelect d _ _ _ -> d
  EIf d _ _ _ -> d
  ELet d _ _ _ -> d
  ECast d _ -> d
  ERealPart d _ -> d
  EImagPart d _ -> d
  EMkComplex d _ _ -> d
  EIndex d _ _ -> d
  EReduce d _ _ _ _ -> d
  EScalarPrim d _ _ -> d
  EAnnotate d _ _ -> d
  EReadSTRef d _ -> d
  EReadMTab d _ _ _ -> d
  ERunSTScalar d _ -> d
  EGuardedAffine d _ _ _ _ -> d

-- | Level-indexed pure functional surface scalar expression.
--
-- Expressions whose AST does not depend on an enclosing HOAS binder level are
-- represented as strict 'ExprConst', preserving GHC heap sharing in O(1) across
-- plain Haskell @let@-bindings so downstream auto-CSE collapses shared DAGs in
-- linear time without requiring manual 'letExpr'.
-- | Pure lazy bitwise trie memoizing @Int -> a@ so shared 'ExprOpen' values
-- (e.g., expressions derived from 'reduceIx', 'letExpr', or 'runTensorSTScalar')
-- preserve Haskell DAG sharing across repeated evaluations at the same binder
-- level instead of exponentially re-evaluating HOAS closures.
data WordTrie a = WordTrie a (WordTrie a) (WordTrie a)

buildWordTrie :: (Word -> a) -> Word -> Word -> WordTrie a
buildWordTrie f !acc !bit =
  WordTrie
    (f acc)
    (buildWordTrie f acc (bit `shiftL` 1))
    (buildWordTrie f (acc .|. bit) (bit `shiftL` 1))

lookupWordTrie :: WordTrie a -> Word -> a
lookupWordTrie (WordTrie z ev od) w
  | w == 0 = z
  | testBit w 0 = lookupWordTrie od (w `shiftR` 1)
  | otherwise = lookupWordTrie ev (w `shiftR` 1)

memoInt :: (Int -> a) -> (Int -> a)
memoInt f =
  let !trie = buildWordTrie (f . fromIntegral) 0 1
   in \k -> lookupWordTrie trie (fromIntegral k)

data Expr (a :: K.Type)
  = ExprConst !(RawExpr a)
  | ExprOpen (Int -> RawExpr a)

-- | Construct a level-indexed 'ExprOpen' whose HOAS function is memoized by
-- binder level, preserving O(|DAG|) sharing through plain Haskell @let@ bindings.
mkExprOpen :: (Int -> RawExpr a) -> Expr a
mkExprOpen = ExprOpen . memoInt

unExpr :: Expr a -> Int -> RawExpr a
unExpr (ExprConst r) _ = r
unExpr (ExprOpen f) l = f l

buildExpr :: Expr a -> RawExpr a
buildExpr e = unExpr e 0

liftRawExpr :: RawExpr a -> Expr a
liftRawExpr = ExprConst

mapExpr1 :: (RawExpr a -> RawExpr b) -> Expr a -> Expr b
mapExpr1 f (ExprConst x) = ExprConst (f x)
mapExpr1 f (ExprOpen gx) = mkExprOpen (f . gx)

mapExpr2 :: (RawExpr a -> RawExpr b -> RawExpr c) -> Expr a -> Expr b -> Expr c
mapExpr2 f (ExprConst x) (ExprConst y) = ExprConst (f x y)
mapExpr2 f ex ey = mkExprOpen (\l -> f (unExpr ex l) (unExpr ey l))

mapExpr3 :: (RawExpr a -> RawExpr b -> RawExpr c -> RawExpr d) -> Expr a -> Expr b -> Expr c -> Expr d
mapExpr3 f (ExprConst x) (ExprConst y) (ExprConst z) = ExprConst (f x y z)
mapExpr3 f ex ey ez = mkExprOpen (\l -> f (unExpr ex l) (unExpr ey l) (unExpr ez l))

--------------------------------------------------------------------------------
-- 4. Table Nodes (`RawNode`, `TNode`), `STProgram`, `AccumProgram`, & `ContractSpec`
--------------------------------------------------------------------------------

data HNodeArgs (specs :: [(IxKind, K.Type)]) where
  HNNil :: HNodeArgs '[]
  HNCons :: (TensorScalar a) => !(RawNode sh a) -> !(HNodeArgs rest) -> HNodeArgs ('(sh, a) ': rest)

hNodeArgsLen :: HNodeArgs specs -> Int
hNodeArgsLen HNNil = 0
hNodeArgsLen (HNCons _ rest) = 1 + hNodeArgsLen rest

data SomeRawNode where
  SomeRawNode :: (TensorScalar a) => !(RawNode i a) -> SomeRawNode

hNodeArgsDigests :: HNodeArgs specs -> [Digest]
hNodeArgsDigests HNNil = []
hNodeArgsDigests (HNCons n rest) = rawNodeDigest n : hNodeArgsDigests rest

-- | Shared multi-output kernel invocation carrying a single canonical Merkle
-- SHA-256 call 'Digest'. Multiple 'NKernelPrim' projections sharing the same
-- 'KernelCall' execute the kernel ONCE and materialize all outputs cleanly.
data KernelCall (inSpecs :: [(IxKind, K.Type)]) (outSpecs :: [(IxKind, K.Type)]) = KernelCall
  { kcDigest :: !Digest,
    kcSpec :: !(KernelPrimSpec inSpecs outSpecs),
    kcArgs :: !(HNodeArgs inSpecs)
  }

mkKernelCall ::
  KernelPrimSpec inSpecs outSpecs ->
  HNodeArgs inSpecs ->
  KernelCall inSpecs outSpecs
mkKernelCall spec args =
  let outImms = goOut (kpOutShapes spec)
      dig = mkIRDigest "KCall" (encText (kpName spec) : outImms) (hNodeArgsDigests args)
   in KernelCall dig spec args
  where
    goOut :: forall os. HShapes os -> [BS.ByteString]
    goOut HSNil = []
    goOut h@(HSCons {}) = goOutCons h
    goOutCons :: forall sh a rs. (TensorScalar a) => HShapes ('(sh, a) ': rs) -> [BS.ByteString]
    goOutCons (HSCons sh rest) = sixDigest sh : encText (scalarName (Proxy @a)) : goOut rest

kernelOutDigest :: Digest -> Int -> Digest
kernelOutDigest callDig idx = mkIRDigest "KOut" [encInt idx] [callDig]

kernelAllOutDigests :: KernelCall inSpecs outSpecs -> [Digest]
kernelAllOutDigests call =
  go 0 (kpOutShapes (kcSpec call))
  where
    go :: Int -> HShapes os -> [Digest]
    go _ HSNil = []
    go !k (HSCons _ rest) = kernelOutDigest (kcDigest call) k : go (k + 1) rest

-- | Single operand inside an unplanned N-ary Einstein contraction hypergraph.
data ContractOperand (a :: K.Type) where
  ContractOperand ::
    { coNode :: !(RawNode j a),
      coLabels :: ![Int]
    } ->
    ContractOperand a

-- | Unplanned N-ary Einstein contraction hypergraph specification.
data ContractSpec (i :: IxKind) (a :: K.Type) = ContractSpec
  { csOutShape :: !(SIx i),
    csOutLabels :: ![Int],
    csVertices :: !(Map.Map Int DimSpec),
    csOperands :: ![ContractOperand a]
  }

contractSpecDigest :: ContractSpec i a -> Digest
contractSpecDigest cs =
  let vertBytes =
        [ encInt vid <> case ds of
            DimStatic n -> "S" <> encInt n
            DimDyn t -> "D" <> encText t
          | (vid, ds) <- Map.toAscList (csVertices cs)
        ]
      opLabels = concatMap (\(ContractOperand _ ls) -> encInt (length ls) : map encInt ls) (csOperands cs)
      opDigests = [rawNodeDigest n | ContractOperand n _ <- csOperands cs]
   in mkIRDigest
        "ContractSpec"
        ([sixDigest (csOutShape cs), encInt (length (csOutLabels cs))] <> map encInt (csOutLabels cs) <> vertBytes <> opLabels)
        opDigests

-- | Update mode for in-place 'STContractUpdate' writes into the destination slice.
data STUpdateMode
  = STAssign
  | STAddAssign
  | STSubAssign
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

-- | Transpose \/ conjugate-transpose modifier on an 'STMTabSlice' operand.
data STSliceOp
  = STOpNoTrans
  | STOpTrans
  | STOpConjTrans
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

-- | Optional triangular update mask for 'STContractUpdate' (enables SYRK\/HERK
-- and SYR2K\/HER2K tile skipping).
data STTriMask
  = STTriNone
  | STTriLower
  | STTriUpper
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

-- | 2D strided sub-matrix view into a mutable 'MTab' with dynamic runtime
-- offsets, logical dimensions (after 'smsOp'), and physical row stride.
data STMTabSlice a = STMTabSlice
  { smsTabId :: !Int,
    smsRowOff :: !(RawExpr Int64),
    smsColOff :: !(RawExpr Int64),
    smsRows :: !(RawExpr Int64),
    smsCols :: !(RawExpr Int64),
    smsRowStride :: !(RawExpr Int64),
    smsOp :: !STSliceOp
  }

stMTabSliceDigest :: STMTabSlice a -> Digest
stMTabSliceDigest s =
  mkIRDigest
    "STSlice"
    [encInt (smsTabId s), encInt (fromEnum (smsOp s))]
    [ rawExprDigest (smsRowOff s),
      rawExprDigest (smsColOff s),
      rawExprDigest (smsRows s),
      rawExprDigest (smsCols s),
      rawExprDigest (smsRowStride s)
    ]

-- | Structured statements inside a rank-2 locally stateful 'RunST' computation.
data STStmt where
  STNewRef :: (TensorScalar a) => !Int -> !(RawExpr a) -> STStmt
  STWriteRef :: (TensorScalar a) => !Int -> !(RawExpr a) -> STStmt
  STNewMTab :: (TensorScalar a) => !Int -> !(SIx i) -> !(RawNode i a) -> STStmt
  STWriteMTab :: (TensorScalar a) => !Int -> !(SIx i) -> !(IxExpr i) -> !(RawExpr a) -> STStmt
  -- | Atomic additive accumulation into a mutable 'MTab' slot (@mtab[ix] += val@),
  -- used by parallel reverse-mode AD through 'STParFor' when multiple iterations
  -- may accumulate adjoints into overlapping indices (lowers to @atomicAdd@ on
  -- CUDA, atomic fetch-add / CAS on C/Argobots, and serial read-add-write outside
  -- parallel loops).
  STAtomicAddMTab :: (TensorScalar a) => !Int -> !(SIx i) -> !(IxExpr i) -> !(RawExpr a) -> STStmt
  STFor :: !(SIx i) -> !Int -> ![STStmt] -> STStmt
  STWhile :: !(RawExpr Bool) -> ![STStmt] -> STStmt
  STWhen :: !(RawExpr Bool) -> ![STStmt] -> STStmt
  -- | Data-parallel loop over disjoint iterations (Argobots on CPU; cooperative
  -- multi-thread CTA on CUDA).
  STParFor :: !(SIx i) -> !Int -> ![STStmt] -> STStmt
  -- | Parallel monoid reduction over @SIx i@ writing the finalized scalar into
  -- an existing 'TRef' (@refId@).
  STReduce :: (TensorScalar a) => !(MonoidSpec a) -> !(SIx i) -> !Int -> !(RawExpr a) -> !Int -> STStmt
  -- | In-place strided 2D sub-matrix contraction update:
  -- @C {:=, +=, -=} op(A) * op(B)@ with optional triangular mask, dispatching
  -- directly to BLIS-3 SIMD (CPU) and cooperative tiled GEMM (CUDA).
  STContractUpdate ::
    (TensorScalar a) =>
    !(SomeSemiring a) ->
    !STUpdateMode ->
    !(STMTabSlice a) ->
    !(STMTabSlice a) ->
    !(STMTabSlice a) ->
    !STTriMask ->
    STStmt

stStmtDigest :: STStmt -> Digest
stStmtDigest = \case
  STNewRef r e -> mkIRDigest "STNewRef" [encInt r] [rawExprDigest e]
  STWriteRef r e -> mkIRDigest "STWRef" [encInt r] [rawExprDigest e]
  STNewMTab t s n -> mkIRDigest "STNewMT" [encInt t, sixDigest s] [rawNodeDigest n]
  STWriteMTab t s ix e -> mkIRDigest "STWMT" [encInt t, sixDigest s] [ixExprDigest ix, rawExprDigest e]
  STAtomicAddMTab t s ix e -> mkIRDigest "STAAMT" [encInt t, sixDigest s] [ixExprDigest ix, rawExprDigest e]
  STFor s v body -> mkIRDigest "STFor" [sixDigest s, encInt v] (map stStmtDigest body)
  STWhile c body -> mkIRDigest "STWhile" [] (rawExprDigest c : map stStmtDigest body)
  STWhen c body -> mkIRDigest "STWhen" [] (rawExprDigest c : map stStmtDigest body)
  STParFor s v body -> mkIRDigest "STParFor" [sixDigest s, encInt v] (map stStmtDigest body)
  STReduce m s v body rid -> mkIRDigest "STRed" [monoidSpecDigest m, sixDigest s, encInt v, encInt rid] [rawExprDigest body]
  STContractUpdate sr mode sA sB sC tri ->
    mkIRDigest
      "STContUpd"
      [semiringDigest sr, encInt (fromEnum mode), encInt (fromEnum tri)]
      [stMTabSliceDigest sA, stMTabSliceDigest sB, stMTabSliceDigest sC]

data STProgram res = STProgram
  { stStmts :: ![STStmt],
    stResult :: !res
  }

-- | Static semantic violation detected in a 'TensorST' IR program.
data STValidationError
  = STOuterRefWriteInParFor !Int
  | STMTabAllocInParFor !Int
  | STNestedCollectiveInParFor !String
  | STCollectiveInScalarST !String
  deriving stock (Eq, Ord, Show)

-- | Validate an 'STProgram' against the stratified 'TensorST' parallelism
-- invariants:
--
-- 1. Inside 'STParFor', 'STWriteRef' may only write 'TRef's allocated locally
--    inside that 'STParFor' (outer 'TRef's are strictly read-only).
-- 2. Inside 'STParFor', 'STNewMTab' is disallowed.
-- 3. Inside 'STParFor', nested collective operations ('STParFor', 'STReduce',
--    'STContractUpdate') are disallowed.
-- 4. Inside any nested 'ERunSTScalar', collective operations ('STParFor',
--    'STReduce', 'STContractUpdate') are disallowed.
validateSTProgram :: STProgram res -> Either STValidationError ()
validateSTProgram = validateSTStmts False IS.empty . stStmts

-- | Validate an 'ERunSTScalar' program (no collective ops permitted).
validateSTScalarProgram :: STProgram (RawExpr a) -> Either STValidationError ()
validateSTScalarProgram (STProgram stms resE) = do
  validateSTScalarStmts stms
  validateExprNestedST resE

validateSTScalarStmts :: [STStmt] -> Either STValidationError ()
validateSTScalarStmts = mapM_ $ \case
  STNewRef _ e -> validateExprNestedST e
  STWriteRef _ e -> validateExprNestedST e
  STNewMTab _ _ n -> validateNodeNestedST n
  STWriteMTab _ _ ix e -> validateIxNestedST ix >> validateExprNestedST e
  STAtomicAddMTab _ _ ix e -> validateIxNestedST ix >> validateExprNestedST e
  STFor _ _ body -> validateSTScalarStmts body
  STWhile c body -> validateExprNestedST c >> validateSTScalarStmts body
  STWhen c body -> validateExprNestedST c >> validateSTScalarStmts body
  STParFor {} -> Left (STCollectiveInScalarST "STParFor")
  STReduce {} -> Left (STCollectiveInScalarST "STReduce")
  STContractUpdate {} -> Left (STCollectiveInScalarST "STContractUpdate")

-- | Validate a statement list in either collective (@inPar = False@) or
-- parallel (@inPar = True@) scope, tracking the set of 'TRef' IDs allocated
-- locally inside the current 'STParFor'.
validateSTStmts :: Bool -> IS.IntSet -> [STStmt] -> Either STValidationError ()
validateSTStmts inPar0 localRefs0 stms0 = snd <$> goList inPar0 localRefs0 stms0
  where
    goList _ loc [] = Right (loc, ())
    goList inPar loc (s : ss) = do
      loc' <- goStmt inPar loc s
      goList inPar loc' ss

    goStmt inPar loc = \case
      STNewRef rid e -> do
        validateExprNestedST e
        pure (if inPar then IS.insert rid loc else loc)
      STWriteRef rid e -> do
        validateExprNestedST e
        if inPar && not (IS.member rid loc)
          then Left (STOuterRefWriteInParFor rid)
          else pure loc
      STNewMTab tid _ n -> do
        validateNodeNestedST n
        if inPar
          then Left (STMTabAllocInParFor tid)
          else pure loc
      STWriteMTab _ _ ix e -> do
        validateIxNestedST ix
        validateExprNestedST e
        pure loc
      STAtomicAddMTab _ _ ix e -> do
        validateIxNestedST ix
        validateExprNestedST e
        pure loc
      STFor _ _ body -> do
        _ <- goList inPar loc body
        pure loc
      STWhile c body -> do
        validateExprNestedST c
        _ <- goList inPar loc body
        pure loc
      STWhen c body -> do
        validateExprNestedST c
        _ <- goList inPar loc body
        pure loc
      STParFor _ _ body ->
        if inPar
          then Left (STNestedCollectiveInParFor "STParFor")
          else do
            _ <- goList True IS.empty body
            pure loc
      STReduce _ _ _ body _ ->
        if inPar
          then Left (STNestedCollectiveInParFor "STReduce")
          else do
            validateExprNestedST body
            pure loc
      STContractUpdate _ _ sA sB sC _ ->
        if inPar
          then Left (STNestedCollectiveInParFor "STContractUpdate")
          else do
            validateSliceNestedST sA
            validateSliceNestedST sB
            validateSliceNestedST sC
            pure loc

validateSliceNestedST :: STMTabSlice a -> Either STValidationError ()
validateSliceNestedST s = do
  validateExprNestedST (smsRowOff s)
  validateExprNestedST (smsColOff s)
  validateExprNestedST (smsRows s)
  validateExprNestedST (smsCols s)
  validateExprNestedST (smsRowStride s)

validateExprNestedST :: RawExpr a -> Either STValidationError ()
validateExprNestedST = \case
  ELit {} -> Right ()
  EScalarVar {} -> Right ()
  EOrd _ ix -> validateIxNestedST ix
  EShapeSize {} -> Right ()
  EUnOp _ _ x -> validateExprNestedST x
  EBinOp _ _ x y -> validateExprNestedST x >> validateExprNestedST y
  ECmp _ _ x y -> validateExprNestedST x >> validateExprNestedST y
  ESelect _ c t f -> validateExprNestedST c >> validateExprNestedST t >> validateExprNestedST f
  EIf _ c t f -> validateExprNestedST c >> validateExprNestedST t >> validateExprNestedST f
  ELet _ _ r b -> validateExprNestedST r >> validateExprNestedST b
  ECast _ x -> validateExprNestedST x
  ERealPart _ x -> validateExprNestedST x
  EImagPart _ x -> validateExprNestedST x
  EMkComplex _ r i -> validateExprNestedST r >> validateExprNestedST i
  EIndex _ n ix -> validateNodeNestedST n >> validateIxNestedST ix
  EReduce _ _ _ _ b -> validateExprNestedST b
  EScalarPrim _ _ args -> validateHExprNestedST args
  EAnnotate _ _ x -> validateExprNestedST x
  EReadSTRef {} -> Right ()
  EReadMTab _ _ _ ix -> validateIxNestedST ix
  ERunSTScalar _ prog -> validateSTScalarProgram prog
  EGuardedAffine _ _ ix _ b -> validateIxNestedST ix >> validateExprNestedST b

validateHExprNestedST :: HExprArgs ts -> Either STValidationError ()
validateHExprNestedST HANil = Right ()
validateHExprNestedST (HACons e rest) = validateExprNestedST e >> validateHExprNestedST rest

validateIxNestedST :: IxExpr i -> Either STValidationError ()
validateIxNestedST = \case
  RIxPair a b -> validateIxNestedST a >> validateIxNestedST b
  RIxFst p -> validateIxNestedST p
  RIxSnd p -> validateIxNestedST p
  RIxInL _ a -> validateIxNestedST a
  RIxInR _ b -> validateIxNestedST b
  RIxTag _ a -> validateIxNestedST a
  RIxUntag a -> validateIxNestedST a
  RIxApplyIso _ a -> validateIxNestedST a
  RIxApplyPrism _ a -> validateIxNestedST a
  RIxFromOrd _ e -> validateExprNestedST e
  _ -> Right ()

validateNodeNestedST :: RawNode i a -> Either STValidationError ()
validateNodeNestedST = \case
  NFor _ _ _ b -> validateExprNestedST b
  NRunST _ _ prog -> validateSTProgram prog
  NRunSTOut _ call _ -> validateSTStmts False IS.empty (smcStmts call)
  NReindex _ _ n -> validateNodeNestedST n
  NAnnotate _ _ n -> validateNodeNestedST n
  _ -> Right ()

assertValidSTStmts :: String -> [STStmt] -> ()
assertValidSTStmts ctx stms =
  case validateSTStmts False IS.empty stms of
    Right () -> ()
    Left err -> error (ctx <> ": invalid TensorST IR: " <> show err)

assertValidSTScalarProgram :: String -> STProgram (RawExpr a) -> ()
assertValidSTScalarProgram ctx prog =
  case validateSTScalarProgram prog of
    Right () -> ()
    Left err -> error (ctx <> ": invalid TensorST scalar IR: " <> show err)

-- | Heterogeneous list of output @(shape, frozen MTab ID)@ specifications for a
-- multi-output 'NRunSTOut' call.
data STOutSpecs (outs :: [(IxKind, K.Type)]) where
  STONil :: STOutSpecs '[]
  STOCons :: (TensorScalar a) => !(SIx i) -> !Int -> !(STOutSpecs rest) -> STOutSpecs ('(i, a) ': rest)

stOutSpecsShapes :: STOutSpecs outs -> HShapes outs
stOutSpecsShapes STONil = HSNil
stOutSpecsShapes (STOCons sh _ rest) = HSCons sh (stOutSpecsShapes rest)

stOutSpecsIds :: STOutSpecs outs -> [Int]
stOutSpecsIds STONil = []
stOutSpecsIds (STOCons _ rid rest) = rid : stOutSpecsIds rest

stOutSpecsDigest :: STOutSpecs outs -> [BS.ByteString]
stOutSpecsDigest STONil = []
stOutSpecsDigest (STOCons sh rid rest) = sixDigest sh : encInt rid : stOutSpecsDigest rest

-- | Shared multi-output 'TensorST' call referenced by sibling 'NRunSTOut'
-- projections (executes once and freezes all output 'MTab's in a single pass).
data STMultiCall (outs :: [(IxKind, K.Type)]) = STMultiCall
  { smcDigest :: !Digest,
    smcStmts :: ![STStmt],
    smcOuts :: !(STOutSpecs outs)
  }

mkSTMultiCall :: [STStmt] -> STOutSpecs outs -> STMultiCall outs
mkSTMultiCall stms outs =
  STMultiCall
    { smcDigest = mkIRDigest "STMulti" (stOutSpecsDigest outs) (map stStmtDigest stms),
      smcStmts = stms,
      smcOuts = outs
    }

stMultiOutDigest :: Digest -> Int -> Digest
stMultiOutDigest callD idx = mkIRDigest "STOut" [encInt idx] [callD]

stMultiAllOutDigests :: STMultiCall outs -> [Digest]
stMultiAllOutDigests call = go 0 (smcOuts call)
  where
    go :: Int -> STOutSpecs os -> [Digest]
    go _ STONil = []
    go k (STOCons _ _ rest) = stMultiOutDigest (smcDigest call) k : go (k + 1) rest

-- | Write-only statements inside a Dex-style commutative-monoid 'RunAccum'.
data AccumStmt (i :: IxKind) (a :: K.Type) where
  AccumWrite :: !(IxExpr i) -> !(RawExpr a) -> AccumStmt i a
  AccumParFor :: !(SIx j) -> !Int -> ![AccumStmt i a] -> AccumStmt i a
  AccumWhen :: !(RawExpr Bool) -> ![AccumStmt i a] -> AccumStmt i a

accumStmtDigest :: AccumStmt i a -> Digest
accumStmtDigest = \case
  AccumWrite ix e -> mkIRDigest "AccW" [] [ixExprDigest ix, rawExprDigest e]
  AccumParFor s v body -> mkIRDigest "AccPF" [sixDigest s, encInt v] (map accumStmtDigest body)
  AccumWhen c body -> mkIRDigest "AccWh" [] (rawExprDigest c : map accumStmtDigest body)

newtype AccumProgram (i :: IxKind) (a :: K.Type) = AccumProgram
  { accumStmts :: [AccumStmt i a]
  }

-- | First-order, Merkle-hashed table IR node (all constructors differentially closed).
data RawNode (i :: IxKind) (a :: K.Type) where
  NInput :: (TensorScalar a) => !Digest -> !Text.Text -> !(SIx i) -> RawNode i a
  NFor :: (TensorScalar a) => !Digest -> !(SIx i) -> !Int -> !(RawExpr a) -> RawNode i a
  NReindex :: (TensorScalar a) => !Digest -> !(IxMorph i j) -> !(RawNode j a) -> RawNode i a
  NScatter ::
    (TensorScalar a) =>
    !Digest ->
    !(MonoidSpec a) ->
    !(SIx i) ->
    !(SIx j) ->
    !Int ->
    !(IxExpr i) ->
    !(RawExpr a) ->
    RawNode i a
  NRunAccum ::
    (TensorScalar a) =>
    !Digest ->
    !(MonoidSpec a) ->
    !(SIx i) ->
    !(AccumProgram i a) ->
    RawNode i a
  NRunST ::
    (TensorScalar a) =>
    !Digest ->
    !(SIx i) ->
    !(STProgram Int) -> -- ^ returns the frozen MTab ID of shape @i@
    RawNode i a
  NRunSTOut ::
    (TensorScalar a) =>
    !Digest ->
    !(STMultiCall outs) ->
    !(OutIdx outs i a) ->
    RawNode i a
  NScan ::
    (TensorScalar a) =>
    !Digest ->
    !(SIx i) ->
    !(RawExpr a) -> -- ^ initial carry state
    !(RawNode i a) -> -- ^ input sequence table
    !Int -> -- ^ carry variable ID
    !Int -> -- ^ element variable ID
    !(RawExpr a) -> -- ^ step body returning next carry (= output at i)
    RawNode i a
  NAssocScan ::
    (TensorScalar a) =>
    !Digest ->
    !(MonoidSpec a) ->
    !(SIx i) ->
    !(RawNode i a) ->
    RawNode i a
  NContract ::
    (TensorScalar a) =>
    !Digest ->
    !(SomeSemiring a) ->
    !(ContractSpec i a) ->
    RawNode i a
  NKernelPrim ::
    (TensorScalar a) =>
    !Digest ->
    !(KernelCall inSpecs outSpecs) ->
    !(OutIdx outSpecs i a) ->
    RawNode i a
  NIterate ::
    (TensorScalar a) =>
    !Digest ->
    !(SIx steps) ->
    !(HNodeArgs ctxSpecs) ->
    !(SIx st) ->
    !(SIx diag) ->
    !(RawNode st a) ->
    !(RawNode (IxSum st diag) a) ->
    RawNode (IxSum st (IxProd steps diag)) a
  NAnnotate ::
    (TensorScalar a) =>
    !Digest ->
    !PrimAttrMap ->
    !(RawNode i a) ->
    RawNode i a

rawNodeDigest :: RawNode i a -> Digest
rawNodeDigest = \case
  NInput d _ _ -> d
  NFor d _ _ _ -> d
  NReindex d _ _ -> d
  NScatter d _ _ _ _ _ _ -> d
  NRunAccum d _ _ _ -> d
  NRunST d _ _ -> d
  NRunSTOut d _ _ -> d
  NScan d _ _ _ _ _ _ -> d
  NAssocScan d _ _ _ -> d
  NContract d _ _ -> d
  NKernelPrim d _ _ -> d
  NIterate d _ _ _ _ _ _ -> d
  NAnnotate d _ _ -> d

rawNodeShape :: RawNode i a -> SIx i
rawNodeShape = \case
  NInput _ _ s -> s
  NFor _ s _ _ -> s
  NReindex _ m _ -> morphSrc m
  NScatter _ _ s _ _ _ _ -> s
  NRunAccum _ _ s _ -> s
  NRunST _ s _ -> s
  NRunSTOut _ call idx -> outIdxShape (stOutSpecsShapes (smcOuts call)) idx
  NScan _ s _ _ _ _ _ -> s
  NAssocScan _ _ s _ -> s
  NContract _ _ cs -> csOutShape cs
  NKernelPrim _ call idx -> outIdxShape (kpOutShapes (kcSpec call)) idx
  NIterate _ steps _ st diag _ _ -> SIxSum st (SIxProd steps diag)
  NAnnotate _ _ n -> rawNodeShape n

newtype TNode (i :: IxKind) (a :: K.Type) = TNode {unTNode :: Int -> RawNode i a}

buildNode :: TNode i a -> RawNode i a
buildNode (TNode f) = f 0

liftRawNode :: RawNode i a -> TNode i a
liftRawNode n = TNode (const n)

--------------------------------------------------------------------------------
-- 5. Representable Surface Table (`Tab i a`)
--------------------------------------------------------------------------------

-- | Purely functional Dex-style table @i => a@.
--
-- Forms a genuine 'Functor', 'Applicative', 'Distributive', and 'Representable'
-- functor! All elementwise maps, zips, and indexing fuse automatically via
-- β-reduction.
data Tab (i :: IxKind) a = Tab
  { tabShape :: !(SIx i),
    tabIndex :: IxExpr i -> a
  }
  deriving stock (Functor)

-- | Arbitrary-rank N-dimensional tensor table synonym indexed by @Ix ds@,
-- supporting mixed static ('Sta') and dynamic ('Dyn') axes, e.g.
-- @TensorTab [Sta 5, Sta 6, Dyn "n"] (Expr Double)@.
type TensorTab (ds :: [Dim]) a = Tab (DimsToIx ds) a

-- | Rank-0 (scalar) table synonym, matching @TensorTab '[]@.
type ScalarTab a = TensorTab '[] a

-- | Rank-1 (vector) static table synonym, matching @TensorTab '[Sta n]@.
type VectorTab (n :: Nat) a = TensorTab '[Sta n] a

-- | Rank-2 (matrix) static table synonym, matching @TensorTab '[Sta n, Sta m]@.
type MatrixTab (n :: Nat) (m :: Nat) a = TensorTab '[Sta n, Sta m] a

-- | Rank-3 static tensor table synonym (right-nested to match 'DimsToIx').
type Tensor3Tab (d1 :: Nat) (d2 :: Nat) (d3 :: Nat) a =
  TensorTab '[Sta d1, Sta d2, Sta d3] a

-- | Rank-4 static tensor table synonym (right-nested to match 'DimsToIx').
type Tensor4Tab (d1 :: Nat) (d2 :: Nat) (d3 :: Nat) (d4 :: Nat) a =
  TensorTab '[Sta d1, Sta d2, Sta d3, Sta d4] a

-- | Rank-5 static tensor table synonym (right-nested to match 'DimsToIx').
type Tensor5Tab (d1 :: Nat) (d2 :: Nat) (d3 :: Nat) (d4 :: Nat) (d5 :: Nat) a =
  TensorTab '[Sta d1, Sta d2, Sta d3, Sta d4, Sta d5] a

-- | Rank-6 static tensor table synonym (right-nested to match 'DimsToIx').
type Tensor6Tab (d1 :: Nat) (d2 :: Nat) (d3 :: Nat) (d4 :: Nat) (d5 :: Nat) (d6 :: Nat) a =
  TensorTab '[Sta d1, Sta d2, Sta d3, Sta d4, Sta d5, Sta d6] a

-- | Rank-7 static tensor table synonym (right-nested to match 'DimsToIx').
type Tensor7Tab (d1 :: Nat) (d2 :: Nat) (d3 :: Nat) (d4 :: Nat) (d5 :: Nat) (d6 :: Nat) (d7 :: Nat) a =
  TensorTab '[Sta d1, Sta d2, Sta d3, Sta d4, Sta d5, Sta d6, Sta d7] a

-- | Rank-8 static tensor table synonym (right-nested to match 'DimsToIx').
type Tensor8Tab (d1 :: Nat) (d2 :: Nat) (d3 :: Nat) (d4 :: Nat) (d5 :: Nat) (d6 :: Nat) (d7 :: Nat) (d8 :: Nat) a =
  TensorTab '[Sta d1, Sta d2, Sta d3, Sta d4, Sta d5, Sta d6, Sta d7, Sta d8] a

-- | Rank-9 static tensor table synonym (right-nested to match 'DimsToIx').
type Tensor9Tab (d1 :: Nat) (d2 :: Nat) (d3 :: Nat) (d4 :: Nat) (d5 :: Nat) (d6 :: Nat) (d7 :: Nat) (d8 :: Nat) (d9 :: Nat) a =
  TensorTab '[Sta d1, Sta d2, Sta d3, Sta d4, Sta d5, Sta d6, Sta d7, Sta d8, Sta d9] a

instance (IxSet i) => Applicative (Tab i) where
  pure x = Tab (six @i) (const x)
  Tab s f <*> Tab _ g = Tab s (\ix -> f ix (g ix))

instance (IxSet i) => Distributive (Tab i) where
  distribute = distributeRep

instance (IxSet i) => Representable (Tab i) where
  type Rep (Tab i) = IxExpr i
  tabulate = Tab (six @i)
  index = tabIndex

instance (TensorScalar a, Num a, Show a) => Num (Expr a) where
  fromInteger n = ExprConst (mkLit (fromInteger n))
  (+) = mapExpr2 (mkBinOp BAdd)
  (-) = mapExpr2 (mkBinOp BSub)
  (*) = mapExpr2 (mkBinOp BMul)
  negate = mapExpr1 (mkUnOp UNeg)
  abs = mapExpr1 (mkUnOp UAbs)
  signum = mapExpr1 (mkUnOp USignum)

instance (TensorScalar a, Fractional a, Show a) => Fractional (Expr a) where
  fromRational q = ExprConst (mkLit (fromRational q))
  (/) = mapExpr2 (mkBinOp BDiv)
  recip = mapExpr1 (mkUnOp URecip)

instance (TensorScalar a, Floating a, Show a) => Floating (Expr a) where
  pi = ExprConst (mkLit pi)
  exp = mapExpr1 (mkUnOp UExp)
  log = mapExpr1 (mkUnOp ULog)
  sqrt = mapExpr1 (mkUnOp USqrt)
  (**) = mapExpr2 (mkBinOp BPow)
  sin = mapExpr1 (mkUnOp USin)
  cos = mapExpr1 (mkUnOp UCos)
  tan = mapExpr1 (mkUnOp UTan)
  asin = mapExpr1 (mkUnOp UAsin)
  acos = mapExpr1 (mkUnOp UAcos)
  atan = mapExpr1 (mkUnOp UAtan)
  sinh = mapExpr1 (mkUnOp USinh)
  cosh = mapExpr1 (mkUnOp UCosh)
  tanh = mapExpr1 (mkUnOp UTanh)
  asinh = mapExpr1 (mkUnOp UAsinh)
  acosh = mapExpr1 (mkUnOp UAcosh)
  atanh = mapExpr1 (mkUnOp UAtanh)

instance (TensorScalar a, Num a, Show a) => Conjugate (Expr a) where
  conjugate = mapExpr1 (mkUnOp UConj)

letTabProbeLevel :: Int
letTabProbeLevel = 100000

-- | Derive a deterministic, collision-free variable-ID base in
-- @[1_000_000 .. 1_000_000 + 2^32 * 1024)@ from a closed node's SHA-256
-- 'Digest', so every closed table builds ONCE into a single canonical
-- 'RawNode' whose internal loop\/let IDs never collide with outer 'forIx'
-- scopes (levels @0..99_999@) or other tables during 'OptILP' fusion.
digestBaseLevel :: Digest -> Int
digestBaseLevel dig =
  let bs = getDigest dig
      b i = fromIntegral (BS.index bs i) :: Int
      h32 =
        if BS.length bs >= 4
          then b 0 + b 1 * 256 + b 2 * 65536 + b 3 * 16777216
          else 0
   in 1000000 + h32 * 1024

-- | Check whether a 'RawNode' built at 'letTabProbeLevel' has zero free
-- enclosing index, scalar, or 'TensorST' variables (memoized by 'Digest').
nodeIsClosed :: RawNode i a -> Bool
nodeIsClosed root =
  let (freeIx, freeSc, hasST) = evalState (goNode root) (Map.empty, Map.empty)
   in IS.null freeIx && IS.null freeSc && not hasST
  where
    emptyFV = (IS.empty, IS.empty, False)
    mergeFV (a1, b1, c1) (a2, b2, c2) = (IS.union a1 a2, IS.union b1 b2, c1 || c2)
    delIx v (a, b, c) = (IS.delete v a, b, c)
    delSc v (a, b, c) = (a, IS.delete v b, c)

    goIx :: IxExpr k -> State (Map.Map Digest (IS.IntSet, IS.IntSet, Bool), Map.Map Digest (IS.IntSet, IS.IntSet, Bool)) (IS.IntSet, IS.IntSet, Bool)
    goIx = \case
      RIxVar v _ -> pure (IS.singleton v, IS.empty, False)
      RIxConst {} -> pure emptyFV
      RIxPair a b -> mergeFV <$> goIx a <*> goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goExpr e

    goExpr :: RawExpr b -> State (Map.Map Digest (IS.IntSet, IS.IntSet, Bool), Map.Map Digest (IS.IntSet, IS.IntSet, Bool)) (IS.IntSet, IS.IntSet, Bool)
    goExpr expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig . fst)
      case mHit of
        Just r -> pure r
        Nothing -> do
          res <- case expr of
            ELit {} -> pure emptyFV
            EScalarVar _ v _ -> pure (IS.empty, IS.singleton v, False)
            EOrd _ ix -> goIx ix
            EShapeSize {} -> pure emptyFV
            EUnOp _ _ x -> goExpr x
            EBinOp _ _ x y -> mergeFV <$> goExpr x <*> goExpr y
            ECmp _ _ x y -> mergeFV <$> goExpr x <*> goExpr y
            ESelect _ c t f -> mergeFV <$> goExpr c <*> (mergeFV <$> goExpr t <*> goExpr f)
            EIf _ c t f -> mergeFV <$> goExpr c <*> (mergeFV <$> goExpr t <*> goExpr f)
            ELet _ v rhs body -> mergeFV <$> goExpr rhs <*> (delSc v <$> goExpr body)
            ECast _ x -> goExpr x
            ERealPart _ x -> goExpr x
            EImagPart _ x -> goExpr x
            EMkComplex _ r i -> mergeFV <$> goExpr r <*> goExpr i
            EIndex _ n ix -> mergeFV <$> goNode n <*> goIx ix
            EReduce _ _ _ v body -> delIx v <$> goExpr body
            EScalarPrim _ _ args -> goHExprs args
            EAnnotate _ _ x -> goExpr x
            EReadSTRef {} -> pure (IS.empty, IS.empty, True)
            EReadMTab _ _ _ ix -> mergeFV (IS.empty, IS.empty, True) <$> goIx ix
            ERunSTScalar _ (STProgram stms r) -> goSTBlock stms (Just r)
            EGuardedAffine _ _ ix dv body -> mergeFV <$> goIx ix <*> (delIx dv <$> goExpr body)
          modify' (\(em, nm) -> (Map.insert dig res em, nm))
          pure res

    goHExprs :: HExprArgs ts -> State (Map.Map Digest (IS.IntSet, IS.IntSet, Bool), Map.Map Digest (IS.IntSet, IS.IntSet, Bool)) (IS.IntSet, IS.IntSet, Bool)
    goHExprs HANil = pure emptyFV
    goHExprs (HACons e rest) = mergeFV <$> goExpr e <*> goHExprs rest

    goHNodes :: HNodeArgs specs -> State (Map.Map Digest (IS.IntSet, IS.IntSet, Bool), Map.Map Digest (IS.IntSet, IS.IntSet, Bool)) (IS.IntSet, IS.IntSet, Bool)
    goHNodes HNNil = pure emptyFV
    goHNodes (HNCons n rest) = mergeFV <$> goNode n <*> goHNodes rest

    collectAllSTBinders :: [STStmt] -> (IS.IntSet, IS.IntSet)
    collectAllSTBinders = foldl' go (IS.empty, IS.empty)
      where
        go (br, bm) = \case
          STNewRef rid _ -> (IS.insert rid br, bm)
          STNewMTab tid _ _ -> (br, IS.insert tid bm)
          STFor _ _ body -> let (br', bm') = collectAllSTBinders body in (IS.union br br', IS.union bm bm')
          STParFor _ _ body -> let (br', bm') = collectAllSTBinders body in (IS.union br br', IS.union bm bm')
          STWhile _ body -> let (br', bm') = collectAllSTBinders body in (IS.union br br', IS.union bm bm')
          STWhen _ body -> let (br', bm') = collectAllSTBinders body in (IS.union br br', IS.union bm bm')
          _ -> (br, bm)

    goSTBlock stms mRes =
      let (boundRefs, boundMTabs) = collectAllSTBinders stms
          goSlice :: forall c. STMTabSlice c -> State (Map.Map Digest (IS.IntSet, IS.IntSet, Bool), Map.Map Digest (IS.IntSet, IS.IntSet, Bool)) (IS.IntSet, IS.IntSet, Bool)
          goSlice s =
            mergeFV (IS.empty, IS.empty, not (IS.member (smsTabId s) boundMTabs))
              <$> (foldl mergeFV emptyFV <$> mapM goExpr [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s])
          goST = \case
            STNewRef _ e -> goExpr e
            STWriteRef rid e ->
              mergeFV (IS.empty, IS.empty, not (IS.member rid boundRefs)) <$> goExpr e
            STNewMTab _ _ n -> goNode n
            STWriteMTab tid _ ix e ->
              mergeFV (IS.empty, IS.empty, not (IS.member tid boundMTabs)) <$> (mergeFV <$> goIx ix <*> goExpr e)
            STAtomicAddMTab tid _ ix e ->
              mergeFV (IS.empty, IS.empty, not (IS.member tid boundMTabs)) <$> (mergeFV <$> goIx ix <*> goExpr e)
            STFor _ v body -> delIx v . foldl mergeFV emptyFV <$> mapM goST body
            STWhile c body -> mergeFV <$> goExpr c <*> (foldl mergeFV emptyFV <$> mapM goST body)
            STWhen c body -> mergeFV <$> goExpr c <*> (foldl mergeFV emptyFV <$> mapM goST body)
            STParFor _ v body -> delIx v . foldl mergeFV emptyFV <$> mapM goST body
            STReduce _ _ v body rid ->
              mergeFV (IS.empty, IS.empty, not (IS.member rid boundRefs)) . delIx v <$> goExpr body
            STContractUpdate _ _ sA sB sC _ ->
              foldl mergeFV emptyFV <$> mapM goSlice [sA, sB, sC]
       in do
            sRes <- foldl mergeFV emptyFV <$> mapM goST stms
            rRes <- maybe (pure emptyFV) goExpr mRes
            let (fi, fs, _) = mergeFV sRes rRes
                hasOuterST = anyFreeST boundRefs boundMTabs stms mRes
            pure (fi, fs, hasOuterST)

    anyFreeST :: IS.IntSet -> IS.IntSet -> [STStmt] -> Maybe (RawExpr b) -> Bool
    anyFreeST br bm stms mRes = any chkST stms || maybe False chkE mRes
      where
        chkSlice :: forall c. STMTabSlice c -> Bool
        chkSlice s =
          not (IS.member (smsTabId s) bm)
            || any chkE [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]
        chkST = \case
          STNewRef _ e -> chkE e
          STWriteRef r e -> not (IS.member r br) || chkE e
          STNewMTab {} -> False
          STWriteMTab t _ ix e -> not (IS.member t bm) || chkIx ix || chkE e
          STAtomicAddMTab t _ ix e -> not (IS.member t bm) || chkIx ix || chkE e
          STFor _ _ b -> any chkST b
          STWhile c b -> chkE c || any chkST b
          STWhen c b -> chkE c || any chkST b
          STParFor _ _ b -> any chkST b
          STReduce _ _ _ body rid -> not (IS.member rid br) || chkE body
          STContractUpdate _ _ sA sB sC _ -> chkSlice sA || chkSlice sB || chkSlice sC
        chkIx :: IxExpr k -> Bool
        chkIx = \case
          RIxPair a b -> chkIx a || chkIx b
          RIxFst p -> chkIx p
          RIxSnd p -> chkIx p
          RIxInL _ a -> chkIx a
          RIxInR _ b -> chkIx b
          RIxTag _ a -> chkIx a
          RIxUntag a -> chkIx a
          RIxApplyIso _ a -> chkIx a
          RIxApplyPrism _ a -> chkIx a
          RIxFromOrd _ e -> chkE e
          _ -> False
        chkE :: RawExpr c -> Bool
        chkE = \case
          EOrd _ ix -> chkIx ix
          EUnOp _ _ x -> chkE x
          EBinOp _ _ x y -> chkE x || chkE y
          ECmp _ _ x y -> chkE x || chkE y
          ESelect _ c t f -> chkE c || chkE t || chkE f
          EIf _ c t f -> chkE c || chkE t || chkE f
          ELet _ _ rhs body -> chkE rhs || chkE body
          ECast _ x -> chkE x
          ERealPart _ x -> chkE x
          EImagPart _ x -> chkE x
          EMkComplex _ r i -> chkE r || chkE i
          EIndex _ _ ix -> chkIx ix
          EReduce _ _ _ _ body -> chkE body
          EScalarPrim _ _ args -> chkH args
          EAnnotate _ _ x -> chkE x
          EReadSTRef _ r -> not (IS.member r br)
          EReadMTab _ t _ ix -> not (IS.member t bm) || chkIx ix
          ERunSTScalar {} -> False
          EGuardedAffine _ _ ix _ body -> chkIx ix || chkE body
          _ -> False
        chkH :: HExprArgs ts -> Bool
        chkH HANil = False
        chkH (HACons e rest) = chkE e || chkH rest

    goAcc = \case
      AccumWrite ix e -> mergeFV <$> goIx ix <*> goExpr e
      AccumParFor _ v body -> delIx v . foldl mergeFV emptyFV <$> mapM goAcc body
      AccumWhen c body -> mergeFV <$> goExpr c <*> (foldl mergeFV emptyFV <$> mapM goAcc body)

    goNode :: RawNode j b -> State (Map.Map Digest (IS.IntSet, IS.IntSet, Bool), Map.Map Digest (IS.IntSet, IS.IntSet, Bool)) (IS.IntSet, IS.IntSet, Bool)
    goNode node = do
      let dig = rawNodeDigest node
      mHit <- gets (Map.lookup dig . snd)
      case mHit of
        Just r -> pure r
        Nothing -> do
          res <- case node of
            NInput {} -> pure emptyFV
            NFor _ _ v body -> delIx v <$> goExpr body
            NReindex _ _ inner -> goNode inner
            NScatter _ _ _ _ v dstIx valE -> delIx v <$> (mergeFV <$> goIx dstIx <*> goExpr valE)
            NRunAccum _ _ _ (AccumProgram stms) -> foldl mergeFV emptyFV <$> mapM goAcc stms
            NRunST _ _ (STProgram stms _) -> goSTBlock stms (Nothing :: Maybe (RawExpr Int64))
            NRunSTOut _ call _ -> goSTBlock (smcStmts call) (Nothing :: Maybe (RawExpr Int64))
            NScan _ _ initE xs cv xv stepE ->
              mergeFV <$> goExpr initE <*> (mergeFV <$> goNode xs <*> (delSc cv . delSc xv <$> goExpr stepE))
            NAssocScan _ _ _ xs -> goNode xs
            NContract _ _ spec -> foldl mergeFV emptyFV <$> mapM (\(ContractOperand n _) -> goNode n) (csOperands spec)
            NKernelPrim _ call _ -> goHNodes (kcArgs call)
            NIterate _ _ ctxs _ _ initN stepBody ->
              mergeFV <$> goHNodes ctxs <*> (mergeFV <$> goNode initN <*> goNode stepBody)
            NAnnotate _ _ inner -> goNode inner
          modify' (\(em, nm) -> (em, Map.insert dig res nm))
          pure res

-- | Memoize a closed 'TNode' once into a single canonical 'RawNode' at its
-- deterministic SHA-256 variable-ID base; open 'TNode's remain level-indexed.
memoClosedNode :: (TensorScalar a) => TNode i a -> Either (RawNode i a) (Int -> RawNode i a)
memoClosedNode (TNode mkN) =
  let probed = mkN letTabProbeLevel
   in if nodeIsClosed probed
        then
          let !base = digestBaseLevel (rawNodeDigest probed)
              !raw = mkN base
           in Left raw
        else Right mkN

fromNode :: (TensorScalar a) => TNode i a -> Tab i (Expr a)
fromNode tn =
  case memoClosedNode tn of
    Left raw -> Tab (rawNodeShape raw) (\ix -> ExprConst (mkIndex raw ix))
    Right mkN ->
      let !mkNMemo = memoInt mkN
       in Tab (rawNodeShape (mkNMemo 0)) (\ix -> mkExprOpen (\lvl -> mkIndex (mkNMemo lvl) ix))

-- | Materialize a 'Tab' into a shareable 'TNode' IR node (with automatic
-- η-contraction: @forIx (\\i -> n ! i) === n@).
materialize :: (TensorScalar a) => Tab i (Expr a) -> TNode i a
materialize (Tab sh f) = TNode $ \lvl ->
  let body = unExpr (f (RIxVar lvl sh)) (lvl + 1)
   in case body of
        EIndex _ inner (RIxVar v s')
          | v == lvl, Just Refl <- eqSIx sh s' ->
              inner
        _ -> mkFor sh lvl body

--------------------------------------------------------------------------------
-- 6. Smart Constructors (Merkle-Hashed & Locally Simplifying)
--------------------------------------------------------------------------------

mkLit :: forall a. (TensorScalar a, Show a) => a -> RawExpr a
mkLit x = ELit (mkIRDigest "Lit" [encText (scalarName (Proxy @a)), encText (Text.pack (show x))] []) x

mkScalarVar :: forall a. (TensorScalar a) => Int -> Text.Text -> RawExpr a
mkScalarVar vid nm = EScalarVar (mkIRDigest "SVar" [encInt vid, encText nm, encText (scalarName (Proxy @a))] []) vid nm

mkOrd :: IxExpr i -> RawExpr Int64
mkOrd ix = EOrd (mkIRDigest "Ord" [] [ixExprDigest ix]) ix

mkShapeSize :: SIx i -> RawExpr Int64
mkShapeSize sh = EShapeSize (mkIRDigest "ShSz" [sixDigest sh] []) sh

mkUnOp :: forall a. (TensorScalar a) => ScalarUnOp a -> RawExpr a -> RawExpr a
mkUnOp op x =
  case (op, x) of
    (UNot, ELit _ b) -> mkLit (not b)
    (UNot, EUnOp _ UNot inner) -> inner
    (UNeg, EUnOp _ UNeg inner) -> inner
    (UNeg, ELit _ v)
      | Just Refl <- eqT @a @Int64, v /= minBound -> mkLit (negate v)
      | Just Refl <- eqT @a @Int32, v /= minBound -> mkLit (negate v)
      | Just Refl <- eqT @a @Word64 -> mkLit (negate v)
      | Just Refl <- eqT @a @Word32 -> mkLit (negate v)
      | Just Refl <- eqT @a @Double, not (isNaN v) -> mkLit (negate v)
      | Just Refl <- eqT @a @Float, not (isNaN v) -> mkLit (negate v)
    _ -> EUnOp (mkIRDigest "UnOp" [unOpTag op, encText (scalarName (Proxy @a))] [rawExprDigest x]) op x

mkBinOp :: forall a. (TensorScalar a) => ScalarBinOp a -> RawExpr a -> RawExpr a -> RawExpr a
mkBinOp op x y =
  let raw = EBinOp (mkIRDigest "BinOp" [binOpTag op, encText (scalarName (Proxy @a))] [rawExprDigest x, rawExprDigest y]) op x y
      isPureSimple :: forall c. RawExpr c -> Bool
      isPureSimple = \case
        ELit {} -> True
        EScalarVar {} -> True
        EOrd {} -> True
        EShapeSize {} -> True
        EUnOp _ _ e -> isPureSimple e
        EBinOp _ _ e1 e2 -> isPureSimple e1 && isPureSimple e2
        ECmp _ _ e1 e2 -> isPureSimple e1 && isPureSimple e2
        ESelect _ c t f -> isPureSimple c && isPureSimple t && isPureSimple f
        EAnnotate _ _ e -> isPureSimple e
        _ -> False
      -- Recognize flat-index roundtrip: k * (e `quot` k) + (e `rem` k) == e
      matchQuotRemAdd :: RawExpr a -> RawExpr a -> Maybe (RawExpr a)
      matchQuotRemAdd a b =
        case (a, b) of
          (EBinOp _ BMul (ELit _ k1) (EBinOp _ BQuot e1 (ELit _ k2)), EBinOp _ BRem e2 (ELit _ k3))
            | k1 == k2 && k2 == k3 && rawExprDigest e1 == rawExprDigest e2 -> Just e1
          (EBinOp _ BMul (EBinOp _ BQuot e1 (ELit _ k2)) (ELit _ k1), EBinOp _ BRem e2 (ELit _ k3))
            | k1 == k2 && k2 == k3 && rawExprDigest e1 == rawExprDigest e2 -> Just e1
          _ -> Nothing
      -- Known non-negative upper bound [0, hi) for integer expressions (Int64).
      int64NonNegLt :: Int64 -> RawExpr Int64 -> Bool
      int64NonNegLt bound = \case
        ELit _ c -> c >= 0 && c < bound
        EOrd _ ix -> maybe False (\sz -> fromIntegral sz <= bound) (sixStaticSize (ixExprShape ix))
        EBinOp _ BRem a (ELit _ m) -> m > 0 && m <= bound && int64NonNeg a
        EAnnotate _ _ e -> int64NonNegLt bound e
        _ -> False
      int64NonNeg :: RawExpr Int64 -> Bool
      int64NonNeg = \case
        ELit _ c -> c >= 0
        EOrd {} -> True
        EShapeSize {} -> True
        EBinOp _ BAdd a b -> int64NonNeg a && int64NonNeg b
        EBinOp _ BMul a b -> int64NonNeg a && int64NonNeg b
        EBinOp _ BQuot a (ELit _ m) -> m > 0 && int64NonNeg a
        EBinOp _ BRem a (ELit _ m) -> m > 0 && int64NonNeg a
        EAnnotate _ _ e -> int64NonNeg e
        _ -> False
      matchMulBy :: Int64 -> RawExpr Int64 -> Maybe (RawExpr Int64)
      matchMulBy s = \case
        EBinOp _ BMul b (ELit _ k) | k == s -> Just b
        EBinOp _ BMul (ELit _ k) b | k == s -> Just b
        EBinOp _ BMul b (ELit _ k) | s > 0 && k > 0 && k `rem` s == 0 -> Just (mkBinOp BMul b (mkLit (k `quot` s)))
        EBinOp _ BMul (ELit _ k) b | s > 0 && k > 0 && k `rem` s == 0 -> Just (mkBinOp BMul (mkLit (k `quot` s)) b)
        _ -> Nothing
   in case op of
        BAnd -> case (x, y) of
          (ELit _ True, _) -> y
          (ELit _ False, _) -> x
          (_, ELit _ True) -> x
          (_, ELit _ False) -> y
          _ | rawExprDigest x == rawExprDigest y && isPureSimple x -> x
          _ -> raw
        BOr -> case (x, y) of
          (ELit _ True, _) -> x
          (ELit _ False, _) -> y
          (_, ELit _ True) -> y
          (_, ELit _ False) -> x
          _ | rawExprDigest x == rawExprDigest y && isPureSimple x -> x
          _ -> raw
        BAdd
          | Just Refl <- eqT @a @Int64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a + b)
                (_, ELit _ 0) -> x
                (ELit _ 0, _) -> y
                (EBinOp _ BSub a b, c) | rawExprDigest b == rawExprDigest c && isPureSimple b -> a
                (c, EBinOp _ BSub a b) | rawExprDigest b == rawExprDigest c && isPureSimple b -> a
                _ -> case matchQuotRemAdd x y of
                  Just e -> e
                  Nothing -> maybe raw id (matchQuotRemAdd y x)
          | Just Refl <- eqT @a @Int32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a + b)
                (_, ELit _ 0) -> x
                (ELit _ 0, _) -> y
                _ -> case matchQuotRemAdd x y of
                  Just e -> e
                  Nothing -> maybe raw id (matchQuotRemAdd y x)
          | Just Refl <- eqT @a @Word64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a + b)
                (_, ELit _ 0) -> x
                (ELit _ 0, _) -> y
                _ -> raw
          | Just Refl <- eqT @a @Word32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a + b)
                (_, ELit _ 0) -> x
                (ELit _ 0, _) -> y
                _ -> raw
          | Just Refl <- eqT @a @Double, ELit _ a <- x, ELit _ b <- y, let r = a + b, not (isNaN r) && not (isInfinite r) -> mkLit r
          | Just Refl <- eqT @a @Float, ELit _ a <- x, ELit _ b <- y, let r = a + b, not (isNaN r) && not (isInfinite r) -> mkLit r
          | otherwise -> raw
        BSub
          | Just Refl <- eqT @a @Int64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a - b)
                (_, ELit _ 0) -> x
                (EBinOp _ BAdd a b, c)
                  | rawExprDigest a == rawExprDigest c && isPureSimple a -> b
                  | rawExprDigest b == rawExprDigest c && isPureSimple b -> a
                (EBinOp _ BSub a b, c)
                  | rawExprDigest a == rawExprDigest c && isPureSimple a -> mkUnOp UNeg b
                _ | rawExprDigest x == rawExprDigest y && isPureSimple x -> mkLit (0 :: Int64)
                _ -> raw
          | Just Refl <- eqT @a @Int32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a - b)
                (_, ELit _ 0) -> x
                _ | rawExprDigest x == rawExprDigest y && isPureSimple x -> mkLit (0 :: Int32)
                _ -> raw
          | Just Refl <- eqT @a @Word64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a - b)
                (_, ELit _ 0) -> x
                _ | rawExprDigest x == rawExprDigest y && isPureSimple x -> mkLit (0 :: Word64)
                _ -> raw
          | Just Refl <- eqT @a @Word32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a - b)
                (_, ELit _ 0) -> x
                _ | rawExprDigest x == rawExprDigest y && isPureSimple x -> mkLit (0 :: Word32)
                _ -> raw
          | Just Refl <- eqT @a @Double, ELit _ a <- x, ELit _ b <- y, let r = a - b, not (isNaN r) && not (isInfinite r) -> mkLit r
          | Just Refl <- eqT @a @Float, ELit _ a <- x, ELit _ b <- y, let r = a - b, not (isNaN r) && not (isInfinite r) -> mkLit r
          | otherwise -> raw
        BMul
          | Just Refl <- eqT @a @Int64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a * b)
                (_, ELit _ 1) -> x
                (ELit _ 1, _) -> y
                (_, ELit _ 0) -> y
                (ELit _ 0, _) -> x
                _ -> raw
          | Just Refl <- eqT @a @Int32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a * b)
                (_, ELit _ 1) -> x
                (ELit _ 1, _) -> y
                (_, ELit _ 0) -> y
                (ELit _ 0, _) -> x
                _ -> raw
          | Just Refl <- eqT @a @Word64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a * b)
                (_, ELit _ 1) -> x
                (ELit _ 1, _) -> y
                (_, ELit _ 0) -> y
                (ELit _ 0, _) -> x
                _ -> raw
          | Just Refl <- eqT @a @Word32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) -> mkLit (a * b)
                (_, ELit _ 1) -> x
                (ELit _ 1, _) -> y
                (_, ELit _ 0) -> y
                (ELit _ 0, _) -> x
                _ -> raw
          | Just Refl <- eqT @a @Double ->
              case (x, y) of
                (ELit _ a, ELit _ b) | let r = a * b, not (isNaN r) && not (isInfinite r) -> mkLit r
                (_, ELit _ 1.0) -> x
                (ELit _ 1.0, _) -> y
                _ -> raw
          | Just Refl <- eqT @a @Float ->
              case (x, y) of
                (ELit _ a, ELit _ b) | let r = a * b, not (isNaN r) && not (isInfinite r) -> mkLit r
                (_, ELit _ 1.0) -> x
                (ELit _ 1.0, _) -> y
                _ -> raw
          | otherwise -> raw
        BDiv
          | Just Refl <- eqT @a @Double ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0, let r = a / b, not (isNaN r) && not (isInfinite r) -> mkLit r
                (_, ELit _ 1.0) -> x
                _ -> raw
          | Just Refl <- eqT @a @Float ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0, let r = a / b, not (isNaN r) && not (isInfinite r) -> mkLit r
                (_, ELit _ 1.0) -> x
                _ -> raw
          | otherwise -> raw
        BQuot
          | Just Refl <- eqT @a @Int64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0 && not (a == minBound && b == -1) -> mkLit (a `quot` b)
                (_, ELit _ 1) -> x
                (_, ELit _ s)
                  | s > 0, int64NonNegLt s x -> mkLit (0 :: Int64)
                  | s > 0, Just b <- matchMulBy s x -> b
                  | s > 0, EBinOp _ BAdd a m <- x, int64NonNegLt s a, Just b <- matchMulBy s m, int64NonNeg b -> b
                  | s > 0, EBinOp _ BAdd m a <- x, int64NonNegLt s a, Just b <- matchMulBy s m, int64NonNeg b -> b
                _ -> raw
          | Just Refl <- eqT @a @Int32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0 && not (a == minBound && b == -1) -> mkLit (a `quot` b)
                (_, ELit _ 1) -> x
                _ -> raw
          | Just Refl <- eqT @a @Word64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0 -> mkLit (a `quot` b)
                (_, ELit _ 1) -> x
                _ -> raw
          | Just Refl <- eqT @a @Word32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0 -> mkLit (a `quot` b)
                (_, ELit _ 1) -> x
                _ -> raw
          | otherwise -> raw
        BRem
          | Just Refl <- eqT @a @Int64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0 && not (a == minBound && b == -1) -> mkLit (a `rem` b)
                (_, ELit _ 1) -> mkLit (0 :: Int64)
                (_, ELit _ s)
                  | s > 0, int64NonNegLt s x -> x
                  | s > 0, Just _ <- matchMulBy s x -> mkLit (0 :: Int64)
                  | s > 0, EBinOp _ BAdd a m <- x, int64NonNegLt s a, Just b <- matchMulBy s m, int64NonNeg b -> a
                  | s > 0, EBinOp _ BAdd m a <- x, int64NonNegLt s a, Just b <- matchMulBy s m, int64NonNeg b -> a
                _ -> raw
          | Just Refl <- eqT @a @Int32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0 && not (a == minBound && b == -1) -> mkLit (a `rem` b)
                (_, ELit _ 1) -> mkLit (0 :: Int32)
                _ -> raw
          | Just Refl <- eqT @a @Word64 ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0 -> mkLit (a `rem` b)
                (_, ELit _ 1) -> mkLit (0 :: Word64)
                _ -> raw
          | Just Refl <- eqT @a @Word32 ->
              case (x, y) of
                (ELit _ a, ELit _ b) | b /= 0 -> mkLit (a `rem` b)
                (_, ELit _ 1) -> mkLit (0 :: Word32)
                _ -> raw
          | otherwise -> raw
        _ -> raw

mkCmp :: forall a. (TensorScalar a, Ord a) => ScalarCmpOp -> RawExpr a -> RawExpr a -> RawExpr Bool
mkCmp op x y =
  let isIntOrBool =
        isJust (eqT @a @Int64)
          || isJust (eqT @a @Int32)
          || isJust (eqT @a @Word64)
          || isJust (eqT @a @Word32)
          || isJust (eqT @a @Bool)
      isPureSimple :: RawExpr a -> Bool
      isPureSimple = \case
        ELit {} -> True
        EScalarVar {} -> True
        EOrd {} -> True
        EShapeSize {} -> True
        EUnOp _ _ e -> isPureSimple e
        EBinOp _ _ e1 e2 -> isPureSimple e1 && isPureSimple e2
        EAnnotate _ _ e -> isPureSimple e
        _ -> False
   in case (x, y) of
        (ELit _ a, ELit _ b) ->
          mkLit $ case op of
            CEq -> a == b
            CNe -> a /= b
            CLt -> a < b
            CLe -> a <= b
            CGt -> a > b
            CGe -> a >= b
        _
          | isIntOrBool && rawExprDigest x == rawExprDigest y && isPureSimple x ->
              mkLit $ case op of
                CEq -> True
                CLe -> True
                CGe -> True
                CNe -> False
                CLt -> False
                CGt -> False
          | otherwise ->
              ECmp (mkIRDigest "Cmp" [cmpOpTag op, encText (scalarName (Proxy @a))] [rawExprDigest x, rawExprDigest y]) op x y

mkSelect :: forall a. (TensorScalar a) => RawExpr Bool -> RawExpr a -> RawExpr a -> RawExpr a
mkSelect c t f =
  case c of
    ELit _ True -> t
    ELit _ False -> f
    _
      | rawExprDigest t == rawExprDigest f -> t
      | Just Refl <- eqT @a @Bool, ELit _ True <- t, ELit _ False <- f -> c
      | Just Refl <- eqT @a @Bool, ELit _ False <- t, ELit _ True <- f -> mkUnOp UNot c
      | ESelect _ c' t1 _ <- t, rawExprDigest c == rawExprDigest c' -> mkSelect c t1 f
      | ESelect _ c' _ f2 <- f, rawExprDigest c == rawExprDigest c' -> mkSelect c t f2
      | otherwise ->
          ESelect (mkIRDigest "Sel" [encText (scalarName (Proxy @a))] [rawExprDigest c, rawExprDigest t, rawExprDigest f]) c t f

mkIf :: forall a. (TensorScalar a) => RawExpr Bool -> RawExpr a -> RawExpr a -> RawExpr a
mkIf c t f =
  case c of
    ELit _ True -> t
    ELit _ False -> f
    _
      | rawExprDigest t == rawExprDigest f -> t
      | EIf _ c' t1 _ <- t, rawExprDigest c == rawExprDigest c' -> mkIf c t1 f
      | EIf _ c' _ f2 <- f, rawExprDigest c == rawExprDigest c' -> mkIf c t f2
      | otherwise ->
          EIf (mkIRDigest "If" [encText (scalarName (Proxy @a))] [rawExprDigest c, rawExprDigest t, rawExprDigest f]) c t f

mkLet :: forall a b. (TensorScalar a, TensorScalar b) => Int -> RawExpr a -> RawExpr b -> RawExpr b
mkLet vid rhs body =
  ELet
    (mkIRDigest "Let" [encInt vid, encText (scalarName (Proxy @a)), encText (scalarName (Proxy @b))] [rawExprDigest rhs, rawExprDigest body])
    vid
    rhs
    body

mkCast :: forall a b. (TensorScalar a, TensorScalar b) => RawExpr a -> RawExpr b
mkCast x = ECast (mkIRDigest "Cast" [encText (scalarName (Proxy @a)), encText (scalarName (Proxy @b))] [rawExprDigest x]) x

mkRealPart :: forall a. (TensorScalar (Complex a), TensorScalar a) => RawExpr (Complex a) -> RawExpr a
mkRealPart x = ERealPart (mkIRDigest "Re" [encText (scalarName (Proxy @a))] [rawExprDigest x]) x

mkImagPart :: forall a. (TensorScalar (Complex a), TensorScalar a) => RawExpr (Complex a) -> RawExpr a
mkImagPart x = EImagPart (mkIRDigest "Im" [encText (scalarName (Proxy @a))] [rawExprDigest x]) x

mkMkComplex :: forall a. (TensorScalar (Complex a), TensorScalar a) => RawExpr a -> RawExpr a -> RawExpr (Complex a)
mkMkComplex r i = EMkComplex (mkIRDigest "MkC" [encText (scalarName (Proxy @a))] [rawExprDigest r, rawExprDigest i]) r i

mkIndex :: forall i a. (TensorScalar a) => RawNode i a -> IxExpr i -> RawExpr a
mkIndex n ix = EIndex (mkIRDigest "Idx" [encText (scalarName (Proxy @a))] [rawNodeDigest n, ixExprDigest ix]) n ix

mkReduce :: forall i a. (TensorScalar a) => MonoidSpec a -> SIx i -> Int -> RawExpr a -> RawExpr a
mkReduce m s v body =
  EReduce (mkIRDigest "Red" [monoidSpecDigest m, sixDigest s, encInt v] [rawExprDigest body]) m s v body

mkScalarPrim :: forall args ret. (TensorScalar ret) => ScalarPrimSpec args ret -> HExprArgs args -> RawExpr ret
mkScalarPrim spec args =
  EScalarPrim (mkIRDigest "SPrim" [encText (spName spec), encText (scalarName (Proxy @ret))] (hExprArgsDigests args)) spec args

annotateAttrImms :: PrimAttrMap -> [BS.ByteString]
annotateAttrImms attrs =
  map encText (primAttrKeys attrs)
    <> maybe [] (\t -> [encText ("tag:" <> t)]) (lookupPrimAttr primTagAttrKey attrs)

mkAnnotateExpr :: (TensorScalar a) => PrimAttrMap -> RawExpr a -> RawExpr a
mkAnnotateExpr attrs e = EAnnotate (mkIRDigest "AnnE" (annotateAttrImms attrs) [rawExprDigest e]) attrs e

mkReadSTRef :: forall a. (TensorScalar a) => Int -> RawExpr a
mkReadSTRef rid =
  EReadSTRef (mkIRDigest "RdRef" [encInt rid, encText (scalarName (Proxy @a))] []) rid

mkReadMTab :: forall i a. (TensorScalar a) => Int -> SIx i -> IxExpr i -> RawExpr a
mkReadMTab tid sh ix =
  EReadMTab (mkIRDigest "RdMT" [encInt tid, sixDigest sh, encText (scalarName (Proxy @a))] [ixExprDigest ix]) tid sh ix

mkRunSTScalar :: (TensorScalar a) => STProgram (RawExpr a) -> RawExpr a
mkRunSTScalar prog =
  ERunSTScalar (mkIRDigest "STSc" [] (map stStmtDigest (stStmts prog) <> [rawExprDigest (stResult prog)])) prog

mkGuardedAffine :: forall i j a. (TensorScalar a) => IxAffine i j -> IxExpr i -> Int -> RawExpr a -> RawExpr a
mkGuardedAffine aff ix dstVar body =
  EGuardedAffine
    (mkIRDigest "GAff" [affineDigest aff, encInt dstVar, encText (scalarName (Proxy @a))] [ixExprDigest ix, rawExprDigest body])
    aff
    ix
    dstVar
    body

mkInput :: forall i a. (TensorScalar a) => Text.Text -> SIx i -> RawNode i a
mkInput nm s = NInput (mkIRDigest "In" [encText nm, sixDigest s, encText (scalarName (Proxy @a))] []) nm s

mkFor :: forall i a. (TensorScalar a) => SIx i -> Int -> RawExpr a -> RawNode i a
mkFor s v body = NFor (mkIRDigest "For" [sixDigest s, encInt v, encText (scalarName (Proxy @a))] [rawExprDigest body]) s v body

mkReindex :: forall i j a. (TensorScalar a) => IxMorph i j -> RawNode j a -> RawNode i a
mkReindex m n = NReindex (mkIRDigest "Reix" [morphDigest m] [rawNodeDigest n]) m n

mkScatter :: forall i j a. (TensorScalar a) => MonoidSpec a -> SIx i -> SIx j -> Int -> IxExpr i -> RawExpr a -> RawNode i a
mkScatter cm si sj v ix val =
  NScatter (mkIRDigest "Scat" [monoidSpecDigest cm, sixDigest si, sixDigest sj, encInt v] [ixExprDigest ix, rawExprDigest val]) cm si sj v ix val

mkRunAccum :: forall i a. (TensorScalar a) => MonoidSpec a -> SIx i -> AccumProgram i a -> RawNode i a
mkRunAccum cm s prog =
  NRunAccum (mkIRDigest "Acc" [monoidSpecDigest cm, sixDigest s] (map accumStmtDigest (accumStmts prog))) cm s prog

mkRunST :: forall i a. (TensorScalar a) => SIx i -> STProgram Int -> RawNode i a
mkRunST s prog =
  NRunST (mkIRDigest "ST" [sixDigest s, encInt (stResult prog)] (map stStmtDigest (stStmts prog))) s prog

mkRunSTOut :: forall outs i a. (TensorScalar a) => STMultiCall outs -> OutIdx outs i a -> RawNode i a
mkRunSTOut call idx =
  NRunSTOut (stMultiOutDigest (smcDigest call) (outIdxInt idx)) call idx

mkScan :: forall i a. (TensorScalar a) => SIx i -> RawExpr a -> RawNode i a -> Int -> Int -> RawExpr a -> RawNode i a
mkScan s initE xs cVar xVar stepE =
  NScan (mkIRDigest "Scan" [sixDigest s, encInt cVar, encInt xVar] [rawExprDigest initE, rawNodeDigest xs, rawExprDigest stepE]) s initE xs cVar xVar stepE

mkAssocScan :: forall i a. (TensorScalar a) => MonoidSpec a -> SIx i -> RawNode i a -> RawNode i a
mkAssocScan m s xs =
  NAssocScan (mkIRDigest "AScan" [monoidSpecDigest m, sixDigest s] [rawNodeDigest xs]) m s xs

mkContract :: forall i a. (TensorScalar a) => SomeSemiring a -> ContractSpec i a -> RawNode i a
mkContract sr spec =
  NContract (mkIRDigest "Cont" [semiringDigest sr] [contractSpecDigest spec]) sr spec

mkKernelPrimOut ::
  forall inSpecs outSpecs i a.
  (TensorScalar a) =>
  KernelCall inSpecs outSpecs ->
  OutIdx outSpecs i a ->
  RawNode i a
mkKernelPrimOut call idx =
  NKernelPrim (kernelOutDigest (kcDigest call) (outIdxInt idx)) call idx

mkKernelPrimNode ::
  forall inSpecs i a.
  (TensorScalar a) =>
  KernelPrimSpec inSpecs '[ '(i, a)] ->
  HNodeArgs inSpecs ->
  RawNode i a
mkKernelPrimNode spec args =
  mkKernelPrimOut (mkKernelCall spec args) OZ

iterStepInputName :: Text.Text
iterStepInputName = "__iter_t"

iterStateInputName :: Text.Text
iterStateInputName = "__iter_st"

iterCtxInputName :: Int -> Text.Text
iterCtxInputName k = "__iter_ctx_" <> Text.pack (show k)

mkIterate ::
  forall steps ctxSpecs st diag a.
  (TensorScalar a) =>
  SIx steps ->
  HNodeArgs ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode st a ->
  RawNode (IxSum st diag) a ->
  RawNode (IxSum st (IxProd steps diag)) a
mkIterate steps ctxs st diag initN stepBody =
  NIterate
    ( mkIRDigest
        "Iter"
        [sixDigest steps, sixDigest st, sixDigest diag, encText (scalarName (Proxy @a))]
        (rawNodeDigest initN : rawNodeDigest stepBody : hNodeArgsDigests ctxs)
    )
    steps
    ctxs
    st
    diag
    initN
    stepBody

mkAnnotateNode :: (TensorScalar a) => PrimAttrMap -> RawNode i a -> RawNode i a
mkAnnotateNode attrs n = NAnnotate (mkIRDigest "AnnN" (annotateAttrImms attrs) [rawNodeDigest n]) attrs n

--------------------------------------------------------------------------------
-- 7. Monoid Fast-Path Classifier, Built-in Wrapper Instances & `TensorCarrier`
--------------------------------------------------------------------------------

peelAnnE :: RawExpr a -> RawExpr a
peelAnnE (EAnnotate _ _ e) = peelAnnE e
peelAnnE e = e

hasAnnTag :: Text.Text -> RawExpr a -> Bool
hasAnnTag want (EAnnotate _ attrs inner) =
  lookupPrimAttr primTagAttrKey attrs == Just want || hasAnnTag want inner
hasAnnTag _ _ = False

isSVar :: Int -> RawExpr a -> Bool
isSVar vid expr =
  case peelAnnE expr of
    EScalarVar _ v _ -> v == vid
    _ -> False

isUnorderedVarPair :: Int -> Int -> RawExpr a -> RawExpr a -> Bool
isUnorderedVarPair vL vR a b =
  (isSVar vL a && isSVar vR b) || (isSVar vR a && isSVar vL b)

isZeroRawLit :: forall a. (TensorScalar a) => RawExpr a -> Bool
isZeroRawLit expr =
  case peelAnnE expr of
    ELit _ v
      | Just Refl <- eqT @a @Float -> v == 0
      | Just Refl <- eqT @a @Double -> v == 0
      | Just Refl <- eqT @a @Int32 -> v == 0
      | Just Refl <- eqT @a @Int64 -> v == 0
      | Just Refl <- eqT @a @Word32 -> v == 0
      | Just Refl <- eqT @a @Word64 -> v == 0
      | Just Refl <- eqT @a @(Complex Float) -> v == 0
      | Just Refl <- eqT @a @(Complex Double) -> v == 0
    _ -> False

isOneRawLit :: forall a. (TensorScalar a) => RawExpr a -> Bool
isOneRawLit expr =
  case peelAnnE expr of
    ELit _ v
      | Just Refl <- eqT @a @Float -> v == 1
      | Just Refl <- eqT @a @Double -> v == 1
      | Just Refl <- eqT @a @Int32 -> v == 1
      | Just Refl <- eqT @a @Int64 -> v == 1
      | Just Refl <- eqT @a @Word32 -> v == 1
      | Just Refl <- eqT @a @Word64 -> v == 1
      | Just Refl <- eqT @a @(Complex Float) -> v == 1
      | Just Refl <- eqT @a @(Complex Double) -> v == 1
    _ -> False

isPosFloatDivZero :: forall a. (TensorScalar a) => RawExpr a -> Bool
isPosFloatDivZero expr =
  case peelAnnE expr of
    EBinOp _ BDiv numE denE
      | Just Refl <- eqT @a @Float, ELit _ n <- peelAnnE numE, ELit _ d <- peelAnnE denE -> n > 0 && d == 0
      | Just Refl <- eqT @a @Double, ELit _ n <- peelAnnE numE, ELit _ d <- peelAnnE denE -> n > 0 && d == 0
    _ -> False

isNegFloatDivZero :: forall a. (TensorScalar a) => RawExpr a -> Bool
isNegFloatDivZero expr =
  case peelAnnE expr of
    EUnOp _ UNeg inner -> isPosFloatDivZero inner
    EBinOp _ BDiv numE denE
      | Just Refl <- eqT @a @Float, ELit _ n <- peelAnnE numE, ELit _ d <- peelAnnE denE -> n < 0 && d == 0
      | Just Refl <- eqT @a @Double, ELit _ n <- peelAnnE numE, ELit _ d <- peelAnnE denE -> n < 0 && d == 0
    _ -> False

isMinIdRawLit :: forall a. (TensorScalar a) => RawExpr a -> Bool
isMinIdRawLit expr =
  case peelAnnE expr of
    ELit _ v -> Just v == scalarMinIdentity (Proxy @a)
    e -> isNegFloatDivZero e

isMaxIdRawLit :: forall a. (TensorScalar a) => RawExpr a -> Bool
isMaxIdRawLit expr =
  case peelAnnE expr of
    ELit _ v -> Just v == scalarMaxIdentity (Proxy @a)
    e -> isPosFloatDivZero e

matchMaxVars :: Int -> Int -> RawExpr a -> Bool
matchMaxVars vL vR expr =
  let chk c t f =
        case peelAnnE c of
          ECmp _ op a b
            | op `elem` [CGt, CGe] ->
                (isSVar vL a && isSVar vR b && isSVar vL t && isSVar vR f)
                  || (isSVar vR a && isSVar vL b && isSVar vR t && isSVar vL f)
            | op `elem` [CLt, CLe] ->
                (isSVar vL a && isSVar vR b && isSVar vR t && isSVar vL f)
                  || (isSVar vR a && isSVar vL b && isSVar vL t && isSVar vR f)
          _ -> False
   in case peelAnnE expr of
        ESelect _ c t f -> chk c t f
        EIf _ c t f -> chk c t f
        _ -> False

matchMinVars :: Int -> Int -> RawExpr a -> Bool
matchMinVars vL vR expr =
  let chk c t f =
        case peelAnnE c of
          ECmp _ op a b
            | op `elem` [CLt, CLe] ->
                (isSVar vL a && isSVar vR b && isSVar vL t && isSVar vR f)
                  || (isSVar vR a && isSVar vL b && isSVar vR t && isSVar vL f)
            | op `elem` [CGt, CGe] ->
                (isSVar vL a && isSVar vR b && isSVar vR t && isSVar vL f)
                  || (isSVar vR a && isSVar vL b && isSVar vL t && isSVar vR f)
          _ -> False
   in case peelAnnE expr of
        ESelect _ c t f -> chk c t f
        EIf _ c t f -> chk c t f
        _ -> False

matchXorVars :: Int -> Int -> RawExpr Bool -> Bool
matchXorVars vL vR expr =
  case peelAnnE expr of
    ECmp _ CNe a b -> isUnorderedVarPair vL vR a b
    EBinOp _ BAnd lhs rhs ->
      case (peelAnnE lhs, peelAnnE rhs) of
        (EBinOp _ BOr a1 b1, EUnOp _ UNot inner)
          | EBinOp _ BAnd a2 b2 <- peelAnnE inner ->
              isUnorderedVarPair vL vR a1 b1 && isUnorderedVarPair vL vR a2 b2
        _ -> False
    _ -> False

classifyMonoidFastKind :: forall a. (TensorScalar a) => RawExpr a -> Int -> Int -> RawExpr a -> MonoidFastKind
classifyMonoidFastKind emptyE vL vR combE
  | isMinIdRawLit emptyE && hasAnnTag "monoid:logaddexp" combE = MonoidFastLogAddExp
  | isZeroRawLit emptyE,
    EBinOp _ BAdd a b <- peelAnnE combE,
    isUnorderedVarPair vL vR a b =
      MonoidFastAdd
  | isOneRawLit emptyE,
    EBinOp _ BMul a b <- peelAnnE combE,
    isUnorderedVarPair vL vR a b =
      MonoidFastMul
  | isMinIdRawLit emptyE && matchMaxVars vL vR combE = MonoidFastMax
  | isMaxIdRawLit emptyE && matchMinVars vL vR combE = MonoidFastMin
  | Just Refl <- eqT @a @Bool =
      case peelAnnE emptyE of
        ELit _ True
          | EBinOp _ BAnd a b <- peelAnnE combE, isUnorderedVarPair vL vR a b -> MonoidFastAnd
        ELit _ False
          | EBinOp _ BOr a b <- peelAnnE combE, isUnorderedVarPair vL vR a b -> MonoidFastOr
          | matchXorVars vL vR combE -> MonoidFastXor
        _ -> MonoidFastCustom
  | otherwise = MonoidFastCustom

countScalarVarUses :: Int -> RawExpr b -> Int
countScalarVarUses target = goE
  where
    goIx :: IxExpr k -> Int
    goIx = \case
      RIxPair a b -> goIx a + goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e
      _ -> 0

    goH :: HExprArgs ts -> Int
    goH HANil = 0
    goH (HACons e rest) = goE e + goH rest

    goE :: forall c. RawExpr c -> Int
    goE = \case
      EScalarVar _ v _ -> if v == target then 1 else 0
      EOrd _ ix -> goIx ix
      EUnOp _ _ x -> goE x
      EBinOp _ _ x y -> goE x + goE y
      ECmp _ _ x y -> goE x + goE y
      ESelect _ c t f -> goE c + goE t + goE f
      EIf _ c t f -> goE c + goE t + goE f
      ELet _ v rhs body -> goE rhs + (if v == target then 0 else goE body)
      ECast _ x -> goE x
      ERealPart _ x -> goE x
      EImagPart _ x -> goE x
      EMkComplex _ r i -> goE r + goE i
      EIndex _ _ ix -> goIx ix
      EReduce _ _ _ _ body -> goE body
      EScalarPrim _ _ args -> goH args
      EAnnotate _ _ x -> goE x
      EReadMTab _ _ _ ix -> goIx ix
      EGuardedAffine _ _ ix _ body -> goIx ix + goE body
      _ -> 0

mkMonoidSpecWithKind ::
  forall a.
  (TensorScalar a) =>
  MonoidFastKind ->
  RawExpr a ->
  Int ->
  Int ->
  RawExpr a ->
  MonoidSpec a
mkMonoidSpecWithKind fk emptyE vL vR combE =
  MonoidSpec
    { msDigest =
        mkIRDigest
          "MonSpec"
          [encText (scalarName (Proxy @a)), encInt vL, encInt vR, encInt (fromEnum fk)]
          [rawExprDigest emptyE, rawExprDigest combE],
      msEmpty = emptyE,
      msLhsVar = vL,
      msRhsVar = vR,
      msCombine = combE,
      msShareLhs = countScalarVarUses vL combE > 1,
      msShareRhs = countScalarVarUses vR combE > 1,
      msFastKind = fk
    }

mkMonoidSpec :: forall a. (TensorScalar a) => RawExpr a -> Int -> Int -> RawExpr a -> MonoidSpec a
mkMonoidSpec emptyE vL vR combE =
  mkMonoidSpecWithKind (classifyMonoidFastKind emptyE vL vR combE) emptyE vL vR combE

-- | Numerically stable staged @log(exp(a) + exp(b))@ handling @-Infinity@
-- identities safely across all backends and automatic differentiation passes.
logAddExpT ::
  forall a.
  (TensorScalar a, Floating a, Ord a, Show a) =>
  Expr a ->
  Expr a ->
  Expr a
logAddExpT a b =
  let negInf = ExprConst (mkLit (negate (1 / 0) :: a))
      aGtB = mapExpr2 (mkCmp CGt) a b
      hi = mapExpr3 mkSelect aGtB a b
      lo = mapExpr3 mkSelect aGtB b a
      loIsNegInf = mapExpr2 (mkCmp CEq) lo negInf
      res = mapExpr3 mkSelect loIsNegInf hi (hi + log (1 + exp (lo - hi)))
   in mapExpr1 (mkAnnotateExpr (insertPrimAttr primTagAttrKey "monoid:logaddexp" emptyPrimAttrs)) res

-- Built-in `Semigroup`, `Monoid`, and `CommutativeMonoid` instances for Janus wrappers
instance (TensorScalar a, Ord a) => Semigroup (MaxT (Expr a)) where
  MaxT a <> MaxT b = MaxT (mapExpr3 mkSelect (mapExpr2 (mkCmp CGt) a b) a b)

instance (TensorScalar a, Ord a, Show a) => Monoid (MaxT (Expr a)) where
  mempty =
    case scalarMinIdentity (Proxy @a) of
      Just v -> MaxT (ExprConst (mkLit v))
      Nothing -> error ("Monoid (MaxT (Expr " <> Text.unpack (scalarName (Proxy @a)) <> ")): no lower identity bound")

instance (TensorScalar a, Ord a, Show a) => CommutativeMonoid (MaxT (Expr a))

instance (TensorScalar a, Ord a) => Semigroup (MinT (Expr a)) where
  MinT a <> MinT b = MinT (mapExpr3 mkSelect (mapExpr2 (mkCmp CLt) a b) a b)

instance (TensorScalar a, Ord a, Show a) => Monoid (MinT (Expr a)) where
  mempty =
    case scalarMaxIdentity (Proxy @a) of
      Just v -> MinT (ExprConst (mkLit v))
      Nothing -> error ("Monoid (MinT (Expr " <> Text.unpack (scalarName (Proxy @a)) <> ")): no upper identity bound")

instance (TensorScalar a, Ord a, Show a) => CommutativeMonoid (MinT (Expr a))

instance (TensorScalar a, Floating a, Ord a, Show a) => Semigroup (LogSumExp (Expr a)) where
  LogSumExp a <> LogSumExp b = LogSumExp (logAddExpT a b)

instance (TensorScalar a, Floating a, Ord a, Show a) => Monoid (LogSumExp (Expr a)) where
  mempty = LogSumExp (ExprConst (mkLit (negate (1 / 0) :: a)))

instance (TensorScalar a, Floating a, Ord a, Show a) => CommutativeMonoid (LogSumExp (Expr a))

instance (TensorScalar a, Floating a, Ord a, Show a) => Semigroup (LogAddExp (Expr a)) where
  LogAddExp a <> LogAddExp b = LogAddExp (logAddExpT a b)

instance (TensorScalar a, Floating a, Ord a, Show a) => Monoid (LogAddExp (Expr a)) where
  mempty = LogAddExp (ExprConst (mkLit (negate (1 / 0) :: a)))

instance (TensorScalar a, Floating a, Ord a, Show a) => CommutativeMonoid (LogAddExp (Expr a))

instance Semigroup (AllT (Expr Bool)) where
  AllT a <> AllT b = AllT (mapExpr2 (mkBinOp BAnd) a b)

instance Monoid (AllT (Expr Bool)) where
  mempty = AllT (ExprConst (mkLit True))

instance CommutativeMonoid (AllT (Expr Bool))

instance Semigroup (AnyT (Expr Bool)) where
  AnyT a <> AnyT b = AnyT (mapExpr2 (mkBinOp BOr) a b)

instance Monoid (AnyT (Expr Bool)) where
  mempty = AnyT (ExprConst (mkLit False))

instance CommutativeMonoid (AnyT (Expr Bool))

instance Semigroup (XorT (Expr Bool)) where
  XorT a <> XorT b =
    let aOrB = mapExpr2 (mkBinOp BOr) a b
        aAndB = mapExpr2 (mkBinOp BAnd) a b
     in XorT (mapExpr2 (mkBinOp BAnd) aOrB (mapExpr1 (mkUnOp UNot) aAndB))

instance Monoid (XorT (Expr Bool)) where
  mempty = XorT (ExprConst (mkLit False))

instance CommutativeMonoid (XorT (Expr Bool))

--------------------------------------------------------------------------------
-- 8. Composite Pair & `JanusStruct` Expression Helpers & `TensorCarrier`
--------------------------------------------------------------------------------

data HExprsDSL (ts :: [K.Type]) where
  HDNil :: HExprsDSL '[]
  HDCons :: (TensorScalar a) => !(Expr a) -> !(HExprsDSL ts) -> HExprsDSL (a ': ts)

evalHExprsDSL :: Int -> HExprsDSL ts -> HExprArgs ts
evalHExprsDSL _ HDNil = HANil
evalHExprsDSL l (HDCons e rest) = HACons (unExpr e l) (evalHExprsDSL l rest)

evalHExprsDSLConst :: HExprsDSL ts -> Maybe (HExprArgs ts)
evalHExprsDSLConst HDNil = Just HANil
evalHExprsDSLConst (HDCons (ExprConst r) rest) = HACons r <$> evalHExprsDSLConst rest
evalHExprsDSLConst (HDCons (ExprOpen _) _) = Nothing

callScalarPrimIR ::
  (TensorScalar ret) =>
  ScalarPrimSpec args ret ->
  HExprsDSL args ->
  Expr ret
callScalarPrimIR spec args =
  case evalHExprsDSLConst args of
    Just rArgs -> ExprConst (mkScalarPrim spec rArgs)
    Nothing -> mkExprOpen (\l -> mkScalarPrim spec (evalHExprsDSL l args))

-- | Pack two scalar expressions into a fused 'SIMDPair' tensor element.
mkPairE ::
  forall a b.
  (TensorScalar a, TensorScalar b) =>
  Expr a ->
  Expr b ->
  Expr (SIMDPair a b)
mkPairE ea eb =
  callScalarPrimIR
    (Custom.mkScalarPrim "pair_mk" lowerPairMk)
    (HDCons ea (HDCons eb HDNil))
  where
    lowerPairMk :: forall e. (ExpJanus e, ExpPair e) => HExprs e '[a, b] -> e (SIMDPair a b)
    lowerPairMk (HECons a (HECons b HENil)) = withJanusType @a @e (withJanusType @b @e (mkPair a b))

-- | Project the first component from a 'SIMDPair' tensor element (beta-reducing
-- @fstPairE (mkPairE a b) === a@ at IR construction time).
fstPairE ::
  forall a b.
  (TensorScalar a, TensorScalar b) =>
  Expr (SIMDPair a b) ->
  Expr a
fstPairE ep =
  case ep of
    ExprConst (EScalarPrim _ sp (HACons (x :: RawExpr xTy) (HACons _ HANil)))
      | spName sp == "pair_mk", Just Refl <- eqT @a @xTy -> ExprConst x
    _ ->
      callScalarPrimIR
        (Custom.mkScalarPrim "pair_fst" lowerPairFst)
        (HDCons ep HDNil)
  where
    lowerPairFst :: forall e. (ExpJanus e, ExpPair e) => HExprs e '[SIMDPair a b] -> e a
    lowerPairFst (HECons p HENil) = withJanusType @a @e (withJanusType @b @e (fstPair p))

-- | Project the second component from a 'SIMDPair' tensor element (beta-reducing
-- @sndPairE (mkPairE a b) === b@ at IR construction time).
sndPairE ::
  forall a b.
  (TensorScalar a, TensorScalar b) =>
  Expr (SIMDPair a b) ->
  Expr b
sndPairE ep =
  case ep of
    ExprConst (EScalarPrim _ sp (HACons _ (HACons (y :: RawExpr yTy) HANil)))
      | spName sp == "pair_mk", Just Refl <- eqT @b @yTy -> ExprConst y
    _ ->
      callScalarPrimIR
        (Custom.mkScalarPrim "pair_snd" lowerPairSnd)
        (HDCons ep HDNil)
  where
    lowerPairSnd :: forall e. (ExpJanus e, ExpPair e) => HExprs e '[SIMDPair a b] -> e b
    lowerPairSnd (HECons p HENil) = withJanusType @a @e (withJanusType @b @e (sndPair p))

hExprsToStructFields :: [String] -> HExprs e ts -> HStructFields e ts
hExprsToStructFields _ HENil = HSFNil
hExprsToStructFields (nm : nms) (HECons x rest) = HSFCons nm x (hExprsToStructFields nms rest)
hExprsToStructFields [] (HECons _ _) = error "Janus.Tensor.IR.hExprsToStructFields: missing field name"

-- | Generic packer collecting an HKD record @s Expr@ into a single
-- 'ScalarPrimSpec' call constructing @Expr (CStruct s)@.
class (GJanusStructBuild repId) => GStructPackDSL (repId :: K.Type -> K.Type) (repE :: K.Type -> K.Type) where
  gPackDSLFields ::
    String ->
    repE p ->
    ([String], HExprsDSL rest) ->
    ([String], HExprsDSL (GStructPackTypes repId rest))

instance (GStructPackDSL fId fE) => GStructPackDSL (G.D1 c fId) (G.D1 c fE) where
  gPackDSLFields nm (G.M1 x) = gPackDSLFields @fId @fE nm x

instance (GStructPackDSL fId fE) => GStructPackDSL (G.C1 c fId) (G.C1 c fE) where
  gPackDSLFields nm (G.M1 x) = gPackDSLFields @fId @fE nm x

instance
  (KnownSymbol name, GStructPackDSL fId fE) =>
  GStructPackDSL (G.S1 ('G.MetaSel ('Just name) u s l) fId) (G.S1 ('G.MetaSel ('Just name) u s l) fE)
  where
  gPackDSLFields _ (G.M1 x) = gPackDSLFields @fId @fE (symbolVal (Proxy @name)) x

instance
  (GStructPackDSL fId fE, GStructPackDSL gId gE) =>
  GStructPackDSL (fId G.:*: gId) (fE G.:*: gE)
  where
  gPackDSLFields nm (fx G.:*: gx) acc =
    gPackDSLFields @fId @fE nm fx (gPackDSLFields @gId @gE nm gx acc)

instance (TensorScalar a) => GStructPackDSL (G.K1 i (Identity a)) (G.K1 i (Expr a)) where
  gPackDSLFields fname (G.K1 x) (nms, rest) = (fname : nms, HDCons x rest)

instance
  ( JanusStruct sub,
    TensorScalar (CStruct sub),
    G.Generic (sub Expr),
    GStructPackDSL (G.Rep (sub Identity)) (G.Rep (sub Expr))
  ) =>
  GStructPackDSL (G.K1 i (sub Identity)) (G.K1 i (sub Expr))
  where
  gPackDSLFields fname (G.K1 subVal) (nms, rest) = (fname : nms, HDCons (packStructE subVal) rest)

type instance PrimAttrOf "janus.struct_pack_fields" = [String]
type instance PrimAttrOf "janus.struct_field_name" = String

-- | Metadata key attached to @struct_pack@ 'ScalarPrimSpec's carrying the
-- ordered list of field names for automatic reverse-mode AD cotangent projection.
structPackFieldsKey :: PrimAttrKey [String]
structPackFieldsKey = primAttrKey @"janus.struct_pack_fields"

-- | Metadata key attached to @struct_field@ 'ScalarPrimSpec's carrying the
-- accessed field name for automatic reverse-mode AD cotangent injection.
structFieldNameKey :: PrimAttrKey String
structFieldNameKey = primAttrKey @"janus.struct_field_name"

-- | Pack a higher-kinded tensor record @s Expr@ into a single by-value
-- @Expr (CStruct s)@ (fuses directly inside @forIx@ / @ClusterAssocScan@!).
packStructE ::
  forall s.
  ( JanusStruct s,
    TensorScalar (CStruct s),
    G.Generic (s Expr),
    GStructPackDSL (G.Rep (s Identity)) (G.Rep (s Expr))
  ) =>
  s Expr ->
  Expr (CStruct s)
packStructE val =
  let (fnames, hArgs) = gPackDSLFields @(G.Rep (s Identity)) @(G.Rep (s Expr)) "" (G.from val) ([], HDNil)
      build :: HStructFields Identity (GStructPackTypes (G.Rep (s Identity)) '[]) -> s Identity
      build fs = G.to (fst (gBuildStructId @(G.Rep (s Identity)) @'[] fs))
      lowerPack ::
        forall e.
        (ExpJanus e, ExpPair e) =>
        HExprs e (GStructPackTypes (G.Rep (s Identity)) '[]) ->
        e (CStruct s)
      lowerPack hs = withJanusType @(CStruct s) @e (mkStructVal build (hExprsToStructFields fnames hs))
      attrs = insertPrimAttr structPackFieldsKey fnames emptyPrimAttrs
   in callScalarPrimIR
        ScalarPrimSpec
          { spName = "struct_pack:" <> scalarName (Proxy @(CStruct s)),
            spLower = lowerPack,
            spAttrs = attrs
          }
        hArgs

structFieldE ::
  forall s a.
  (JanusStruct s, TensorScalar (CStruct s), TensorScalar a) =>
  (s Identity -> a) ->
  String ->
  Expr (CStruct s) ->
  Expr a
structFieldE getter fname es =
  let attrs = insertPrimAttr structFieldNameKey fname emptyPrimAttrs
   in callScalarPrimIR
        ScalarPrimSpec
          { spName = "struct_field:" <> scalarName (Proxy @(CStruct s)) <> "." <> Text.pack fname,
            spLower = lowerField,
            spAttrs = attrs
          }
        (HDCons es HDNil)
  where
    lowerField :: forall e. (ExpJanus e, ExpPair e) => HExprs e '[CStruct s] -> e a
    lowerField (HECons sVal HENil) =
      withJanusType @(CStruct s) @e $
        withJanusType @a @e $
          structFieldVal sVal getter fname

-- | Generic unpacker lazily projecting @Expr (CStruct s)@ into @s Expr@.
class GStructUnpackDSL (s :: (K.Type -> K.Type) -> K.Type) (repId :: K.Type -> K.Type) (repE :: K.Type -> K.Type) where
  gUnpackDSLFields ::
    Expr (CStruct s) ->
    (s Identity -> repId ()) ->
    String ->
    repE ()

instance (GStructUnpackDSL s fId fE) => GStructUnpackDSL s (G.D1 c fId) (G.D1 c fE) where
  gUnpackDSLFields es get nm = G.M1 (gUnpackDSLFields @s @fId @fE es (G.unM1 . get) nm)

instance (GStructUnpackDSL s fId fE) => GStructUnpackDSL s (G.C1 c fId) (G.C1 c fE) where
  gUnpackDSLFields es get nm = G.M1 (gUnpackDSLFields @s @fId @fE es (G.unM1 . get) nm)

instance
  (KnownSymbol name, GStructUnpackDSL s fId fE) =>
  GStructUnpackDSL s (G.S1 ('G.MetaSel ('Just name) u ss l) fId) (G.S1 ('G.MetaSel ('Just name) u ss l) fE)
  where
  gUnpackDSLFields es get _ =
    G.M1 (gUnpackDSLFields @s @fId @fE es (G.unM1 . get) (symbolVal (Proxy @name)))

instance
  (GStructUnpackDSL s fId fE, GStructUnpackDSL s gId gE) =>
  GStructUnpackDSL s (fId G.:*: gId) (fE G.:*: gE)
  where
  gUnpackDSLFields es get nm =
    gUnpackDSLFields @s @fId @fE es ((\(x G.:*: _) -> x) . get) nm
      G.:*: gUnpackDSLFields @s @gId @gE es ((\(_ G.:*: y) -> y) . get) nm

instance
  (JanusStruct s, TensorScalar (CStruct s), TensorScalar a) =>
  GStructUnpackDSL s (G.K1 i (Identity a)) (G.K1 i (Expr a))
  where
  gUnpackDSLFields es get fname =
    G.K1 (structFieldE (runIdentity . G.unK1 . get) fname es)

instance
  ( JanusStruct s,
    JanusStruct sub,
    TensorScalar (CStruct s),
    TensorScalar (CStruct sub),
    G.Generic (sub Expr),
    GStructUnpackDSL sub (G.Rep (sub Identity)) (G.Rep (sub Expr))
  ) =>
  GStructUnpackDSL s (G.K1 i (sub Identity)) (G.K1 i (sub Expr))
  where
  gUnpackDSLFields es get fname =
    let subE = structFieldE (CStruct . G.unK1 . get) fname es :: Expr (CStruct sub)
     in G.K1 (unpackStructE subE)

-- | Lazily unpack @Expr (CStruct s)@ into a higher-kinded tensor record @s Expr@.
-- Unused fields emit zero IR or C instructions.
unpackStructE ::
  forall s.
  ( JanusStruct s,
    TensorScalar (CStruct s),
    G.Generic (s Expr),
    GStructUnpackDSL s (G.Rep (s Identity)) (G.Rep (s Expr))
  ) =>
  Expr (CStruct s) ->
  s Expr
unpackStructE es = G.to (gUnpackDSLFields @s @(G.Rep (s Identity)) @(G.Rep (s Expr)) es G.from "")

-- | Underlying 'TensorScalar' C\/CUDA storage type for any surface value\/monoid
-- carrier @m@:
--
-- * @Expr a@ stores as @a@.
-- * Higher-kinded 'JanusStruct' records @s Expr@ store as C-ABI @CStruct s@.
-- * Any 'G.Generic' @newtype@ wrapper (e.g. 'Data.Monoid.Sum', 'Data.Monoid.Product',
--   'MaxT', 'MinT', or user @newtype@s) unwraps zero-cost to its inner storage.
-- * Any 'G.Generic' tuple or multi-field product record packs automatically
--   into 'SIMDPair's (supporting hardware CUDA @__shfl_down_sync@\/@__shfl_up_sync@
--   warp shuffles for 2-field scalar accumulators!).
type family TensorStorage (m :: K.Type) :: K.Type where
  TensorStorage (Expr a) = a
  TensorStorage (s Expr) = CStruct s
  TensorStorage m = GCarrierStorage (G.Rep m)

type family GCarrierStorage (rep :: K.Type -> K.Type) :: K.Type where
  GCarrierStorage (G.D1 c f) = GCarrierStorage f
  GCarrierStorage (G.C1 c f) = GCarrierStorage f
  GCarrierStorage (G.S1 c f) = GCarrierStorage f
  GCarrierStorage (G.K1 i a) = TensorStorage a
  GCarrierStorage (f G.:*: g) = SIMDPair (GCarrierStorage f) (GCarrierStorage g)

-- | Isomorphic bridge between a Haskell value\/monoid carrier @m@ (such as
-- @Sum (Expr Double)@, @FinanceState Expr@, @(Sum (Expr Double), MaxT (Expr Double))@,
-- or any user 'G.Generic' @newtype@\/@data@) and @Expr (TensorStorage m)@.
--
-- Satisfied automatically for 'Expr', any 'JanusStruct' @s Expr@, standard
-- @base@ wrappers, tuples, and any user 'G.Generic' @newtype@ or product @data@
-- — users never need to write a 'TensorCarrier' instance manually!
class (TensorScalar (TensorStorage m)) => TensorCarrier (m :: K.Type) where
  toStorageExpr :: m -> Expr (TensorStorage m)
  fromStorageExpr :: Expr (TensorStorage m) -> m

class (TensorScalar (GCarrierStorage rep)) => GCarrier (rep :: K.Type -> K.Type) where
  gToStorageExpr :: rep p -> Expr (GCarrierStorage rep)
  gFromStorageExpr :: Expr (GCarrierStorage rep) -> rep p

instance (GCarrier f) => GCarrier (G.D1 c f) where
  gToStorageExpr (G.M1 x) = gToStorageExpr x
  gFromStorageExpr e = G.M1 (gFromStorageExpr e)

instance (GCarrier f) => GCarrier (G.C1 c f) where
  gToStorageExpr (G.M1 x) = gToStorageExpr x
  gFromStorageExpr e = G.M1 (gFromStorageExpr e)

instance (GCarrier f) => GCarrier (G.S1 c f) where
  gToStorageExpr (G.M1 x) = gToStorageExpr x
  gFromStorageExpr e = G.M1 (gFromStorageExpr e)

instance (TensorCarrier a) => GCarrier (G.K1 i a) where
  gToStorageExpr (G.K1 x) = toStorageExpr x
  gFromStorageExpr e = G.K1 (fromStorageExpr e)

instance (GCarrier f, GCarrier g) => GCarrier (f G.:*: g) where
  gToStorageExpr (fx G.:*: gx) = mkPairE (gToStorageExpr fx) (gToStorageExpr gx)
  gFromStorageExpr ep = gFromStorageExpr (fstPairE ep) G.:*: gFromStorageExpr (sndPairE ep)

instance {-# OVERLAPPING #-} (TensorScalar a) => TensorCarrier (Expr a) where
  toStorageExpr = id
  fromStorageExpr = id

instance
  {-# OVERLAPPING #-}
  ( JanusStruct s,
    TensorScalar (CStruct s),
    G.Generic (s Expr),
    GStructPackDSL (G.Rep (s Identity)) (G.Rep (s Expr)),
    GStructUnpackDSL s (G.Rep (s Identity)) (G.Rep (s Expr))
  ) =>
  TensorCarrier (s Expr)
  where
  toStorageExpr = packStructE
  fromStorageExpr = unpackStructE

instance
  {-# OVERLAPPABLE #-}
  ( G.Generic m,
    GCarrier (G.Rep m),
    TensorStorage m ~ GCarrierStorage (G.Rep m),
    TensorScalar (TensorStorage m)
  ) =>
  TensorCarrier m
  where
  toStorageExpr = gToStorageExpr . G.from
  fromStorageExpr = G.to . gFromStorageExpr

-- | Reify any standard Haskell 'Monoid' over a 'TensorCarrier' into a canonical
-- first-order Merkle-hashed 'MonoidSpec'.
reifyMonoid :: forall m. (Monoid m, TensorCarrier m) => MonoidSpec (TensorStorage m)
reifyMonoid =
  let vL = 0
      vR = 1
      emptyRaw = unExpr (toStorageExpr (mempty :: m)) 0
      lhsVal = fromStorageExpr (ExprConst (mkScalarVar @(TensorStorage m) vL "mon_l")) :: m
      rhsVal = fromStorageExpr (ExprConst (mkScalarVar @(TensorStorage m) vR "mon_r")) :: m
      combRaw = unExpr (toStorageExpr (lhsVal <> rhsVal)) 2
   in mkMonoidSpec emptyRaw vL vR combRaw

-- | Built-in annotation payload recording the @(a, b)@ operand nodes of a
-- parallel associative affine recurrence scan @h[t] = a[t] * h[t-1] + b[t]@
-- implemented via 'NAssocScan' over 'SIMDPair' @(a, b)@, enabling exact
-- barrier-free O(log N) Forward, Reverse, and DOF differentiation.
data AffineScanAttr where
  AffineScanAttr ::
    (TensorScalar a) =>
    !(SIx i) ->
    !(RawNode i a) ->
    !(RawNode i a) ->
    AffineScanAttr

type instance PrimAttrOf "affine_scan_op" = AffineScanAttr

affineScanAttrKey :: PrimAttrKey AffineScanAttr
affineScanAttrKey = primAttrKey @"affine_scan_op"
