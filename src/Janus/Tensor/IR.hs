{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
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
    msLhsVar,
    msRhsVar,
    monoidSpecDigest,
    monoidSpecAccBytes,
    mkMonoidSpec,
    mkMonoidSpecWithKind,
    TensorStorage,
    TensorCarrier (..),
    GCarrier (..),
    reifyMonoid,

    -- * Scoped Index Expressions (`RawIx`) & Surface HOAS `IxExpr`
    RawIx (..),
    RawIxS (..),
    rawIxShape,
    rawIxDigest,
    mkRawIxPair,
    mkRawIxTag,
    IxExpr (..),
    Ix,
    ixExprShape,
    evalIxExpr,
    liftRawIx,
    ixExprFromVar,
    ixExprDigest,

    -- * Scoped Scalar Expressions (`RawExpr`) & Surface HOAS `Expr`
    ScalarUnOp (..),
    ScalarBinOp (..),
    ScalarCmpOp (..),
    HExprArgs (..),
    RawExpr (..),
    RawExprS (..),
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

    -- * Scoped Table Nodes (`RawNode`) & Surface HOAS `TNode`
    (:&:) (..),
    HNodeArgs (..),
    SomeHNodeArgs (..),
    appendSomeHNodeArgs,
    hNodeArgsLen,
    SomeRawNode (..),
    SomeScopedNode (..),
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
    stOutSpecsNames,
    STMultiCall (..),
    mkSTMultiCall,
    stMultiOutDigest,
    stMultiAllOutDigests,
    AccumStmt (..),
    AccumProgram (..),
    RawNode (..),
    RawNodeS (..),
    rawNodeDigest,
    rawNodeShape,
    TNode (..),
    buildNode,
    liftRawNode,

    -- * Zero-Cost Scope Sinking & Closure Checks
    sinkIx,
    sinkExpr,
    sinkNode,
    sinkSTStmt,
    sinkSTProgram,
    sinkSTMultiCall,
    sinkSTMTabSlice,
    sinkAccumStmt,
    sinkAccumProgram,
    sinkHExprArgs,
    sinkHNodeArgs,
    sinkKernelCall,
    sinkContractOperand,
    sinkContractSpec,
    sinkClosedIx,
    sinkClosedExpr,
    sinkClosedNode,
    sinkClosedSTStmt,
    tryCloseNode,
    tryCloseExpr,
    tryCloseIx,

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
    leviCivitaDimAttrKey,
    permSignInt,
    mkLeviCivitaPrim,
    matchLeviCivitaPrim,
  )
where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import qualified Crypto.Hash.SHA256 as SHA256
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
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Data.Word (Word32, Word64)
import Foreign.Storable (Storable (sizeOf))
import qualified GHC.Generics as G
import GHC.TypeLits (KnownSymbol, sameSymbol, symbolVal)
import GHC.TypeNats (Nat)
import System.IO.Unsafe (unsafePerformIO)
import Janus.Constraints (ExpJanus, withJanusType)
import Janus.Expression.Cond (ExpCond (..))
import Janus.Expression.Eq (ExpEq (..))
import Janus.Expression.Ord (ExpOrd (..))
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
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    Name,
    NameBinder (..),
    S (..),
    Scope,
    Sinkable (..),
    VarRole (..),
    binderId,
    emptyScope,
    extendScopeTo,
    memoScope,
    mkHOASName,
    nameId,
    nameOf,
    sink,
    sinkClosed,
    unsafeCloseIfEmpty,
    withFresh,
    withFresh2,
  )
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
-- 2. Scoped Index Expressions (`RawIx`) & Surface HOAS (`IxExpr`)
--------------------------------------------------------------------------------

-- | First-order, Foil-scoped index expression GADT.
data RawIx (n :: S) (i :: IxKind) where
  RIxVar :: !(Name IxR n) -> !(SIx i) -> RawIx n i
  RIxConst :: !Int -> !(SIx i) -> RawIx n i
  RIxPair :: !(RawIx n i) -> !(RawIx n j) -> RawIx n (IxProd i j)
  RIxFst :: !(RawIx n (IxProd i j)) -> RawIx n i
  RIxSnd :: !(RawIx n (IxProd i j)) -> RawIx n j
  RIxInL :: !(SIx j) -> !(RawIx n i) -> RawIx n (IxSum i j)
  RIxInR :: !(SIx i) -> !(RawIx n j) -> RawIx n (IxSum i j)
  RIxTag :: (KnownSymbol s) => !(Proxy s) -> !(RawIx n i) -> RawIx n (IxTagged s i)
  RIxUntag :: !(RawIx n (IxTagged s i)) -> RawIx n i
  RIxApplyIso :: !(IxIso i j) -> !(RawIx n i) -> RawIx n j
  RIxApplyPrism :: !(IxPrism i j) -> !(RawIx n i) -> RawIx n j
  RIxFromOrd :: !(SIx i) -> !(RawExpr n Int64) -> RawIx n i

newtype RawIxS (i :: IxKind) (n :: S) = RawIxS {unRawIxS :: RawIx n i}

instance Sinkable (RawIxS i) where
  sinkabilityProof _ = error "RawIxS.sinkabilityProof: use O(1) sinkIx"

sinkIx :: (DExt n l) => RawIx n i -> RawIx l i
sinkIx = unRawIxS . sink . RawIxS
{-# INLINE sinkIx #-}

sinkClosedIx :: RawIx VoidS i -> RawIx n i
sinkClosedIx = unRawIxS . sinkClosed . RawIxS
{-# INLINE sinkClosedIx #-}

rawIxShape :: RawIx n i -> SIx i
rawIxShape = \case
  RIxVar _ s -> s
  RIxConst _ s -> s
  RIxPair a b -> SIxProd (rawIxShape a) (rawIxShape b)
  RIxFst p -> case rawIxShape p of SIxProd a _ -> a
  RIxSnd p -> case rawIxShape p of SIxProd _ b -> b
  RIxInL sb a -> SIxSum (rawIxShape a) sb
  RIxInR sa b -> SIxSum sa (rawIxShape b)
  RIxTag p a -> SIxTagged p (rawIxShape a)
  RIxUntag a -> case rawIxShape a of SIxTagged _ s -> s
  RIxApplyIso iso _ -> isoDst iso
  RIxApplyPrism pr _ -> prismDst pr
  RIxFromOrd s _ -> s

rawIxDigest :: RawIx n i -> Digest
rawIxDigest = \case
  RIxVar v s -> mkIRDigest "IxVar" [encInt (nameId v), sixDigest s] []
  RIxConst c s -> mkIRDigest "IxConst" [encInt c, sixDigest s] []
  RIxPair a b -> mkIRDigest "IxPair" [] [rawIxDigest a, rawIxDigest b]
  RIxFst a -> mkIRDigest "IxFst" [] [rawIxDigest a]
  RIxSnd a -> mkIRDigest "IxSnd" [] [rawIxDigest a]
  RIxInL sb a -> mkIRDigest "IxInL" [sixDigest sb] [rawIxDigest a]
  RIxInR sa b -> mkIRDigest "IxInR" [sixDigest sa] [rawIxDigest b]
  RIxTag p a -> mkIRDigest "IxTag" [encText (Text.pack (symbolVal p))] [rawIxDigest a]
  RIxUntag a -> mkIRDigest "IxUntag" [] [rawIxDigest a]
  RIxApplyIso iso a -> mkIRDigest "IxIso" [isoDigest iso] [rawIxDigest a]
  RIxApplyPrism pr a -> mkIRDigest "IxPr" [prismDigest pr] [rawIxDigest a]
  RIxFromOrd s e -> mkIRDigest "IxOrd" [sixDigest s] [rawExprDigest e]

-- | Smart 'RawIx' pair constructor with η-collapse: @RIxPair (RIxFst p) (RIxSnd p) === p@.
mkRawIxPair :: RawIx n i -> RawIx n j -> RawIx n (IxProd i j)
mkRawIxPair (RIxFst p) (RIxSnd q)
  | Just Refl <- eqSIx (rawIxShape p) (rawIxShape q),
    rawIxDigest p == rawIxDigest q =
      p
mkRawIxPair a b = RIxPair a b

mkRawIxTag :: (KnownSymbol s) => Proxy s -> RawIx n i -> RawIx n (IxTagged s i)
mkRawIxTag p (RIxUntag q)
  | SIxTagged p' _ <- rawIxShape q,
    Just Refl <- sameSymbol p p' =
      q
mkRawIxTag p a = RIxTag p a

-- | Surface HOAS index expression (scope-polymorphic wrapper over 'RawIx').
-- Surface DSL code matches and constructs indices via the bidirectional pattern
-- synonyms bundled on 'IxExpr' in "Janus.Tensor.DSL" ('IxNil', '(:.)',
-- 'IxUnit', 'IxPair', 'IxTriple', 'IxQuad', 'IxTag', 'IxOrd', 'IxConst',
-- 'IxInL', 'IxInR').
data IxExpr (i :: IxKind) where
  IxExprConst :: !(RawIx VoidS i) -> IxExpr i
  IxExprOpen :: !(SIx i) -> (forall n. (Distinct n) => Scope n -> RawIx n i) -> IxExpr i
  IxExprInL :: !(SIx j) -> !(IxExpr i) -> IxExpr (IxSum i j)
  IxExprInR :: !(SIx i) -> !(IxExpr j) -> IxExpr (IxSum i j)

-- | N-dimensional tensor index over a mixed static/dynamic axis list, e.g.
-- @Ix [Sta 5, Sta 6, Dyn "n"]@ for an index whose axes lie in
-- @[0, 5) × [0, 6) × [0, n)@.
type Ix (ds :: [Dim]) = IxExpr (DimsToIx ds)

ixExprShape :: IxExpr i -> SIx i
ixExprShape = \case
  IxExprConst r -> rawIxShape r
  IxExprOpen s _ -> s
  IxExprInL sb a -> SIxSum (ixExprShape a) sb
  IxExprInR sa b -> SIxSum sa (ixExprShape b)

evalIxExpr :: (Distinct n) => Scope n -> IxExpr i -> RawIx n i
evalIxExpr _ (IxExprConst r) = sinkClosedIx r
evalIxExpr sc (IxExprOpen _ f) = f sc
evalIxExpr sc (IxExprInL sb a) = RIxInL sb (evalIxExpr sc a)
evalIxExpr sc (IxExprInR sa b) = RIxInR sa (evalIxExpr sc b)

liftRawIx :: RawIx VoidS i -> IxExpr i
liftRawIx = IxExprConst
{-# INLINE liftRawIx #-}

ixExprFromVar :: Name IxR l -> SIx i -> IxExpr i
ixExprFromVar v sh = IxExprOpen sh (\sc -> RIxVar (mkHOASName v sc) sh)
{-# INLINE ixExprFromVar #-}

-- | Monotonic probe-scope counter ensuring nested 'memoClosedNode', 'fromNode',
-- and 'ixExprDigest' probes NEVER reuse an enclosing probe's binder ID range
-- (which would falsely capture an outer variable and misclassify an open term
-- as closed). Probe scopes are strictly ephemeral and never leak into the
-- canonical 'RawNode VoidS' produced from 'emptyScope'.
probeScopeCounter :: IORef Int
probeScopeCounter = unsafePerformIO (newIORef 10000000)
{-# NOINLINE probeScopeCounter #-}

withProbeScope :: (forall n. (Distinct n) => Scope n -> r) -> r
withProbeScope k =
  unsafePerformIO $ do
    !base <- atomicModifyIORef' probeScopeCounter (\c -> (c + 1000000, c))
    pure (extendScopeTo emptyScope base k)
{-# NOINLINE withProbeScope #-}

ixExprDigest :: IxExpr i -> Digest
ixExprDigest (IxExprConst r) = rawIxDigest r
ixExprDigest ix = withProbeScope (\sc -> rawIxDigest (evalIxExpr sc ix))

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

data HExprArgs (n :: S) (ts :: [K.Type]) where
  HANil :: HExprArgs n '[]
  HACons :: (TensorScalar a) => !(RawExpr n a) -> !(HExprArgs n ts) -> HExprArgs n (a ': ts)

newtype HExprArgsS (ts :: [K.Type]) (n :: S) = HExprArgsS {unHExprArgsS :: HExprArgs n ts}

instance Sinkable (HExprArgsS ts) where
  sinkabilityProof _ = error "HExprArgsS.sinkabilityProof: use O(1) sinkHExprArgs"

sinkHExprArgs :: (DExt n l) => HExprArgs n ts -> HExprArgs l ts
sinkHExprArgs = unHExprArgsS . sink . HExprArgsS
{-# INLINE sinkHExprArgs #-}

hExprArgsDigests :: HExprArgs n ts -> [Digest]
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
-- storage type @a@, statically closed ('VoidS') with Foil binders for LHS\/RHS.
data MonoidSpec (a :: K.Type) where
  MonoidSpec ::
    (DExt VoidS l1, DExt l1 l2) =>
    { msDigest :: !Digest,
      msEmpty :: !(RawExpr VoidS a),
      msLhsBinder :: !(NameBinder ScR VoidS l1),
      msRhsBinder :: !(NameBinder ScR l1 l2),
      msCombine :: !(RawExpr l2 a),
      msShareLhs :: !Bool,
      msShareRhs :: !Bool,
      msFastKind :: !MonoidFastKind
    } ->
    MonoidSpec a

msLhsVar :: MonoidSpec a -> Int
msLhsVar (MonoidSpec {msLhsBinder = b}) = binderId b
{-# INLINE msLhsVar #-}

msRhsVar :: MonoidSpec a -> Int
msRhsVar (MonoidSpec {msRhsBinder = b}) = binderId b
{-# INLINE msRhsVar #-}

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

-- | First-order, Foil-scoped, Merkle-hashed scalar expression IR.
data RawExpr (n :: S) (a :: K.Type) where
  ELit :: (TensorScalar a, Show a) => !Digest -> !a -> RawExpr n a
  EScalarVar :: (TensorScalar a) => !Digest -> !(Name ScR n) -> !Text.Text -> RawExpr n a
  EOrd :: !Digest -> !(RawIx n i) -> RawExpr n Int64
  EShapeSize :: !Digest -> !(SIx i) -> RawExpr n Int64
  EUnOp :: (TensorScalar a) => !Digest -> !(ScalarUnOp a) -> !(RawExpr n a) -> RawExpr n a
  EBinOp :: (TensorScalar a) => !Digest -> !(ScalarBinOp a) -> !(RawExpr n a) -> !(RawExpr n a) -> RawExpr n a
  ECmp :: (TensorScalar a, Ord a) => !Digest -> !ScalarCmpOp -> !(RawExpr n a) -> !(RawExpr n a) -> RawExpr n Bool
  ESelect :: (TensorScalar a) => !Digest -> !(RawExpr n Bool) -> !(RawExpr n a) -> !(RawExpr n a) -> RawExpr n a
  -- | Short-circuiting conditional: evaluates @cond@ first and only executes
  -- the taken branch (safe for division-by-zero, @log(<=0)@, and AD guards).
  EIf :: (TensorScalar a) => !Digest -> !(RawExpr n Bool) -> !(RawExpr n a) -> !(RawExpr n a) -> RawExpr n a
  -- | Scoped scalar let-binding: evaluates @rhs@ once, binds it to fresh
  -- 'NameBinder ScR n l', and evaluates @body@ in extended scope @l@.
  ELet :: (TensorScalar a, TensorScalar b) => !Digest -> !(NameBinder ScR n l) -> !(RawExpr n a) -> !(RawExpr l b) -> RawExpr n b
  ECast :: (TensorScalar a, TensorScalar b) => !Digest -> !(RawExpr n a) -> RawExpr n b
  ERealPart :: (TensorScalar (Complex a), TensorScalar a) => !Digest -> !(RawExpr n (Complex a)) -> RawExpr n a
  EImagPart :: (TensorScalar (Complex a), TensorScalar a) => !Digest -> !(RawExpr n (Complex a)) -> RawExpr n a
  EMkComplex :: (TensorScalar (Complex a), TensorScalar a) => !Digest -> !(RawExpr n a) -> !(RawExpr n a) -> RawExpr n (Complex a)
  EIndex :: (TensorScalar a) => !Digest -> !(RawNode n i a) -> !(RawIx n i) -> RawExpr n a
  EReduce :: (TensorScalar a) => !Digest -> !(MonoidSpec a) -> !(SIx i) -> !(NameBinder IxR n l) -> !(RawExpr l a) -> RawExpr n a
  EScalarPrim :: (TensorScalar ret) => !Digest -> !(ScalarPrimSpec args ret) -> !(HExprArgs n args) -> RawExpr n ret
  EAnnotate :: (TensorScalar a) => !Digest -> !PrimAttrMap -> !(RawExpr n a) -> RawExpr n a
  EReadSTRef :: (TensorScalar a) => !Digest -> !(Name RefR n) -> RawExpr n a
  EReadMTab :: (TensorScalar a) => !Digest -> !(Name MTabR n) -> !(SIx i) -> !(RawIx n i) -> RawExpr n a
  ERunSTScalar :: (TensorScalar a) => !Digest -> !(STProgram n (RawExprS a)) -> RawExpr n a
  -- | Memory-safe short-circuiting affine gather: evaluates @(ok, dstOrd) = evalAffineForwardOrdE aff ix@.
  -- When @ok@ is true, binds fresh @NameBinder IxR n l@ to @dstOrd@ and evaluates @body@;
  -- otherwise returns @scalarZeroE@ without evaluating @body@.
  EGuardedAffine :: (TensorScalar a) => !Digest -> !(IxAffine i j) -> !(RawIx n i) -> !(NameBinder IxR n l) -> !(RawExpr l a) -> RawExpr n a

newtype RawExprS (a :: K.Type) (n :: S) = RawExprS {unRawExprS :: RawExpr n a}

instance Sinkable (RawExprS a) where
  sinkabilityProof _ = error "RawExprS.sinkabilityProof: use O(1) sinkExpr"

sinkExpr :: (DExt n l) => RawExpr n a -> RawExpr l a
sinkExpr = unRawExprS . sink . RawExprS
{-# INLINE sinkExpr #-}

sinkClosedExpr :: RawExpr VoidS a -> RawExpr n a
sinkClosedExpr = unRawExprS . sinkClosed . RawExprS
{-# INLINE sinkClosedExpr #-}

rawExprDigest :: RawExpr n a -> Digest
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

-- | Scope-polymorphic pure functional surface scalar expression.
--
-- Closed expressions ('ExprConst') carry statically verified @RawExpr VoidS a@
-- and preserve GHC heap sharing in O(1); open expressions ('ExprOpen') memoize
-- by Foil 'Scope' via 'memoScope'.
data Expr (a :: K.Type)
  = ExprConst !(RawExpr VoidS a)
  | ExprOpen (forall n. (Distinct n) => Scope n -> RawExpr n a)

mkExprOpen :: forall a. (forall n. (Distinct n) => Scope n -> RawExpr n a) -> Expr a
mkExprOpen f =
  let g :: forall n. (Distinct n) => Scope n -> RawExprS a n
      g = memoScope (\sc -> RawExprS (f sc))
   in ExprOpen (\sc -> unRawExprS (g sc))

unExpr :: (Distinct n) => Expr a -> Scope n -> RawExpr n a
unExpr (ExprConst r) _ = sinkClosedExpr r
unExpr (ExprOpen f) sc = f sc

buildExpr :: Expr a -> RawExpr VoidS a
buildExpr e = unExpr e emptyScope

liftRawExpr :: RawExpr VoidS a -> Expr a
liftRawExpr = ExprConst

mapExpr1 :: (forall n. RawExpr n a -> RawExpr n b) -> Expr a -> Expr b
mapExpr1 f (ExprConst x) = ExprConst (f x)
mapExpr1 f (ExprOpen gx) = mkExprOpen (\sc -> f (gx sc))

mapExpr2 :: (forall n. RawExpr n a -> RawExpr n b -> RawExpr n c) -> Expr a -> Expr b -> Expr c
mapExpr2 f (ExprConst x) (ExprConst y) = ExprConst (f x y)
mapExpr2 f ex ey = mkExprOpen (\sc -> f (unExpr ex sc) (unExpr ey sc))

mapExpr3 :: (forall n. RawExpr n a -> RawExpr n b -> RawExpr n c -> RawExpr n d) -> Expr a -> Expr b -> Expr c -> Expr d
mapExpr3 f (ExprConst x) (ExprConst y) (ExprConst z) = ExprConst (f x y z)
mapExpr3 f ex ey ez = mkExprOpen (\sc -> f (unExpr ex sc) (unExpr ey sc) (unExpr ez sc))

--------------------------------------------------------------------------------
-- 4. Table Nodes (`RawNode`, `TNode`), `STProgram`, `AccumProgram`, & `ContractSpec`
--------------------------------------------------------------------------------

infixr 4 :&:

-- | Heterogeneous right-associative product used for multi-output tensor
-- functions ('Janus.Tensor.Compile.TensorMultiFn'), kernel primitive arguments
-- ('Janus.Tensor.DSL.KernelArgs'), iteration contexts, and structured AD.
data a :&: b = !a :&: !b
  deriving stock (Eq, Ord, Show, G.Generic)

data HNodeArgs (n :: S) (specs :: [(IxKind, K.Type)]) where
  HNNil :: HNodeArgs n '[]
  HNCons :: (TensorScalar a) => !(RawNode n sh a) -> !(HNodeArgs n rest) -> HNodeArgs n ('(sh, a) ': rest)

-- | Existentially-typed heterogeneous list of scoped 'RawNode's (used by
-- 'IterCtx' when building 'NIterate' context argument lists).
data SomeHNodeArgs (n :: S) where
  SomeHNodeArgs :: !(HNodeArgs n specs) -> SomeHNodeArgs n

appendSomeHNodeArgs :: SomeHNodeArgs n -> SomeHNodeArgs n -> SomeHNodeArgs n
appendSomeHNodeArgs (SomeHNodeArgs HNNil) ys = ys
appendSomeHNodeArgs (SomeHNodeArgs (HNCons x xs)) ys =
  case appendSomeHNodeArgs (SomeHNodeArgs xs) ys of
    SomeHNodeArgs rest -> SomeHNodeArgs (HNCons x rest)

newtype HNodeArgsS (specs :: [(IxKind, K.Type)]) (n :: S) = HNodeArgsS {unHNodeArgsS :: HNodeArgs n specs}

instance Sinkable (HNodeArgsS specs) where
  sinkabilityProof _ = error "HNodeArgsS.sinkabilityProof: use O(1) sinkHNodeArgs"

sinkHNodeArgs :: (DExt n l) => HNodeArgs n specs -> HNodeArgs l specs
sinkHNodeArgs = unHNodeArgsS . sink . HNodeArgsS
{-# INLINE sinkHNodeArgs #-}

hNodeArgsLen :: HNodeArgs n specs -> Int
hNodeArgsLen HNNil = 0
hNodeArgsLen (HNCons _ rest) = 1 + hNodeArgsLen rest

-- | Existentially wrapped closed ('VoidS') table node.
data SomeRawNode where
  SomeRawNode :: (TensorScalar a) => !(RawNode VoidS i a) -> SomeRawNode

-- | Existentially wrapped table node in an arbitrary scope @n@.
data SomeScopedNode (n :: S) where
  SomeScopedNode :: (TensorScalar a) => !(RawNode n i a) -> SomeScopedNode n

hNodeArgsDigests :: HNodeArgs n specs -> [Digest]
hNodeArgsDigests HNNil = []
hNodeArgsDigests (HNCons n rest) = rawNodeDigest n : hNodeArgsDigests rest

-- | Shared multi-output kernel invocation carrying a single canonical Merkle
-- SHA-256 call 'Digest'. Multiple 'NKernelPrim' projections sharing the same
-- 'KernelCall' execute the kernel ONCE and materialize all outputs cleanly.
data KernelCall (n :: S) (inSpecs :: [(IxKind, K.Type)]) (outSpecs :: [(IxKind, K.Type)]) = KernelCall
  { kcDigest :: !Digest,
    kcSpec :: !(KernelPrimSpec inSpecs outSpecs),
    kcArgs :: !(HNodeArgs n inSpecs)
  }

newtype KernelCallS inSpecs outSpecs (n :: S) = KernelCallS {unKernelCallS :: KernelCall n inSpecs outSpecs}

instance Sinkable (KernelCallS inSpecs outSpecs) where
  sinkabilityProof _ = error "KernelCallS.sinkabilityProof: use O(1) sinkKernelCall"

sinkKernelCall :: (DExt n l) => KernelCall n inSpecs outSpecs -> KernelCall l inSpecs outSpecs
sinkKernelCall = unKernelCallS . sink . KernelCallS
{-# INLINE sinkKernelCall #-}

mkKernelCall ::
  KernelPrimSpec inSpecs outSpecs ->
  HNodeArgs n inSpecs ->
  KernelCall n inSpecs outSpecs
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

kernelAllOutDigests :: KernelCall n inSpecs outSpecs -> [Digest]
kernelAllOutDigests call =
  go 0 (kpOutShapes (kcSpec call))
  where
    go :: Int -> HShapes os -> [Digest]
    go _ HSNil = []
    go !k (HSCons _ rest) = kernelOutDigest (kcDigest call) k : go (k + 1) rest

-- | Single operand inside an unplanned N-ary Einstein contraction hypergraph.
data ContractOperand (n :: S) (a :: K.Type) where
  ContractOperand ::
    { coNode :: !(RawNode n j a),
      coLabels :: ![Int]
    } ->
    ContractOperand n a

newtype ContractOperandS a (n :: S) = ContractOperandS {unContractOperandS :: ContractOperand n a}

instance Sinkable (ContractOperandS a) where
  sinkabilityProof _ = error "ContractOperandS.sinkabilityProof: use O(1) sinkContractOperand"

sinkContractOperand :: (DExt n l) => ContractOperand n a -> ContractOperand l a
sinkContractOperand = unContractOperandS . sink . ContractOperandS
{-# INLINE sinkContractOperand #-}

-- | Unplanned N-ary Einstein contraction hypergraph specification.
data ContractSpec (n :: S) (i :: IxKind) (a :: K.Type) = ContractSpec
  { csOutShape :: !(SIx i),
    csOutLabels :: ![Int],
    csVertices :: !(Map.Map Int DimSpec),
    csOperands :: ![ContractOperand n a]
  }

newtype ContractSpecS i a (n :: S) = ContractSpecS {unContractSpecS :: ContractSpec n i a}

instance Sinkable (ContractSpecS i a) where
  sinkabilityProof _ = error "ContractSpecS.sinkabilityProof: use O(1) sinkContractSpec"

sinkContractSpec :: (DExt n l) => ContractSpec n i a -> ContractSpec l i a
sinkContractSpec = unContractSpecS . sink . ContractSpecS
{-# INLINE sinkContractSpec #-}

contractSpecDigest :: ContractSpec n i a -> Digest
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
data STMTabSlice (n :: S) a = STMTabSlice
  { smsTabId :: !(Name MTabR n),
    smsRowOff :: !(RawExpr n Int64),
    smsColOff :: !(RawExpr n Int64),
    smsRows :: !(RawExpr n Int64),
    smsCols :: !(RawExpr n Int64),
    smsRowStride :: !(RawExpr n Int64),
    smsOp :: !STSliceOp
  }

newtype STMTabSliceS a (n :: S) = STMTabSliceS {unSTMTabSliceS :: STMTabSlice n a}

instance Sinkable (STMTabSliceS a) where
  sinkabilityProof _ = error "STMTabSliceS.sinkabilityProof: use O(1) sinkSTMTabSlice"

sinkSTMTabSlice :: (DExt n l) => STMTabSlice n a -> STMTabSlice l a
sinkSTMTabSlice = unSTMTabSliceS . sink . STMTabSliceS
{-# INLINE sinkSTMTabSlice #-}

stMTabSliceDigest :: STMTabSlice n a -> Digest
stMTabSliceDigest s =
  mkIRDigest
    "STSlice"
    [encInt (nameId (smsTabId s)), encInt (fromEnum (smsOp s))]
    [ rawExprDigest (smsRowOff s),
      rawExprDigest (smsColOff s),
      rawExprDigest (smsRows s),
      rawExprDigest (smsCols s),
      rawExprDigest (smsRowStride s)
    ]

-- | Structured Foil-scoped statements inside a rank-2 locally stateful 'RunST'
-- computation. Loop indices ('STFor', 'STParFor', 'STReduce') open fresh
-- 'NameBinder IxR' scopes; local 'RefR'\/'MTabR' names live in the enclosing
-- 'STProgram' \/ 'STMultiCall' scope.
data STStmt (n :: S) where
  STNewRef :: (TensorScalar a) => !(Name RefR n) -> !(RawExpr n a) -> STStmt n
  STWriteRef :: (TensorScalar a) => !(Name RefR n) -> !(RawExpr n a) -> STStmt n
  STNewMTab :: (TensorScalar a) => !(Name MTabR n) -> !(SIx i) -> !(RawNode n i a) -> STStmt n
  STWriteMTab :: (TensorScalar a) => !(Name MTabR n) -> !(SIx i) -> !(RawIx n i) -> !(RawExpr n a) -> STStmt n
  STAtomicAddMTab :: (TensorScalar a) => !(Name MTabR n) -> !(SIx i) -> !(RawIx n i) -> !(RawExpr n a) -> STStmt n
  STFor :: !(SIx i) -> !(NameBinder IxR n l) -> ![STStmt l] -> STStmt n
  STWhile :: !(RawExpr n Bool) -> ![STStmt n] -> STStmt n
  STWhen :: !(RawExpr n Bool) -> ![STStmt n] -> STStmt n
  STParFor :: !(SIx i) -> !(NameBinder IxR n l) -> ![STStmt l] -> STStmt n
  STReduce :: (TensorScalar a) => !(MonoidSpec a) -> !(SIx i) -> !(NameBinder IxR n l) -> !(RawExpr l a) -> !(Name RefR n) -> STStmt n
  STContractUpdate ::
    (TensorScalar a) =>
    !(SomeSemiring a) ->
    !STUpdateMode ->
    !(STMTabSlice n a) ->
    !(STMTabSlice n a) ->
    !(STMTabSlice n a) ->
    !STTriMask ->
    STStmt n

instance Sinkable STStmt where
  sinkabilityProof _ = error "STStmt.sinkabilityProof: use O(1) sinkSTStmt"

sinkSTStmt :: (DExt n l) => STStmt n -> STStmt l
sinkSTStmt = sink
{-# INLINE sinkSTStmt #-}

sinkClosedSTStmt :: STStmt VoidS -> STStmt n
sinkClosedSTStmt = sinkClosed
{-# INLINE sinkClosedSTStmt #-}

stStmtDigest :: STStmt n -> Digest
stStmtDigest = \case
  STNewRef r e -> mkIRDigest "STNewRef" [encInt (nameId r)] [rawExprDigest e]
  STWriteRef r e -> mkIRDigest "STWRef" [encInt (nameId r)] [rawExprDigest e]
  STNewMTab t s n -> mkIRDigest "STNewMT" [encInt (nameId t), sixDigest s] [rawNodeDigest n]
  STWriteMTab t s ix e -> mkIRDigest "STWMT" [encInt (nameId t), sixDigest s] [rawIxDigest ix, rawExprDigest e]
  STAtomicAddMTab t s ix e -> mkIRDigest "STAAMT" [encInt (nameId t), sixDigest s] [rawIxDigest ix, rawExprDigest e]
  STFor s b body -> mkIRDigest "STFor" [sixDigest s, encInt (binderId b)] (map stStmtDigest body)
  STWhile c body -> mkIRDigest "STWhile" [] (rawExprDigest c : map stStmtDigest body)
  STWhen c body -> mkIRDigest "STWhen" [] (rawExprDigest c : map stStmtDigest body)
  STParFor s b body -> mkIRDigest "STParFor" [sixDigest s, encInt (binderId b)] (map stStmtDigest body)
  STReduce m s b body rid -> mkIRDigest "STRed" [monoidSpecDigest m, sixDigest s, encInt (binderId b), encInt (nameId rid)] [rawExprDigest body]
  STContractUpdate sr mode sA sB sC tri ->
    mkIRDigest
      "STContUpd"
      [semiringDigest sr, encInt (fromEnum mode), encInt (fromEnum tri)]
      [stMTabSliceDigest sA, stMTabSliceDigest sB, stMTabSliceDigest sC]

-- | Scoped 'TensorST' program introducing local 'RefR'\/'MTabR' names in an
-- extended scope @l@ (statically preventing local refs\/mtabs from escaping).
data STProgram (n :: S) (res :: S -> K.Type) where
  STProgram ::
    (DExt n l) =>
    ![STStmt l] ->
    !(res l) ->
    STProgram n res

newtype STProgramS (res :: S -> K.Type) (n :: S) = STProgramS {unSTProgramS :: STProgram n res}

instance Sinkable (STProgramS res) where
  sinkabilityProof _ = error "STProgramS.sinkabilityProof: use O(1) sinkSTProgram"

sinkSTProgram :: (DExt n l) => STProgram n res -> STProgram l res
sinkSTProgram = unSTProgramS . sink . STProgramS
{-# INLINE sinkSTProgram #-}

-- | Static semantic violation detected in a 'TensorST' IR program.
data STValidationError
  = STOuterRefWriteInParFor !Int
  | STMTabAllocInParFor !Int
  | STNestedCollectiveInParFor !String
  | STCollectiveInScalarST !String
  deriving stock (Eq, Ord, Show)

validateSTProgram :: STProgram n res -> Either STValidationError ()
validateSTProgram (STProgram stms _) = validateSTStmts False IS.empty stms

validateSTScalarProgram :: STProgram n (RawExprS a) -> Either STValidationError ()
validateSTScalarProgram (STProgram stms (RawExprS resE)) =
  evalState (liftA2 (>>) (validateSTScalarStmtsM stms) (validateExprNestedSTM resE)) (Set.empty, Set.empty)

validateSTStmts :: Bool -> IS.IntSet -> [STStmt n] -> Either STValidationError ()
validateSTStmts inPar0 localRefs0 stms0 =
  evalState (fmap snd <$> goList inPar0 localRefs0 stms0) (Set.empty, Set.empty)
  where
    goList :: Bool -> IS.IntSet -> [STStmt m] -> State (Set.Set Digest, Set.Set Digest) (Either STValidationError (IS.IntSet, ()))
    goList _ loc [] = pure (Right (loc, ()))
    goList inPar loc (s : ss) = do
      r <- goStmt inPar loc s
      case r of
        Left err -> pure (Left err)
        Right loc' -> goList inPar loc' ss

    goStmt :: Bool -> IS.IntSet -> STStmt m -> State (Set.Set Digest, Set.Set Digest) (Either STValidationError IS.IntSet)
    goStmt inPar loc = \case
      STNewRef rid e -> do
        r <- validateExprNestedSTM e
        pure (r >> Right (if inPar then IS.insert (nameId rid) loc else loc))
      STWriteRef rid e -> do
        r <- validateExprNestedSTM e
        pure $ do
          r
          if inPar && not (IS.member (nameId rid) loc)
            then Left (STOuterRefWriteInParFor (nameId rid))
            else Right loc
      STNewMTab tid _ n -> do
        r <- validateNodeNestedSTM n
        pure $ do
          r
          if inPar
            then Left (STMTabAllocInParFor (nameId tid))
            else Right loc
      STWriteMTab _ _ ix e -> do
        r1 <- validateIxNestedSTM ix
        r2 <- validateExprNestedSTM e
        pure (r1 >> r2 >> Right loc)
      STAtomicAddMTab _ _ ix e -> do
        r1 <- validateIxNestedSTM ix
        r2 <- validateExprNestedSTM e
        pure (r1 >> r2 >> Right loc)
      STFor _ _ body -> do
        r <- goList inPar loc body
        pure (r >> Right loc)
      STWhile c body -> do
        r1 <- validateExprNestedSTM c
        r2 <- goList inPar loc body
        pure (r1 >> r2 >> Right loc)
      STWhen c body -> do
        r1 <- validateExprNestedSTM c
        r2 <- goList inPar loc body
        pure (r1 >> r2 >> Right loc)
      STParFor _ _ body ->
        if inPar
          then pure (Left (STNestedCollectiveInParFor "STParFor"))
          else do
            r <- goList True IS.empty body
            pure (r >> Right loc)
      STReduce _ _ _ body _ ->
        if inPar
          then pure (Left (STNestedCollectiveInParFor "STReduce"))
          else do
            r <- validateExprNestedSTM body
            pure (r >> Right loc)
      STContractUpdate _ _ sA sB sC _ ->
        if inPar
          then pure (Left (STNestedCollectiveInParFor "STContractUpdate"))
          else do
            r1 <- validateSliceNestedSTM sA
            r2 <- validateSliceNestedSTM sB
            r3 <- validateSliceNestedSTM sC
            pure (r1 >> r2 >> r3 >> Right loc)

validateSTScalarStmtsM :: [STStmt m] -> State (Set.Set Digest, Set.Set Digest) (Either STValidationError ())
validateSTScalarStmtsM [] = pure (Right ())
validateSTScalarStmtsM (s : ss) = do
  r <- case s of
    STNewRef _ e -> validateExprNestedSTM e
    STWriteRef _ e -> validateExprNestedSTM e
    STNewMTab _ _ n -> validateNodeNestedSTM n
    STWriteMTab _ _ ix e -> liftA2 (>>) (validateIxNestedSTM ix) (validateExprNestedSTM e)
    STAtomicAddMTab _ _ ix e -> liftA2 (>>) (validateIxNestedSTM ix) (validateExprNestedSTM e)
    STFor _ _ body -> validateSTScalarStmtsM body
    STWhile c body -> liftA2 (>>) (validateExprNestedSTM c) (validateSTScalarStmtsM body)
    STWhen c body -> liftA2 (>>) (validateExprNestedSTM c) (validateSTScalarStmtsM body)
    STParFor {} -> pure (Left (STCollectiveInScalarST "STParFor"))
    STReduce {} -> pure (Left (STCollectiveInScalarST "STReduce"))
    STContractUpdate {} -> pure (Left (STCollectiveInScalarST "STContractUpdate"))
  case r of
    Left err -> pure (Left err)
    Right () -> validateSTScalarStmtsM ss

validateSliceNestedSTM :: STMTabSlice m a -> State (Set.Set Digest, Set.Set Digest) (Either STValidationError ())
validateSliceNestedSTM s =
  go [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]
  where
    go [] = pure (Right ())
    go (e : es) = do
      r <- validateExprNestedSTM e
      case r of
        Left err -> pure (Left err)
        Right () -> go es

-- | Memoized nested-ST validator (eliminates exponential DAG blowup on shared RawExprs).
validateExprNestedSTM :: RawExpr m a -> State (Set.Set Digest, Set.Set Digest) (Either STValidationError ())
validateExprNestedSTM expr = do
  let dig = rawExprDigest expr
  seen <- gets (Set.member dig . fst)
  if seen
    then pure (Right ())
    else do
      r <- case expr of
        ELit {} -> pure (Right ())
        EScalarVar {} -> pure (Right ())
        EOrd _ ix -> validateIxNestedSTM ix
        EShapeSize {} -> pure (Right ())
        EUnOp _ _ x -> validateExprNestedSTM x
        EBinOp _ _ x y -> seqE (validateExprNestedSTM x) (validateExprNestedSTM y)
        ECmp _ _ x y -> seqE (validateExprNestedSTM x) (validateExprNestedSTM y)
        ESelect _ c t f -> seqE (validateExprNestedSTM c) (seqE (validateExprNestedSTM t) (validateExprNestedSTM f))
        EIf _ c t f -> seqE (validateExprNestedSTM c) (seqE (validateExprNestedSTM t) (validateExprNestedSTM f))
        ELet _ _ rE b -> seqE (validateExprNestedSTM rE) (validateExprNestedSTM b)
        ECast _ x -> validateExprNestedSTM x
        ERealPart _ x -> validateExprNestedSTM x
        EImagPart _ x -> validateExprNestedSTM x
        EMkComplex _ rE i -> seqE (validateExprNestedSTM rE) (validateExprNestedSTM i)
        EIndex _ n ix -> seqE (validateNodeNestedSTM n) (validateIxNestedSTM ix)
        EReduce _ _ _ _ b -> validateExprNestedSTM b
        EScalarPrim _ _ args -> validateHExprNestedSTM args
        EAnnotate _ _ x -> validateExprNestedSTM x
        EReadSTRef {} -> pure (Right ())
        EReadMTab _ _ _ ix -> validateIxNestedSTM ix
        ERunSTScalar _ (STProgram stms (RawExprS resE)) -> seqE (validateSTScalarStmtsM stms) (validateExprNestedSTM resE)
        EGuardedAffine _ _ ix _ b -> seqE (validateIxNestedSTM ix) (validateExprNestedSTM b)
      case r of
        Right () -> modify' (\(es, ns) -> (Set.insert dig es, ns)) >> pure (Right ())
        Left err -> pure (Left err)
  where
    seqE m1 m2 = do
      r1 <- m1
      case r1 of
        Left err -> pure (Left err)
        Right () -> m2

validateHExprNestedSTM :: HExprArgs m ts -> State (Set.Set Digest, Set.Set Digest) (Either STValidationError ())
validateHExprNestedSTM HANil = pure (Right ())
validateHExprNestedSTM (HACons e rest) = do
  r <- validateExprNestedSTM e
  case r of
    Left err -> pure (Left err)
    Right () -> validateHExprNestedSTM rest

validateIxNestedSTM :: RawIx m i -> State (Set.Set Digest, Set.Set Digest) (Either STValidationError ())
validateIxNestedSTM = \case
  RIxPair a b -> validateIxNestedSTM a >>= either (pure . Left) (const (validateIxNestedSTM b))
  RIxFst p -> validateIxNestedSTM p
  RIxSnd p -> validateIxNestedSTM p
  RIxInL _ a -> validateIxNestedSTM a
  RIxInR _ b -> validateIxNestedSTM b
  RIxTag _ a -> validateIxNestedSTM a
  RIxUntag a -> validateIxNestedSTM a
  RIxApplyIso _ a -> validateIxNestedSTM a
  RIxApplyPrism _ a -> validateIxNestedSTM a
  RIxFromOrd _ e -> validateExprNestedSTM e
  _ -> pure (Right ())

validateNodeNestedSTM :: RawNode m i a -> State (Set.Set Digest, Set.Set Digest) (Either STValidationError ())
validateNodeNestedSTM node = do
  let dig = rawNodeDigest node
  seen <- gets (Set.member dig . snd)
  if seen
    then pure (Right ())
    else do
      r <- case node of
        NFor _ _ _ b -> validateExprNestedSTM b
        NRunST _ _ prog -> pure (validateSTProgram prog)
        NRunSTOut _ (STMultiCall _ stms _) _ -> pure (validateSTStmts False IS.empty stms)
        NReindex _ _ n -> validateNodeNestedSTM n
        NAnnotate _ _ n -> validateNodeNestedSTM n
        _ -> pure (Right ())
      case r of
        Right () -> modify' (\(es, ns) -> (es, Set.insert dig ns)) >> pure (Right ())
        Left err -> pure (Left err)

assertValidSTStmts :: String -> [STStmt n] -> ()
assertValidSTStmts ctx stms =
  case validateSTStmts False IS.empty stms of
    Right () -> ()
    Left err -> error (ctx <> ": invalid TensorST IR: " <> show err)

assertValidSTScalarProgram :: String -> STProgram n (RawExprS a) -> ()
assertValidSTScalarProgram ctx prog =
  case validateSTScalarProgram prog of
    Right () -> ()
    Left err -> error (ctx <> ": invalid TensorST scalar IR: " <> show err)

-- | Heterogeneous list of output @(shape, frozen MTab Name)@ specifications for a
-- multi-output 'NRunSTOut' call.
data STOutSpecs (n :: S) (outs :: [(IxKind, K.Type)]) where
  STONil :: STOutSpecs n '[]
  STOCons :: (TensorScalar a) => !(SIx i) -> !(Name MTabR n) -> !(STOutSpecs n rest) -> STOutSpecs n ('(i, a) ': rest)

stOutSpecsShapes :: STOutSpecs n outs -> HShapes outs
stOutSpecsShapes STONil = HSNil
stOutSpecsShapes (STOCons sh _ rest) = HSCons sh (stOutSpecsShapes rest)

stOutSpecsIds :: STOutSpecs n outs -> [Int]
stOutSpecsIds STONil = []
stOutSpecsIds (STOCons _ rid rest) = nameId rid : stOutSpecsIds rest

stOutSpecsNames :: STOutSpecs n outs -> [Name MTabR n]
stOutSpecsNames STONil = []
stOutSpecsNames (STOCons _ rid rest) = rid : stOutSpecsNames rest

stOutSpecsDigest :: STOutSpecs n outs -> [BS.ByteString]
stOutSpecsDigest STONil = []
stOutSpecsDigest (STOCons sh rid rest) = sixDigest sh : encInt (nameId rid) : stOutSpecsDigest rest

-- | Shared multi-output 'TensorST' call referenced by sibling 'NRunSTOut'
-- projections (executes once and freezes all output 'MTab's in a single pass).
data STMultiCall (n :: S) (outs :: [(IxKind, K.Type)]) where
  STMultiCall ::
    (DExt n l) =>
    { smcDigest :: !Digest,
      smcStmts :: ![STStmt l],
      smcOuts :: !(STOutSpecs l outs)
    } ->
    STMultiCall n outs

newtype STMultiCallS outs (n :: S) = STMultiCallS {unSTMultiCallS :: STMultiCall n outs}

instance Sinkable (STMultiCallS outs) where
  sinkabilityProof _ = error "STMultiCallS.sinkabilityProof: use O(1) sinkSTMultiCall"

sinkSTMultiCall :: (DExt n l) => STMultiCall n outs -> STMultiCall l outs
sinkSTMultiCall = unSTMultiCallS . sink . STMultiCallS
{-# INLINE sinkSTMultiCall #-}

mkSTMultiCall :: (DExt n l) => [STStmt l] -> STOutSpecs l outs -> STMultiCall n outs
mkSTMultiCall stms outs =
  STMultiCall
    { smcDigest = mkIRDigest "STMulti" (stOutSpecsDigest outs) (map stStmtDigest stms),
      smcStmts = stms,
      smcOuts = outs
    }

stMultiOutDigest :: Digest -> Int -> Digest
stMultiOutDigest callD idx = mkIRDigest "STOut" [encInt idx] [callD]

stMultiAllOutDigests :: STMultiCall n outs -> [Digest]
stMultiAllOutDigests (STMultiCall dig _ outs) = go 0 outs
  where
    go :: Int -> STOutSpecs l os -> [Digest]
    go _ STONil = []
    go k (STOCons _ _ rest) = stMultiOutDigest dig k : go (k + 1) rest

-- | Write-only Foil-scoped statements inside a Dex-style commutative-monoid 'RunAccum'.
data AccumStmt (n :: S) (i :: IxKind) (a :: K.Type) where
  AccumWrite :: !(RawIx n i) -> !(RawExpr n a) -> AccumStmt n i a
  AccumParFor :: !(SIx j) -> !(NameBinder IxR n l) -> ![AccumStmt l i a] -> AccumStmt n i a
  AccumWhen :: !(RawExpr n Bool) -> ![AccumStmt n i a] -> AccumStmt n i a

newtype AccumStmtS i a (n :: S) = AccumStmtS {unAccumStmtS :: AccumStmt n i a}

instance Sinkable (AccumStmtS i a) where
  sinkabilityProof _ = error "AccumStmtS.sinkabilityProof: use O(1) sinkAccumStmt"

sinkAccumStmt :: (DExt n l) => AccumStmt n i a -> AccumStmt l i a
sinkAccumStmt = unAccumStmtS . sink . AccumStmtS
{-# INLINE sinkAccumStmt #-}

accumStmtDigest :: AccumStmt n i a -> Digest
accumStmtDigest = \case
  AccumWrite ix e -> mkIRDigest "AccW" [] [rawIxDigest ix, rawExprDigest e]
  AccumParFor s b body -> mkIRDigest "AccPF" [sixDigest s, encInt (binderId b)] (map accumStmtDigest body)
  AccumWhen c body -> mkIRDigest "AccWh" [] (rawExprDigest c : map accumStmtDigest body)

newtype AccumProgram (n :: S) (i :: IxKind) (a :: K.Type) = AccumProgram
  { accumStmts :: [AccumStmt n i a]
  }

newtype AccumProgramS i a (n :: S) = AccumProgramS {unAccumProgramS :: AccumProgram n i a}

instance Sinkable (AccumProgramS i a) where
  sinkabilityProof _ = error "AccumProgramS.sinkabilityProof: use O(1) sinkAccumProgram"

sinkAccumProgram :: (DExt n l) => AccumProgram n i a -> AccumProgram l i a
sinkAccumProgram = unAccumProgramS . sink . AccumProgramS
{-# INLINE sinkAccumProgram #-}

-- | First-order, Foil-scoped, Merkle-hashed table IR node.
data RawNode (n :: S) (i :: IxKind) (a :: K.Type) where
  NInput :: (TensorScalar a) => !Digest -> !Text.Text -> !(SIx i) -> RawNode n i a
  NFor :: (TensorScalar a) => !Digest -> !(SIx i) -> !(NameBinder IxR n l) -> !(RawExpr l a) -> RawNode n i a
  NReindex :: (TensorScalar a) => !Digest -> !(IxMorph i j) -> !(RawNode n j a) -> RawNode n i a
  NScatter ::
    (TensorScalar a) =>
    !Digest ->
    !(MonoidSpec a) ->
    !(SIx i) ->
    !(SIx j) ->
    !(NameBinder IxR n l) ->
    !(RawIx l i) ->
    !(RawExpr l a) ->
    RawNode n i a
  NRunAccum ::
    (TensorScalar a) =>
    !Digest ->
    !(MonoidSpec a) ->
    !(SIx i) ->
    !(AccumProgram n i a) ->
    RawNode n i a
  NRunST ::
    (TensorScalar a) =>
    !Digest ->
    !(SIx i) ->
    !(STProgram n (Name MTabR)) ->
    RawNode n i a
  NRunSTOut ::
    (TensorScalar a) =>
    !Digest ->
    !(STMultiCall n outs) ->
    !(OutIdx outs i a) ->
    RawNode n i a
  NScan ::
    (TensorScalar a) =>
    !Digest ->
    !(SIx i) ->
    !(RawExpr n a) ->
    !(RawNode n i a) ->
    !(NameBinder ScR n l1) ->
    !(NameBinder ScR l1 l2) ->
    !(RawExpr l2 a) ->
    RawNode n i a
  NAssocScan ::
    (TensorScalar a) =>
    !Digest ->
    !(MonoidSpec a) ->
    !(SIx i) ->
    !(RawNode n i a) ->
    RawNode n i a
  NContract ::
    (TensorScalar a) =>
    !Digest ->
    !(SomeSemiring a) ->
    !(ContractSpec n i a) ->
    RawNode n i a
  NKernelPrim ::
    (TensorScalar a) =>
    !Digest ->
    !(KernelCall n inSpecs outSpecs) ->
    !(OutIdx outSpecs i a) ->
    RawNode n i a
  NIterate ::
    (TensorScalar a) =>
    !Digest ->
    !(SIx steps) ->
    !(HNodeArgs n ctxSpecs) ->
    !(SIx st) ->
    !(SIx diag) ->
    !(RawNode n st a) ->
    !(RawNode VoidS (IxSum st diag) a) ->
    RawNode n (IxSum st (IxProd steps diag)) a
  NAnnotate ::
    (TensorScalar a) =>
    !Digest ->
    !PrimAttrMap ->
    !(RawNode n i a) ->
    RawNode n i a

newtype RawNodeS (i :: IxKind) (a :: K.Type) (n :: S) = RawNodeS {unRawNodeS :: RawNode n i a}

instance Sinkable (RawNodeS i a) where
  sinkabilityProof _ = error "RawNodeS.sinkabilityProof: use O(1) sinkNode"

sinkNode :: (DExt n l) => RawNode n i a -> RawNode l i a
sinkNode = unRawNodeS . sink . RawNodeS
{-# INLINE sinkNode #-}

sinkClosedNode :: RawNode VoidS i a -> RawNode n i a
sinkClosedNode = unRawNodeS . sinkClosed . RawNodeS
{-# INLINE sinkClosedNode #-}

rawNodeDigest :: RawNode n i a -> Digest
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

rawNodeShape :: RawNode n i a -> SIx i
rawNodeShape = \case
  NInput _ _ s -> s
  NFor _ s _ _ -> s
  NReindex _ m _ -> morphSrc m
  NScatter _ _ s _ _ _ _ -> s
  NRunAccum _ _ s _ -> s
  NRunST _ s _ -> s
  NRunSTOut _ (STMultiCall _ _ outs) idx -> outIdxShape (stOutSpecsShapes outs) idx
  NScan _ s _ _ _ _ _ -> s
  NAssocScan _ _ s _ -> s
  NContract _ _ cs -> csOutShape cs
  NKernelPrim _ call idx -> outIdxShape (kpOutShapes (kcSpec call)) idx
  NIterate _ steps _ st diag _ _ -> SIxSum st (SIxProd steps diag)
  NAnnotate _ _ n -> rawNodeShape n

newtype TNode (i :: IxKind) (a :: K.Type) = TNode {unTNode :: forall n. (Distinct n) => Scope n -> RawNode n i a}

buildNode :: TNode i a -> RawNode VoidS i a
buildNode (TNode f) = f emptyScope

liftRawNode :: RawNode VoidS i a -> TNode i a
liftRawNode n = TNode (\_ -> sinkClosedNode n)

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

-- | Compute free variable sets @(freeIx, freeSc, freeRefs, freeMTabs)@ for any
-- scoped 'RawNode', 'RawExpr', or 'RawIx' (memoized by Merkle 'Digest' for both
-- nodes and expressions).
type FreeVars = (IS.IntSet, IS.IntSet, IS.IntSet, IS.IntSet)

freeVarsOfNode :: RawNode n i a -> FreeVars
freeVarsOfNode root = evalState (fvNode root) (Map.empty, Map.empty)

freeVarsOfExpr :: RawExpr n a -> FreeVars
freeVarsOfExpr root = evalState (fvExpr root) (Map.empty, Map.empty)

freeVarsOfIx :: RawIx n i -> FreeVars
freeVarsOfIx root = evalState (fvIx root) (Map.empty, Map.empty)

type FVState = (Map.Map Digest FreeVars, Map.Map Digest FreeVars)

emptyFV :: FreeVars
emptyFV = (IS.empty, IS.empty, IS.empty, IS.empty)

mergeFV :: FreeVars -> FreeVars -> FreeVars
mergeFV (a1, b1, c1, d1) (a2, b2, c2, d2) =
  (IS.union a1 a2, IS.union b1 b2, IS.union c1 c2, IS.union d1 d2)

delIxFV :: Int -> FreeVars -> FreeVars
delIxFV v (a, b, c, d) = (IS.delete v a, b, c, d)

delScFV :: Int -> FreeVars -> FreeVars
delScFV v (a, b, c, d) = (a, IS.delete v b, c, d)

addRefFV :: Int -> FreeVars -> FreeVars
addRefFV v (a, b, c, d) = (a, b, IS.insert v c, d)

addMTabFV :: Int -> FreeVars -> FreeVars
addMTabFV v (a, b, c, d) = (a, b, c, IS.insert v d)

fvIsEmpty :: FreeVars -> Bool
fvIsEmpty (a, b, c, d) = IS.null a && IS.null b && IS.null c && IS.null d

fvIx :: RawIx m k -> State FVState FreeVars
fvIx = \case
  RIxVar v _ -> pure (IS.singleton (nameId v), IS.empty, IS.empty, IS.empty)
  RIxConst {} -> pure emptyFV
  RIxPair a b -> mergeFV <$> fvIx a <*> fvIx b
  RIxFst p -> fvIx p
  RIxSnd p -> fvIx p
  RIxInL _ a -> fvIx a
  RIxInR _ b -> fvIx b
  RIxTag _ a -> fvIx a
  RIxUntag a -> fvIx a
  RIxApplyIso _ a -> fvIx a
  RIxApplyPrism _ a -> fvIx a
  RIxFromOrd _ e -> fvExpr e

fvExpr :: RawExpr m b -> State FVState FreeVars
fvExpr expr = do
  let dig = rawExprDigest expr
  mHit <- gets (Map.lookup dig . fst)
  case mHit of
    Just r -> pure r
    Nothing -> do
      res <- case expr of
        ELit {} -> pure emptyFV
        EScalarVar _ v _ -> pure (IS.empty, IS.singleton (nameId v), IS.empty, IS.empty)
        EOrd _ ix -> fvIx ix
        EShapeSize {} -> pure emptyFV
        EUnOp _ _ x -> fvExpr x
        EBinOp _ _ x y -> mergeFV <$> fvExpr x <*> fvExpr y
        ECmp _ _ x y -> mergeFV <$> fvExpr x <*> fvExpr y
        ESelect _ c t f -> mergeFV <$> fvExpr c <*> (mergeFV <$> fvExpr t <*> fvExpr f)
        EIf _ c t f -> mergeFV <$> fvExpr c <*> (mergeFV <$> fvExpr t <*> fvExpr f)
        ELet _ b rhs body -> mergeFV <$> fvExpr rhs <*> (delScFV (binderId b) <$> fvExpr body)
        ECast _ x -> fvExpr x
        ERealPart _ x -> fvExpr x
        EImagPart _ x -> fvExpr x
        EMkComplex _ r i -> mergeFV <$> fvExpr r <*> fvExpr i
        EIndex _ n ix -> mergeFV <$> fvNode n <*> fvIx ix
        EReduce _ _ _ b body -> delIxFV (binderId b) <$> fvExpr body
        EScalarPrim _ _ args -> fvHExprs args
        EAnnotate _ _ x -> fvExpr x
        EReadSTRef _ r -> pure (IS.empty, IS.empty, IS.singleton (nameId r), IS.empty)
        EReadMTab _ t _ ix -> addMTabFV (nameId t) <$> fvIx ix
        ERunSTScalar _ (STProgram stms (RawExprS r)) -> fvSTBlock stms [] (Just r)
        EGuardedAffine _ _ ix b body -> mergeFV <$> fvIx ix <*> (delIxFV (binderId b) <$> fvExpr body)
      modify' (\(em, nm) -> (Map.insert dig res em, nm))
      pure res

fvHExprs :: HExprArgs m ts -> State FVState FreeVars
fvHExprs HANil = pure emptyFV
fvHExprs (HACons e rest) = mergeFV <$> fvExpr e <*> fvHExprs rest

fvHNodes :: HNodeArgs m specs -> State FVState FreeVars
fvHNodes HNNil = pure emptyFV
fvHNodes (HNCons n rest) = mergeFV <$> fvNode n <*> fvHNodes rest

collectAllSTBinders :: [STStmt m] -> (IS.IntSet, IS.IntSet)
collectAllSTBinders = foldl' go (IS.empty, IS.empty)
  where
    go (br, bm) = \case
      STNewRef rid _ -> (IS.insert (nameId rid) br, bm)
      STNewMTab tid _ _ -> (br, IS.insert (nameId tid) bm)
      STFor _ _ body -> let (br', bm') = collectAllSTBinders body in (IS.union br br', IS.union bm bm')
      STParFor _ _ body -> let (br', bm') = collectAllSTBinders body in (IS.union br br', IS.union bm bm')
      STWhile _ body -> let (br', bm') = collectAllSTBinders body in (IS.union br br', IS.union bm bm')
      STWhen _ body -> let (br', bm') = collectAllSTBinders body in (IS.union br br', IS.union bm bm')
      _ -> (br, bm)

fvSTBlock :: [STStmt m] -> [Name MTabR m] -> Maybe (RawExpr m2 b) -> State FVState FreeVars
fvSTBlock stms outMTabs mRes =
  let (boundRefs, boundMTabs) = collectAllSTBinders stms
      goSlice :: forall k c. STMTabSlice k c -> State FVState FreeVars
      goSlice s =
        addMTabFV (nameId (smsTabId s)) . foldl' mergeFV emptyFV
          <$> mapM fvExpr [smsRowOff s, smsColOff s, smsRows s, smsCols s, smsRowStride s]
      goST :: STStmt k -> State FVState FreeVars
      goST = \case
        STNewRef _ e -> fvExpr e
        STWriteRef rid e -> addRefFV (nameId rid) <$> fvExpr e
        STNewMTab _ _ n -> fvNode n
        STWriteMTab tid _ ix e ->
          addMTabFV (nameId tid) <$> (mergeFV <$> fvIx ix <*> fvExpr e)
        STAtomicAddMTab tid _ ix e ->
          addMTabFV (nameId tid) <$> (mergeFV <$> fvIx ix <*> fvExpr e)
        STFor _ b body -> delIxFV (binderId b) . foldl' mergeFV emptyFV <$> mapM goST body
        STWhile c body -> mergeFV <$> fvExpr c <*> (foldl' mergeFV emptyFV <$> mapM goST body)
        STWhen c body -> mergeFV <$> fvExpr c <*> (foldl' mergeFV emptyFV <$> mapM goST body)
        STParFor _ b body -> delIxFV (binderId b) . foldl' mergeFV emptyFV <$> mapM goST body
        STReduce _ _ b body rid ->
          addRefFV (nameId rid) . delIxFV (binderId b) <$> fvExpr body
        STContractUpdate _ _ sA sB sC _ ->
          foldl' mergeFV emptyFV <$> mapM goSlice [sA, sB, sC]
   in do
        sRes <- foldl' mergeFV emptyFV <$> mapM goST stms
        rRes <- maybe (pure emptyFV) fvExpr mRes
        let outFV = (IS.empty, IS.empty, IS.empty, IS.fromList (map nameId outMTabs))
            (fi, fs, fr, fm) = mergeFV outFV (mergeFV sRes rRes)
        pure (fi, fs, IS.difference fr boundRefs, IS.difference fm boundMTabs)

fvAcc :: AccumStmt m j b -> State FVState FreeVars
fvAcc = \case
  AccumWrite ix e -> mergeFV <$> fvIx ix <*> fvExpr e
  AccumParFor _ b body -> delIxFV (binderId b) . foldl' mergeFV emptyFV <$> mapM fvAcc body
  AccumWhen c body -> mergeFV <$> fvExpr c <*> (foldl' mergeFV emptyFV <$> mapM fvAcc body)

fvNode :: RawNode m j b -> State FVState FreeVars
fvNode node = do
  let dig = rawNodeDigest node
  mHit <- gets (Map.lookup dig . snd)
  case mHit of
    Just r -> pure r
    Nothing -> do
      res <- case node of
        NInput {} -> pure emptyFV
        NFor _ _ b body -> delIxFV (binderId b) <$> fvExpr body
        NReindex _ _ inner -> fvNode inner
        NScatter _ _ _ _ b dstIx valE -> delIxFV (binderId b) <$> (mergeFV <$> fvIx dstIx <*> fvExpr valE)
        NRunAccum _ _ _ (AccumProgram stms) -> foldl' mergeFV emptyFV <$> mapM fvAcc stms
        NRunST _ _ (STProgram stms resT) -> fvSTBlock stms [resT] (Nothing :: Maybe (RawExpr VoidS Int64))
        NRunSTOut _ (STMultiCall _ stms outs) _ -> fvSTBlock stms (stOutSpecsNames outs) (Nothing :: Maybe (RawExpr VoidS Int64))
        NScan _ _ initE xs bC bX stepE ->
          mergeFV <$> fvExpr initE <*> (mergeFV <$> fvNode xs <*> (delScFV (binderId bC) . delScFV (binderId bX) <$> fvExpr stepE))
        NAssocScan _ _ _ xs -> fvNode xs
        NContract _ _ spec -> foldl' mergeFV emptyFV <$> mapM (\(ContractOperand n _) -> fvNode n) (csOperands spec)
        NKernelPrim _ call _ -> fvHNodes (kcArgs call)
        NIterate _ _ ctxs _ _ initN _ ->
          mergeFV <$> fvHNodes ctxs <*> fvNode initN
        NAnnotate _ _ inner -> fvNode inner
      modify' (\(em, nm) -> (em, Map.insert dig res nm))
      pure res

-- | Check whether a 'RawNode' has zero free variables (memoized by 'Digest').
nodeIsClosed :: RawNode n i a -> Bool
nodeIsClosed = fvIsEmpty . freeVarsOfNode

-- | Lightweight static closure witness: narrows @RawNode n i a@ to
-- @RawNode VoidS i a@ iff all free variable sets are empty.
tryCloseNode :: RawNode n i a -> Maybe (RawNode VoidS i a)
tryCloseNode n = unRawNodeS <$> unsafeCloseIfEmpty (nodeIsClosed n) (RawNodeS n)

tryCloseExpr :: RawExpr n a -> Maybe (RawExpr VoidS a)
tryCloseExpr e = unRawExprS <$> unsafeCloseIfEmpty (fvIsEmpty (freeVarsOfExpr e)) (RawExprS e)

tryCloseIx :: RawIx n i -> Maybe (RawIx VoidS i)
tryCloseIx ix = unRawIxS <$> unsafeCloseIfEmpty (fvIsEmpty (freeVarsOfIx ix)) (RawIxS ix)

-- | Memoize a closed 'TNode' ONCE into a canonical @RawNode VoidS i a@ built
-- from 'emptyScope' (so closed nodes automatically get canonical α-equivalent
-- binder IDs and Merkle digests with zero hash-band collisions!); open 'TNode's
-- remain scope-polymorphic and are memoized via 'memoScope'.
memoClosedNode ::
  (TensorScalar a) =>
  TNode i a ->
  Either (RawNode VoidS i a) (TNode i a)
memoClosedNode tn@(TNode mkN) =
  let isClosed = withProbeScope (\sc -> nodeIsClosed (mkN sc))
   in if isClosed
        then
          let !raw = mkN emptyScope
           in Left raw
        else Right tn

fromNode :: forall i a. (TensorScalar a) => TNode i a -> Tab i (Expr a)
fromNode tn =
  case memoClosedNode tn of
    Left raw ->
      Tab (rawNodeShape raw) $ \case
        IxExprConst rIx -> ExprConst (mkIndex raw rIx)
        ix -> mkExprOpen (\sc -> mkIndex (sinkClosedNode raw) (evalIxExpr sc ix))
    Right (TNode mkN) ->
      let mkNMemo :: forall n. (Distinct n) => Scope n -> RawNodeS i a n
          mkNMemo = memoScope (\sc -> RawNodeS (mkN sc))
          !sh = withProbeScope (\sc -> rawNodeShape (mkN sc))
       in Tab sh (\ix -> mkExprOpen (\sc -> mkIndex (unRawNodeS (mkNMemo sc)) (evalIxExpr sc ix)))

-- | Materialize a 'Tab' into a shareable 'TNode' IR node (with automatic
-- η-contraction: @forIx (\\i -> n ! i) === n@).
materialize :: (TensorScalar a) => Tab i (Expr a) -> TNode i a
materialize (Tab sh f) = TNode $ \sc ->
  withFresh sc $ \b sc' ->
    let body = unExpr (f (ixExprFromVar (nameOf b) sh)) sc'
     in case body of
          EIndex _ inner (RIxVar v s')
            | v == nameOf b, Just Refl <- eqSIx sh s' ->
                case tryCloseNode inner of
                  Just closed -> sinkClosedNode closed
                  Nothing -> mkFor sh b body
          _ -> mkFor sh b body

--------------------------------------------------------------------------------
-- 6. Smart Constructors (Merkle-Hashed & Locally Simplifying)
--------------------------------------------------------------------------------

mkLit :: forall a n. (TensorScalar a, Show a) => a -> RawExpr n a
mkLit x = ELit (mkIRDigest "Lit" [encText (scalarName (Proxy @a)), encText (Text.pack (show x))] []) x

mkScalarVar :: forall a n. (TensorScalar a) => Name ScR n -> Text.Text -> RawExpr n a
mkScalarVar v nm = EScalarVar (mkIRDigest "SVar" [encInt (nameId v), encText nm, encText (scalarName (Proxy @a))] []) v nm

mkOrd :: RawIx n i -> RawExpr n Int64
mkOrd ix = EOrd (mkIRDigest "Ord" [] [rawIxDigest ix]) ix

mkShapeSize :: SIx i -> RawExpr n Int64
mkShapeSize sh = EShapeSize (mkIRDigest "ShSz" [sixDigest sh] []) sh

mkUnOp :: forall a n. (TensorScalar a) => ScalarUnOp a -> RawExpr n a -> RawExpr n a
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

mkBinOp :: forall a n. (TensorScalar a) => ScalarBinOp a -> RawExpr n a -> RawExpr n a -> RawExpr n a
mkBinOp op x y =
  let raw = EBinOp (mkIRDigest "BinOp" [binOpTag op, encText (scalarName (Proxy @a))] [rawExprDigest x, rawExprDigest y]) op x y
      isPureSimple :: forall c. RawExpr n c -> Bool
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
      matchQuotRemAdd :: RawExpr n a -> RawExpr n a -> Maybe (RawExpr n a)
      matchQuotRemAdd a b =
        case (a, b) of
          (EBinOp _ BMul (ELit _ k1) (EBinOp _ BQuot e1 (ELit _ k2)), EBinOp _ BRem e2 (ELit _ k3))
            | k1 == k2 && k2 == k3 && rawExprDigest e1 == rawExprDigest e2 -> Just e1
          (EBinOp _ BMul (EBinOp _ BQuot e1 (ELit _ k2)) (ELit _ k1), EBinOp _ BRem e2 (ELit _ k3))
            | k1 == k2 && k2 == k3 && rawExprDigest e1 == rawExprDigest e2 -> Just e1
          _ -> Nothing
      int64NonNegLt :: Int64 -> RawExpr n Int64 -> Bool
      int64NonNegLt bound = \case
        ELit _ c -> c >= 0 && c < bound
        EOrd _ ix -> maybe False (\sz -> fromIntegral sz <= bound) (sixStaticSize (rawIxShape ix))
        EBinOp _ BRem a (ELit _ m) -> m > 0 && m <= bound && int64NonNeg a
        EAnnotate _ _ e -> int64NonNegLt bound e
        _ -> False
      int64NonNeg :: RawExpr n Int64 -> Bool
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
      matchMulBy :: Int64 -> RawExpr n Int64 -> Maybe (RawExpr n Int64)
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

mkCmp :: forall a n. (TensorScalar a, Ord a) => ScalarCmpOp -> RawExpr n a -> RawExpr n a -> RawExpr n Bool
mkCmp op x y =
  let isIntOrBool =
        isJust (eqT @a @Int64)
          || isJust (eqT @a @Int32)
          || isJust (eqT @a @Word64)
          || isJust (eqT @a @Word32)
          || isJust (eqT @a @Bool)
      isPureSimple :: RawExpr n a -> Bool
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

mkSelect :: forall a n. (TensorScalar a) => RawExpr n Bool -> RawExpr n a -> RawExpr n a -> RawExpr n a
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

mkIf :: forall a n. (TensorScalar a) => RawExpr n Bool -> RawExpr n a -> RawExpr n a -> RawExpr n a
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

mkLet :: forall a b n l. (TensorScalar a, TensorScalar b) => NameBinder ScR n l -> RawExpr n a -> RawExpr l b -> RawExpr n b
mkLet b rhs body =
  ELet
    (mkIRDigest "Let" [encInt (binderId b), encText (scalarName (Proxy @a)), encText (scalarName (Proxy @b))] [rawExprDigest rhs, rawExprDigest body])
    b
    rhs
    body

mkCast :: forall a b n. (TensorScalar a, TensorScalar b) => RawExpr n a -> RawExpr n b
mkCast x = ECast (mkIRDigest "Cast" [encText (scalarName (Proxy @a)), encText (scalarName (Proxy @b))] [rawExprDigest x]) x

mkRealPart :: forall n a. (TensorScalar (Complex a), TensorScalar a) => RawExpr n (Complex a) -> RawExpr n a
mkRealPart x = ERealPart (mkIRDigest "Re" [encText (scalarName (Proxy @a))] [rawExprDigest x]) x

mkImagPart :: forall n a. (TensorScalar (Complex a), TensorScalar a) => RawExpr n (Complex a) -> RawExpr n a
mkImagPart x = EImagPart (mkIRDigest "Im" [encText (scalarName (Proxy @a))] [rawExprDigest x]) x

mkMkComplex :: forall n a. (TensorScalar (Complex a), TensorScalar a) => RawExpr n a -> RawExpr n a -> RawExpr n (Complex a)
mkMkComplex r i = EMkComplex (mkIRDigest "MkC" [encText (scalarName (Proxy @a))] [rawExprDigest r, rawExprDigest i]) r i

mkIndex :: forall i a n. (TensorScalar a) => RawNode n i a -> RawIx n i -> RawExpr n a
mkIndex n ix = EIndex (mkIRDigest "Idx" [encText (scalarName (Proxy @a))] [rawNodeDigest n, rawIxDigest ix]) n ix

mkReduce :: forall i a n l. (TensorScalar a) => MonoidSpec a -> SIx i -> NameBinder IxR n l -> RawExpr l a -> RawExpr n a
mkReduce m s b body =
  EReduce (mkIRDigest "Red" [monoidSpecDigest m, sixDigest s, encInt (binderId b)] [rawExprDigest body]) m s b body

mkScalarPrim :: forall n args ret. (TensorScalar ret) => ScalarPrimSpec args ret -> HExprArgs n args -> RawExpr n ret
mkScalarPrim spec args =
  EScalarPrim (mkIRDigest "SPrim" [encText (spName spec), encText (scalarName (Proxy @ret))] (hExprArgsDigests args)) spec args

annotateAttrImms :: PrimAttrMap -> [BS.ByteString]
annotateAttrImms attrs =
  map encText (primAttrKeys attrs)
    <> maybe [] (\t -> [encText ("tag:" <> t)]) (lookupPrimAttr primTagAttrKey attrs)

mkAnnotateExpr :: (TensorScalar a) => PrimAttrMap -> RawExpr n a -> RawExpr n a
mkAnnotateExpr attrs e = EAnnotate (mkIRDigest "AnnE" (annotateAttrImms attrs) [rawExprDigest e]) attrs e

mkReadSTRef :: forall a n. (TensorScalar a) => Name RefR n -> RawExpr n a
mkReadSTRef rid =
  EReadSTRef (mkIRDigest "RdRef" [encInt (nameId rid), encText (scalarName (Proxy @a))] []) rid

mkReadMTab :: forall i a n. (TensorScalar a) => Name MTabR n -> SIx i -> RawIx n i -> RawExpr n a
mkReadMTab tid sh ix =
  EReadMTab (mkIRDigest "RdMT" [encInt (nameId tid), sixDigest sh, encText (scalarName (Proxy @a))] [rawIxDigest ix]) tid sh ix

mkRunSTScalar :: (TensorScalar a) => STProgram n (RawExprS a) -> RawExpr n a
mkRunSTScalar prog@(STProgram stms (RawExprS resE)) =
  ERunSTScalar (mkIRDigest "STSc" [] (map stStmtDigest stms <> [rawExprDigest resE])) prog

mkGuardedAffine :: forall i j a n l. (TensorScalar a) => IxAffine i j -> RawIx n i -> NameBinder IxR n l -> RawExpr l a -> RawExpr n a
mkGuardedAffine aff ix dstB body =
  EGuardedAffine
    (mkIRDigest "GAff" [affineDigest aff, encInt (binderId dstB), encText (scalarName (Proxy @a))] [rawIxDigest ix, rawExprDigest body])
    aff
    ix
    dstB
    body

mkInput :: forall i a n. (TensorScalar a) => Text.Text -> SIx i -> RawNode n i a
mkInput nm s = NInput (mkIRDigest "In" [encText nm, sixDigest s, encText (scalarName (Proxy @a))] []) nm s

mkFor :: forall i a n l. (TensorScalar a) => SIx i -> NameBinder IxR n l -> RawExpr l a -> RawNode n i a
mkFor s b body = NFor (mkIRDigest "For" [sixDigest s, encInt (binderId b), encText (scalarName (Proxy @a))] [rawExprDigest body]) s b body

mkReindex :: forall i j a n. (TensorScalar a) => IxMorph i j -> RawNode n j a -> RawNode n i a
mkReindex m n = NReindex (mkIRDigest "Reix" [morphDigest m] [rawNodeDigest n]) m n

mkScatter :: forall i j a n l. (TensorScalar a) => MonoidSpec a -> SIx i -> SIx j -> NameBinder IxR n l -> RawIx l i -> RawExpr l a -> RawNode n i a
mkScatter cm si sj b ix val =
  NScatter (mkIRDigest "Scat" [monoidSpecDigest cm, sixDigest si, sixDigest sj, encInt (binderId b)] [rawIxDigest ix, rawExprDigest val]) cm si sj b ix val

mkRunAccum :: forall n i a. (TensorScalar a) => MonoidSpec a -> SIx i -> AccumProgram n i a -> RawNode n i a
mkRunAccum cm s prog =
  NRunAccum (mkIRDigest "Acc" [monoidSpecDigest cm, sixDigest s] (map accumStmtDigest (accumStmts prog))) cm s prog

mkRunST :: forall n i a. (TensorScalar a) => SIx i -> STProgram n (Name MTabR) -> RawNode n i a
mkRunST s prog@(STProgram stms resTid) =
  NRunST (mkIRDigest "ST" [sixDigest s, encInt (nameId resTid)] (map stStmtDigest stms)) s prog

mkRunSTOut :: forall n outs i a. (TensorScalar a) => STMultiCall n outs -> OutIdx outs i a -> RawNode n i a
mkRunSTOut call@(STMultiCall dig _ _) idx =
  NRunSTOut (stMultiOutDigest dig (outIdxInt idx)) call idx

mkScan :: forall n l1 l2 i a. (TensorScalar a) => SIx i -> RawExpr n a -> RawNode n i a -> NameBinder ScR n l1 -> NameBinder ScR l1 l2 -> RawExpr l2 a -> RawNode n i a
mkScan s initE xs cB xB stepE =
  NScan (mkIRDigest "Scan" [sixDigest s, encInt (binderId cB), encInt (binderId xB)] [rawExprDigest initE, rawNodeDigest xs, rawExprDigest stepE]) s initE xs cB xB stepE

mkAssocScan :: forall n i a. (TensorScalar a) => MonoidSpec a -> SIx i -> RawNode n i a -> RawNode n i a
mkAssocScan m s xs =
  NAssocScan (mkIRDigest "AScan" [monoidSpecDigest m, sixDigest s] [rawNodeDigest xs]) m s xs

mkContract :: forall n i a. (TensorScalar a) => SomeSemiring a -> ContractSpec n i a -> RawNode n i a
mkContract sr spec =
  NContract (mkIRDigest "Cont" [semiringDigest sr] [contractSpecDigest spec]) sr spec

mkKernelPrimOut ::
  forall n inSpecs outSpecs i a.
  (TensorScalar a) =>
  KernelCall n inSpecs outSpecs ->
  OutIdx outSpecs i a ->
  RawNode n i a
mkKernelPrimOut call idx =
  NKernelPrim (kernelOutDigest (kcDigest call) (outIdxInt idx)) call idx

mkKernelPrimNode ::
  forall n inSpecs i a.
  (TensorScalar a) =>
  KernelPrimSpec inSpecs '[ '(i, a)] ->
  HNodeArgs n inSpecs ->
  RawNode n i a
mkKernelPrimNode spec args =
  mkKernelPrimOut (mkKernelCall spec args) OZ

iterStepInputName :: Text.Text
iterStepInputName = "__iter_t"

iterStateInputName :: Text.Text
iterStateInputName = "__iter_st"

iterCtxInputName :: Int -> Text.Text
iterCtxInputName k = "__iter_ctx_" <> Text.pack (show k)

mkIterate ::
  forall n steps ctxSpecs st diag a.
  (TensorScalar a) =>
  SIx steps ->
  HNodeArgs n ctxSpecs ->
  SIx st ->
  SIx diag ->
  RawNode n st a ->
  RawNode VoidS (IxSum st diag) a ->
  RawNode n (IxSum st (IxProd steps diag)) a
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

mkAnnotateNode :: (TensorScalar a) => PrimAttrMap -> RawNode n i a -> RawNode n i a
mkAnnotateNode attrs n = NAnnotate (mkIRDigest "AnnN" (annotateAttrImms attrs) [rawNodeDigest n]) attrs n

--------------------------------------------------------------------------------
-- 7. Monoid Fast-Path Classifier, Built-in Wrapper Instances & `TensorCarrier`
--------------------------------------------------------------------------------

peelAnnE :: RawExpr n a -> RawExpr n a
peelAnnE (EAnnotate _ _ e) = peelAnnE e
peelAnnE e = e

hasAnnTag :: Text.Text -> RawExpr n a -> Bool
hasAnnTag want (EAnnotate _ attrs inner) =
  lookupPrimAttr primTagAttrKey attrs == Just want || hasAnnTag want inner
hasAnnTag _ _ = False

isSVar :: Int -> RawExpr n a -> Bool
isSVar vid expr =
  case peelAnnE expr of
    EScalarVar _ v _ -> nameId v == vid
    _ -> False

isUnorderedVarPair :: Int -> Int -> RawExpr n a -> RawExpr n a -> Bool
isUnorderedVarPair vL vR a b =
  (isSVar vL a && isSVar vR b) || (isSVar vR a && isSVar vL b)

isZeroRawLit :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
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

isOneRawLit :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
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

isPosFloatDivZero :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
isPosFloatDivZero expr =
  case peelAnnE expr of
    EBinOp _ BDiv numE denE
      | Just Refl <- eqT @a @Float, ELit _ n <- peelAnnE numE, ELit _ d <- peelAnnE denE -> n > 0 && d == 0
      | Just Refl <- eqT @a @Double, ELit _ n <- peelAnnE numE, ELit _ d <- peelAnnE denE -> n > 0 && d == 0
    _ -> False

isNegFloatDivZero :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
isNegFloatDivZero expr =
  case peelAnnE expr of
    EUnOp _ UNeg inner -> isPosFloatDivZero inner
    EBinOp _ BDiv numE denE
      | Just Refl <- eqT @a @Float, ELit _ n <- peelAnnE numE, ELit _ d <- peelAnnE denE -> n < 0 && d == 0
      | Just Refl <- eqT @a @Double, ELit _ n <- peelAnnE numE, ELit _ d <- peelAnnE denE -> n < 0 && d == 0
    _ -> False

isMinIdRawLit :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
isMinIdRawLit expr =
  case peelAnnE expr of
    ELit _ v -> Just v == scalarMinIdentity (Proxy @a)
    e -> isNegFloatDivZero e

isMaxIdRawLit :: forall n a. (TensorScalar a) => RawExpr n a -> Bool
isMaxIdRawLit expr =
  case peelAnnE expr of
    ELit _ v -> Just v == scalarMaxIdentity (Proxy @a)
    e -> isPosFloatDivZero e

matchMaxVars :: Int -> Int -> RawExpr n a -> Bool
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

matchMinVars :: Int -> Int -> RawExpr n a -> Bool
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

matchXorVars :: Int -> Int -> RawExpr n Bool -> Bool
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

classifyMonoidFastKind :: forall n a. (TensorScalar a) => RawExpr VoidS a -> Int -> Int -> RawExpr n a -> MonoidFastKind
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

-- | Memoized count of occurrences of scalar variable @target@ (capped at 2
-- since callers only check @> 1@, avoiding exponential DAG blowup).
countScalarVarUses :: Int -> RawExpr n b -> Int
countScalarVarUses target root = evalState (goE root) Map.empty
  where
    capAdd :: Int -> Int -> Int
    capAdd a b = min 2 (a + b)

    goIx :: RawIx m k -> State (Map.Map Digest Int) Int
    goIx = \case
      RIxPair a b -> capAdd <$> goIx a <*> goIx b
      RIxFst p -> goIx p
      RIxSnd p -> goIx p
      RIxInL _ a -> goIx a
      RIxInR _ b -> goIx b
      RIxTag _ a -> goIx a
      RIxUntag a -> goIx a
      RIxApplyIso _ a -> goIx a
      RIxApplyPrism _ a -> goIx a
      RIxFromOrd _ e -> goE e
      _ -> pure 0

    goH :: HExprArgs m ts -> State (Map.Map Digest Int) Int
    goH HANil = pure 0
    goH (HACons e rest) = capAdd <$> goE e <*> goH rest

    goE :: RawExpr m c -> State (Map.Map Digest Int) Int
    goE expr = do
      let dig = rawExprDigest expr
      mHit <- gets (Map.lookup dig)
      case mHit of
        Just n -> pure n
        Nothing -> do
          n <- case expr of
            EScalarVar _ v _ -> pure (if nameId v == target then 1 else 0)
            EOrd _ ix -> goIx ix
            EUnOp _ _ x -> goE x
            EBinOp _ _ x y -> capAdd <$> goE x <*> goE y
            ECmp _ _ x y -> capAdd <$> goE x <*> goE y
            ESelect _ c t f -> capAdd <$> goE c <*> (capAdd <$> goE t <*> goE f)
            EIf _ c t f -> capAdd <$> goE c <*> (capAdd <$> goE t <*> goE f)
            ELet _ b rhs body ->
              capAdd <$> goE rhs <*> (if binderId b == target then pure 0 else goE body)
            ECast _ x -> goE x
            ERealPart _ x -> goE x
            EImagPart _ x -> goE x
            EMkComplex _ r i -> capAdd <$> goE r <*> goE i
            EIndex _ _ ix -> goIx ix
            EReduce _ _ _ _ body -> goE body
            EScalarPrim _ _ args -> goH args
            EAnnotate _ _ x -> goE x
            EReadMTab _ _ _ ix -> goIx ix
            EGuardedAffine _ _ ix _ body -> capAdd <$> goIx ix <*> goE body
            _ -> pure 0
          modify' (Map.insert dig n)
          pure n

mkMonoidSpecWithKind ::
  forall l1 l2 a.
  (TensorScalar a, DExt VoidS l1, DExt l1 l2) =>
  MonoidFastKind ->
  RawExpr VoidS a ->
  NameBinder ScR VoidS l1 ->
  NameBinder ScR l1 l2 ->
  RawExpr l2 a ->
  MonoidSpec a
mkMonoidSpecWithKind fk emptyE bL bR combE =
  let vL = binderId bL
      vR = binderId bR
   in MonoidSpec
        { msDigest =
            mkIRDigest
              "MonSpec"
              [encText (scalarName (Proxy @a)), encInt vL, encInt vR, encInt (fromEnum fk)]
              [rawExprDigest emptyE, rawExprDigest combE],
          msEmpty = emptyE,
          msLhsBinder = bL,
          msRhsBinder = bR,
          msCombine = combE,
          msShareLhs = countScalarVarUses vL combE > 1,
          msShareRhs = countScalarVarUses vR combE > 1,
          msFastKind = fk
        }

mkMonoidSpec ::
  forall l1 l2 a.
  (TensorScalar a, DExt VoidS l1, DExt l1 l2) =>
  RawExpr VoidS a ->
  NameBinder ScR VoidS l1 ->
  NameBinder ScR l1 l2 ->
  RawExpr l2 a ->
  MonoidSpec a
mkMonoidSpec emptyE bL bR combE =
  mkMonoidSpecWithKind (classifyMonoidFastKind emptyE (binderId bL) (binderId bR) combE) emptyE bL bR combE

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

evalHExprsDSL :: (Distinct n) => Scope n -> HExprsDSL ts -> HExprArgs n ts
evalHExprsDSL _ HDNil = HANil
evalHExprsDSL sc (HDCons e rest) = HACons (unExpr e sc) (evalHExprsDSL sc rest)

evalHExprsDSLConst :: HExprsDSL ts -> Maybe (HExprArgs VoidS ts)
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
    Nothing -> mkExprOpen (\sc -> mkScalarPrim spec (evalHExprsDSL sc args))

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
    ExprConst (EScalarPrim _ sp (HACons (x :: RawExpr VoidS xTy) (HACons _ HANil)))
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
    ExprConst (EScalarPrim _ sp (HACons _ (HACons (y :: RawExpr VoidS yTy) HANil)))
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
  let emptyRaw = unExpr (toStorageExpr (mempty :: m)) emptyScope
   in withFresh2 emptyScope $ \bL bR sc2 ->
        let lhsVal = fromStorageExpr (mkExprOpen (\sc -> mkScalarVar @(TensorStorage m) (mkHOASName (nameOf bL) sc) "mon_l")) :: m
            rhsVal = fromStorageExpr (mkExprOpen (\sc -> mkScalarVar @(TensorStorage m) (mkHOASName (nameOf bR) sc) "mon_r")) :: m
            combRaw = unExpr (toStorageExpr (lhsVal <> rhsVal)) sc2
         in mkMonoidSpec emptyRaw bL bR combRaw

-- | Built-in annotation payload recording the @(a, b)@ operand nodes of a
-- parallel associative affine recurrence scan @h[t] = a[t] * h[t-1] + b[t]@
-- implemented via 'NAssocScan' over 'SIMDPair' @(a, b)@, enabling exact
-- barrier-free O(log N) Forward, Reverse, and DOF differentiation.
data AffineScanAttr where
  AffineScanAttr ::
    (TensorScalar a) =>
    !(SIx i) ->
    !(RawNode VoidS i a) ->
    !(RawNode VoidS i a) ->
    AffineScanAttr

type instance PrimAttrOf "affine_scan_op" = AffineScanAttr

affineScanAttrKey :: PrimAttrKey AffineScanAttr
affineScanAttrKey = primAttrKey @"affine_scan_op"

-- | Built-in attribute key tagging a symbolic $d$-dimensional Levi-Civita
-- 'EScalarPrim' (@spAttrs@) with its rank/dimension @d >= 2@.
type instance PrimAttrOf "levi_civita_dim" = Int

leviCivitaDimAttrKey :: PrimAttrKey Int
leviCivitaDimAttrKey = primAttrKey @"levi_civita_dim"

-- | Parity sign @+1@, @-1@, or @0@ of a length-@d@ index tuple (returns @0@
-- if any two indices coincide or fall outside @[0, d)@).
permSignInt :: [Int] -> Int
permSignInt xs =
  let d = length xs
   in if any (\x -> x < 0 || x >= d) xs
        then 0
        else go 1 xs
  where
    go !sgn [] = sgn
    go !sgn (a : rest) = goPair sgn a rest
    goPair !sgn _ [] = go sgn []
    goPair !sgn a rest =
      case step a rest sgn of
        0 -> 0
        sgn' -> go sgn' rest
    step _ [] !s = s
    step a (b : bs) !s
      | a == b = 0
      | a > b = step a bs (negate s)
      | otherwise = step a bs s

data SomeInt64HExprArgs (n :: S) where
  SomeInt64HExprArgs ::
    !(HExprArgs n ts) ->
    (forall e. (ExpJanus e, ExpPair e) => HExprs e ts -> [e Int64]) ->
    SomeInt64HExprArgs n

toInt64HExprArgs :: [RawExpr n Int64] -> SomeInt64HExprArgs n
toInt64HExprArgs [] = SomeInt64HExprArgs HANil (\HENil -> [])
toInt64HExprArgs (x : xs) =
  case toInt64HExprArgs xs of
    SomeInt64HExprArgs rest unpack ->
      SomeInt64HExprArgs (HACons x rest) (\(HECons v vs) -> v : unpack vs)

extractInt64HExprArgs :: HExprArgs n ts -> Maybe [RawExpr n Int64]
extractInt64HExprArgs HANil = Just []
extractInt64HExprArgs (HACons (e :: RawExpr n t) rest) = do
  Refl <- eqT @t @Int64
  (e :) <$> extractInt64HExprArgs rest

scalarNegOneE :: forall e a. (ExpJanus e, ExpPair e, TensorScalar a, Num a) => Proxy a -> e a
scalarNegOneE _ =
  case ( eqT @a @Double,
         eqT @a @Float,
         eqT @a @Int64,
         eqT @a @Int32,
         eqT @a @Word64,
         eqT @a @Word32,
         eqT @a @(Complex Double),
         eqT @a @(Complex Float)
       ) of
    (Just Refl, _, _, _, _, _, _, _) -> (-1.0 :: e Double)
    (_, Just Refl, _, _, _, _, _, _) -> (-1.0 :: e Float)
    (_, _, Just Refl, _, _, _, _, _) -> (-1 :: e Int64)
    (_, _, _, Just Refl, _, _, _, _) -> (-1 :: e Int32)
    (_, _, _, _, Just Refl, _, _, _) -> (fromInteger (-1) :: e Word64)
    (_, _, _, _, _, Just Refl, _, _) -> (fromInteger (-1) :: e Word32)
    (_, _, _, _, _, _, Just Refl, _) -> ((-1.0) :: e (Complex Double))
    (_, _, _, _, _, _, _, Just Refl) -> ((-1.0) :: e (Complex Float))
    _ -> error ("Janus.Tensor.IR.scalarNegOneE: unsupported scalar type " <> Text.unpack (scalarName (Proxy @a)))

-- | Construct a symbolic $d$-dimensional Levi-Civita 'RawExpr' taking @d@
-- 'Int64' index ordinals, immediately constant-folding constant tuples and
-- annihilating duplicate-digest arguments to @0@.
mkLeviCivitaPrim ::
  forall n a.
  (TensorScalar a, Num a, Show a) =>
  Int ->
  [RawExpr n Int64] ->
  RawExpr n a
mkLeviCivitaPrim d args
  | length args /= d =
      error ("mkLeviCivitaPrim: expected " <> show d <> " indices, got " <> show (length args))
  | d <= 0 = mkLit 1
  | d == 1 =
      case args of
        [e0] -> case constIntOf e0 of
          Just k -> mkLit (if k == 0 then 1 else 0)
          Nothing -> mkSelect (mkCmp CEq e0 (mkLit 0)) (mkLit 1) (mkLit 0)
        _ -> mkLit 0
  | hasDupDigest args = mkLit 0
  | Just ks <- traverse constIntOf args = mkLit (fromIntegral (permSignInt ks))
  | otherwise =
      case toInt64HExprArgs args of
        SomeInt64HExprArgs (hArgs :: HExprArgs n ts) unpack ->
          let spec :: ScalarPrimSpec ts a
              spec =
                ScalarPrimSpec
                  { spName = "levi_civita:" <> Text.pack (show d) <> ":" <> scalarName (Proxy @a),
                    spLower = lowerLC unpack,
                    spAttrs = insertPrimAttr leviCivitaDimAttrKey d emptyPrimAttrs
                  }
           in mkScalarPrim spec hArgs
  where
    constIntOf :: RawExpr n Int64 -> Maybe Int
    constIntOf (ELit _ k) = Just (fromIntegral k)
    constIntOf (EOrd _ (RIxConst k _)) = Just k
    constIntOf _ = Nothing

    hasDupDigest :: [RawExpr n Int64] -> Bool
    hasDupDigest = go Set.empty
      where
        go _ [] = False
        go seen (e : es) =
          let dg = rawExprDigest e
           in Set.member dg seen || go (Set.insert dg seen) es

    lowerLC ::
      forall e ts.
      (ExpJanus e, ExpPair e) =>
      (HExprs e ts -> [e Int64]) ->
      HExprs e ts ->
      e a
    lowerLC unpack hs =
      withJanusType @a @e $
        let vs = unpack hs
            -- Exact branch-free parity: prod_{p < q} sgn(v_q - v_p) in {-1, 0, +1}.
            pairSign :: e Int64 -> e Int64 -> e Int64
            pairSign p q = ifThenElse (p `eq` q) 0 (ifThenElse (p `lt` q) 1 (-1))
            pairs :: [(e Int64, e Int64)]
            pairs = [(p, q) | (i, p) <- zip [0 :: Int ..] vs, (j, q) <- zip [0 :: Int ..] vs, i < j]
            sgn :: e Int64
            sgn = foldl' (\acc (p, q) -> acc * pairSign p q) 1 pairs
            zA = scalarZeroE (Proxy @a)
            oA = scalarOneE (Proxy @a)
            mA = scalarNegOneE (Proxy @a)
         in ifThenElse (sgn `eq` 0) zA (ifThenElse (sgn `gt` 0) oA mA)

-- | Recognize a symbolic $d$-dimensional Levi-Civita 'EScalarPrim' and extract
-- its rank @d@ and @d@ 'Int64' ordinal argument expressions.
matchLeviCivitaPrim :: RawExpr n a -> Maybe (Int, [RawExpr n Int64])
matchLeviCivitaPrim (EScalarPrim _ spec args) = do
  d <- lookupPrimAttr leviCivitaDimAttrKey (spAttrs spec)
  ords <- extractInt64HExprArgs args
  if length ords == d then Just (d, ords) else Nothing
matchLeviCivitaPrim _ = Nothing
