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

-- | Public, AD-agnostic, differentially closed, content-addressed (Merkle
-- SHA-256) typed DAG IR for @Janus.Tensor@.
--
-- All core constructors—@For@, @Index@, @Reindex@ (stratified optics),
-- @Reduce@ (open 'TensorMonoid'), @ScatterMonoid@ / @RunAccum@ (open
-- 'TensorCommMonoid'), @RunST@ (rank-2 local state), @Scan@, @AssocScan@,
-- @Contract@ (unplanned N-ary open 'TensorSemiring' hypergraph), @Select@,
-- @CustomPrim@, and @Annotate@—are exposed so downstream libraries (such as a
-- separate automatic differentiation package) can inspect and transform IR
-- graphs before @Janus.Tensor@ plans contractions, fuses loops, and lowers to
-- Janus CPU/CUDA code.
module Janus.Tensor.IR
  ( -- * Content-Addressed Merkle Digests
    Digest (..),
    mkIRDigest,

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

    -- * Table Nodes (`RawNode` & Level-Indexed `TNode`)
    HNodeArgs (..),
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
    mkAnnotateNode,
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
import Data.Functor.Rep (Representable (..), distributeRep)
import Data.Int (Int64)
import qualified Data.IntSet as IS
import qualified Data.Kind as K
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.TypeLits (KnownSymbol, symbolVal)
import GHC.TypeNats (Nat)
import Janus.Tensor.Algebra
  ( SomeCommMonoid,
    SomeMonoid,
    SomeSemiring,
    TensorScalar (..),
    commMonoidDigest,
    monoidDigest,
    semiringDigest,
  )
import Janus.Tensor.Custom
  ( HShapes (..),
    KernelPrimSpec (..),
    OutIdx (..),
    ScalarPrimSpec (..),
    outIdxInt,
    outIdxShape,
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
  )
import Janus.Tensor.Types (PrimAttrMap, lookupPrimAttr, primAttrKeys, primTagAttrKey)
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
  EReduce :: (TensorScalar a) => !Digest -> !(SomeMonoid a) -> !(SIx i) -> !Int -> !(RawExpr a) -> RawExpr a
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
  STFor :: !(SIx i) -> !Int -> ![STStmt] -> STStmt
  STWhile :: !(RawExpr Bool) -> ![STStmt] -> STStmt
  STWhen :: !(RawExpr Bool) -> ![STStmt] -> STStmt
  -- | Data-parallel loop over disjoint iterations (Argobots on CPU; cooperative
  -- multi-thread CTA on CUDA).
  STParFor :: !(SIx i) -> !Int -> ![STStmt] -> STStmt
  -- | Parallel monoid reduction over @SIx i@ writing the finalized scalar into
  -- an existing 'TRef' (@refId@).
  STReduce :: (TensorScalar a) => !(SomeMonoid a) -> !(SIx i) -> !Int -> !(RawExpr a) -> !Int -> STStmt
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
  STFor s v body -> mkIRDigest "STFor" [sixDigest s, encInt v] (map stStmtDigest body)
  STWhile c body -> mkIRDigest "STWhile" [] (rawExprDigest c : map stStmtDigest body)
  STWhen c body -> mkIRDigest "STWhen" [] (rawExprDigest c : map stStmtDigest body)
  STParFor s v body -> mkIRDigest "STParFor" [sixDigest s, encInt v] (map stStmtDigest body)
  STReduce m s v body rid -> mkIRDigest "STRed" [monoidDigest m, sixDigest s, encInt v, encInt rid] [rawExprDigest body]
  STContractUpdate sr mode sA sB sC tri ->
    mkIRDigest
      "STContUpd"
      [semiringDigest sr, encInt (fromEnum mode), encInt (fromEnum tri)]
      [stMTabSliceDigest sA, stMTabSliceDigest sB, stMTabSliceDigest sC]

data STProgram res = STProgram
  { stStmts :: ![STStmt],
    stResult :: !res
  }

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
    !(SomeCommMonoid a) ->
    !(SIx i) ->
    !(SIx j) ->
    !Int ->
    !(IxExpr i) ->
    !(RawExpr a) ->
    RawNode i a
  NRunAccum ::
    (TensorScalar a) =>
    !Digest ->
    !(SomeCommMonoid a) ->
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
    !(SomeMonoid a) ->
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
mkUnOp op x = EUnOp (mkIRDigest "UnOp" [unOpTag op, encText (scalarName (Proxy @a))] [rawExprDigest x]) op x

mkBinOp :: forall a. (TensorScalar a) => ScalarBinOp a -> RawExpr a -> RawExpr a -> RawExpr a
mkBinOp op x y = EBinOp (mkIRDigest "BinOp" [binOpTag op, encText (scalarName (Proxy @a))] [rawExprDigest x, rawExprDigest y]) op x y

mkCmp :: forall a. (TensorScalar a, Ord a) => ScalarCmpOp -> RawExpr a -> RawExpr a -> RawExpr Bool
mkCmp op x y = ECmp (mkIRDigest "Cmp" [cmpOpTag op, encText (scalarName (Proxy @a))] [rawExprDigest x, rawExprDigest y]) op x y

mkSelect :: forall a. (TensorScalar a) => RawExpr Bool -> RawExpr a -> RawExpr a -> RawExpr a
mkSelect c t f = ESelect (mkIRDigest "Sel" [encText (scalarName (Proxy @a))] [rawExprDigest c, rawExprDigest t, rawExprDigest f]) c t f

mkIf :: forall a. (TensorScalar a) => RawExpr Bool -> RawExpr a -> RawExpr a -> RawExpr a
mkIf c t f = EIf (mkIRDigest "If" [encText (scalarName (Proxy @a))] [rawExprDigest c, rawExprDigest t, rawExprDigest f]) c t f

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

mkReduce :: forall i a. (TensorScalar a) => SomeMonoid a -> SIx i -> Int -> RawExpr a -> RawExpr a
mkReduce m s v body =
  EReduce (mkIRDigest "Red" [monoidDigest m, sixDigest s, encInt v] [rawExprDigest body]) m s v body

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

mkScatter :: forall i j a. (TensorScalar a) => SomeCommMonoid a -> SIx i -> SIx j -> Int -> IxExpr i -> RawExpr a -> RawNode i a
mkScatter cm si sj v ix val =
  NScatter (mkIRDigest "Scat" [commMonoidDigest cm, sixDigest si, sixDigest sj, encInt v] [ixExprDigest ix, rawExprDigest val]) cm si sj v ix val

mkRunAccum :: forall i a. (TensorScalar a) => SomeCommMonoid a -> SIx i -> AccumProgram i a -> RawNode i a
mkRunAccum cm s prog =
  NRunAccum (mkIRDigest "Acc" [commMonoidDigest cm, sixDigest s] (map accumStmtDigest (accumStmts prog))) cm s prog

mkRunST :: forall i a. (TensorScalar a) => SIx i -> STProgram Int -> RawNode i a
mkRunST s prog =
  NRunST (mkIRDigest "ST" [sixDigest s, encInt (stResult prog)] (map stStmtDigest (stStmts prog))) s prog

mkRunSTOut :: forall outs i a. (TensorScalar a) => STMultiCall outs -> OutIdx outs i a -> RawNode i a
mkRunSTOut call idx =
  NRunSTOut (stMultiOutDigest (smcDigest call) (outIdxInt idx)) call idx

mkScan :: forall i a. (TensorScalar a) => SIx i -> RawExpr a -> RawNode i a -> Int -> Int -> RawExpr a -> RawNode i a
mkScan s initE xs cVar xVar stepE =
  NScan (mkIRDigest "Scan" [sixDigest s, encInt cVar, encInt xVar] [rawExprDigest initE, rawNodeDigest xs, rawExprDigest stepE]) s initE xs cVar xVar stepE

mkAssocScan :: forall i a. (TensorScalar a) => SomeMonoid a -> SIx i -> RawNode i a -> RawNode i a
mkAssocScan m s xs =
  NAssocScan (mkIRDigest "AScan" [monoidDigest m, sixDigest s] [rawNodeDigest xs]) m s xs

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

mkAnnotateNode :: (TensorScalar a) => PrimAttrMap -> RawNode i a -> RawNode i a
mkAnnotateNode attrs n = NAnnotate (mkIRDigest "AnnN" (annotateAttrImms attrs) [rawNodeDigest n]) attrs n
