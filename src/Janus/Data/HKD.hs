{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Janus.Data.HKD
  ( -- * C-ABI Struct Representation & Field Pointer Wrappers
    CStruct (..),
    PtrOf (..),
    PtrStruct (..),
    unPtrStruct,
    TileField (..),
    TileStruct (..),
    unTileStruct,
    FixedArray (..),
    fixedArrayFromList,
    fixedArrayToList,
    fixedArrayElemPtr,
    alignUpInt,
    alignUpExpr,
    ExpPtrWord (..),

    -- * Generic C-ABI Struct Layout, Storable, Codegen & Field Addressing
    ExpStructPtr (..),
    HStructFields (..),
    mapHStructFields,
    ExpStructVal (..),
    JanusStruct (..),
    GStructPackTypes,
    GJanusStructBuild (..),
    GJanusStructPack (..),
    GJanusStructUnpack (..),
    packStruct,
    unpackStruct,
    letStruct,
    combineStruct,
    GJanusStructLayout (..),
    GJanusStructProject (..),
    GJanusStructVal (..),
    peekStruct,
    pokeStruct,
    fieldByteOffset,
    containerOfPtr,

    -- * Generic RefCell for HKD Records
    GRefCell (..),
    newHKDCell,
    newHKDCell',

    -- * Zero-Overhead Host (Identity) <-> Janus (e) HKD & Handle FFI Marshalling
    ViaPtrHandle (..),
    coerceToVoidPtr,
    coerceFromVoidPtr,
    mkPtrHandleTHParamSpec,
    mkPtrHandleTHRetSpec,
    JanusHKD (..),
    GHKDLeaves (..),
    HKD (..),
  )
where

import Control.Monad (forM_)
import Data.Bits (Bits (complement, (.&.)))
import Data.Coerce (Coercible, coerce)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import qualified Data.Kind as K
import Data.Loc (noLoc)
import Data.Proxy (Proxy (..))
import Data.Typeable (TypeRep, Typeable, typeRep)
import qualified Data.Vector as V
import Data.Word (Word64, Word8)
import Foreign.LibFFI (Arg, argPtr, callFFI, retPtr, retVoid)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, plusPtr, ptrToIntPtr, ptrToWordPtr, wordPtrToPtr)
import qualified Foreign.Storable as Storable
import GHC.Generics
import GHC.TypeLits (KnownSymbol, symbolVal)
import GHC.TypeNats (KnownNat, Nat, natVal)
import Janus.Backend.C.Raw
import Janus.Command.Memory (CmdStorable (..), ExpPtr (..))
import Janus.Command.Ref (Cell (..), CmdRef, RefCell (..))
import Janus.Expression.Bits (ExpBits (..))
import Janus.Expression.Cast (ExpPtrCast (..))
import Janus.Expression.Let (ExpLet (..))
import Janus.FFI.Arg (FFIArg (..), THParamMode (..), THParamSpec (..), typeRepToTHType)
import Janus.FFI.Ret (THRetEffect (..), THRetMode (..), THRetSpec (..))
import Janus.Fix
  ( GJanusCFixLeaves (..),
    JanusCFixField (..),
    JanusCFixMonRet (..),
    JanusCFixParam (..),
  )
import Janus.Typed (JanusTyped, KnownJanusType)
import Language.C.Quote
  ( ArraySize (ArraySize),
    Decl (Array, DeclRoot),
    DeclSpec (DeclSpec),
    Designation (Designation),
    Designator (MemberDesignator),
    Exp (Cast, CompoundLit, Member, PtrMember, UnOp, Var),
    Field (Field),
    FieldGroup (FieldGroup),
    Id (Id),
    Initializer (ExpInitializer),
    Param (Param),
    Type (Type),
    TypeSpec (Tnamed, Tstruct),
    UnOp (AddrOf),
  )
import qualified Language.Haskell.TH as TH

--------------------------------------------------------------------------------
-- Alignment & Pointer-Integer Conversion Utilities
--------------------------------------------------------------------------------

{-# INLINE alignUpInt #-}
alignUpInt :: Int -> Int -> Int
alignUpInt off align =
  let a = max 1 align
   in (off + a - 1) .&. complement (a - 1)

-- | Align @x@ upward to power-of-2 @align@ in expression language @e@.
alignUpExpr :: (ExpBits e Int64, Num (e Int64)) => e Int64 -> e Int64 -> e Int64
alignUpExpr x align = (x + (align - 1)) `iand` inot (align - 1)

class ExpPtrWord (e :: K.Type -> K.Type) where
  ptrToWord64Expr :: e (Ptr a) -> e Word64
  word64ToPtrExpr :: (JanusTyped e a) => e Word64 -> e (Ptr a)

instance ExpPtrWord Identity where
  ptrToWord64Expr (Identity p) = Identity (fromIntegral (ptrToWordPtr p))
  word64ToPtrExpr (Identity w) = Identity (wordPtrToPtr (fromIntegral w))

instance ExpPtrWord (JanusCT t) where
  ptrToWord64Expr (JanusC mp) = JanusC $ do
    addHeader "stdint.h"
    RVal p <- mp
    let uptrTy = Type (DeclSpec [] [] (Tnamed (Id "uintptr_t" noLoc) [] noLoc) noLoc) (DeclRoot noLoc) noLoc
        u64Ty = Type (DeclSpec [] [] (Tnamed (Id "uint64_t" noLoc) [] noLoc) noLoc) (DeclRoot noLoc) noLoc
    pure $ RVal $ Cast u64Ty (Cast uptrTy p noLoc) noLoc
  word64ToPtrExpr :: forall a. (JanusCTyped a) => JanusCT t Word64 -> JanusCT t (Ptr a)
  word64ToPtrExpr (JanusC mw) = JanusC $ do
    addHeader "stdint.h"
    RVal w <- mw
    JCType spec dec <- getJanusCType (Proxy @(Ptr a))
    let uptrTy = Type (DeclSpec [] [] (Tnamed (Id "uintptr_t" noLoc) [] noLoc) noLoc) (DeclRoot noLoc) noLoc
    pure $ RVal $ Cast (Type spec dec noLoc) (Cast uptrTy w noLoc) noLoc

--------------------------------------------------------------------------------
-- FixedArray (w :: Nat) a — ISO C Fixed-Length Array `a field[w]`
--------------------------------------------------------------------------------

newtype FixedArray (w :: Nat) a = FixedArray {getFixedArray :: V.Vector a}
  deriving stock (Eq, Ord, Show)

fixedArrayFromList :: forall w a. (KnownNat w) => [a] -> FixedArray w a
fixedArrayFromList xs =
  let w = fromIntegral (natVal (Proxy @w))
      v = V.fromListN w xs
   in if V.length v == w
        then FixedArray v
        else error $ "fixedArrayFromList: expected " <> show w <> " elements"

fixedArrayToList :: FixedArray w a -> [a]
fixedArrayToList (FixedArray v) = V.toList v

instance (KnownNat w, Storable.Storable a) => Storable.Storable (FixedArray w a) where
  sizeOf _ = fromIntegral (natVal (Proxy @w)) * Storable.sizeOf (undefined :: a)
  alignment _ = max 1 (Storable.alignment (undefined :: a))
  peek p = do
    let w = fromIntegral (natVal (Proxy @w))
        elemPtr = castPtr p :: Ptr a
    FixedArray <$> V.generateM w (Storable.peekElemOff elemPtr)
  poke p (FixedArray v) = do
    let w = fromIntegral (natVal (Proxy @w))
        elemPtr = castPtr p :: Ptr a
    forM_ [0 .. w - 1] $ \i ->
      Storable.pokeElemOff elemPtr i (v V.! i)

instance (KnownNat w, Typeable w, JanusCTyped a) => JanusCTyped (FixedArray w a) where
  jctype _ = do
    JCType spec dec <- getJanusCType (Proxy @a)
    let w = fromIntegral (natVal (Proxy @w)) :: Int
    pure $ JCType spec (Array [] (ArraySize False (signedIntConst w) noLoc) dec noLoc)

fixedArrayElemPtr :: (ExpPtrCast e, KnownJanusType e a, KnownJanusType e (FixedArray w a)) => e (Ptr (FixedArray w a)) -> e (Ptr a)
fixedArrayElemPtr = fromVoidPtr . toVoidPtr

--------------------------------------------------------------------------------
-- CStruct & PtrOf — C-ABI Struct Representation for Higher-Kinded Records
--------------------------------------------------------------------------------

newtype CStruct (s :: (K.Type -> K.Type) -> K.Type) = CStruct {unCStruct :: s Identity}

deriving stock instance (Eq (s Identity)) => Eq (CStruct s)

deriving stock instance (Ord (s Identity)) => Ord (CStruct s)

deriving stock instance (Show (s Identity)) => Show (CStruct s)

newtype PtrOf (e :: K.Type -> K.Type) a = PtrOf {getPtrOf :: e (Ptr a)}

deriving stock instance (Eq (e (Ptr a))) => Eq (PtrOf e a)

deriving stock instance (Show (e (Ptr a))) => Show (PtrOf e a)

--------------------------------------------------------------------------------
-- Struct Member Pointer Projection (`&p->field` / `plusPtr`)
--------------------------------------------------------------------------------

class (ExpPtrWord e) => ExpStructPtr (e :: K.Type -> K.Type) where
  -- | Given a struct pointer @p@, byte offset @off@ (used by 'Identity'), and
  -- C member name @fname@ (used by C backends), return @&p->fname@.
  structFieldPtr :: (JanusTyped e field) => e (Ptr structTy) -> Int -> String -> e (Ptr field)

instance ExpStructPtr Identity where
  structFieldPtr (Identity p) off _ = Identity (castPtr p `plusPtr` off)

cPtrMemberLVal :: Exp -> String -> Exp
cPtrMemberLVal (UnOp AddrOf lval _) fname = Member lval (Id fname noLoc) noLoc
cPtrMemberLVal p fname = PtrMember p (Id fname noLoc) noLoc

instance ExpStructPtr (JanusCT t) where
  structFieldPtr (JanusC mp) _ fname = JanusC $ do
    RVal p <- mp
    pure $ RVal $ UnOp AddrOf (cPtrMemberLVal p fname) noLoc

--------------------------------------------------------------------------------
-- Pure By-Value Struct Packing & Field Projection (`s e <-> e (CStruct s)`)
--------------------------------------------------------------------------------

-- | Heterogeneous list of named struct field expressions, carrying C-ABI
-- storage witnesses for each leaf field.
data HStructFields (e :: K.Type -> K.Type) (ts :: [K.Type]) where
  HSFNil :: HStructFields e '[]
  HSFCons ::
    (Typeable a, Storable.Storable a, JanusCTyped a) =>
    !String ->
    !(e a) ->
    !(HStructFields e ts) ->
    HStructFields e (a ': ts)

-- | Natural transformation over 'HStructFields'.
mapHStructFields ::
  (forall a. e a -> e' a) ->
  HStructFields e ts ->
  HStructFields e' ts
mapHStructFields _ HSFNil = HSFNil
mapHStructFields f (HSFCons nm x rest) = HSFCons nm (f x) (mapHStructFields f rest)

-- | Pure by-value struct expression operations complementary to 'ExpStructPtr':
-- packs named leaf expressions into @e (CStruct s)@ (C\/CUDA compound literal)
-- and projects individual fields by value (@s.fname@).
class (ExpStructPtr e) => ExpStructVal (e :: K.Type -> K.Type) where
  mkStructVal ::
    forall s ts.
    (JanusStruct s, JanusTyped e (CStruct s)) =>
    (HStructFields Identity ts -> s Identity) ->
    HStructFields e ts ->
    e (CStruct s)

  structFieldVal ::
    forall s field.
    (JanusStruct s, Typeable field, JanusTyped e (CStruct s), JanusTyped e field) =>
    e (CStruct s) ->
    (s Identity -> field) ->
    String ->
    e field

instance ExpStructVal Identity where
  mkStructVal build fields = Identity (CStruct (build fields))
  structFieldVal (Identity (CStruct s)) getter _ = Identity (getter s)

emitStructFieldInits ::
  HStructFields (JanusCT t) ts ->
  JanusCM [(Maybe Designation, Initializer)]
emitStructFieldInits HSFNil = pure []
emitStructFieldInits (HSFCons fname (JanusCT ma) rest) = do
  RVal a <- ma
  restInits <- emitStructFieldInits rest
  let ini = (Just (Designation [MemberDesignator (Id fname noLoc) noLoc] noLoc), ExpInitializer a noLoc)
  pure (ini : restInits)

instance ExpStructVal (JanusCT t) where
  mkStructVal ::
    forall s ts.
    (JanusStruct s, JanusCTyped (CStruct s)) =>
    (HStructFields Identity ts -> s Identity) ->
    HStructFields (JanusCT t) ts ->
    JanusCT t (CStruct s)
  mkStructVal _ fields = JanusCT $ do
    inits <- emitStructFieldInits fields
    ty@(JCType spec dec) <- getJanusCType (Proxy @(CStruct s))
    let lit = CompoundLit (Type spec dec noLoc) inits noLoc
    RVal <$> emitLocalVal ty lit

  structFieldVal (JanusCT ms) _ fname = JanusCT $ do
    RVal s <- ms
    pure $ RVal $ Member s (Id fname noLoc) noLoc

-- | Right-associated type-level list of leaf C-ABI field types for a
-- 'JanusStruct' generic representation (difference-list style so @:*:@ needs
-- zero type-level append proofs).
type family GStructPackTypes (rep :: K.Type -> K.Type) (rest :: [K.Type]) :: [K.Type] where
  GStructPackTypes (M1 _ _ f) rest = GStructPackTypes f rest
  GStructPackTypes (f :*: g) rest = GStructPackTypes f (GStructPackTypes g rest)
  GStructPackTypes (K1 _ (Identity a)) rest = a ': rest
  GStructPackTypes (K1 _ (sub Identity)) rest = CStruct sub ': rest

-- | Host-side generic builder reconstructing @repId p@ from a flat
-- @HStructFields Identity (GStructPackTypes repId rest)@.
class GJanusStructBuild (repId :: K.Type -> K.Type) where
  gBuildStructId ::
    forall rest p.
    HStructFields Identity (GStructPackTypes repId rest) ->
    (repId p, HStructFields Identity rest)

instance (GJanusStructBuild fId) => GJanusStructBuild (M1 i c fId) where
  gBuildStructId ::
    forall rest p.
    HStructFields Identity (GStructPackTypes (M1 i c fId) rest) ->
    (M1 i c fId p, HStructFields Identity rest)
  gBuildStructId fs =
    let (x, rest) = gBuildStructId @fId @rest fs
     in (M1 x, rest)

instance (GJanusStructBuild fId, GJanusStructBuild gId) => GJanusStructBuild (fId :*: gId) where
  gBuildStructId ::
    forall rest p.
    HStructFields Identity (GStructPackTypes (fId :*: gId) rest) ->
    ((fId :*: gId) p, HStructFields Identity rest)
  gBuildStructId fs0 =
    let (fx, fs1) = gBuildStructId @fId @(GStructPackTypes gId rest) fs0
        (gx, fs2) = gBuildStructId @gId @rest fs1
     in (fx :*: gx, fs2)

instance GJanusStructBuild (K1 i (Identity a)) where
  gBuildStructId (HSFCons _ (Identity a) rest) = (K1 (Identity a), rest)

instance GJanusStructBuild (K1 i (sub Identity)) where
  gBuildStructId (HSFCons _ (Identity (CStruct subVal)) rest) = (K1 subVal, rest)

-- | Generic packer collecting an HKD record @s e@ into named 'HStructFields'.
class (GJanusStructBuild repId) => GJanusStructPack (e :: K.Type -> K.Type) (repId :: K.Type -> K.Type) (repE :: K.Type -> K.Type) where
  gPackStructFields ::
    String ->
    repE p ->
    HStructFields e rest ->
    HStructFields e (GStructPackTypes repId rest)

instance (GJanusStructPack e fId fE) => GJanusStructPack e (D1 c fId) (D1 c fE) where
  gPackStructFields nm (M1 x) = gPackStructFields @e @fId @fE nm x

instance (GJanusStructPack e fId fE) => GJanusStructPack e (C1 c fId) (C1 c fE) where
  gPackStructFields nm (M1 x) = gPackStructFields @e @fId @fE nm x

instance
  (KnownSymbol name, GJanusStructPack e fId fE) =>
  GJanusStructPack e (S1 ('MetaSel ('Just name) u s l) fId) (S1 ('MetaSel ('Just name) u s l) fE)
  where
  gPackStructFields _ (M1 x) = gPackStructFields @e @fId @fE (symbolVal (Proxy @name)) x

instance
  (GJanusStructPack e fId fE, GJanusStructPack e gId gE) =>
  GJanusStructPack e (fId :*: gId) (fE :*: gE)
  where
  gPackStructFields nm (fx :*: gx) rest =
    gPackStructFields @e @fId @fE nm fx (gPackStructFields @e @gId @gE nm gx rest)

instance
  (Typeable a, Storable.Storable a, JanusCTyped a) =>
  GJanusStructPack e (K1 i (Identity a)) (K1 i (e a))
  where
  gPackStructFields fname (K1 x) rest = HSFCons fname x rest

instance
  ( JanusStruct sub,
    ExpStructVal e,
    KnownJanusType e (CStruct sub),
    Generic (sub e),
    GJanusStructPack e (Rep (sub Identity)) (Rep (sub e))
  ) =>
  GJanusStructPack e (K1 i (sub Identity)) (K1 i (sub e))
  where
  gPackStructFields fname (K1 subVal) rest = HSFCons fname (packStruct subVal) rest

-- | Generic unpacker lazily projecting @e (CStruct s)@ into an HKD record @s e@.
class GJanusStructUnpack (e :: K.Type -> K.Type) (s :: (K.Type -> K.Type) -> K.Type) (repId :: K.Type -> K.Type) (repE :: K.Type -> K.Type) where
  gUnpackStructFields ::
    e (CStruct s) ->
    (s Identity -> repId ()) ->
    String ->
    repE ()

instance (GJanusStructUnpack e s fId fE) => GJanusStructUnpack e s (D1 c fId) (D1 c fE) where
  gUnpackStructFields sVal get nm = M1 (gUnpackStructFields @e @s @fId @fE sVal (unM1 . get) nm)

instance (GJanusStructUnpack e s fId fE) => GJanusStructUnpack e s (C1 c fId) (C1 c fE) where
  gUnpackStructFields sVal get nm = M1 (gUnpackStructFields @e @s @fId @fE sVal (unM1 . get) nm)

instance
  (KnownSymbol name, GJanusStructUnpack e s fId fE) =>
  GJanusStructUnpack e s (S1 ('MetaSel ('Just name) u ss l) fId) (S1 ('MetaSel ('Just name) u ss l) fE)
  where
  gUnpackStructFields sVal get _ =
    M1 (gUnpackStructFields @e @s @fId @fE sVal (unM1 . get) (symbolVal (Proxy @name)))

instance
  (GJanusStructUnpack e s fId fE, GJanusStructUnpack e s gId gE) =>
  GJanusStructUnpack e s (fId :*: gId) (fE :*: gE)
  where
  gUnpackStructFields sVal get nm =
    gUnpackStructFields @e @s @fId @fE sVal ((\(x :*: _) -> x) . get) nm
      :*: gUnpackStructFields @e @s @gId @gE sVal ((\(_ :*: y) -> y) . get) nm

instance
  ( JanusStruct s,
    ExpStructVal e,
    Typeable a,
    KnownJanusType e (CStruct s),
    KnownJanusType e a
  ) =>
  GJanusStructUnpack e s (K1 i (Identity a)) (K1 i (e a))
  where
  gUnpackStructFields sVal get fname =
    K1 (structFieldVal sVal (runIdentity . unK1 . get) fname)

instance
  ( JanusStruct s,
    JanusStruct sub,
    ExpStructVal e,
    KnownJanusType e (CStruct s),
    KnownJanusType e (CStruct sub),
    Generic (sub e),
    GJanusStructUnpack e sub (Rep (sub Identity)) (Rep (sub e))
  ) =>
  GJanusStructUnpack e s (K1 i (sub Identity)) (K1 i (sub e))
  where
  gUnpackStructFields sVal get fname =
    let subVal = structFieldVal sVal (CStruct . unK1 . get) fname :: e (CStruct sub)
     in K1 (unpackStruct subVal)

-- | Pack a higher-kinded record @s e@ into a by-value @e (CStruct s)@.
packStruct ::
  forall s e.
  ( JanusStruct s,
    ExpStructVal e,
    KnownJanusType e (CStruct s),
    Generic (s e),
    GJanusStructPack e (Rep (s Identity)) (Rep (s e))
  ) =>
  s e ->
  e (CStruct s)
packStruct val =
  let fields = gPackStructFields @e @(Rep (s Identity)) @(Rep (s e)) "" (from val) HSFNil
      build :: HStructFields Identity (GStructPackTypes (Rep (s Identity)) '[]) -> s Identity
      build fs = to (fst (gBuildStructId @(Rep (s Identity)) @'[] fs))
   in mkStructVal build fields

-- | Lazily unpack a by-value @e (CStruct s)@ into a higher-kinded record @s e@.
unpackStruct ::
  forall s e.
  ( JanusStruct s,
    ExpStructVal e,
    KnownJanusType e (CStruct s),
    Generic (s e),
    GJanusStructUnpack e s (Rep (s Identity)) (Rep (s e))
  ) =>
  e (CStruct s) ->
  s e
unpackStruct sVal = to (gUnpackStructFields @e @s @(Rep (s Identity)) @(Rep (s e)) sVal from "")

-- | Bind @e (CStruct s)@ once via 'let_' and pass its unpacked HKD record @s e@
-- to the continuation (preventing recomputation across multiple field reads).
letStruct ::
  forall s e b.
  ( JanusStruct s,
    ExpStructVal e,
    ExpLet e,
    KnownJanusType e (CStruct s),
    KnownJanusType e b,
    Generic (s e),
    GJanusStructUnpack e s (Rep (s Identity)) (Rep (s e))
  ) =>
  e (CStruct s) ->
  (s e -> e b) ->
  e b
letStruct sVal k = let_ sVal (k . unpackStruct)

-- | Lift a binary HKD record combinator @s e -> s e -> s e@ to
-- @e (CStruct s) -> e (CStruct s) -> e (CStruct s)@ with 'let_'-shared inputs.
combineStruct ::
  forall s e.
  ( JanusStruct s,
    ExpStructVal e,
    ExpLet e,
    KnownJanusType e (CStruct s),
    Generic (s e),
    GJanusStructPack e (Rep (s Identity)) (Rep (s e)),
    GJanusStructUnpack e s (Rep (s Identity)) (Rep (s e))
  ) =>
  (s e -> s e -> s e) ->
  e (CStruct s) ->
  e (CStruct s) ->
  e (CStruct s)
combineStruct f lhs rhs =
  let_ lhs $ \lVal ->
    let_ rhs $ \rVal ->
      packStruct (f (unpackStruct lVal) (unpackStruct rVal))

--------------------------------------------------------------------------------
-- Generic C-ABI Struct Layout, Storable, C Typedef, & Pointer Projection
--------------------------------------------------------------------------------

class
  ( Generic (s Identity),
    Generic (s (PtrOf Identity)),
    Typeable s
  ) =>
  JanusStruct (s :: (K.Type -> K.Type) -> K.Type)
  where
  cStructSizeAlign :: Proxy s -> (Int, Int)
  default cStructSizeAlign :: (GJanusStructLayout (Rep (s Identity))) => Proxy s -> (Int, Int)
  cStructSizeAlign _ =
    let (endOff, maxAl) = gStructSizeAlign (Proxy @(Rep (s Identity))) 0 1
        al = max 1 maxAl
     in (alignUpInt (max 1 endOff) al, al)

  cStructPeekAt :: Ptr () -> Int -> IO (s Identity, Int)
  default cStructPeekAt :: (GJanusStructLayout (Rep (s Identity))) => Ptr () -> Int -> IO (s Identity, Int)
  cStructPeekAt base off0 = do
    let (totSz, structAl) = cStructSizeAlign (Proxy @s)
        alignedStart = alignUpInt off0 structAl
    (repVal, _) <- gStructPeek (base `plusPtr` alignedStart) 0
    pure (to repVal, alignedStart + totSz)

  cStructPokeAt :: Ptr () -> Int -> s Identity -> IO Int
  default cStructPokeAt :: (GJanusStructLayout (Rep (s Identity))) => Ptr () -> Int -> s Identity -> IO Int
  cStructPokeAt base off0 val = do
    let (totSz, structAl) = cStructSizeAlign (Proxy @s)
        alignedStart = alignUpInt off0 structAl
    _ <- gStructPoke (base `plusPtr` alignedStart) 0 (from val)
    pure (alignedStart + totSz)

  cStructFieldsC :: Proxy s -> JanusCM [FieldGroup]
  default cStructFieldsC :: (GJanusStructLayout (Rep (s Identity))) => Proxy s -> JanusCM [FieldGroup]
  cStructFieldsC _ = gStructFieldsC (Proxy @(Rep (s Identity))) ""

  projectPtrs :: forall e. (ExpStructPtr e, Generic (s (PtrOf e)), GJanusStructProject e (Rep (s Identity)) (Rep (s (PtrOf e)))) => e (Ptr (CStruct s)) -> s (PtrOf e)
  projectPtrs p =
    let (repPtrs, _) = gProjectPtrs @e @(Rep (s Identity)) @(Rep (s (PtrOf e))) p 0 ""
     in to repPtrs

instance (JanusStruct s) => Storable.Storable (CStruct s) where
  sizeOf _ = fst (cStructSizeAlign (Proxy @s))
  alignment _ = snd (cStructSizeAlign (Proxy @s))
  peek p = CStruct . fst <$> cStructPeekAt @s (castPtr p) 0
  poke p (CStruct v) = cStructPokeAt @s (castPtr p) 0 v >> pure ()

instance (JanusStruct s) => JanusCTyped (CStruct s) where
  jctype _ = do
    fgs <- cStructFieldsC (Proxy @s)
    pure $ JCType (DeclSpec [] [] (Tstruct Nothing (Just fgs) [] noLoc) noLoc) (DeclRoot noLoc)

-- | Compute the exact byte offset of a leaf field within @CStruct s@.
fieldByteOffset ::
  forall s a.
  ( JanusStruct s,
    GJanusStructProject Identity (Rep (s Identity)) (Rep (s (PtrOf Identity)))
  ) =>
  (s (PtrOf Identity) -> PtrOf Identity a) ->
  Int
fieldByteOffset sel =
  let base = intPtrToPtr 4096 :: Ptr (CStruct s)
      PtrOf (Identity fieldPtr) = sel (projectPtrs (Identity base))
   in fromIntegral (ptrToIntPtr fieldPtr - ptrToIntPtr base)

-- | Recover a pointer to @CStruct s@ from a pointer to one of its fields
-- (Linux kernel @container_of@ pointer arithmetic).
containerOfPtr ::
  forall s a e.
  ( JanusStruct s,
    GJanusStructProject Identity (Rep (s Identity)) (Rep (s (PtrOf Identity))),
    ExpPtr e Word8,
    ExpPtrCast e,
    KnownJanusType e a,
    KnownJanusType e Word8,
    KnownJanusType e (CStruct s),
    Num (e Int64)
  ) =>
  (s (PtrOf Identity) -> PtrOf Identity a) ->
  e (Ptr a) ->
  e (Ptr (CStruct s))
containerOfPtr sel fp =
  let off = fromIntegral (fieldByteOffset sel) :: Int64
      bytePtr = fromVoidPtr (toVoidPtr fp) :: e (Ptr Word8)
      baseBytePtr = ptrAdd bytePtr (fromIntegral (-off))
   in fromVoidPtr (toVoidPtr baseBytePtr)

--------------------------------------------------------------------------------
-- GJanusStructLayout: Size, Alignment, Storable & C Field Generation
--------------------------------------------------------------------------------

class GJanusStructLayout (rep :: K.Type -> K.Type) where
  gStructSizeAlign :: Proxy rep -> Int -> Int -> (Int, Int)
  gStructPeek :: Ptr () -> Int -> IO (rep p, Int)
  gStructPoke :: Ptr () -> Int -> rep p -> IO Int
  gStructFieldsC :: Proxy rep -> String -> JanusCM [FieldGroup]

instance (GJanusStructLayout f) => GJanusStructLayout (D1 c f) where
  gStructSizeAlign _ = gStructSizeAlign (Proxy @f)
  gStructPeek p off = do
    (x, off') <- gStructPeek p off
    pure (M1 x, off')
  gStructPoke p off (M1 x) = gStructPoke p off x
  gStructFieldsC _ = gStructFieldsC (Proxy @f)

instance (GJanusStructLayout f) => GJanusStructLayout (C1 c f) where
  gStructSizeAlign _ = gStructSizeAlign (Proxy @f)
  gStructPeek p off = do
    (x, off') <- gStructPeek p off
    pure (M1 x, off')
  gStructPoke p off (M1 x) = gStructPoke p off x
  gStructFieldsC _ = gStructFieldsC (Proxy @f)

instance (KnownSymbol name, GJanusStructLayout f) => GJanusStructLayout (S1 ('MetaSel ('Just name) u s l) f) where
  gStructSizeAlign _ = gStructSizeAlign (Proxy @f)
  gStructPeek p off = do
    (x, off') <- gStructPeek p off
    pure (M1 x, off')
  gStructPoke p off (M1 x) = gStructPoke p off x
  gStructFieldsC _ _ = gStructFieldsC (Proxy @f) (symbolVal (Proxy @name))

instance (GJanusStructLayout f, GJanusStructLayout g) => GJanusStructLayout (f :*: g) where
  gStructSizeAlign _ off0 al0 =
    let (off1, al1) = gStructSizeAlign (Proxy @f) off0 al0
     in gStructSizeAlign (Proxy @g) off1 al1
  gStructPeek p off0 = do
    (fx, off1) <- gStructPeek p off0
    (gx, off2) <- gStructPeek p off1
    pure (fx :*: gx, off2)
  gStructPoke p off0 (fx :*: gx) = do
    off1 <- gStructPoke p off0 fx
    gStructPoke p off1 gx
  gStructFieldsC _ nm = (<>) <$> gStructFieldsC (Proxy @f) nm <*> gStructFieldsC (Proxy @g) nm

instance (Storable.Storable a, JanusCTyped a) => GJanusStructLayout (K1 i (Identity a)) where
  gStructSizeAlign _ off0 al0 =
    let sz = Storable.sizeOf (undefined :: a)
        al = max 1 (Storable.alignment (undefined :: a))
        offAligned = alignUpInt off0 al
     in (offAligned + sz, max al0 al)
  gStructPeek p off0 = do
    let sz = Storable.sizeOf (undefined :: a)
        al = max 1 (Storable.alignment (undefined :: a))
        offAligned = alignUpInt off0 al
    val <- Storable.peek (castPtr (p `plusPtr` offAligned) :: Ptr a)
    pure (K1 (Identity val), offAligned + sz)
  gStructPoke p off0 (K1 (Identity val)) = do
    let sz = Storable.sizeOf (undefined :: a)
        al = max 1 (Storable.alignment (undefined :: a))
        offAligned = alignUpInt off0 al
    Storable.poke (castPtr (p `plusPtr` offAligned) :: Ptr a) val
    pure (offAligned + sz)
  gStructFieldsC _ fname = do
    JCType spec dec <- getJanusCType (Proxy @a)
    pure [FieldGroup spec [Field (Just (Id fname noLoc)) (Just dec) Nothing noLoc] noLoc]

instance (Storable.Storable (Ptr a), JanusCTyped a) => GJanusStructLayout (K1 i (PtrOf Identity a)) where
  gStructSizeAlign _ off0 al0 =
    let sz = Storable.sizeOf (undefined :: Ptr a)
        al = max 1 (Storable.alignment (undefined :: Ptr a))
        offAligned = alignUpInt off0 al
     in (offAligned + sz, max al0 al)
  gStructPeek p off0 = do
    let sz = Storable.sizeOf (undefined :: Ptr a)
        al = max 1 (Storable.alignment (undefined :: Ptr a))
        offAligned = alignUpInt off0 al
    val <- Storable.peek (castPtr (p `plusPtr` offAligned) :: Ptr (Ptr a))
    pure (K1 (PtrOf (Identity val)), offAligned + sz)
  gStructPoke p off0 (K1 (PtrOf (Identity val))) = do
    let sz = Storable.sizeOf (undefined :: Ptr a)
        al = max 1 (Storable.alignment (undefined :: Ptr a))
        offAligned = alignUpInt off0 al
    Storable.poke (castPtr (p `plusPtr` offAligned) :: Ptr (Ptr a)) val
    pure (offAligned + sz)
  gStructFieldsC _ fname = do
    JCType spec dec <- getJanusCType (Proxy @(Ptr a))
    pure [FieldGroup spec [Field (Just (Id fname noLoc)) (Just dec) Nothing noLoc] noLoc]

instance (JanusStruct sub) => GJanusStructLayout (K1 i (sub Identity)) where
  gStructSizeAlign _ off0 al0 =
    let (sz, al) = cStructSizeAlign (Proxy @sub)
        offAligned = alignUpInt off0 al
     in (offAligned + sz, max al0 al)
  gStructPeek p off0 = do
    (v, off1) <- cStructPeekAt @sub p off0
    pure (K1 v, off1)
  gStructPoke p off0 (K1 v) = cStructPokeAt @sub p off0 v
  gStructFieldsC _ fname = do
    JCType spec dec <- getJanusCType (Proxy @(CStruct sub))
    pure [FieldGroup spec [Field (Just (Id fname noLoc)) (Just dec) Nothing noLoc] noLoc]

instance (JanusStruct (PtrStruct sub), Coercible (PtrStruct sub Identity) (sub (PtrOf Identity))) => GJanusStructLayout (K1 i (sub (PtrOf Identity))) where
  gStructSizeAlign _ off0 al0 =
    let (sz, al) = cStructSizeAlign (Proxy @(PtrStruct sub))
        offAligned = alignUpInt off0 al
     in (offAligned + sz, max al0 al)
  gStructPeek p off0 = do
    (v, off1) <- cStructPeekAt @(PtrStruct sub) p off0
    pure (K1 (coerce v), off1)
  gStructPoke p off0 (K1 v) = cStructPokeAt @(PtrStruct sub) p off0 (coerce v)
  gStructFieldsC _ fname = do
    JCType spec dec <- getJanusCType (Proxy @(CStruct (PtrStruct sub)))
    pure [FieldGroup spec [Field (Just (Id fname noLoc)) (Just dec) Nothing noLoc] noLoc]

newtype PtrStruct (sub :: (K.Type -> K.Type) -> K.Type) (f :: K.Type -> K.Type)
  = PtrStruct (sub (PtrOf f))
  deriving stock (Generic)

unPtrStruct :: PtrStruct sub f -> sub (PtrOf f)
unPtrStruct (PtrStruct x) = x

deriving stock instance (Eq (sub (PtrOf Identity))) => Eq (PtrStruct sub Identity)

deriving stock instance (Show (sub (PtrOf Identity))) => Show (PtrStruct sub Identity)

instance
  ( Generic (sub (PtrOf Identity)),
    GJanusStructLayout (Rep (sub (PtrOf Identity)))
  ) =>
  GJanusStructLayout (S1 ('MetaSel 'Nothing u ss l) (K1 i (sub (PtrOf Identity))))
  where
  gStructSizeAlign _ off0 al0 =
    gStructSizeAlign (Proxy @(Rep (sub (PtrOf Identity)))) off0 al0
  gStructPeek p off0 = do
    (repV, off1) <- gStructPeek @(Rep (sub (PtrOf Identity))) p off0
    pure (M1 (K1 (to repV)), off1)
  gStructPoke p off0 (M1 (K1 v)) =
    gStructPoke @(Rep (sub (PtrOf Identity))) p off0 (from v)
  gStructFieldsC _ fname =
    gStructFieldsC (Proxy @(Rep (sub (PtrOf Identity)))) fname

instance
  ( Typeable sub,
    Generic (sub (PtrOf Identity)),
    GJanusStructLayout (Rep (sub (PtrOf Identity)))
  ) =>
  JanusStruct (PtrStruct sub)

-- | Functor mapping each scalar leaf @a@ of an HKD record to a @w@-element
-- C array @f (FixedArray w a)@ for @AoSoA@ and @SOAOA@ SIMD tiles.
newtype TileField (w :: Nat) (f :: K.Type -> K.Type) a = TileField
  { unTileField :: f (FixedArray w a)
  }

deriving stock instance (Eq (f (FixedArray w a))) => Eq (TileField w f a)

deriving stock instance (Show (f (FixedArray w a))) => Show (TileField w f a)

newtype TileStruct (w :: Nat) (s :: (K.Type -> K.Type) -> K.Type) (f :: K.Type -> K.Type)
  = TileStruct (s (TileField w f))
  deriving stock (Generic)

unTileStruct :: TileStruct w s f -> s (TileField w f)
unTileStruct (TileStruct x) = x

deriving stock instance (Eq (s (TileField w Identity))) => Eq (TileStruct w s Identity)

deriving stock instance (Show (s (TileField w Identity))) => Show (TileStruct w s Identity)

instance
  ( Generic (s (TileField w Identity)),
    GJanusStructLayout (Rep (s (TileField w Identity)))
  ) =>
  GJanusStructLayout (S1 ('MetaSel 'Nothing u ss l) (K1 i (s (TileField w Identity))))
  where
  gStructSizeAlign _ off0 al0 =
    gStructSizeAlign (Proxy @(Rep (s (TileField w Identity)))) off0 al0
  gStructPeek p off0 = do
    (repV, off1) <- gStructPeek @(Rep (s (TileField w Identity))) p off0
    pure (M1 (K1 (to repV)), off1)
  gStructPoke p off0 (M1 (K1 v)) =
    gStructPoke @(Rep (s (TileField w Identity))) p off0 (from v)
  gStructFieldsC _ fname =
    gStructFieldsC (Proxy @(Rep (s (TileField w Identity)))) fname

instance
  ( Typeable w,
    Typeable s,
    Generic (s (TileField w Identity)),
    GJanusStructLayout (Rep (s (TileField w Identity)))
  ) =>
  JanusStruct (TileStruct w s)

instance
  (KnownNat w, Typeable w, Storable.Storable a, JanusCTyped a) =>
  GJanusStructLayout (K1 i (TileField w Identity a))
  where
  gStructSizeAlign _ off0 al0 =
    gStructSizeAlign (Proxy @(K1 i (Identity (FixedArray w a)))) off0 al0
  gStructPeek p off0 = do
    (K1 v, off1) <- gStructPeek @(K1 i (Identity (FixedArray w a))) p off0
    pure (K1 (TileField v), off1)
  gStructPoke p off0 (K1 (TileField v)) =
    gStructPoke @(K1 i (Identity (FixedArray w a))) p off0 (K1 v)
  gStructFieldsC _ fname =
    gStructFieldsC (Proxy @(K1 i (Identity (FixedArray w a)))) fname

instance
  ( JanusStruct (TileStruct w sub),
    Coercible (TileStruct w sub Identity) (sub (TileField w Identity))
  ) =>
  GJanusStructLayout (K1 i (sub (TileField w Identity)))
  where
  gStructSizeAlign _ off0 al0 =
    let (sz, al) = cStructSizeAlign (Proxy @(TileStruct w sub))
        offAligned = alignUpInt off0 al
     in (offAligned + sz, max al0 al)
  gStructPeek p off0 = do
    (v, off1) <- cStructPeekAt @(TileStruct w sub) p off0
    pure (K1 (coerce v), off1)
  gStructPoke p off0 (K1 v) = cStructPokeAt @(TileStruct w sub) p off0 (coerce v)
  gStructFieldsC _ fname = do
    JCType spec dec <- getJanusCType (Proxy @(CStruct (TileStruct w sub)))
    pure [FieldGroup spec [Field (Just (Id fname noLoc)) (Just dec) Nothing noLoc] noLoc]

--------------------------------------------------------------------------------
-- GJanusStructProject: Projecting `e (Ptr (CStruct s))` -> `s (PtrOf e)`
--------------------------------------------------------------------------------

class GJanusStructProject (e :: K.Type -> K.Type) (repId :: K.Type -> K.Type) (repPtr :: K.Type -> K.Type) where
  gProjectPtrs :: e (Ptr structRoot) -> Int -> String -> (repPtr p, Int)

instance (GJanusStructProject e fId fPtr) => GJanusStructProject e (D1 c fId) (D1 c fPtr) where
  gProjectPtrs p off nm =
    let (x, off') = gProjectPtrs @e @fId @fPtr p off nm
     in (M1 x, off')

instance (GJanusStructProject e fId fPtr) => GJanusStructProject e (C1 c fId) (C1 c fPtr) where
  gProjectPtrs p off nm =
    let (x, off') = gProjectPtrs @e @fId @fPtr p off nm
     in (M1 x, off')

instance
  (KnownSymbol name, GJanusStructProject e fId fPtr) =>
  GJanusStructProject e (S1 ('MetaSel ('Just name) u s l) fId) (S1 ('MetaSel ('Just name) u s l) fPtr)
  where
  gProjectPtrs p off _ =
    let (x, off') = gProjectPtrs @e @fId @fPtr p off (symbolVal (Proxy @name))
     in (M1 x, off')

instance
  ( Generic (sub (PtrOf Identity)),
    Generic (sub (PtrOf (PtrOf e))),
    GJanusStructProject e (Rep (sub (PtrOf Identity))) (Rep (sub (PtrOf (PtrOf e))))
  ) =>
  GJanusStructProject
    e
    (S1 ('MetaSel 'Nothing u ss l) (K1 i (sub (PtrOf Identity))))
    (S1 ('MetaSel 'Nothing u ss l) (K1 i (sub (PtrOf (PtrOf e)))))
  where
  gProjectPtrs p off0 fname =
    let (repX, off1) = gProjectPtrs @e @(Rep (sub (PtrOf Identity))) @(Rep (sub (PtrOf (PtrOf e)))) p off0 fname
     in (M1 (K1 (to repX)), off1)

instance
  ( Generic (s (TileField w Identity)),
    Generic (s (TileField w (PtrOf e))),
    GJanusStructProject e (Rep (s (TileField w Identity))) (Rep (s (TileField w (PtrOf e))))
  ) =>
  GJanusStructProject
    e
    (S1 ('MetaSel 'Nothing u ss l) (K1 i (s (TileField w Identity))))
    (S1 ('MetaSel 'Nothing u ss l) (K1 i (s (TileField w (PtrOf e)))))
  where
  gProjectPtrs p off0 fname =
    let (repX, off1) = gProjectPtrs @e @(Rep (s (TileField w Identity))) @(Rep (s (TileField w (PtrOf e)))) p off0 fname
     in (M1 (K1 (to repX)), off1)

instance
  (GJanusStructProject e fId fPtr, GJanusStructProject e gId gPtr) =>
  GJanusStructProject e (fId :*: gId) (fPtr :*: gPtr)
  where
  gProjectPtrs p off0 nm =
    let (fx, off1) = gProjectPtrs @e @fId @fPtr p off0 nm
        (gx, off2) = gProjectPtrs @e @gId @gPtr p off1 nm
     in (fx :*: gx, off2)

instance
  (ExpStructPtr e, Storable.Storable a, KnownJanusType e a) =>
  GJanusStructProject e (K1 i (Identity a)) (K1 i (PtrOf e a))
  where
  gProjectPtrs p off0 fname =
    let sz = Storable.sizeOf (undefined :: a)
        al = max 1 (Storable.alignment (undefined :: a))
        offAligned = alignUpInt off0 al
     in (K1 (PtrOf (structFieldPtr p offAligned fname)), offAligned + sz)

instance
  ( ExpStructPtr e,
    Storable.Storable (Ptr a),
    KnownJanusType e (Ptr a)
  ) =>
  GJanusStructProject e (K1 i (PtrOf Identity a)) (K1 i (PtrOf e (Ptr a)))
  where
  gProjectPtrs p off0 fname =
    let sz = Storable.sizeOf (undefined :: Ptr a)
        al = max 1 (Storable.alignment (undefined :: Ptr a))
        offAligned = alignUpInt off0 al
     in (K1 (PtrOf (structFieldPtr p offAligned fname)), offAligned + sz)

instance
  ( ExpStructPtr e,
    Storable.Storable (Ptr a),
    KnownJanusType e (Ptr a)
  ) =>
  GJanusStructProject e (K1 i (PtrOf Identity a)) (K1 i (PtrOf (PtrOf e) a))
  where
  gProjectPtrs p off0 fname =
    let sz = Storable.sizeOf (undefined :: Ptr a)
        al = max 1 (Storable.alignment (undefined :: Ptr a))
        offAligned = alignUpInt off0 al
     in (K1 (PtrOf (PtrOf (structFieldPtr p offAligned fname))), offAligned + sz)

instance
  ( ExpStructPtr e,
    JanusStruct (PtrStruct sub),
    Generic (PtrStruct sub (PtrOf e)),
    KnownJanusType e (CStruct (PtrStruct sub)),
    GJanusStructProject e (Rep (PtrStruct sub Identity)) (Rep (PtrStruct sub (PtrOf e)))
  ) =>
  GJanusStructProject e (K1 i (sub (PtrOf Identity))) (K1 i (sub (PtrOf (PtrOf e))))
  where
  gProjectPtrs p off0 fname =
    let (sz, al) = cStructSizeAlign (Proxy @(PtrStruct sub))
        offAligned = alignUpInt off0 al
        subPtr = structFieldPtr p offAligned fname :: e (Ptr (CStruct (PtrStruct sub)))
        PtrStruct subPP = projectPtrs subPtr :: PtrStruct sub (PtrOf e)
     in (K1 subPP, offAligned + sz)

instance
  ( ExpStructPtr e,
    KnownNat w,
    Typeable w,
    Storable.Storable a,
    KnownJanusType e (FixedArray w a)
  ) =>
  GJanusStructProject e (K1 i (TileField w Identity a)) (K1 i (TileField w (PtrOf e) a))
  where
  gProjectPtrs p off0 fname =
    let sz = Storable.sizeOf (undefined :: FixedArray w a)
        al = max 1 (Storable.alignment (undefined :: FixedArray w a))
        offAligned = alignUpInt off0 al
     in (K1 (TileField (PtrOf (structFieldPtr p offAligned fname))), offAligned + sz)

instance
  ( ExpStructPtr e,
    JanusStruct (TileStruct w sub),
    Coercible (TileStruct w sub (PtrOf e)) (sub (TileField w (PtrOf e))),
    Generic (TileStruct w sub (PtrOf e)),
    KnownJanusType e (CStruct (TileStruct w sub)),
    GJanusStructProject e (Rep (TileStruct w sub Identity)) (Rep (TileStruct w sub (PtrOf e)))
  ) =>
  GJanusStructProject e (K1 i (sub (TileField w Identity))) (K1 i (sub (TileField w (PtrOf e))))
  where
  gProjectPtrs p off0 fname =
    let (sz, al) = cStructSizeAlign (Proxy @(TileStruct w sub))
        offAligned = alignUpInt off0 al
        subPtr = structFieldPtr p offAligned fname :: e (Ptr (CStruct (TileStruct w sub)))
        ts = projectPtrs subPtr :: TileStruct w sub (PtrOf e)
     in (K1 (coerce ts), offAligned + sz)

instance
  ( ExpStructPtr e,
    JanusStruct sub,
    Generic (sub (PtrOf e)),
    KnownJanusType e (CStruct sub),
    GJanusStructProject e (Rep (sub Identity)) (Rep (sub (PtrOf e)))
  ) =>
  GJanusStructProject e (K1 i (sub Identity)) (K1 i (sub (PtrOf e)))
  where
  gProjectPtrs p off0 fname =
    let (sz, al) = cStructSizeAlign (Proxy @sub)
        offAligned = alignUpInt off0 al
        subPtr = structFieldPtr p offAligned fname :: e (Ptr (CStruct sub))
     in (K1 (projectPtrs subPtr), offAligned + sz)

--------------------------------------------------------------------------------
-- GJanusStructVal: Reading & Writing Whole HKD Records via `s (PtrOf e)`
--------------------------------------------------------------------------------

class (Monad m) => GJanusStructVal m (e :: K.Type -> K.Type) (repPtr :: K.Type -> K.Type) (repVal :: K.Type -> K.Type) where
  gPeekStruct :: repPtr p -> m (repVal p)
  gPokeStruct :: repPtr p -> repVal p -> m ()

instance (GJanusStructVal m e fPtr fVal) => GJanusStructVal m e (M1 i c fPtr) (M1 i c fVal) where
  gPeekStruct (M1 p) = M1 <$> gPeekStruct @m @e p
  gPokeStruct (M1 p) (M1 v) = gPokeStruct @m @e p v

instance (GJanusStructVal m e fPtr fVal, GJanusStructVal m e gPtr gVal) => GJanusStructVal m e (fPtr :*: gPtr) (fVal :*: gVal) where
  gPeekStruct (fp :*: gp) = (:*:) <$> gPeekStruct @m @e fp <*> gPeekStruct @m @e gp
  gPokeStruct (fp :*: gp) (fv :*: gv) = gPokeStruct @m @e fp fv >> gPokeStruct @m @e gp gv

instance (Monad m, CmdStorable m e a) => GJanusStructVal m e (K1 i (PtrOf e a)) (K1 i (e a)) where
  gPeekStruct (K1 (PtrOf p)) = K1 <$> peek p
  gPokeStruct (K1 (PtrOf p)) (K1 v) = poke p v

instance (Monad m, CmdStorable m e (Ptr a)) => GJanusStructVal m e (K1 i (PtrOf e (Ptr a))) (K1 i (PtrOf e a)) where
  gPeekStruct (K1 (PtrOf pp)) = K1 . PtrOf <$> peek pp
  gPokeStruct (K1 (PtrOf pp)) (K1 (PtrOf pv)) = poke pp pv

instance (Monad m, CmdStorable m e (Ptr a)) => GJanusStructVal m e (K1 i (PtrOf (PtrOf e) a)) (K1 i (PtrOf e a)) where
  gPeekStruct (K1 (PtrOf (PtrOf pp))) = K1 . PtrOf <$> peek pp
  gPokeStruct (K1 (PtrOf (PtrOf pp))) (K1 (PtrOf pv)) = poke pp pv

instance
  ( Monad m,
    Generic (sub (PtrOf e)),
    Generic (sub e),
    GJanusStructVal m e (Rep (sub (PtrOf e))) (Rep (sub e))
  ) =>
  GJanusStructVal m e (K1 i (sub (PtrOf e))) (K1 i (sub e))
  where
  gPeekStruct (K1 subP) = K1 . to <$> gPeekStruct @m @e (from subP)
  gPokeStruct (K1 subP) (K1 subV) = gPokeStruct @m @e (from subP) (from subV)

instance
  ( Monad m,
    Generic (sub (PtrOf (PtrOf e))),
    Generic (sub (PtrOf e)),
    GJanusStructVal m e (Rep (sub (PtrOf (PtrOf e)))) (Rep (sub (PtrOf e)))
  ) =>
  GJanusStructVal m e (K1 i (sub (PtrOf (PtrOf e)))) (K1 i (sub (PtrOf e)))
  where
  gPeekStruct (K1 subPP) = K1 . to <$> gPeekStruct @m @e (from subPP)
  gPokeStruct (K1 subPP) (K1 subP) = gPokeStruct @m @e (from subPP) (from subP)

peekStruct ::
  forall m e s.
  ( JanusStruct s,
    ExpStructPtr e,
    Generic (s (PtrOf e)),
    Generic (s e),
    GJanusStructProject e (Rep (s Identity)) (Rep (s (PtrOf e))),
    GJanusStructVal m e (Rep (s (PtrOf e))) (Rep (s e))
  ) =>
  e (Ptr (CStruct s)) ->
  m (s e)
peekStruct p = to <$> gPeekStruct @m @e (from (projectPtrs p))

pokeStruct ::
  forall m e s.
  ( JanusStruct s,
    ExpStructPtr e,
    Generic (s (PtrOf e)),
    Generic (s e),
    GJanusStructProject e (Rep (s Identity)) (Rep (s (PtrOf e))),
    GJanusStructVal m e (Rep (s (PtrOf e))) (Rep (s e))
  ) =>
  e (Ptr (CStruct s)) ->
  s e ->
  m ()
pokeStruct p v = gPokeStruct @m @e (from (projectPtrs p)) (from v)

--------------------------------------------------------------------------------
-- Generic RefCell Support for HKD Records (`s e`)
--------------------------------------------------------------------------------

class (CmdRef m e) => GRefCell m e (rep :: K.Type -> K.Type) where
  gNewCell :: rep p -> m (Cell m (rep p))
  gNewCell' :: m (Cell m (rep p))

instance (GRefCell m e f) => GRefCell m e (M1 i c f) where
  gNewCell (M1 x) = do
    c <- gNewCell @m @e x
    pure (Cell (M1 <$> readCell c) (\(M1 x') -> writeCell c x'))
  gNewCell' = do
    c <- gNewCell' @m @e
    pure (Cell (M1 <$> readCell c) (\(M1 x') -> writeCell c x'))

instance (GRefCell m e f, GRefCell m e g) => GRefCell m e (f :*: g) where
  gNewCell (fx :*: gx) = do
    cf <- gNewCell @m @e fx
    cg <- gNewCell @m @e gx
    pure (Cell ((:*:) <$> readCell cf <*> readCell cg) (\(fx' :*: gx') -> writeCell cf fx' >> writeCell cg gx'))
  gNewCell' = do
    cf <- gNewCell' @m @e
    cg <- gNewCell' @m @e
    pure (Cell ((:*:) <$> readCell cf <*> readCell cg) (\(fx' :*: gx') -> writeCell cf fx' >> writeCell cg gx'))

instance (RefCell m e a) => GRefCell m e (K1 i a) where
  gNewCell (K1 x) = do
    c <- newCell x
    pure (Cell (K1 <$> readCell c) (\(K1 x') -> writeCell c x'))
  gNewCell' = do
    c <- newCell'
    pure (Cell (K1 <$> readCell c) (\(K1 x') -> writeCell c x'))

newHKDCell :: forall m e a. (Generic a, GRefCell m e (Rep a)) => a -> m (Cell m a)
newHKDCell x = do
  c <- gNewCell @m @e (from x)
  pure (Cell (to <$> readCell c) (writeCell c . from))

newHKDCell' :: forall m e a. (Generic a, GRefCell m e (Rep a)) => m (Cell m a)
newHKDCell' = do
  c <- gNewCell' @m @e
  pure (Cell (to <$> readCell c) (writeCell c . from))

--------------------------------------------------------------------------------
-- Reusable Single-Pointer Handle DerivingVia Wrapper (ViaPtrHandle)
--------------------------------------------------------------------------------

{-# INLINE coerceToVoidPtr #-}
coerceToVoidPtr :: forall a p. (Coercible a (Ptr p)) => a -> Ptr ()
coerceToVoidPtr x = castPtr (coerce x :: Ptr p)

{-# INLINE coerceFromVoidPtr #-}
coerceFromVoidPtr :: forall a p. (Coercible (Ptr p) a) => Ptr () -> a
coerceFromVoidPtr p = coerce (castPtr p :: Ptr p)

mkPtrHandleTHParamSpec ::
  forall p hHs.
  (Typeable hHs, Coercible hHs (Ptr p)) =>
  Proxy hHs ->
  THParamSpec
mkPtrHandleTHParamSpec ph =
  THParamSpec
    { thParamUserType = typeRepToTHType (typeRep ph),
      thParamRawType = TH.AppT (TH.ConT ''Ptr) (TH.TupleT 0),
      thParamMode = THParamPure (\e -> TH.AppE (TH.VarE 'coerceToVoidPtr) e)
    }

mkPtrHandleTHRetSpec ::
  forall p hHs.
  (Typeable hHs, Coercible (Ptr p) hHs) =>
  THRetEffect ->
  Proxy hHs ->
  Proxy p ->
  THRetSpec
mkPtrHandleTHRetSpec eff ph _ =
  THRetSpec
    { thRetEffect = eff,
      thRetUserBaseType = typeRepToTHType (typeRep ph),
      thRetMode =
        THRetPureMap
          (TH.AppT (TH.ConT ''Ptr) (TH.TupleT 0))
          (\e -> TH.AppE (TH.VarE 'coerceFromVoidPtr) e)
    }

-- | @DerivingVia@ adapter for single-pointer container and allocator handles
-- (@newtype Handle e ... = Handle (e (Ptr pointee))@), providing target-polymorphic
-- 'JanusCArg' and 'JanusCValRet' instances (including Template Haskell specs)
-- across every @JanusCT t@ target with zero per-architecture boilerplate.
newtype ViaPtrHandle (t :: K.Type) pointee hHs = ViaPtrHandle
  { unViaPtrHandle :: JanusCT t (Ptr pointee)
  }

type instance JanusCHost (ViaPtrHandle _ _ hHs) = hHs

instance
  (JanusCTyped pointee, Typeable hHs, Coercible hHs (Ptr pointee)) =>
  JanusCArg t (ViaPtrHandle t pointee hHs)
  where
  jcEmitArg n =
    let aid = mkArgId n
        mkP = do
          JCType spec dec <- getJanusCType (Proxy @(Ptr pointee))
          pure [Param (Just aid) spec dec noLoc]
     in (n + 1, mkP, ViaPtrHandle (JanusCT (pure (RVal (Var aid noLoc)))))
  jcDummyArg =
    ViaPtrHandle (JanusCT (pure (RVal (Var (Id "this_is_a_bug_if_you_see_this" noLoc) noLoc))))
  jcWithHostArg _ valHs prevArgs k =
    k (argPtr (coerceToVoidPtr @hHs @pointee valHs) : prevArgs)
  jcTHParamSpecs _ =
    [mkPtrHandleTHParamSpec @pointee @hHs (Proxy @hHs)]
  jcArgSignatureTypes _ =
    [typeRep (Proxy @(Ptr pointee))]

instance
  (JanusCTyped pointee, Typeable hHs, Coercible (Ptr pointee) hHs) =>
  JanusCValRet t (ViaPtrHandle t pointee hHs)
  where
  jcFinishValRet _ (ViaPtrHandle ptrExp) =
    finishFunction ptrExp >> pure []
  jcCallValRet _ _ fp args = do
    raw <- callFFI fp (retPtr retVoid) (reverse args)
    pure (coerceFromVoidPtr @hHs @pointee raw)
  jcTHValRetSpec _ eff _ =
    mkPtrHandleTHRetSpec @pointee @hHs eff (Proxy @hHs) (Proxy @pointee)
  jcRetSignatureTypes _ _ =
    [typeRep (Proxy @(Ptr pointee))]

--------------------------------------------------------------------------------
-- Generic Multi-Field HKD Wrapper (`HKD d e`) for Arbitrary HKD Records
--------------------------------------------------------------------------------

newtype HKD (d :: (K.Type -> K.Type) -> K.Type) (e :: K.Type -> K.Type) = HKD
  { unHKD :: d e
  }
  deriving stock (Generic)

instance (JanusCTyped a) => JanusCFixField t (PtrOf (JanusCT t) a) where
  jcfixFieldTypes pt _ = jcfixFieldTypes pt (Proxy @(JanusCT t (Ptr a)))
  jcfixFieldElemCTypes pt _ = jcfixFieldElemCTypes pt (Proxy @(JanusCT t (Ptr a)))
  jcfixFieldExtractExps pt (PtrOf p) = jcfixFieldExtractExps pt p
  jcfixFieldMakeParams pt n0 =
    let (n1, mp, p) = jcfixFieldMakeParams @t @(JanusCT t (Ptr a)) pt n0
     in (n1, mp, PtrOf p)
  jcfixFieldRebuild pt es0 =
    let (p, es1) = jcfixFieldRebuild @t @(JanusCT t (Ptr a)) pt es0
     in (PtrOf p, es1)

instance
  (Generic (sub (PtrOf (JanusCT t))), GJanusCFixLeaves t (Rep (sub (PtrOf (JanusCT t))))) =>
  JanusCFixField t (sub (PtrOf (JanusCT t)))
  where
  jcfixFieldTypes pt _ = gFixLeafTypes pt (Proxy @(Rep (sub (PtrOf (JanusCT t)))))
  jcfixFieldElemCTypes pt _ = gFixLeafCTypes pt (Proxy @(Rep (sub (PtrOf (JanusCT t)))))
  jcfixFieldExtractExps pt s = gFixExtractExps pt (from s)
  jcfixFieldMakeParams pt n0 =
    let (n1, mp, repS) = gFixMakeParams @t @(Rep (sub (PtrOf (JanusCT t)))) pt n0
     in (n1, mp, to repS)
  jcfixFieldRebuild pt es0 =
    let (repS, es1) = gFixRebuild @t @(Rep (sub (PtrOf (JanusCT t)))) pt es0
     in (to repS, es1)

instance
  (Generic (d (JanusCT t)), GJanusCFixLeaves t (Rep (d (JanusCT t)))) =>
  JanusCFixParam t (HKD d (JanusCT t))

instance
  (Generic (d (JanusCT t)), GJanusCFixLeaves t (Rep (d (JanusCT t)))) =>
  JanusCFixMonRet t (HKD d (JanusCT t))

instance
  (Generic (sub (PtrOf (JanusCT t))), GJanusCFixLeaves t (Rep (sub (PtrOf (JanusCT t))))) =>
  JanusCFixParam t (PtrStruct sub (JanusCT t))

instance
  (Generic (sub (PtrOf (JanusCT t))), GJanusCFixLeaves t (Rep (sub (PtrOf (JanusCT t))))) =>
  JanusCFixMonRet t (PtrStruct sub (JanusCT t))

class JanusHKD (d :: (K.Type -> K.Type) -> K.Type) where
  hkdEmitArg :: forall t. Proxy t -> Int -> (Int, JanusCM [Param], d (JanusCT t))
  hkdPackArgs :: d Identity -> [Arg] -> [Arg]
  hkdDummy :: forall t. d (JanusCT t)
  hkdSignatureTypes :: Proxy d -> [TypeRep]

  default hkdEmitArg ::
    forall t.
    (Generic (d (JanusCT t)), GHKDLeaves t (Rep (d Identity)) (Rep (d (JanusCT t)))) =>
    Proxy t ->
    Int ->
    (Int, JanusCM [Param], d (JanusCT t))
  hkdEmitArg _ n =
    let (n', mkPs, repCT) = gEmitArg @t @(Rep (d Identity)) @(Rep (d (JanusCT t))) n
     in (n', mkPs, to repCT)

  default hkdPackArgs ::
    (Generic (d Identity), GHKDLeaves PortableC (Rep (d Identity)) (Rep (d JanusC))) =>
    d Identity ->
    [Arg] ->
    [Arg]
  hkdPackArgs v acc = gPackArgs @PortableC @(Rep (d Identity)) @(Rep (d JanusC)) (from v) acc

  default hkdDummy ::
    forall t.
    (Generic (d (JanusCT t)), GHKDLeaves t (Rep (d Identity)) (Rep (d (JanusCT t)))) =>
    d (JanusCT t)
  hkdDummy = to (gDummy @t @(Rep (d Identity)) @(Rep (d (JanusCT t))))

  default hkdSignatureTypes ::
    (GHKDLeaves PortableC (Rep (d Identity)) (Rep (d JanusC))) =>
    Proxy d ->
    [TypeRep]
  hkdSignatureTypes _ = gSignatureTypes @PortableC @(Rep (d Identity)) @(Rep (d JanusC))

class GHKDLeaves (t :: K.Type) (rId :: K.Type -> K.Type) (rCT :: K.Type -> K.Type) where
  gEmitArg :: Int -> (Int, JanusCM [Param], rCT p)
  gPackArgs :: rId p -> [Arg] -> [Arg]
  gDummy :: rCT p
  gSignatureTypes :: [TypeRep]

instance (GHKDLeaves t fId fCT) => GHKDLeaves t (M1 i c fId) (M1 i c fCT) where
  gEmitArg n = let (n', mp, r) = gEmitArg @t @fId @fCT n in (n', mp, M1 r)
  gPackArgs (M1 x) acc = gPackArgs @t @fId @fCT x acc
  gDummy = M1 (gDummy @t @fId @fCT)
  gSignatureTypes = gSignatureTypes @t @fId @fCT

instance
  (GHKDLeaves t fId fCT, GHKDLeaves t gId gCT) =>
  GHKDLeaves t (fId :*: gId) (fCT :*: gCT)
  where
  gEmitArg n0 =
    let (n1, mp1, rf) = gEmitArg @t @fId @fCT n0
        (n2, mp2, rg) = gEmitArg @t @gId @gCT n1
     in (n2, (<>) <$> mp1 <*> mp2, rf :*: rg)
  gPackArgs (fx :*: gx) acc =
    let acc1 = gPackArgs @t @fId @fCT fx acc
     in gPackArgs @t @gId @gCT gx acc1
  gDummy = gDummy @t @fId @fCT :*: gDummy @t @gId @gCT
  gSignatureTypes = gSignatureTypes @t @fId @fCT <> gSignatureTypes @t @gId @gCT

instance (JanusCTyped a, FFIArg a) => GHKDLeaves t (K1 i (Identity a)) (K1 i (JanusCT t a)) where
  gEmitArg n =
    let aid = mkArgId n
        mp = do
          JCType spec dec <- getJanusCType (Proxy @a)
          pure [Param (Just aid) spec dec noLoc]
        v = JanusCT (pure (RVal (Var aid noLoc)))
     in (n + 1, mp, K1 v)
  gPackArgs (K1 (Identity x)) acc = arg x : acc
  gDummy = K1 (JanusCT (pure (RVal (Var (Id "this_is_a_bug_if_you_see_this" noLoc) noLoc))))
  gSignatureTypes = [typeRep (Proxy @a)]

instance (JanusHKD sub) => GHKDLeaves t (K1 i (sub Identity)) (K1 i (sub (JanusCT t))) where
  gEmitArg n = let (n', mp, s) = hkdEmitArg @sub (Proxy @t) n in (n', mp, K1 s)
  gPackArgs (K1 s) acc = hkdPackArgs s acc
  gDummy = K1 (hkdDummy @sub @t)
  gSignatureTypes = hkdSignatureTypes (Proxy @sub)

type instance JanusCHost (HKD d (JanusCT _)) = d Identity

instance (JanusHKD d) => JanusCArg t (HKD d (JanusCT t)) where
  jcEmitArg n =
    let (n', mkPs, valCT) = hkdEmitArg @d (Proxy @t) n
     in (n', mkPs, HKD valCT)
  jcDummyArg = HKD (hkdDummy @d @t)
  jcWithHostArg _ valHs prevArgs k = k (hkdPackArgs valHs prevArgs)
  jcTHParamSpecs _ =
    error "Janus.Backend.C.TH: multi-parameter by-value HKD records are not supported in TH splices; pass Ptr (CStruct d) or a container handle"
  jcArgSignatureTypes _ = hkdSignatureTypes (Proxy @d)
