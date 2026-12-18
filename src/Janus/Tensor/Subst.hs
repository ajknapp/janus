{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Single, memoized, statically capture-avoiding simultaneous substitution
-- and α-canonicalization engine for @Janus.Tensor@, built on "Janus.Tensor.Foil"
-- (Maclaurin, Radul, & Paszke, /The Foil/, arXiv:2210.04729).
--
-- Replaces all ad-hoc substitution passes across @Fuse.hs@, @AD/Forward.hs@,
-- @AD/Reverse.hs@, @Cluster.hs@, and @CSE.hs@, guaranteeing:
--
-- 1. Zero variable capture across @ELet@, @EReduce@, @EGuardedAffine@,
--    @NFor@, @NScatter@, @NScan@, @STFor@, @STParFor@, @STReduce@, @STProgram@,
--    @AccumParFor@, and @MonoidSpec@.
-- 2. Full simultaneous multi-binding substitution (eliminating the multi-key
--    shadowing bugs).
-- 3. Universal DAG memoization over BOTH 'RawNode' and 'RawExpr' (eliminating
--    exponential blowup on shared diamond expression DAGs).
-- 4. Canonical α-equivalent Merkle digests via 'alphaCanonNode' / 'alphaCanonMulti'.
module Janus.Tensor.Subst
  ( -- * Simultaneous Foil Substitutions (`Sub`)
    SomeIxRepl (..),
    SomeScRepl (..),
    Sub,
    idSub,
    emptySub,
    emptyVoidSub,
    subIsEmpty,
    sinkSub,
    addRenameIx,
    addRenameSc,
    addRenameRef,
    addRenameMTab,
    addSubstIx,
    addSubstSc,
    extendSubBinderIx,
    extendSubBinderSc,
    extendSubSubstIx,
    extendSubSubstSc,

    -- * Core Simultaneous Capture-Avoiding Substitution
    substIx,
    substExpr,
    substNode,
    substHExprArgs,
    substHNodeArgs,
    substSTStmts,
    substSTProgram,
    substSTProgramMTab,
    substSTProgramExpr,
    substSTMultiCall,
    substAccumStmts,
    substAccumProgram,
    substContractSpec,
    substMonoidSpec,

    -- * Ergonomic Single- & Dual-Binder Substitution Helpers
    substSingleIx,
    substSingleIxInIx,
    substSingleIxInNode,
    substSingleIxInSTStmts,
    substSingleIxInAccumStmts,
    substSingleSc,
    substDualSc,

    -- * Canonical α-Normalization (Replaces @alphaCanonicalizeMulti@)
    alphaCanonNode,
    alphaCanonMulti,
    alphaCanonExpr,
    alphaCanonMonoid,
    refreshNodeInScope,
  )
where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import Data.Bits (shiftL, shiftR, xor, (.|.))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Data.Word (Word64)
import Janus.Tensor.Algebra (TensorScalar)
import Janus.Tensor.Foil
  ( DExt,
    Distinct,
    ExtEvidence (..),
    Name,
    NameBinder (..),
    NameMap,
    S (..),
    Scope,
    VarRole (..),
    dExtTrans,
    emptyScope,
    nameId,
    nameOf,
    nmEmpty,
    nmInsert,
    nmLookup,
    nmNull,
    scopeNext,
    sinkName,
    withFresh2,
    withOpenedScope,
    withRefreshed,
    withRefreshedList,
  )
import Janus.Tensor.IR
  ( AccumProgram (..),
    AccumStmt (..),
    ContractOperand (..),
    ContractSpec (..),
    Digest (..),
    HExprArgs (..),
    HNodeArgs (..),
    KernelCall (..),
    MonoidSpec (..),
    RawExpr (..),
    RawExprS (..),
    RawIx (..),
    RawNode (..),
    STMTabSlice (..),
    STMultiCall (..),
    STOutSpecs (..),
    STProgram (..),
    STStmt (..),
    SomeRawNode (..),
    mkAnnotateExpr,
    mkAnnotateNode,
    mkAssocScan,
    mkBinOp,
    mkCast,
    mkCmp,
    mkContract,
    mkFor,
    mkGuardedAffine,
    mkIf,
    mkImagPart,
    mkIndex,
    mkIterate,
    mkKernelCall,
    mkKernelPrimOut,
    mkLet,
    mkMkComplex,
    mkMonoidSpecWithKind,
    mkOrd,
    mkRawIxPair,
    mkRawIxTag,
    mkReadMTab,
    mkReadSTRef,
    mkRealPart,
    mkReduce,
    mkReindex,
    mkRunAccum,
    mkRunST,
    mkRunSTOut,
    mkRunSTScalar,
    mkSTMultiCall,
    mkScalarPrim,
    mkScalarVar,
    mkScan,
    mkScatter,
    mkSelect,
    mkUnOp,
    rawExprDigest,
    rawIxDigest,
    rawIxShape,
    rawNodeDigest,
    rawNodeShape,
    sinkClosedNode,
    tryCloseNode,
  )
import Janus.Tensor.Index (eqSIx)
import Unsafe.Coerce (unsafeCoerce)

--------------------------------------------------------------------------------
-- 1. Simultaneous Substitution Environment (`Sub i o`)
--------------------------------------------------------------------------------

data SomeIxRepl (o :: S) where
  IxRename :: !(Name IxR o) -> SomeIxRepl o
  IxSubst :: !(RawIx o j) -> SomeIxRepl o

data SomeScRepl (o :: S) where
  ScRename :: !(Name ScR o) -> SomeScRepl o
  ScSubst :: (TensorScalar b) => !(RawExpr o b) -> SomeScRepl o

data RefreshMode
  = NoRefresh
  | AlphaCanon
  | RefreshAboveScope
  deriving stock (Eq, Ord, Show)

-- | Simultaneous capture-avoiding substitution from scope @i@ to scope @o@.
--
-- Invariant: any variable in @i@ NOT present in the maps is kept with the same
-- 'nameId' (valid when @i ~ o@ or when refreshing all binders in a closed term).
-- Whenever a binder is traversed, 'withRefreshed' allocates a strictly fresh
-- name in @o'@ and inserts it into the map (shadowing any outer entry with the
-- same ID).
--
-- | O(1) incrementally updated 128-bit SplitMix64 XOR-hash for 'Sub' maps.
-- Associative, commutative, and self-inverse so identical 'NameMap's produce
-- the exact same 'Hash128' regardless of insertion order or overwrites, with
-- zero allocation and zero O(|map|) SHA-256 rehashing on nested @ELet@s.
data Hash128 = Hash128 !Word64 !Word64
  deriving stock (Eq, Ord)

emptyHash128 :: Hash128
emptyHash128 = Hash128 0 0

xorHash128 :: Hash128 -> Hash128 -> Hash128
xorHash128 (Hash128 a1 b1) (Hash128 a2 b2) = Hash128 (xor a1 a2) (xor b1 b2)
{-# INLINE xorHash128 #-}

mix64 :: Word64 -> Word64
mix64 z0 =
  let !z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
      !z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
   in z2 `xor` (z2 `shiftR` 31)
{-# INLINE mix64 #-}

digestWords :: Digest -> (Word64, Word64)
digestWords (Digest bs) =
  let !n = BS.length bs
      readU64 off
        | off + 8 <= n =
            fromIntegral (BS.index bs off)
              .|. (fromIntegral (BS.index bs (off + 1)) `shiftL` 8)
              .|. (fromIntegral (BS.index bs (off + 2)) `shiftL` 16)
              .|. (fromIntegral (BS.index bs (off + 3)) `shiftL` 24)
              .|. (fromIntegral (BS.index bs (off + 4)) `shiftL` 32)
              .|. (fromIntegral (BS.index bs (off + 5)) `shiftL` 40)
              .|. (fromIntegral (BS.index bs (off + 6)) `shiftL` 48)
              .|. (fromIntegral (BS.index bs (off + 7)) `shiftL` 56)
        | otherwise =
            BS.foldl' (\acc b -> mix64 (acc `xor` fromIntegral b)) 0x243f6a8885a308d3 bs
   in (readU64 0, readU64 8)
{-# INLINE digestWords #-}

hashEntry128 :: Word64 -> Int -> Word64 -> Word64 -> Hash128
hashEntry128 tag k v1 v2 =
  let !kw = fromIntegral k
      !h1 = mix64 (tag `xor` (kw * 0x9e3779b97f4a7c15) `xor` mix64 v1 `xor` (v2 * 0x517cc1b727220a95))
      !h2 = mix64 ((tag + 0x9e3779b97f4a7c15) `xor` (kw * 0x94d049bb133111eb) `xor` v1 `xor` mix64 v2)
   in Hash128 h1 h2
{-# INLINE hashEntry128 #-}

hashIxEntry :: Name IxR i -> SomeIxRepl o -> Hash128
hashIxEntry k = \case
  IxRename v -> hashEntry128 0x101 (nameId k) (fromIntegral (nameId v)) 1
  IxSubst r ->
    let (w1, w2) = digestWords (rawIxDigest r)
     in hashEntry128 0x102 (nameId k) w1 w2
{-# INLINE hashIxEntry #-}

hashScEntry :: Name ScR i -> SomeScRepl o -> Hash128
hashScEntry k = \case
  ScRename v -> hashEntry128 0x201 (nameId k) (fromIntegral (nameId v)) 1
  ScSubst r ->
    let (w1, w2) = digestWords (rawExprDigest r)
     in hashEntry128 0x202 (nameId k) w1 w2
{-# INLINE hashScEntry #-}

hashNameEntry :: Word64 -> Name r i -> Name r o -> Hash128
hashNameEntry tag k v = hashEntry128 tag (nameId k) (fromIntegral (nameId v)) 1
{-# INLINE hashNameEntry #-}

data Sub (i :: S) (o :: S) = Sub
  { subIx :: !(NameMap IxR i (SomeIxRepl o)),
    subSc :: !(NameMap ScR i (SomeScRepl o)),
    subRef :: !(NameMap RefR i (Name RefR o)),
    subMTab :: !(NameMap MTabR i (Name MTabR o)),
    subRefresh :: !RefreshMode,
    subIxHash :: !Hash128,
    subScHash :: !Hash128,
    subRefHash :: !Hash128,
    subMTabHash :: !Hash128
  }

mkEmptySub :: RefreshMode -> Sub i o
mkEmptySub rm =
  Sub nmEmpty nmEmpty nmEmpty nmEmpty rm emptyHash128 emptyHash128 emptyHash128 emptyHash128

idSub :: Sub n n
idSub = mkEmptySub NoRefresh

emptySub :: Sub n n
emptySub = idSub

emptyVoidSub :: Sub VoidS o
emptyVoidSub = mkEmptySub NoRefresh

alphaSub :: Sub i o
alphaSub = mkEmptySub AlphaCanon

refreshAboveSub :: Sub i o
refreshAboveSub = mkEmptySub RefreshAboveScope

-- | Refresh all binders in a closed 'RawNode VoidS i a' strictly above @sc :: Scope n@
-- so open terms valid in @sc@ can be substituted into its 'NInput' leaves without
-- any possibility of variable capture.
refreshNodeInScope :: (Distinct n, TensorScalar a) => Scope n -> RawNode VoidS i a -> RawNode n i a
refreshNodeInScope sc = substNode sc refreshAboveSub

subIsEmpty :: Sub i o -> Bool
subIsEmpty s =
  subRefresh s == NoRefresh
    && nmNull (subIx s)
    && nmNull (subSc s)
    && nmNull (subRef s)
    && nmNull (subMTab s)

sinkSub :: forall i o o'. (DExt o o') => Sub i o -> Sub i o'
sinkSub = unsafeCoerce
{-# INLINE sinkSub #-}

addRenameIx :: Name IxR i -> Name IxR o -> Sub i o -> Sub i o
addRenameIx old new s =
  let !ent = IxRename new
      !hNew = hashIxEntry old ent
      !hOld = maybe emptyHash128 (hashIxEntry old) (nmLookup old (subIx s))
   in s {subIx = nmInsert old ent (subIx s), subIxHash = xorHash128 (subIxHash s) (xorHash128 hOld hNew)}

addRenameSc :: Name ScR i -> Name ScR o -> Sub i o -> Sub i o
addRenameSc old new s =
  let !ent = ScRename new
      !hNew = hashScEntry old ent
      !hOld = maybe emptyHash128 (hashScEntry old) (nmLookup old (subSc s))
   in s {subSc = nmInsert old ent (subSc s), subScHash = xorHash128 (subScHash s) (xorHash128 hOld hNew)}

addRenameRef :: Name RefR i -> Name RefR o -> Sub i o -> Sub i o
addRenameRef old new s =
  let !hNew = hashNameEntry 0x301 old new
      !hOld = maybe emptyHash128 (hashNameEntry 0x301 old) (nmLookup old (subRef s))
   in s {subRef = nmInsert old new (subRef s), subRefHash = xorHash128 (subRefHash s) (xorHash128 hOld hNew)}

addRenameMTab :: Name MTabR i -> Name MTabR o -> Sub i o -> Sub i o
addRenameMTab old new s =
  let !hNew = hashNameEntry 0x401 old new
      !hOld = maybe emptyHash128 (hashNameEntry 0x401 old) (nmLookup old (subMTab s))
   in s {subMTab = nmInsert old new (subMTab s), subMTabHash = xorHash128 (subMTabHash s) (xorHash128 hOld hNew)}

addSubstIx :: Name IxR i -> RawIx o k -> Sub i o -> Sub i o
addSubstIx old repl s =
  let !ent = IxSubst repl
      !hNew = hashIxEntry old ent
      !hOld = maybe emptyHash128 (hashIxEntry old) (nmLookup old (subIx s))
   in s {subIx = nmInsert old ent (subIx s), subIxHash = xorHash128 (subIxHash s) (xorHash128 hOld hNew)}

addSubstSc :: (TensorScalar a) => Name ScR i -> RawExpr o a -> Sub i o -> Sub i o
addSubstSc old repl s =
  let !ent = ScSubst repl
      !hNew = hashScEntry old ent
      !hOld = maybe emptyHash128 (hashScEntry old) (nmLookup old (subSc s))
   in s {subSc = nmInsert old ent (subSc s), subScHash = xorHash128 (subScHash s) (xorHash128 hOld hNew)}

-- | Extend @Sub i o@ across an index binder @b :: NameBinder IxR i i'@ mapped
-- to fresh binder @b' :: NameBinder IxR o o'@.
extendSubBinderIx ::
  forall i i' o o'.
  (DExt i i', DExt o o') =>
  NameBinder IxR i i' ->
  NameBinder IxR o o' ->
  Sub i o ->
  Sub i' o'
extendSubBinderIx b b' s =
  let s' = unsafeCoerce (sinkSub @i @o @o' s) :: Sub i' o'
   in addRenameIx (nameOf b) (nameOf b') s'

extendSubBinderSc ::
  forall i i' o o'.
  (DExt i i', DExt o o') =>
  NameBinder ScR i i' ->
  NameBinder ScR o o' ->
  Sub i o ->
  Sub i' o'
extendSubBinderSc b b' s =
  let s' = unsafeCoerce (sinkSub @i @o @o' s) :: Sub i' o'
   in addRenameSc (nameOf b) (nameOf b') s'

-- | Extend @Sub i o@ by substituting binder @b :: NameBinder IxR i i'@ with
-- @repl :: RawIx o k@ (eliminating @b@ cleanly).
extendSubSubstIx ::
  (DExt i i') =>
  NameBinder IxR i i' ->
  RawIx o k ->
  Sub i o ->
  Sub i' o
extendSubSubstIx b repl s =
  let s' = unsafeCoerce s :: Sub i' o
   in addSubstIx (nameOf b) repl s'

-- | Extend @Sub i o@ by substituting binder @b :: NameBinder ScR i i'@ with
-- @repl :: RawExpr o a@ (eliminating @b@ cleanly).
extendSubSubstSc ::
  (DExt i i', TensorScalar a) =>
  NameBinder ScR i i' ->
  RawExpr o a ->
  Sub i o ->
  Sub i' o
extendSubSubstSc b repl s =
  let s' = unsafeCoerce s :: Sub i' o
   in addSubstSc (nameOf b) repl s'

-- | O(1) content-addressed key for @(Sub, scopeNext)@ backed by the 4
-- incrementally updated 128-bit SplitMix64 hashes stored on 'Sub'.
data EnvKey = EnvKey !Int !RefreshMode !Hash128 !Hash128 !Hash128 !Hash128
  deriving stock (Eq, Ord)

mkEnvKey :: Scope o -> Sub i o -> EnvKey
mkEnvKey sc s = EnvKey (scopeNext sc) (subRefresh s) (subIxHash s) (subScHash s) (subRefHash s) (subMTabHash s)
{-# INLINE mkEnvKey #-}

--------------------------------------------------------------------------------
-- 2. Memoized Substitution Engine
--------------------------------------------------------------------------------

data AnyExprBox where
  AnyExprBox :: (TensorScalar a) => !(RawExpr o a) -> AnyExprBox

data AnyNodeBox where
  AnyNodeBox :: (TensorScalar a) => !(RawNode o i a) -> AnyNodeBox

data SubstCache = SubstCache
  { scExprs :: !(Map.Map (Digest, EnvKey) AnyExprBox),
    scNodes :: !(Map.Map (Digest, EnvKey) AnyNodeBox)
  }

emptySubstCache :: SubstCache
emptySubstCache = SubstCache Map.empty Map.empty

type SubstM = State SubstCache

lookupRefName :: Sub i o -> Name RefR i -> Name RefR o
lookupRefName s r =
  case nmLookup r (subRef s) of
    Just r' -> r'
    Nothing -> unsafeCoerce r

lookupMTabName :: Sub i o -> Name MTabR i -> Name MTabR o
lookupMTabName s t =
  case nmLookup t (subMTab s) of
    Just t' -> t'
    Nothing -> unsafeCoerce t

substIxM :: (Distinct o) => Scope o -> Sub i o -> RawIx i k -> SubstM (RawIx o k)
substIxM sc s = \case
  RIxVar v sh ->
    case nmLookup v (subIx s) of
      Just (IxRename v') -> pure (RIxVar v' sh)
      Just (IxSubst r) ->
        case eqSIx sh (rawIxShape r) of
          Just Refl -> pure r
          Nothing -> pure (RIxVar (unsafeCoerce v) sh)
      Nothing -> pure (RIxVar (unsafeCoerce v) sh)
  RIxConst c sh -> pure (RIxConst c sh)
  RIxPair a b -> mkRawIxPair <$> substIxM sc s a <*> substIxM sc s b
  RIxFst p -> do
    p' <- substIxM sc s p
    pure $ case p' of
      RIxPair a _ -> a
      _ -> RIxFst p'
  RIxSnd p -> do
    p' <- substIxM sc s p
    pure $ case p' of
      RIxPair _ b -> b
      _ -> RIxSnd p'
  RIxInL sb a -> RIxInL sb <$> substIxM sc s a
  RIxInR sa b -> RIxInR sa <$> substIxM sc s b
  RIxTag p a -> mkRawIxTag p <$> substIxM sc s a
  RIxUntag a -> do
    a' <- substIxM sc s a
    pure $ case a' of
      RIxTag _ x -> x
      _ -> RIxUntag a'
  RIxApplyIso iso a -> RIxApplyIso iso <$> substIxM sc s a
  RIxApplyPrism pr a -> RIxApplyPrism pr <$> substIxM sc s a
  RIxFromOrd sh e -> RIxFromOrd sh <$> substExprM sc s e

substHExprArgsM :: (Distinct o) => Scope o -> Sub i o -> HExprArgs i ts -> SubstM (HExprArgs o ts)
substHExprArgsM _ _ HANil = pure HANil
substHExprArgsM sc s (HACons e rest) = HACons <$> substExprM sc s e <*> substHExprArgsM sc s rest

substHNodeArgsM :: (Distinct o) => Scope o -> Sub i o -> HNodeArgs i specs -> SubstM (HNodeArgs o specs)
substHNodeArgsM _ _ HNNil = pure HNNil
substHNodeArgsM sc s (HNCons n rest) = HNCons <$> substNodeM sc s n <*> substHNodeArgsM sc s rest

substExprM :: forall i o a. (Distinct o, TensorScalar a) => Scope o -> Sub i o -> RawExpr i a -> SubstM (RawExpr o a)
substExprM sc s expr = case expr of
  -- O(1) leaf fast path: avoids map lookup/insertion and EnvKey construction on leaves
  ELit d v -> pure (ELit d v)
  EShapeSize d sh -> pure (EShapeSize d sh)
  EScalarVar _ v nm ->
    case nmLookup v (subSc s) of
      Just (ScRename v') -> pure (mkScalarVar v' nm)
      Just (ScSubst (repl :: RawExpr o b))
        | Just Refl <- eqT @a @b -> pure repl
      _ -> pure (mkScalarVar (unsafeCoerce v) nm)
  EReadSTRef _ r -> pure (mkReadSTRef (lookupRefName s r))
  _ -> do
    let !eDig = rawExprDigest expr
        !envK = mkEnvKey sc s
        !key = (eDig, envK)
    mHit <- gets (Map.lookup key . scExprs)
    case mHit of
      Just (AnyExprBox (cached :: RawExpr o0 b))
        | Just Refl <- eqT @a @b -> pure (unsafeCoerce cached)
      _ -> do
        res <- case expr of
          EOrd _ ix -> mkOrd <$> substIxM sc s ix
          EUnOp _ op x -> mkUnOp op <$> substExprM sc s x
          EBinOp _ op x y -> mkBinOp op <$> substExprM sc s x <*> substExprM sc s y
          ECmp _ op x y -> mkCmp op <$> substExprM sc s x <*> substExprM sc s y
          ESelect _ c t f -> mkSelect <$> substExprM sc s c <*> substExprM sc s t <*> substExprM sc s f
          EIf _ c t f -> mkIf <$> substExprM sc s c <*> substExprM sc s t <*> substExprM sc s f
          ELet _ b rhs body -> do
            rhs' <- substExprM sc s rhs
            withBinderScope sc b $ \b' sc' -> do
              let s' = extendSubBinderSc b b' s
              body' <- substExprM sc' s' body
              pure (mkLet b' rhs' body')
          ECast _ x -> mkCast <$> substExprM sc s x
          ERealPart _ x -> mkRealPart <$> substExprM sc s x
          EImagPart _ x -> mkImagPart <$> substExprM sc s x
          EMkComplex _ r im -> mkMkComplex <$> substExprM sc s r <*> substExprM sc s im
          EIndex _ n ix -> mkIndex <$> substNodeM sc s n <*> substIxM sc s ix
          EReduce _ mon sh b body ->
            let mon' = if subRefresh s /= NoRefresh then alphaCanonMonoid mon else mon
             in withBinderScope sc b $ \b' sc' -> do
                  let s' = extendSubBinderIx b b' s
                  body' <- substExprM sc' s' body
                  pure (mkReduce mon' sh b' body')
          EScalarPrim _ sp args -> mkScalarPrim sp <$> substHExprArgsM sc s args
          EAnnotate _ attrs x -> mkAnnotateExpr attrs <$> substExprM sc s x
          EReadMTab _ t sh ix -> mkReadMTab (lookupMTabName s t) sh <$> substIxM sc s ix
          ERunSTScalar _ prog -> mkRunSTScalar <$> substSTProgramExprM sc s prog
          EGuardedAffine _ aff ix b body -> do
            ix' <- substIxM sc s ix
            withBinderScope sc b $ \b' sc' -> do
              let s' = extendSubBinderIx b b' s
              body' <- substExprM sc' s' body
              pure (mkGuardedAffine aff ix' b' body')
        modify' (\c -> c {scExprs = Map.insert key (AnyExprBox res) (scExprs c)})
        pure res
  where
    withBinderScope ::
      forall r0 l0 res0.
      Scope o ->
      NameBinder r0 i l0 ->
      (forall o'. (Distinct o', DExt i l0, DExt o o') => NameBinder r0 o o' -> Scope o' -> res0) ->
      res0
    withBinderScope sc0 (Binder v) k = withRefreshed sc0 v k

collectSTLocalDecls :: [STStmt l] -> ([Name RefR l], [Name MTabR l])
collectSTLocalDecls = go ([], [])
  where
    go acc [] = acc
    go (rs, ms) (st : rest) =
      let acc' = case st of
            STNewRef r _ -> (r : rs, ms)
            STNewMTab t _ _ -> (rs, t : ms)
            STFor _ _ b ->
              let (rs', ms') = collectSTLocalDecls b
               in (map unsafeCoerce rs' <> rs, map unsafeCoerce ms' <> ms)
            STParFor _ _ b ->
              let (rs', ms') = collectSTLocalDecls b
               in (map unsafeCoerce rs' <> rs, map unsafeCoerce ms' <> ms)
            STWhile _ b ->
              let (rs', ms') = collectSTLocalDecls b
               in (rs' <> rs, ms' <> ms)
            STWhen _ b ->
              let (rs', ms') = collectSTLocalDecls b
               in (rs' <> rs, ms' <> ms)
            _ -> (rs, ms)
       in go acc' rest

dedupByNameId :: [Name r l] -> [Name r l]
dedupByNameId = reverse . snd . foldl' step (Map.empty, [])
  where
    step (seen, acc) v
      | Map.member (nameId v) seen = (seen, acc)
      | otherwise = (Map.insert (nameId v) () seen, v : acc)

substSliceM :: (Distinct o) => Scope o -> Sub i o -> STMTabSlice i a -> SubstM (STMTabSlice o a)
substSliceM sc s sl =
  STMTabSlice (lookupMTabName s (smsTabId sl))
    <$> substExprM sc s (smsRowOff sl)
    <*> substExprM sc s (smsColOff sl)
    <*> substExprM sc s (smsRows sl)
    <*> substExprM sc s (smsCols sl)
    <*> substExprM sc s (smsRowStride sl)
    <*> pure (smsOp sl)

substSTStmtsM :: (Distinct o) => Scope o -> Sub i o -> [STStmt i] -> SubstM [STStmt o]
substSTStmtsM sc s = mapM go
  where
    go = \case
      STNewRef r e -> STNewRef (lookupRefName s r) <$> substExprM sc s e
      STWriteRef r e -> STWriteRef (lookupRefName s r) <$> substExprM sc s e
      STNewMTab t sh n -> STNewMTab (lookupMTabName s t) sh <$> substNodeM sc s n
      STWriteMTab t sh ix e -> STWriteMTab (lookupMTabName s t) sh <$> substIxM sc s ix <*> substExprM sc s e
      STAtomicAddMTab t sh ix e -> STAtomicAddMTab (lookupMTabName s t) sh <$> substIxM sc s ix <*> substExprM sc s e
      STFor sh b@(Binder v) body ->
        withRefreshed sc v $ \b' sc' ->
          STFor sh b' <$> substSTStmtsM sc' (extendSubBinderIx b b' s) body
      STWhile c body -> STWhile <$> substExprM sc s c <*> substSTStmtsM sc s body
      STWhen c body -> STWhen <$> substExprM sc s c <*> substSTStmtsM sc s body
      STParFor sh b@(Binder v) body ->
        withRefreshed sc v $ \b' sc' ->
          STParFor sh b' <$> substSTStmtsM sc' (extendSubBinderIx b b' s) body
      STReduce mon sh b@(Binder v) body rid ->
        let mon' = if subRefresh s /= NoRefresh then alphaCanonMonoid mon else mon
         in withRefreshed sc v $ \b' sc' ->
              STReduce mon' sh b'
                <$> substExprM sc' (extendSubBinderIx b b' s) body
                <*> pure (lookupRefName s rid)
      STContractUpdate sr mode sA sB sC tri ->
        STContractUpdate sr mode
          <$> substSliceM sc s sA
          <*> substSliceM sc s sB
          <*> substSliceM sc s sC
          <*> pure tri

substSTProgramWithM ::
  forall i o res.
  (Distinct o) =>
  Scope o ->
  Sub i o ->
  (forall l p. (Distinct p) => Scope p -> Sub l p -> res l -> SubstM (res p)) ->
  STProgram i res ->
  SubstM (STProgram o res)
substSTProgramWithM sc s substRes (STProgram stms res) =
  let (rawRefs, rawMTabs) = collectSTLocalDecls stms
      refs = dedupByNameId (reverse rawRefs)
      mtabs = dedupByNameId (reverse rawMTabs)
   in withOpenedScope sc $ \(sc0 :: Scope l0) ->
        withRefreshedList sc0 refs $ \refPairs (sc1 :: Scope l1) ->
          withRefreshedList sc1 mtabs $ \mtabPairs (sc2 :: Scope l2) ->
            case dExtTrans (dExtTrans (Ext @o @l0) (Ext @l0 @l1)) (Ext @l1 @l2) of
              Ext -> do
                let sBase = unsafeCoerce s
                    s1 = foldl' (\acc (old, new) -> addRenameRef old (sinkName new) acc) sBase refPairs
                    s2 = foldl' (\acc (old, new) -> addRenameMTab old new acc) s1 mtabPairs
                stms' <- substSTStmtsM sc2 s2 stms
                res' <- substRes sc2 s2 res
                pure (STProgram stms' res')

substSTProgramMTabM :: (Distinct o) => Scope o -> Sub i o -> STProgram i (Name MTabR) -> SubstM (STProgram o (Name MTabR))
substSTProgramMTabM sc s = substSTProgramWithM sc s (\_ s' nm -> pure (lookupMTabName s' nm))

substSTProgramExprM ::
  (Distinct o, TensorScalar a) =>
  Scope o ->
  Sub i o ->
  STProgram i (RawExprS a) ->
  SubstM (STProgram o (RawExprS a))
substSTProgramExprM sc s = substSTProgramWithM sc s (\sc' s' (RawExprS e) -> RawExprS <$> substExprM sc' s' e)

substSTOutSpecs :: Sub l p -> STOutSpecs l outs -> STOutSpecs p outs
substSTOutSpecs _ STONil = STONil
substSTOutSpecs s (STOCons sh t rest) = STOCons sh (lookupMTabName s t) (substSTOutSpecs s rest)

substSTMultiCallM :: forall i o outs. (Distinct o) => Scope o -> Sub i o -> STMultiCall i outs -> SubstM (STMultiCall o outs)
substSTMultiCallM sc s (STMultiCall _ stms outs) =
  let (rawRefs, rawMTabs) = collectSTLocalDecls stms
      refs = dedupByNameId (reverse rawRefs)
      mtabs = dedupByNameId (reverse rawMTabs)
   in withOpenedScope sc $ \(sc0 :: Scope l0) ->
        withRefreshedList sc0 refs $ \refPairs (sc1 :: Scope l1) ->
          withRefreshedList sc1 mtabs $ \mtabPairs (sc2 :: Scope l2) ->
            case dExtTrans (dExtTrans (Ext @o @l0) (Ext @l0 @l1)) (Ext @l1 @l2) of
              Ext -> do
                let sBase = unsafeCoerce s
                    s1 = foldl' (\acc (old, new) -> addRenameRef old (sinkName new) acc) sBase refPairs
                    s2 = foldl' (\acc (old, new) -> addRenameMTab old new acc) s1 mtabPairs
                stms' <- substSTStmtsM sc2 s2 stms
                let outs' = substSTOutSpecs s2 outs
                pure (mkSTMultiCall stms' outs')

substAccumStmtsM :: (Distinct o, TensorScalar a) => Scope o -> Sub i o -> [AccumStmt i k a] -> SubstM [AccumStmt o k a]
substAccumStmtsM sc s = mapM go
  where
    go = \case
      AccumWrite ix e -> AccumWrite <$> substIxM sc s ix <*> substExprM sc s e
      AccumParFor sh b@(Binder v) body ->
        withRefreshed sc v $ \b' sc' ->
          AccumParFor sh b' <$> substAccumStmtsM sc' (extendSubBinderIx b b' s) body
      AccumWhen c body -> AccumWhen <$> substExprM sc s c <*> substAccumStmtsM sc s body

substContractSpecM :: (Distinct o, TensorScalar a) => Scope o -> Sub i o -> ContractSpec i k a -> SubstM (ContractSpec o k a)
substContractSpecM sc s cs = do
  ops' <- mapM (\(ContractOperand n ls) -> (`ContractOperand` ls) <$> substNodeM sc s n) (csOperands cs)
  pure cs {csOperands = ops'}

substNodeM :: forall i o k a. (Distinct o, TensorScalar a) => Scope o -> Sub i o -> RawNode i k a -> SubstM (RawNode o k a)
substNodeM sc s node =
  case (subRefresh s, tryCloseNode node) of
    -- Fast path: closed subnodes under non-refreshing substitution sink in O(1)!
    (NoRefresh, Just closed) -> pure (sinkClosedNode closed)
    -- Depth-independent α-canonicalization: every closed subnode canonicalizes
    -- from emptyScope (0) so identical subgraphs at different nesting depths
    -- unify to the EXACT same Merkle digest (e.g. shared Cholesky across logdet + invQuadForm)!
    (AlphaCanon, Just closed)
      | scopeNext sc /= 0 || not (nmNull (subIx s) && nmNull (subSc s) && nmNull (subRef s) && nmNull (subMTab s)) ->
          sinkClosedNode <$> substNodeM emptyScope alphaSub closed
    _ -> goCached
  where
    goCached = do
      let !nDig = rawNodeDigest node
          !envK = mkEnvKey sc s
          !key = (nDig, envK)
      mHit <- gets (Map.lookup key . scNodes)
      case mHit of
        Just (AnyNodeBox (cached :: RawNode o0 k0 b))
          | Just Refl <- eqT @a @b,
            Just Refl <- eqSIx (rawNodeShape node) (rawNodeShape cached) ->
              pure (unsafeCoerce cached)
        _ -> do
          res <- case node of
            NInput _ nm sh -> pure (NInput nDig nm sh)
            NFor _ sh b@(Binder v) body ->
              withRefreshed sc v $ \b' sc' ->
                mkFor sh b' <$> substExprM sc' (extendSubBinderIx b b' s) body
            NReindex _ m inner -> mkReindex m <$> substNodeM sc s inner
            NScatter _ mon si sj b@(Binder v) dstIx valE ->
              let mon' = if subRefresh s /= NoRefresh then alphaCanonMonoid mon else mon
               in withRefreshed sc v $ \b' sc' ->
                    let s' = extendSubBinderIx b b' s
                     in mkScatter mon' si sj b' <$> substIxM sc' s' dstIx <*> substExprM sc' s' valE
            NRunAccum _ mon sh (AccumProgram stms) ->
              let mon' = if subRefresh s /= NoRefresh then alphaCanonMonoid mon else mon
               in mkRunAccum mon' sh . AccumProgram <$> substAccumStmtsM sc s stms
            NRunST _ sh prog -> mkRunST sh <$> substSTProgramMTabM sc s prog
            NRunSTOut _ call idx -> (`mkRunSTOut` idx) <$> substSTMultiCallM sc s call
            NScan _ sh initE xs bC@(Binder vC) bX@(Binder vX) stepE -> do
              initE' <- substExprM sc s initE
              xs' <- substNodeM sc s xs
              withRefreshed sc vC $ \bC' sc1 ->
                withRefreshed sc1 vX $ \bX' sc2 -> do
                  let s1 = extendSubBinderSc bC bC' s
                      s2 = extendSubBinderSc bX bX' s1
                  stepE' <- substExprM sc2 s2 stepE
                  pure (mkScan sh initE' xs' bC' bX' stepE')
            NAssocScan _ mon sh xs ->
              let mon' = if subRefresh s /= NoRefresh then alphaCanonMonoid mon else mon
               in mkAssocScan mon' sh <$> substNodeM sc s xs
            NContract _ sr spec -> mkContract sr <$> substContractSpecM sc s spec
            NKernelPrim _ call idx -> do
              args' <- substHNodeArgsM sc s (kcArgs call)
              pure (mkKernelPrimOut (mkKernelCall (kcSpec call) args') idx)
            NIterate _ steps ctxs stSh diagSh initN stepBody -> do
              ctxs' <- substHNodeArgsM sc s ctxs
              initN' <- substNodeM sc s initN
              let stepBody' = if subRefresh s /= NoRefresh then alphaCanonNode stepBody else stepBody
              pure (mkIterate steps ctxs' stSh diagSh initN' stepBody')
            NAnnotate _ attrs inner -> mkAnnotateNode attrs <$> substNodeM sc s inner
          modify' (\c -> c {scNodes = Map.insert key (AnyNodeBox res) (scNodes c)})
          pure res

--------------------------------------------------------------------------------
-- 3. Pure Top-Level Substitution Entry Points
--------------------------------------------------------------------------------

substIx :: (Distinct o) => Scope o -> Sub i o -> RawIx i k -> RawIx o k
substIx sc s ix = evalState (substIxM sc s ix) emptySubstCache

substExpr :: (Distinct o, TensorScalar a) => Scope o -> Sub i o -> RawExpr i a -> RawExpr o a
substExpr sc s e = evalState (substExprM sc s e) emptySubstCache

substNode :: (Distinct o, TensorScalar a) => Scope o -> Sub i o -> RawNode i k a -> RawNode o k a
substNode sc s n = evalState (substNodeM sc s n) emptySubstCache

substHExprArgs :: (Distinct o) => Scope o -> Sub i o -> HExprArgs i ts -> HExprArgs o ts
substHExprArgs sc s args = evalState (substHExprArgsM sc s args) emptySubstCache

substHNodeArgs :: (Distinct o) => Scope o -> Sub i o -> HNodeArgs i specs -> HNodeArgs o specs
substHNodeArgs sc s args = evalState (substHNodeArgsM sc s args) emptySubstCache

substSTStmts :: (Distinct o) => Scope o -> Sub i o -> [STStmt i] -> [STStmt o]
substSTStmts sc s stms = evalState (substSTStmtsM sc s stms) emptySubstCache

substSTProgram ::
  (Distinct o) =>
  Scope o ->
  Sub i o ->
  (forall l p. (Distinct p) => Scope p -> Sub l p -> res l -> res p) ->
  STProgram i res ->
  STProgram o res
substSTProgram sc s f prog =
  evalState (substSTProgramWithM sc s (\sc' s' r -> pure (f sc' s' r)) prog) emptySubstCache

substSTProgramMTab :: (Distinct o) => Scope o -> Sub i o -> STProgram i (Name MTabR) -> STProgram o (Name MTabR)
substSTProgramMTab sc s prog = evalState (substSTProgramMTabM sc s prog) emptySubstCache

substSTProgramExpr :: (Distinct o, TensorScalar a) => Scope o -> Sub i o -> STProgram i (RawExprS a) -> STProgram o (RawExprS a)
substSTProgramExpr sc s prog = evalState (substSTProgramExprM sc s prog) emptySubstCache

substSTMultiCall :: (Distinct o) => Scope o -> Sub i o -> STMultiCall i outs -> STMultiCall o outs
substSTMultiCall sc s call = evalState (substSTMultiCallM sc s call) emptySubstCache

substAccumStmts :: (Distinct o, TensorScalar a) => Scope o -> Sub i o -> [AccumStmt i k a] -> [AccumStmt o k a]
substAccumStmts sc s stms = evalState (substAccumStmtsM sc s stms) emptySubstCache

substAccumProgram :: (Distinct o, TensorScalar a) => Scope o -> Sub i o -> AccumProgram i k a -> AccumProgram o k a
substAccumProgram sc s (AccumProgram stms) = AccumProgram (substAccumStmts sc s stms)

substContractSpec :: (Distinct o, TensorScalar a) => Scope o -> Sub i o -> ContractSpec i k a -> ContractSpec o k a
substContractSpec sc s cs = evalState (substContractSpecM sc s cs) emptySubstCache

substMonoidSpec :: (TensorScalar a) => MonoidSpec a -> MonoidSpec a
substMonoidSpec = alphaCanonMonoid

--------------------------------------------------------------------------------
-- 4. Ergonomic Single- & Dual-Binder Substitution Helpers
--------------------------------------------------------------------------------

substSingleIx ::
  (Distinct n, TensorScalar a) =>
  Scope n ->
  NameBinder IxR n l ->
  RawIx n j ->
  RawExpr l a ->
  RawExpr n a
substSingleIx sc b@(Binder _) repl body =
  substExpr sc (extendSubSubstIx b repl idSub) body

substSingleIxInIx ::
  (Distinct n) =>
  Scope n ->
  NameBinder IxR n l ->
  RawIx n j ->
  RawIx l k ->
  RawIx n k
substSingleIxInIx sc b@(Binder _) repl target =
  substIx sc (extendSubSubstIx b repl idSub) target

substSingleIxInNode ::
  (Distinct n, TensorScalar a) =>
  Scope n ->
  NameBinder IxR n l ->
  RawIx n j ->
  RawNode l k a ->
  RawNode n k a
substSingleIxInNode sc b@(Binder _) repl target =
  substNode sc (extendSubSubstIx b repl idSub) target

substSingleIxInSTStmts ::
  (Distinct n) =>
  Scope n ->
  NameBinder IxR n l ->
  RawIx n j ->
  [STStmt l] ->
  [STStmt n]
substSingleIxInSTStmts sc b@(Binder _) repl stms =
  substSTStmts sc (extendSubSubstIx b repl idSub) stms

substSingleIxInAccumStmts ::
  (Distinct n, TensorScalar a) =>
  Scope n ->
  NameBinder IxR n l ->
  RawIx n j ->
  [AccumStmt l k a] ->
  [AccumStmt n k a]
substSingleIxInAccumStmts sc b@(Binder _) repl stms =
  substAccumStmts sc (extendSubSubstIx b repl idSub) stms

substSingleSc ::
  (Distinct n, TensorScalar b, TensorScalar a) =>
  Scope n ->
  NameBinder ScR n l ->
  RawExpr n b ->
  RawExpr l a ->
  RawExpr n a
substSingleSc sc b@(Binder _) repl body =
  substExpr sc (extendSubSubstSc b repl idSub) body

substDualSc ::
  (Distinct n, TensorScalar b, TensorScalar c, TensorScalar a) =>
  Scope n ->
  NameBinder ScR n l1 ->
  NameBinder ScR l1 l2 ->
  RawExpr n b ->
  RawExpr n c ->
  RawExpr l2 a ->
  RawExpr n a
substDualSc sc b1@(Binder _) b2@(Binder _) r1 r2 body =
  let s1 = extendSubSubstSc b1 r1 idSub
      s2 = extendSubSubstSc b2 r2 s1
   in substExpr sc s2 body

--------------------------------------------------------------------------------
-- 5. Canonical α-Normalization (Replaces 560-line @alphaCanonicalizeMulti@!)
--------------------------------------------------------------------------------

-- | Canonically α-normalize a closed 'MonoidSpec' starting from 'emptyScope'
-- (LHS = 0, RHS = 1, nested binders = 2, 3, ...).
alphaCanonMonoid :: (TensorScalar a) => MonoidSpec a -> MonoidSpec a
alphaCanonMonoid (MonoidSpec _ emptyE bL bR combE _ _ fk) =
  let emptyE' = alphaCanonExpr emptyE
   in withFresh2 emptyScope $ \bL' bR' sc2 ->
        let s1 = extendSubBinderSc bL bL' (alphaSub :: Sub VoidS VoidS)
            s2 = extendSubBinderSc bR bR' s1
            combE' = substExpr sc2 s2 combE
         in mkMonoidSpecWithKind fk emptyE' bL' bR' combE'

-- | Canonically α-normalize a closed 'RawExpr VoidS a' starting from 'emptyScope'.
alphaCanonExpr :: (TensorScalar a) => RawExpr VoidS a -> RawExpr VoidS a
alphaCanonExpr = substExpr emptyScope alphaSub

-- | Canonically α-normalize a closed 'RawNode VoidS i a' starting from 'emptyScope'.
alphaCanonNode :: (TensorScalar a) => RawNode VoidS i a -> RawNode VoidS i a
alphaCanonNode = substNode emptyScope alphaSub

-- | Jointly α-normalize multiple closed roots with a shared memo table so
-- α-equivalent sub-DAGs unify to identical Merkle 'Digest's in O(|DAG|).
alphaCanonMulti :: [SomeRawNode] -> [SomeRawNode]
alphaCanonMulti roots =
  evalState
    (mapM (\(SomeRawNode n) -> SomeRawNode <$> substNodeM emptyScope alphaSub n) roots)
    emptySubstCache
