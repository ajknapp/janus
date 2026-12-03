{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Structured, scope-safe computed-goto dispatch command ('CmdComputedGoto'),
-- generic sum-type tag extraction ('HasTag'), and CPS combinators over
-- @'ContT' ('Tag' e a) m b@.
--
-- On CPU C targets ('Janus.Backend.C.Raw.JC'), emits GCC\/Clang computed-goto
-- jump tables (@static const void * const jt[] = { &&L_0, ... };@) with
-- decentralized per-block @goto *jt[next];@ dispatch (and folds compile-time
-- constant targets directly to @goto L_k;@ \/ @goto L_exit;@).
--
-- On CUDA device targets ('Janus.Backend.C.Raw.JCUDA'), where NVCC does not
-- support GNU computed goto, lowers automatically to a portable
-- @while ((uint64_t)next < N) { switch (next) { ... } }@ loop.
module Janus.Command.Goto
  ( -- * Core Computed-Goto Command
    CmdComputedGoto (..),
    computedGotoHalt,

    -- * Typed Runtime Label Tags & Generic Tag Extraction
    Tag (..),
    unsafeTag,
    haltTag,
    GotoResult (..),
    HasTag (..),
    GHasTag (..),
    toTag,
    toTagAs,

    -- * Continuation-Passing Dispatch & Branching (@ContT (Tag e a) m b@)
    computedGotoCont,
    computedGotoAuto,
    ifThenElseC,
    switchCaseC,
    retagCont,
    gotoNow,
  )
where

import Control.Monad.Cont (ContT (..))
import Control.Monad.Reader (asks)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int64, Int8)
import qualified Data.Kind as K
import Data.List (intercalate)
import Data.Loc (noLoc)
import Data.Maybe (isNothing)
import Data.Proxy (Proxy (..))
import Data.Traversable (for)
import qualified Data.Vector as V
import Data.Word (Word8)
import GHC.Generics (C1, D1, Generic (..), M1 (..), V1, (:+:) (..))
import Janus.Backend.C.Quote
  ( captureBlock,
    emitCBlockItems,
    freshCId,
    jcStms,
  )
import Janus.Backend.C.Raw
  ( JanusCBackend (..),
    JanusCMT,
    JanusCT (..),
    RVal (..),
    addHeader,
    jlitc,
    liftJanusCM,
    _jcfiBackend,
  )
import Janus.Command.Case (CmdCase, switchCase)
import Janus.Command.Cond (CmdCond, ifThenElseM)
import Janus.Command.Ref (CmdRef)
import Janus.Typed (JanusTyped)
import qualified Language.C.Syntax as C

-- | Canonical halt sentinel returned by a 'computedGoto' block to exit the
-- dispatch region. Any index outside @[0 .. length blocks - 1]@ also halts.
computedGotoHalt :: (Num (e Int64)) => e Int64
computedGotoHalt = -1
{-# INLINE computedGotoHalt #-}

-- | Typed runtime Janus tag representing a dense label or finite-set index of
-- type @a@ (backed by @e 'Int64'@).
newtype Tag e a = Tag {getTag :: e Int64}

-- | Construct a 'Tag' from a runtime @e 'Int64'@ index.
unsafeTag :: e Int64 -> Tag e a
unsafeTag = Tag
{-# INLINE unsafeTag #-}

-- | Halt sentinel typed as a 'Tag'.
haltTag :: (Num (e Int64)) => Tag e a
haltTag = Tag computedGotoHalt
{-# INLINE haltTag #-}

-- | Transition result pairing an explicit halting payload @h@ ('Halt') with a
-- next-state value @b@ ('Next'). Its 'HasTag' instance maps 'Halt' to @-1@
-- ('haltTag') and delegates 'Next' to @b@.
data GotoResult h b
  = Halt !h
  | Next !b
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable, Generic)

--------------------------------------------------------------------------------
-- Generic Constructor-Tag Extraction (`HasTag` / `GHasTag`)
--------------------------------------------------------------------------------

-- | Generic representation class extracting a canonical 0-based constructor
-- index from any sum type, ignoring constructor payloads.
class GHasTag (f :: K.Type -> K.Type) where
  gTagCount :: Proxy f -> Int
  gTagIndex :: f p -> Int

instance (GHasTag f) => GHasTag (D1 m f) where
  gTagCount _ = gTagCount (Proxy @f)
  {-# INLINE gTagCount #-}
  gTagIndex (M1 x) = gTagIndex x
  {-# INLINE gTagIndex #-}

instance GHasTag V1 where
  gTagCount _ = 0
  {-# INLINE gTagCount #-}
  gTagIndex = \case {}

instance GHasTag (C1 m f) where
  gTagCount _ = 1
  {-# INLINE gTagCount #-}
  gTagIndex _ = 0
  {-# INLINE gTagIndex #-}

instance (GHasTag f, GHasTag g) => GHasTag (f :+: g) where
  gTagCount _ = gTagCount (Proxy @f) + gTagCount (Proxy @g)
  {-# INLINE gTagCount #-}
  gTagIndex (L1 x) = gTagIndex x
  gTagIndex (R1 y) = gTagCount (Proxy @f) + gTagIndex y
  {-# INLINE gTagIndex #-}

-- | Typeclass converting a value of type @a@ to a dense 0-based jump-table
-- tag index (or @-1@ to halt, as in 'Maybe' and 'GotoResult').
--
-- Any 'Generic' sum type — including sum types carrying Janus payloads — gets
-- an automatic instance via the default methods.
class HasTag a where
  tagCount :: Proxy a -> Int
  default tagCount :: (Generic a, GHasTag (Rep a)) => Proxy a -> Int
  tagCount _ = gTagCount (Proxy @(Rep a))

  tagIndex :: a -> Int
  default tagIndex :: (Generic a, GHasTag (Rep a)) => a -> Int
  tagIndex = gTagIndex . from

instance HasTag ()

instance HasTag Bool

instance HasTag Word8 where
  tagCount _ = 256
  tagIndex = fromIntegral

instance HasTag Int8 where
  tagCount _ = 256
  tagIndex x = fromIntegral x - fromIntegral (minBound :: Int8)

-- | 'Nothing' halts (@-1@); @'Just' b@ extracts @'tagIndex' b@.
instance (HasTag b) => HasTag (Maybe b) where
  tagCount _ = tagCount (Proxy @b)
  tagIndex Nothing = -1
  tagIndex (Just b) = tagIndex b

-- | @'Halt' h@ halts (@-1@); @'Next' b@ extracts @'tagIndex' b@.
instance (HasTag b) => HasTag (GotoResult h b) where
  tagCount _ = tagCount (Proxy @b)
  tagIndex (Halt _) = -1
  tagIndex (Next b) = tagIndex b

-- | Convert a 'HasTag' value into its runtime @'Tag' e a@.
toTag :: (HasTag a, Num (e Int64)) => a -> Tag e a
toTag = Tag . fromIntegral . tagIndex
{-# INLINE toTag #-}

-- | Convert a 'HasTag' value into a @'Tag' e s@ for a target label space @s@.
toTagAs :: (HasTag a, Num (e Int64)) => a -> Tag e s
toTagAs = Tag . fromIntegral . tagIndex
{-# INLINE toTagAs #-}

-- | Structured multi-label computed-goto dispatch over dense labels
-- @[0 .. length blocks - 1]@.
class (Monad m) => CmdComputedGoto m e | m -> e, e -> m where
  -- | Enter at runtime index @initLabel@ and repeatedly execute the selected
  -- block, jumping to the label index returned by that block until an
  -- out-of-range index (e.g. 'computedGotoHalt') is returned.
  computedGoto :: e Int64 -> [m (e Int64)] -> m ()

--------------------------------------------------------------------------------
-- Continuation-Passing Dispatch & Branching (`ContT (Tag e a) m b`)
--------------------------------------------------------------------------------

-- | Run a computed-goto dispatch whose blocks live in @'ContT' ('Tag' e a) m b@.
-- The continuation @extract :: b -> m ('Tag' e a)@ runs at the end of every
-- branch to execute final effects and extract the next jump-table label.
computedGotoCont ::
  (CmdComputedGoto m e) =>
  Tag e a ->
  (b -> m (Tag e a)) ->
  [ContT (Tag e a) m b] ->
  m ()
computedGotoCont (Tag initLabel) extract blocks =
  computedGoto initLabel [getTag <$> runContT blk extract | blk <- blocks]
{-# INLINE computedGotoCont #-}

-- | Computed-goto dispatch with automatic generic tag extraction via 'HasTag'.
--
-- Works uniformly for plain 'Generic' sum types @b@ (where trailing
-- constructors @>= length blocks@ halt automatically), @Maybe b@ ('Nothing'
-- halts), and @'GotoResult' h b@ ('Halt' halts). The callback @onStep@ only
-- handles payload effects.
computedGotoAuto ::
  (HasTag b, CmdComputedGoto m e, Num (e Int64)) =>
  Tag e a ->
  (b -> m ()) ->
  [ContT (Tag e a) m b] ->
  m ()
computedGotoAuto initLabel onStep =
  computedGotoCont initLabel (\b -> onStep b >> pure (toTagAs b))
{-# INLINE computedGotoAuto #-}

-- | Runtime conditional inside @'ContT' ('Tag' e a) m b@ returning any Haskell
-- type @b@ (including sum types carrying Janus payloads), eliminated at
-- staging time by running the continuation in each branch.
ifThenElseC ::
  (CmdCond m e, CmdRef m e, JanusTyped e Int64) =>
  e Bool ->
  ContT (Tag e a) m b ->
  ContT (Tag e a) m b ->
  ContT (Tag e a) m b
ifThenElseC cond t f = ContT $ \k ->
  Tag <$> ifThenElseM cond (getTag <$> runContT t k) (getTag <$> runContT f k)
{-# INLINE ifThenElseC #-}

-- | Multi-way runtime integer switch inside @'ContT' ('Tag' e a) m b@ returning
-- any Haskell type @b@.
switchCaseC ::
  (CmdCase m e, CmdRef m e, JanusTyped e Int64) =>
  e Int64 ->
  [(Int, ContT (Tag e a) m b)] ->
  ContT (Tag e a) m b ->
  ContT (Tag e a) m b
switchCaseC scrut cases def = ContT $ \k ->
  Tag
    <$> switchCase
      scrut
      [(i, getTag <$> runContT act k) | (i, act) <- cases]
      (getTag <$> runContT def k)
{-# INLINE switchCaseC #-}

-- | Zero-cost retagging of the continuation's answer tag @a@ to @a'@.
retagCont :: (Functor m) => ContT (Tag e a) m b -> ContT (Tag e a') m b
retagCont (ContT f) = ContT (\k -> Tag . getTag <$> f (fmap (Tag . getTag) . k))
{-# INLINE retagCont #-}

-- | Immediately transfer control to @tag@ (or 'haltTag'), bypassing the
-- remainder of the current continuation.
gotoNow :: (Applicative m) => Tag e a -> ContT (Tag e a) m b
gotoNow tag = ContT (\_ -> pure tag)
{-# INLINE gotoNow #-}

--------------------------------------------------------------------------------
-- Base Instances (`IO`/`Identity` and `JanusCMT`/`JanusCT`)
--------------------------------------------------------------------------------

instance CmdComputedGoto IO Identity where
  computedGoto (Identity initIdx) blocks = go (fromIntegral initIdx)
    where
      !vec = V.fromList blocks
      !n = V.length vec
      go !idx
        | idx < 0 || idx >= n = pure ()
        | otherwise = do
            Identity nxt <- vec V.! idx
            go (fromIntegral nxt)

instance CmdComputedGoto (JanusCMT t) (JanusCT t) where
  computedGoto (JanusCT initM) blocks = do
    RVal initExp <- liftJanusCM initM
    case blocks of
      [] -> pure ()
      _ -> do
        addHeader "stdint.h"
        backend <- asks _jcfiBackend
        case backend of
          JC -> emitComputedGotoC initExp blocks
          JCUDA -> emitWhileSwitchC initExp blocks

--------------------------------------------------------------------------------
-- CPU C Codegen: GNU C Computed Goto (`&&label` + `goto *jt[next]`)
--------------------------------------------------------------------------------

emitComputedGotoC :: C.Exp -> [JanusCMT t (JanusCT t Int64)] -> JanusCMT t ()
emitComputedGotoC initExp blocks = do
  let n = length blocks
      nInt = toInteger n
  jtId <- freshCId "jt"
  nextId <- freshCId "goto_next"
  exitId <- freshCId "L_goto_exit"
  labelIds <- for [0 .. n - 1] $ \i -> freshCId ("L_goto_" <> show i)
  let jtName = cIdName jtId
      nextName = cIdName nextId
      labelVec = V.fromList labelIds
      labelNames = fmap cIdName labelIds
      jtDeclStr =
        "static const void * const "
          <> jtName
          <> "["
          <> show n
          <> "] = { "
          <> intercalate ", " (fmap ("&&" <>) labelNames)
          <> " };"
      nExp = C.Const (C.LongLongIntConst (show n <> "ULL") C.Unsigned nInt noLoc) noLoc
      nextVar = C.Var nextId noLoc
      u64Ty = C.Type (C.DeclSpec [] [] (C.Tnamed (C.Id "uint64_t" noLoc) [] noLoc) noLoc) (C.DeclRoot noLoc) noLoc
      dispatchNext =
        [ C.BlockStm $
            C.If
              (C.BinOp C.Ge (C.Cast u64Ty nextVar noLoc) nExp noLoc)
              (C.Goto exitId noLoc)
              Nothing
              noLoc,
          C.BlockStm $ C.EscStm ("goto *" <> jtName <> "[" <> nextName <> "];") noLoc
        ]
      emitTailJump nextExp =
        case extractConstInt nextExp of
          Just v
            | v >= 0 && v < nInt ->
                [C.BlockStm $ C.Goto (labelVec V.! fromInteger v) noLoc]
            | otherwise ->
                [C.BlockStm $ C.Goto exitId noLoc]
          Nothing ->
            [ C.BlockStm $ C.Exp (Just (C.Assign nextVar C.JustAssign nextExp noLoc)) noLoc
            ]
              <> dispatchNext

  capturedArms <- for (zip labelIds blocks) $ \(lblId, blk) -> do
    (RVal nextExp, bodyItems) <- captureBlock $ do
      JanusCT nextM <- blk
      liftJanusCM nextM
    pure (lblId, nextExp, bodyItems)

  let usesDynamicJump =
        isNothing (extractConstInt initExp)
          || any (\(_, ne, _) -> isNothing (extractConstInt ne)) capturedArms
      labeledStms =
        [ C.BlockStm $ C.Label lblId [] (C.Block (bodyItems <> emitTailJump nextExp) noLoc) noLoc
          | (lblId, nextExp, bodyItems) <- capturedArms
        ]
      jtHeader =
        if usesDynamicJump
          then
            [ C.BlockStm $ C.EscStm jtDeclStr noLoc,
              C.BlockDecl $
                C.InitGroup
                  (C.DeclSpec [] [] (C.Tnamed (C.Id "int64_t" noLoc) [] noLoc) noLoc)
                  []
                  [C.Init nextId (C.DeclRoot noLoc) Nothing (Just (C.ExpInitializer initExp noLoc)) [] noLoc]
                  noLoc
            ]
          else []
      entryJump =
        case extractConstInt initExp of
          Just v
            | v >= 0 && v < nInt ->
                [C.BlockStm $ C.Goto (labelVec V.! fromInteger v) noLoc]
            | otherwise ->
                [C.BlockStm $ C.Goto exitId noLoc]
          Nothing ->
            dispatchNext
      exitItem = C.BlockStm $ C.Label exitId [] (C.Exp Nothing noLoc) noLoc
      allItems = jtHeader <> entryJump <> labeledStms <> [exitItem]
  emitCBlockItems [] [C.BlockStm $ C.Block allItems noLoc]

--------------------------------------------------------------------------------
-- CUDA Device C Codegen: Portable `while` + `switch` Fallback
--------------------------------------------------------------------------------

emitWhileSwitchC :: C.Exp -> [JanusCMT t (JanusCT t Int64)] -> JanusCMT t ()
emitWhileSwitchC initExp blocks = do
  let n = length blocks
      nInt = toInteger n
  nextId <- freshCId "goto_next"
  let nextVar = C.Var nextId noLoc
      nExp = C.Const (C.LongLongIntConst (show n <> "ULL") C.Unsigned nInt noLoc) noLoc
  caseStms <- for (zip [0 :: Int ..] blocks) $ \(i, blk) -> do
    (RVal nextExp, bodyItems) <- captureBlock $ do
      JanusCT nextM <- blk
      liftJanusCM nextM
    lit <- liftJanusCM $ jlitc (fromIntegral i :: Int64)
    let assignStm = C.BlockStm $ C.Exp (Just (C.Assign nextVar C.JustAssign nextExp noLoc)) noLoc
        breakStm = C.BlockStm $ C.Break noLoc
    pure $ C.Case lit (C.Block (bodyItems <> [assignStm, breakStm]) noLoc) noLoc
  [jcStms|
    {
      int64_t $id:nextId = $exp:initExp;
      while ((uint64_t)$exp:nextVar < $exp:nExp) {
        switch ($exp:nextVar) {
          $stms:caseStms
          default: {
            $exp:nextVar = -1;
            break;
          }
        }
      }
    }
  |]

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

cIdName :: C.Id -> String
cIdName (C.Id s _) = s
cIdName _ = error "Janus.Command.Goto: unexpected non-Id identifier"

extractConstInt :: C.Exp -> Maybe Integer
extractConstInt = \case
  C.Const (C.IntConst _ _ v _) _ -> Just v
  C.Const (C.LongIntConst _ _ v _) _ -> Just v
  C.Const (C.LongLongIntConst _ _ v _) _ -> Just v
  C.UnOp C.Negate e _ -> negate <$> extractConstInt e
  C.Cast _ e _ -> extractConstInt e
  _ -> Nothing
