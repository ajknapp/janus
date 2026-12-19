{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

-- | Galois Monad Transformers for modular abstract interpretation in
-- @Janus.Tensor.Compile@, modeled after Darais, Van Horn, & Suryanarayanan,
-- /Galois Transformers and Modular Abstract Interpreters/ (arXiv:1411.3962).
--
-- Provides the base 'GaloisM' class, 'GaloisId', and the DAG-memoizing
-- transformer 'MemoGT' (used by "Janus.Tensor.Compile.DagWalk" and persistent
-- analysis caches in "Janus.Tensor.Compile.CSE").
module Janus.Tensor.Compile.Algebra.GaloisT
  ( -- * Galois Monad Class & Identity Base
    GaloisM (..),
    GaloisId (..),

    -- * Memoizing DAG Galois Transformer
    MemoGT (..),
    evalMemoGT,
    runMemoGTWith,
    memoGT,
    memoGTWith,
    liftMemoGT,
  )
where

import Control.Monad.Trans.Class (MonadTrans (..))
import qualified Data.Map.Strict as Map
import Janus.Tensor.Compile.Algebra.Lattice
  ( Join (..),
    LatPair (..),
    Lower (..),
    MapJoin (..),
  )

--------------------------------------------------------------------------------
-- 1. GaloisM Class & Base Identity Monad
--------------------------------------------------------------------------------

-- | A monad that transports join-semilattice structure pointwise over its
-- result domain, enabling modular construction of sound abstract interpreters.
class (Monad m) => GaloisM m where
  mbot :: (Lower a) => m a
  mjoin :: (Join a) => m a -> m a -> m a

-- | Identity base monad for Galois transformer stacks.
newtype GaloisId a = GaloisId {runGaloisId :: a}
  deriving stock (Eq, Ord, Show, Functor)

instance Applicative GaloisId where
  pure = GaloisId
  GaloisId f <*> GaloisId x = GaloisId (f x)

instance Monad GaloisId where
  GaloisId x >>= k = k x

instance GaloisM GaloisId where
  mbot = GaloisId lowerBound
  mjoin (GaloisId a) (GaloisId b) = GaloisId (a \/ b)

--------------------------------------------------------------------------------
-- 2. MemoGT: DAG-Memoizing Galois Transformer
--------------------------------------------------------------------------------

-- | Memoizing Galois transformer guaranteeing O(1) cache hits on shared DAG
-- keys (e.g., @(MemoTag, Digest, envKey)@).
--
-- Soundness precondition for 'mjoin': the memoization key @k@ must uniquely
-- determine the abstract value (i.e., include any context/environment key on
-- which the result depends), so merging branch caches via 'Map.unionWith (\/)'
-- never aliases distinct path-sensitive values.
newtype MemoGT k v m a = MemoGT {runMemoGT :: Map.Map k v -> m (a, Map.Map k v)}
  deriving stock (Functor)

instance (Monad m) => Applicative (MemoGT k v m) where
  pure x = MemoGT (\tbl -> pure (x, tbl))
  MemoGT mf <*> MemoGT mx = MemoGT $ \tbl -> do
    (f, tbl1) <- mf tbl
    (x, tbl2) <- mx tbl1
    pure (f x, tbl2)

instance (Monad m) => Monad (MemoGT k v m) where
  MemoGT m >>= k = MemoGT $ \tbl -> do
    (a, tbl1) <- m tbl
    runMemoGT (k a) tbl1

instance MonadTrans (MemoGT k v) where
  lift m = MemoGT (\tbl -> (\a -> (a, tbl)) <$> m)

instance (Ord k, Join v, GaloisM m) => GaloisM (MemoGT k v m) where
  mbot = MemoGT (\_ -> (\(LatPair a (MapJoin t)) -> (a, t)) <$> mbot)
  mjoin (MemoGT f) (MemoGT g) =
    MemoGT
      ( \tbl ->
          (\(LatPair a (MapJoin t)) -> (a, t))
            <$> mjoin ((\(a, t) -> LatPair a (MapJoin t)) <$> f tbl) ((\(a, t) -> LatPair a (MapJoin t)) <$> g tbl)
      )

evalMemoGT :: (Functor m) => MemoGT k v m a -> m a
evalMemoGT (MemoGT m) = fst <$> m Map.empty
{-# INLINE evalMemoGT #-}

-- | Run a 'MemoGT' computation starting from an existing cache, returning the
-- result together with the updated cache (for cross-call persistent caches).
runMemoGTWith :: Map.Map k v -> MemoGT k v m a -> m (a, Map.Map k v)
runMemoGTWith tbl (MemoGT m) = m tbl
{-# INLINE runMemoGTWith #-}

-- | Memoize an abstract computation under key @k@.
memoGT :: (Ord k, Monad m) => k -> MemoGT k v m v -> MemoGT k v m v
memoGT !k compute = MemoGT $ \tbl ->
  case Map.lookup k tbl of
    Just !hit -> pure (hit, tbl)
    Nothing -> do
      (!v, !tbl1) <- runMemoGT compute tbl
      pure (v, Map.insert k v tbl1)

-- | Memoize with a custom cache-value projection.
memoGTWith :: (Ord k, Monad m) => k -> (a -> v) -> (v -> a) -> MemoGT k v m a -> MemoGT k v m a
memoGTWith !k toV fromV compute = MemoGT $ \tbl ->
  case Map.lookup k tbl of
    Just !hit -> pure (fromV hit, tbl)
    Nothing -> do
      (!a, !tbl1) <- runMemoGT compute tbl
      let !v = toV a
      pure (a, Map.insert k v tbl1)

liftMemoGT :: (Monad m) => m a -> MemoGT k v m a
liftMemoGT = lift
{-# INLINE liftMemoGT #-}
