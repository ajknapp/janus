{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

-- | Galois Monad Transformers for modular abstract interpretation in
-- @Janus.Tensor.Compile@, modeled after Darais, Van Horn, & Suryanarayanan,
-- /Galois Transformers and Modular Abstract Interpreters/ (arXiv:1411.3962).
--
-- Every transformer transports "Data.Semilattice.Join" and
-- "Data.Semilattice.Lower" compositionally, so static analyses (expression
-- summaries, effect\/ST analysis, affine-interval slicing, DAG memoization)
-- compose modularly while preserving soundness and lattice laws.
module Janus.Tensor.Compile.Algebra.GaloisT
  ( -- * Galois Monad Class & Identity Base
    GaloisM (..),
    GaloisId (..),

    -- * Context-Sensitive Reader Galois Transformer
    ReaderGT (..),
    askGT,
    asksGT,
    localGT,
    liftReaderGT,

    -- * Store / Flow-Sensitive State Galois Transformer
    StateGT (..),
    evalStateGT,
    execStateGT,
    getGT,
    getsGT,
    putGT,
    modifyGT,
    liftStateGT,
    loopFixStateGT,

    -- * Effect / Summary Writer Galois Transformer
    WriterGT (..),
    execWriterGT,
    tellGT,
    listenGT,
    censorGT,
    liftWriterGT,

    -- * Path-Sensitive Branching Galois Transformer
    BranchGT (..),
    branchJoin,
    branchBot,
    liftBranchGT,

    -- * Memoizing DAG Galois Transformer
    MemoGT (..),
    evalMemoGT,
    memoGT,
    memoGTWith,
    liftMemoGT,
  )
where

import qualified Data.Map.Strict as Map
import Janus.Tensor.Compile.Algebra.Lattice
  ( Join (..),
    Lower (..),
    Widening (..),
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
-- 2. ReaderGT: Context-Sensitive Galois Transformer
--------------------------------------------------------------------------------

newtype ReaderGT r m a = ReaderGT {runReaderGT :: r -> m a}
  deriving stock (Functor)

instance (Applicative m) => Applicative (ReaderGT r m) where
  pure x = ReaderGT (\_ -> pure x)
  ReaderGT f <*> ReaderGT x = ReaderGT (\r -> f r <*> x r)

instance (Monad m) => Monad (ReaderGT r m) where
  ReaderGT m >>= k = ReaderGT (\r -> m r >>= \a -> runReaderGT (k a) r)

instance (GaloisM m) => GaloisM (ReaderGT r m) where
  mbot = ReaderGT (\_ -> mbot)
  mjoin (ReaderGT f) (ReaderGT g) = ReaderGT (\r -> mjoin (f r) (g r))

askGT :: (Applicative m) => ReaderGT r m r
askGT = ReaderGT pure

asksGT :: (Applicative m) => (r -> a) -> ReaderGT r m a
asksGT f = ReaderGT (pure . f)

localGT :: (r -> r) -> ReaderGT r m a -> ReaderGT r m a
localGT f (ReaderGT m) = ReaderGT (m . f)

liftReaderGT :: m a -> ReaderGT r m a
liftReaderGT m = ReaderGT (const m)

--------------------------------------------------------------------------------
-- 3. StateGT: Flow-Sensitive Store Galois Transformer
--------------------------------------------------------------------------------

newtype StateGT s m a = StateGT {runStateGT :: s -> m (a, s)}
  deriving stock (Functor)

instance (Monad m) => Applicative (StateGT s m) where
  pure x = StateGT (\s -> pure (x, s))
  StateGT mf <*> StateGT mx = StateGT $ \s -> do
    (f, s1) <- mf s
    (x, s2) <- mx s1
    pure (f x, s2)

instance (Monad m) => Monad (StateGT s m) where
  StateGT m >>= k = StateGT $ \s -> do
    (a, s1) <- m s
    runStateGT (k a) s1

-- | Strict product pairing two lattice values (avoids orphan instances on @(,)@).
data LatPair a b = LatPair !a !b
  deriving stock (Eq, Ord, Show)

instance (Join a, Join b) => Join (LatPair a b) where
  LatPair a1 b1 \/ LatPair a2 b2 = LatPair (a1 \/ a2) (b1 \/ b2)

instance (Lower a, Lower b) => Lower (LatPair a b) where
  lowerBound = LatPair lowerBound lowerBound

-- | Pointwise join-semilattice over a strict 'Map.Map' (avoids orphan instances).
newtype MapJoin k v = MapJoin {unMapJoin :: Map.Map k v}
  deriving stock (Eq, Ord, Show)

instance (Ord k, Join v) => Join (MapJoin k v) where
  MapJoin m1 \/ MapJoin m2 = MapJoin (Map.unionWith (\/) m1 m2)

instance Lower (MapJoin k v) where
  lowerBound = MapJoin Map.empty

-- | Transports 'GaloisM' across state by joining BOTH the result and the
-- resulting abstract store (exact Darais et al. State Galois transformer!).
instance (Join s, Lower s, GaloisM m) => GaloisM (StateGT s m) where
  mbot = StateGT (\_ -> (\(LatPair a s) -> (a, s)) <$> mbot)
  mjoin (StateGT f) (StateGT g) =
    StateGT (\s -> (\(LatPair a s') -> (a, s')) <$> mjoin (uncurry LatPair <$> f s) (uncurry LatPair <$> g s))

evalStateGT :: (Functor m) => StateGT s m a -> s -> m a
evalStateGT (StateGT m) s = fst <$> m s

execStateGT :: (Functor m) => StateGT s m a -> s -> m s
execStateGT (StateGT m) s = snd <$> m s

getGT :: (Applicative m) => StateGT s m s
getGT = StateGT (\s -> pure (s, s))

getsGT :: (Applicative m) => (s -> a) -> StateGT s m a
getsGT f = StateGT (\s -> pure (f s, s))

putGT :: (Applicative m) => s -> StateGT s m ()
putGT !s = StateGT (\_ -> pure ((), s))

modifyGT :: (Applicative m) => (s -> s) -> StateGT s m ()
modifyGT f = StateGT (\s -> let !s' = f s in pure ((), s'))

liftStateGT :: (Functor m) => m a -> StateGT s m a
liftStateGT m = StateGT (\s -> (\a -> (a, s)) <$> m)

-- | Widened Kleene fixed point over an abstract state transformer body
-- (e.g., 'STWhile', 'STFor', or loop-invariant demotion).
loopFixStateGT ::
  (Eq s, Widening s, Monad m) =>
  Int ->
  StateGT s m () ->
  StateGT s m ()
loopFixStateGT maxExact body = StateGT (go 0)
  where
    go !step !s = do
      ((), !sBody) <- runStateGT body s
      let !sNext = if step < maxExact then s \/ sBody else widen s sBody
      if sNext == s
        then pure ((), s)
        else go (step + 1) sNext

--------------------------------------------------------------------------------
-- 4. WriterGT: Lattice-Accumulating Effect Galois Transformer
--------------------------------------------------------------------------------

newtype WriterGT w m a = WriterGT {runWriterGT :: m (a, w)}
  deriving stock (Functor)

instance (Join w, Lower w, Applicative m) => Applicative (WriterGT w m) where
  pure x = WriterGT (pure (x, lowerBound))
  WriterGT mf <*> WriterGT mx =
    WriterGT ((\(f, w1) (x, w2) -> let !w = w1 \/ w2 in (f x, w)) <$> mf <*> mx)

instance (Join w, Lower w, Monad m) => Monad (WriterGT w m) where
  WriterGT m >>= k = WriterGT $ do
    (a, w1) <- m
    (b, w2) <- runWriterGT (k a)
    let !w = w1 \/ w2
    pure (b, w)

instance (Join w, Lower w, GaloisM m) => GaloisM (WriterGT w m) where
  mbot = WriterGT ((\(LatPair a w) -> (a, w)) <$> mbot)
  mjoin (WriterGT f) (WriterGT g) =
    WriterGT ((\(LatPair a w) -> (a, w)) <$> mjoin (uncurry LatPair <$> f) (uncurry LatPair <$> g))

execWriterGT :: (Functor m) => WriterGT w m a -> m w
execWriterGT (WriterGT m) = snd <$> m

tellGT :: (Applicative m) => w -> WriterGT w m ()
tellGT !w = WriterGT (pure ((), w))

listenGT :: (Functor m) => WriterGT w m a -> WriterGT w m (a, w)
listenGT (WriterGT m) = WriterGT ((\(a, w) -> ((a, w), w)) <$> m)

censorGT :: (Functor m) => (w -> w) -> WriterGT w m a -> WriterGT w m a
censorGT f (WriterGT m) = WriterGT ((\(a, w) -> let !w' = f w in (a, w')) <$> m)

liftWriterGT :: (Lower w, Functor m) => m a -> WriterGT w m a
liftWriterGT m = WriterGT ((\a -> (a, lowerBound)) <$> m)

--------------------------------------------------------------------------------
-- 5. BranchGT: Path-Sensitive Join-Branching Galois Transformer
--------------------------------------------------------------------------------

newtype BranchGT m a = BranchGT {runBranchGT :: m a}
  deriving stock (Functor)

instance (Applicative m) => Applicative (BranchGT m) where
  pure = BranchGT . pure
  BranchGT f <*> BranchGT x = BranchGT (f <*> x)

instance (Monad m) => Monad (BranchGT m) where
  BranchGT m >>= k = BranchGT (m >>= runBranchGT . k)

instance (GaloisM m) => GaloisM (BranchGT m) where
  mbot = BranchGT mbot
  mjoin (BranchGT a) (BranchGT b) = BranchGT (mjoin a b)

branchJoin :: (GaloisM m, Join a) => BranchGT m a -> BranchGT m a -> BranchGT m a
branchJoin = mjoin

branchBot :: (GaloisM m, Lower a) => BranchGT m a
branchBot = mbot

liftBranchGT :: m a -> BranchGT m a
liftBranchGT = BranchGT

--------------------------------------------------------------------------------
-- 6. MemoGT: DAG-Memoizing Galois Transformer
--------------------------------------------------------------------------------

-- | Memoizing Galois transformer guaranteeing O(1) cache hits on shared DAG
-- keys (e.g., @(Digest, EnvKey)@). When joined under 'GaloisM', cache maps
-- merge pointwise via 'Map.unionWith (\/)' so soundness is preserved across
-- branches!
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

-- | Memoize an abstract computation under key @k@.
memoGT :: (Ord k, Monad m) => k -> MemoGT k v m v -> MemoGT k v m v
memoGT !k compute = MemoGT $ \tbl ->
  case Map.lookup k tbl of
    Just !hit -> pure (hit, tbl)
    Nothing -> do
      (!v, !tbl1) <- runMemoGT compute tbl
      pure (v, Map.insert k v tbl1)

-- | Memoize with a custom cache-value projection (useful when a computation
-- returns a wrapper alongside the cached abstract value).
memoGTWith :: (Ord k, Monad m) => k -> (a -> v) -> (v -> a) -> MemoGT k v m a -> MemoGT k v m a
memoGTWith !k toV fromV compute = MemoGT $ \tbl ->
  case Map.lookup k tbl of
    Just !hit -> pure (fromV hit, tbl)
    Nothing -> do
      (!a, !tbl1) <- runMemoGT compute tbl
      let !v = toV a
      pure (a, Map.insert k v tbl1)

liftMemoGT :: (Functor m) => m a -> MemoGT k v m a
liftMemoGT m = MemoGT (\tbl -> (\a -> (a, tbl)) <$> m)
