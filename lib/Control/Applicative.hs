module Control.Applicative
  ( Applicative(..)
  , Alternative(..)
  , Const(..)
  , WrappedMonad(..)
  , ZipList(..)
  , (<$>)
  , (<$)
  , (<**>)
  , liftA
  , liftA3
  , optional
  ) where

infixl 4 <**>

(<**>) :: Applicative f => f a -> f (a -> b) -> f b
(<**>) = liftA2 (\a f -> f a)

liftA :: Applicative f => (a -> b) -> f a -> f b
liftA = fmap

liftA3 :: Applicative f => (a -> b -> c -> d) -> f a -> f b -> f c -> f d
liftA3 f a b c = liftA2 (\(x, y) z -> f x y z) (liftA2 (,) a b) c

optional :: Alternative f => f a -> f (Maybe a)
optional v = fmap Just v <|> pure Nothing

newtype Const a b = Const { getConst :: a } deriving (Eq, Ord, Show, Read, Bounded)

instance Semigroup a => Semigroup (Const a b) where
  Const x <> Const y = Const (x <> y)

instance Monoid a => Monoid (Const a b) where
  mempty = Const mempty

instance Functor (Const m) where
  fmap _ (Const v) = Const v

instance Monoid m => Applicative (Const m) where
  pure _ = Const mempty
  Const f <*> Const v = Const (mappend f v)

instance Foldable (Const m) where
  foldMap _ _ = mempty
  null _ = True
  length _ = 0
  toList _ = []

instance Traversable (Const m) where
  traverse _ (Const v) = pure (Const v)

newtype WrappedMonad m a = WrapMonad { unwrapMonad :: m a } deriving (Eq, Ord, Show, Read)

instance Monad m => Functor (WrappedMonad m) where
  fmap f (WrapMonad m) = WrapMonad (m >>= (\a -> return (f a)))

instance Monad m => Applicative (WrappedMonad m) where
  pure x = WrapMonad (return x)
  WrapMonad mf <*> WrapMonad ma = WrapMonad (mf >>= (\f -> ma >>= (\a -> return (f a))))

instance Monad m => Monad (WrappedMonad m) where
  WrapMonad m >>= k = WrapMonad (m >>= (\a -> unwrapMonad (k a)))

instance MonadPlus m => Alternative (WrappedMonad m) where
  empty = WrapMonad mzero
  WrapMonad a <|> WrapMonad b = WrapMonad (mplus a b)

newtype ZipList a = ZipList { getZipList :: [a] } deriving (Eq, Ord, Show, Read)

instance Functor ZipList where
  fmap f (ZipList xs) = ZipList (map f xs)

instance Foldable ZipList where
  foldMap f (ZipList xs) = foldMap f xs
  foldr f z (ZipList xs) = foldr f z xs
  toList (ZipList xs) = xs

instance Traversable ZipList where
  traverse f (ZipList xs) = fmap ZipList (traverse f xs)
