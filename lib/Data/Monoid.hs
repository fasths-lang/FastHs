module Data.Monoid
  ( Monoid(..)
  , (<>)
  , Dual(..)
  , Endo(..)
  , All(..)
  , Any(..)
  , Sum(..)
  , Product(..)
  , First(..)
  , Last(..)
  , Alt(..)
  , Ap(..)
  ) where
import Data.Semigroup (Dual(..), Endo(..), All(..), Any(..), Sum(..), Product(..))

newtype First a = First { getFirst :: Maybe a } deriving (Eq, Ord, Show, Read)
instance Semigroup (First a) where
  First Nothing <> b = b
  a             <> _ = a
instance Monoid (First a) where
  mempty = First Nothing

newtype Last a = Last { getLast :: Maybe a } deriving (Eq, Ord, Show, Read)
instance Semigroup (Last a) where
  a <> Last Nothing = a
  _ <> b            = b
instance Monoid (Last a) where
  mempty = Last Nothing

newtype Alt f a = Alt { getAlt :: f a } deriving (Eq, Ord, Show, Read)
instance Alternative f => Semigroup (Alt f a) where
  Alt a <> Alt b = Alt (a <|> b)
instance Alternative f => Monoid (Alt f a) where
  mempty = Alt empty
instance Functor f => Functor (Alt f) where
  fmap f (Alt x) = Alt (fmap f x)
instance Applicative f => Applicative (Alt f) where
  pure x = Alt (pure x)
  Alt f <*> Alt x = Alt (f <*> x)
instance Alternative f => Alternative (Alt f) where
  empty = Alt empty
  Alt a <|> Alt b = Alt (a <|> b)
instance Monad f => Monad (Alt f) where
  Alt m >>= k = Alt (m >>= (\a -> getAlt (k a)))
instance MonadPlus f => MonadPlus (Alt f) where
  mzero = Alt mzero
  mplus (Alt a) (Alt b) = Alt (mplus a b)

newtype Ap f a = Ap { getAp :: f a } deriving (Eq, Ord, Show, Read)
instance (Applicative f, Semigroup a) => Semigroup (Ap f a) where
  Ap a <> Ap b = Ap (liftA2 (<>) a b)
instance (Applicative f, Monoid a) => Monoid (Ap f a) where
  mempty = Ap (pure mempty)
instance Functor f => Functor (Ap f) where
  fmap f (Ap x) = Ap (fmap f x)
instance Applicative f => Applicative (Ap f) where
  pure x = Ap (pure x)
  Ap f <*> Ap x = Ap (f <*> x)
instance Alternative f => Alternative (Ap f) where
  empty = Ap empty
  Ap a <|> Ap b = Ap (a <|> b)
instance Monad f => Monad (Ap f) where
  Ap m >>= k = Ap (m >>= (\a -> getAp (k a)))
