module Data.Proxy
  ( Proxy(..)
  ) where

data Proxy t = Proxy deriving (Eq, Ord, Show, Read, Enum, Bounded)

instance Semigroup (Proxy s) where
  _ <> _ = Proxy

instance Monoid (Proxy s) where
  mempty = Proxy

instance Functor Proxy where
  fmap _ Proxy = Proxy

instance Applicative Proxy where
  pure _ = Proxy
  _ <*> _ = Proxy

instance Monad Proxy where
  _ >>= _ = Proxy
