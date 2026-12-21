module Data.DList
  ( DList
  , empty
  , singleton
  , cons
  , snoc
  , append
  , concat
  , fromList
  , toList
  , apply
  , replicate
  , map
  , foldr
  ) where

import FastPrelude hiding (concat, snoc, replicate, map, foldr)
import qualified FastPrelude as P

-- Difference lists with O(1) append (dlist-compatible API).
newtype DList a = DList ([a] -> [a])

apply :: DList a -> [a] -> [a]
apply (DList f) = f

empty :: DList a
empty = DList id

singleton :: a -> DList a
singleton x = DList (\xs -> x : xs)

cons :: a -> DList a -> DList a
cons x (DList f) = DList (\xs -> x : f xs)

snoc :: DList a -> a -> DList a
snoc (DList f) x = DList (\xs -> f (x : xs))

append :: DList a -> DList a -> DList a
append (DList f) (DList g) = DList (\xs -> f (g xs))

concat :: [DList a] -> DList a
concat = P.foldr append empty

fromList :: [a] -> DList a
fromList xs = DList (\ys -> xs ++ ys)

toList :: DList a -> [a]
toList (DList f) = f []

replicate :: Int -> a -> DList a
replicate n x = fromList (P.replicate n x)

map :: (a -> b) -> DList a -> DList b
map f dl = fromList (P.map f (toList dl))

foldr :: (a -> b -> b) -> b -> DList a -> b
foldr f z dl = P.foldr f z (toList dl)

instance Eq a => Eq (DList a) where
  a == b = toList a == toList b

instance Ord a => Ord (DList a) where
  compare a b = compare (toList a) (toList b)

instance Show a => Show (DList a) where
  showsPrec p dl = showParen (p > 10) (showString "fromList " . shows (toList dl))

instance Semigroup (DList a) where
  (<>) = append

instance Monoid (DList a) where
  mempty = empty

instance Functor DList where
  fmap = map

instance Applicative DList where
  pure = singleton
  fs <*> xs = concat (P.map (\f -> map f xs) (toList fs))

instance Monad DList where
  xs >>= f = DList (\ys -> P.foldr (\x acc -> apply (f x) acc) ys (toList xs))

instance Foldable DList where
  foldr = Data.DList.foldr
