module Data.IntMap
  ( IntMap
  , empty
  , singleton
  , null
  , size
  , member
  , notMember
  , lookup
  , findWithDefault
  , insert
  , insertWith
  , delete
  , adjust
  , update
  , union
  , unionWith
  , intersection
  , difference
  , fromList
  , fromListWith
  , toList
  , keys
  , elems
  , map
  , mapWithKey
  , filter
  , filterWithKey
  , foldrWithKey
  , foldlWithKey
  ) where

import FastPrelude hiding (null, lookup, map, filter)
import qualified Data.Map as M

newtype IntMap a = IntMap (M.Map Int a)

empty :: IntMap a
empty = IntMap M.empty

singleton :: Int -> a -> IntMap a
singleton k v = IntMap (M.singleton k v)

null :: IntMap a -> Bool
null (IntMap m) = M.null m

size :: IntMap a -> Int
size (IntMap m) = M.size m

member :: Int -> IntMap a -> Bool
member k (IntMap m) = M.member k m

notMember :: Int -> IntMap a -> Bool
notMember k (IntMap m) = M.notMember k m

lookup :: Int -> IntMap a -> Maybe a
lookup k (IntMap m) = M.lookup k m

findWithDefault :: a -> Int -> IntMap a -> a
findWithDefault d k (IntMap m) = M.findWithDefault d k m

insert :: Int -> a -> IntMap a -> IntMap a
insert k v (IntMap m) = IntMap (M.insert k v m)

insertWith :: (a -> a -> a) -> Int -> a -> IntMap a -> IntMap a
insertWith f k v (IntMap m) = IntMap (M.insertWith f k v m)

delete :: Int -> IntMap a -> IntMap a
delete k (IntMap m) = IntMap (M.delete k m)

adjust :: (a -> a) -> Int -> IntMap a -> IntMap a
adjust f k (IntMap m) = IntMap (M.adjust f k m)

update :: (a -> Maybe a) -> Int -> IntMap a -> IntMap a
update f k (IntMap m) = IntMap (M.update f k m)

union :: IntMap a -> IntMap a -> IntMap a
union (IntMap a) (IntMap b) = IntMap (M.union a b)

unionWith :: (a -> a -> a) -> IntMap a -> IntMap a -> IntMap a
unionWith f (IntMap a) (IntMap b) = IntMap (M.unionWith f a b)

intersection :: IntMap a -> IntMap b -> IntMap a
intersection (IntMap a) (IntMap b) = IntMap (M.intersection a b)

difference :: IntMap a -> IntMap b -> IntMap a
difference (IntMap a) (IntMap b) = IntMap (M.difference a b)

fromList :: [(Int, a)] -> IntMap a
fromList xs = IntMap (M.fromList xs)

fromListWith :: (a -> a -> a) -> [(Int, a)] -> IntMap a
fromListWith f xs = IntMap (M.fromListWith f xs)

toList :: IntMap a -> [(Int, a)]
toList (IntMap m) = M.toAscList m

keys :: IntMap a -> [Int]
keys (IntMap m) = M.keys m

elems :: IntMap a -> [a]
elems (IntMap m) = M.elems m

map :: (a -> b) -> IntMap a -> IntMap b
map f (IntMap m) = IntMap (M.map f m)

mapWithKey :: (Int -> a -> b) -> IntMap a -> IntMap b
mapWithKey f (IntMap m) = IntMap (M.mapWithKey f m)

filter :: (a -> Bool) -> IntMap a -> IntMap a
filter p (IntMap m) = IntMap (M.filter p m)

filterWithKey :: (Int -> a -> Bool) -> IntMap a -> IntMap a
filterWithKey p (IntMap m) = IntMap (M.filterWithKey p m)

foldrWithKey :: (Int -> a -> b -> b) -> b -> IntMap a -> b
foldrWithKey f z (IntMap m) = M.foldrWithKey f z m

foldlWithKey :: (b -> Int -> a -> b) -> b -> IntMap a -> b
foldlWithKey f z (IntMap m) = M.foldlWithKey f z m

instance Eq a => Eq (IntMap a) where
  IntMap a == IntMap b = a == b

instance Ord a => Ord (IntMap a) where
  compare (IntMap a) (IntMap b) = compare a b

instance Show a => Show (IntMap a) where
  showsPrec p m = showParen (p > 10) (showString "fromList " . shows (toList m))

instance Functor IntMap where
  fmap = map

instance Foldable IntMap where
  foldr f z (IntMap m) = foldr f z m
  foldl f z (IntMap m) = foldl f z m

instance Semigroup (IntMap a) where
  (<>) = union

instance Monoid (IntMap a) where
  mempty = empty
