module Data.Set
  ( Set
  , empty
  , singleton
  , null
  , size
  , member
  , notMember
  , insert
  , delete
  , union
  , unions
  , intersection
  , difference
  , isSubsetOf
  , fromList
  , toList
  , toAscList
  , toDescList
  , map
  , filter
  , partition
  ) where

import FastPrelude hiding (null, map, filter)
import qualified Data.Map as M

newtype Set a = Set (M.Map a ())

empty :: Set a
empty = Set M.empty

singleton :: a -> Set a
singleton x = Set (M.singleton x ())

null :: Set a -> Bool
null (Set m) = M.null m

size :: Set a -> Int
size (Set m) = M.size m

member :: Ord a => a -> Set a -> Bool
member x (Set m) = M.member x m

notMember :: Ord a => a -> Set a -> Bool
notMember x s = not (member x s)

insert :: Ord a => a -> Set a -> Set a
insert x (Set m) = Set (M.insert x () m)

delete :: Ord a => a -> Set a -> Set a
delete x (Set m) = Set (M.delete x m)

union :: Ord a => Set a -> Set a -> Set a
union (Set a) (Set b) = Set (M.union a b)

unions :: Ord a => [Set a] -> Set a
unions = foldl union empty

intersection :: Ord a => Set a -> Set a -> Set a
intersection (Set a) (Set b) = Set (M.intersection a b)

difference :: Ord a => Set a -> Set a -> Set a
difference (Set a) (Set b) = Set (M.difference a b)

isSubsetOf :: Ord a => Set a -> Set a -> Bool
isSubsetOf a b = all (\x -> member x b) (toList a)

fromList :: Ord a => [a] -> Set a
fromList = foldl (\s x -> insert x s) empty

toAscList :: Set a -> [a]
toAscList (Set m) = M.keys m

toDescList :: Set a -> [a]
toDescList (Set m) = M.foldlWithKey (\acc k _ -> k : acc) [] m

toList :: Set a -> [a]
toList = toAscList

map :: Ord b => (a -> b) -> Set a -> Set b
map f (Set m) = M.foldlWithKey (\acc k _ -> insert (f k) acc) empty m

filter :: Ord a => (a -> Bool) -> Set a -> Set a
filter p (Set m) = Set (M.filterWithKey (\k _ -> p k) m)

partition :: Ord a => (a -> Bool) -> Set a -> (Set a, Set a)
partition p s = (filter p s, filter (not . p) s)

instance Eq a => Eq (Set a) where
  Set a == Set b = a == b

instance Ord a => Ord (Set a) where
  compare (Set a) (Set b) = compare a b

instance Show a => Show (Set a) where
  showsPrec p s = showParen (p > 10) (showString "fromList " . shows (toAscList s))

instance Foldable Set where
  foldr f z (Set m) = M.foldrWithKey (\k _ acc -> f k acc) z m
  foldl f z (Set m) = M.foldlWithKey (\acc k _ -> f acc k) z m

instance Ord a => Semigroup (Set a) where
  (<>) = union

instance Ord a => Monoid (Set a) where
  mempty = empty
