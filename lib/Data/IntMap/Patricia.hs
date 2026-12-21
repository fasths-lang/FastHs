-- Persistent big-endian Patricia tree. Flipping the sign bit orders the
-- unsigned paths by the original signed key, including minBound.
module Data.IntMap.Patricia
  ( IntMap, empty, singleton, null, size, member, notMember, lookup, findWithDefault
  , insert, insertWith, delete, adjust, update, union, unionWith, intersection
  , difference, fromList, fromListWith, toList, keys, elems, map, mapWithKey
  , filter, filterWithKey, foldrWithKey, foldlWithKey
  ) where

import FastPrelude hiding (null, lookup, map, filter)

-- Bin stores the shared high bits, first differing bit and subtree size.
data IntMap a = Nil | Leaf Int a | Bin Int Int Int (IntMap a) (IntMap a)

empty :: IntMap a
empty = Nil

singleton :: Int -> a -> IntMap a
singleton = Leaf

null :: IntMap a -> Bool
null Nil = True
null _ = False

size :: IntMap a -> Int
size Nil = 0
size (Leaf _ _) = 1
size (Bin _ _ n _ _) = n

path :: Int -> Int
path key = xorI key (shlI 1 63)

prefix :: Int -> Int -> Int
prefix k bit = andI k (0 - shlI bit 1)

branch :: Int -> Int -> IntMap a -> IntMap a -> IntMap a
branch _ _ Nil r = r
branch _ _ l Nil = l
branch p bit l r = Bin p bit (size l + size r) l r

joinTrees :: Int -> IntMap a -> Int -> IntMap a -> IntMap a
joinTrees x a y b =
  let bit = shlI 1 (63 - primLeadingZeros (xorI x y))
      p = prefix x bit
  in if andI x bit == 0 then branch p bit a b else branch p bit b a

lookup :: Int -> IntMap a -> Maybe a
lookup key m =
  let k = path key
      go Nil = Nothing
      go (Leaf x v) = if x == key then Just v else Nothing
      go (Bin p bit _ l r) =
        if prefix k bit /= p then Nothing
        else if andI k bit == 0 then go l else go r
  in go m

member :: Int -> IntMap a -> Bool
member k m = case lookup k m of { Just _ -> True; Nothing -> False }

notMember :: Int -> IntMap a -> Bool
notMember k m = not (member k m)

findWithDefault :: a -> Int -> IntMap a -> a
findWithDefault d k m = case lookup k m of { Just v -> v; Nothing -> d }

insertWith :: (a -> a -> a) -> Int -> a -> IntMap a -> IntMap a
insertWith f key v m =
  let k = path key
      go Nil = Leaf key v
      go old@(Leaf x y) =
        if x == key then Leaf key (f v y)
        else joinTrees k (Leaf key v) (path x) old
      go old@(Bin p bit _ l r) =
        if prefix k bit /= p then joinTrees k (Leaf key v) p old
        else if andI k bit == 0 then branch p bit (go l) r
        else branch p bit l (go r)
  in go m

insert :: Int -> a -> IntMap a -> IntMap a
insert = insertWith (\new _ -> new)

update :: (a -> Maybe a) -> Int -> IntMap a -> IntMap a
update f key m =
  let k = path key
      go Nil = Nil
      go old@(Leaf x y) =
        if x /= key then old
        else case f y of { Nothing -> Nil; Just v -> Leaf x v }
      go old@(Bin p bit _ l r) =
        if prefix k bit /= p then old
        else if andI k bit == 0 then branch p bit (go l) r
        else branch p bit l (go r)
  in go m

delete :: Int -> IntMap a -> IntMap a
delete = update (\_ -> Nothing)

adjust :: (a -> a) -> Int -> IntMap a -> IntMap a
adjust f = update (\v -> Just (f v))

foldlWithKey :: (b -> Int -> a -> b) -> b -> IntMap a -> b
foldlWithKey _ z Nil = z
foldlWithKey f z (Leaf k v) = f z k v
foldlWithKey f z (Bin _ _ _ l r) = foldlWithKey f (foldlWithKey f z l) r

foldrWithKey :: (Int -> a -> b -> b) -> b -> IntMap a -> b
foldrWithKey _ z Nil = z
foldrWithKey f z (Leaf k v) = f k v z
foldrWithKey f z (Bin _ _ _ l r) = foldrWithKey f (foldrWithKey f z r) l

fromListWith :: (a -> a -> a) -> [(Int, a)] -> IntMap a
fromListWith f = foldl (\m (k, v) -> insertWith f k v m) Nil

fromList :: [(Int, a)] -> IntMap a
fromList = fromListWith (\v _ -> v)

toList :: IntMap a -> [(Int, a)]
toList = foldrWithKey (\k v xs -> (k, v) : xs) []

keys :: IntMap a -> [Int]
keys = foldrWithKey (\k _ xs -> k : xs) []

elems :: IntMap a -> [a]
elems = foldrWithKey (\_ v xs -> v : xs) []

mapWithKey :: (Int -> a -> b) -> IntMap a -> IntMap b
mapWithKey _ Nil = Nil
mapWithKey f (Leaf k v) = Leaf k (f k v)
mapWithKey f (Bin p b n l r) = Bin p b n (mapWithKey f l) (mapWithKey f r)

map :: (a -> b) -> IntMap a -> IntMap b
map f = mapWithKey (\_ v -> f v)

filterWithKey :: (Int -> a -> Bool) -> IntMap a -> IntMap a
filterWithKey _ Nil = Nil
filterWithKey f leaf@(Leaf k v) = if f k v then leaf else Nil
filterWithKey f (Bin p b _ l r) = branch p b (filterWithKey f l) (filterWithKey f r)

filter :: (a -> Bool) -> IntMap a -> IntMap a
filter f = filterWithKey (\_ v -> f v)

unionWith :: (a -> a -> a) -> IntMap a -> IntMap a -> IntMap a
unionWith f = foldlWithKey (\m k v -> insertWith (flip f) k v m)

union :: IntMap a -> IntMap a -> IntMap a
union = unionWith (\x _ -> x)

intersection :: IntMap a -> IntMap b -> IntMap a
intersection a b = filterWithKey (\k _ -> member k b) a

difference :: IntMap a -> IntMap b -> IntMap a
difference a b = filterWithKey (\k _ -> notMember k b) a

instance Eq a => Eq (IntMap a) where
  a == b = size a == size b && toList a == toList b

instance Ord a => Ord (IntMap a) where
  compare a b = compare (toList a) (toList b)

instance Show a => Show (IntMap a) where
  showsPrec p m = showParen (p > 10) (showString "fromList " . shows (toList m))

instance Functor IntMap where
  fmap = map

instance Foldable IntMap where
  foldr f = foldrWithKey (\_ x acc -> f x acc)
  foldl f = foldlWithKey (\acc _ x -> f acc x)

instance Semigroup (IntMap a) where
  (<>) = union

instance Monoid (IntMap a) where
  mempty = empty
