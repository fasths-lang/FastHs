module Data.Map
  ( Map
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
  , alter
  , union
  , unionWith
  , unions
  , intersection
  , intersectionWith
  , difference
  , fromList
  , fromListWith
  , toList
  , toAscList
  , toDescList
  , keys
  , elems
  , map
  , mapWithKey
  , filter
  , filterWithKey
  , foldrWithKey
  , foldlWithKey
  ) where

import FastPrelude hiding (null, lookup, map, filter, elem)

-- Persistent size-balanced AVL binary search tree (containers-compatible API).
data Map k v
  = Tip
  | Bin Int Int k v (Map k v) (Map k v)

height :: Map k v -> Int
height Tip               = 0
height (Bin h _ _ _ _ _) = h

size :: Map k v -> Int
size Tip               = 0
size (Bin _ s _ _ _ _) = s

null :: Map k v -> Bool
null Tip = True
null _   = False

empty :: Map k v
empty = Tip

singleton :: k -> v -> Map k v
singleton k v = Bin 1 1 k v Tip Tip

mkBin :: k -> v -> Map k v -> Map k v -> Map k v
mkBin k v l r =
  let hl = height l
      hr = height r
      h  = (if hl >= hr then hl else hr) + 1
  in Bin h (size l + size r + 1) k v l r

rotL :: k -> v -> Map k v -> Map k v -> Map k v
rotL k v l (Bin _ _ rk rv rl rr) = mkBin rk rv (mkBin k v l rl) rr
rotL k v l r                     = mkBin k v l r

rotR :: k -> v -> Map k v -> Map k v -> Map k v
rotR k v (Bin _ _ lk lv ll lr) r = mkBin lk lv ll (mkBin k v lr r)
rotR k v l r                     = mkBin k v l r

balance :: k -> v -> Map k v -> Map k v -> Map k v
balance k v l r =
  let hl = height l
      hr = height r
  in if hl > hr + 1 then
       case l of
         Bin _ _ lk lv ll lr ->
           if height lr > height ll then rotR k v (rotL lk lv ll lr) r
           else rotR k v l r
         Tip -> mkBin k v l r
     else if hr > hl + 1 then
       case r of
         Bin _ _ rk rv rl rr ->
           if height rl > height rr then rotL k v l (rotR rk rv rl rr)
           else rotL k v l r
         Tip -> mkBin k v l r
     else mkBin k v l r

lookup :: Ord k => k -> Map k v -> Maybe v
lookup _ Tip = Nothing
lookup k (Bin _ _ kx x l r) =
  case compare k kx of
    LT -> lookup k l
    GT -> lookup k r
    EQ -> Just x

member :: Ord k => k -> Map k v -> Bool
member k m = case lookup k m of { Just _ -> True; Nothing -> False }

notMember :: Ord k => k -> Map k v -> Bool
notMember k m = not (member k m)

findWithDefault :: Ord k => v -> k -> Map k v -> v
findWithDefault def k m = case lookup k m of { Just v -> v; Nothing -> def }

insert :: Ord k => k -> v -> Map k v -> Map k v
insert k v Tip = singleton k v
insert k v (Bin _ _ kx x l r) =
  case compare k kx of
    LT -> balance kx x (insert k v l) r
    GT -> balance kx x l (insert k v r)
    EQ -> mkBin k v l r

insertWith :: Ord k => (v -> v -> v) -> k -> v -> Map k v -> Map k v
insertWith _ k v Tip = singleton k v
insertWith f k v (Bin _ _ kx x l r) =
  case compare k kx of
    LT -> balance kx x (insertWith f k v l) r
    GT -> balance kx x l (insertWith f k v r)
    EQ -> mkBin k (f v x) l r

deleteMinView :: Map k v -> (k, v, Map k v)
deleteMinView Tip = panic "Data.Map.deleteMinView: empty"
deleteMinView (Bin _ _ k v Tip r) = (k, v, r)
deleteMinView (Bin _ _ k v l r) =
  let (mk, mv, l') = deleteMinView l
  in (mk, mv, balance k v l' r)

glue :: Map k v -> Map k v -> Map k v
glue Tip r = r
glue l Tip = l
glue l r =
  let (mk, mv, r') = deleteMinView r
  in balance mk mv l r'

delete :: Ord k => k -> Map k v -> Map k v
delete _ Tip = Tip
delete k (Bin _ _ kx x l r) =
  case compare k kx of
    LT -> balance kx x (delete k l) r
    GT -> balance kx x l (delete k r)
    EQ -> glue l r

adjust :: Ord k => (v -> v) -> k -> Map k v -> Map k v
adjust _ _ Tip = Tip
adjust f k (Bin h s kx x l r) =
  case compare k kx of
    LT -> Bin h s kx x (adjust f k l) r
    GT -> Bin h s kx x l (adjust f k r)
    EQ -> Bin h s kx (f x) l r

update :: Ord k => (v -> Maybe v) -> k -> Map k v -> Map k v
update _ _ Tip = Tip
update f k (Bin _ _ kx x l r) =
  case compare k kx of
    LT -> balance kx x (update f k l) r
    GT -> balance kx x l (update f k r)
    EQ -> case f x of
            Just v' -> mkBin kx v' l r
            Nothing -> glue l r

alter :: Ord k => (Maybe v -> Maybe v) -> k -> Map k v -> Map k v
alter f k m =
  case f (lookup k m) of
    Nothing -> delete k m
    Just v  -> insert k v m

fromList :: Ord k => [(k, v)] -> Map k v
fromList = foldl (\m (k, v) -> insert k v m) empty

fromListWith :: Ord k => (v -> v -> v) -> [(k, v)] -> Map k v
fromListWith f = foldl (\m (k, v) -> insertWith f k v m) empty

foldrWithKey :: (k -> v -> a -> a) -> a -> Map k v -> a
foldrWithKey _ z Tip = z
foldrWithKey f z (Bin _ _ k v l r) =
  foldrWithKey f (f k v (foldrWithKey f z r)) l

foldlWithKey :: (a -> k -> v -> a) -> a -> Map k v -> a
foldlWithKey _ z Tip = z
foldlWithKey f z (Bin _ _ k v l r) =
  foldlWithKey f (f (foldlWithKey f z l) k v) r

toAscList :: Map k v -> [(k, v)]
toAscList = foldrWithKey (\k v acc -> (k, v) : acc) []

toDescList :: Map k v -> [(k, v)]
toDescList = foldlWithKey (\acc k v -> (k, v) : acc) []

toList :: Map k v -> [(k, v)]
toList = toAscList

keys :: Map k v -> [k]
keys = foldrWithKey (\k _ acc -> k : acc) []

elems :: Map k v -> [v]
elems = foldrWithKey (\_ v acc -> v : acc) []

map :: (a -> b) -> Map k a -> Map k b
map _ Tip = Tip
map f (Bin h s k v l r) = Bin h s k (f v) (map f l) (map f r)

mapWithKey :: (k -> a -> b) -> Map k a -> Map k b
mapWithKey _ Tip = Tip
mapWithKey f (Bin h s k v l r) = Bin h s k (f k v) (mapWithKey f l) (mapWithKey f r)

filterWithKey :: Ord k => (k -> v -> Bool) -> Map k v -> Map k v
filterWithKey p m =
  foldlWithKey (\acc k v -> if p k v then insert k v acc else acc) empty m

filter :: Ord k => (v -> Bool) -> Map k v -> Map k v
filter p = filterWithKey (\_ v -> p v)

-- Unlike balance after one deletion, linking trees from a split can
-- encounter an arbitrary height difference. Descend the taller spine first.
link :: k -> v -> Map k v -> Map k v -> Map k v
link k v l r =
  if height l > height r + 1 then
    case l of
      Bin _ _ x a ll lr -> balance x a ll (link k v lr r)
      Tip -> mkBin k v l r
  else if height r > height l + 1 then
    case r of
      Bin _ _ x a rl rr -> balance x a (link k v l rl) rr
      Tip -> mkBin k v l r
  else mkBin k v l r

linkTrees :: Map k v -> Map k v -> Map k v
linkTrees Tip r = r
linkTrees l Tip = l
linkTrees l r =
  let (k, v, rest) = deleteMinView r
  in link k v l rest

splitEntry :: Ord k => k -> Map k a -> (Map k a, Maybe (k, a), Map k a)
splitEntry _ Tip = (Tip, Nothing, Tip)
splitEntry k (Bin _ _ x v l r) =
  case compare k x of
    EQ -> (l, Just (x, v), r)
    LT -> let (a, mid, b) = splitEntry k l in (a, mid, link x v b r)
    GT -> let (a, mid, b) = splitEntry k r in (link x v l a, mid, b)

-- Traverse intersections in ascending order. Preserve left keys for
-- union, and the previous insertWith convention for unionWith.
unionBy :: Ord k => Bool -> (v -> v -> v) -> Map k v -> Map k v -> Map k v
unionBy _ _ Tip r = r
unionBy _ _ l Tip = l
unionBy replace f (Bin _ _ k v l r) other =
  let (a, mid, b) = splitEntry k other
      left = unionBy replace f l a
      (key, value) = case mid of
                       Just (k2, v2) -> (if replace then k2 else k, f v v2)
                       Nothing -> (k, v)
      right = unionBy replace f r b
  in link key value left right

union :: Ord k => Map k v -> Map k v -> Map k v
union = unionBy False (\x _ -> x)

unionWith :: Ord k => (v -> v -> v) -> Map k v -> Map k v -> Map k v
unionWith = unionBy True

unions :: Ord k => [Map k v] -> Map k v
unions = foldl union empty

intersectionWith :: Ord k => (a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWith _ Tip _ = Tip
intersectionWith _ _ Tip = Tip
intersectionWith f (Bin _ _ k v l r) other =
  let (a, mid, b) = splitEntry k other
      left = intersectionWith f l a
  in case mid of
       Just (_, v2) -> link k (f v v2) left (intersectionWith f r b)
       Nothing -> linkTrees left (intersectionWith f r b)

intersection :: Ord k => Map k a -> Map k b -> Map k a
intersection = intersectionWith (\a _ -> a)

difference :: Ord k => Map k a -> Map k b -> Map k a
difference Tip _ = Tip
difference l Tip = l
difference m (Bin _ _ k _ l r) =
  let (a, _, b) = splitEntry k m
      left = difference a l
      right = difference b r
  in if size left + size right == size m then m else linkTrees left right

instance (Eq k, Eq v) => Eq (Map k v) where
  m1 == m2 = size m1 == size m2 && toAscList m1 == toAscList m2

instance (Ord k, Ord v) => Ord (Map k v) where
  compare m1 m2 = compare (toAscList m1) (toAscList m2)

instance (Show k, Show v) => Show (Map k v) where
  showsPrec p m = showParen (p > 10) (showString "fromList " . shows (toAscList m))

instance Functor (Map k) where
  fmap = map

instance Foldable (Map k) where
  foldr f = foldrWithKey (\_ v acc -> f v acc)
  foldl f = foldlWithKey (\acc _ v -> f acc v)

instance Ord k => Semigroup (Map k v) where
  (<>) = union

instance Ord k => Monoid (Map k v) where
  mempty = empty
