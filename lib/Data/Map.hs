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

-- A path holds the untouched child and the direction we descended.
-- Rebuild from the closest ancestor outwards, sharing all other subtrees.
data Path k v = Top | FromLeft k v (Map k v) (Path k v) | FromRight k v (Map k v) (Path k v)

rebuild :: Map k v -> Path k v -> Map k v
rebuild m Top = m
rebuild m (FromLeft k v r up) = rebuild (balance k v m r) up
rebuild m (FromRight k v l up) = rebuild (balance k v l m) up

insert :: Ord k => k -> v -> Map k v -> Map k v
insert = insertWith (\new _ -> new)

insertWith :: Ord k => (v -> v -> v) -> k -> v -> Map k v -> Map k v
insertWith f k v m =
  let go Tip path = rebuild (singleton k v) path
      go (Bin _ _ x a l r) path =
        case compare k x of
          LT -> go l (FromLeft x a r path)
          GT -> go r (FromRight x a l path)
          EQ -> rebuild (mkBin k (f v a) l r) path
  in go m Top

deleteMinView :: Map k v -> (k, v, Map k v)
deleteMinView m =
  let go Tip _ = panic "Data.Map.deleteMinView: empty"
      go (Bin _ _ k v Tip r) path = (k, v, rebuild r path)
      go (Bin _ _ k v l r) path = go l (FromLeft k v r path)
  in go m Top

glue :: Map k v -> Map k v -> Map k v
glue Tip r = r
glue l Tip = l
glue l r =
  let (mk, mv, r') = deleteMinView r
  in balance mk mv l r'

delete :: Ord k => k -> Map k v -> Map k v
delete = update (\_ -> Nothing)

adjust :: Ord k => (v -> v) -> k -> Map k v -> Map k v
adjust f = update (\x -> Just (f x))

update :: Ord k => (v -> Maybe v) -> k -> Map k v -> Map k v
update f k m =
  let go Tip _ = m
      go (Bin _ _ x a l r) path =
        case compare k x of
          LT -> go l (FromLeft x a r path)
          GT -> go r (FromRight x a l path)
          EQ -> case f a of
            Just b -> rebuild (mkBin x b l r) path
            Nothing -> rebuild (glue l r) path
  in go m Top

alter :: Ord k => (Maybe v -> Maybe v) -> k -> Map k v -> Map k v
alter f k m =
  case f (lookup k m) of
    Nothing -> delete k m
    Just v  -> insert k v m

fromList :: Ord k => [(k, v)] -> Map k v
fromList = foldl (\m (k, v) -> insert k v m) empty

fromListWith :: Ord k => (v -> v -> v) -> [(k, v)] -> Map k v
fromListWith f = foldl (\m (k, v) -> insertWith f k v m) empty

-- Traverse one spine at a time. The saved node supplies its other child.
foldTree :: Bool -> (a -> k -> v -> a) -> a -> Map k v -> a
foldTree ascending f z m =
  let go tree stack acc =
        case tree of
          Tip -> case stack of
            [] -> acc
            (k,v,next):rest -> go next rest (f acc k v)
          Bin _ _ k v l r ->
            if ascending then go l ((k,v,r):stack) acc
            else go r ((k,v,l):stack) acc
  in go m [] z

foldrWithKey :: (k -> v -> a -> a) -> a -> Map k v -> a
foldrWithKey f = foldTree False (\acc k v -> f k v acc)

foldlWithKey :: (a -> k -> v -> a) -> a -> Map k v -> a
foldlWithKey = foldTree True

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
map f = mapWithKey (\_ v -> f v)

data MapJob k a b = Descend (Map k a) | Build Int Int k b

mapWithKey :: (k -> a -> b) -> Map k a -> Map k b
mapWithKey f m =
  let go [] done = case done of
        [result] -> result
        _ -> panic "Data.Map.mapWithKey: invalid result"
      go (job:jobs) done = case job of
        Descend node -> case node of
          Tip -> go jobs (Tip:done)
          Bin h s k v l r -> go (Descend l:Descend r:Build h s k (f k v):jobs) done
        Build h s k v -> case done of
          r:l:rest -> go jobs (Bin h s k v l r:rest)
          _ -> panic "Data.Map.mapWithKey: missing children"
  in go [Descend m] []

filterWithKey :: Ord k => (k -> v -> Bool) -> Map k v -> Map k v
filterWithKey p m =
  foldlWithKey (\acc k v -> if p k v then insert k v acc else acc) empty m

filter :: Ord k => (v -> Bool) -> Map k v -> Map k v
filter p = filterWithKey (\_ v -> p v)

-- Unlike balance after one deletion, linking trees from a split can
-- encounter an arbitrary height difference. Descend the taller spine first.
link :: k -> v -> Map k v -> Map k v -> Map k v
link k v left right =
  let go l r path =
        if height l > height r + 1 then
          case l of
            Bin _ _ x a ll lr -> go lr r (FromRight x a ll path)
            Tip -> rebuild (mkBin k v l r) path
        else if height r > height l + 1 then
          case r of
            Bin _ _ x a rl rr -> go l rl (FromLeft x a rr path)
            Tip -> rebuild (mkBin k v l r) path
        else rebuild (mkBin k v l r) path
  in go left right Top

linkTrees :: Map k v -> Map k v -> Map k v
linkTrees Tip r = r
linkTrees l Tip = l
linkTrees l r =
  let (k, v, rest) = deleteMinView r
  in link k v l rest

splitEntry :: Ord k => k -> Map k a -> (Map k a, Maybe (k, a), Map k a)
splitEntry k m =
  let finish l mid r Top = (l,mid,r)
      finish l mid r (FromLeft x v b up) = finish l mid (link x v r b) up
      finish l mid r (FromRight x v a up) = finish (link x v a l) mid r up
      go Tip path = finish Tip Nothing Tip path
      go (Bin _ _ x v l r) path =
        case compare k x of
          EQ -> finish l (Just (x,v)) r path
          LT -> go l (FromLeft x v r path)
          GT -> go r (FromRight x v l path)
  in go m Top

-- Each split schedules its left traversal, the combining callback and
-- the right traversal in that order. Join sees the right result on top.
data Merge k a b c
  = Visit (Map k a) (Map k b)
  | Combine k a (Maybe (k,b)) (Map k a) (Map k b)
  | Join (Maybe (k,c))

mergeTrees :: Ord k => (Map k a -> Map k c) -> (Map k b -> Map k c)
           -> (k -> a -> Maybe (k,b) -> Maybe (k,c)) -> Map k a -> Map k b -> Map k c
mergeTrees left right both x y =
  let go [] done = case done of
        [result] -> result
        _ -> panic "Data.Map.mergeTrees: invalid result"
      go (job:jobs) done = case job of
        Visit tree other -> case tree of
          Tip -> go jobs (right other:done)
          Bin _ _ k v l r ->
            if null other then go jobs (left tree:done)
            else let (a,mid,b) = splitEntry k other
                 in go (Visit l a:Combine k v mid r b:jobs) done
        Combine k v mid r b -> go (Visit r b:Join (both k v mid):jobs) done
        Join entry -> case done of
          r:l:rest ->
            let tree = case entry of
                  Just (k,v) -> link k v l r
                  Nothing -> linkTrees l r
            in go jobs (tree:rest)
          _ -> panic "Data.Map.mergeTrees: missing children"
  in go [Visit x y] []

-- Preserve left keys for union and the insertWith convention for unionWith.
unionBy :: Ord k => Bool -> (v -> v -> v) -> Map k v -> Map k v -> Map k v
unionBy replace f =
  let choose k v Nothing = Just (k,v)
      choose k v (Just (k2,v2)) = Just (if replace then k2 else k,f v v2)
  in mergeTrees id id choose

union :: Ord k => Map k v -> Map k v -> Map k v
union = unionBy False (\x _ -> x)

unionWith :: Ord k => (v -> v -> v) -> Map k v -> Map k v -> Map k v
unionWith = unionBy True

unions :: Ord k => [Map k v] -> Map k v
unions = foldl union empty

intersectionWith :: Ord k => (a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWith f =
  let choose _ _ Nothing = Nothing
      choose k v (Just (_,w)) = Just (k,f v w)
  in mergeTrees (\_ -> Tip) (\_ -> Tip) choose

intersection :: Ord k => Map k a -> Map k b -> Map k a
intersection = intersectionWith (\a _ -> a)

difference :: Ord k => Map k a -> Map k b -> Map k a
difference x y =
  let result = mergeTrees (\_ -> Tip) id (\_ _ _ -> Nothing) y x
  in if size result == size x then x else result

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
