module Data.Array
  ( module Data.Ix
  , Array
  , array
  , listArray
  , accumArray
  , (!)
  , bounds
  , indices
  , elems
  , assocs
  , (//)
  , accum
  , ixmap
  ) where

import FastPrelude
import Data.Ix

infixl 9 !
infixl 9 //

-- Region-allocated immutable array backed by a contiguous packed array for O(1) indexing.
-- Slots use Maybe e to faithfully represent H2010 undefined array entries under strict evaluation.
data Array i e = Array (i, i) (Slots e)

-- The first sparse update of a large array builds a directory of borrowed
-- 128-slot views. Each update batch gets a fresh directory. A True entry
-- denotes a private copy in THIS batch only and is reset when cloned.
data Slots e = Flat [Maybe e] | Pages [(Bool, [Maybe e])]

readSlot :: Slots e -> Int -> Maybe e
readSlot (Flat xs) k = primPackedAt xs k
readSlot (Pages pages) k =
  let (_, page) = primPackedAt pages (ashrI k 7)
  in primPackedAt page (andI k 127)


initSlots :: Int -> Maybe e -> [Maybe e]
initSlots n val =
  if n <= 0 then []
  else
    let arr = primListAlloc n
        go i a = if i >= n then a else go (i + 1) (primListPoke a i val)
    in go 0 arr

cloneSlots :: Int -> [Maybe e] -> [Maybe e]
cloneSlots n src =
  if n <= 0 then []
  else
    let arr = primListAlloc n
        go i a = if i >= n then a else go (i + 1) (primListPoke a i (primPackedAt src i))
    in go 0 arr

array :: Ix i => (i, i) -> [(i, e)] -> Array i e
array b ivs =
  let n = rangeSize b
      arr0 = initSlots n Nothing
      go [] a = a
      go ((i, v):rs) a =
        let k = index b i
        in go rs (primListPoke a k (Just v))
  in Array b (Flat (go ivs arr0))

listArray :: Ix i => (i, i) -> [e] -> Array i e
listArray b xs =
  let n = rangeSize b
      arr0 = initSlots n Nothing
      go _ [] a = a
      go k (v:vs) a =
        if k >= n then a
        else go (k + 1) vs (primListPoke a k (Just v))
  in Array b (Flat (go 0 xs arr0))

accumArray :: Ix i => (e -> a -> e) -> e -> (i, i) -> [(i, a)] -> Array i e
accumArray f z b ivs =
  let n = rangeSize b
      arr0 = initSlots n (Just z)
      go [] a = a
      go ((i, v):rs) a =
        let k = index b i
            cur = case primPackedAt a k of
                    Just e  -> e
                    Nothing -> z
        in go rs (primListPoke a k (Just (f cur v)))
  in Array b (Flat (go ivs arr0))

(!) :: Ix i => Array i e -> i -> e
(!) (Array b xs) i =
  let k = index b i
  in case readSlot xs k of
       Just v  -> v
       Nothing -> error "Data.Array.!: undefined array element"

bounds :: Array i e -> (i, i)
bounds (Array b _) = b

indices :: Ix i => Array i e -> [i]
indices (Array b _) = range b

elems :: Ix i => Array i e -> [e]
elems arr@(Array b _) = map (arr !) (range b)

assocs :: Ix i => Array i e -> [(i, e)]
assocs arr@(Array b _) = map (\i -> (i, arr ! i)) (range b)

preparePages :: Int -> Slots e -> [(Bool, [Maybe e])]
preparePages n slots =
  let count = 1 + ashrI (n - 1) 7
      go i buf =
        if i == count then buf
        else let off = shlI i 7
                 view = case slots of
                          Flat src -> primListSlice src off (min 128 (n - off))
                          Pages ps -> snd (primPackedAt ps i)
             in go (i + 1) (primListPoke buf i (False, view))
  in go 0 (primListAlloc count)

updateSlots :: Ix i => (Maybe e -> a -> e) -> Array i e -> [(i, a)] -> Array i e
updateSlots _ arr [] = arr
updateSlots f (Array b slots) ivs =
  let n = rangeSize b
      put buf k v = primListPoke buf k (Just (f (primPackedAt buf k) v))
      flat [] buf = buf
      flat ((i, v):rest) buf = flat rest (put buf (index b i) v)
      paged [] ps = ps
      paged ((i, v):rest) ps =
        let k = index b i
            page = ashrI k 7
            (owned, view) = primPackedAt ps page
            buf = if owned then view else cloneSlots (abs (primListSpan view)) view
            next = put buf (andI k 127) v
        in paged rest (primListPoke ps page (True, next))
  in case slots of
       Flat xs | n < 512 || abs (primListSpan ivs) >= quot n 4 ->
         Array b (Flat (flat ivs (cloneSlots n xs)))
       _ -> Array b (Pages (paged ivs (preparePages n slots)))

(//) :: Ix i => Array i e -> [(i, e)] -> Array i e
(//) = updateSlots (\_ v -> v)

accum :: Ix i => (e -> a -> e) -> Array i e -> [(i, a)] -> Array i e
accum f =
  let apply Nothing _ = error "Data.Array.accum: undefined array element"
      apply (Just x) y = f x y
  in updateSlots apply

ixmap :: (Ix i, Ix j) => (i, i) -> (i -> j) -> Array j e -> Array i e
ixmap b f arr = array b (map (\i -> (i, arr ! f i)) (range b))

instance Ix i => Functor (Array i) where
  fmap f (Array b xs) =
    let n = rangeSize b
        arr0 = primListAlloc n
        go k a =
          if k >= n then a
          else go (k + 1) (primListPoke a k (fmap f (readSlot xs k)))
    in Array b (Flat (if n <= 0 then [] else go 0 arr0))

instance Ix i => Foldable (Array i) where
  foldr f z arr = foldr f z (elems arr)
  foldl f z arr = foldl f z (elems arr)

instance Ix i => Traversable (Array i) where
  traverse f arr@(Array b _) = fmap (listArray b) (traverse f (elems arr))

instance (Ix i, Eq e) => Eq (Array i e) where
  a == b = bounds a == bounds b && elems a == elems b

instance (Ix i, Ord e) => Ord (Array i e) where
  compare a b = compare (assocs a) (assocs b)

instance (Ix i, Show i, Show e) => Show (Array i e) where
  showsPrec p a =
    showParen (p > 10)
      (showString "array " . showsPrec 11 (bounds a) . showChar ' ' . showsPrec 11 (assocs a))

instance (Ix i, Read i, Read e) => Read (Array i e) where
  readsPrec p =
    readParen (p > 10) (\r ->
      let step1 (_, s1) =
            concatMap (\(b, s2) -> map (\(as, s3) -> (array b as, s3)) (readsPrec 11 s2))
              (readsPrec 11 s1)
      in concatMap step1 (readConTok "array" r))
