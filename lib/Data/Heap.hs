module Data.Heap
  ( MinHeap
  , MaxHeap
  , empty
  , singleton
  , null
  , size
  , insert
  , findMin
  , deleteMin
  , viewMin
  , union
  , fromList
  , toSortedList
  , heapSort
  , emptyMax
  , singletonMax
  , nullMax
  , sizeMax
  , insertMax
  , findMax
  , deleteMax
  , viewMax
  , unionMax
  , fromListMax
  , toDescList
  ) where

import FastPrelude hiding (null)

-- Pure persistent Leftist Min-Heap and Max-Heap priority queues.
-- O(1) findMin/findMax, O(log n) insert/deleteMin/union, zero malloc, zero GC.

data MinHeap a
  = MHEmpty
  | MHNode Int Int a (MinHeap a) (MinHeap a)
  -- MHNode rank size elem left right

rankMin :: MinHeap a -> Int
rankMin MHEmpty            = 0
rankMin (MHNode r _ _ _ _) = r

size :: MinHeap a -> Int
size MHEmpty            = 0
size (MHNode _ s _ _ _) = s

empty :: MinHeap a
empty = MHEmpty

null :: MinHeap a -> Bool
null MHEmpty = True
null _       = False

singleton :: a -> MinHeap a
singleton x = MHNode 1 1 x MHEmpty MHEmpty

mkMinNode :: a -> MinHeap a -> MinHeap a -> MinHeap a
mkMinNode x a b =
  let ra = rankMin a
      rb = rankMin b
      sz = 1 + size a + size b
  in if ra >= rb
     then MHNode (rb + 1) sz x a b
     else MHNode (ra + 1) sz x b a

union :: Ord a => MinHeap a -> MinHeap a -> MinHeap a
union MHEmpty h = h
union h MHEmpty = h
union h1@(MHNode _ _ x a1 b1) h2@(MHNode _ _ y a2 b2) =
  if x <= y
  then mkMinNode x a1 (union b1 h2)
  else mkMinNode y a2 (union h1 b2)

insert :: Ord a => a -> MinHeap a -> MinHeap a
insert x h = union (singleton x) h

findMin :: MinHeap a -> Maybe a
findMin MHEmpty            = Nothing
findMin (MHNode _ _ x _ _) = Just x

deleteMin :: Ord a => MinHeap a -> Maybe (MinHeap a)
deleteMin MHEmpty            = Nothing
deleteMin (MHNode _ _ _ l r) = Just (union l r)

viewMin :: Ord a => MinHeap a -> Maybe (a, MinHeap a)
viewMin MHEmpty            = Nothing
viewMin (MHNode _ _ x l r) = Just (x, union l r)

fromList :: Ord a => [a] -> MinHeap a
fromList xs = foldl (\h x -> insert x h) empty xs

toSortedList :: Ord a => MinHeap a -> [a]
toSortedList h0 = go h0 []
  where
    go h acc =
      case viewMin h of
        Nothing       -> reverse acc
        Just (x, h')  -> go h' (x : acc)

heapSort :: Ord a => [a] -> [a]
heapSort xs = toSortedList (fromList xs)

-- Max-Heap (leftist tree ordered descending)

data MaxHeap a
  = XHEmpty
  | XHNode Int Int a (MaxHeap a) (MaxHeap a)

rankMax :: MaxHeap a -> Int
rankMax XHEmpty            = 0
rankMax (XHNode r _ _ _ _) = r

sizeMax :: MaxHeap a -> Int
sizeMax XHEmpty            = 0
sizeMax (XHNode _ s _ _ _) = s

emptyMax :: MaxHeap a
emptyMax = XHEmpty

nullMax :: MaxHeap a -> Bool
nullMax XHEmpty = True
nullMax _       = False

singletonMax :: a -> MaxHeap a
singletonMax x = XHNode 1 1 x XHEmpty XHEmpty

mkMaxNode :: a -> MaxHeap a -> MaxHeap a -> MaxHeap a
mkMaxNode x a b =
  let ra = rankMax a
      rb = rankMax b
      sz = 1 + sizeMax a + sizeMax b
  in if ra >= rb
     then XHNode (rb + 1) sz x a b
     else XHNode (ra + 1) sz x b a

unionMax :: Ord a => MaxHeap a -> MaxHeap a -> MaxHeap a
unionMax XHEmpty h = h
unionMax h XHEmpty = h
unionMax h1@(XHNode _ _ x a1 b1) h2@(XHNode _ _ y a2 b2) =
  if x >= y
  then mkMaxNode x a1 (unionMax b1 h2)
  else mkMaxNode y a2 (unionMax h1 b2)

insertMax :: Ord a => a -> MaxHeap a -> MaxHeap a
insertMax x h = unionMax (singletonMax x) h

findMax :: MaxHeap a -> Maybe a
findMax XHEmpty            = Nothing
findMax (XHNode _ _ x _ _) = Just x

deleteMax :: Ord a => MaxHeap a -> Maybe (MaxHeap a)
deleteMax XHEmpty            = Nothing
deleteMax (XHNode _ _ _ l r) = Just (unionMax l r)

viewMax :: Ord a => MaxHeap a -> Maybe (a, MaxHeap a)
viewMax XHEmpty            = Nothing
viewMax (XHNode _ _ x l r) = Just (x, unionMax l r)

fromListMax :: Ord a => [a] -> MaxHeap a
fromListMax xs = foldl (\h x -> insertMax x h) emptyMax xs

toDescList :: Ord a => MaxHeap a -> [a]
toDescList h0 = go h0 []
  where
    go h acc =
      case viewMax h of
        Nothing      -> reverse acc
        Just (x, h') -> go h' (x : acc)
