-- A fixed-length packed view. Indexing and slicing keep the list runtime's
-- checked forward/reversed representation. Linked inputs are packed once.
module Data.Vector
  ( Vector, generate, replicate, fromList, toList, length, (!), slice, map, foldl ) where

import FastPrelude hiding (replicate, length, map, foldl)
import qualified FastPrelude as P

infixl 9 !

newtype Vector a = Vector [a]

generate :: Int -> (Int -> a) -> Vector a
generate n f =
  if n < 0 then error "Data.Vector.generate: negative length"
  else if n == 0 then Vector []
  else let go i xs = if i == n then Vector xs else go (i + 1) (primListPoke xs i (f i))
       in go 0 (primListAlloc n)

replicate :: Int -> a -> Vector a
replicate n x = generate n (\_ -> x)

fromList :: [a] -> Vector a
fromList xs =
  if null xs || primListSpan xs /= 0 then Vector xs
  else let go [] _ buf = Vector buf
           go (y:ys) i buf = go ys (i + 1) (primListPoke buf i y)
       in go xs 0 (primListAlloc (P.length xs))

toList :: Vector a -> [a]
toList (Vector xs) = xs

length :: Vector a -> Int
length (Vector xs) = abs (primListSpan xs)

(!) :: Vector a -> Int -> a
(!) (Vector xs) i = primPackedAt xs i

slice :: Int -> Int -> Vector a -> Vector a
slice i n v@(Vector xs) =
  let size = length v
  in if i < 0 || n < 0 || i > size || n > size - i
     then error "Data.Vector.slice: out of bounds"
     else Vector (primListSlice xs i n)

map :: (a -> b) -> Vector a -> Vector b
map f v = generate (length v) (\i -> f (v ! i))

foldl :: (b -> a -> b) -> b -> Vector a -> b
foldl f z v =
  let n = length v
      go i acc = if i == n then acc else go (i + 1) (f acc (v ! i))
  in go 0 z
