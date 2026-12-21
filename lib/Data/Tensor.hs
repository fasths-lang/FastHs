-- Row-major N-dimensional packed arrays. Shapes are nonnegative and
-- their product must fit an Int. The empty shape denotes a scalar.
module Data.Tensor
  ( Tensor, shape, values, fromList, generate, at, reshape, permute
  , slice, reduce, zipWithBroadcast ) where
import FastPrelude
import Data.List (sort)
import qualified Data.Vector as V

data Tensor a = Tensor [Int] (V.Vector a)

shape :: Tensor a -> [Int]
shape (Tensor dims _) = dims
values :: Tensor a -> [a]
values (Tensor _ a) = V.toList a

size :: [Int] -> Maybe Int
size ds =
  let go n [] = Just n
      go n (d:rest) = if d < 0 || (d > 0 && n > quot maxBound d) then Nothing
                      else go (n*d) rest
  in go 1 ds

fromList :: [Int] -> [a] -> Maybe (Tensor a)
fromList ds xs =
  if size ds == Just (length xs) then Just (Tensor ds (V.fromList xs)) else Nothing

indices :: [Int] -> Int -> [Int]
indices dims i =
  let go [] _ out = out
      go (d:ds) k acc = go ds (quot k d) (rem k d:acc)
  in go (reverse dims) i []

generate :: [Int] -> ([Int] -> a) -> Maybe (Tensor a)
generate ds f =
  case size ds of
    Nothing -> Nothing
    Just n -> Just (Tensor ds (V.generate n (\i -> f (indices ds i))))

at :: Tensor a -> [Int] -> Maybe a
at (Tensor ds a) is =
  let go [] [] i = Just (a V.! i)
      go (d:rest) (j:js) i = if j < 0 || j >= d then Nothing else go rest js (i*d+j)
      go _ _ _ = Nothing
  in go ds is 0

get :: Tensor a -> [Int] -> a
get a ix = case at a ix of
             Nothing -> panic "internal tensor index"
             Just x -> x

reshape :: [Int] -> Tensor a -> Maybe (Tensor a)
reshape ds (Tensor _ a) =
  if size ds == Just (V.length a) then Just (Tensor ds a) else Nothing

permute :: [Int] -> Tensor a -> Maybe (Tensor a)
permute p a =
  let ds = shape a
      axes = [0..length ds-1]
  in if sort p /= axes then Nothing
     else let inv = map snd (sort (zip p axes))
          in generate (map (ds !!) p) (\ix -> get a (map (ix !!) inv))

slice :: [Int] -> [Int] -> Tensor a -> Maybe (Tensor a)
slice start dims a =
  let ds = shape a
      ok s d n = s >= 0 && d >= 0 && s <= n-d
  in if length ds /= length start || length ds /= length dims || not (and (zipWith3 ok start dims ds))
     then Nothing else generate dims (\ix -> get a (zipWith (+) ix start))

reduce :: (b -> a -> b) -> b -> Int -> Tensor a -> Maybe (Tensor b)
reduce f zero axis a =
  let ds = shape a
      cut xs = take axis xs ++ drop (axis+1) xs
      collect xs =
        let left = take axis xs
            right = drop axis xs
            go i acc = if i == ds !! axis then acc
                       else go (i+1) (f acc (get a (left ++ (i:right))))
        in go 0 zero
  in if axis < 0 || axis >= length ds then Nothing else generate (cut ds) collect

-- Align from the last axis. Extents must coincide or include a singleton.
zipWithBroadcast :: (a -> b -> c) -> Tensor a -> Tensor b -> Maybe (Tensor c)
zipWithBroadcast f a b =
  let n = max (length (shape a)) (length (shape b))
      extend ds = replicate (n-length ds) 1 ++ ds
      join x y = if x == 1 then y else if x == y || y == 1 then x else -1
      ds = zipWith join (extend (shape a)) (extend (shape b))
      index t is =
        let dims = shape t
        in get t (zipWith (\d i -> if d == 1 then 0 else i) dims (drop (n-length dims) is))
  in generate ds (\is -> f (index a is) (index b is))
