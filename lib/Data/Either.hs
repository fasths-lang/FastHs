module Data.Either
  ( Either(..)
  , either
  , lefts
  , rights
  , isLeft
  , isRight
  , fromLeft
  , fromRight
  , partitionEithers
  ) where

lefts :: [Either a b] -> [a]
lefts xs =
  let go []             acc = reverse acc
      go (Left a  : rs) acc = go rs (a : acc)
      go (Right _ : rs) acc = go rs acc
  in go xs []

rights :: [Either a b] -> [b]
rights xs =
  let go []             acc = reverse acc
      go (Left _  : rs) acc = go rs acc
      go (Right b : rs) acc = go rs (b : acc)
  in go xs []

isLeft :: Either a b -> Bool
isLeft (Left _)  = True
isLeft (Right _) = False

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight (Left _)  = False

fromLeft :: a -> Either a b -> a
fromLeft _ (Left a)  = a
fromLeft d (Right _) = d

fromRight :: b -> Either a b -> b
fromRight _ (Right b) = b
fromRight d (Left _)  = d

partitionEithers :: [Either a b] -> ([a], [b])
partitionEithers xs =
  let go []             ls rs = (reverse ls, reverse rs)
      go (Left a  : es) ls rs = go es (a : ls) rs
      go (Right b : es) ls rs = go es ls (b : rs)
  in go xs [] []
