module Data.Ord
  ( Ord(..)
  , Ordering(..)
  , comparing
  , Down(..)
  ) where

comparing :: Ord a => (b -> a) -> b -> b -> Ordering
comparing p x y = compare (p x) (p y)

newtype Down a = Down { getDown :: a } deriving (Eq, Show, Read)

instance Ord a => Ord (Down a) where
  compare (Down x) (Down y) = compare y x
