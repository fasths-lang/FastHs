module Data.Void
  ( Void
  , absurd
  , vacuous
  ) where

data Void

instance Eq Void where
  x == _ = absurd x

instance Ord Void where
  compare x _ = absurd x

instance Show Void where
  show = absurd

absurd :: Void -> a
absurd x = case x of {}

vacuous :: Functor f => f Void -> f a
vacuous = fmap absurd
