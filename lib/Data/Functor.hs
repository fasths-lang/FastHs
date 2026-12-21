module Data.Functor
  ( Functor(..)
  , (<$>)
  , ($>)
  , (<&>)
  , void
  ) where

infixl 4 $>
infixl 1 <&>

($>) :: Functor f => f a -> b -> f b
($>) = flip (<$)

(<&>) :: Functor f => f a -> (a -> b) -> f b
(<&>) = flip fmap
