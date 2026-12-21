module Data.Function
  ( id
  , const
  , (.)
  , flip
  , ($)
  , (&)
  , on
  , fix
  ) where

infixl 1 &
infixl 0 `on`

(&) :: a -> (a -> b) -> b
x & f = f x

on :: (b -> b -> c) -> (a -> b) -> a -> a -> c
on b u x y = b (u x) (u y)

fix :: (a -> a) -> a
fix _ = panic "Data.Function.fix: strict dialect does not support value recursion"
