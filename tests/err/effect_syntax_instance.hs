module Main where

type Greeting = Effect [Console] ()
class Distinct a where
  value :: a -> Int
instance Distinct Greeting where
  value _ = 1

main :: IO ()
main = return ()
