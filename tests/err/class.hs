module ClassErr where

class MyEq a where
  myEq :: a -> a -> Bool

main :: IO ()
main = printInt (if myEq True False then 1 else 0)
