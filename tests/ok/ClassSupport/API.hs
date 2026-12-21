module ClassSupport.API where

class Score a where
  score :: a -> Int
  sameScore :: a -> a -> Bool
  sameScore x y = score x == score y
  unusedMethod :: a -> Str
  unusedMethod _ = "unused default method"

class Score a => Seed a where
  seed :: a
