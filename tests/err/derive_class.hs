class Score a where
  score :: a -> Int
data Flag = Flag deriving Score
main = printInt 0
