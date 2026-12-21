module Main where
data Gate (b :: Bool) where
  Open :: Gate True
  Closed :: Gate False
wrong :: foreach (b :: Bool) -> Gate b
wrong True = Open

main :: IO ()
main = return ()
