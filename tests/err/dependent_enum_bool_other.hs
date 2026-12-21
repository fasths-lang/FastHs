module Main where
data Gate (b :: Bool) where
  Open :: Gate True
  Closed :: Gate False
wrong :: foreach (b :: Bool) -> Bool -> Gate b
wrong b other = if other then Open else Closed

main :: IO ()
main = return ()
