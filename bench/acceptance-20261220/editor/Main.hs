module Main where
spin :: Int -> Int -> Int
spin n acc = if n <= 0 then acc else spin (n - 1) (acc + n)
main :: IO ()
main = do
  n <- readInt
  printInt (spin n 0)
