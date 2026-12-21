module DivZero where

main :: IO ()
main = do
  n <- readInt
  printInt (10 `quot` n)
