module MirUnused where

partial :: Int -> Int
partial n = quot 888 n

main :: IO ()
main = do
  n <- readInt
  let ignored = partial n
  printInt (n + 1)
