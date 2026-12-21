module Main where

single :: [Int] -> Int -> Int -> Int -> Int
single xs i end s =
  if i == end then s else single xs (i+1) end (s-primPackedAt xs i)

combined :: [Int] -> [Int] -> Int -> Int -> Int -> Int
combined xs ys i end s =
  if i == end then s else
    combined xs ys (i+1) end (s+xorI (primPackedAt xs i) (primPackedAt ys i))

weighted :: [Int] -> [Int] -> Int -> Int -> Int -> Int
weighted xs ys i end s =
  if i == end then s else
    weighted xs ys (i+1) end (s+(primPackedAt xs i*3+primPackedAt ys i))

serial :: [Int] -> Int -> Int -> Int -> Int
serial xs i end s =
  if i == end then s else serial xs (i+1) end (s*7+primPackedAt xs i)

main :: IO ()
main = withRegion 1048576 $ do
  let xs = [1..4137]
      ys = primListSlice xs 1 4136
  printInt (single xs 1 11 7)
  printInt (single xs 0 4137 0)
  printInt (combined xs xs 3 2056 12)
  printInt (weighted xs ys 2 23 3)
  printInt (weighted (reverse xs) ys 1 18 7)
  printInt (serial xs 0 4 0)
