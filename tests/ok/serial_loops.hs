module Main where

check :: [Int] -> Bool
check xs =
  let s = foldl (+) 0 xs
      lo = foldl min maxBound xs
      hi = foldl max minBound xs
      selected = filter (\x -> andI x 8 == 0) xs
  in sum xs == s && (null xs || (minimum xs == lo && maximum xs == hi)) &&
     selected == [x | x <- xs, andI x 8 == 0]

loop :: Int -> Int -> Int -> Int
loop n x y =
  let go i a =
        if i == n then a
        else let k = if i < x then y else x
             in go (i+1) (a + k + x*y)
  in go 0 0

guarded :: Int -> Int -> Int
guarded n d =
  let go 0 a = a
      go i a = go (i-1) (a + quot 100 d)
  in go n 0

main :: IO ()
main = withRegion 16777216 $ do
  let mixed = minBound : maxBound : [-30..100]
      f i = i*6364136223846793005+1442695040888963407
      xs = map f [0..512]
  print (check [] && check mixed &&
         all (\n -> check (primListSlice xs 1 n) && check (reverse (take n xs))) [1..257])
  printInt (loop 1000 37 5)
  printInt (guarded 0 0)
