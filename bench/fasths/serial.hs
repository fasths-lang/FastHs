module Main where

summary :: [Int] -> (Int, Int)
summary xs =
  let ys = map (\x -> x*x+3) xs
  in (sum ys, length ys)

kernel :: Int -> [Int] -> Int -> Int
kernel mode xs n =
  if mode == 0 then sum xs
  else if mode == 1 then minimum xs
  else if mode == 2 then maximum xs
  else if mode == 3 then sum (zipWith (-) xs (reverse xs))
  else if mode == 4 then sum (scanl (+) 3 xs)
  else if mode == 5 then sum (takeWhile (<n) xs)
  else if mode == 6 then let (s,k) = summary xs in s+k
  else let ys = filter (\x -> andI (x*x*6364136223846793005) 65536 == 0) xs
       in length ys + last ys

loop :: Int -> Int -> Int -> Int
loop n x y =
  let go i acc =
        if i == n then acc
        else let k = if andI i 8 == 0 then y else x
             in go (i+1) (acc + k + x*y + i*i)
  in go 0 0

main :: IO ()
main = withRegion (512*1024*1024) $ do
  mode <- readInt
  n <- readInt
  rounds <- readInt
  if mode == 8 then printInt (loop n rounds 5)
  else do
    let xs = [0..n+rounds]
        go 0 acc = acc
        go i acc =
          let ys = primListSlice xs i n
          in go (i-1) (acc + kernel mode ys n)
    printInt (go rounds 0)
