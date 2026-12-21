module Main where

both :: [Int] -> (Int,Int)
both xs =
  let ys = map (\v -> v*3-1) xs
  in (sum ys, product ys)

stats :: [Int] -> (Int,Int)
stats xs =
  let ys = map (\v -> v-3) xs
  in (sum ys, length ys)

test :: [Int] -> [Int] -> Bool
test xs ys =
  let prefix = sum (takeWhile (<12) xs)
      combined = sum (zipWith (-) xs ys)
      scans = sum (scanl (+) 7 xs)
      p = map (\v -> v*3-1) xs
  in prefix == sum (fst (span (<12) xs)) &&
     combined == sum (map (\(a,b) -> a-b) (zip xs ys)) &&
     scans == sum [7+sum (take n xs) | n <- [0..length xs]] &&
     both xs == (sum p,product p) && stats xs == (sum xs - 3*length xs,length xs)

main :: IO ()
main = withRegion 16777216 $ do
  let lists = [[],[3],[1..30],reverse [2..17],7 : 11 : [0..15]]
  print (all (\xs -> all (test xs) lists) lists)
  print (sum (scanl (\n b -> if b then n+1 else n) 0 [False,True,True]))
  print (sum (zipWith (\b i -> if b then i else 0) [False,True,True] [1..10]))
  print (sum (takeWhile (\x -> if x > 4 then panic "past end" else x < 4) [0..6]))
