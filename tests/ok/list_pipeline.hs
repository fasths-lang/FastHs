module Main where

plusOne :: Int -> Int
plusOne x = x+1

positive :: Int -> Bool
positive x = x > 0

linear :: [Int] -> Int -> Int
linear xs seed = foldl (\s x -> s*7-x) seed (map plusOne (map (\x -> x*3) xs))

both :: [Int] -> (Int,Int)
both xs = let ys = map plusOne (filter positive xs)
          in (foldl (-) 10 ys, foldl (*) 2 ys)

run :: (Int -> Int) -> [Int] -> Int
run f xs = foldl' (\s x -> s*5-x) 7
  (map plusOne (filter positive (map (\x -> x*2) (filter (\x -> x < 6) (map f xs)))))

pair :: [Int] -> (Int,Int)
pair xs =
  let ys = map plusOne (filter positive (map (\x -> x-2) xs))
  in (foldl (\s x -> s*10+x) 0 ys, sum ys)

back :: [Int] -> (Int,Int)
back xs =
  let ys = filter positive (map (\x -> x-1) xs)
  in (foldr (\x s -> s*10+x) 0 ys, foldr (+) 0 ys)

mixed :: [Int] -> (Bool,Int)
mixed xs =
  let ys = filter positive (map plusOne xs)
  in (foldl (\s x -> s && x < 7) True ys,length ys)

escape :: [Int] -> ([Int],Int)
escape xs =
  let ys = map plusOne (filter positive xs)
  in (ys,sum ys)

main :: IO ()
main = withRegion 1048576 $ do
  let view = reverse (take 5 (drop 2 [-1..7]))
  printInt (linear (reverse [1..3]) 2)
  print (both view)
  printInt (run plusOne view)
  printInt (run plusOne [])
  print (pair view)
  print (pair (1:2:[3..5]))
  print (back view)
  print (back [])
  print (mixed view)
  print (mixed [6,7])
  print (escape [0,1,2] == ([2,3],5))
  print (pair [maxBound-1..maxBound])
