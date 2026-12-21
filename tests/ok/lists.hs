module ListsTest where

b2i :: Bool -> Int
b2i True  = 1
b2i False = 0

main :: IO ()
main = withRegion (4 * 1024 * 1024) $ do
  let xs = [1, 2, 3, 4, 5]
  printInt (length xs)
  printInt (sum xs)
  printInt (head xs)
  printInt (last xs)
  printInt (sum (tail xs))
  printInt (sum (init xs))
  printInt (sum (reverse xs))
  printInt (head (reverse xs))
  printInt (sum (map (\x -> x * 2) xs))
  printInt (sum (filter (\x -> (x `rem` 2) == 1) xs))
  printInt (foldl (\a b -> a * 10 + b) 0 [1, 2, 3])
  printInt (foldr (\a b -> b * 10 + a) 0 [1, 2, 3])
  printInt (sum ([1, 2] ++ [3, 4, 5]))
  printInt (sum (concat [[1, 2], [], [3, 4]]))
  printInt (sum (concatMap (\x -> [x, x * 10]) [1, 2, 3]))
  let zs = zip [1, 2, 3] [10, 20, 30]
  printInt (sum (map (\(a, b) -> a + b) zs))
  printInt (sum (zipWith (*) [2, 3, 4] [5, 6, 7]))
  case unzip zs of
    (as, bs) -> printInt (sum as + sum bs)
  printInt (b2i (null ([] :: [Int])))
  printInt (b2i (null xs))
  printInt (sum (take 3 xs))
  printInt (sum (drop 3 xs))
  case splitAt 2 xs of
    (a, b) -> printInt (sum a * 100 + sum b)
  case span (\x -> x < 4) xs of
    (a, b) -> printInt (sum a * 100 + sum b)
  printInt (sum (takeWhile (\x -> x < 4) xs))
  printInt (sum (dropWhile (\x -> x < 4) xs))
  printInt (sum (replicate 5 7))
  printInt (b2i (and [True, True, True]))
  printInt (b2i (and [True, False, True]))
  printInt (b2i (or [False, True, False]))
  printInt (b2i (any (\x -> x > 4) xs))
  printInt (b2i (all (\x -> x > 0) xs))
  printInt (b2i (elemBy (==) 3 xs))
  printInt (b2i (elemBy (==) 9 xs))
  case lookupBy (==) 2 [(1, 10), (2, 20), (3, 30)] of
    Just v  -> printInt v
    Nothing -> printInt (-1)
  printInt (sum [1..10])
  printInt (sum [1,3..9])
  printInt (case [10, 20, 30] of
              [a, b, c] -> a + b + c
              _         -> -1)
