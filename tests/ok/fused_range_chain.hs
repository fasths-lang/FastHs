module Main where

shift :: Int -> Int
shift i = i - 2

chain :: Int -> Int
chain n =
  sum (map (\x -> x*x+1) (filter (\x -> x > 0 && andI x 1 == 0) (map shift [0..n])))

main :: IO ()
main = withRegion 8192 $ do
  printInt (chain (-1))
  printInt (chain 8)
  printInt (foldl (\s x -> s*10+x) 0 (map (\x -> x+1)
    (filter (\x -> x > 0) (map shift [0..5]))))
  printInt (sum (map (\x -> andI x 3)
    (filter (\x -> x >= 0) (map id [maxBound - 1..maxBound :: Int]))))
