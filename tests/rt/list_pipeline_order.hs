module Main where

source :: Int -> Int
source i = if i == 1 then panic "first whole map" else i

main :: IO ()
main = withRegion 32768 $ do
  let ys = map (\x -> if x == 4 then panic "later map" else x)
             (filter (\x -> x > 0) (map source (reverse [1..4])))
  print (foldl (+) 0 ys, length ys)
