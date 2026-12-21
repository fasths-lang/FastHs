module Main where

accumulate :: Int -> Int -> Double -> Double
accumulate i n s =
  if i == n then s else accumulate (i+1) n (s+fromIntegral i)

stride :: Int -> Int -> Double -> Double
stride i n s =
  if i == n then s else stride (i+2) n (s+fromIntegral i)

shrinking :: Int -> Int -> Double -> Double
shrinking i n s =
  if i == n then s else shrinking (i+1) (n-1) (s+fromIntegral i)

main :: IO ()
main = withRegion 4096 $ do
  print (accumulate 0 10 0.5 == 45.5)
  print (accumulate 2147483645 2147483647 0.0 == 4294967291.0)
  print (accumulate 2147483647 2147483649 0.0 == 4294967295.0)
  print (accumulate (-4) 3 0.0 == -7.0)
  print (accumulate 4294967296 4294967297 0.0 == 4294967296.0)
  print (stride 0 10 0.0 == 20.0 && shrinking 0 10 0.0 == 10.0)
