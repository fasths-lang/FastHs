module Main where

series :: Int -> Int -> Double -> Double
series i n s =
  if i == n then s else series (i+1) n (s+fromIntegral i)

single :: Int -> Int -> Float -> Float
single i n s =
  if i == n then s else single (i+1) n (s+fromIntegral i)

dependent :: Int -> Int -> Double -> Double
dependent i n s =
  if i == n then s else dependent (i+1) n (s+(s+fromIntegral i))

main :: IO ()
main = withRegion 4096 $ do
  print (series (-3) 8 0.5 == 22.5)
  print (single 0 9 1.0 == 37.0)
  print (dependent 0 8 1.0 == 503.0)
  print (series 0 16 9007199254740992.0 == 9007199254741104.0)
