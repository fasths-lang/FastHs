module Main where

import qualified Data.Vector as V

axpy :: Int -> [Double] -> Int -> Int -> Int -> Double -> [Double] -> [Double]
axpy n src dr sr j factor dst =
  if j == n then dst
  else let k = dr*n+j
           v = primPackedAt dst k + factor * primPackedAt src (sr*n+j)
       in axpy n src dr sr (j+1) factor (primListPoke dst k v)

make :: Int -> [Double]
make n = V.toList (V.generate n (\i -> fromIntegral (i+1)))

trial :: Int -> Int -> Bool
trial n start =
  let src = make (n*2)
      dst = make (n*3)
      answer = axpy n src 2 1 start 0.5 dst
      value i = if i < 2*n+start then fromIntegral (i+1)
                else fromIntegral (i+1) + 0.5*fromIntegral (i-n+1)
  in answer == V.toList (V.generate (n*3) value)

main :: IO ()
main = withRegion 1048576 $ do
  print (all (\n -> trial n 0 && trial n (quot n 2) && trial n n) [1,2,7,8,9,31,32,33,129])
  print (axpy 4 (reverse (make 4)) 0 0 0 2.0 (reverse (make 4)) == [12.0,9.0,6.0,3.0])
  let buf = make 65
      alias = axpy 64 (primListSlice buf 0 64) 0 0 0 1.0 (primListSlice buf 1 64)
  print (alias == V.toList (V.generate 64 (\i -> fromIntegral (quot ((i+2)*(i+3)) 2))))
