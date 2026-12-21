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

main :: IO ()
main = withRegion 4096 $ printInt (length (axpy 5 (make 4) 0 0 0 2.0 (make 5)))
