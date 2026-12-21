module Main where

import qualified Data.Vector as V

left :: Int -> Int
left i = rem (13*i-7) 23

right :: Int -> Int
right i = 3*i+5

reduce :: Int -> Int -> Int
reduce n start =
  let a = V.toList (V.generate n left)
      b = V.toList (V.generate n right)
      go i s = if i == n then s
               else go (i+1) (s-primPackedAt a i*primPackedAt b i)
  in go 0 start

-- These reads use a different index and must retain the original loop.
backward :: Int -> Int
backward n =
  let a = V.toList (V.generate n left)
      b = V.toList (V.generate n right)
      go i s = if i == n then s
               else go (i+1) (s+primPackedAt a i*primPackedAt b (n-1-i))
  in go 0 0

trial :: Int -> Bool
trial n =
  let items = [0..n-1]
  in reduce n minBound == foldl (-) minBound (map (\i -> left i*right i) items) &&
     backward n == sum (map (\i -> left i*right (n-1-i)) items)

main :: IO ()
main = withRegion 4194304 $ do
  print (all trial [0,1,2,3,9,15,16,17,31,127,512,513,4097])
  let xs = V.toList (V.generate 71 left)
  print (sum xs == sum (map left [0..70]) && reverse xs == map left (reverse [0..70]))
