module Main where

import qualified Data.Integer.Fast as F

trial :: Integer -> Integer -> Bool
trial x y =
  let p = F.multiply x y
      s = F.square x
      (q,r) = F.divide x y
  in s == x*x && p == x*y && (q,r) == quotRem x y && q*y+r == x &&
     abs r < abs y && F.divide p y == (x,0)

main :: IO ()
main = withRegion 134217728 $ do
  let x = (10 :: Integer) ^ (999 :: Int)
      xs = [0,1,-1,1000000001,-9000000000000000001,x-1,x,x+1,9-x]
      ys = [1,-10,1000000001,599999999999999998,(-x)+2,7-x,x+50]
  print (all (\a -> all (trial a) ys) xs)
  print (all (\i -> trial (x * fromInt (17*i) + 1) (fromInt i * (x-21) + 51)) [1..27])
