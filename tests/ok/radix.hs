module Main where

import qualified Data.List as L
import qualified Data.List.Radix as R

trial :: Int -> Bool
trial n =
  let lo = shlI 1 63
      hi = lo - 1
      f i = if rem i 11 == 0 then hi else if rem i 7 == 0 then lo else rem (i*991) 75 - 33
      keys = reverse (map f [1..n])
      pairs = zip keys [1..n]
      queries = [lo,hi,0,1,4,0,12345]
      sorted = R.sortInt keys
      stable = R.sortOn fst pairs
      matches = R.lookupMany pairs queries
  in keys == reverse (map f [1..n]) && sorted == L.sort keys &&
     stable == L.sortOn fst pairs && matches == map (\k -> lookup k pairs) queries

main :: IO ()
main = withRegion 16777216 $ do
  print (all trial [0,1,2,17,127,128,129,256,1023,1024])
  print (R.sortInt (replicate 500 42) == replicate 500 42)
  print (R.lookupMany [(1,7)] [0,1,2] == [Nothing,Just 7,Nothing])
  let xs = reverse [1..5000]
  print (R.sortInt xs == [1..5000] && head xs == 5000)
