module Main where
import qualified Data.Vector as V

lower :: [Int] -> Int -> Int -> Int -> Int
lower a key lo hi =
  if lo == hi then lo
  else let m = lo + quot (hi-lo) 2
       in if primPackedAt a m < key then lower a key (m+1) hi else lower a key lo m

upper :: Int -> [Int] -> Int -> Int -> Int
upper key a lo hi =
  if lo == hi then lo
  else let m = lo + quot (hi-lo) 2
       in if primPackedAt a m <= key then upper key a (m+1) hi else upper key a lo m

-- Changing the key is observable. This near miss must keep both checked edges.
drift :: [Int] -> Int -> Int -> Int -> Int
drift a key lo hi =
  if lo == hi then lo
  else let m = lo + quot (hi-lo) 2
       in if primPackedAt a m < key then drift a (key+5) (m+1) hi else drift a key lo m

main :: IO ()
main = withRegion 1048576 $ do
  let a = V.toList (V.generate 15 (\i -> quot i 3 - 2))
      b = reverse (V.toList (V.generate 15 (\i -> 2 - quot i 3)))
      check xs lo hi x =
        let sub = take (hi-lo) (drop lo xs)
        in lower xs x lo hi == lo + length (filter (< x) sub) &&
           upper x xs lo hi == lo + length (filter (<= x) sub)
      ranges xs = all (\lo -> all (\hi -> all (check xs lo hi)
                    [minBound,-3,-1,0,2,3,maxBound]) [lo..15]) [0..15]
  print (ranges a)
  print (ranges b)
  print (lower [] 0 0 0 == 0 && upper 1 a (-1) (-1) == -1)
  print (drift a 1 0 15 == 15)
  print (lower (drop 2 a) 0 0 13 == 4)
