module Main where
import qualified Data.Vector as V

lower :: [Int] -> Int -> Int -> Int -> Int
lower a key lo hi =
  if lo == hi then lo
  else let m = lo + quot (hi-lo) 2
       in if primPackedAt a m < key then lower a key (m+1) hi else lower a key lo m

main :: IO ()
main = withRegion 4096 $ printInt (lower (V.toList (V.generate 4 id)) 5 0 5)
