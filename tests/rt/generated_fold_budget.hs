module Main where
import qualified Data.Vector as V

left :: Int -> Int
left i = 3*i+1

right :: Int -> Int
right i = 7*i-4

reduce :: Int -> Int
reduce n =
  let a = V.toList (V.generate n left)
      b = V.toList (V.generate n right)
      go i s = if i == n then s
               else go (i+1) (s+primPackedAt a i*primPackedAt b i)
  in go 0 0

main :: IO ()
main = withRegion 144 $ printInt (reduce 8)
