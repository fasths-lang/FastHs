module Main where
import qualified Data.Vector as V

left :: Int -> Int
left i = if i == 7 then panic "first generator" else i

right :: Int -> Int
right i = if i == 0 then panic "second generator" else i

reduce :: Int -> Int
reduce n =
  let a = V.toList (V.generate n left)
      b = V.toList (V.generate n right)
      go i s = if i == n then s
               else go (i+1) (s+primPackedAt a i*primPackedAt b i)
  in go 0 0

main :: IO ()
main = withRegion 4096 $ printInt (reduce 8)
