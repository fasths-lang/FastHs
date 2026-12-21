module Main where
import Data.Array

check :: Bool -> IO ()
check b = printInt (if b then 1 else 0)

main :: IO ()
main = withRegion (16 * 1024 * 1024) $ do
  let a = listArray (1, 1025) [1..1025] :: Array Int Int
      b = a // [(1,100), (128,200), (129,300), (1025,400), (1,5)]
      c = accum (\x y -> x * 10 + y) b [(1,2), (129,4), (1,3)]
      d = b // [(128,92), (900,9001)]
      e = fmap (+1) c
      full = a // (zip [1..1025] [2..1026])
      tiny = array (3,4) [(4,20)] // [(3,10)] :: Array Int Int
      holes = array (0, 512) [(6,42)] :: Array Int Int
      filled = holes // [(7,5)]
  check (a ! 1 == 1 && a ! 128 == 128 && a ! 1025 == 1025)
  check (b ! 1 == 5 && b ! 128 == 200 && b ! 129 == 300 && b ! 1025 == 400)
  check (c ! 1 == 523 && c ! 129 == 3004 && c ! 900 == 900)
  check (d ! 1 == 5 && d ! 128 == 92 && d ! 900 == 9001 && b ! 900 == 900)
  check (e ! 1 == 524 && e ! 1025 == 401 && full ! 1 == 2 && full ! 1025 == 1026)
  check (elems tiny == [10,20] && filled ! 7 == 5 && filled ! 6 == 42)
