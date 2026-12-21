module ParallelBench where

import Control.Concurrent

-- Independent SplitMix64 finalizers. A serial tail loop provides the
-- reference checksum without allocating a list of input values.
mix :: Int -> Int
mix x =
  let y = xorI x (shrI x 30) * (-4658895280553007687)
      z = xorI y (shrI y 27) * (-7723592293110705685)
  in xorI z (shrI z 31)

serial :: Int -> Int -> Int
serial 0 acc = acc
serial n acc = serial (n - 1) (acc + mix (n - 1))

main :: IO ()
main = withRegion (16 * 1024 * 1024) $ do
  workers <- readInt
  n <- readInt
  printInt (if workers == 0 then serial n 0 else parFoldMap workers 16384 n (+) 0 mix)
