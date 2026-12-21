module Main where
import Data.Sized
f :: Size -> Effect [] (some (n :: Size) | Vec n Int)
f n = return (Pack n (tabulate n finInt))

test :: Size -> Effect [Console] ()
test n = do
  left <- f n
  right <- f n
  case (left,right) of
    (Pack a xs, Pack b ys) ->
      if eqSize a b then printInt (dot xs ys) else printInt 0

main :: IO ()
main = withRegion 1048576 (test 4)
