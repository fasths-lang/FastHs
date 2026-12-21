module Main where

import qualified Data.Vector as V
import qualified Data.Vector.Mutable as M
import qualified Data.Queue.Ring as Q

check :: Bool -> IO ()
check b = printInt (if b then 1 else 0)

main :: IO ()
main = withRegion (4 * 1024 * 1024) $ do
  let v = V.generate 6 (\i -> 2*i)
      rev = V.fromList (reverse (V.toList v))
  check (V.length v == 6 && v V.! 2 == 4 && rev V.! 0 == 10)
  check (V.toList (V.slice 1 3 rev) == [8,6,4] && V.length (V.slice 6 0 v) == 0)
  check (V.foldl (+) 0 (V.map (+1) (V.fromList (2 : 3 : [4..7]))) == 33)
  ok <- M.withVector 4096 4 (3 :: Int) $ \mv -> do
    M.write mv 2 10
    M.modify mv 2 (+5)
    frozen <- M.freeze mv
    M.swap mv 2 1
    a <- M.read mv 1
    b <- M.read mv 2
    M.reset mv
    c <- M.read mv 1
    return (a == 15 && b == 3 && c == 3 && frozen V.! 2 == 15 && M.length mv == 4)
  check ok
  good <- Q.withQueue 65536 3 (0 :: Int) $ \q -> do
    empty <- Q.tryPop q
    one <- Q.tryPush q 1
    added <- Q.pushMany q [2,3,4]
    full <- Q.tryPush q 7
    a <- Q.popMany q 2
    more <- Q.pushMany q [4,5,6]
    b <- Q.tryPop q
    none <- Q.popMany q (-1)
    left <- Q.size q
    c <- Q.popMany q 99
    end <- Q.size q
    return (empty == Nothing && one && added == 2 && not full && a == [1,2] &&
            more == 2 && b == Just 3 && null none && left == 2 && c == [4,5] && end == 0)
  check good
