module Main where

import Control.Concurrent

scalar :: Int -> IO Int
scalar n =
  let produce send =
        let go i = if i == n then return () else do
              ok <- send i
              if ok then go (i+1) else panic "closed"
        in go 0
      consume receive =
        let go total = do
              item <- receive
              case item of
                Nothing -> return total
                Just x -> go (total+x)
        in go 0
  in withChannel produce consume

batch :: Int -> IO Int
batch n =
  let produce send =
        let go i = if i == n then return () else do
              ok <- send (Four i (i+1) (i+2) (i+3))
              if ok then go (i+4) else panic "closed"
        in go 0
      consume receive =
        let go total = do
              item <- receive
              case item of
                Nothing -> return total
                Just (Four a b c d) -> go (total+a+b+c+d)
                _ -> panic "partial"
        in go 0
  in withChannelBatches produce consume

arith :: Int -> Int -> Int -> Int
arith n k workers =
  let go 0 total = total
      go m total =
        let t = sum (parGenerate workers n (\i -> xorI (i*i) m))
        in go (m-1) (total+t)
  in go k 0

work :: Int -> Int -> Int
work 0 v = v
work k v = work (k-1) (andI (v*1664525+1013904223) 65535)

skew :: Int -> Int -> Int -> Int
skew n k workers =
  let go 0 total = total
      go m total =
        let f i = if i < quot n 64 then work 256 (i+m) else work 1 (i+m)
        in go (m-1) (total + sum (parGenerate workers n f))
  in go k 0

materialize :: Int -> Int -> Int -> IO Int
materialize n k workers =
  let go 0 total = return total
      go m total = do
        v <- withRegion (n*8+4096) $ do
          let xs = parGenerate workers n (\i -> xorI (i*i) m)
          return (primPackedAt xs 0 + primPackedAt xs (n-1) + primPackedAt xs (quot n 2))
        go (m-1) (total+v)
  in go k 0

main :: IO ()
main = withRegion (160*1024*1024) $ do
  mode <- readInt
  n <- readInt
  k <- readInt
  w <- readInt
  v <- if mode == 0 then return (arith n k w)
       else if mode == 1 then return (skew n k w)
       else if mode == 2 then materialize n k w
       else if mode == 3 then scalar n
       else batch n
  printInt v
