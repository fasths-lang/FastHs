module Main where

import Control.Concurrent (withChannel)
import Control.Concurrent.SPSC
import Data.Binary
import Data.Wide

-- Reference operations on the same raw bytes. Unroll the eight lanes
-- to expose the whole field to LLVM in both variants.
value :: Int -> Int
value i = i * 1181783497276652981 + 31

writeBytes :: Int -> Str
writeBytes n =
  let lane b off x k = primStrPoke b (off+k) (chr (andI 255 (shrI x (k*8))))
      go i b =
        if i == n then b else
          let put = \buf k -> lane buf (8*i) (value i) k
              lo = put (put (put (put b 0) 1) 2) 3
          in go (i+1) (put (put (put (put lo 4) 5) 6) 7)
  in go 0 (primStrAlloc (8*n))

readBytes :: Str -> Int -> Int
readBytes s off =
  let lane k = shlI (ord (strAt s (off+k))) (8*k)
  in orI (orI (orI (lane 0) (lane 1)) (orI (lane 2) (lane 3)))
         (orI (orI (lane 4) (lane 5)) (orI (lane 6) (lane 7)))

records :: Bool -> Int -> Int
records native n =
  let buf = if native then encodeRecords 8 n (\i -> putWord64LE (fromIntegral (value i)))
            else writeBytes n
      readOne i =
        if native then case getWord64LE buf (8*i) of
          Just v -> fromIntegral v
          Nothing -> panic "truncated record"
        else readBytes buf (8*i)
      go i acc = if i == n then acc else go (i+1) (acc + readOne i)
  in go 0 0

transfer :: Bool -> Int -> IO Int
transfer ring n =
  let produce send =
        let go i = if i == n then return () else do
              sent <- send i
              go (if sent then i+1 else i)
        in go 0
      consume receive =
        let go i acc = if i == n then return acc else do
              v <- receive
              case v of
                Just x -> if x == i then go (i+1) (acc+x) else panic "out of order"
                Nothing -> go i acc
        in go 0 0
  in if ring then withSPSC 1024 produce consume else withChannel produce consume

wide :: Int -> Int
wide n =
  let go i acc = if i == 0 then acc else
        let a = word128 (i * 1000000007) (xorI acc i)
            b = word128 (andI i 65535) (i+2)
            (x,y) = quotRem a b
            (h,l) = word128Words x
            (u,v) = word128Words y
        in go (i-1) (acc+h+l+u+v)
  in go n 0

main :: IO ()
main = withRegion (64 * 1024 * 1024) $ do
  mode <- readInt
  n <- readInt
  if mode <= 1 then printInt (records (mode == 1) n)
  else if mode <= 3 then transfer (mode == 3) n >>= printInt
  else printInt (wide n)
