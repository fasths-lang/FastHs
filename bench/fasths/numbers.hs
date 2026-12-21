module Main where

import qualified Data.List as L
#ifndef LEGACY
import qualified Data.Integer.Fast as F
import qualified Data.List.Radix as R
#endif

digits :: Int -> Int -> Integer
digits n seed =
  let go i b =
        if i == n then mkInteger (rem seed 2 /= 0) b
        else let x = rem (i*871956511 + seed*710141) limbBase
                 a = if seed == 0 then limbBase-1 else if i == n-1 then max 1 x else x
             in go (i+1) (primListPoke b i a)
  in go 0 (primListAlloc n)

big :: Int -> Int -> Int -> Int -> IO ()
big mode n m seed = do
  let x = digits n seed
      y = digits m (seed+13)
  if mode == 10 then print (x*x)
  else if mode == 11 then print (x*y)
#ifndef LEGACY
  else if mode == 20 then print (F.square x)
  else if mode == 21 then print (F.multiply x y)
  else if mode == 22 then print (F.divide x y)
  else if mode == 23 then print (F.square x,F.multiply x y,F.divide x y)
#endif
  else print (quotRem x y)

run :: Int -> Int -> Int -> Int -> IO ()
run mode n m seed =
  if mode >= 10 then big mode n m seed
  else
    let key i = xorI (i*6364136223846793005 + 1442695040888963407) (i*i*2862933555777941757)
        xs = if seed == 1 then [1..n] else map key [1..n]
        pairs = [(rem (i*7919) (quot n 2),i) | i <- [1..n]]
        keys = [rem (i*511) n | i <- [1..m]]
        hash a b = a*33+b
        digest ys = printInt (foldl hash 0 ys)
        matches ys = digest (map (maybe (-1) id) ys)
    in if mode == 0 then digest (L.sort xs)
       else if mode == 1 then digest (map snd (L.sortOn fst pairs))
#ifndef LEGACY
       else if mode == 3 then digest (R.sortInt xs)
       else if mode == 4 then digest (map snd (R.sortOn fst pairs))
       else if mode == 5 then matches (R.lookupMany pairs keys)
#endif
       else matches (map (\k -> lookup k pairs) keys)

loop :: Int -> IO ()
loop 0 = return ()
loop k = do
  withRegion (256*1024*1024) $ do
    mode <- readInt
    n <- readInt
    m <- readInt
    seed <- readInt
    run mode n m seed
  loop (k-1)

main :: IO ()
main = withRegion (260*1024*1024) $ do
  k <- readInt
  loop k
