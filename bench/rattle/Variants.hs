-- Diagnostic variants. These are deliberately excluded from the head-to-head.
module Main where

import qualified Data.Matrix as M

mat :: Int -> Int -> Int
mat mode n =
  let a = M.generate n n (\i j -> fromIntegral (andI (rem (7919*(i*n+j)+73) 65521) 31))
      b = M.generate n n (\i j -> fromIntegral (andI (rem (24593*(i*n+j)+53) 131071) 31))
      c = if mode == 6 then M.multiply a b else M.multiplyNative a b
      go i j s =
        if i == n then truncate s
        else if j == n then go (i+1) 0 s
        else go i (j+1) (s+M.at c i j)
  in go 0 0 0.0

stream :: Int -> Int
stream n =
  let go i acc =
        if i == n then acc
        else let x = rem (7919*i+73) 65521
             in go (i+1) (acc + if andI x 3 == 0 then 0 else x*x+3)
  in go 0 0

main :: IO ()
main = withRegion 536870912 $ do
  args <- getArgs
  let job = read (strToChars (head args)) :: Int
      n = read (strToChars (args !! 1)) :: Int
  if n < 1 || n > 32000000 || (job /= 9 && n > 1024) then panic "invalid size" else return ()
  printInt (case job of
    6 -> mat job n
    16 -> mat job n
    9 -> stream n
    _ -> panic "invalid workload")
