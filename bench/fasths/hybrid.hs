module Main where

-- No allocation or runtime state. Threads in the harness share only code.
kernel :: Int -> Int -> Int
kernel n seed =
  let go 0 v = v
      go i v = go (i-1) (xorI (v*6364136223846793005 + i) (shrI v 17))
  in go n seed

foreign export ccall "hs_benchmark" kernel :: Int -> Int -> Int

main :: IO ()
main = return ()
