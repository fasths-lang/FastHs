module Main where

step :: Int -> Int
step x = x + 1
foreign export ccall "fast_rt_init" step :: Int -> Int

main :: IO ()
main = return ()
