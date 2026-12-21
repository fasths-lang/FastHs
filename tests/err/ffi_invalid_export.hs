module Main where

step :: Int -> Int
step x = x + 1
foreign export ccall "2step" step :: Int -> Int

main :: IO ()
main = return ()
