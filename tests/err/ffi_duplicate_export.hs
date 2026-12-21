module Main where

f :: Int -> Int
f x = x + 1
g :: Int -> Int
g x = x - 1

foreign export ccall "hs_result" f :: Int -> Int
foreign export ccall "hs_result" g :: Int -> Int

main :: IO ()
main = return ()
