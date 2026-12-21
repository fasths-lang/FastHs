module Main where

-- fhs-contract {"entry":"fhs_affine","inputs":["x"],"ensures":"result == x * 3 + 1"}
affine :: Int -> Int
affine x = x * 3 + 1
foreign export ccall "fhs_affine" affine :: Int -> Int

main :: IO ()
main = printInt (affine 14)
