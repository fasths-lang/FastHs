module Exposure (doubleSample, main) where

addSample :: Int -> Int -> Int
addSample x y = x + y

doubleSample :: Int -> Int
doubleSample x = addSample x x

foreign export ccall "double_sample" doubleSample :: Int -> Int

main :: IO ()
main = return ()
