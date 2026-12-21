module Main where

type Bad = Effect [Console,] ()

main :: IO ()
main = return ()
