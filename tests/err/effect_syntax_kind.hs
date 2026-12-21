module Main where

bad :: e -> Effect [Console, e] e
bad x = return x

main :: IO ()
main = return ()
