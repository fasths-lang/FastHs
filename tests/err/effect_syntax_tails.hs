module Main where

type Bad e f = Effect [Console, e, f] ()

main :: IO ()
main = return ()
