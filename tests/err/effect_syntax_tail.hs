module Main where

type Bad e = Effect [Console, e, Clock] ()

main :: IO ()
main = return ()
