module Main where

data Telepathy = Telepathy
type Bad = Effect [Telepathy] ()

main :: IO ()
main = return ()
