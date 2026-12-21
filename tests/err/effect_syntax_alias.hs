module Main where

type WithClock e = Effect [Clock, e] Int
bad :: WithClock Int -> WithClock Int
bad x = x

main :: IO ()
main = return ()
