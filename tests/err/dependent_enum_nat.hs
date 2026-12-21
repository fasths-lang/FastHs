module Main where
import Data.Sized
index data Phase = A | B
newtype Ticket (p :: Phase) = Ticket Int
bad :: Ticket p -> Vec p Int -> Int
bad x y = 0

main :: IO ()
main = return ()
