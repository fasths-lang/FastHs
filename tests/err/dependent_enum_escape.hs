module Main where
import Data.Sized
index data Phase = A | B
data Ticket (p :: Phase) where
  Open :: Ticket 'A
  Closed :: Ticket 'B
bad :: (some (p :: Phase) | Ticket p) -> Ticket 'A
bad (Pack p x) = x

main :: IO ()
main = return ()
