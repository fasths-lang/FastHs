module Main where
index data Phase = A | B
index data Shade = C | D
data Ticket (p :: Phase) where
  Open :: Ticket 'C

main :: IO ()
main = return ()
