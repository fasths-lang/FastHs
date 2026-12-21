module Main where
index data Phase = A | B
data Ticket (p :: Phase) where
  Open :: Ticket 'A
  Closed :: Ticket 'B
bad :: foreach (p :: Phase) -> Ticket p
bad A = Closed
bad B = Open

main :: IO ()
main = return ()
