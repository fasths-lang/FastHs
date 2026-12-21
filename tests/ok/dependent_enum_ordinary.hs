module Main where

data Phase = A | B
newtype Ticket (p :: Phase) = Ticket Int

issue :: foreach (p :: Phase) -> Ticket p
issue A = Ticket 1
issue B = Ticket 2

redeem :: Ticket A -> Int
redeem (Ticket n) = n

main :: IO ()
main = withRegion 65536 (printInt (redeem (issue A)))
