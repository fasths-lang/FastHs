module Main where
data Phase = A | B Int
newtype Ticket (p :: Phase) = Ticket Int

main :: IO ()
main = return ()
