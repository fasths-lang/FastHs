module Main where
data Phase a = A | B
newtype Ticket (p :: Phase) = Ticket Int

main :: IO ()
main = return ()
