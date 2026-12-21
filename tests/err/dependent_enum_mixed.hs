module Main where
index data Phase = A | B
index data Shade = C | D
newtype Ticket (p :: Phase) = Ticket Int
newtype Colour (p :: Shade) = Colour Int
bad :: Ticket p -> Colour p -> Int
bad x y = 0

main :: IO ()
main = return ()
