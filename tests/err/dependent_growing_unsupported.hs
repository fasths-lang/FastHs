module Main where
data Poly a = X a | P (Poly (a -> a))
newtype U (x :: Poly Nat) = Mk Int

main :: IO ()
main = return ()
