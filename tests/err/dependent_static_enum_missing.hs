module Main where
type family Fn (b :: Bool) :: Nat where
  Fn True = 1

main :: IO ()
main = return ()
