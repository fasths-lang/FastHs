module Main where
type family Fn (b :: Bool) :: Nat where
  Fn b = b

main :: IO ()
main = return ()
