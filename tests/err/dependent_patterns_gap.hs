module Main where
type family Bad (b :: Bool) (c :: Bool) :: Nat where
  Bad True c = 1
  Bad False False = 3

main :: IO ()
main = return ()
