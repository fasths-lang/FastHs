module Main where
type family Bad (b :: Bool) (c :: Bool) :: Nat where
  Bad x True = 1
  Bad True y = 2
  Bad False False = 3

main :: IO ()
main = return ()
