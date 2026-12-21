module Main where
type family Bad (b :: Maybe Nat) (c :: Nat) :: Nat where
  Bad Nothing n = n
  Bad (Just x) x = x

main :: IO ()
main = return ()
