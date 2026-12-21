module Main where
type family Bad (m :: Maybe Nat) :: Maybe Nat where
  Bad Nothing = Nothing
  Bad (Just x) = Bad (Just x)

main :: IO ()
main = return ()
