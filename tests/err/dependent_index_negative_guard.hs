module Main where
data Count (n :: Nat) where
  Z :: Count 0
  S :: Count n -> Count (n+1)
bad :: Count n -> Bool -> Int
bad Z yes | yes = 0
bad (S _) _ = 1

main :: IO ()
main = return ()
