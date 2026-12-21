module Main where
data Format = Pixels | Samples
data State = Ready
newtype Frame (f :: Format) = F Int
wrong :: Frame State
wrong = F 1

main :: IO ()
main = return ()
