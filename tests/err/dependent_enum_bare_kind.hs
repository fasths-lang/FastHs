module Main where
data Format = Pixels | Samples
data State = Active | Inactive
data Frame (f :: Format) where
  Image :: Frame Active

main :: IO ()
main = return ()
