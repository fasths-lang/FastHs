module Main where
data Format = Pixels | Samples
data Frame (f :: Format) where
  Image :: Frame Pixels
  Audio :: Frame Samples
wrong :: Frame Pixels
wrong = Audio

main :: IO ()
main = return ()
