module Main where
data Format = Pixels | Samples
data Frame (f :: Format) a where
  Image :: a -> Frame Pixels a
wrong :: Frame Pixels Pixels
wrong = Image Pixels

main :: IO ()
main = return ()
