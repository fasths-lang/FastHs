module Main where
main :: IO ()
main = withRegion 1024 $ do
  s <- IO (primHGetLine 0)
  printInt (ord (strAt s 0))
