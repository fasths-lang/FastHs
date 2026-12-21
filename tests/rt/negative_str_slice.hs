module Main where
main :: IO ()
main = withRegion 1024 $ do
  s <- IO (primHGetLine 0)
  putStrLn (strSlice s 0 1)
