module Main where
main :: IO ()
main = do
  x <- withRegion 24 $ do
    let s = primStrAlloc 9
    withRegion 9 (return (strLen s))
  printInt x
