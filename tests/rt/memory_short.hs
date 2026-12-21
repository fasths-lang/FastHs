module Main where
data Chain = End | Node Int Chain
inspect :: Chain -> Int
inspect End = 0
inspect (Node n _) = n
main :: IO ()
main = do
  x <- withRegion 47 $ do
    let a = inspect (Node 7 End)
        b = inspect (Node (a+1) End)
    return (a+b)
  printInt x
