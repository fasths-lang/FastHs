module RefBoxed where

main :: IO ()
main = withRegion 65536 $ do
  r <- newRef [1, 2]
  xs <- readRef r
  printInt (length xs)
