module Alloc where

main :: IO ()
main = withRegion 128 $ do
  r <- newRef (41 :: Int)
  x <- readRef r
  printInt x
  withRegion 32 $ do
    let xs = primListPoke (primListAlloc 1) 0 (x + 1)
    printInt (primPackedAt xs 0)
  putStrLn (strAppend "ok" "!")
