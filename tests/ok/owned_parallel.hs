module Main where
import Control.Concurrent

parallel :: Int -> IO Int
parallel n = withRegion 65536 $ do
  let x = primListPoke (primListPoke (primListAlloc 2) 0 n) 1 (n+1)
      view = primListSlice x 1 1
      (a,b) = parPair (\_ -> primPackedAt view 0) (\_ -> primPackedAt x 0)
      y = primListPoke (primListPoke (primListAlloc 2) 0 a) 1 b
  return (primPackedAt y 0 + primPackedAt y 1 + primPackedAt x 0 + primPackedAt view 0)

main :: IO ()
main = do
  result <- parallel 23
  printInt result
