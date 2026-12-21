module Main where

outside :: Int -> IO Int
outside n = withRegion 48 $ do
  let x = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 n) 1 2) 2 3
  return (primPackedAt (primListSlice x 1 2) 2)

main :: IO ()
main = outside 1 >>= printInt
