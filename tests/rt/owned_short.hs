module Main where

short :: Int -> IO Int
short n = withRegion 95 $ do
  let x = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 n) 1 2) 2 3
      a = primPackedAt x 0
      y = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 a) 1 4) 2 5
  return (primPackedAt y 1)

main :: IO ()
main = short 1 >>= printInt
