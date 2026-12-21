module Main where

window :: [Int] -> [Int]
window xs = primListSlice xs 1 2

forward :: [Int] -> [Int]
forward xs = window xs

inspect :: [Int] -> Int
inspect xs = primPackedAt xs 0*10 + primPackedAt xs 1

reader1 :: [Int] -> Int
reader1 xs = inspect xs + 1

reader2 :: [Int] -> Int
reader2 xs = reader1 xs + 1

reader3 :: [Int] -> Int
reader3 xs = reader2 xs + 1

reader4 :: [Int] -> Int
reader4 xs = reader3 xs + 1

dead :: Int -> IO Int
dead n = withRegion 96 $ do
  let x = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 n) 1 (n+1)) 2 (n+2)
      v = forward x
      a = reader4 v
      y = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 a) 1 7) 2 8
  return (a + inspect (window y))

live :: Int -> IO Int
live n = withRegion 96 $ do
  let x = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 n) 1 (n+1)) 2 (n+2)
      v = forward x
      a = reader4 v
      y = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 a) 1 7) 2 8
  return (a + inspect (window y) + inspect v)

choose :: Bool -> [Int] -> [Int]
choose keep xs = if keep then xs else window xs

escaped :: Int -> IO Int
escaped n = withRegion 96 $ do
  let x = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 n) 1 (n+1)) 2 (n+2)
      old = choose (n < 0) x
      y = primListPoke (primListPoke (primListPoke (primListAlloc 3) 0 6) 1 7) 2 8
  return (inspect y + inspect old)

main :: IO ()
main = do
  x <- dead 1
  y <- live 1
  z <- escaped 1
  w <- escaped (-1)
  printInt x
  printInt y
  printInt z
  printInt w
