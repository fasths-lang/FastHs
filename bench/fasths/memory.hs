module Main where

data Chain = End | Node Int Int Chain
inspect :: Chain -> Int
inspect End = 0
inspect (Node n extra _) = n+extra

reader :: Chain -> Int
reader x = inspect x + 1

private :: Int -> IO Int
private n = withRegion 64 $ do
  let x = Node n 3 End
      a = reader x
      y = Node (a+1) 3 End
  return (inspect y + a)

empty :: Int -> IO Int
empty n = withRegion 0 (return (n+1))

loop :: Int -> Int -> Int -> IO Int
loop mode 0 acc = return acc
loop mode n acc = do
  r <- if mode == 0 then private n else empty n
  loop mode (n-1) (acc+r)

main :: IO ()
main = do
  mode <- readInt
  n <- readInt
  loop mode n 0 >>= printInt
