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

shared :: Int -> IO Int
shared n = withRegion 64 $ do
  let x = Node n 3 End
      a = reader x
      y = Node (a+1) 3 End
  return (inspect y + a + inspect x)

keep :: Int -> Chain -> Chain
keep n x = if n < 0 then End else x

aliased :: Int -> IO Int
aliased n = withRegion 64 $ do
  let x = Node n 3 End
      old = keep n x
      a = inspect old
      y = Node (a+1) 4 End
  return (inspect y + inspect old)

dynamic :: Int -> IO Int
dynamic n = withRegion n $ do
  let x = Node n 3 End
  return (inspect x)

nested :: Int -> IO Int
nested n = withRegion 25 $ do
  let a = primStrAlloc 9
  withRegion 9 (return (strLen a+n))

main :: IO ()
main = do
  n <- readInt
  a <- private n
  b <- shared n
  c <- aliased n
  d <- dynamic 32
  e <- nested n
  printInt a
  printInt b
  printInt c
  printInt d
  printInt e
