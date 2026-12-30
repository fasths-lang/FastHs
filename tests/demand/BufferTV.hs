module BufferTV where

data Cell = Cell Int Int

values :: Int -> Effect [State] [Int]
values x = return [x,x+1,x+2]

sumThree :: [Int] -> Int
sumThree (a:b:c:[]) = a + b*3 + c*7
sumThree _ = -1

linked :: Int -> Effect [State] Int
linked x = withRegion 4096 $ do
  xs <- values x
  return (sumThree xs)

push :: Int -> Effect [State] [Cell]
push x = return (snoc [] (Cell (x+5) (x+3)))

takeOne :: [Cell] -> Int
takeOne (Cell a b : []) = a + 7*b
takeOne _ = -1

packed :: Int -> Effect [State] Int
packed x = withRegion 4096 $ do
  xs <- push x
  return (takeOne xs)

main :: Effect [State,Console] ()
main = do
  x <- readInt
  linked x >>= printInt
  packed x >>= printInt
