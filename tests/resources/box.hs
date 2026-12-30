module Main where
data Node = End | Cell Int Node
make :: Int -> Node
make x = Cell x End
see :: Node -> Int
see End = 0
see (Cell x _) = x
main :: Effect [Console] ()
main = withRegion 128 $ do
  n <- readInt
  printInt (see (make n))
