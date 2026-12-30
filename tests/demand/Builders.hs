module Builders where

foreign import ccall "fhs_remaining_region_bytes" remainingRegionBytes :: Effect [Foreign] Int

data Row = Row Int Int Int
data Block = Block [Row] Int

add :: Block -> Int -> Effect [State] Block
add (Block rows total) x =
  return (Block (snoc rows (Row x (x+1) (x+2))) (total+x))

series :: Int -> Effect [State] Block
series x = do
  a <- add (Block [] 0) x
  b <- add a (x+1)
  c <- add b (x+2)
  if x < 0 then return c else do
    d <- add c (x+3)
    e <- add d (x+4)
    if x > 0 then return e else do
      f <- add e (x+5)
      g <- add f (x+6)
      h <- add g (x+7)
      add h (x+8)

weight :: Block -> Int
weight (Block rows t) =
  case rows of
    Row a _ _ : Row _ b _ : Row _ _ c : rest ->
      a + b*3 + c*5 + t + primListSpan rest
    _ -> -1

measure :: Int -> Int -> Effect [State] Int
measure cap x = withRegion cap $ do
  block <- series x
  return (weight block)

build :: Int -> Effect [State] [Int]
build x = return [x,x+1,x+2]

prepend :: Int -> Effect [State] [Int]
prepend x = do
  ys <- build x
  return ((x-1):ys)

inspect :: [Int] -> Int
inspect (a:b:c:d:[]) = a*2+b+c*3+d*5
inspect _ = -1

linked :: Int -> Int -> Effect [State] Int
linked cap x = withRegion cap $ do
  xs <- prepend x
  return (inspect xs)

-- One retained prefix, two independent branches. A later extension of
-- either branch must never modify a value observed through the other.
forked :: Int -> Int -> Effect [State] Int
forked cap x = withRegion cap $ do
  a <- add (Block [] 0) x
  b <- add a (x+1)
  c <- add b (x+2)
  d <- add a (x+3)
  e <- add c (x+4)
  f <- add d (x+5)
  return (weight c + weight e*3 + weight f*7)

observed :: Int -> Effect [State,Foreign] Int
observed x = withRegion 4096 $ do
  block <- series x
  left <- remainingRegionBytes
  return (weight block + left)

record :: [Row] -> Int -> Effect [State] [Row]
record rows x = return (Row x (x+2) (x+7) : rows)

singleton :: Int -> Int -> Effect [State] Int
singleton cap x = withRegion cap $ do
  xs <- record [] x
  case xs of
    Row a b c : [] -> return (a + b*3 + c*5)
    _ -> return 0

-- A recursive producer has no finite size summary.
chain :: Int -> Int -> Effect [State] [Int]
chain x n = if n <= 0 then return [] else do
  xs <- chain x (n-1)
  return (x:xs)

recursive :: Int -> Int -> Effect [State] Int
recursive cap x = withRegion cap $ do
  xs <- chain x 4
  return (inspect xs)

main :: Effect [State,Console,Foreign] ()
main = do
  mode <- readInt
  cap <- readInt
  x <- readInt
  if mode == 1 then linked cap x >>= printInt else
    if mode == 2 then forked cap x >>= printInt else
      if mode == 3 then observed x >>= printInt else
        if mode == 4 then singleton cap x >>= printInt else
          if mode == 5 then recursive cap x >>= printInt else measure cap x >>= printInt
