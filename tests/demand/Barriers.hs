module Barriers where

data Ticket = Ticket Int Int Int Int
data Colour = Red | Green | Blue

colour :: Int -> Colour
colour i = if i < 0 then Red else if i == 0 then Green else Blue

code :: Colour -> Int
code Red = -1
code Green = 0
code Blue = 1

total :: Ticket -> Int
total (Ticket a b c d) = a+b+c+d

onlyWhen :: Int -> Int
onlyWhen i =
  let t = Ticket i (i+1) i i
  in if i < 0 then total t else 0

interrupted :: Int -> (Int,Int)
interrupted x = (x+1, quot 10 x)

project :: Int -> Int
project i = case interrupted i of (x,_) -> x

left :: Int -> Int -> Int -> Int
left i n a = if i >= n then a else left (i+1) n (a+i)

right :: Int -> Int -> Int -> Int
right i n a = if i >= n then a else right (i+2) n (a+i)

different :: Int -> Int
different n = left 0 n 1 + right 0 n 2

plain :: Int -> Effect [State] Int
plain i = withRegion 128 $ do
  let xs = snoc (snoc (snoc (snoc [] i) (i+1)) (i+2)) (i+3)
  return (primPackedAt xs 3 + primListSpan xs)

tiny :: Int -> Effect [State] Int
tiny i = withRegion 64 $ do
  let xs = snoc (snoc [] i) (i+1)
  return (primPackedAt xs 1)

alias :: Int -> Effect [State] Int
alias i = withRegion 256 $ do
  let xs = snoc [] i
      ys = snoc xs (i+1)
  return (primListSpan xs + primPackedAt ys 1)

-- Both fields are needed at different sites, so the callee must keep its pair.
parts :: Int -> (Int,Int)
parts i = (i+1,i-1)

sumParts :: Int -> Int
sumParts i =
  let (a,_) = parts i
      (_,b) = parts (i+3)
  in a*b

sum1 :: [Int] -> Int -> Int
sum1 xs a = case xs of
  [] -> a
  (x:rest) -> sum1 rest (a+x)

separate :: [Int] -> [Int] -> Int
separate xs ys = sum1 xs 1 + sum1 ys 2

data Mixed = Mixed Bool Int Bool Int
data Container = Container Mixed Int

makeContainer :: Int -> Container
makeContainer i = Container (Mixed (i > 1) i (i < 4) (i+2)) i

unpack :: Container -> Int
unpack (Container (Mixed a b c d) e) = if a then b+e else if c then d else b

data Shape = Empty | Circle { radius :: Int }

nested :: Int -> Effect [State] Int
nested x = withRegion 256 $ do
  let s = Empty
      a = if x < 0 then radius (s { radius = x }) else radius (s { radius = 2 })
  return (a+1)

main :: Effect [State,Console] ()
main = do
  x <- readInt
  printInt (onlyWhen x)
  printInt (code (colour x))
  printInt (different x)
  printInt (sumParts x)
  printInt (unpack (makeContainer x))
  withRegion 4096 $ do
    printInt (separate [x,x+1] [x+5])
  y <- plain x
  z <- alias x
  printInt (y+z)
  if x == 11 then nested x >>= printInt else
    if x == 9 then tiny x >>= printInt else printInt (project x)
