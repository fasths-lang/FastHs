module Demand where

data State4 = State4 Int Int Int Int

pass :: State4 -> Int -> (Int,State4)
pass s x = if x < 0 then (x+2,s) else (x+1,s)

field :: State4 -> Int
field (State4 _ y _ _) = y

observe :: Int -> Int
observe x =
  let state = State4 x (x+3) x x
      (n,s) = pass state x
  in field s + n

calc :: Int -> (Int,Int)
calc x = (x*7, x+20)

first :: Int -> Int
first x = case calc x of (a,_) -> a

left :: Int -> Int -> Int -> Int
left i n a = if i >= n then a else left (i+1) n (a+i)

right :: Int -> Int -> Int -> Int
right i n a = if i >= n then a else right (i+1) n (a+i*i)

both :: Int -> Int
both n = left 0 n 0 + right 0 n 1

small :: Int -> Effect [State] Int
small x = withRegion 4096 $ do
  let xs = snoc (snoc [] x) (x+4)
  return (primListSpan xs + primPackedAt xs 1)

cost :: Int -> Int
cost x = (x+2)*(x-1)+3

hot :: Int -> Int
hot x = cost x + cost (x+3)

data Outer = Outer State4 Int Int

makeState :: Int -> State4
makeState i = State4 i (i+1) (i+2) (i+3)

wrap :: Int -> Outer
wrap i = Outer (makeState i) i i

consume :: State4 -> Int
consume (State4 a b c d) = a+b+c+d

changed :: Int -> Int
changed i =
  let old = makeState i
      State4 a b c d = old
  in consume (State4 a b (c+1) d)

shared :: Int -> Int
shared i =
  let old = makeState i
      State4 a b c d = old
  in consume (State4 a b (c+1) d) + consume old

packed :: Int -> Int
packed i = case wrap i of Outer s a b -> consume s + a + b

data Flags = Flags Bool Int Bool Int

flags :: Int -> Flags
flags x = Flags (x > 0) x (x < 3) (x+5)

flagValue :: Flags -> Int
flagValue (Flags a b c d) = if a then if c then b+d else b-d else if c then d-b else b*d

mixed :: Int -> Int
mixed x = flagValue (flags x)

two :: State4 -> Int
two (State4 a _ c _) = a+c

multi :: Int -> Int
multi i = two (makeState i)

unwrap :: Int -> Int
unwrap i = case Just (i+1) of
  Just a -> a
  Nothing -> 0

sum1 :: [Int] -> Int -> Int
sum1 xs a = case xs of
  [] -> a
  (x:rest) -> sum1 rest (a+x)

sum2 :: [Int] -> Int -> Int
sum2 xs a = case xs of
  [] -> a
  (x:rest) -> sum2 rest (a+x*x)

combined :: [Int] -> Int
combined xs = sum1 xs 1 + sum2 xs 2

scan :: Int -> Effect [State] Int
scan x = withRegion 4096 $ do
  return (combined [x,x+1,x+2] + combined [])

-- The outer function sometimes delegates the complete pair to a helper.
-- Only the scalar field is used, including on the indirect path.
back :: Int -> (Int,State4)
back x = (x+2, makeState x)

dispatch :: Int -> (Int,State4)
dispatch x = if x < 0 then (x-1,makeState x) else back x

observeTail :: Int -> Int
observeTail x = case dispatch x of (a,_) -> a

-- Taking a subaddress of a large return may prevent scalar replacement
-- of its siblings. Leave both large results private here.
data Bulk = Bulk State4 State4 Int

together :: State4 -> Int -> Bulk
together s i = Bulk s (makeState i) i

sumBulk :: Int -> Int
sumBulk i = case together (makeState i) i of Bulk p q j -> consume p + consume q + j

data Shape = Empty | Circle { radius :: Int }

rejectUpdate :: Int -> Int
rejectUpdate x =
  let s = Empty
      v = radius (s { radius = x })
  in v+1

main :: Effect [Console,State] ()
main = do
  x <- readInt
  printInt (observe x)
  printInt (first x)
  printInt (both x)
  y <- small x
  printInt y
  printInt (hot x)
  printInt (changed x)
  printInt (shared x)
  printInt (packed x)
  printInt (mixed x)
  printInt (multi x)
  printInt (unwrap x)
  z <- scan x
  printInt z
  printInt (observeTail x)
  printInt (sumBulk x)
  if x == 97 then printInt (rejectUpdate x) else return ()
