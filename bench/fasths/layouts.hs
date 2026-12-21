module Main where

data Hue = Red | Green | Blue | Black
data Point = Point Int Int Int

hue :: Int -> Hue
hue n = case andI n 3 of
  0 -> Red
  1 -> Green
  2 -> Blue
  _ -> Black

score :: Hue -> Int
score Red = 0
score Green = 1
score Blue = 2
score Black = 3

packed :: Int -> (Int -> a) -> [a]
packed n f =
  let fill i xs =
        if i == n then xs
        else fill (i+1) (primListPoke xs i (f i))
  in fill 0 (primListAlloc n)

bytes :: Int -> Str
bytes n =
  let fill i s =
        if i == n then s
        else fill (i+1) (primStrPoke s i (chr (andI i 255)))
  in fill 0 (primStrAlloc n)

scan :: Int -> Int -> (Int -> Int) -> Int
scan n times f =
  let go k i acc =
        if k == 0 then acc
        else if i == n then go (k-1) 0 acc
        else go k (i+1) (acc + f i)
  in go times 0 0

point :: Int -> Point
point i = Point i (i*2) (i*3)

sumPoint :: Bool -> Point -> Int
sumPoint allFields (Point x y z) = if allFields then x+y+z else x

run :: Int -> Int -> Int -> Int
run mode n times =
  if mode == 0 then
    let xs = packed n hue
    in scan n times (\i -> score (primPackedAt xs i))
  else if mode == 1 then
    let xs = packed n (\i -> andI i 1 == 1)
    in scan n times (\i -> if primPackedAt xs i then 1 else 0)
  else if mode == 2 then
    let xs = packed n (\i -> andI i 1)
    in scan n times (\i -> primPackedAt xs i)
  else if mode == 3 then
    let s = bytes n
    in scan n times (\i -> ord (strAt s i))
  else if mode == 4 then
    let xs = packed n (\i -> andI i 255)
    in scan n times (\i -> primPackedAt xs i)
  else if mode <= 6 then
    let xs = packed n point
    in scan n times (\i -> sumPoint (mode == 6) (primPackedAt xs i))
  else
    let xs = packed n (\i -> i)
        ys = packed n (\i -> i*2)
        zs = packed n (\i -> i*3)
    in scan n times (\i -> if mode == 7 then primPackedAt xs i
                           else primPackedAt xs i + primPackedAt ys i + primPackedAt zs i)

main :: IO ()
main = withRegion (256*1024*1024) $ do
  mode <- readInt
  n <- readInt
  times <- readInt
  printInt (run mode n times)
