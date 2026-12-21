module Main where

index :: Int -> Int
index x = if x < 4 then 0 else 3

at :: Str -> Int -> Int
at s i = if i < 0 then -1 else ord (strAt s i)

guarded :: Str -> Int -> Int
guarded s i =
  if i >= 0 then
    if i < strLen s then ord (strAt s i) else -1
  else -1

twice :: [Int] -> Int -> Int
twice xs i = primPackedAt xs i + primPackedAt xs i

change :: [Int] -> Int -> Int
change xs i =
  let a = primPackedAt xs i
      updated = primListPoke xs i (a+1)
  in a + primPackedAt xs i + primPackedAt updated i

main :: IO ()
main = withRegion 65536 $ do
  n <- readInt
  printInt (at "abcd" (andI n 3) + at "efghi" 1)
  printInt (ord (strAt "WXYZ" (index n)))
  printInt (guarded "abcd" n + guarded "xyz" (-1) + guarded "" 0)
  printInt (twice (reverse [1..100]) (andI n 31))
  let buf = primListPoke (primListAlloc 1) 0 20
  printInt (change buf 0)
