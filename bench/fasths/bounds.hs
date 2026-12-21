module Main where

byte :: Str -> Int -> Int
byte s i = ord (strAt s (andI i 15))

pair :: [Int] -> Int -> Int
pair xs i = primPackedAt xs i + primPackedAt xs i

go :: [Int] -> Int -> Int -> Int
go xs i acc =
  if i == 0 then acc
  else go xs (i-1) (acc + byte "0123456789abcdef" i + pair xs (andI i 1023))

main :: IO ()
main = withRegion 65536 $ do
  n <- readInt
  printInt (go (reverse [1..1024]) n 0)
