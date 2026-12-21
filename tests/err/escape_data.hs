module EscapeData where

data Box = Box (Int -> Int)

mk :: Int -> Box
mk n = Box (\x -> x + n)

unBox :: Box -> Int -> Int
unBox (Box f) x = f x

main :: IO ()
main = do
  n <- readInt
  printInt (unBox (mk n) 1)
