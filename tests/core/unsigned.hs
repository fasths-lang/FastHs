module UnsignedTest where

twice2 f x = f (f x)

inc x = x + 1

flipB b = not b

main :: IO ()
main = do
  printInt (twice2 inc 10)
  printInt (if twice2 flipB True then 1 else 0)
