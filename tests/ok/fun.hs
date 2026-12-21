module FunTest where

b2i :: Bool -> Int
b2i True  = 1
b2i False = 0

fact :: Int -> Int
fact 0 = 1
fact n = n * fact (n - 1)

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

isEven :: Int -> Bool
isEven 0 = True
isEven n = isOdd (n - 1)

isOdd :: Int -> Bool
isOdd 0 = False
isOdd n = isEven (n - 1)

add :: Int -> Int -> Int
add x y = x + y

sub :: Int -> Int -> Int
sub x y = x - y

inc :: Int -> Int
inc = add 1

twice :: (a -> a) -> a -> a
twice f x = f (f x)

main :: IO ()
main = do
  printInt (fact 6)
  printInt (fib 10)
  printInt (b2i (isEven 10))
  printInt (b2i (isOdd 10))
  printInt (b2i (isEven 7))
  printInt (b2i (isOdd 7))
  printInt (twice (add 5) 1)
  printInt (inc 41)
  printInt (((add 10) . (* 2)) 7)
  printInt (flip sub 3 10)
  printInt (id $ const 99 123)
