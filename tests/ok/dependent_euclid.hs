module Main where

newtype Token (n :: Nat) = T Int

type family Pages (n :: Nat) :: Nat where
  Pages n = (n+3) / 4

rebuild :: Token n -> Token ((n `div` 4)*4 + (n `mod` 4))
rebuild x = x

rounded :: Token (n*4 + 3) -> Token ((n*4 + 3)/4*4 + 3)
rounded x = x

bounded :: (n % 7 < 7) => Token n -> Int
bounded (T n) = n

safe :: Token n -> Int
safe x = bounded x

same :: (p > 0, p*m == k*p) => Token p -> Token k -> Token m -> Token k
same _ _ x = x

squared :: (p > 0, p*p*m == k*p*p) => Token p -> Token k -> Token m -> Token k
squared _ _ x = x

window :: (1000 <= n, n <= 1001) => Token n -> Token (n*n + 1001000) -> Token (2001*n)
window _ x = x

sixteen :: Token (n*n*n*n*n*n*n*n*n*n*n*n*n*n*n*n) -> Token ((n*n*n*n)*(n*n*n*n)*(n*n*n*n)*(n*n*n*n))
sixteen x = x

page :: Token (Pages 17)
page = T 5

value :: Token n -> Int
value (T n) = n

main :: IO ()
main = do
  printInt (safe (rebuild page))
  printInt (value (same page page page))
