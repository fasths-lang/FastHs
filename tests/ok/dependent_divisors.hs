module Main where

newtype Token (n :: Nat) = T Int
value :: Token n -> Int
value (T i) = i

restore :: (d > 0) => Token d -> Token n -> Token (d*(n/d)+n%d)
restore _ v = v

bounds :: (n%d < d, d > 0, n/d <= n, 2*n*d+n <= n*n+d*d+d) => Token d -> Token n -> Int
bounds _ t = value t

safe :: (d > 0) => Token d -> Token n -> Int
safe d x = bounds d x

self :: (d > 0) => Token d -> Token (d/d) -> Token 1
self _ x = x
multiple :: (d > 0) => Token d -> Token m -> Token ((m*d)/d) -> Token m
multiple _ _ x = x
rest :: (d > 0) => Token d -> Token m -> Token ((m*d)%d) -> Token 0
rest _ _ x = x

type family Blocks (x :: Nat) (d :: Nat) :: Nat where
  Blocks n 0 = 0
  Blocks n (k+1) = (n+k)/(k+1)

blocks :: Token (Blocks 17 4) -> Token 5
blocks x = x
offset :: Token n -> Token d -> Token ((n/(d+1))*(d+1)+n%(d+1))
offset x _ = x

four :: Token 4
four = T 4
sample :: Token 17
sample = T 17

main :: IO ()
main = do
  printInt (safe four sample)
  printInt (value (offset sample four))
  printInt (value (restore four sample))
  printInt (value (blocks (T 5)))
