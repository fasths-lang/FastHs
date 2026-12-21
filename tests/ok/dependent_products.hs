module Main where
import Data.Sized

type family Square (n :: Nat) :: Nat where
  Square n = n * n

newtype Token (n :: Nat) = T Int

distribute :: Token ((n + 1) * m) -> Token (m*n + m)
distribute t = t

small :: (n <= 2) => Token n -> Token (n*n*n + 2*n) -> Token (3*Square n)
small _ t = t

area :: (m >= 1, n >= 1) => Token m -> Token n -> Vec (m*n) Int -> Int
area _ _ xs = first xs

grow :: (k <= m) => Token m -> Token n -> Token k -> Vec (n*m) Int -> Vec (k*n) Int -> Int
grow _ _ _ x y = compareArea x y

compareArea :: (b <= a) => Vec a Int -> Vec b Int -> Int
compareArea x y = sizeInt (sizeOf x) - sizeInt (sizeOf y)

input :: Token 2
input = T 2
width :: Token 3
width = T 3
total :: Token 12
total = T 12
value :: Token n -> Int
value (T n) = n

main :: IO ()
main = withRegion 65536 $ do
  printInt (value (small input total))
  printInt (area input width (tabulate 6 finInt))
  printInt (grow width input input (tabulate 6 finInt) (tabulate 4 finInt))
