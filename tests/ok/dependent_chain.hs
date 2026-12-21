module Main where

data Chain (n :: Nat) a where
  Nil :: forall a. Chain 0 a
  Cons :: forall (k :: Nat) a. a -> Chain k a -> Chain (k + 1) a

headC :: forall (n :: Nat) a. Chain (n + 1) a -> a
headC (Cons x _) = x

appendC :: forall (m :: Nat) (n :: Nat) a.
           Chain m a -> Chain n a -> Chain (m + n) a
appendC Nil ys = ys
appendC (Cons x xs) ys = Cons x (appendC xs ys)

twice :: Chain n Int -> Chain (2 * n) Int
twice xs = appendC xs xs

-- Index arithmetic is over mathematical Nat, independent of machine Size.
wide :: Chain (9223372036854775807 + 1) a -> Chain 9223372036854775808 a
wide xs = xs

total :: Chain n Int -> Int
total Nil = 0
total (Cons x xs) = x + total xs

main :: IO ()
main = withRegion 262144 $ do
  let xs = Cons 3 (Cons 4 Nil)
      ys = Cons 5 Nil
  printInt (headC xs)
  printInt (total (appendC xs ys))
  printInt (total (twice xs))
