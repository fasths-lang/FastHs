module Main where
import Data.Sized

data Rose a = Leaf a | Fork (Rose (Maybe a))
data Nest a = Tip a | Deep (Nest [a])
data Bush a = Empty | More a (Bush (Bush a))
newtype Tag (x :: Rose Nat) = T Int
newtype Nested (x :: Nest Nat) = N Int
newtype Forest (b :: Bush Nat) = B Int

type family Extract (t :: Rose Nat) :: Nat where
  Extract (Leaf n) = n
  Extract (Fork (Leaf Nothing)) = 0
  Extract (Fork (Leaf (Just n))) = n
  Extract (Fork (Fork x)) = 2

type family Head (t :: Nest Nat) :: Nat where
  Head (Tip x) = x
  Head (Deep (Tip [])) = 0
  Head (Deep (Tip (x:xs))) = x
  Head (Deep (Deep y)) = 2

rose :: Tag (Fork (Fork (Leaf (Just (Just n))))) -> Tag (Fork (Fork (Leaf (Just (Just (n+0))))))
rose x = x
nest :: Nested (Deep (Deep (Tip [[1],[2]]))) -> Nested (Deep (Deep (Tip [[1],[2]])))
nest x = x
bush :: Forest (More 1 (More (More 2 Empty) Empty)) -> Forest (More 1 (More (More (2+0) Empty) Empty))
bush x = x
through :: Vec (Extract (Fork (Leaf (Just 3)))) Int -> Vec (Head (Deep (Tip [3,2]))) Int
through x = x

main :: IO ()
main = withRegion 65536 $ printInt (index (through (tabulate 3 finInt)) (fin 3 2))
