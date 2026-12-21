module Main where
import Data.Sized
import qualified Data.Sized as S

both :: (forall (n :: Nat). Vec n Int -> Vec n Int) -> Vec 2 Int -> Vec 3 Int -> Int
both f a b = index (f a) (fin 2 1) + index (f b) (fin 3 2)

twice :: (forall (k :: Nat). (forall (n :: Nat). Vec n Int -> Vec n Int) -> Vec k Int -> Vec k Int) -> Vec 2 Int -> Vec 3 Int -> Int
twice f x y =
  let plus v = S.map (+1) v
  in first (f plus x) + first (f plus y)

repeat2 :: (forall (n :: Nat). Vec n Int -> Vec n Int) -> Vec k Int -> Vec k Int
repeat2 f x = f (f x)

run :: Int -> Vec 2 Int -> Vec 3 Int -> Int
run amount x y =
  let bump v = S.map (+amount) v
      loop :: forall (n :: Nat) a. Int -> Vec n a -> Vec n a
      loop i v = if i <= 0 then v else loop (i-1) v
      f :: Int -> Vec k Int -> Vec k Int
      f i xs = if i <= 0 then xs else g (i-1) (bump xs)
      g :: Int -> Vec m Int -> Vec m Int
      g i xs = if i <= 0 then xs else f (i-1) (bump xs)
  in both bump (loop 3 x) (loop 1 y) + both (f 2) x y

main :: IO ()
main = withRegion 65536 $ do
  let x = tabulate 2 finInt
      y = tabulate 3 finInt
  printInt (run 2 x y)
  printInt (twice repeat2 x y)
