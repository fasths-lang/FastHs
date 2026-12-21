module Main where
import Data.Sized
import qualified Data.Sized as S

both :: (forall (n :: Nat). Vec n Int -> Vec n Int) -> Vec 2 Int -> Vec 3 Int -> Int
both f xs ys = index (f xs) (fin 2 1) + index (f ys) (fin 3 2)

inc :: Vec n Int -> Vec n Int
inc v = S.map (+1) v

run :: Int -> Vec 2 Int -> Vec 3 Int -> Int
run amount x y =
  let bump :: forall (n :: Nat). Vec n Int -> Vec n Int
      bump v = S.map (+amount) v
      keep :: forall (k :: Nat) a. Vec k a -> Vec k a
      keep v = v
      same a = a
  in both bump (keep x) (same (keep y))

viaWhere :: Vec 2 Int -> Vec 3 Int -> Int
viaWhere x y = first (keep x) + first (keep y)
  where
    keep :: Vec k Int -> Vec k Int
    keep v = v

main :: IO ()
main = withRegion 65536 $ do
  let x = tabulate 2 finInt
      y = tabulate 3 finInt
  printInt (run 2 x y)
  printInt (both inc x y)
  printInt (both (\v -> v) x y)
  printInt (viaWhere x y)
