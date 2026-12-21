module Main where
import Data.Sized
import qualified Data.Sized as S

inc2 :: Vec 2 Int -> Vec 2 Int
inc2 x =
  let loop i xs = if i == 0 then xs else loop (i-1) (S.map (+1) xs)
  in loop 2 x

run :: Vec 2 Int -> Vec 3 Int -> Int
run x y =
  let f k a = if k <= 0 then a else g (k-1) (S.map (+1) a)
      g k a = if k <= 0 then a else f (k-1) (S.map (+1) a)
      apply h a = h (h a)
      both h = index (h x) (fin 2 1) + index (h y) (fin 3 2)
  in both (f 2) + first (apply (g 1) y) + both (\xs -> S.map (+1) xs)

main :: IO ()
main = withRegion 65536 $ do
  let a = tabulate 2 finInt
      b = tabulate 3 finInt
  printInt (first (inc2 a))
  printInt (run a b)
