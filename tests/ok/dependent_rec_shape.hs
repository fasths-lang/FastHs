module Main where
import Data.Sized
import qualified Data.Sized as S

nonempty :: (0<n) => Vec n Int -> Vec n Int
nonempty x = x
guarded :: Vec n Int -> Vec n Int
guarded x =
  let loop i v = if ltSize 0 (sizeOf v) then nonempty v else if i == 0 then v else loop (i-1) v
  in loop 3 x

pair :: Vec n Int -> Vec m Int -> Vec (n+m) Int
pair x y =
  let swap i u v = if i <= 0 then append u v else swap (i-1) v u
  in swap 1 x y

duplicate :: Vec n a -> Vec (2*n) a
duplicate v = append v v
run :: Vec 2 Int -> Vec 3 Int -> Int
run x y =
  let twice i v = if i > 0 then twice (i-1) (S.map (+1) v) else duplicate v
      firstFour :: Vec 4 Int -> Int
      firstFour v = first v
  in firstFour (twice 2 x) + index (twice 3 y) (fin 6 5)

main :: IO ()
main = withRegion 65536 $ do
  let x = tabulate 2 finInt
      y = tabulate 3 (\i -> finInt i + 3)
  printInt (index (pair x y) (fin 5 2))
  printInt (run x y)
  printInt (first (guarded y))
  printInt (sizeInt (sizeOf (guarded (tabulate 0 finInt))))
