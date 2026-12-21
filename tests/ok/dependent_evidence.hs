module Main where
import Data.Sized
import qualified Data.Sized as S
import qualified Data.Vector as V

inspect :: Vec n Int -> Int
inspect xs = if eqSize (sizeOf xs) 0 then 0 else first xs

twice :: Vec n Int -> Vec (n*2) Int
twice xs = S.replicate (sizeOf xs * 2) 3

nonempty :: Vec n Int -> Vec m Int -> Int
nonempty xs ys =
  if leSize (sizeOf xs) (sizeOf ys) && not (eqSize (sizeOf ys) (sizeOf xs))
  then first ys else 0

-- Only the projection of the joint constraints bounds n by 1000..1001.
newtype T (n :: Nat) = T Int
project :: (2000 <= n + m, n + m <= 2002, n == m) => T n -> T m -> T (n*n+1001000) -> T (2001*n)
project _ _ v = v

main :: IO ()
main = withRegion 65536 $ do
  let empty = tabulate 0 finInt
      ys = tabulate 2 finInt
  printInt (inspect (S.append empty empty))
  case fromVector 3 (V.fromList (reverse [1,2,3])) of
    Just xs -> do
      let zs = S.append xs ys
      printInt (inspect (S.append empty xs))
      printInt (nonempty ys (S.append xs empty))
      printInt (nonempty xs xs)
      printInt (index zs (fin 5 4))
      printInt (sumInt zs)
      printInt (sizeInt (sizeOf (twice xs)))
    Nothing -> printInt (-1)
