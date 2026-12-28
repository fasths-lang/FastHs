module Main where
import FastPrelude
import System.Environment (getArgs)
import qualified Data.Map as M
import qualified Data.IntMap as I
import qualified Data.Set as S
import qualified Data.List as L

data Expr = Leaf Int | Group [Expr] deriving Eq
data Tree a = End | Fork (Tree a) a (Tree a) deriving Eq
data Stop = Stop
instance Eq Stop where
  _ == _ = panic "late comparison"

nest :: Int -> Expr -> Expr
nest n e = if n == 0 then e else nest (n-1) (Group [e])

check :: Bool -> IO ()
check ok = if ok then putStrLn "ok" else panic "failed stdlib check"

main :: IO ()
main = withRegion 67108864 $ do
  args <- getArgs
  let n = length args
      m = M.insert (2 :: Int) 20 (M.insert 1 10 M.empty)
      a = Group [Leaf n, Group [Leaf (n+1)]]
      b = Group [Leaf n, Group [Leaf (n+1)]]
  check (M.foldrWithKey (\k v s -> s+k+v) 0 m == 33)
  check (a == b && a /= Group [Leaf n] && a /= Group [Leaf n,Group [Leaf n]])
  check (nest 2000 a == nest 2000 b && nest 2000 a /= nest 2000 (Leaf n))
  check (Fork End Stop End /= Fork (Fork End Stop End) Stop End)
  let t = Fork End n (Fork End (n+1) End)
  check (t == t && t /= Fork End n (Fork End n End))
  let p = I.fromList [(i,i*2) | i <- [1..1000]]
      q = I.mapWithKey (+) (I.adjust (+1) 123 (I.delete 500 p))
      r = I.intersection p q
  check (I.size q == 999 && I.lookup 123 q == Just 370 && I.lookup 500 p == Just 1000)
  check (I.size r == 999 && I.lookup 123 r == Just 246 && I.keys (I.difference p q) == [500])
  check (I.foldlWithKey (\acc k _ -> k:acc) [] (I.union p q) == reverse [1..1000])
  check (S.toList (S.union (S.fromList [3,1]) (S.fromList [2,1])) == [1,2,3])
  check (L.sort (reverse [1..300]) == [1..300] &&
         L.sortOn fst [(2,0),(1,1),(2,2)] == [(1,1),(2,0),(2,2)])
  let x = fromInt 1000000000000 :: Integer
      y = fromInt 1000000001 :: Integer
  check (fromEnum (quot x 37) == 27027027027 && quotRem x y == (999,999999001))
  let try x = if x == 11 then Left x else if x == 12 then panic "past failure" else Right (x+1)
      maybeInc x = if x == 11 then Nothing else if x == 12 then panic "past failure" else Just (x+1)
  check (mapM try [1..12] == Left 11 && mapM try [1..10] == Right [2..11])
  check (mapM maybeInc [1..12] == Nothing && mapM maybeInc [1..10] == Just [2..11])
