module Main where
import Data.Sized
import qualified Data.Sized as S
import qualified Data.Matrix.Sized as M

rowIds :: M.Mat m n -> Vec m Int
rowIds a = tabulate (M.rows a) finInt

weights :: M.Mat m n -> Vec n Double
weights a = S.replicate (M.columns a) 3.0

run :: M.Mat m n -> Vec m Double
run a = M.mulVec a (weights a)

main :: IO ()
main = withRegion 65536 $ do
  case M.generate 2 3 (\i j -> if i == 0 then 1.0 else 2.0) of
    Just a -> do
      printInt (sizeInt (sizeOf (rowIds a)))
      let xs = run a
      printInt (if first xs == 9.0 && index xs (fin 2 1) == 18.0 then 18 else -1)
    Nothing -> printInt (-1)
  case M.generate 2 0 (\i j -> 1.0) of
    Just a -> printInt (if first (run a) == 0.0 then 0 else -1)
    Nothing -> printInt (-1)
  case M.generate 0 2 (\i j -> 1.0) of
    Just a -> printInt (sizeInt (sizeOf (run a)))
    Nothing -> printInt (-1)
