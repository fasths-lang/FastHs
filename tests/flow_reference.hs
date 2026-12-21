module Main where

import qualified Data.Matrix as M
import Data.Complex
import qualified Data.Vector as V
import qualified Numeric.Schur as H
import qualified Numeric.Sparse as S
import Control.Monad (replicateM)

get :: Maybe a -> a
get Nothing = panic "reference domain"
get (Just x) = x

readBlock :: Int -> IO [Double]
readBlock n =
  if n <= 64 then replicateM n readDouble
  else do
    xs <- replicateM 64 readDouble
    ys <- readBlock (n-64)
    return (xs ++ ys)

writeMatrix :: M.Matrix -> IO ()
writeMatrix a =
  let n = M.rows a
      row i j = if j == n then return () else printDouble (M.at a i j) >> row i (j+1)
      go i = if i == n then return () else row i 0 >> go (i+1)
  in go 0

dense :: IO ()
dense = do
  n <- readInt
  xs <- readBlock (n*n)
  let v = V.fromList xs
      a = M.generate n n (\i j -> v V.! (i*n+j))
      (u,h) = get (H.hessenberg a)
      (q,t) = get (H.realSchur a 1.0e-14 (128*n))
      vals = get (H.eigenvalues a 1.0e-14 (128*n))
  writeMatrix u
  writeMatrix h
  writeMatrix q
  writeMatrix t
  mapM_ (\z -> printDouble (realPart z) >> printDouble (imagPart z)) vals

readIndices :: Int -> IO [Int]
readIndices n =
  if n <= 64 then replicateM n readInt
  else do
    xs <- replicateM 64 readInt
    ys <- readIndices (n-64)
    return (xs ++ ys)

system :: IO ()
system = do
  mode <- readInt
  n <- readInt
  z <- readInt
  p <- readIndices (n+1)
  q <- readIndices z
  v <- readBlock z
  rhs <- readBlock n
  let a = get (S.fromCSR n n p q v)
      emit xs = mapM_ printDouble xs
  if mode == 0 then do
    let f = get (S.factorLDL a (n*n))
    printInt (S.factorNNZ f)
    emit (get (S.solveLDL f rhs))
    emit (get (S.solveLDL f (reverse rhs)))
    emit (get (S.conjugateGradient a rhs 1.0e-10 (4*n)))
    emit (get (S.jacobiCG a rhs 1.0e-10 (4*n)))
  else emit (get (S.bicgstab a rhs 1.0e-10 (4*n)))

loop :: Int -> IO () -> IO ()
loop k act = if k == 0 then return () else withRegion 67108864 act >> loop (k-1) act

main :: IO ()
main = do
  k <- readInt
  loop k dense
  l <- readInt
  loop l system
