module Main where

import Control.Monad (replicateM)
import qualified Numeric.Stable as N
import qualified Numeric.Quadrature as Q
import qualified Statistics.Sample as S

emit :: Double -> IO ()
emit x = printInt (f64ToBits x)

scalar :: Int -> Double -> Double
scalar 0 _ = 1
scalar n x = scalar (n-1) x*x

number :: IO Double
number = do
  b <- readInt
  return (f64FromBits b)

run :: Int -> IO ()
run 0 = return ()
run k = do
  op <- readInt
  if op == 0 then do
    x <- number
    emit (N.expm1 x)
  else if op == 1 then do
    i <- readInt
    emit (Q.gauss8 (scalar i) (-1) 1)
  else if op == 2 then do
    n <- readInt
    xs <- replicateM n number
    emit (N.compensatedSum xs)
    case S.meanVar xs of
      Nothing -> printInt 0
      Just (m,v) -> do
        printInt 1
        emit m
        emit v
  else do
    a <- number
    b <- number
    emit (N.hypot a b)
  run (k-1)

main :: IO ()
main = withRegion 134217728 (readInt >>= run)
