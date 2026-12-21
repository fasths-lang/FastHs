module Main where

import qualified Data.Matrix as M
import Numeric.AutoDiff
import Numeric.Quadrature
import qualified Numeric.SVD as SVD
import qualified Numeric.Sparse as CSR
import qualified Data.Vector as V
import Finance.Exotic
import Finance.Options (Side(..))
import System.Time (getMonotonicNs)

-- Accumulate every scalar result. Use a runtime-dependent argument per call.
series :: (Double -> Double) -> Int -> Double
series f n =
  let go i s = if i == n then s else go (i+1) (s+f (0.25+fromIntegral (andI i 1023)/2048))
  in go 0 0

value :: Int -> Int -> Double
value task n =
  if task == 0 then sumDerivatives (\x -> x/(constant 1+x*x)) (\i -> 0.25+fromIntegral (andI i 1023)/2048) n
  else if task == 8 then sumDerivatives (\x -> divideDirect x (constant 1+x*x)) (\i -> 0.25+fromIntegral (andI i 1023)/2048) n
  else if task == 1 then series (gauss8 (\x -> 1/(1+x*x)) 0) n
  else if task == 5 then
    let slice = require (prepareAsian (require (contract 100 100 1 0.05 0.015 0.25)))
    in series (\x -> require (asianAt Call slice (80+40*x))) n
  else series (\x -> case integrate (\t -> 1/(1+t*t)) 0 x 1.0e-12 255 of
                Just z -> z
                Nothing -> panic "quadrature did not converge") n

checksum :: M.Matrix -> Double
checksum a =
  let m = M.rows a
      n = M.columns a
      go i j s = if i == m then s else if j == n then go (i+1) 0 s
                 else let x = M.at a i j in go i (j+1) (s+x*x)
  in go 0 0 0

require :: Maybe a -> a
require Nothing = panic "unexpected failure"
require (Just y) = y

sparse :: Int -> IO ()
sparse n = do
  let offsets = V.toList (V.generate (n+1) (\i -> 5*i))
      cols = V.toList (V.generate (n*5) (\i -> quot i 5+rem i 5))
      vals = V.toList (V.generate (n*5) (\i -> fromIntegral (rem (i*7) 61-30)/32))
      x = V.generate (n+4) (\i -> fromIntegral (rem (13*i) 97)/128)
      a = require (CSR.fromCSR n (n+4) offsets cols vals)
  t <- getMonotonicNs
  let y = require (CSR.multiplyVector a x)
  u <- getMonotonicNs
  printInt (u-t)
  printDouble (V.foldl (\s z -> s+z*z) 0 y)

decompose :: Int -> IO ()
decompose n = do
  let a = M.generate (2*n) n (\i j -> fromIntegral (rem (31*i+7*j+i*j) 257-128)/128)
  t <- getMonotonicNs
  let (u,s,vt) = require (SVD.svd a 1.0e-13 96)
  z <- getMonotonicNs
  printInt (z-t)
  printDouble (checksum u+checksum vt+sum s)

one :: Int -> Int -> IO ()
one task n = withRegion 268435456 $ do
  if task == 6 then sparse n
  else if task == 7 then decompose n
  else if task == 3 || task == 4 then do
    let a = M.generate n n (\i j -> fromIntegral (rem (31*i+7*j+i*j) 257-128)/128)
        b = M.generate n n (\i j -> fromIntegral (rem (13*i+19*j+i*j) 251-125)/128)
    t <- getMonotonicNs
    let c = if task == 3 then M.multiplyNative a b else M.multiplyFast a b
    u <- getMonotonicNs
    printInt (u-t)
    printDouble (checksum c)
  else do
    t <- getMonotonicNs
    let x = value task n
    u <- getMonotonicNs
    printInt (u-t)
    printDouble x

main :: IO ()
main = do
  task <- readInt
  n <- readInt
  if n <= 0 || task < 0 || task > 8 ||
     ((task == 3 || task == 4) && n > 2000) || (task == 6 && n > 1000000) ||
     (task == 7 && n > 256) then panic "invalid size"
  else one task n >> one task n
