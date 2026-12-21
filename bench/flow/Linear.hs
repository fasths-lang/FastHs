module Main where

import qualified Numeric.Schur as H
import qualified Numeric.Sparse as S
import qualified Numeric.LinearAlgebra as L
import qualified Data.Matrix as M
import qualified Data.Vector as V
import System.Time (getMonotonicNs)

get :: Maybe a -> a
get Nothing = panic "linear driver"
get (Just a) = a

makeMatrix :: Int -> Bool -> S.CSR
makeMatrix n general =
  let p = V.generate (n+1) (\i -> if i == 0 then 0 else if i == n then 3*n-2 else 3*i-1)
      q = V.generate (3*n-2) (\j -> quot (j+1) 3 + rem (j+1) 3 - 1)
      v = V.generate (3*n-2) (\j -> if rem j 3 == 0 then 4 else if general && rem j 3 == 1 then -0.5 else -1)
  in get (S.fromCSR n n (V.toList p) (V.toList q) (V.toList v))

-- Five-point stencil in natural order. The row prefix subtracts
-- one absent neighbour at each boundary already traversed.
grid :: Int -> Int -> S.CSR
grid n w =
  let count = 5*n-4*w
      p = V.generate (n+1) (\i -> 5*i-min w i-max 0 (i-n+w)-quot (i+w-1) w-quot i w)
      row t l r = if l+1 == r then l
                  else let k = quot (l+r) 2
                       in if t < p V.! k then row t l k else row t k r
      col t =
        let i = row t 0 n
            k = t-p V.! i
            center = (if i >= w then 1 else 0) + (if rem i w > 0 then 1 else 0)
        in if k == center then i
           else if k == 0 && i >= w then i-w
           else if k < center then i-1
           else if k == center+1 && rem (i+1) w /= 0 then i+1
           else i+w
      q = V.generate count col
      v = V.generate count (\t -> if q V.! t == row t 0 n then 5 else -1)
  in get (S.fromCSR n n (V.toList p) (V.toList q) (V.toList v))

check :: S.CSR -> [Double] -> [Double] -> Double
check a b x =
  let y = get (S.multiplyVector a (V.fromList x))
      t = V.fromList b
      go i s = if i == V.length y then sqrt s
               else let v = y V.! i - t V.! i in go (i+1) (s+v*v)
  in go 0 0

checksum :: [Double] -> Double
checksum x =
  let v = V.fromList x
      go i s = if i == V.length v then s else go (i+1) (s + v V.! i * fromIntegral (1+rem i 37))
  in go 0 0

onceSparse :: Int -> S.CSR -> [Double] -> IO ()
onceSparse task a b = withRegion 67108864 $ do
  start <- getMonotonicNs
  if task == 1 || task == 4 then do
    let f = get (S.factorLDL a (if task == 1 then S.rows a-1 else S.rows a*64))
    middle <- getMonotonicNs
    let x = get (S.solveLDL f b)
    end <- getMonotonicNs
    printInt (middle-start)
    printInt (end-middle)
    printDouble (check a b x)
    printDouble (checksum x)
  else do
    let x = if task == 2 then get (S.conjugateGradient a b 1.0e-8 128)
            else get (S.bicgstab a b 1.0e-8 128)
    end <- getMonotonicNs
    printInt (end-start)
    printInt 0
    printDouble (check a b x)
    printDouble (checksum x)

onceSchur :: M.Matrix -> IO ()
onceSchur a = withRegion 67108864 $ do
  start <- getMonotonicNs
  let n = M.rows a
      (q,t) = get (H.realSchur a 1.0e-14 (128*n))
  end <- getMonotonicNs
  let z = M.multiply (M.multiply q t) (L.transpose q)
      go i j s = if i == n then sqrt s else if j == n then go (i+1) 0 s
                 else let e = M.at z i j - M.at a i j in go i (j+1) (s+e*e)
  printInt (end-start)
  printInt 0
  printDouble (go 0 0 0)
  printDouble (get (L.trace t))

main :: IO ()
main = withRegion 134217728 $ do
  task <- readInt
  n <- readInt
  if task < 0 || task > 4 || (task == 4 && n /= 1024 && n /= 4096) || n <= 0 || n > 262144 || (task == 0 && n > 512) then panic "size"
  else if task == 0 then do
    let a = M.generate n n (\i j -> fromIntegral (rem (i*j*19 + 971*i + 523*j + j*j*11) 4093)/2048-1)
    mapM_ (\_ -> onceSchur a) [1..6]
  else do
    let a = if task == 4 then grid n (if n == 1024 then 32 else 64) else makeMatrix n (task == 3)
        b = V.toList (V.generate n (\i -> 1+fromIntegral (rem i 19)/32))
    mapM_ (\_ -> onceSparse task a b) [1..6]
