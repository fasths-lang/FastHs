module Main where

import qualified Numeric.Sparse as S
import qualified Numeric.SVD as D
import qualified Data.Vector as V
import qualified Data.Matrix as M
import qualified Numeric.LinearAlgebra as L

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "advanced matrix test"

missing :: Maybe a -> Bool
missing Nothing = True
missing _ = False

require :: Maybe a -> a
require Nothing = panic "unexpected rejection"
require (Just x) = x

close :: [Double] -> [Double] -> Bool
close a b = length a == length b && and (zipWith (\x y -> abs (x-y) < 1.0e-10) a b)

same :: M.Matrix -> M.Matrix -> Bool
same a b = M.rows a == M.rows b && M.columns a == M.columns b &&
           close (concat (L.toRows a)) (concat (L.toRows b))

valid :: M.Matrix -> Bool
valid a =
  let (u,s,vt) = require (D.svd a 1.0e-13 60)
      n = length s
      diag = M.generate n n (\i j -> if i == j then s !! j else 0)
  in same (M.multiply (M.multiply u diag) vt) a &&
     same (M.multiply (L.transpose u) u) (L.identity n) &&
     same (M.multiply vt (L.transpose vt)) (L.identity n) &&
     last s >= 0 && and (zipWith (>=) s (tail s))

main :: IO ()
main = withRegion 67108864 $ do
  let a = require (S.fromTriples 3 3 [(2,2,1),(1,0,1),(0,1,1),(0,0,2),(1,1,3),(0,0,2),(2,1,4),(2,1,-4)])
      b = require (S.fromCSR 3 2 [0,2,2,3] [0,1,1] [2,1,-1])
  check (S.stored a == 5 && S.rows a == 3 && S.columns b == 2 &&
         S.toTriples (require (S.transpose b)) == [(0,0,2),(1,0,1),(1,2,-1)])
  check (V.toList (require (S.multiplyVector b (V.fromList [2,5]))) == [9,0,-5] &&
         L.toRows (require (S.multiplyDense b (L.identity 2))) == [[2,1],[0,0],[0,-1]])
  check (close (require (S.conjugateGradient a [6,7,3] 1.0e-10 4)) [1,2,3] &&
         missing (S.conjugateGradient a [6,7,3] 1.0e-10 1))
  check (missing (S.fromCSR 2 2 [0,3,1] [1] [1]) && missing (S.fromCSR 1 2 [0,2] [1,1] [1,1]) &&
         missing (S.fromTriples 2 2 [(0,2,1)]) && missing (S.multiplyDense b (L.identity 1)))
  let m = require (L.fromRows [[1,2],[3,4],[5,6]])
      z = M.generate 3 2 (\_ _ -> 0)
      rank = require (L.fromRows [[1,1],[2,2],[3,3]])
  check (valid m && valid (L.transpose m) && valid z && valid rank)
  check (close (require (D.leastSquares m [5,11,17] 1.0e-12)) [1,2] &&
         close (require (D.leastSquares rank [2,4,6] 1.0e-12)) [1,1])
  check (missing (D.svd m 1.0e-13 0) && missing (D.svd m 0 3) &&
         missing (D.svd (M.generate 1 1 (\_ _ -> 0/0)) 0.01 2))
  let (_,s,_) = require (D.svd (require (L.fromRows [[1.0e200,0],[0,1.0e-200]])) 1.0e-12 3)
  check (s == [1.0e200,1.0e-200])
  let many = 2049
      ps = V.toList (V.generate (many+1) (\i -> 9*i))
      js = V.toList (V.generate (9*many) (\i -> quot i 9+rem i 9+1))
      band = require (S.fromCSR many (many+9) ps js (V.toList (V.replicate (9*many) 1)))
      xs = V.generate (many+9) fromIntegral
      r = require (S.multiplyVector band xs)
  check (V.length r == many && r V.! 0 == 45 && r V.! 1 == 54 && r V.! (many-1) == 18477)
  let gaps = require (S.fromCSR 2 4 [0,2,4] [0,2,1,3] [1,1,2,3])
      empty = require (S.fromCSR 0 0 [0] [] [])
  check (V.toList (require (S.multiplyVector gaps (V.fromList [1,2,4,8]))) == [5,28] &&
         V.length (require (S.multiplyVector empty (V.fromList []))) == 0 &&
         missing (S.multiplyVector band (V.fromList [])) &&
         missing (S.fromCSR 1 1 [0,1] [-1] [1]))
