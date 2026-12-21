module Main where

import Numeric.Stable
import Numeric.Analysis
import qualified Numeric.Statistics as S
import Numeric.Distribution
import Numeric.Signal
import qualified Math.Combinatorics as C
import qualified Math.Polynomial as P
import qualified Numeric.Optimization as O
import qualified Numeric.LinearAlgebra as L
import Data.Complex (Complex((:+)),realPart,imagPart)
import qualified Data.Matrix as M
import Crypto.Random (mkStdGen)

close :: Double -> Double -> Bool
close x y = abs (x-y) <= 1.0e-10 * max 1 (abs y)

near :: Maybe Double -> Double -> Bool
near (Just x) y = close x y
near _ _ = False

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "science test"

main :: IO ()
main = withRegion (32*1024*1024) $ do
  check (compensatedSum [1.0e16,1,-1.0e16] == 1 && close (norm2 [3,4]) 5 &&
         close (hypot 3.0e200 4.0e200) 5.0e200 && near (logSumExp [1000,1000]) (1000+log 2))
  check (log1p 1.0e-20 == 1.0e-20 && expm1 1.0e-20 == 1.0e-20 && not (finite (log1p (-1))))
  let f x = x*x-2
  check (near (bisect f 1 2 1.0e-12 64) (sqrt 2) && near (newton f (\x -> 2*x) 1 1.0e-13 12) (sqrt 2) &&
         bisect f 3 4 0.01 10 == Nothing && newton f (\_ -> 0) 1 0.1 1 == Nothing)
  check (near (simpson (\x -> x*x*x) 0 2 4) 4 && simpson sin 0 1 3 == Nothing &&
         near (derivative sin 0 1.0e-5) 1 && near (integrateRK4 (\_ y -> y) 0 1 1 128) (exp 1))
  check (near (interpolate [(0,3),(1,2),(3,0)] 2) 1 && interpolate [(0,1),(0,2)] 0 == Nothing &&
         polynomial [1,2,3] 2 == 11)
  let ms = S.merge (S.moments [1,2]) (S.moments [3,4])
  check (S.count ms == 4 && S.average ms == Just 2.5 && S.populationVariance ms == Just 1.25 &&
         near (S.sampleVariance ms) (5/3) && S.mean [] == Nothing && S.variance [7] == Nothing)
  check (near (S.stddev [1,2,3]) 1 && near (S.covariance [1,2,3] [6,4,2]) (-2) &&
         near (S.correlation [1,2,3] [6,4,2]) (-1) && S.correlation [1,1] [2,3] == Nothing &&
         S.linearFit [1,2,3] [6,4,2] == Just (8,-2))
  check (near (S.median [5,1,3,2]) 2.5 && near (S.quantile 0.25 [1,2,3,4]) 1.75 &&
         near (S.weightedMean [(15,2),(9,1)]) 13 && S.weightedMean [(0,-1)] == Nothing)
  check (close (normalCDF 1) 0.841344746068543 && close (normalSurvival 8 * 1.0e16) 6.22096057427178 &&
         near (normalQuantile 0.975) 1.95996398454005 && normalQuantile 0 == Nothing &&
         near (poissonPMF 2 3) 0.18044704431548 && near (exponentialCDF 2 1) (1-exp (-2)))
  let g = mkStdGen 12
      (u,g1) = uniformOpen g
      ((p,q),g2) = normalPair g1
  check (u > 0 && u < 1 && finite p && finite q && g1 /= g2 && normalPair g1 == ((p,q),g2))
  let signal = [1 :+ 0,2 :+ 0,3 :+ 0,4 :+ 0]
  check (case fft signal of
    Just ys -> close (realPart (head ys)) 10 && close (imagPart (ys !! 1)) 2 &&
      (case ifft ys of
        Just xs -> and (zipWith (\x y -> close (realPart x) (realPart y) && close (imagPart x) 0) xs signal)
        _ -> False)
    _ -> False)
  check (fft (tail signal) == Nothing && convolve [1,2,3] [2,1] == [2,5,8,3] && hann 3 == [0,1,0])
  check (L.dot [2,3] [5,1] == Just 13 && L.dot [2] [] == Nothing)
  let a = M.generate 2 2 (\i j -> if i == 0 then fromIntegral j else fromIntegral (2+j))
      b = L.identity 2
      bad = M.generate 2 2 (\_ _ -> 1)
  check (L.toRows (L.transpose a) == [[0,2],[1,3]] && L.matVec a [2,1] == Just [1,7] &&
         L.trace (L.scale 2 a) == Just 6 && fmap L.toRows (L.add a b) == Just [[1,1],[2,4]])
  check (L.solve a [1,7] == Just [2,1] && L.determinant a == Just (-2) &&
         L.solve bad [1,1] == Nothing && L.determinant bad == Just 0 &&
         (case L.inverse a of
           Just inv -> L.toRows (M.multiply a inv) == L.toRows b
           _ -> False))
  check (case L.fromRows [[4,2],[2,10]] of
    Just sym -> fmap L.toRows (L.cholesky sym) == Just [[2,0],[1,3]]
    _ -> False)
  check (case (L.fromRows [[1],[2,3]],L.cholesky bad) of
    (Nothing,Nothing) -> True
    _ -> False)
  check (C.factorial 21 == Just 51090942171709440000 && C.choose 50 25 == Just 126410606437752 &&
         C.arrangements 6 3 == Just 120 && C.fibonacci 100 == Just 354224848179261915075 &&
         C.catalan 10 == Just 16796 && C.choose 5 6 == Just 0 && C.factorial (-1) == Nothing)
  check (P.evaluate [2,0,-1] 3 == 17 && P.differentiate [2,3,4] == [4,3] &&
         P.integrate [4,3] 4 == [2,3,4] && P.multiply [1,2] [1,-2] == [1,0,-4] &&
         P.realRoots 1 0 1 == Just [] && P.realRoots 1 2 1 == Just [-1] &&
         (case P.realRoots 1 (-1.0e10) 1 of
           Just [u,v] -> close (u*1.0e10) 1 && close v 1.0e10
           _ -> False))
  check (near (fmap fst (O.minimize (\x -> (x-2)*(x-2)) (-5) 7 1.0e-12 100)) 2 &&
         O.maximize (\x -> x) 0 1 1.0e-9 70 == Just (1,1) &&
         O.gradientDescent (map (*2)) [4,3] 0.5 1.0e-9 5 == Just [0,0])
