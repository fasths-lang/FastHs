module Main where
import Math.Special
import Math.Geometry
import Numeric.Regression
import qualified Data.Tensor as T
import qualified Numeric.LinearAlgebra as L
import Data.Maybe (isNothing)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "tensor check"

get :: Maybe a -> a
get (Just x) = x
get _ = panic "missing result"

close :: Double -> Double -> Bool
close x y = abs (x-y) < 1.0e-11

main :: IO ()
main = withRegion 16777216 $ do
  let t = get (T.fromList [2,3] [0..5])
      s = get (T.generate [3] (\i -> 10*head i))
      b = get (T.zipWithBroadcast (+) t s)
  check (T.at b [1,2] == Just 25 && T.at b [1,3] == Nothing &&
         T.values (get (T.permute [1,0] b)) == [0,3,11,14,22,25] &&
         T.values (get (T.reduce (+) 0 1 b)) == [33,42])
  check (T.shape (get (T.reshape [1,6] t)) == [1,6] && isNothing (T.permute [1,1] t) &&
         T.values (get (T.slice [0,1] [2,2] t)) == [1,2,4,5] &&
         isNothing (T.fromList [maxBound,2] [1 :: Int]) &&
         T.values (get (T.reduce (+) 1 1 (get (T.fromList [2,0] ([] :: [Int]))))) == [1,1])
  check (close (get (gamma 0.5)) (sqrt pi) && close (get (beta 2 3)) (1/12) &&
         close (get (logBeta 1 1.0e18)) (negate (log 1.0e18)) &&
         close (get (logBeta 12 15)) (log (get (gamma 12)*get (gamma 15)/get (gamma 27))) &&
         close (get (gammaP 1 0.5)) (1-exp (-0.5)) && close (get (gammaQ 2 7)) (8*exp (-7)) &&
         isNothing (gammaP (-1) 1))
  check (close (erfc 1) 0.15729920705028513 && isNothing (erfInv 1) &&
         all (\x -> close (get (erfInv (erf x))) x) [-2.0,-0.04,0,0.4,1.5])
  let box = get (hull [(0,1),(0,0),(1,1),(1,0),(0.5,0.5),(1,1)])
  check (length box == 4 && signedArea box == 1 && centroid box == Just (0.5,0.5) &&
         centroid (map (\(x,y) -> (x+1.0e10,y-1.0e10)) box) == Just (10000000000.5,-9999999999.5) &&
         contains box (1,0.4) && contains box (0.2,0.7) && not (contains box (0,2)))
  check (and (zipWith close (get (polyfit 2 [-1,0,1,2] [2,1,6,17])) [3,2,1]) &&
         and (zipWith close (get (ridge (L.identity 2) [2,4] 1)) [1,2]))
  let (means,_,_,vars) = get (pca (get (L.fromRows [[1,2],[2,4],[3,6]])))
  check (and (zipWith close means [2,4]) && and (zipWith close vars [5,0]))
