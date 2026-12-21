module Main where
import Statistics.Sample
import Data.Maybe (isNothing)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "sample regression"

main :: IO ()
main = withRegion 33554432 $ do
  let xs = [4,1,2,5,3]
  check (meanVar xs == Just (3,2.5) && summary xs == Just [1,2,3,3,4,5] &&
         median [1,3] == Just 2 && mad xs == Just 1.4826 && iqr xs == Just 2)
  check (mean [1.0e16,1,-1.0e16] == Just (1/3) &&
         variance [1.0e16,1.0e16+2] == Just 2 && mean [1.0e308,1.0e308] == Just 1.0e308)
  check (quantiles 2 [0,0.25,0.5,1] [3,2,1,4] == Just [1,1.5,2.5,4] &&
         quantiles 3 [0.3,0.5,0.7] xs == Just [2,2,4] && quantiles 7 [0.25] [3,1] == Just [1.5])
  check (ecdf [3,3,1,2] [0,1,2,3,4] == Just [0,0.25,0.5,1,1] &&
         ranks [5,5,2,1] == Just [3.5,3.5,2,1] && boxplot [1,2,3,4,5,20] == Just (Box 1 2 3.5 5 5 [20]))
  check (histogram 4 0 4 [1,0,2,4,3,4] == Just ([0,1,2,3,4],[2,1,1,2]) &&
         hist [0,1,4] [0,1,3,3,4] == Just [2,3] && isNothing (hist [0,1,1] xs))
  check (isNothing (variance [1]) && isNothing (median []) && isNothing (sd [0/0,2]) &&
         isNothing (cor [1,1] [1,2]) && isNothing (lm [1,2] [3]) &&
         isNothing (histogram 1 0 1 xs) && isNothing (quantiles 10 [0] xs))
  check (lm xs (map (\x -> 3*x-2) xs) == Just (-2,3) && covariance xs xs == Just 2.5 &&
         kernelDensity 1 [0] [0] == Just [0.39894228040143267794])
