module Main where

import qualified Data.Matrix as M
import Numeric.LinearAlgebra (solve, cholesky, toRows)
import Numeric.Analysis (simpson)
import Numeric.Statistics (moments, average, sampleVariance)
import Numeric.Signal (fft)
import Data.Complex (Complex((:+)))

main :: IO ()
main = withRegion 1048576 $ do
  let a = M.generate 2 2 (\i j -> if i == j then 5 else 3)
      samples = moments [1,2,3,4]
  print (solve a [8,8])
  print (fmap toRows (cholesky a))
  print (simpson sin 0 pi 256)
  print (average samples,sampleVariance samples)
  print (fft [1 :+ 0,0 :+ 0,0 :+ 0,0 :+ 0])
