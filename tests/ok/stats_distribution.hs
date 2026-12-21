module Main where
import Statistics.Distribution
import Crypto.Random (mkStdGen)
import Data.Maybe (isNothing,fromJust)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "distribution regression"

near :: Maybe Double -> Double -> Bool
near (Just x) y = abs (x-y) <= 1.0e-10*abs y
near _ _ = False

main :: IO ()
main = withRegion 67108864 $ do
  check (near (cdf (Normal 1 2) 1) 0.5 && near (survival (Normal 0 1) 10) 7.61985302416047e-24)
  check (near (quantile (Normal 0 1) 1.0e-100) (-21.27345356096532) &&
         quantile (Normal 0 1) 0.5 == Just 0 && quantile (Binomial 3 0.5) 0.5 == Just 1 &&
         quantile (Poisson 0) 1 == Just 0 && upperQuantile (Geometric 1) 0 == Just 0 &&
         quantile (NegBinomial 2 1) 1 == Just 0)
  check (near (quantile (Student 10) 0.975) 2.22813885198627 && near (cdf (Fisher 3 5) 1) 0.535145210006365)
  check (near (upperQuantile (Student 0.5) 1.0e-100) 1.02849115631634e199 &&
         near (survival (Student 1) 1.0e200) 3.18309886183791e-201 &&
         near (survival (Fisher 1 1) 1.0e300) 6.366197723675814e-151)
  check (near (density (Binomial 4 0.5) 2) 0.375 && cdf (Poisson 0) 0 == Just 1 &&
         quantile (Geometric 0.5) 0.75 == Just 1 && near (cdf (Hypergeometric 4 6 3) 1) (2/3))
  check (near (cdf (Beta 2 3) 0.5) 0.6875 && near (quantile (Gamma 1 2) 0.1) 0.0526802578289132)
  check (all isNothing [cdf (Normal 0 0) 0,quantile (Student 1) (-0.01),density (Gamma 1 1) (0/0),
                        survival (Binomial (-1) 0.5) 4,quantile (Beta 0 1) 1])
  check (density (Binomial 4 1) 4 == Just 1 && density (Poisson 1) 1.5 == Just 0 &&
         cdf (Uniform 0 1) (-1) == Just 0 && survival (LogNormal 1 1) 0 == Just 1 &&
         quantile (Normal 0 1) 1 == Just (1/0) && density (Beta 0.5 1) 0 == Just (1/0))
  let g = mkStdGen 123
      d = Exponential 2
      (xs,h) = fromJust (draws d 4 g)
      (ys,j) = fromJust (draws d 3 h)
  check (draws d 7 g == Just (xs++ys,j) && draws d 0 g == Just ([],g) && isNothing (draws d (-1) g))
  check (length (fst (fromJust (draws d 8193 g))) == 8193 &&
         length (fromJust (probabilities (Normal 0 1) (replicate 8193 0))) == 8193)
  check (near (upperQuantile (Exponential 2) 1.0e-60) 69.07755278982137 &&
         densities (Exponential 1) [-1,0] == Just [0,1] &&
         probabilities (Uniform 0 1) [0,0.25,1] == Just [0,0.25,1] &&
         isNothing (quantiles (Beta 1 1) [0.5,1.5]))
