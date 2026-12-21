module Main where
import Statistics.Exact
import Statistics.Inference (Alternative(..))
import Crypto.Random (mkStdGen)
import Data.Maybe (fromJust,isNothing)

check :: Bool -> IO ()
check ok = if ok then printInt 1 else panic "exact test regression"

near :: Double -> Double -> Bool
near x y = abs (x-y) < 1.0e-12

main :: IO ()
main = withRegion 67108864 $ do
  let s = fromJust (signrank 8)
      w = fromJust (wilcox 5 7)
      g = mkStdGen 37
  check (near (mass s 15) 0.05078125 && near (cdf s 10) 0.15625 && quantile s 0.3 == Just 14)
  check (near (mass w 6) 0.012626262626262626 && near (cdf w 15) 0.37752525252525254 &&
         quantile w 0.7 == Just 21 && mass w 1 == survival w 34)
  check (all (\i -> mass w i == mass w (35-i)) [0..35] && cdf w (-1) == 0 &&
         quantile (fromJust (wilcox 33 33)) 1 == Just 1089 &&
         survival (fromJust (signrank 62)) 1952 == 1/4611686018427387904)
  check (near (fromJust (binomTest TwoSided 8 10 0.5)) 0.109375 &&
         near (fromJust (fisherTest TwoSided 1 9 11 3)) 0.0027594561852200862 &&
         near (fromJust (dmultinom [2,1,3] [2,1,1])) 0.05859375)
  let (x,h) = sample s g
      (ys,_) = fromJust (rmultinom 200 [0,1,3] h)
  check (x >= 0 && x <= 36 && head ys == 0 && sum ys == 200 &&
         dmultinom [0,2] [0,1] == Just 1 && dmultinom [2,0] [0,1] == Just 0)
  check (isNothing (wilcox 34 33) && isNothing (signrank 63) && isNothing (quantile w (0/0)) &&
         isNothing (rmultinom 1 [0,0] g) && isNothing (fisherTest Less 0 2 (-1) 3) &&
         isNothing (binomTest Greater 5 4 0.25) && isNothing (dmultinom [0] [1,2]))
