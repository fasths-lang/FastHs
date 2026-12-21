module Main where
import qualified Statistics.Sample as S
import qualified Statistics.Distribution as D
import qualified Data.Vector as V
import Data.Maybe (isNothing,fromJust)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "statistics list regression"

near :: Double -> Double -> Bool
near x y = x == y || abs (x-y) <= 5.0e-13*abs y

main :: IO ()
main = withRegion 134217728 $ do
  let make n f = V.toList (V.generate n f)
      xs = reverse (take 8193 (drop 3 (make 8300 fromIntegral)))
      ys = map (\x -> -2*x+1) xs
      (m,v) = fromJust (S.meanVar xs)
      (a,b) = fromJust (S.lm xs ys)
  check (near m 4099 && near v (8193*8194/12) && near a 1 && near b (-2) &&
         near (fromJust (S.cor xs ys)) (-1) && near (fromJust (S.covariance xs ys)) (-2*v))
  let ties = replicate 5000 7
      miss = make 4096 (\i -> if rem i 4 == 0 then -1 else 2)
      mixed = 0:xs
  check (S.median xs == Just 4099 && S.median mixed == Just 4098.5 &&
         S.median miss == Just 2 && S.median ties == Just 7 &&
         S.median [1.0e308,1.0e308] == Just 1.0e308 && S.median [-1.0e308,1.0e308] == Just 0)
  let bad = 0/0:ties
      large = make 256 (\i -> if even i then 1.0e16 else 1.0e16+2)
      cancel = [1.0e16,1,-1.0e16]++replicate 253 0
  check (S.variance large == Just (256/255) && fst (fromJust (S.meanVar cancel)) == 1/256 &&
         isNothing (S.cor ties ties) && isNothing (S.median bad) &&
         isNothing (S.lm bad ties) && isNothing (S.meanVar bad) && isNothing (S.median (ties++[1/0])))
  let law = D.Normal 1.25 2.75
      zs = reverse (make 2051 (\i -> fromIntegral i/32-32))++[-1/0,1/0,1.25]
      same many one = and (zipWith near (fromJust (many law zs)) (map (fromJust . one law) zs))
  check (same D.densities D.density && same D.probabilities D.cdf &&
         D.probabilities law [1.25] == Just [0.5] && isNothing (D.probabilities law bad) &&
         isNothing (D.densities law bad) && isNothing (D.densities (D.Normal 1 0) []))
  let data1 = make 2500 (\i -> fromIntegral i/2500)
      (edges,_) = fromJust (S.histogram 127 0 1 [])
      data2 = edges++data1++[0.5-1.0e-16,0.5,0.5+1.0e-16]
  check (S.histogram 127 0 1 data2 == Just (edges,fromJust (S.hist edges data2)) &&
         isNothing (S.histogram 2 0 1 bad) && isNothing (S.histogram 5 0 1 [1.001]))
  let (bins,_) = fromJust (S.histogram 64 (-4) 4 [])
      grid = bins++map negate (reverse data1)++data1++[-1.0e-300,1.0e-300,0.125+1.0e-16]
  check (S.histogram 64 (-4) 4 grid == Just (bins,fromJust (S.hist bins grid)) &&
         isNothing (S.histogram 64 (-4) 4 [0/0]) && isNothing (S.histogram 64 (-4) 4 [5]) &&
         S.histogram 2 (-2) 2 [-1.0e-300,0,1.0e-300] == Just ([-2,0,2],[2,1]))
