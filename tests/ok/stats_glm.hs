module Main where
import qualified Statistics.GLM as G
import Data.Maybe (isNothing,fromJust)
import Numeric.Analysis (bisect)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "GLM regression"

near :: Double -> Double -> Bool
near x y = abs (x-y) < 1.0e-7

same :: [Double] -> [Double] -> Bool
same u v = length u == length v && and (zipWith near u v)

main :: IO ()
main = withRegion 134217728 $ do
  let x = [[-2],[-1],[0],[1],[2]]
      y = [-3,-1,1,3,5]
      w = replicate 5 1
      off = replicate 5 0
      g = fromJust (G.glm G.Gaussian x y)
  check (G.converged g && G.iterations g == 1 && same (G.coefficients g) [1,2] && same (G.fitted g) y &&
         G.residualDF g == 3 && near (G.deviance g) 0 && same (fromJust (G.standardErrors g)) [0,0])
  let p = fromJust (G.glm G.Poisson (replicate 4 []) [0,1,2,5])
  check (G.converged p && near (head (G.coefficients p)) (log 2) &&
         same (fromJust (G.predict p [[],[]] [0,log 3])) [2,6] &&
         same (fromJust (G.predictLink p [[]] [0])) [log 2] &&
         G.dispersion p == Just 1 && isNothing (G.predict p [[1]] [0]))
  let b = fromJust (G.fit G.Binomial G.Logit G.defaultControl x [0.2,0.3333333333333333,0.5,2/3,0.8] w off)
  check (G.converged b && same (G.coefficients b) [0,log 2] &&
         same (G.linearPredictors b) (map (\r -> head r*log 2) x))
  let a = fromJust (G.fit G.Gaussian G.Identity (G.Control False 30 1.0e-9) x [999,-1,1,3,5] [0,1,1,1,1] w)
      s = fromJust (G.fit G.Binomial G.Probit (G.Control True 1 1.0e-9) x [0,0,1,1,1] w off)
  check (same (G.coefficients a) [2] && G.residualDF a == 3 && not (G.converged s) && G.iterations s == 1)
  let reject f ys = isNothing (G.glm f x ys)
  check (reject G.Poisson y && reject G.Binomial [0,1,1,0,2] && reject G.Gamma off &&
         reject G.InverseGaussian [1,2,3] && reject G.Gaussian [1,2,3,0/0,5] &&
         isNothing (G.glm G.Gaussian (replicate 5 [1]) y) &&
         isNothing (G.fit G.Gaussian G.Identity G.defaultControl x y [-1,1,1,1,1] off) &&
         isNothing (G.fit G.Gaussian G.Logit G.defaultControl x y w off) &&
         isNothing (G.fit G.Binomial G.Logit G.defaultControl x off [1] off) &&
         isNothing (G.fit G.Gaussian G.Identity G.defaultControl x y w []) &&
         isNothing (G.glm G.Gaussian [[1],[1,2]] [1,2]))
  let test f = G.converged (fromJust (G.glm f (replicate 4 []) [1,2,3,4]))
  check (all test [G.InverseGaussian,G.Gamma,G.QuasiPoisson] &&
         G.defaultLink G.QuasiBinomial == G.Logit)
  let tiny t = (t-0.25)*1.0e-300
  check (bisect tiny 0 1 1.0e-12 48 == Just 0.25 && isNothing (bisect tiny 0.5 1 1.0e-12 48) &&
         bisect negate 0 1 1.0e-12 48 == Just 0 &&
         isNothing (bisect (\t -> t/0) 0 1 1.0e-12 48))
