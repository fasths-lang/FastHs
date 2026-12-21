module Main where
import qualified Statistics.GLM as G
import qualified Statistics.Distribution as D
import Data.Maybe (fromJust)

probe :: IO ()
probe = withRegion 134217728 $ do
  family <- readInt
  link <- readInt
  n <- readInt
  let f = [G.Gaussian,G.Binomial,G.Poisson,G.Gamma,G.InverseGaussian,G.QuasiBinomial,G.QuasiPoisson] !! family
      l = [G.Identity,G.Log,G.Logit,G.Probit,G.Cloglog,G.Cauchit,G.Inverse,G.InverseSquare,G.Sqrt] !! link
      values = mapM (\_ -> readDouble) [1..n]
  a <- values
  b <- values
  y <- values
  w <- values
  off <- values
  let x = zipWith (\u v -> [u,v]) a b
      model = fromJust (G.fit f l (G.Control True 80 1.0e-12) x y w off)
      next = [[-0.2,0.5],[0.35,-0.75]]
      o = [-0.01,0.03]
  if not (G.converged model) then panic "glm failed to converge" else return ()
  mapM_ printDouble (G.coefficients model++fromJust (G.standardErrors model)++
    [G.deviance model,fromIntegral (G.residualDF model),fromJust (G.dispersion model)]++
    G.fitted model++G.linearPredictors model++fromJust (G.predict model next o)++
    fromJust (G.predictLink model next o))

main :: IO ()
main = withRegion 268435456 $ do
  n <- readInt
  mapM_ (\_ -> probe) [1..n]
  let x = map (\i -> fromIntegral i/512) [-4608..4608]
      law = D.Normal 0 1
      emit [] = return ()
      emit ts = mapM_ printDouble (take 512 ts) >> emit (drop 512 ts)
  emit (fromJust (D.densities law x))
  emit (fromJust (D.probabilities law x))
