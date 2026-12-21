module Main where
import qualified Statistics.GLM as G
import qualified Data.Vector as V
import System.Time (getMonotonicNs)
import Data.Maybe (fromJust)

a :: Int -> Double
a i = fromIntegral (rem (7919*i+53) 65521)/32768-1

b :: Int -> Double
b i = fromIntegral (rem (24593*i+73) 131071)/65536-1

response :: Int -> Int -> Double
response task i =
  let u = fromIntegral (rem (10711*i+99) 32749)/16384-1
      t = 0.3*a i-0.2*b i
  in if task == 0 then 1+t+u
     else if task == 1 then (if u < t then 1 else 0)
     else fromIntegral (floor (3+2*u+t) :: Int)

once :: G.Family -> [[Double]] -> [Double] -> [Double] -> [Double] -> IO ()
once family x y w off = withRegion 402653184 $ do
  start <- getMonotonicNs
  let g = fromJust (G.fit family (G.defaultLink family) (G.Control True 25 1.0e-14) x y w off)
      se = fromJust (G.standardErrors g)
  end <- getMonotonicNs
  if not (G.converged g) then panic "no convergence" else return ()
  printInt (end-start)
  printInt (G.iterations g)
  mapM_ printDouble (G.deviance g:G.coefficients g++se)

main :: IO ()
main = withRegion 536870912 $ do
  task <- readInt
  n <- readInt
  rounds <- readInt
  if task < 0 || task > 2 || n < 256 || n > 65537 || rounds < 1 then panic "bad GLM inputs" else return ()
  let x = V.toList (V.generate n (\i -> [a i,b i]))
      y = V.toList (V.generate n (response task))
      family = [G.Gaussian,G.Binomial,G.Poisson] !! task
      w = replicate n 1
      off = replicate n 0
  mapM_ (\_ -> once family x y w off) [1..rounds]
