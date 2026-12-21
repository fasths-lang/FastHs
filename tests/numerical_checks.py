"""Run both FastHs optimization levels against independent numerical oracles."""
import cmath
import math
import os
from pathlib import Path
import random
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
SOURCE = r"""module Main where
import Numeric.Distribution
import Numeric.Analysis
import Numeric.Signal
import Data.Complex
import qualified Numeric.LinearAlgebra as LA
import qualified Data.Matrix as M
import Finance.Options

require :: Maybe a -> a
require Nothing = panic "unexpected domain failure"
require (Just x) = x

probe :: IO ()
probe = do
  x <- readDouble
  p <- readDouble
  spot <- readDouble
  strike <- readDouble
  t <- readDouble
  r <- readDouble
  q <- readDouble
  sigma <- readDouble
  let m = require (market spot strike t r q)
      c = require (premium Call m sigma)
      z = require (premium Put m sigma)
      (Greeks delta gamma vega theta rho) = require (greeks Call m sigma)
      implied = require (impliedVolatility Call m c 3.0)
  mapM_ printDouble [normalCDF x,normalSurvival x,require (normalQuantile p),
                     c,z,delta,gamma,vega,theta,rho,implied]

vectors :: IO ()
vectors = do
  let signal = map (\i -> fromIntegral (i*i-4) :+ fromIntegral (3*i-1)) [0..31]
      mat = M.generate 13 13 (\i j -> if i == j then 50 else fromIntegral (rem (i*j+2*i+j) 7-3))
      rhs = require (LA.matVec mat (map (\i -> fromIntegral i / 7) [1..13]))
      solution = require (LA.solve mat rhs)
  mapM_ (\z -> printDouble (realPart z) >> printDouble (imagPart z)) (require (fft signal))
  mapM_ printDouble solution

loop :: Int -> IO ()
loop n = if n == 0 then vectors else probe >> loop (n-1)

main :: IO ()
main = withRegion 67108864 (readInt >>= loop)
"""


def samples():
    rng = random.Random(730)
    for i in range(384):
        yield (rng.uniform(-11,11),rng.uniform(0.0001,0.9999),
               rng.uniform(84,116),rng.uniform(90,110),rng.uniform(0.5,3),
               rng.uniform(-0.04,0.1),rng.uniform(0,0.08),rng.uniform(0.2,1))
    for x in (-12,-8,-3,-2.999999,-1.500001,-1.5,-1,0,1,1.499999,1.5,1.500001,2.999999,3,8,12):
        yield (x,0.5,100,100,1,0.05,0,0.2)


def cdf(x):
    return 0.5*math.erfc(-x/math.sqrt(2))


def expected(point):
    x,p,s,k,t,r,q,sigma = point
    v = sigma*math.sqrt(t)
    a = (math.log(s/k)+(r-q)*t)/v+v/2
    b = a-v
    ds,dk = math.exp(-q*t),math.exp(-r*t)
    pdf = math.exp(-a*a/2)/math.sqrt(2*math.pi)
    call = s*ds*cdf(a)-k*dk*cdf(b)
    put = call+k*dk-s*ds
    delta = ds*cdf(a)
    gamma = ds*pdf/(s*v)
    vega = s*ds*pdf*math.sqrt(t)
    theta = -0.5*s*ds*pdf*sigma/math.sqrt(t) - r*k*dk*cdf(b) + q*s*ds*cdf(a)
    rho = k*t*dk*cdf(b)
    return (cdf(x),cdf(-x),p,call,put,delta,gamma,vega,theta,rho,sigma)


def run():
    if os.name != "nt":
        import resource
        resource.setrlimit(resource.RLIMIT_STACK,(resource.RLIM_INFINITY,resource.RLIM_INFINITY))
    points = list(samples())
    data = str(len(points)) + "\n" + "".join(" ".join(map(str,p))+"\n" for p in points)
    with tempfile.TemporaryDirectory() as folder:
        app = Path(folder)/"probe"
        src = app.with_suffix(".hs")
        src.write_text(SOURCE)
        for opt in ("-O0","-O2"):
            subprocess.run([ROOT/"bin/fhs",opt,"--recursion-limit=1024",src,"-o",app],
                           env=dict(os.environ,FASTHS_DIR=str(ROOT)),check=True,cwd=ROOT)
            out = subprocess.run([app],input=data,text=True,capture_output=True,check=True)
            numbers = iter(map(float,out.stdout.split()))
            for i,point in enumerate(points):
                for j,want in enumerate(expected(point)):
                    got = next(numbers)
                    if j == 2:
                        got = cdf(got)
                    if not math.isclose(got,want,rel_tol=2e-10,abs_tol=1e-40 if j<2 else 5e-10):
                        raise AssertionError((opt,i,j,point,want,got))
            for f in range(32):
                want = sum(complex(i*i-4,3*i-1)*cmath.exp(-2j*math.pi*i*f/32) for i in range(32))
                got = complex(next(numbers),next(numbers))
                assert abs(got-want)<1e-8, (got,want)
            for i in range(1,14):
                assert abs(next(numbers)-i/7)<1e-12
            assert next(numbers,None) is None
            print(opt,len(points),"distribution and option cases, 32 DFT bins, 13x13 linear solve OK")


if __name__ == "__main__":
    run()
