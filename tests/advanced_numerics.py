"""Differential checks for the Linux numerical library. Requires NumPy."""
import math
from pathlib import Path
import os
import subprocess
import tempfile

import numpy as np

ROOT = Path(__file__).resolve().parents[1]
PROGRAM = r"""module Main where

import Numeric.AutoDiff
import Numeric.Quadrature
import Numeric.SVD
import qualified Numeric.LinearAlgebra as L
import qualified Data.Matrix as M
import Finance.Exotic
import Finance.Options (Side(..))
import Finance.YieldCurve
import Finance.Rebalance
import Control.Monad (replicateM)

get :: Maybe a -> a
get Nothing = panic "unexpected domain or iteration failure"
get (Just x) = x

mat :: IO ()
mat = do
  m <- readInt
  n <- readInt
  xs <- replicateM m (replicateM n readDouble)
  let input = get (L.fromRows xs)
  case svd input 1.0e-13 100 of
    Nothing -> printInt 0
    Just (u,s,vt) -> do
      printInt 1
      mapM_ printDouble s
      mapM_ (mapM_ printDouble) (L.toRows u)
      mapM_ (mapM_ printDouble) (L.toRows vt)
      mapM_ printDouble (get (leastSquares input (map fromIntegral [1..m]) 1.0e-10))

sample :: IO ()
sample = do
  x <- readDouble
  q <- readDouble
  r <- readDouble
  vol <- readDouble
  t <- readDouble
  k <- readDouble
  let m = get (contract 100 k t r q vol)
      f y = exp (sin y)/(constant 1+y*y)
      z = get (integrate (\u -> 1/(1+u*u)) 0 x 1.0e-11 511)
      a = get (fromZeroRates [(1,q),(5,r)])
      y = get (bootstrap [Deposit 1 1 (exp q-1),CashBond [(2,2),(4,102)] (2*exp (negate q+(q-4*r)/3)+102*exp (negate 4*r))])
      cov = get (L.fromRows [[2,0.25],[0.25,1]])
      l = Limit 0.4 (-0.3) 0.9 0.6 0.04
      h = Limit 0.6 (-0.25) 1.5 0.8 0.02
      w = get (optimize cov [x,0] [l,h] 1.24 1.0e-12 200)
  mapM_ printDouble [diff f x,z,get (digital Call m),get (geometricAsian Put m),
                     get (tree American Put m 32),get (tree (UpOut 125) Call m 32),
                     get (discount a 3),get (discount y 4),head w,last w]

loop :: Int -> IO () -> IO ()
loop n action = if n == 0 then return () else withRegion 67108864 action >> loop (n-1) action

main :: IO ()
main = do
  -- Squaring either denominator overflows or underflows in binary64.
  let scaled k = diff (\x -> x/constant k) 0
  printDouble (scaled 1.0e200)
  printDouble (scaled 1.0e-200)
  n <- readInt
  loop n mat
  b <- readInt
  loop b sample
"""


def matrices(rng):
    for m, n in [(1,1), (2,5), (8,3), (9,9), (22,11), (11,24)]:
        yield np.zeros((m,n))
        for _ in range(4):
            yield rng.normal(size=(m,n))
        if n > 1:
            a = rng.normal(size=(m,n))
            a[:,1] = 3*a[:,0]
            yield a
    yield np.diag([3., 1e-9, 2e-20, 1e-200])
    for m,n in ((64,32),(128,64),(19,17),(53,33),(256,128),(101,48)):
        yield rng.normal(size=(m,n))
        yield rng.normal(size=(n,m))
        u = np.linalg.qr(rng.normal(size=(m,n)))[0]
        v = np.linalg.qr(rng.normal(size=(n,n)))[0]
        for singular in (np.ones(n),1.+np.arange(n)*1e-13,
                         np.linspace(1,0,n),np.geomspace(1,1e-7,n)):
            yield (u*singular)@v.T


def tree(k, t, r, q, vol, put):
    # Direct per-node exponentiation and a fresh array for each level.
    dt = t/32
    u = math.exp(vol*math.sqrt(dt))
    p = (math.exp((r-q)*dt)-1/u)/(u-1/u)
    values = None
    for i in reversed(range(33)):
        layer = []
        for j in range(i+1):
            s = 100*u**(2*j-i)
            exercise = max(0.,k-s if put else s-k)
            price = exercise if values is None else math.exp(-r*dt)*(
                (1-p)*values[j]+p*values[j+1])
            layer.append(max(exercise,price) if put else (price if s<125 else 0.))
        values = layer
    return values[0]


def reference(point):
    x,q,r,vol,t,k = point
    cdf = lambda a: .5*math.erfc(-a/math.sqrt(2))
    mean = math.log(100)+(r-q-vol*vol/2)*t
    std = vol*math.sqrt(t)
    digital = math.exp(-r*t)*cdf((mean-math.log(k))/std)
    avg = .5*(mean+math.log(100))
    s = std/math.sqrt(3)
    u = (math.log(k)-avg)/s
    asian = math.exp(-r*t)*(k*cdf(u)-math.exp(avg+s*s/2)*cdf(u-s))
    deriv = math.exp(math.sin(x))*(math.cos(x)-2*x/(1+x*x))/(1+x*x)
    # For weights (w,1-w), the two-variable problem reduces to a
    # piecewise quadratic with a kink at the previous weight of 0.4.
    offset = x + .75 - 2.5*.4
    w = min(.9,max(-.12,.4+math.copysign(max(0.,abs(offset)-.06),offset)/2.5))
    return [deriv, math.atan(x), digital, asian, tree(k,t,r,q,vol,True),
            tree(k,t,r,q,vol,False), math.exp(-.5*(q+5*r)),math.exp(-4*r),w,1-w]


def run():
    if os.name != "nt":
        import resource
        resource.setrlimit(resource.RLIMIT_STACK,(resource.RLIM_INFINITY,resource.RLIM_INFINITY))
    rng = np.random.default_rng(417)
    arrays = list(matrices(rng))
    points = rng.uniform([-3,0,-.03,.15,.5,70],[3,.05,.08,.6,2.5,130],size=(128,6))
    fields = [len(arrays)]
    for a in arrays:
        fields.extend([*a.shape, *a.flat])
    fields.extend([len(points), *points.flat])
    data = '\n'.join(map(str,fields))+'\n'
    with tempfile.TemporaryDirectory() as folder:
        src = Path(folder)/"Check.hs"
        src.write_text(PROGRAM)
        exe = src.with_suffix("")
        for opt in ("-O0","-O2"):
            subprocess.run([ROOT/"bin/fhs", opt, "--recursion-limit=1024",src,"-o",exe],
                           cwd=ROOT,check=True)
            result = subprocess.run([exe], input=data,text=True,capture_output=True,timeout=90)
            if result.returncode:
                raise RuntimeError((opt,len(result.stdout.split()),result.stderr))
            stream = iter(map(float,result.stdout.split()))
            np.testing.assert_allclose([next(stream), next(stream)], [1e-200, 1e200],
                                       rtol=1e-15, atol=0, err_msg=opt+" extreme AD scales")
            for index,a in enumerate(arrays):
                m,n = a.shape
                k = min(m,n)
                assert next(stream) == 1, (opt,index,a.shape,"nonconvergence")
                s = np.fromiter(stream,float,k)
                u = np.fromiter(stream,float,m*k).reshape(m,k)
                vt = np.fromiter(stream,float,k*n).reshape(k,n)
                x = np.fromiter(stream,float,n)
                def close(actual, wanted, tol=2e-10):
                    np.testing.assert_allclose(actual,wanted,rtol=tol,atol=tol,err_msg=f"{opt} array {index}")
                close(s, np.linalg.svd(a,compute_uv=False))
                close((u*s)@vt, a)
                close(u.T@u, np.eye(k))
                close(vt@vt.T, np.eye(k))
                want = np.linalg.lstsq(a,np.arange(1,m+1),rcond=1e-10)[0]
                if k < 16:
                    close(x,want)
                active = s[s>s[0]*1e-10]
                condition = s[0]/active[-1] if len(active) else 1
                # Forward sensitivity to perturbations grows with condition number.
                assert np.linalg.norm(x-want) <= max(2e-10,2e-13*condition)*max(1.,np.linalg.norm(want)), (opt,index,x,want)
            for i,point in enumerate(points):
                want = reference(point)
                np.testing.assert_allclose(np.fromiter(stream,float,len(want)),want,rtol=1e-10,atol=2e-10,
                                           err_msg=f"{opt} point {i}")
            assert next(stream,None) is None
            print(opt, len(arrays), "SVD and least squares,",len(points),
                  "calculus, option, discount and portfolio cases OK")


if __name__=="__main__":
    run()
