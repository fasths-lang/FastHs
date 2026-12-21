"""Check constrained optima constructed from KKT and SPD solves with known answers."""
import os
from pathlib import Path
import resource
import subprocess
import tempfile

import numpy as np

ROOT = Path(__file__).resolve().parents[1]
PROGRAM = r"""module Main where

import Control.Monad (replicateM)
import Finance.Rebalance
import Numeric.Precision
import qualified Numeric.LinearAlgebra as L
import qualified Numeric.Sparse as S

get :: Maybe a -> a
get Nothing = panic "solver unexpectedly failed"
get (Just x) = x

limit :: IO Limit
limit = do
  w <- readDouble
  l <- readDouble
  h <- readDouble
  v <- readDouble
  c <- readDouble
  return (Limit w l h v c)

sample :: IO ()
sample = do
  n <- readInt
  a <- replicateM n (replicateM n readDouble)
  b <- replicateM n readDouble
  alpha <- replicateM n readDouble
  limits <- replicateM n limit
  gross <- readDouble
  let m = get (L.fromRows a)
      csr = get (S.fromCSR n n (map (*n) [0..n]) (concat (replicate n [0..n-1])) (concat a))
      weights = get (optimize m alpha limits gross 2.0e-13 256)
      cg = get (S.conjugateGradient csr b 1.0e-11 (2*n))
      rational x = if x == 0 then 0 else toRational x
      exact = get (solveExact (map (map rational) a) (map rational b))
  mapM_ printDouble weights
  mapM_ printDouble cg
  mapM_ (printDouble . fromRational) exact

loop :: Int -> IO ()
loop n = if n <= 0 then return () else withRegion 134217728 sample >> loop (n-1)

main :: IO ()
main = readInt >>= loop
"""


def cases():
    rng = np.random.default_rng(419)
    for i in range(48):
        n = 4 + i % 5
        design = rng.integers(-2, 3, size=(n, n))/8.
        cov = np.eye(n) + design.T @ design
        # Dyadic inputs keep the target linear system exact.
        x = rng.integers(-31, 32, size=n)/16.
        rhs = cov @ x
        units = rng.integers(1, 7, size=n)
        units[1::2] *= -1
        units[0] = 32 - units[1:].sum()
        w = units/32.
        # Generate expected returns from stationarity. All constraints
        # are feasible and every nonzero multiplier has an active bound.
        old = w.copy()
        old[1::2] += .125
        old[::2] -= .125
        old[-1] = w[-1]
        fees = rng.integers(1, 6, size=n)/128.
        cost_gradient = np.sign(w-old)*fees
        cost_gradient[-1] = fees[-1]/2  # strictly inside the subgradient interval
        low, high, trade = np.full(n, -2.), np.full(n, 2.), np.ones(n)
        high[0], trade[1] = w[0], .125
        normal = np.zeros(n)
        normal[0], normal[1] = .25, -.125
        mu = 0. if i % 2 else .125
        gross = abs(w).sum() + (0. if mu else .5)
        alpha = cov@w + cost_gradient + normal + .125 + mu*np.sign(w)
        limits = np.column_stack([old, low, high, trade, fees])
        yield [n, *cov.flat, *rhs, *alpha, *limits.flat, gross], (w, x, limits, gross)


def run():
    resource.setrlimit(resource.RLIMIT_STACK, (resource.RLIM_INFINITY, resource.RLIM_INFINITY))
    inputs, expected = zip(*cases())
    data = str(len(inputs))+"\n"+"\n".join(str(x) for xs in inputs for x in xs)+"\n"
    with tempfile.TemporaryDirectory() as folder:
        src = Path(folder)/"Constraints.hs"
        src.write_text(PROGRAM)
        exe = src.with_suffix("")
        for opt in ("-O0", "-O2"):
            subprocess.run([ROOT/"bin/fhs", opt, "--recursion-limit=1024", src, "-o", exe],
                           cwd=ROOT, env=dict(os.environ, FASTHS_DIR=str(ROOT)), check=True)
            result = subprocess.check_output([exe], input=data, text=True, timeout=90)
            out = iter(map(float, result.split()))
            for i, (w, x, limits, gross) in enumerate(expected):
                actual, cg, exact = np.fromiter(out, float, 3*len(w)).reshape(3, -1)
                np.testing.assert_allclose(actual, w, rtol=0, atol=2e-11, err_msg=f"{opt} KKT {i}")
                np.testing.assert_allclose(cg, x, rtol=0, atol=2e-11)
                np.testing.assert_array_equal(exact, x)
                old, low, high, trade, _ = limits.T
                assert abs(actual.sum()-1) <= 2e-12 and abs(actual).sum() <= gross+2e-12
                assert np.all((actual >= low-1e-13) & (actual <= high+1e-13))
                assert np.all(abs(actual-old) <= trade+1e-13)
            assert next(out, None) is None
            print(opt, len(inputs), "known constrained optima, sparse CG and exact solves OK")


if __name__ == "__main__":
    run()
