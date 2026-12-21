module Main where
import qualified Numeric.Reverse as R
import qualified Numeric.LinearAlgebra as L
import qualified Numeric.Factorization as F
import qualified Data.Matrix as M
import qualified Numeric.Fourier as FFT
import qualified Numeric.Interpolation as S
import qualified Numeric.Filter as IIR
import qualified Numeric.ODE as ODE
import qualified Math.Special as G
import Control.Monad (replicateM)
import Data.Complex

get :: Maybe a -> a
get Nothing = panic "differential test domain"
get (Just x) = x

one :: IO ()
one = do
  x <- readDouble
  y <- readDouble
  a <- readDouble
  b <- readDouble
  -- sin(x*y) + exp(x)/(1 + y*y). Compare the full Hessian, gradient
  -- and action of the Hessian on a direction against analytic derivatives.
  let t = get (R.compile 2 [R.Input 0,R.Input 1,R.Mul 0 1,R.Sin 2,R.Exp 0,
                            R.Mul 1 1,R.Literal 1,R.Add 6 5,R.Div 4 7,R.Add 3 8])
      (v,g,hv) = get (R.hessianVector t [x,y] [a,b])
      h = get (R.hessian t [x,y])
      model xs = let u = head xs
                     z = last xs
                 in sin (u*z) + exp u/(R.literal 1+z*z)
      auto = get (R.compileFunction 2 32 model)
      (value,grad,productH) = get (R.hessianVector auto [x,y] [a,b])
      matrixH = get (R.hessian auto [x,y])
      oscillator _ ys = [last ys,negate (head ys)]
      o = get (ODE.rk45 oscillator 0 x [0,1] 1.0e-11 1.0e-11 500)
  mapM_ printDouble ([v] ++ g ++ hv ++ concat h ++
                    [value] ++ grad ++ productH ++ concat matrixH ++ o ++
                    [get (G.logGamma a),get (G.logBeta a b),get (G.gammaP a b),
                     get (G.gammaQ a b),G.erf x,G.erfc y,get (G.erfInv (x/4))])

readBlock :: Int -> IO [Double]
readBlock n =
  if n <= 128 then replicateM n readDouble
  else do
    xs <- replicateM 128 readDouble
    ys <- readBlock (n-128)
    return (xs ++ ys)

emit :: [Double] -> IO ()
emit [] = return ()
emit xs = mapM_ printDouble (take 128 xs) >> emit (drop 128 xs)

block :: IO ()
block = do
  n <- readInt
  xs <- readBlock n
  ys <- readBlock n
  z <- readDouble
  let freq = get (FFT.fft (zipWith (:+) xs ys))
      p = get (S.pchip xs ys)
      s = get (S.spline xs ys)
      (filtered,_) = get (IIR.run (get (IIR.lowpass 0.15)) ys)
  emit ([get (S.evaluate p z),get (S.slope p z),get (S.evaluate s z),
                      get (S.slope s z)] ++ filtered ++ map realPart freq ++ map imagPart freq)

mat :: IO ()
mat = do
  n <- readInt
  a <- replicateM n (replicateM n readDouble)
  let m = get (L.fromRows a)
      write v = mapM_ (mapM_ printDouble) (L.toRows v)
      (p,l,u) = get (F.lu m)
      (q,r) = get (F.qr m 1.0e-13)
      sym = get (L.add m (L.transpose m))
      (w,v) = get (F.symmetricEigen sym 1.0e-14 100)
  mapM_ printInt p
  write l
  write u
  write q
  write r
  mapM_ printDouble w
  write v
  write (get (F.pinv m 1.0e-12))
  write (get (F.expm m))

loop :: Int -> IO () -> IO ()
loop k action = if k == 0 then return () else withRegion 67108864 action >> loop (k-1) action

main :: IO ()
main = do
  q <- readInt
  loop q one
  r <- readInt
  loop r block
  m <- readInt
  loop m mat
