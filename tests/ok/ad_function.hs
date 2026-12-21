module Main where
import Numeric.Reverse
import Data.Maybe (isNothing)
import qualified Numeric.AutoDiff as A

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "trace check"

mixed :: Floating a => a -> a
mixed x = exp x + log x + sqrt x + sin x + cos x + tan x + asin x +
          acos x + atan x + sinh x + cosh x + tanh x + asinh x +
          acosh (x+1) + atanh x + abs x + signum x + pi

main :: IO ()
main = withRegion 33554432 $ do
  let f xs = let x = head xs
                 y = last xs
             in x*x*y+x
  case compileFunction 2 7 f of
    Just t -> check (valueGradient t [2,3] == Just (14,[13,4]) &&
                     hessianVector t [2,3] [3,4] == Just (14,[13,4],[34,12]))
    _ -> panic "trace"
  check (isNothing (compileFunction 2 6 f) && isNothing (compileFunction 2 1 head) &&
         isNothing (compileFunction 0 1 (\_ -> literal (1/0))) &&
         isNothing (compileFunction 1 1024 (\xs -> foldl (\x _ -> x*x) (head xs) [1..50])))
  case compileFunction 1 128 (\xs -> mixed (head xs)) of
    Nothing -> panic "unary"
    Just t -> do
      let near a b = abs (a-b) < 1.0e-9
          trial x = let (p,d) = A.valueAndDerivative mixed x
                        e = 1.0e-5
                        h = (A.diff mixed (x+e)-A.diff mixed (x-e))/(2*e)
                    in case hessianVector t [x] [1] of
                      Just (v,[g],[w]) -> near v p && near g d && abs (w-h) < 1.0e-5
                      _ -> False
      check (all trial [0.125,0.25,0.5,0.75])
  case compileFunction 2 16 (\xs -> (literal 3-head xs)/last xs) of
    Just t -> check (valueGradient t [1,2] == Just (1,[-0.5,-0.5]) &&
                     isNothing (valueGradient t [1,0]))
    _ -> panic "order"
  case compileFunction 1 2 (\xs -> abs (head xs)) of
    Just t -> check (isNothing (valueGradient t [0]) && valueGradient t [-1] == Just (1,[-1]))
    _ -> panic "nonsmooth"
  case compileFunction 1 4097 (\xs -> foldl (\x _ -> negate x) (head xs) [1..4096]) of
    Just t -> check (valueGradient t [5] == Just (5,[1]))
    _ -> panic "deep"
  let big = 1.0e200 :: Double
      relative a b = abs (a/b-1) < 1.0e-12
  check (asinh 1.0e-24 == (1.0e-24 :: Double) && atanh (-1.0e-24) == (-1.0e-24 :: Double) &&
         relative (acosh big) (log big+log 2) && relative (A.diff asinh big) (1/big) &&
         relative (A.diff acosh big) (1/big) && relative (A.diff tanh 25) (4*exp (-50)) &&
         relative (A.diff atan 1.0e155) 1.0e-310)
  case compileFunction 1 8 (\xs -> tanh (head xs)) of
    Just t -> case hessianVector t [25] [1] of
      Just (_,[g],[h]) -> check (relative g (4*exp (-50)) && relative h ((-2)*g))
      _ -> panic "saturated"
    _ -> panic "compile tanh"
  case compileFunction 1 8 (\xs -> acosh (head xs) + asinh (head xs)) of
    Just t -> case valueGradient t [big] of
      Just (v,[g]) -> check (relative v (2*log (2*big)) && relative g (2/big))
      _ -> panic "large argument"
    _ -> panic "compile hyperbolic"
  check (A.jacobian (\xs -> map (\i -> head xs*A.constant (fromIntegral i)+last xs) [0..256])
         [4,5] == Just (map (\i -> [fromIntegral i,1]) [0..256]))
  -- Hash hits preserve operand order. An unrelated operation in the
  -- same slot must evict the old entry rather than change the function.
  case compileFunction 1 32 (\xs -> let x = head xs in x*x+x*x) of
    Just t -> check (tapeSize t == 3 && hessianVector t [3] [1] == Just (18,[12],[4]))
    _ -> panic "reuse"
  case compileFunction 1 32 (\xs -> let x = head xs in sin x-cos x) of
    Just t -> check (tapeSize t == 4 && valueGradient t [0] == Just (-1,[1]))
    _ -> panic "evict"
  case compileFunction 0 3 (\_ -> literal (-0.0)-literal 0) of
    Just t -> case valueGradient t [] of
      Just (z,[]) -> check (isNegativeZero z && tapeSize t == 3)
      _ -> panic "zero result"
    _ -> panic "signed zeros"
