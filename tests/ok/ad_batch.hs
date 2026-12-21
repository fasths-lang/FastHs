module Main where
import Numeric.AutoDiff

check :: Bool -> IO ()
check x = if x then printInt 1 else panic "AD check failed"

main :: IO ()
main = withRegion 16777216 $ do
  let at i = fromIntegral i/101
      ratio x = (x,constant 1+x*x)
      expr x = x/(constant 1+x*x)
      test n = let base = sumDerivatives expr at n
               in abs (sumQuotientDerivatives ratio at n-base) < 1.0e-11 &&
                  abs (sumDerivativesFast expr at n-base) < 1.0e-11
  check (all test [0..65] && test (-1) && test 4001)
  let ordered n =
        let point i = if i < 0 || i >= n then panic "AD tail"
                      else case rem i 3 of
                        0 -> 1.0e18
                        1 -> 1
                        _ -> -1.0e18
            square x = x*x
            scalar i s = if i >= n then s else scalar (i+1) (s+diff square (point i))
        in sumDerivatives square point n == scalar 0 0
  check (all ordered [-1..33])
  let lanes n =
        let end = andI n (-8)
            sample i = if i < 0 || i >= n then panic "lane tail"
                       else if rem i 3 == 0 then 1.0e17
                       else if rem i 3 == 1 then 1 else -1.0e17
            add i s = if i >= end then s else add (i+8) (s+sample i*2)
            tailSum i s = if i >= n then s else tailSum (i+1) (s+sample i*2)
            want = tailSum end (foldl (\s i -> s+add i 0) 0 [0..7])
        in sumDerivativesFast (\x -> x*x) sample n == want
  check (all lanes [0..65])
  let direct x = divideDirect x (constant 1+x*x)
      analytic i = let x = at i
                       b = 1+x*x
                   in (1-x*x)/(b*b)
  check (abs (sumDerivativesFast direct at 1027-sum (map analytic [0..1026])) < 1.0e-11 &&
         valueAndDerivative (\x -> divideDirect (x*x) (x-constant 4)) 2 == (-2,-3) &&
         isNaN (diff (\x -> divideDirect x x) 0))
  let scaled b = sumQuotientDerivatives (\x -> (x,constant b)) (\_ -> 0) 16
      tiny = f64FromBits 16
  check (abs (scaled 1.0e200*1.0e200-16) < 1.0e-12 &&
         abs (scaled 1.0e-200*1.0e-200-16) < 1.0e-12)
  check (sumQuotientDerivatives (\x -> (constant tiny*x,constant tiny)) at 11 == 11 &&
         isNaN (sumQuotientDerivatives (\x -> (x,constant 0)) at 17))
  check (gradient (\xs -> product xs+head xs) [3,4,5] == [21,15,12] &&
         gradient sum [] == [])
  check (jacobian (\xs -> [sum xs,product xs]) [2,4,6] == Just [[1,1,1],[24,12,8]] &&
         jacobian (\_ -> [constant 3]) [] == Just [[]])
