module Main where
import Numeric.Reverse
import System.Time (getMonotonicNs)

-- sum_i [100*(x[i+1]-x[i]^2)^2 + (1-x[i])^2]
graph :: Int -> Tape
graph n =
  let base = n+3
      link i =
        let p = base+8*i
        in [Mul i i,Sub (i+1) p,Mul (p+1) (p+1),Mul (n+1) (p+2),
            Sub n i,Mul (p+4) (p+4),Add (p+3) (p+5),Add (p-1) (p+6)]
      nodes = map Input [0..n-1] ++ [Literal 1,Literal 100,Literal 0] ++ concatMap link [0..n-2]
  in case compile n nodes of
       Just t -> t
       Nothing -> panic "invalid graph"

traced :: Int -> Tape
traced n =
  let term x y = let a = y-x*x
                     b = 1-x
                 in 100*(a*a)+b*b
      chain xs = foldl (+) 0 (zipWith term xs (tail xs))
  in case compileFunction n (24*n) chain of
       Just t -> t
       Nothing -> panic "tracing failed"

emit :: [Double] -> IO ()
emit [] = return ()
emit xs = mapM_ printDouble (take 128 xs) >> emit (drop 128 xs)

one :: Tape -> [Double] -> [Double] -> Bool -> IO ()
one tape xs ds second = withRegion 67108864 $ do
  t <- getMonotonicNs
  let output = if second then fmap (\(_,_,h) -> h) (hessianVector tape xs ds)
               else fmap snd (valueGradient tape xs)
  u <- getMonotonicNs
  printInt (u-t)
  case output of
    Just ys -> emit ys
    Nothing -> panic "evaluation failed"

main :: IO ()
main = withRegion 134217728 $ do
  n <- readInt
  method <- readInt
  if n < 2 || n > 8192 then panic "input size"
  else do
    let xs = map (\i -> fromIntegral (rem (i*17) 127-63)/64) [0..n-1]
        ds = map (\i -> fromIntegral (rem (i*11) 61-30)/32) [0..n-1]
        t = if method >= 2 then traced n else graph n
    one t xs ds (odd method)
    one t xs ds (odd method)
