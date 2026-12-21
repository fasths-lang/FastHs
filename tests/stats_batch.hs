module Main where
import qualified Statistics.Batch as B
import qualified Statistics.Sample as S
import qualified Statistics.Distribution as D
import Data.Maybe (fromJust,isNothing)

check :: Bool -> IO ()
check ok = if ok then return () else panic "batch regression"

near :: Double -> Double -> Bool
near x y = abs (x-y) <= 3.0e-12*abs y+1.0e-300

probe :: Int -> IO ()
probe n = do
  let x i = fromIntegral (rem (i*6571) 4057-2028)/256
      y i = x (i+1)+0.5*x i
      xs = map x [0..n-1]
      ys = map y [0..n-1]
  a <- B.generate n x
  b <- B.fromList ys
  m <- B.meanVar a
  q <- B.paired a b
  let (u,v) = fromJust m
      (avg,var) = fromJust (S.meanVar xs)
      (_,_,_,_,cov) = fromJust q
  check (near u avg && near v var && near cov (fromJust (S.covariance xs ys)))
  d <- B.dnorm a 0 1
  l <- B.pnorm a 0 1
  r <- B.upperNormal a 0 1
  let match c f = do
        zs <- B.toList (fromJust c)
        check (length zs == n && and (zipWith near zs (map (fromJust . f (D.Normal 0 1)) xs)))
  match d D.density
  match l D.cdf
  match r D.survival
  counts <- B.hist a 31 (-8) 8
  check (counts == fmap snd (S.histogram 31 (-8) 8 xs))
  B.median a >>= (\m -> check (m == S.median xs))

main :: IO ()
main = withRegion 134217728 $ do
  mapM_ probe [2,3,4,7,8,15,16,17,511,512,513,1023,1024,1025]
  a <- B.fromList [1.0e16,1.0e16+2]
  b <- B.fromList [1,2,3]
  c <- B.fromList [0,0/0,1,2]
  d <- B.fromList [0,1,2,3,4,-9,10]
  e <- B.fromList []
  f <- B.fromList [1.0e16,1,-1.0e16]
  B.meanVar a >>= (\m -> check (m == Just (1.0e16,2)))
  B.meanVar f >>= (\m -> check (fst (fromJust m) == 1/3))
  B.meanVar c >>= check . isNothing
  B.lm b b >>= (\fit -> check (fit == Just (0,1)))
  B.cor a b >>= check . isNothing
  B.pnorm c 0 1 >>= check . isNothing
  B.pnorm a 0 0 >>= check . isNothing
  B.meanVar e >>= check . isNothing
  B.at d 7 >>= check . isNothing
  B.at d (-1) >>= check . isNothing
  B.hist c 4 0 2 >>= check . isNothing
  B.median c >>= check . isNothing
  tied <- B.generate 8193 (\i -> if rem i 8 == 0 then 1 else 5)
  B.median tied >>= (\m -> check (m == Just 5))
  evenSample <- B.generate 8194 (\i -> fromIntegral (8194-i))
  B.median evenSample >>= (\m -> check (m == Just 4097.5))
  B.hist b 2 1 3 >>= (\h -> check (h == Just [2,1]))
  tail <- B.upperNormal d 0 1
  t <- B.at (fromJust tail) 6
  check (near (fromJust t) 7.61985302416047e-24)
  printInt 1
