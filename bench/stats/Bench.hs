module Main where
import qualified Statistics.Batch as B
import qualified Statistics.Sample as S
import qualified Statistics.Distribution as D
import qualified Graphics.Statistics as G
import System.Time (getMonotonicNs)
import Data.Maybe (fromJust)

xAt :: Int -> Double
xAt i = fromIntegral (rem (i*7919+73) 65521)/8192-4

yAt :: Int -> Double
yAt i = 0.375*xAt i+fromIntegral (rem (i*24593+53) 131071)/16384-4

report :: Int -> Int -> Double -> IO ()
report start end value = printInt (end-start) >> printDouble value

once :: Int -> B.Column -> B.Column -> [Double] -> [Double] -> IO ()
once task x y xs ys = withRegion 268435456 $ do
  start <- getMonotonicNs
  if task == 0 then do
    v <- B.meanVar x
    end <- getMonotonicNs
    let (a,b) = fromJust v
    report start end (a+b)
  else if task == 1 then do
    r <- B.cor x y
    end <- getMonotonicNs
    report start end (fromJust r)
  else if task == 2 then do
    r <- B.lm x y
    end <- getMonotonicNs
    let (a,b) = fromJust r
    report start end (a+b)
  else if task == 3 || task == 4 then do
    zs <- if task == 3 then B.dnorm x 0 1 else B.pnorm x 0 1
    end <- getMonotonicNs
    values <- B.toList (fromJust zs)
    report start end (sum values)
  else if task == 5 then do
    h <- B.hist x 64 (-4) 4
    end <- getMonotonicNs
    report start end (fromIntegral (sum (zipWith (*) [1..64] (fromJust h))))
  else if task == 6 then do
    m <- B.median x
    end <- getMonotonicNs
    report start end (fromJust m)
  else if task == 7 then do
    let s = fromJust (G.svg 840 480 "Sample" "x" "y" [G.Points "Observations" (zip xs ys)])
    writeFile "fast.svg" s
    end <- getMonotonicNs
    report start end (fromIntegral (strLen s))
  else if task == 8 || task == 10 then do
    let op = if task == 8 then D.probabilities else D.densities
        values = fromJust (op (D.Normal 0 1) xs)
    end <- getMonotonicNs
    report start end (sum values)
  else if task == 11 then do
    let v = fromJust (S.cor xs ys)
    end <- getMonotonicNs
    report start end v
  else if task == 12 then do
    let (a,b) = fromJust (S.lm xs ys)
    end <- getMonotonicNs
    report start end (a+b)
  else if task == 13 then do
    let m = fromJust (S.median xs)
    end <- getMonotonicNs
    report start end m
  else if task == 14 then do
    let (_,h) = fromJust (S.histogram 64 (-4) 4 xs)
    end <- getMonotonicNs
    report start end (fromIntegral (sum (zipWith (*) [1..64] h)))
  else do
    let (a,b) = fromJust (S.meanVar xs)
    end <- getMonotonicNs
    report start end (a+b)

main :: IO ()
main = withRegion 536870912 $ do
  task <- readInt
  n <- readInt
  rounds <- readInt
  if n < 3 || n > 1048576 || rounds < 1 || task < 0 || task > 14 ||
     (task == 7 && n > 4096) then panic "invalid stats benchmark size" else return ()
  x <- B.generate n xAt
  y <- B.generate n yAt
  xs <- B.toList x
  ys <- B.toList y
  mapM_ (\_ -> once task x y xs ys) [1..rounds]
