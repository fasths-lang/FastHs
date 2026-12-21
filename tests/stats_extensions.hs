module StatsExtensions where
import qualified Numeric.Stable as N
import qualified Statistics.Sample as S
import qualified AI.Binary as B
import qualified Audio.Signal as A
import Data.Maybe (fromJust, isNothing)

numbers :: Int -> IO ()
numbers n = if n <= 0 then return () else do
  x <- readDouble
  y <- readDouble
  printDouble (N.logAddExp x y)
  printDouble (B.sigmoid x)
  printDouble (B.logLoss True x)
  printDouble (B.logLoss False x)
  printDouble (B.logLossGrad True x)
  printDouble (B.logLossGrad False x)
  numbers (n-1)

stats :: Int -> IO ()
stats n = if n <= 0 then return () else do
  k <- readInt
  m <- readInt
  let readValues j xs = if j == 0 then return xs else do
        x <- readDouble
        readValues (j-1) (x:xs)
  xs <- readValues m []
  case S.trimmedMean k xs of
    Nothing -> printInt 0
    Just v -> do
      printInt 1
      printDouble v
  stats (n-1)

specials :: IO ()
specials = do
  let inf = 1/0
      nan = 0/0
      ok = N.logAddExp inf inf == inf && N.logAddExp (-inf) (-inf) == -inf &&
           isNaN (N.logAddExp inf nan) && isNaN (N.logAddExp nan inf) &&
           B.logLoss True inf == 0 && B.logLoss False (-inf) == 0 &&
           B.sigmoid (-inf) == 0 && B.sigmoid inf == 1 &&
           isNothing (S.trimmedMean 1 [0,nan,1]) && isNothing (S.trimmedMean 1 [0,1,inf])
  printInt (if ok then 1 else 0)

audio :: Int -> IO ()
audio n = do
  let at i c = if c == 0 then i-32768 else rem (i*7919+23) 65536-32768
      src = fromJust (A.generate 44100 2 n at)
      dst = fromJust (A.toMono src)
      second = fromJust (A.toMono dst)
  printInt (A.rate dst)
  printInt (A.channels dst)
  printInt (A.frames dst)
  writeFile "mono.pcm" (A.bytes second)

main :: IO ()
main = withRegion 67108864 $ do
  specials
  readInt >>= numbers
  readInt >>= stats
  readInt >>= audio
