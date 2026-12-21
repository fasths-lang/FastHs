-- Single-owner saturating event counters and 64 log2 latency buckets.
module System.Telemetry
  ( Metrics, newMetrics, record, reject, snapshot, bucket, bucketCount, percentile ) where

import Control.Concurrent.Atomic

-- slots 64..66 hold total observations, rejections, peak.
newtype Metrics = Metrics AtomicArray

newMetrics :: IO Metrics
newMetrics = do
  a <- newAtomicArray 67 0
  return (Metrics a)

bucket :: Int -> Int
bucket x = let go n i = if n <= 0 then i else go (shrI n 1) (i+1)
           in go x 0

record :: Metrics -> Int -> IO Bool
record (Metrics a) ns = do
  n <- loadRelaxedAt a 64
  if ns < 0 || n == maxBound then return False else do
    _ <- fetchAddAt a (bucket ns) 1
    _ <- fetchAddAt a 64 1
    peak <- loadRelaxedAt a 66
    if ns > peak then storeRelaxedAt a 66 ns else return ()
    return True

reject :: Metrics -> IO ()
reject (Metrics a) = do
  n <- loadRelaxedAt a 65
  if n == maxBound then return () else storeRelaxedAt a 65 (n+1)

snapshot :: Metrics -> IO (Int,Int,Int)
snapshot (Metrics a) = do
  total <- loadRelaxedAt a 64
  denied <- loadRelaxedAt a 65
  peak <- loadRelaxedAt a 66
  return (total,denied,peak)

bucketCount :: Metrics -> Int -> IO (Maybe Int)
bucketCount (Metrics a) i =
  if i < 0 || i >= 64 then return Nothing else fmap Just (loadRelaxedAt a i)

-- Nearest rank, basis points. Return an inclusive upper bound in ns.
percentile :: Metrics -> Int -> IO (Maybe Int)
percentile (Metrics a) bp = do
  n <- loadRelaxedAt a 64
  if bp < 1 || bp > 10000 || n == 0 then return Nothing else do
    let rank = quot n 10000 * bp + quot (rem n 10000 * bp + 9999) 10000
        go i left w =
          let hits = unIO (loadRelaxedAt a i) w
          in if hits >= left || i == 63 then Just (if i == 63 then maxBound else shlI 1 i - 1)
          else go (i+1) (left-hits) w
    IO (go 0 rank)
