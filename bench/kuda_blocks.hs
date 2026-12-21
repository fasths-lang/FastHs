module KUDABlocks where

import Control.KUDA
import System.Time (getMonotonicNs)

run :: Int -> Int -> Int -> Int -> Int -> IO ()
run samples count m n k = withFrame $ do
  a <- uniform (count*m) k 731 1.0
  b <- uniform (count*k) n 912 1.0
  c <- zeros (count*m) n
  let once i = do
        start <- getMonotonicNs
        matmulBatchInto count a b c
        synchronize
        end <- getMonotonicNs
        when (i > 0) (printInt (end-start))
  synchronize
  mapM_ once [-2 .. samples]
  saveWeights "build/capture.fhk" [a,b,c]

main :: IO ()
main = withRegion 1048576 $ withKUDA $ do
  gpu <- usingGPU
  unless gpu (panic "requires CUDA")
  samples <- readInt
  count <- readInt
  m <- readInt
  n <- readInt
  k <- readInt
  run samples count m n k
