module KUDABench where

import Control.KUDA
import Foreign.Marshal.Array (allocaArray)
import System.Time (getMonotonicNs)

-- Both modes include submission and a blocking completion. Transfers use
-- preallocated, ordinary pageable host memory. No list conversion is timed.
measure :: IO () -> IO Int
measure action = do
  start <- getMonotonicNs
  action
  synchronize
  end <- getMonotonicNs
  return (end - start)

bench :: Int -> Int -> IO ()
bench runs n = withFrame $ do
  a <- uniform n n 123 1.0
  b <- uniform n n 456 1.0
  c <- zeros n n
  let size = n * n
  allocaArray size $ \x -> allocaArray size $ \y -> allocaArray size $ \z -> do
    copyOut a x size
    copyOut b y size
    let kernel = matmulInto a b c
        transfer = do
          copyIn a x size
          copyIn b y size
          kernel
          copyOut c z size
        trial i = do
          elapsed <- measure kernel
          total <- measure transfer
          when (i > 0) (putStrLn (strConcat [showInt n, " ", showInt elapsed, " ", showInt total]))
    mapM_ trial [-1 .. runs]
    saveWeights (strToChars (strConcat ["build/gemm-", showInt n, ".fhk"])) [c]

main :: IO ()
main = withRegion (512 * 1024 * 1024) $ withKUDA $ do
  deviceName >>= putStrLn
  runs <- readInt
  args <- getArgs
  let standard = [32, 128, 512, 1024]
  case args of
    [] -> mapM_ (bench runs) standard
    [opt] -> if opt == "--large" then mapM_ (bench runs) (standard ++ [1536, 2048, 3072, 4096])
             else panic "expected --large"
    _ -> panic "unexpected arguments"
