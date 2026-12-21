module KUDALaunch where

import Control.KUDA
import Foreign.Marshal.Array (allocaArray, advancePtr)
import System.Time (getMonotonicNs)

-- Record host submission and the final wait independently. Every sample
-- starts on an idle stream. No allocation or transfers in the kernel calls.
time :: IO () -> IO (Int, Int)
time action = do
  start <- getMonotonicNs
  action
  sent <- getMonotonicNs
  synchronize
  end <- getMonotonicNs
  return (sent-start, end-sent)

bench :: Int -> Int -> IO ()
bench runs n = withFrame $ do
  let batch = 64
      size = n*n
      rows = batch*n
  x <- uniform rows n 123 1.0
  y <- uniform rows n 456 1.0
  z <- zeros rows n
  allocaArray (batch*size) $ \a -> allocaArray (batch*size) $ \b -> do
    copyOut x a (batch*size)
    copyOut y b (batch*size)
    let setup i = do
          l <- zeros n n
          r <- zeros n n
          o <- zeros n n
          copyIn l (advancePtr a (i*size)) size
          copyIn r (advancePtr b (i*size)) size
          return (l,r,o)
    jobs <- mapM setup [0 .. batch-1]
    let one (l,r,o) = matmulInto l r o
        serial job = one job >> synchronize
        timed i code action = do
          (send,wait) <- time action
          when (i > 0) (putStrLn (strConcat [showInt n, " ", code, " ", showInt send, " ", showInt wait]))
        trial i = do
          timed i "single" (one (head jobs))
          timed i "serial" (mapM_ serial jobs)
          timed i "queued" (mapM_ one jobs)
          timed i "packed" (matmulBatchInto batch x y z)
    synchronize
    mapM_ trial [-1 .. runs]
    saveWeights (strToChars (strConcat ["build/launch-",showInt n,".fhk"]))
                (x:y:z:map (\(_,_,o) -> o) jobs)

main :: IO ()
main = withRegion (128 * 1024 * 1024) $ withKUDA $ do
  deviceName >>= putStrLn
  runs <- readInt
  mapM_ (bench runs) [8, 16, 32, 64]
