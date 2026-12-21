module Channel where

import Control.Concurrent

-- Cross the ring boundary many times and verify the exact FIFO sequence.
produce :: Int -> (Int -> IO Bool) -> IO ()
produce n send =
  let loop i = if i == n then return () else do
        open <- send (i - 1000)
        if open then loop (i + 1) else return ()
  in loop 0

consume :: IO (Maybe Int) -> IO Int
consume receive =
  let loop i = do
        x <- receive
        case x of
          Nothing -> do
            y <- receive
            if y == Nothing then return i else panic "non-sticky EOF"
          Just v -> if v == i - 1000 then loop (i + 1) else panic "FIFO order"
  in loop 0

-- A full channel must release its sender on early consumer return.
untilClosed :: (Int -> IO Bool) -> IO ()
untilClosed send = do
  open <- send 42
  if open then untilClosed send else return ()

main :: IO ()
main = withRegion 65536 $ do
  n <- withChannel (produce 0) consume
  printInt n
  first <- withChannel untilClosed (\receive -> do
    x <- receive
    return (maybe 0 id x))
  printInt first
  -- No buffered values from the abandoned scope may leak into this one.
  m <- withChannel (produce 25000) consume
  printInt m
  pair <- withChannel (\send -> do
    _ <- send (minBound :: Int)
    _ <- send (maxBound :: Int)
    return ()) (\receive -> do
      a <- receive
      b <- receive
      return (a, b))
  printInt (if pair == (Just minBound, Just maxBound) then 1 else 0)
