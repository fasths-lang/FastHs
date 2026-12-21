module ChannelBench where

import Control.Concurrent

source :: Int -> (Int -> IO Bool) -> IO ()
source n send =
  let go i = if i == n then return () else do
        open <- send i
        if open then go (i + 1) else panic "early consumer exit"
  in go 0

sink :: IO (Maybe Int) -> IO Int
sink receive =
  let go acc = do
        m <- receive
        case m of
          Nothing -> return acc
          Just x -> go (acc + x)
  in go 0

main :: IO ()
main = withRegion 1024 $ do
  n <- readInt
  result <- withChannel (source n) sink
  printInt result
