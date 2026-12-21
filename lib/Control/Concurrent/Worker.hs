-- Bounded native IO worker. Callback arguments are input pointer/size
-- and output pointer/capacity. Return bytes written or negative errno.
module Control.Concurrent.Worker
  ( Job, Worker, start, submit, poll, stop, validCapacity ) where

import Foreign.Ptr (Ptr, FunPtr)
import qualified Foreign.Native as N
import qualified Data.Binary as B

type Job = Ptr () -> Int -> Ptr () -> Int -> IO Int

foreign import ccall "fhs_worker_open" cOpen :: FunPtr Job -> Int -> Int -> IO Int
foreign import ccall "fhs_worker_submit" cSubmit :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_worker_result" cPoll :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_worker_stop" cStop :: Int -> IO Int

data Worker = Worker Int N.Cell

validCapacity :: Int -> Int -> Bool
validCapacity n width = n > 0 && n <= 1048576 && width > 0 && width <= 16777208 && n*width <= 1073741824

start :: FunPtr Job -> Int -> Int -> IO (Either Int Worker)
start job n width =
  if not (validCapacity n width) then return (Left (-22)) else do
    raw <- cOpen job n width
    N.openCell (Worker width) raw

submit :: Worker -> Str -> IO Int
submit (Worker width c) s =
  if strLen s > width then return (-90) else do
    h <- N.handle c
    N.withBytes s (cSubmit h)

poll :: Worker -> IO (Either Int (Int,Str))
poll (Worker width c) = do
  h <- N.handle c
  result <- N.receive (width+8) (cPoll h)
  return (case result of
    Left err -> Left err
    Right s -> case B.getWord64LE s 0 of
      Nothing -> Left (-71)
      Just code -> Right (fromIntegral code,strSlice s 8 (strLen s - 8)))

-- Drains accepted jobs, joins, and reports unread results discarded.
stop :: Worker -> IO Int
stop (Worker _ c) = N.closeCell c cStop
