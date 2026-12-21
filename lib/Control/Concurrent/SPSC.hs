-- Bounded single-producer/single-consumer FIFO. Exactly one writer and
-- one reader per queue. An empty read only describes the current instant.
module Control.Concurrent.SPSC
  ( SPSC, newSPSC, capacity, tryWrite, tryRead, withSPSC
  , PairQueue, newPairQueue, tryWritePair, tryReadPair ) where

import Control.Concurrent (withChannel)
import Control.Concurrent.Atomic

-- Keep the immutable length away from both frequently updated cursors.
-- Index 16 is the producer cursor, 32 the consumer cursor. Payload begins
-- at 48. Leave one spare slot to distinguish empty from full for any n.
data SPSC = Queue Int AtomicArray

newSPSC :: Int -> IO SPSC
newSPSC n =
  if n <= 0 || n > quot maxBound 8 - 50 then panic "invalid SPSC capacity"
  else do
    a <- newAtomicArray (n+49) 0
    return (Queue n a)

capacity :: SPSC -> Int
capacity (Queue n _) = n

advance :: Int -> Int -> Int
advance n i = if i == n then 0 else i+1

-- Each endpoint caches the last acquired remote cursor in its own
-- cache line. It cannot pass that position without another acquire.
-- This avoids a shared cursor read for every item of a burst.
remote :: AtomicArray -> Int -> Int -> Int -> IO Int
remote a local other stop = do
  cached <- loadRelaxedAt a local
  if cached /= stop then return cached
  else do
    current <- loadAcquireAt a other
    if current == stop then return current
    else do
      storeRelaxedAt a local current
      return current

-- Publish the payload after writing it. The acquire observes all slot
-- reads that precede the consumer's release, before reusing a slot.
tryWrite :: SPSC -> Int -> IO Bool
tryWrite (Queue n a) x = do
  w <- loadRelaxedAt a 16
  let next = advance n w
  r <- remote a 17 32 next
  if next == r then return False
  else do
    storeRelaxedAt a (48+w) x
    storeReleaseAt a 16 next
    return True

tryRead :: SPSC -> IO (Maybe Int)
tryRead (Queue n a) = do
  r <- loadRelaxedAt a 32
  w <- remote a 33 16 r
  if r == w then return Nothing
  else do
    x <- loadRelaxedAt a (48+r)
    storeReleaseAt a 32 (advance n r)
    return (Just x)

-- Reuse the scoped two-worker join. The callbacks get a single endpoint
-- each. They must agree on termination, e.g. a count or final message.
withSPSC :: Int -> ((Int -> IO Bool) -> IO ()) -> (IO (Maybe Int) -> IO a) -> IO a
withSPSC n produce consume = do
  q <- newSPSC n
  withChannel (\_ -> produce (tryWrite q)) (\_ -> consume (tryRead q))

-- Fixed 16-byte messages. Both fields precede a single publication.
data PairQueue = Pairs Int AtomicArray

newPairQueue :: Int -> IO PairQueue
newPairQueue n =
  if n <= 0 || n > quot (quot maxBound 8 - 50) 2 then panic "invalid pair capacity"
  else do
    a <- newAtomicArray (50+2*n) 0
    return (Pairs n a)

tryWritePair :: PairQueue -> (Int,Int) -> IO Bool
tryWritePair (Pairs n a) (x,y) = do
  w <- loadRelaxedAt a 16
  let next = advance n w
  r <- remote a 17 32 next
  if next == r then return False else do
    storeRelaxedAt a (48+2*w) x
    storeRelaxedAt a (49+2*w) y
    storeReleaseAt a 16 next
    return True

tryReadPair :: PairQueue -> IO (Maybe (Int,Int))
tryReadPair (Pairs n a) = do
  r <- loadRelaxedAt a 32
  w <- remote a 33 16 r
  if r == w then return Nothing else do
    x <- loadRelaxedAt a (48+2*r)
    y <- loadRelaxedAt a (49+2*r)
    storeReleaseAt a 32 (advance n r)
    return (Just (x,y))
