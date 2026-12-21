-- Region-owned atomic Ints. The indexed operations check bounds.
-- Only channel workers and the owner may execute the IO primitives.
module Control.Concurrent.Atomic
  ( AtomicInt, newAtomicInt
  , loadRelaxed, loadAcquire, storeRelaxed, storeRelease
  , fetchAdd, exchange, compareExchange
  , AtomicArray, newAtomicArray
  , loadRelaxedAt, loadAcquireAt, storeRelaxedAt, storeReleaseAt
  , fetchAddAt
  ) where

newtype AtomicInt = Cell AtomicWords
newtype AtomicArray = Array AtomicWords

alloc :: Int -> Int -> World -> AtomicWords
alloc = _primitive "fast.atomic.new"

load :: AtomicWords -> Int -> World -> Int
load = _primitive "fast.atomic.load"

acquire :: AtomicWords -> Int -> World -> Int
acquire = _primitive "fast.atomic.acquire"

store :: AtomicWords -> Int -> Int -> World -> ()
store = _primitive "fast.atomic.store"

release :: AtomicWords -> Int -> Int -> World -> ()
release = _primitive "fast.atomic.release"

add :: AtomicWords -> Int -> Int -> World -> Int
add = _primitive "fast.atomic.add"

swapWord :: AtomicWords -> Int -> Int -> World -> Int
swapWord = _primitive "fast.atomic.exchange"

cas :: AtomicWords -> Int -> Int -> Int -> World -> Int
cas = _primitive "fast.atomic.cas"

newAtomicInt :: Int -> IO AtomicInt
newAtomicInt x = IO (\w -> Cell (alloc 1 x w))

loadRelaxed :: AtomicInt -> IO Int
loadRelaxed (Cell a) = IO (\w -> load a 0 w)

loadAcquire :: AtomicInt -> IO Int
loadAcquire (Cell a) = IO (\w -> acquire a 0 w)

storeRelaxed :: AtomicInt -> Int -> IO ()
storeRelaxed (Cell a) x = IO (\w -> store a 0 x w)

storeRelease :: AtomicInt -> Int -> IO ()
storeRelease (Cell a) x = IO (\w -> release a 0 x w)

-- These read-modify-write operations return the previous value. Success
-- has acquire/release ordering. A failed strong CAS is an acquire load.
fetchAdd :: AtomicInt -> Int -> IO Int
fetchAdd (Cell a) x = IO (\w -> add a 0 x w)

exchange :: AtomicInt -> Int -> IO Int
exchange (Cell a) x = IO (\w -> swapWord a 0 x w)

compareExchange :: AtomicInt -> Int -> Int -> IO Int
compareExchange (Cell a) expected next = IO (\w -> cas a 0 expected next w)

newAtomicArray :: Int -> Int -> IO AtomicArray
newAtomicArray n initial = IO (\w -> Array (alloc n initial w))

loadRelaxedAt :: AtomicArray -> Int -> IO Int
loadRelaxedAt (Array a) i = IO (\w -> load a i w)

loadAcquireAt :: AtomicArray -> Int -> IO Int
loadAcquireAt (Array a) i = IO (\w -> acquire a i w)

storeRelaxedAt :: AtomicArray -> Int -> Int -> IO ()
storeRelaxedAt (Array a) i x = IO (\w -> store a i x w)

storeReleaseAt :: AtomicArray -> Int -> Int -> IO ()
storeReleaseAt (Array a) i x = IO (\w -> release a i x w)

fetchAddAt :: AtomicArray -> Int -> Int -> IO Int
fetchAddAt (Array a) i x = IO (add a i x)
