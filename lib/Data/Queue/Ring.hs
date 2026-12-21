-- Single-owner FIFO. A full queue rejects the incoming element. Batch
-- writes commit a prefix and report its size without overwriting old data.
module Data.Queue.Ring
  ( Ring, withQueue, capacity, size, tryPush, tryPop, pushMany, popMany ) where

import FastPrelude
import qualified Data.Vector.Mutable as V

data Ring a = Ring (V.MVector a) (Ref Int) (Ref Int)

withQueue :: Int -> Int -> a -> (Ring a -> IO r) -> IO r
withQueue bytes n initial action =
  if n <= 0 then error "Data.Queue.Ring: capacity must be positive"
  else V.withVector bytes n initial $ \buf -> do
    front <- newRef 0
    count <- newRef 0
    action (Ring buf front count)

capacity :: Ring a -> Int
capacity (Ring buf _ _) = V.length buf

size :: Ring a -> IO Int
size (Ring _ _ count) = readRef count

wrap :: Int -> Int -> Int
wrap n i = if i >= n then i - n else i

tryPush :: Ring a -> a -> IO Bool
tryPush q@(Ring buf front count) value = do
  used <- readRef count
  let n = capacity q
  if used == n then return False
  else do
    start <- readRef front
    V.write buf (wrap n (start + used)) value
    writeRef count (used + 1)
    return True

tryPop :: Ring a -> IO (Maybe a)
tryPop q@(Ring buf front count) = do
  used <- readRef count
  if used == 0 then return Nothing
  else do
    start <- readRef front
    x <- V.read buf start
    writeRef front (wrap (capacity q) (start + 1))
    writeRef count (used - 1)
    return (Just x)

pushMany :: Ring a -> [a] -> IO Int
pushMany q@(Ring buf front count) xs = do
  used <- readRef count
  start <- readRef front
  let n = capacity q
      go _ k [] = return k
      go i k (y:ys) =
        if used + k == n then return k
        else V.write buf i y >> go (wrap n (i + 1)) (k + 1) ys
  added <- go (wrap n (start + used)) 0 xs
  writeRef count (used + added)
  return added

popMany :: Ring a -> Int -> IO [a]
popMany q@(Ring buf front count) limit = do
  used <- readRef count
  start <- readRef front
  let n = capacity q
      taken = max 0 (min used limit)
      go i k xs =
        if k == taken then return xs
        else do
          x <- V.read buf i
          go (wrap n (i + 1)) (k + 1) (primListPoke xs k x)
  if taken == 0 then return []
  else do
    result <- go start 0 (primListAlloc taken)
    writeRef front (wrap n (start + taken))
    writeRef count (used - taken)
    return result
