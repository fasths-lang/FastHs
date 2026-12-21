-- Fixed, single-owner Int-key table. State 0 = never used, 1 = present,
-- 2 = erased. Search past the first tombstone before deciding to insert.
module Data.HashMap.Fixed (Table, withTable, size, lookup, insert, delete) where

import FastPrelude hiding (lookup)
import qualified Data.Vector.Mutable as V

data Table a = Table (V.MVector (Int,Int,a)) (Ref Int)

withTable :: Int -> Int -> a -> (Table a -> IO r) -> IO r
withTable bytes n seed action =
  if n <= 0 then panic "invalid hash table capacity"
  else V.withVector bytes n (0,0,seed) $ \slots -> do
    count <- newRef 0
    action (Table slots count)

size :: Table a -> IO Int
size (Table _ count) = readRef count

nextSlot :: Int -> Int -> Int
nextSlot n i = if i+1 == n then 0 else i+1

probe :: Table a -> Int -> IO (Bool,Int)
probe (Table slots _) key =
  let n = V.length slots
      start = mod (xorI key (shrI key 32)) n
      go i left free world =
        if left == 0 then (False,free) else
          let (tag,k,_) = unIO (V.read slots i) world
          in if tag == 0 then (False,if free < 0 then i else free)
          else if tag == 1 && k == key then (True,i)
          else go (nextSlot n i) (left-1) (if free < 0 && tag == 2 then i else free) world
  in IO (go start n (-1))

lookup :: Int -> Table a -> IO (Maybe a)
lookup k t@(Table slots _) = do
  (found,i) <- probe t k
  if not found then return Nothing else do
    (_,_,x) <- V.read slots i
    return (Just x)

insert :: Int -> a -> Table a -> IO Bool
insert k x t@(Table slots count) = do
  (found,i) <- probe t k
  if i < 0 then return False else do
    V.write slots i (1,k,x)
    n <- readRef count
    if found then return () else writeRef count (n+1)
    return True

delete :: Int -> Table a -> IO Bool
delete k t@(Table slots count) = do
  (found,i) <- probe t k
  if not found then return False else do
    (_,_,x) <- V.read slots i
    V.write slots i (2,k,x)
    n <- readRef count
    writeRef count (n-1)
    return True
