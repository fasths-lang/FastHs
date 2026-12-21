-- Single-owner, O(1) allocation and removal. Keys are local to one slab.
-- Generation exhaustion retires the slot instead of reviving an old key.
module Data.Slab (Slab, Key, withSlab, insert, get, update, remove, size) where

import qualified Data.Vector.Mutable as V

data Key = Key Int Int deriving (Eq)
data Slab a = Slab (V.MVector (Int,Int,a)) (Ref Int) (Ref Int)

withSlab :: Int -> Int -> a -> (Slab a -> IO r) -> IO r
withSlab bytes n initial action =
  if n <= 0 then panic "invalid slab capacity"
  else V.withVector bytes n (0,-1,initial) $ \slots -> do
    let initSlot i w = if i == 0 then () else
          let _ = unIO (V.write slots (i-1) (0,i,initial)) w
          in initSlot (i-1) w
    IO (initSlot n)
    first <- newRef 0
    used <- newRef 0
    action (Slab slots first used)

size :: Slab a -> IO Int
size (Slab _ _ used) = readRef used

insert :: Slab a -> a -> IO (Maybe Key)
insert (Slab slots first used) x = do
  i <- readRef first
  if i == V.length slots then return Nothing else do
    (gen,next,_) <- V.read slots i
    V.write slots i (gen,-1,x)
    writeRef first next
    n <- readRef used
    writeRef used (n+1)
    return (Just (Key i gen))

matches :: Int -> Int -> Int -> Bool
matches gen expected link = gen == expected && link == -1

get :: Slab a -> Key -> IO (Maybe a)
get (Slab slots _ _) (Key i expected) =
  if i < 0 || i >= V.length slots then return Nothing else do
    (gen,next,x) <- V.read slots i
    return (if matches gen expected next then Just x else Nothing)

update :: Slab a -> Key -> a -> IO Bool
update slab@(Slab slots _ _) k@(Key i gen) x = do
  old <- get slab k
  case old of
    Nothing -> return False
    Just _ -> V.write slots i (gen,-1,x) >> return True

remove :: Slab a -> Key -> IO Bool
remove slab@(Slab slots first used) k@(Key i gen) = do
  old <- get slab k
  case old of
    Nothing -> return False
    Just x -> do
      headSlot <- readRef first
      if gen == maxBound then V.write slots i (gen,-2,x) else do
        V.write slots i (gen+1,headSlot,x)
        writeRef first i
      n <- readRef used
      writeRef used (n-1)
      return True
