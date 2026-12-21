module Foreign.Marshal.Utils
  ( with
  , new
  , fromBool
  , toBool
  , maybeNew
  , maybeWith
  , maybePeek
  , withMany
  , copyBytes
  , copyStrToPtr
  , copyPtrToStr
  , moveBytes
  , fillBytes
  ) where

import FastPrelude
import Data.Word (Word8)
import Foreign.Ptr
import Foreign.Storable
import Foreign.Marshal.Alloc

with :: Storable a => a -> (Ptr a -> IO b) -> IO b
with val f = alloca (\ptr -> do { poke ptr val; f ptr })

new :: Storable a => a -> IO (Ptr a)
new val = do
  ptr <- malloc
  poke ptr val
  return ptr

fromBool :: Num a => Bool -> a
fromBool False = 0
fromBool True  = 1

toBool :: (Eq a, Num a) => a -> Bool
toBool = (/= 0)

maybeNew :: (a -> IO (Ptr b)) -> Maybe a -> IO (Ptr b)
maybeNew _ Nothing  = return nullPtr
maybeNew f (Just x) = f x

maybeWith :: (a -> (Ptr b -> IO c) -> IO c) -> Maybe a -> (Ptr b -> IO c) -> IO c
maybeWith _ Nothing  f = f nullPtr
maybeWith w (Just x) f = w x f

maybePeek :: (Ptr a -> IO b) -> Ptr a -> IO (Maybe b)
maybePeek f ptr =
  if ptr == nullPtr then return Nothing
  else fmap Just (f ptr)

withMany :: (a -> (b -> res) -> res) -> [a] -> ([b] -> res) -> res
withMany w xs f = go xs []
  where
    go []     acc = f (reverse acc)
    go (x:xt) acc = w x (\y -> go xt (y : acc))

copyBytes :: Ptr a -> Ptr a -> Int -> IO ()
copyBytes dst src n = IO (\w -> primCopyMem (ptrToAddr dst) (ptrToAddr src) n w)

primCopyStrToPtr :: Int -> Str -> World -> ()
primCopyStrToPtr = _primitive "fast.copyStrToPtr"

-- Copies exactly strLen bytes, including any NULs, with moveBytes overlap
-- semantics. The caller must supply a live writable range of capacity bytes.
copyStrToPtr :: Ptr a -> Int -> Str -> IO ()
copyStrToPtr dst capacity s =
  if capacity < strLen s then panic "copyStrToPtr: insufficient capacity"
  else IO (\w -> primCopyStrToPtr (ptrToAddr dst) s w)

primCopyPtrToStr :: Int -> Int -> World -> Str
primCopyPtrToStr = _primitive "fast.copyPtrToStr"

-- Snapshot a live readable range into the current region. No raw
-- address is retained and the copy is independent of later writes.
copyPtrToStr :: Ptr a -> Int -> IO Str
copyPtrToStr src n = IO (\w -> primCopyPtrToStr (ptrToAddr src) n w)

moveBytes :: Ptr a -> Ptr a -> Int -> IO ()
moveBytes dst src n = IO (\w -> primMoveMem (ptrToAddr dst) (ptrToAddr src) n w)

fillBytes :: Ptr a -> Word8 -> Int -> IO ()
fillBytes dst byte n = IO (\w -> primFillMem (ptrToAddr dst) (fromIntegral byte) n w)
