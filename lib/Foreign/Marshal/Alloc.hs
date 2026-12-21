module Foreign.Marshal.Alloc
  ( alloca
  , allocaBytes
  , allocaBytesAligned
  , malloc
  , mallocBytes
  , calloc
  , callocBytes
  , realloc
  , reallocBytes
  , free
  , finalizerFree
  ) where

import FastPrelude
import Foreign.Ptr
import Foreign.Storable
import Foreign.Marshal.Buffer

-- Region-backed FFI memory allocation (zero libc malloc; reclaimed on region exit).
mallocBytes :: Int -> IO (Ptr a)
mallocBytes n = allocAligned n 8

mallocWith :: Storable a => a -> IO (Ptr a)
mallocWith x = allocAligned (byteCount 1 (sizeOf x)) (alignment x)

malloc :: Storable a => IO (Ptr a)
malloc = mallocWith (primZeroVal ())

callocBytes :: Int -> IO (Ptr a)
callocBytes n = zeroAligned n 8

callocWith :: Storable a => a -> IO (Ptr a)
callocWith x = zeroAligned (byteCount 1 (sizeOf x)) (alignment x)

calloc :: Storable a => IO (Ptr a)
calloc = callocWith (primZeroVal ())

allocaBytes :: Int -> (Ptr a -> IO b) -> IO b
allocaBytes n f = do
  p <- mallocBytes n
  f p

allocaBytesAligned :: Int -> Int -> (Ptr a -> IO b) -> IO b
allocaBytesAligned n align f = do
  p <- allocAligned n align
  f p

allocaWith :: Storable a => a -> (Ptr a -> IO b) -> IO b
allocaWith x f = allocaBytesAligned (byteCount 1 (sizeOf x)) (alignment x) f

alloca :: Storable a => (Ptr a -> IO b) -> IO b
alloca f = allocaWith (primZeroVal ()) f

reallocBytes :: Ptr a -> Int -> IO (Ptr b)
-- p must be null or the original live base of a Foreign.Marshal allocation.
reallocBytes p n = resizeAligned p n 8

reallocWith :: Storable b => b -> Ptr a -> IO (Ptr b)
reallocWith x p = resizeAligned p (byteCount 1 (sizeOf x)) (alignment x)

realloc :: Storable b => Ptr a -> IO (Ptr b)
realloc p = reallocWith (primZeroVal ()) p

free :: Ptr a -> IO ()
free _ = return ()

finalizerFree :: FunPtr (Ptr a -> IO ())
finalizerFree = nullFunPtr
