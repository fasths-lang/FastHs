module Foreign.Marshal.Array
  ( mallocArray
  , mallocArray0
  , allocaArray
  , allocaArray0
  , reallocArray
  , reallocArray0
  , callocArray
  , callocArray0
  , peekArray
  , peekArray0
  , pokeArray
  , pokeArray0
  , newArray
  , newArray0
  , withArray
  , withArray0
  , withArrayLen
  , withArrayLen0
  , copyArray
  , moveArray
  , lengthArray0
  , advancePtr
  ) where

import FastPrelude
import Foreign.Ptr
import Foreign.Storable
import Foreign.Marshal.Alloc
import Foreign.Marshal.Utils
import Foreign.Marshal.Buffer

mallocArrayWith :: Storable a => a -> Int -> IO (Ptr a)
mallocArrayWith x n = allocAligned (byteCount n (sizeOf x)) (alignment x)

mallocArray :: Storable a => Int -> IO (Ptr a)
mallocArray n = mallocArrayWith (primZeroVal ()) n

mallocArray0 :: Storable a => Int -> IO (Ptr a)
mallocArray0 n = mallocArray (withTerminator n)

allocaArrayWith :: Storable a => a -> Int -> (Ptr a -> IO b) -> IO b
allocaArrayWith x n = allocaBytesAligned (byteCount n (sizeOf x)) (alignment x)

allocaArray :: Storable a => Int -> (Ptr a -> IO b) -> IO b
allocaArray n = allocaArrayWith (primZeroVal ()) n

allocaArray0 :: Storable a => Int -> (Ptr a -> IO b) -> IO b
allocaArray0 n = allocaArray (withTerminator n)

reallocArray :: Storable a => Ptr a -> Int -> IO (Ptr a)
reallocArray ptr n = resizeAligned ptr (byteCount n (sizeOfPtr ptr)) (alignmentPtr ptr)

reallocArray0 :: Storable a => Ptr a -> Int -> IO (Ptr a)
reallocArray0 ptr n = reallocArray ptr (withTerminator n)

callocArrayWith :: Storable a => a -> Int -> IO (Ptr a)
callocArrayWith x n = zeroAligned (byteCount n (sizeOf x)) (alignment x)

callocArray :: Storable a => Int -> IO (Ptr a)
callocArray n = callocArrayWith (primZeroVal ()) n

callocArray0 :: Storable a => Int -> IO (Ptr a)
callocArray0 n = callocArray (withTerminator n)

peekArray :: Storable a => Int -> Ptr a -> IO [a]
peekArray n ptr
  | byteCount n (sizeOfPtr ptr) == 0 = return []
  | otherwise =
      let go i acc
            | i < 0     = return acc
            | otherwise = do
                e <- peekElemOff ptr i
                go (i - 1) (e : acc)
      in go (n - 1) []

peekArray0 :: (Storable a, Eq a) => a -> Ptr a -> IO [a]
peekArray0 marker ptr = do
  n <- lengthArray0 marker ptr
  peekArray n ptr

pokeArray :: Storable a => Ptr a -> [a] -> IO ()
pokeArray ptr xs = go 0 xs
  where
    go _ []     = return ()
    go i (y:ys) = do { pokeElemOff ptr i y; go (i + 1) ys }

pokeArray0 :: Storable a => a -> Ptr a -> [a] -> IO ()
pokeArray0 marker ptr xs = go 0 xs
  where
    go i []     = pokeElemOff ptr i marker
    go i (y:ys) = do { pokeElemOff ptr i y; go (i + 1) ys }

newArray :: Storable a => [a] -> IO (Ptr a)
newArray xs = do
  ptr <- mallocArray (length xs)
  pokeArray ptr xs
  return ptr

newArray0 :: Storable a => a -> [a] -> IO (Ptr a)
newArray0 marker xs = do
  ptr <- mallocArray0 (length xs)
  pokeArray0 marker ptr xs
  return ptr

withArray :: Storable a => [a] -> (Ptr a -> IO b) -> IO b
withArray xs f = withArrayLen xs (\_ p -> f p)

withArrayLen :: Storable a => [a] -> (Int -> Ptr a -> IO b) -> IO b
withArrayLen xs f =
  let n = length xs
  in allocaArray n (\ptr -> do { pokeArray ptr xs; f n ptr })

withArray0 :: Storable a => a -> [a] -> (Ptr a -> IO b) -> IO b
withArray0 marker xs f = withArrayLen0 marker xs (\_ p -> f p)

withArrayLen0 :: Storable a => a -> [a] -> (Int -> Ptr a -> IO b) -> IO b
withArrayLen0 marker xs f =
  let n = length xs
  in allocaArray0 n (\ptr -> do { pokeArray0 marker ptr xs; f n ptr })

copyArray :: Storable a => Ptr a -> Ptr a -> Int -> IO ()
copyArray dst src n = copyBytes dst src (byteCount n (sizeOfPtr dst))

moveArray :: Storable a => Ptr a -> Ptr a -> Int -> IO ()
moveArray dst src n = moveBytes dst src (byteCount n (sizeOfPtr dst))

lengthArray0 :: (Storable a, Eq a) => a -> Ptr a -> IO Int
lengthArray0 marker ptr = go 0
  where
    go i = do
      e <- peekElemOff ptr i
      if e == marker then return i else go (i + 1)

advancePtr :: Storable a => Ptr a -> Int -> Ptr a
advancePtr ptr i = plusPtr ptr (byteOffset i (sizeOfPtr ptr))
