module Foreign.ForeignPtr
  ( ForeignPtr
  , FinalizerPtr
  , FinalizerEnvPtr
  , newForeignPtr
  , newForeignPtr_
  , addForeignPtrFinalizer
  , newForeignPtrEnv
  , addForeignPtrFinalizerEnv
  , withForeignPtr
  , finalizeForeignPtr
  , touchForeignPtr
  , castForeignPtr
  , plusForeignPtr
  , mallocForeignPtr
  , mallocForeignPtrBytes
  , mallocForeignPtrArray
  , mallocForeignPtrArray0
  , unsafeForeignPtrToPtr
  ) where

import FastPrelude
import Foreign.Ptr
import Foreign.Storable
import Foreign.Marshal.Alloc
import Foreign.Marshal.Array

type FinalizerPtr a = FunPtr (Ptr a -> IO ())
type FinalizerEnvPtr env a = FunPtr (Ptr env -> Ptr a -> IO ())

-- Region-scoped ForeignPtr: holds raw pointer and a Ref to a LIFO chain of
-- region-allocated finalizer nodes (fnAddr, envAddr, hasEnv, nextAddr).
data ForeignPtr a = ForeignPtr (Ptr a) (Ref Int)

instance Eq (ForeignPtr a) where
  ForeignPtr p1 _ == ForeignPtr p2 _ = p1 == p2

instance Ord (ForeignPtr a) where
  compare (ForeignPtr p1 _) (ForeignPtr p2 _) = compare p1 p2

instance Show (ForeignPtr a) where
  showsPrec d (ForeignPtr p _) = showsPrec d p

foreign import ccall "dynamic"
  callFinalizer1 :: FunPtr (Ptr () -> IO ()) -> Ptr () -> IO ()

foreign import ccall "dynamic"
  callFinalizerEnv :: FunPtr (Ptr () -> Ptr () -> IO ()) -> Ptr () -> Ptr () -> IO ()

newForeignPtr_ :: Ptr a -> IO (ForeignPtr a)
newForeignPtr_ p = do
  r <- newRef 0
  return (ForeignPtr p r)

addForeignPtrFinalizer :: FinalizerPtr a -> ForeignPtr a -> IO ()
addForeignPtrFinalizer fin (ForeignPtr _ r) =
  if fin == nullFunPtr then return ()
  else do
    prev <- readRef r
    node <- mallocBytes 32
    let base = ptrToAddr node
    IO (\w -> primPokeI64 base (funPtrToAddr fin) w)
    IO (\w -> primPokeI64 (base + 8) 0 w)
    IO (\w -> primPokeI64 (base + 16) 0 w)
    IO (\w -> primPokeI64 (base + 24) prev w)
    writeRef r base

addForeignPtrFinalizerEnv :: FinalizerEnvPtr env a -> Ptr env -> ForeignPtr a -> IO ()
addForeignPtrFinalizerEnv fin env (ForeignPtr _ r) =
  if fin == nullFunPtr then return ()
  else do
    prev <- readRef r
    node <- mallocBytes 32
    let base = ptrToAddr node
    IO (\w -> primPokeI64 base (funPtrToAddr fin) w)
    IO (\w -> primPokeI64 (base + 8) (ptrToAddr env) w)
    IO (\w -> primPokeI64 (base + 16) 1 w)
    IO (\w -> primPokeI64 (base + 24) prev w)
    writeRef r base

newForeignPtr :: FinalizerPtr a -> Ptr a -> IO (ForeignPtr a)
newForeignPtr fin p = do
  fp <- newForeignPtr_ p
  addForeignPtrFinalizer fin fp
  return fp

newForeignPtrEnv :: FinalizerEnvPtr env a -> Ptr env -> Ptr a -> IO (ForeignPtr a)
newForeignPtrEnv fin env p = do
  fp <- newForeignPtr_ p
  addForeignPtrFinalizerEnv fin env fp
  return fp

withForeignPtr :: ForeignPtr a -> (Ptr a -> IO b) -> IO b
withForeignPtr (ForeignPtr p _) f = f p

finalizeForeignPtr :: ForeignPtr a -> IO ()
finalizeForeignPtr (ForeignPtr p r) = do
  headNode <- readRef r
  writeRef r 0
  runNodes headNode
  where
    vp = castPtr p
    runNodes 0 = return ()
    runNodes addr = do
      fnAddr  <- IO (\w -> primPeekI64 addr w)
      envAddr <- IO (\w -> primPeekI64 (addr + 8) w)
      hasEnv  <- IO (\w -> primPeekI64 (addr + 16) w)
      next    <- IO (\w -> primPeekI64 (addr + 24) w)
      if fnAddr /= 0 then
        if hasEnv /= 0
        then callFinalizerEnv (addrToFunPtr fnAddr) (addrToPtr envAddr) vp
        else callFinalizer1 (addrToFunPtr fnAddr) vp
      else return ()
      runNodes next

touchForeignPtr :: ForeignPtr a -> IO ()
touchForeignPtr _ = return ()

castForeignPtr :: ForeignPtr a -> ForeignPtr b
castForeignPtr (ForeignPtr p r) = ForeignPtr (castPtr p) r

plusForeignPtr :: ForeignPtr a -> Int -> ForeignPtr b
plusForeignPtr (ForeignPtr p r) off = ForeignPtr (plusPtr p off) r

unsafeForeignPtrToPtr :: ForeignPtr a -> Ptr a
unsafeForeignPtrToPtr (ForeignPtr p _) = p

mallocForeignPtr :: Storable a => IO (ForeignPtr a)
mallocForeignPtr = do
  p <- malloc
  newForeignPtr_ p

mallocForeignPtrBytes :: Int -> IO (ForeignPtr a)
mallocForeignPtrBytes n = do
  p <- mallocBytes n
  newForeignPtr_ p

mallocForeignPtrArray :: Storable a => Int -> IO (ForeignPtr a)
mallocForeignPtrArray n = do
  p <- mallocArray n
  newForeignPtr_ p

mallocForeignPtrArray0 :: Storable a => Int -> IO (ForeignPtr a)
mallocForeignPtrArray0 n = do
  p <- mallocArray0 n
  newForeignPtr_ p
