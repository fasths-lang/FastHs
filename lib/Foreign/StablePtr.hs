module Foreign.StablePtr
  ( StablePtr
  , newStablePtr
  , deRefStablePtr
  , freeStablePtr
  , castStablePtrToPtr
  , castPtrToStablePtr
  ) where

import FastPrelude
import Foreign.Ptr

-- Region-scoped StablePtr backed by a region-allocated Ref cell (zero malloc).
newtype StablePtr a = StablePtr Int
  deriving (Eq)

castStablePtrToPtr :: StablePtr a -> Ptr ()
castStablePtrToPtr (StablePtr a) = addrToPtr a

castPtrToStablePtr :: Ptr () -> StablePtr a
castPtrToStablePtr p = StablePtr (ptrToAddr p)

newStablePtr :: a -> IO (StablePtr a)
newStablePtr x = do
  r <- newRef x
  return (StablePtr (primRefToAddr r))

deRefStablePtr :: StablePtr a -> IO a
deRefStablePtr (StablePtr a) = readRef (primAddrToRef a)

freeStablePtr :: StablePtr a -> IO ()
freeStablePtr _ = return ()
