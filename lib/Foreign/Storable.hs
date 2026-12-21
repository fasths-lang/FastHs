module Foreign.Storable
  ( Storable
    ( sizeOf
    , alignment
    , peekElemOff
    , pokeElemOff
    , peekByteOff
    , pokeByteOff
    , peek
    , poke
    )
  , sizeOfPtr
  , alignmentPtr
  ) where

import FastPrelude
import Data.Int
import Data.Word
import Foreign.Ptr
import Foreign.StablePtr

ptrElemDummy :: Ptr a -> a
ptrElemDummy _ = primZeroVal ()

sizeOfPtr :: Storable a => Ptr a -> Int
sizeOfPtr p = sizeOf (ptrElemDummy p)

alignmentPtr :: Storable a => Ptr a -> Int
alignmentPtr p = alignment (ptrElemDummy p)

class Storable a where
  sizeOf      :: a -> Int
  alignment   :: a -> Int
  peekElemOff :: Ptr a -> Int -> IO a
  pokeElemOff :: Ptr a -> Int -> a -> IO ()
  peekByteOff :: Ptr b -> Int -> IO a
  pokeByteOff :: Ptr b -> Int -> a -> IO ()
  peek        :: Ptr a -> IO a
  poke        :: Ptr a -> a -> IO ()

  peekElemOff ptr off = peekByteOff ptr (off * sizeOfPtr ptr)
  pokeElemOff ptr off val = pokeByteOff ptr (off * sizeOf val) val
  peekByteOff ptr off = peek (plusPtr ptr off)
  pokeByteOff ptr off val = poke (plusPtr ptr off) val
  peek ptr = peekElemOff ptr 0
  poke ptr val = pokeElemOff ptr 0 val

instance Storable Bool where
  sizeOf _ = 1
  alignment _ = 1
  peek p = IO (\w -> primPeekU8 (ptrToAddr p) w /= 0)
  poke p b = IO (\w -> primPokeI8 (ptrToAddr p) (if b then 1 else 0) w)

instance Storable Char where
  sizeOf _ = 4
  alignment _ = 4
  peek p = IO (\w -> chr (primPeekU32 (ptrToAddr p) w))
  poke p c = IO (\w -> primPokeI32 (ptrToAddr p) (ord c) w)

instance Storable Int where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> primPeekI64 (ptrToAddr p) w)
  poke p x = IO (\w -> primPokeI64 (ptrToAddr p) x w)

instance Storable Int8 where
  sizeOf _ = 1
  alignment _ = 1
  peek p = IO (\w -> fromIntegral (primPeekI8 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI8 (ptrToAddr p) (fromIntegral x) w)

instance Storable Int16 where
  sizeOf _ = 2
  alignment _ = 2
  peek p = IO (\w -> fromIntegral (primPeekI16 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI16 (ptrToAddr p) (fromIntegral x) w)

instance Storable Int32 where
  sizeOf _ = 4
  alignment _ = 4
  peek p = IO (\w -> fromIntegral (primPeekI32 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI32 (ptrToAddr p) (fromIntegral x) w)

instance Storable Int64 where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> fromIntegral (primPeekI64 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI64 (ptrToAddr p) (fromIntegral x) w)

instance Storable Word where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> fromIntegral (primPeekI64 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI64 (ptrToAddr p) (fromIntegral x) w)

instance Storable Word8 where
  sizeOf _ = 1
  alignment _ = 1
  peek p = IO (\w -> fromIntegral (primPeekU8 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI8 (ptrToAddr p) (fromIntegral x) w)

instance Storable Word16 where
  sizeOf _ = 2
  alignment _ = 2
  peek p = IO (\w -> fromIntegral (primPeekU16 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI16 (ptrToAddr p) (fromIntegral x) w)

instance Storable Word32 where
  sizeOf _ = 4
  alignment _ = 4
  peek p = IO (\w -> fromIntegral (primPeekU32 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI32 (ptrToAddr p) (fromIntegral x) w)

instance Storable Word64 where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> fromIntegral (primPeekI64 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI64 (ptrToAddr p) (fromIntegral x) w)

instance Storable Float where
  sizeOf _ = 4
  alignment _ = 4
  peek p = IO (\w -> primPeekF32 (ptrToAddr p) w)
  poke p x = IO (\w -> primPokeF32 (ptrToAddr p) x w)

instance Storable Double where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> primPeekF64 (ptrToAddr p) w)
  poke p x = IO (\w -> primPokeF64 (ptrToAddr p) x w)

instance Storable (Ptr a) where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> addrToPtr (primPeekI64 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI64 (ptrToAddr p) (ptrToAddr x) w)

instance Storable (FunPtr a) where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> addrToFunPtr (primPeekI64 (ptrToAddr p) w))
  poke p x = IO (\w -> primPokeI64 (ptrToAddr p) (funPtrToAddr x) w)

instance Storable IntPtr where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> IntPtr (primPeekI64 (ptrToAddr p) w))
  poke p (IntPtr x) = IO (\w -> primPokeI64 (ptrToAddr p) x w)

instance Storable WordPtr where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> WordPtr (fromIntegral (primPeekI64 (ptrToAddr p) w)))
  poke p (WordPtr x) = IO (\w -> primPokeI64 (ptrToAddr p) (fromIntegral x) w)

instance Storable (StablePtr a) where
  sizeOf _ = 8
  alignment _ = 8
  peek p = IO (\w -> castPtrToStablePtr (addrToPtr (primPeekI64 (ptrToAddr p) w)))
  poke p x = IO (\w -> primPokeI64 (ptrToAddr p) (ptrToAddr (castStablePtrToPtr x)) w)
