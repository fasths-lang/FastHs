module Foreign.Ptr
  ( Ptr
  , nullPtr
  , castPtr
  , plusPtr
  , alignPtr
  , minusPtr
  , FunPtr
  , nullFunPtr
  , castFunPtr
  , castFunPtrToPtr
  , castPtrToFunPtr
  , freeHaskellFunPtr
  , IntPtr(..)
  , ptrToIntPtr
  , intPtrToPtr
  , WordPtr(..)
  , ptrToWordPtr
  , wordPtrToPtr
  , ptrToAddr
  , addrToPtr
  , funPtrToAddr
  , addrToFunPtr
  ) where

import FastPrelude
import Data.Bits
import Data.Word (Word)

newtype Ptr a = Ptr Int
  deriving (Eq, Ord)

newtype FunPtr a = FunPtr Int
  deriving (Eq, Ord)

newtype IntPtr = IntPtr Int
  deriving (Eq, Ord, Bounded, Show, Read)

newtype WordPtr = WordPtr Word
  deriving (Eq, Ord, Bounded, Show, Read)

instance Enum IntPtr where
  toEnum n = IntPtr n
  fromEnum (IntPtr n) = n

instance Enum WordPtr where
  toEnum n = WordPtr (toEnum n)
  fromEnum (WordPtr w) = fromEnum w

ptrToAddr :: Ptr a -> Int
ptrToAddr (Ptr a) = a

addrToPtr :: Int -> Ptr a
addrToPtr = Ptr

funPtrToAddr :: FunPtr a -> Int
funPtrToAddr (FunPtr a) = a

addrToFunPtr :: Int -> FunPtr a
addrToFunPtr = FunPtr

showHexAddr :: Int -> ShowS
showHexAddr n0 =
  let hexDigit d = chr (if d < 10 then ord '0' + d else ord 'a' + d - 10)
      go 0 acc = if null acc then "0" else acc
      go u acc = go (uquotI u 16) (hexDigit (uremI u 16) : acc)
  in showString "0x" . showString (go n0 [])

instance Show (Ptr a) where
  showsPrec _ (Ptr a) = showHexAddr a

instance Show (FunPtr a) where
  showsPrec _ (FunPtr a) = showHexAddr a

nullPtr :: Ptr a
nullPtr = Ptr 0

castPtr :: Ptr a -> Ptr b
castPtr (Ptr a) = Ptr a

plusPtr :: Ptr a -> Int -> Ptr b
plusPtr (Ptr a) off = Ptr (a + off)

alignPtr :: Ptr a -> Int -> Ptr a
alignPtr p@(Ptr a) align =
  if align <= 1 then p
  else let r = uremI a align
       in if r == 0 then p else Ptr (a + (align - r))

minusPtr :: Ptr a -> Ptr b -> Int
minusPtr (Ptr a) (Ptr b) = a - b

nullFunPtr :: FunPtr a
nullFunPtr = FunPtr 0

castFunPtr :: FunPtr a -> FunPtr b
castFunPtr (FunPtr a) = FunPtr a

castFunPtrToPtr :: FunPtr a -> Ptr b
castFunPtrToPtr (FunPtr a) = Ptr a

castPtrToFunPtr :: Ptr a -> FunPtr b
castPtrToFunPtr (Ptr a) = FunPtr a

freeHaskellFunPtr :: FunPtr a -> IO ()
freeHaskellFunPtr _ = return ()

instance Num IntPtr where
  IntPtr a + IntPtr b = IntPtr (a + b)
  IntPtr a - IntPtr b = IntPtr (a - b)
  IntPtr a * IntPtr b = IntPtr (a * b)
  negate (IntPtr a) = IntPtr (negate a)
  abs (IntPtr a) = IntPtr (abs a)
  signum (IntPtr a) = IntPtr (signum a)
  fromInteger n = IntPtr (fromInteger n)

instance Real IntPtr where
  toRational (IntPtr a) = toRational a

instance Integral IntPtr where
  quot (IntPtr a) (IntPtr b) = IntPtr (quot a b)
  rem (IntPtr a) (IntPtr b) = IntPtr (rem a b)
  toInteger (IntPtr a) = toInteger a

instance Bits IntPtr where
  IntPtr a .&. IntPtr b = IntPtr (a .&. b)
  IntPtr a .|. IntPtr b = IntPtr (a .|. b)
  xor (IntPtr a) (IntPtr b) = IntPtr (xor a b)
  complement (IntPtr a) = IntPtr (complement a)
  zeroBits = IntPtr 0
  bit i = IntPtr (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL (IntPtr a) i = IntPtr (shiftL a i)
  shiftR (IntPtr a) i = IntPtr (shiftR a i)
  rotateL (IntPtr a) i = IntPtr (rotateL a i)
  rotateR (IntPtr a) i = IntPtr (rotateR a i)
  popCount (IntPtr a) = popCount a

instance Num WordPtr where
  WordPtr a + WordPtr b = WordPtr (a + b)
  WordPtr a - WordPtr b = WordPtr (a - b)
  WordPtr a * WordPtr b = WordPtr (a * b)
  negate (WordPtr a) = WordPtr (negate a)
  abs w = w
  signum (WordPtr a) = WordPtr (signum a)
  fromInteger n = WordPtr (fromInteger n)

instance Real WordPtr where
  toRational (WordPtr a) = toRational a

instance Integral WordPtr where
  quot (WordPtr a) (WordPtr b) = WordPtr (quot a b)
  rem (WordPtr a) (WordPtr b) = WordPtr (rem a b)
  toInteger (WordPtr a) = toInteger a

instance Bits WordPtr where
  WordPtr a .&. WordPtr b = WordPtr (a .&. b)
  WordPtr a .|. WordPtr b = WordPtr (a .|. b)
  xor (WordPtr a) (WordPtr b) = WordPtr (xor a b)
  complement (WordPtr a) = WordPtr (complement a)
  zeroBits = WordPtr 0
  bit i = WordPtr (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (WordPtr a) i = WordPtr (shiftL a i)
  shiftR (WordPtr a) i = WordPtr (shiftR a i)
  rotateL (WordPtr a) i = WordPtr (rotateL a i)
  rotateR (WordPtr a) i = WordPtr (rotateR a i)
  popCount (WordPtr a) = popCount a

ptrToIntPtr :: Ptr a -> IntPtr
ptrToIntPtr (Ptr a) = IntPtr a

intPtrToPtr :: IntPtr -> Ptr a
intPtrToPtr (IntPtr a) = Ptr a

ptrToWordPtr :: Ptr a -> WordPtr
ptrToWordPtr (Ptr a) = WordPtr (fromIntegral a)

wordPtrToPtr :: WordPtr -> Ptr a
wordPtrToPtr (WordPtr w) = Ptr (fromIntegral w)
