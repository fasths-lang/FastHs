module Foreign.C.Types
  ( CChar(..)
  , CSChar(..)
  , CUChar(..)
  , CShort(..)
  , CUShort(..)
  , CInt(..)
  , CUInt(..)
  , CLong(..)
  , CULong(..)
  , CPtrdiff(..)
  , CSize(..)
  , CWchar(..)
  , CSigAtomic(..)
  , CLLong(..)
  , CULLong(..)
  , CIntPtr(..)
  , CUIntPtr(..)
  , CIntMax(..)
  , CUIntMax(..)
  , CBool(..)
  , CClock(..)
  , CTime(..)
  , CUSeconds(..)
  , CSUSeconds(..)
  , CFloat(..)
  , CDouble(..)
  , CFile
  , CFpos
  , CJmpBuf
  ) where

import FastPrelude
import Data.Int
import Data.Word
import Data.Bits
import Foreign.Ptr
import Foreign.Storable

-- =========================================================================
-- Standard Haskell 2010 C Integral Types (LP64 ABI)
-- =========================================================================

newtype CChar = CChar Int8 deriving (Eq, Ord, Bounded)
newtype CSChar = CSChar Int8 deriving (Eq, Ord, Bounded)
newtype CUChar = CUChar Word8 deriving (Eq, Ord, Bounded)
newtype CShort = CShort Int16 deriving (Eq, Ord, Bounded)
newtype CUShort = CUShort Word16 deriving (Eq, Ord, Bounded)
newtype CInt = CInt Int32 deriving (Eq, Ord, Bounded)
newtype CUInt = CUInt Word32 deriving (Eq, Ord, Bounded)
newtype CLong = CLong Int64 deriving (Eq, Ord, Bounded)
newtype CULong = CULong Word64 deriving (Eq, Ord, Bounded)
newtype CPtrdiff = CPtrdiff Int64 deriving (Eq, Ord, Bounded)
newtype CSize = CSize Word64 deriving (Eq, Ord, Bounded)
newtype CWchar = CWchar Int32 deriving (Eq, Ord, Bounded)
newtype CSigAtomic = CSigAtomic Int32 deriving (Eq, Ord, Bounded)
newtype CLLong = CLLong Int64 deriving (Eq, Ord, Bounded)
newtype CULLong = CULLong Word64 deriving (Eq, Ord, Bounded)
newtype CIntPtr = CIntPtr Int64 deriving (Eq, Ord, Bounded)
newtype CUIntPtr = CUIntPtr Word64 deriving (Eq, Ord, Bounded)
newtype CIntMax = CIntMax Int64 deriving (Eq, Ord, Bounded)
newtype CUIntMax = CUIntMax Word64 deriving (Eq, Ord, Bounded)
newtype CBool = CBool Word8 deriving (Eq, Ord, Bounded)

newtype CClock = CClock Int64 deriving (Eq, Ord)
newtype CTime = CTime Int64 deriving (Eq, Ord)
newtype CUSeconds = CUSeconds Word32 deriving (Eq, Ord)
newtype CSUSeconds = CSUSeconds Int64 deriving (Eq, Ord)

instance Enum CChar      where { toEnum n = CChar (toEnum n);      fromEnum (CChar x)      = fromEnum x }
instance Enum CSChar     where { toEnum n = CSChar (toEnum n);     fromEnum (CSChar x)     = fromEnum x }
instance Enum CUChar     where { toEnum n = CUChar (toEnum n);     fromEnum (CUChar x)     = fromEnum x }
instance Enum CShort     where { toEnum n = CShort (toEnum n);     fromEnum (CShort x)     = fromEnum x }
instance Enum CUShort    where { toEnum n = CUShort (toEnum n);    fromEnum (CUShort x)    = fromEnum x }
instance Enum CInt       where { toEnum n = CInt (toEnum n);       fromEnum (CInt x)       = fromEnum x }
instance Enum CUInt      where { toEnum n = CUInt (toEnum n);      fromEnum (CUInt x)      = fromEnum x }
instance Enum CLong      where { toEnum n = CLong (toEnum n);      fromEnum (CLong x)      = fromEnum x }
instance Enum CULong     where { toEnum n = CULong (toEnum n);     fromEnum (CULong x)     = fromEnum x }
instance Enum CPtrdiff   where { toEnum n = CPtrdiff (toEnum n);   fromEnum (CPtrdiff x)   = fromEnum x }
instance Enum CSize      where { toEnum n = CSize (toEnum n);      fromEnum (CSize x)      = fromEnum x }
instance Enum CWchar     where { toEnum n = CWchar (toEnum n);     fromEnum (CWchar x)     = fromEnum x }
instance Enum CSigAtomic where { toEnum n = CSigAtomic (toEnum n); fromEnum (CSigAtomic x) = fromEnum x }
instance Enum CLLong     where { toEnum n = CLLong (toEnum n);     fromEnum (CLLong x)     = fromEnum x }
instance Enum CULLong    where { toEnum n = CULLong (toEnum n);    fromEnum (CULLong x)    = fromEnum x }
instance Enum CIntPtr    where { toEnum n = CIntPtr (toEnum n);    fromEnum (CIntPtr x)    = fromEnum x }
instance Enum CUIntPtr   where { toEnum n = CUIntPtr (toEnum n);   fromEnum (CUIntPtr x)   = fromEnum x }
instance Enum CIntMax    where { toEnum n = CIntMax (toEnum n);    fromEnum (CIntMax x)    = fromEnum x }
instance Enum CUIntMax   where { toEnum n = CUIntMax (toEnum n);   fromEnum (CUIntMax x)   = fromEnum x }
instance Enum CBool      where { toEnum n = CBool (toEnum n);      fromEnum (CBool x)      = fromEnum x }
instance Enum CClock     where { toEnum n = CClock (toEnum n);     fromEnum (CClock x)     = fromEnum x }
instance Enum CTime      where { toEnum n = CTime (toEnum n);      fromEnum (CTime x)      = fromEnum x }
instance Enum CUSeconds  where { toEnum n = CUSeconds (toEnum n);  fromEnum (CUSeconds x)  = fromEnum x }
instance Enum CSUSeconds where { toEnum n = CSUSeconds (toEnum n); fromEnum (CSUSeconds x) = fromEnum x }

newtype CFloat = CFloat Float deriving (Eq, Ord)
newtype CDouble = CDouble Double deriving (Eq, Ord)

data CFile = CFile
data CFpos = CFpos
data CJmpBuf = CJmpBuf

-- Show / Read
instance Show CChar      where showsPrec p (CChar x)      = showsPrec p x
instance Show CSChar     where showsPrec p (CSChar x)     = showsPrec p x
instance Show CUChar     where showsPrec p (CUChar x)     = showsPrec p x
instance Show CShort     where showsPrec p (CShort x)     = showsPrec p x
instance Show CUShort    where showsPrec p (CUShort x)    = showsPrec p x
instance Show CInt       where showsPrec p (CInt x)       = showsPrec p x
instance Show CUInt      where showsPrec p (CUInt x)      = showsPrec p x
instance Show CLong      where showsPrec p (CLong x)      = showsPrec p x
instance Show CULong     where showsPrec p (CULong x)     = showsPrec p x
instance Show CPtrdiff   where showsPrec p (CPtrdiff x)   = showsPrec p x
instance Show CSize      where showsPrec p (CSize x)      = showsPrec p x
instance Show CWchar     where showsPrec p (CWchar x)     = showsPrec p x
instance Show CSigAtomic where showsPrec p (CSigAtomic x) = showsPrec p x
instance Show CLLong     where showsPrec p (CLLong x)     = showsPrec p x
instance Show CULLong    where showsPrec p (CULLong x)    = showsPrec p x
instance Show CIntPtr    where showsPrec p (CIntPtr x)    = showsPrec p x
instance Show CUIntPtr   where showsPrec p (CUIntPtr x)   = showsPrec p x
instance Show CIntMax    where showsPrec p (CIntMax x)    = showsPrec p x
instance Show CUIntMax   where showsPrec p (CUIntMax x)   = showsPrec p x
instance Show CBool      where showsPrec p (CBool x)      = showsPrec p x
instance Show CClock     where showsPrec p (CClock x)     = showsPrec p x
instance Show CTime      where showsPrec p (CTime x)      = showsPrec p x
instance Show CUSeconds  where showsPrec p (CUSeconds x)  = showsPrec p x
instance Show CSUSeconds where showsPrec p (CSUSeconds x) = showsPrec p x
instance Show CFloat     where showsPrec p (CFloat x)     = showsPrec p x
instance Show CDouble    where showsPrec p (CDouble x)    = showsPrec p x

mapRead :: (a -> b) -> ReadS a -> ReadS b
mapRead f r s = map (\(x, rest) -> (f x, rest)) (r s)

instance Read CChar      where readsPrec p = mapRead CChar      (readsPrec p)
instance Read CSChar     where readsPrec p = mapRead CSChar     (readsPrec p)
instance Read CUChar     where readsPrec p = mapRead CUChar     (readsPrec p)
instance Read CShort     where readsPrec p = mapRead CShort     (readsPrec p)
instance Read CUShort    where readsPrec p = mapRead CUShort    (readsPrec p)
instance Read CInt       where readsPrec p = mapRead CInt       (readsPrec p)
instance Read CUInt      where readsPrec p = mapRead CUInt      (readsPrec p)
instance Read CLong      where readsPrec p = mapRead CLong      (readsPrec p)
instance Read CULong     where readsPrec p = mapRead CULong     (readsPrec p)
instance Read CPtrdiff   where readsPrec p = mapRead CPtrdiff   (readsPrec p)
instance Read CSize      where readsPrec p = mapRead CSize      (readsPrec p)
instance Read CWchar     where readsPrec p = mapRead CWchar     (readsPrec p)
instance Read CSigAtomic where readsPrec p = mapRead CSigAtomic (readsPrec p)
instance Read CLLong     where readsPrec p = mapRead CLLong     (readsPrec p)
instance Read CULLong    where readsPrec p = mapRead CULLong    (readsPrec p)
instance Read CIntPtr    where readsPrec p = mapRead CIntPtr    (readsPrec p)
instance Read CUIntPtr   where readsPrec p = mapRead CUIntPtr   (readsPrec p)
instance Read CIntMax    where readsPrec p = mapRead CIntMax    (readsPrec p)
instance Read CUIntMax   where readsPrec p = mapRead CUIntMax   (readsPrec p)
instance Read CBool      where readsPrec p = mapRead CBool      (readsPrec p)
instance Read CClock     where readsPrec p = mapRead CClock     (readsPrec p)
instance Read CTime      where readsPrec p = mapRead CTime      (readsPrec p)
instance Read CUSeconds  where readsPrec p = mapRead CUSeconds  (readsPrec p)
instance Read CSUSeconds where readsPrec p = mapRead CSUSeconds (readsPrec p)
instance Read CFloat     where readsPrec p = mapRead CFloat     (readsPrec p)
instance Read CDouble    where readsPrec p = mapRead CDouble    (readsPrec p)

-- Num / Real / Integral / Bits / Storable for C integral types

instance Num CChar where
  CChar a + CChar b = CChar (a + b)
  CChar a - CChar b = CChar (a - b)
  CChar a * CChar b = CChar (a * b)
  negate (CChar a) = CChar (negate a)
  abs (CChar a) = CChar (abs a)
  signum (CChar a) = CChar (signum a)
  fromInteger n = CChar (fromInteger n)
instance Real CChar where toRational (CChar a) = toRational a
instance Integral CChar where
  quot (CChar a) (CChar b) = CChar (quot a b)
  rem (CChar a) (CChar b) = CChar (rem a b)
  toInteger (CChar a) = toInteger a
instance Bits CChar where
  CChar a .&. CChar b = CChar (a .&. b)
  CChar a .|. CChar b = CChar (a .|. b)
  xor (CChar a) (CChar b) = CChar (xor a b)
  complement (CChar a) = CChar (complement a)
  zeroBits = CChar zeroBits
  bit i = CChar (bit i)
  bitSizeMaybe _ = Just 8
  isSigned _ = True
  shiftL (CChar a) i = CChar (shiftL a i)
  shiftR (CChar a) i = CChar (shiftR a i)
  rotateL (CChar a) i = CChar (rotateL a i)
  rotateR (CChar a) i = CChar (rotateR a i)
  popCount (CChar a) = popCount a
instance Storable CChar where
  sizeOf _ = 1
  alignment _ = 1
  peek p = fmap CChar (peek (castPtr p))
  poke p (CChar a) = poke (castPtr p) a

instance Num CSChar where
  CSChar a + CSChar b = CSChar (a + b)
  CSChar a - CSChar b = CSChar (a - b)
  CSChar a * CSChar b = CSChar (a * b)
  negate (CSChar a) = CSChar (negate a)
  abs (CSChar a) = CSChar (abs a)
  signum (CSChar a) = CSChar (signum a)
  fromInteger n = CSChar (fromInteger n)
instance Real CSChar where toRational (CSChar a) = toRational a
instance Integral CSChar where
  quot (CSChar a) (CSChar b) = CSChar (quot a b)
  rem (CSChar a) (CSChar b) = CSChar (rem a b)
  toInteger (CSChar a) = toInteger a
instance Bits CSChar where
  CSChar a .&. CSChar b = CSChar (a .&. b)
  CSChar a .|. CSChar b = CSChar (a .|. b)
  xor (CSChar a) (CSChar b) = CSChar (xor a b)
  complement (CSChar a) = CSChar (complement a)
  zeroBits = CSChar zeroBits
  bit i = CSChar (bit i)
  bitSizeMaybe _ = Just 8
  isSigned _ = True
  shiftL (CSChar a) i = CSChar (shiftL a i)
  shiftR (CSChar a) i = CSChar (shiftR a i)
  rotateL (CSChar a) i = CSChar (rotateL a i)
  rotateR (CSChar a) i = CSChar (rotateR a i)
  popCount (CSChar a) = popCount a
instance Storable CSChar where
  sizeOf _ = 1
  alignment _ = 1
  peek p = fmap CSChar (peek (castPtr p))
  poke p (CSChar a) = poke (castPtr p) a

instance Num CUChar where
  CUChar a + CUChar b = CUChar (a + b)
  CUChar a - CUChar b = CUChar (a - b)
  CUChar a * CUChar b = CUChar (a * b)
  negate (CUChar a) = CUChar (negate a)
  abs (CUChar a) = CUChar (abs a)
  signum (CUChar a) = CUChar (signum a)
  fromInteger n = CUChar (fromInteger n)
instance Real CUChar where toRational (CUChar a) = toRational a
instance Integral CUChar where
  quot (CUChar a) (CUChar b) = CUChar (quot a b)
  rem (CUChar a) (CUChar b) = CUChar (rem a b)
  toInteger (CUChar a) = toInteger a
instance Bits CUChar where
  CUChar a .&. CUChar b = CUChar (a .&. b)
  CUChar a .|. CUChar b = CUChar (a .|. b)
  xor (CUChar a) (CUChar b) = CUChar (xor a b)
  complement (CUChar a) = CUChar (complement a)
  zeroBits = CUChar zeroBits
  bit i = CUChar (bit i)
  bitSizeMaybe _ = Just 8
  isSigned _ = False
  shiftL (CUChar a) i = CUChar (shiftL a i)
  shiftR (CUChar a) i = CUChar (shiftR a i)
  rotateL (CUChar a) i = CUChar (rotateL a i)
  rotateR (CUChar a) i = CUChar (rotateR a i)
  popCount (CUChar a) = popCount a
instance Storable CUChar where
  sizeOf _ = 1
  alignment _ = 1
  peek p = fmap CUChar (peek (castPtr p))
  poke p (CUChar a) = poke (castPtr p) a

instance Num CShort where
  CShort a + CShort b = CShort (a + b)
  CShort a - CShort b = CShort (a - b)
  CShort a * CShort b = CShort (a * b)
  negate (CShort a) = CShort (negate a)
  abs (CShort a) = CShort (abs a)
  signum (CShort a) = CShort (signum a)
  fromInteger n = CShort (fromInteger n)
instance Real CShort where toRational (CShort a) = toRational a
instance Integral CShort where
  quot (CShort a) (CShort b) = CShort (quot a b)
  rem (CShort a) (CShort b) = CShort (rem a b)
  toInteger (CShort a) = toInteger a
instance Bits CShort where
  CShort a .&. CShort b = CShort (a .&. b)
  CShort a .|. CShort b = CShort (a .|. b)
  xor (CShort a) (CShort b) = CShort (xor a b)
  complement (CShort a) = CShort (complement a)
  zeroBits = CShort zeroBits
  bit i = CShort (bit i)
  bitSizeMaybe _ = Just 16
  isSigned _ = True
  shiftL (CShort a) i = CShort (shiftL a i)
  shiftR (CShort a) i = CShort (shiftR a i)
  rotateL (CShort a) i = CShort (rotateL a i)
  rotateR (CShort a) i = CShort (rotateR a i)
  popCount (CShort a) = popCount a
instance Storable CShort where
  sizeOf _ = 2
  alignment _ = 2
  peek p = fmap CShort (peek (castPtr p))
  poke p (CShort a) = poke (castPtr p) a

instance Num CUShort where
  CUShort a + CUShort b = CUShort (a + b)
  CUShort a - CUShort b = CUShort (a - b)
  CUShort a * CUShort b = CUShort (a * b)
  negate (CUShort a) = CUShort (negate a)
  abs (CUShort a) = CUShort (abs a)
  signum (CUShort a) = CUShort (signum a)
  fromInteger n = CUShort (fromInteger n)
instance Real CUShort where toRational (CUShort a) = toRational a
instance Integral CUShort where
  quot (CUShort a) (CUShort b) = CUShort (quot a b)
  rem (CUShort a) (CUShort b) = CUShort (rem a b)
  toInteger (CUShort a) = toInteger a
instance Bits CUShort where
  CUShort a .&. CUShort b = CUShort (a .&. b)
  CUShort a .|. CUShort b = CUShort (a .|. b)
  xor (CUShort a) (CUShort b) = CUShort (xor a b)
  complement (CUShort a) = CUShort (complement a)
  zeroBits = CUShort zeroBits
  bit i = CUShort (bit i)
  bitSizeMaybe _ = Just 16
  isSigned _ = False
  shiftL (CUShort a) i = CUShort (shiftL a i)
  shiftR (CUShort a) i = CUShort (shiftR a i)
  rotateL (CUShort a) i = CUShort (rotateL a i)
  rotateR (CUShort a) i = CUShort (rotateR a i)
  popCount (CUShort a) = popCount a
instance Storable CUShort where
  sizeOf _ = 2
  alignment _ = 2
  peek p = fmap CUShort (peek (castPtr p))
  poke p (CUShort a) = poke (castPtr p) a

instance Num CInt where
  CInt a + CInt b = CInt (a + b)
  CInt a - CInt b = CInt (a - b)
  CInt a * CInt b = CInt (a * b)
  negate (CInt a) = CInt (negate a)
  abs (CInt a) = CInt (abs a)
  signum (CInt a) = CInt (signum a)
  fromInteger n = CInt (fromInteger n)
instance Real CInt where toRational (CInt a) = toRational a
instance Integral CInt where
  quot (CInt a) (CInt b) = CInt (quot a b)
  rem (CInt a) (CInt b) = CInt (rem a b)
  toInteger (CInt a) = toInteger a
instance Bits CInt where
  CInt a .&. CInt b = CInt (a .&. b)
  CInt a .|. CInt b = CInt (a .|. b)
  xor (CInt a) (CInt b) = CInt (xor a b)
  complement (CInt a) = CInt (complement a)
  zeroBits = CInt zeroBits
  bit i = CInt (bit i)
  bitSizeMaybe _ = Just 32
  isSigned _ = True
  shiftL (CInt a) i = CInt (shiftL a i)
  shiftR (CInt a) i = CInt (shiftR a i)
  rotateL (CInt a) i = CInt (rotateL a i)
  rotateR (CInt a) i = CInt (rotateR a i)
  popCount (CInt a) = popCount a
instance Storable CInt where
  sizeOf _ = 4
  alignment _ = 4
  peek p = fmap CInt (peek (castPtr p))
  poke p (CInt a) = poke (castPtr p) a

instance Num CUInt where
  CUInt a + CUInt b = CUInt (a + b)
  CUInt a - CUInt b = CUInt (a - b)
  CUInt a * CUInt b = CUInt (a * b)
  negate (CUInt a) = CUInt (negate a)
  abs (CUInt a) = CUInt (abs a)
  signum (CUInt a) = CUInt (signum a)
  fromInteger n = CUInt (fromInteger n)
instance Real CUInt where toRational (CUInt a) = toRational a
instance Integral CUInt where
  quot (CUInt a) (CUInt b) = CUInt (quot a b)
  rem (CUInt a) (CUInt b) = CUInt (rem a b)
  toInteger (CUInt a) = toInteger a
instance Bits CUInt where
  CUInt a .&. CUInt b = CUInt (a .&. b)
  CUInt a .|. CUInt b = CUInt (a .|. b)
  xor (CUInt a) (CUInt b) = CUInt (xor a b)
  complement (CUInt a) = CUInt (complement a)
  zeroBits = CUInt zeroBits
  bit i = CUInt (bit i)
  bitSizeMaybe _ = Just 32
  isSigned _ = False
  shiftL (CUInt a) i = CUInt (shiftL a i)
  shiftR (CUInt a) i = CUInt (shiftR a i)
  rotateL (CUInt a) i = CUInt (rotateL a i)
  rotateR (CUInt a) i = CUInt (rotateR a i)
  popCount (CUInt a) = popCount a
instance Storable CUInt where
  sizeOf _ = 4
  alignment _ = 4
  peek p = fmap CUInt (peek (castPtr p))
  poke p (CUInt a) = poke (castPtr p) a

instance Num CLong where
  CLong a + CLong b = CLong (a + b)
  CLong a - CLong b = CLong (a - b)
  CLong a * CLong b = CLong (a * b)
  negate (CLong a) = CLong (negate a)
  abs (CLong a) = CLong (abs a)
  signum (CLong a) = CLong (signum a)
  fromInteger n = CLong (fromInteger n)
instance Real CLong where toRational (CLong a) = toRational a
instance Integral CLong where
  quot (CLong a) (CLong b) = CLong (quot a b)
  rem (CLong a) (CLong b) = CLong (rem a b)
  toInteger (CLong a) = toInteger a
instance Bits CLong where
  CLong a .&. CLong b = CLong (a .&. b)
  CLong a .|. CLong b = CLong (a .|. b)
  xor (CLong a) (CLong b) = CLong (xor a b)
  complement (CLong a) = CLong (complement a)
  zeroBits = CLong zeroBits
  bit i = CLong (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL (CLong a) i = CLong (shiftL a i)
  shiftR (CLong a) i = CLong (shiftR a i)
  rotateL (CLong a) i = CLong (rotateL a i)
  rotateR (CLong a) i = CLong (rotateR a i)
  popCount (CLong a) = popCount a
instance Storable CLong where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CLong (peek (castPtr p))
  poke p (CLong a) = poke (castPtr p) a

instance Num CULong where
  CULong a + CULong b = CULong (a + b)
  CULong a - CULong b = CULong (a - b)
  CULong a * CULong b = CULong (a * b)
  negate (CULong a) = CULong (negate a)
  abs (CULong a) = CULong (abs a)
  signum (CULong a) = CULong (signum a)
  fromInteger n = CULong (fromInteger n)
instance Real CULong where toRational (CULong a) = toRational a
instance Integral CULong where
  quot (CULong a) (CULong b) = CULong (quot a b)
  rem (CULong a) (CULong b) = CULong (rem a b)
  toInteger (CULong a) = toInteger a
instance Bits CULong where
  CULong a .&. CULong b = CULong (a .&. b)
  CULong a .|. CULong b = CULong (a .|. b)
  xor (CULong a) (CULong b) = CULong (xor a b)
  complement (CULong a) = CULong (complement a)
  zeroBits = CULong zeroBits
  bit i = CULong (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (CULong a) i = CULong (shiftL a i)
  shiftR (CULong a) i = CULong (shiftR a i)
  rotateL (CULong a) i = CULong (rotateL a i)
  rotateR (CULong a) i = CULong (rotateR a i)
  popCount (CULong a) = popCount a
instance Storable CULong where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CULong (peek (castPtr p))
  poke p (CULong a) = poke (castPtr p) a

instance Num CPtrdiff where
  CPtrdiff a + CPtrdiff b = CPtrdiff (a + b)
  CPtrdiff a - CPtrdiff b = CPtrdiff (a - b)
  CPtrdiff a * CPtrdiff b = CPtrdiff (a * b)
  negate (CPtrdiff a) = CPtrdiff (negate a)
  abs (CPtrdiff a) = CPtrdiff (abs a)
  signum (CPtrdiff a) = CPtrdiff (signum a)
  fromInteger n = CPtrdiff (fromInteger n)
instance Real CPtrdiff where toRational (CPtrdiff a) = toRational a
instance Integral CPtrdiff where
  quot (CPtrdiff a) (CPtrdiff b) = CPtrdiff (quot a b)
  rem (CPtrdiff a) (CPtrdiff b) = CPtrdiff (rem a b)
  toInteger (CPtrdiff a) = toInteger a
instance Bits CPtrdiff where
  CPtrdiff a .&. CPtrdiff b = CPtrdiff (a .&. b)
  CPtrdiff a .|. CPtrdiff b = CPtrdiff (a .|. b)
  xor (CPtrdiff a) (CPtrdiff b) = CPtrdiff (xor a b)
  complement (CPtrdiff a) = CPtrdiff (complement a)
  zeroBits = CPtrdiff zeroBits
  bit i = CPtrdiff (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL (CPtrdiff a) i = CPtrdiff (shiftL a i)
  shiftR (CPtrdiff a) i = CPtrdiff (shiftR a i)
  rotateL (CPtrdiff a) i = CPtrdiff (rotateL a i)
  rotateR (CPtrdiff a) i = CPtrdiff (rotateR a i)
  popCount (CPtrdiff a) = popCount a
instance Storable CPtrdiff where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CPtrdiff (peek (castPtr p))
  poke p (CPtrdiff a) = poke (castPtr p) a

instance Num CSize where
  CSize a + CSize b = CSize (a + b)
  CSize a - CSize b = CSize (a - b)
  CSize a * CSize b = CSize (a * b)
  negate (CSize a) = CSize (negate a)
  abs (CSize a) = CSize (abs a)
  signum (CSize a) = CSize (signum a)
  fromInteger n = CSize (fromInteger n)
instance Real CSize where toRational (CSize a) = toRational a
instance Integral CSize where
  quot (CSize a) (CSize b) = CSize (quot a b)
  rem (CSize a) (CSize b) = CSize (rem a b)
  toInteger (CSize a) = toInteger a
instance Bits CSize where
  CSize a .&. CSize b = CSize (a .&. b)
  CSize a .|. CSize b = CSize (a .|. b)
  xor (CSize a) (CSize b) = CSize (xor a b)
  complement (CSize a) = CSize (complement a)
  zeroBits = CSize zeroBits
  bit i = CSize (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (CSize a) i = CSize (shiftL a i)
  shiftR (CSize a) i = CSize (shiftR a i)
  rotateL (CSize a) i = CSize (rotateL a i)
  rotateR (CSize a) i = CSize (rotateR a i)
  popCount (CSize a) = popCount a
instance Storable CSize where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CSize (peek (castPtr p))
  poke p (CSize a) = poke (castPtr p) a

instance Num CWchar where
  CWchar a + CWchar b = CWchar (a + b)
  CWchar a - CWchar b = CWchar (a - b)
  CWchar a * CWchar b = CWchar (a * b)
  negate (CWchar a) = CWchar (negate a)
  abs (CWchar a) = CWchar (abs a)
  signum (CWchar a) = CWchar (signum a)
  fromInteger n = CWchar (fromInteger n)
instance Real CWchar where toRational (CWchar a) = toRational a
instance Integral CWchar where
  quot (CWchar a) (CWchar b) = CWchar (quot a b)
  rem (CWchar a) (CWchar b) = CWchar (rem a b)
  toInteger (CWchar a) = toInteger a
instance Bits CWchar where
  CWchar a .&. CWchar b = CWchar (a .&. b)
  CWchar a .|. CWchar b = CWchar (a .|. b)
  xor (CWchar a) (CWchar b) = CWchar (xor a b)
  complement (CWchar a) = CWchar (complement a)
  zeroBits = CWchar zeroBits
  bit i = CWchar (bit i)
  bitSizeMaybe _ = Just 32
  isSigned _ = True
  shiftL (CWchar a) i = CWchar (shiftL a i)
  shiftR (CWchar a) i = CWchar (shiftR a i)
  rotateL (CWchar a) i = CWchar (rotateL a i)
  rotateR (CWchar a) i = CWchar (rotateR a i)
  popCount (CWchar a) = popCount a
instance Storable CWchar where
  sizeOf _ = 4
  alignment _ = 4
  peek p = fmap CWchar (peek (castPtr p))
  poke p (CWchar a) = poke (castPtr p) a

instance Num CSigAtomic where
  CSigAtomic a + CSigAtomic b = CSigAtomic (a + b)
  CSigAtomic a - CSigAtomic b = CSigAtomic (a - b)
  CSigAtomic a * CSigAtomic b = CSigAtomic (a * b)
  negate (CSigAtomic a) = CSigAtomic (negate a)
  abs (CSigAtomic a) = CSigAtomic (abs a)
  signum (CSigAtomic a) = CSigAtomic (signum a)
  fromInteger n = CSigAtomic (fromInteger n)
instance Real CSigAtomic where toRational (CSigAtomic a) = toRational a
instance Integral CSigAtomic where
  quot (CSigAtomic a) (CSigAtomic b) = CSigAtomic (quot a b)
  rem (CSigAtomic a) (CSigAtomic b) = CSigAtomic (rem a b)
  toInteger (CSigAtomic a) = toInteger a
instance Bits CSigAtomic where
  CSigAtomic a .&. CSigAtomic b = CSigAtomic (a .&. b)
  CSigAtomic a .|. CSigAtomic b = CSigAtomic (a .|. b)
  xor (CSigAtomic a) (CSigAtomic b) = CSigAtomic (xor a b)
  complement (CSigAtomic a) = CSigAtomic (complement a)
  zeroBits = CSigAtomic zeroBits
  bit i = CSigAtomic (bit i)
  bitSizeMaybe _ = Just 32
  isSigned _ = True
  shiftL (CSigAtomic a) i = CSigAtomic (shiftL a i)
  shiftR (CSigAtomic a) i = CSigAtomic (shiftR a i)
  rotateL (CSigAtomic a) i = CSigAtomic (rotateL a i)
  rotateR (CSigAtomic a) i = CSigAtomic (rotateR a i)
  popCount (CSigAtomic a) = popCount a
instance Storable CSigAtomic where
  sizeOf _ = 4
  alignment _ = 4
  peek p = fmap CSigAtomic (peek (castPtr p))
  poke p (CSigAtomic a) = poke (castPtr p) a

instance Num CLLong where
  CLLong a + CLLong b = CLLong (a + b)
  CLLong a - CLLong b = CLLong (a - b)
  CLLong a * CLLong b = CLLong (a * b)
  negate (CLLong a) = CLLong (negate a)
  abs (CLLong a) = CLLong (abs a)
  signum (CLLong a) = CLLong (signum a)
  fromInteger n = CLLong (fromInteger n)
instance Real CLLong where toRational (CLLong a) = toRational a
instance Integral CLLong where
  quot (CLLong a) (CLLong b) = CLLong (quot a b)
  rem (CLLong a) (CLLong b) = CLLong (rem a b)
  toInteger (CLLong a) = toInteger a
instance Bits CLLong where
  CLLong a .&. CLLong b = CLLong (a .&. b)
  CLLong a .|. CLLong b = CLLong (a .|. b)
  xor (CLLong a) (CLLong b) = CLLong (xor a b)
  complement (CLLong a) = CLLong (complement a)
  zeroBits = CLLong zeroBits
  bit i = CLLong (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL (CLLong a) i = CLLong (shiftL a i)
  shiftR (CLLong a) i = CLLong (shiftR a i)
  rotateL (CLLong a) i = CLLong (rotateL a i)
  rotateR (CLLong a) i = CLLong (rotateR a i)
  popCount (CLLong a) = popCount a
instance Storable CLLong where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CLLong (peek (castPtr p))
  poke p (CLLong a) = poke (castPtr p) a

instance Num CULLong where
  CULLong a + CULLong b = CULLong (a + b)
  CULLong a - CULLong b = CULLong (a - b)
  CULLong a * CULLong b = CULLong (a * b)
  negate (CULLong a) = CULLong (negate a)
  abs (CULLong a) = CULLong (abs a)
  signum (CULLong a) = CULLong (signum a)
  fromInteger n = CULLong (fromInteger n)
instance Real CULLong where toRational (CULLong a) = toRational a
instance Integral CULLong where
  quot (CULLong a) (CULLong b) = CULLong (quot a b)
  rem (CULLong a) (CULLong b) = CULLong (rem a b)
  toInteger (CULLong a) = toInteger a
instance Bits CULLong where
  CULLong a .&. CULLong b = CULLong (a .&. b)
  CULLong a .|. CULLong b = CULLong (a .|. b)
  xor (CULLong a) (CULLong b) = CULLong (xor a b)
  complement (CULLong a) = CULLong (complement a)
  zeroBits = CULLong zeroBits
  bit i = CULLong (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (CULLong a) i = CULLong (shiftL a i)
  shiftR (CULLong a) i = CULLong (shiftR a i)
  rotateL (CULLong a) i = CULLong (rotateL a i)
  rotateR (CULLong a) i = CULLong (rotateR a i)
  popCount (CULLong a) = popCount a
instance Storable CULLong where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CULLong (peek (castPtr p))
  poke p (CULLong a) = poke (castPtr p) a

instance Num CIntPtr where
  CIntPtr a + CIntPtr b = CIntPtr (a + b)
  CIntPtr a - CIntPtr b = CIntPtr (a - b)
  CIntPtr a * CIntPtr b = CIntPtr (a * b)
  negate (CIntPtr a) = CIntPtr (negate a)
  abs (CIntPtr a) = CIntPtr (abs a)
  signum (CIntPtr a) = CIntPtr (signum a)
  fromInteger n = CIntPtr (fromInteger n)
instance Real CIntPtr where toRational (CIntPtr a) = toRational a
instance Integral CIntPtr where
  quot (CIntPtr a) (CIntPtr b) = CIntPtr (quot a b)
  rem (CIntPtr a) (CIntPtr b) = CIntPtr (rem a b)
  toInteger (CIntPtr a) = toInteger a
instance Bits CIntPtr where
  CIntPtr a .&. CIntPtr b = CIntPtr (a .&. b)
  CIntPtr a .|. CIntPtr b = CIntPtr (a .|. b)
  xor (CIntPtr a) (CIntPtr b) = CIntPtr (xor a b)
  complement (CIntPtr a) = CIntPtr (complement a)
  zeroBits = CIntPtr zeroBits
  bit i = CIntPtr (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL (CIntPtr a) i = CIntPtr (shiftL a i)
  shiftR (CIntPtr a) i = CIntPtr (shiftR a i)
  rotateL (CIntPtr a) i = CIntPtr (rotateL a i)
  rotateR (CIntPtr a) i = CIntPtr (rotateR a i)
  popCount (CIntPtr a) = popCount a
instance Storable CIntPtr where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CIntPtr (peek (castPtr p))
  poke p (CIntPtr a) = poke (castPtr p) a

instance Num CUIntPtr where
  CUIntPtr a + CUIntPtr b = CUIntPtr (a + b)
  CUIntPtr a - CUIntPtr b = CUIntPtr (a - b)
  CUIntPtr a * CUIntPtr b = CUIntPtr (a * b)
  negate (CUIntPtr a) = CUIntPtr (negate a)
  abs (CUIntPtr a) = CUIntPtr (abs a)
  signum (CUIntPtr a) = CUIntPtr (signum a)
  fromInteger n = CUIntPtr (fromInteger n)
instance Real CUIntPtr where toRational (CUIntPtr a) = toRational a
instance Integral CUIntPtr where
  quot (CUIntPtr a) (CUIntPtr b) = CUIntPtr (quot a b)
  rem (CUIntPtr a) (CUIntPtr b) = CUIntPtr (rem a b)
  toInteger (CUIntPtr a) = toInteger a
instance Bits CUIntPtr where
  CUIntPtr a .&. CUIntPtr b = CUIntPtr (a .&. b)
  CUIntPtr a .|. CUIntPtr b = CUIntPtr (a .|. b)
  xor (CUIntPtr a) (CUIntPtr b) = CUIntPtr (xor a b)
  complement (CUIntPtr a) = CUIntPtr (complement a)
  zeroBits = CUIntPtr zeroBits
  bit i = CUIntPtr (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (CUIntPtr a) i = CUIntPtr (shiftL a i)
  shiftR (CUIntPtr a) i = CUIntPtr (shiftR a i)
  rotateL (CUIntPtr a) i = CUIntPtr (rotateL a i)
  rotateR (CUIntPtr a) i = CUIntPtr (rotateR a i)
  popCount (CUIntPtr a) = popCount a
instance Storable CUIntPtr where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CUIntPtr (peek (castPtr p))
  poke p (CUIntPtr a) = poke (castPtr p) a

instance Num CIntMax where
  CIntMax a + CIntMax b = CIntMax (a + b)
  CIntMax a - CIntMax b = CIntMax (a - b)
  CIntMax a * CIntMax b = CIntMax (a * b)
  negate (CIntMax a) = CIntMax (negate a)
  abs (CIntMax a) = CIntMax (abs a)
  signum (CIntMax a) = CIntMax (signum a)
  fromInteger n = CIntMax (fromInteger n)
instance Real CIntMax where toRational (CIntMax a) = toRational a
instance Integral CIntMax where
  quot (CIntMax a) (CIntMax b) = CIntMax (quot a b)
  rem (CIntMax a) (CIntMax b) = CIntMax (rem a b)
  toInteger (CIntMax a) = toInteger a
instance Bits CIntMax where
  CIntMax a .&. CIntMax b = CIntMax (a .&. b)
  CIntMax a .|. CIntMax b = CIntMax (a .|. b)
  xor (CIntMax a) (CIntMax b) = CIntMax (xor a b)
  complement (CIntMax a) = CIntMax (complement a)
  zeroBits = CIntMax zeroBits
  bit i = CIntMax (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL (CIntMax a) i = CIntMax (shiftL a i)
  shiftR (CIntMax a) i = CIntMax (shiftR a i)
  rotateL (CIntMax a) i = CIntMax (rotateL a i)
  rotateR (CIntMax a) i = CIntMax (rotateR a i)
  popCount (CIntMax a) = popCount a
instance Storable CIntMax where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CIntMax (peek (castPtr p))
  poke p (CIntMax a) = poke (castPtr p) a

instance Num CUIntMax where
  CUIntMax a + CUIntMax b = CUIntMax (a + b)
  CUIntMax a - CUIntMax b = CUIntMax (a - b)
  CUIntMax a * CUIntMax b = CUIntMax (a * b)
  negate (CUIntMax a) = CUIntMax (negate a)
  abs (CUIntMax a) = CUIntMax (abs a)
  signum (CUIntMax a) = CUIntMax (signum a)
  fromInteger n = CUIntMax (fromInteger n)
instance Real CUIntMax where toRational (CUIntMax a) = toRational a
instance Integral CUIntMax where
  quot (CUIntMax a) (CUIntMax b) = CUIntMax (quot a b)
  rem (CUIntMax a) (CUIntMax b) = CUIntMax (rem a b)
  toInteger (CUIntMax a) = toInteger a
instance Bits CUIntMax where
  CUIntMax a .&. CUIntMax b = CUIntMax (a .&. b)
  CUIntMax a .|. CUIntMax b = CUIntMax (a .|. b)
  xor (CUIntMax a) (CUIntMax b) = CUIntMax (xor a b)
  complement (CUIntMax a) = CUIntMax (complement a)
  zeroBits = CUIntMax zeroBits
  bit i = CUIntMax (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (CUIntMax a) i = CUIntMax (shiftL a i)
  shiftR (CUIntMax a) i = CUIntMax (shiftR a i)
  rotateL (CUIntMax a) i = CUIntMax (rotateL a i)
  rotateR (CUIntMax a) i = CUIntMax (rotateR a i)
  popCount (CUIntMax a) = popCount a
instance Storable CUIntMax where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CUIntMax (peek (castPtr p))
  poke p (CUIntMax a) = poke (castPtr p) a

instance Num CBool where
  CBool a + CBool b = CBool (a + b)
  CBool a - CBool b = CBool (a - b)
  CBool a * CBool b = CBool (a * b)
  negate (CBool a) = CBool (negate a)
  abs (CBool a) = CBool (abs a)
  signum (CBool a) = CBool (signum a)
  fromInteger n = CBool (fromInteger n)
instance Real CBool where toRational (CBool a) = toRational a
instance Integral CBool where
  quot (CBool a) (CBool b) = CBool (quot a b)
  rem (CBool a) (CBool b) = CBool (rem a b)
  toInteger (CBool a) = toInteger a
instance Bits CBool where
  CBool a .&. CBool b = CBool (a .&. b)
  CBool a .|. CBool b = CBool (a .|. b)
  xor (CBool a) (CBool b) = CBool (xor a b)
  complement (CBool a) = CBool (complement a)
  zeroBits = CBool zeroBits
  bit i = CBool (bit i)
  bitSizeMaybe _ = Just 8
  isSigned _ = False
  shiftL (CBool a) i = CBool (shiftL a i)
  shiftR (CBool a) i = CBool (shiftR a i)
  rotateL (CBool a) i = CBool (rotateL a i)
  rotateR (CBool a) i = CBool (rotateR a i)
  popCount (CBool a) = popCount a
instance Storable CBool where
  sizeOf _ = 1
  alignment _ = 1
  peek p = fmap CBool (peek (castPtr p))
  poke p (CBool a) = poke (castPtr p) a

-- Time / Clock numeric types

instance Num CClock where
  CClock a + CClock b = CClock (a + b)
  CClock a - CClock b = CClock (a - b)
  CClock a * CClock b = CClock (a * b)
  negate (CClock a) = CClock (negate a)
  abs (CClock a) = CClock (abs a)
  signum (CClock a) = CClock (signum a)
  fromInteger n = CClock (fromInteger n)
instance Real CClock where toRational (CClock a) = toRational a
instance Integral CClock where
  quot (CClock a) (CClock b) = CClock (quot a b)
  rem (CClock a) (CClock b) = CClock (rem a b)
  toInteger (CClock a) = toInteger a
instance Storable CClock where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CClock (peek (castPtr p))
  poke p (CClock a) = poke (castPtr p) a

instance Num CTime where
  CTime a + CTime b = CTime (a + b)
  CTime a - CTime b = CTime (a - b)
  CTime a * CTime b = CTime (a * b)
  negate (CTime a) = CTime (negate a)
  abs (CTime a) = CTime (abs a)
  signum (CTime a) = CTime (signum a)
  fromInteger n = CTime (fromInteger n)
instance Real CTime where toRational (CTime a) = toRational a
instance Integral CTime where
  quot (CTime a) (CTime b) = CTime (quot a b)
  rem (CTime a) (CTime b) = CTime (rem a b)
  toInteger (CTime a) = toInteger a
instance Storable CTime where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CTime (peek (castPtr p))
  poke p (CTime a) = poke (castPtr p) a

instance Num CUSeconds where
  CUSeconds a + CUSeconds b = CUSeconds (a + b)
  CUSeconds a - CUSeconds b = CUSeconds (a - b)
  CUSeconds a * CUSeconds b = CUSeconds (a * b)
  negate (CUSeconds a) = CUSeconds (negate a)
  abs (CUSeconds a) = CUSeconds (abs a)
  signum (CUSeconds a) = CUSeconds (signum a)
  fromInteger n = CUSeconds (fromInteger n)
instance Real CUSeconds where toRational (CUSeconds a) = toRational a
instance Integral CUSeconds where
  quot (CUSeconds a) (CUSeconds b) = CUSeconds (quot a b)
  rem (CUSeconds a) (CUSeconds b) = CUSeconds (rem a b)
  toInteger (CUSeconds a) = toInteger a
instance Storable CUSeconds where
  sizeOf _ = 4
  alignment _ = 4
  peek p = fmap CUSeconds (peek (castPtr p))
  poke p (CUSeconds a) = poke (castPtr p) a

instance Num CSUSeconds where
  CSUSeconds a + CSUSeconds b = CSUSeconds (a + b)
  CSUSeconds a - CSUSeconds b = CSUSeconds (a - b)
  CSUSeconds a * CSUSeconds b = CSUSeconds (a * b)
  negate (CSUSeconds a) = CSUSeconds (negate a)
  abs (CSUSeconds a) = CSUSeconds (abs a)
  signum (CSUSeconds a) = CSUSeconds (signum a)
  fromInteger n = CSUSeconds (fromInteger n)
instance Real CSUSeconds where toRational (CSUSeconds a) = toRational a
instance Integral CSUSeconds where
  quot (CSUSeconds a) (CSUSeconds b) = CSUSeconds (quot a b)
  rem (CSUSeconds a) (CSUSeconds b) = CSUSeconds (rem a b)
  toInteger (CSUSeconds a) = toInteger a
instance Storable CSUSeconds where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CSUSeconds (peek (castPtr p))
  poke p (CSUSeconds a) = poke (castPtr p) a

-- Floating C types: CFloat & CDouble

instance Enum CFloat where
  toEnum n = CFloat (toEnum n)
  fromEnum (CFloat x) = fromEnum x
instance Num CFloat where
  CFloat a + CFloat b = CFloat (a + b)
  CFloat a - CFloat b = CFloat (a - b)
  CFloat a * CFloat b = CFloat (a * b)
  negate (CFloat a) = CFloat (negate a)
  abs (CFloat a) = CFloat (abs a)
  signum (CFloat a) = CFloat (signum a)
  fromInteger n = CFloat (fromInteger n)
instance Real CFloat where
  toRational (CFloat a) = toRational a
instance Fractional CFloat where
  CFloat a / CFloat b = CFloat (a / b)
  recip (CFloat a) = CFloat (recip a)
  fromRational r = CFloat (fromRational r)
  fromDecimal s = CFloat (fromDecimal s)
instance Floating CFloat where
  pi = CFloat pi
  exp (CFloat a) = CFloat (exp a)
  log (CFloat a) = CFloat (log a)
  sqrt (CFloat a) = CFloat (sqrt a)
  sin (CFloat a) = CFloat (sin a)
  cos (CFloat a) = CFloat (cos a)
  tan (CFloat a) = CFloat (tan a)
  asin (CFloat a) = CFloat (asin a)
  acos (CFloat a) = CFloat (acos a)
  atan (CFloat a) = CFloat (atan a)
  sinh (CFloat a) = CFloat (sinh a)
  cosh (CFloat a) = CFloat (cosh a)
  tanh (CFloat a) = CFloat (tanh a)
  asinh (CFloat a) = CFloat (asinh a)
  acosh (CFloat a) = CFloat (acosh a)
  atanh (CFloat a) = CFloat (atanh a)
instance RealFrac CFloat where
  properFraction (CFloat a) =
    let (n, f) = properFraction a
    in (n, CFloat f)
instance RealFloat CFloat where
  floatRadix (CFloat a) = floatRadix a
  floatDigits (CFloat a) = floatDigits a
  floatRange (CFloat a) = floatRange a
  decodeFloat (CFloat a) = decodeFloat a
  encodeFloat m e = CFloat (encodeFloat m e)
  isNaN (CFloat a) = isNaN a
  isInfinite (CFloat a) = isInfinite a
  isDenormalized (CFloat a) = isDenormalized a
  isNegativeZero (CFloat a) = isNegativeZero a
  isIEEE (CFloat a) = isIEEE a
  atan2 (CFloat y) (CFloat x) = CFloat (atan2 y x)
instance Storable CFloat where
  sizeOf _ = 4
  alignment _ = 4
  peek p = fmap CFloat (peek (castPtr p))
  poke p (CFloat a) = poke (castPtr p) a

instance Enum CDouble where
  toEnum n = CDouble (toEnum n)
  fromEnum (CDouble x) = fromEnum x
instance Num CDouble where
  CDouble a + CDouble b = CDouble (a + b)
  CDouble a - CDouble b = CDouble (a - b)
  CDouble a * CDouble b = CDouble (a * b)
  negate (CDouble a) = CDouble (negate a)
  abs (CDouble a) = CDouble (abs a)
  signum (CDouble a) = CDouble (signum a)
  fromInteger n = CDouble (fromInteger n)
instance Real CDouble where
  toRational (CDouble a) = toRational a
instance Fractional CDouble where
  CDouble a / CDouble b = CDouble (a / b)
  recip (CDouble a) = CDouble (recip a)
  fromRational r = CDouble (fromRational r)
  fromDecimal s = CDouble (fromDecimal s)
instance Floating CDouble where
  pi = CDouble pi
  exp (CDouble a) = CDouble (exp a)
  log (CDouble a) = CDouble (log a)
  sqrt (CDouble a) = CDouble (sqrt a)
  sin (CDouble a) = CDouble (sin a)
  cos (CDouble a) = CDouble (cos a)
  tan (CDouble a) = CDouble (tan a)
  asin (CDouble a) = CDouble (asin a)
  acos (CDouble a) = CDouble (acos a)
  atan (CDouble a) = CDouble (atan a)
  sinh (CDouble a) = CDouble (sinh a)
  cosh (CDouble a) = CDouble (cosh a)
  tanh (CDouble a) = CDouble (tanh a)
  asinh (CDouble a) = CDouble (asinh a)
  acosh (CDouble a) = CDouble (acosh a)
  atanh (CDouble a) = CDouble (atanh a)
instance RealFrac CDouble where
  properFraction (CDouble a) =
    let (n, f) = properFraction a
    in (n, CDouble f)
instance RealFloat CDouble where
  floatRadix (CDouble a) = floatRadix a
  floatDigits (CDouble a) = floatDigits a
  floatRange (CDouble a) = floatRange a
  decodeFloat (CDouble a) = decodeFloat a
  encodeFloat m e = CDouble (encodeFloat m e)
  isNaN (CDouble a) = isNaN a
  isInfinite (CDouble a) = isInfinite a
  isDenormalized (CDouble a) = isDenormalized a
  isNegativeZero (CDouble a) = isNegativeZero a
  isIEEE (CDouble a) = isIEEE a
  atan2 (CDouble y) (CDouble x) = CDouble (atan2 y x)
instance Storable CDouble where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap CDouble (peek (castPtr p))
  poke p (CDouble a) = poke (castPtr p) a
