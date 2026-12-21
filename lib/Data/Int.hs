module Data.Int
  ( Int
  , Int8
  , Int16
  , Int32
  , Int64
  , Int128
  ) where
import Data.Wide (Int128)
import Data.Bits

newtype Int8  = Int8  Int
newtype Int16 = Int16 Int
newtype Int32 = Int32 Int
newtype Int64 = Int64 Int

mask8 :: Int -> Int
mask8 x = ashrI (shlI x 56) 56

mask16 :: Int -> Int
mask16 x = ashrI (shlI x 48) 48

mask32 :: Int -> Int
mask32 x = ashrI (shlI x 32) 32

-- Int8
instance Eq Int8 where
  Int8 a == Int8 b = a == b

instance Ord Int8 where
  compare (Int8 a) (Int8 b) = compare a b
  Int8 a <  Int8 b = a < b
  Int8 a <= Int8 b = a <= b
  Int8 a >  Int8 b = a > b
  Int8 a >= Int8 b = a >= b

instance Bounded Int8 where
  minBound = Int8 (-128)
  maxBound = Int8 127

instance Enum Int8 where
  fromEnum (Int8 a) = a
  toEnum n = if n < -128 || n > 127 then panic "toEnum Int8: out of bounds" else Int8 n

instance Show Int8 where
  showsPrec p (Int8 a) = showsPrec p a

instance Read Int8 where
  readsPrec d s = map (\(x, r) -> (Int8 (mask8 x), r)) (readsPrec d s)

instance Num Int8 where
  Int8 a + Int8 b = Int8 (mask8 (a + b))
  Int8 a - Int8 b = Int8 (mask8 (a - b))
  Int8 a * Int8 b = Int8 (mask8 (a * b))
  negate (Int8 a) = Int8 (mask8 (negate a))
  abs (Int8 a) = Int8 (mask8 (abs a))
  signum (Int8 a) = Int8 (signum a)
  fromInteger n = Int8 (mask8 (integerToInt n))

instance Real Int8 where
  toRational (Int8 a) = toRational a

instance Integral Int8 where
  quot (Int8 a) (Int8 b) = Int8 (mask8 (quot a b))
  rem  (Int8 a) (Int8 b) = Int8 (mask8 (rem a b))
  toInteger (Int8 a) = fromInt a

instance Bits Int8 where
  Int8 a .&. Int8 b = Int8 (andI a b)
  Int8 a .|. Int8 b = Int8 (orI a b)
  xor (Int8 a) (Int8 b) = Int8 (xorI a b)
  complement (Int8 a) = Int8 (mask8 (xorI a (-1)))
  zeroBits = Int8 0
  bit i = if i < 0 || i >= 8 then Int8 0 else Int8 (mask8 (shlI 1 i))
  bitSizeMaybe _ = Just 8
  isSigned _ = True
  shiftL (Int8 a) i
    | i < 0     = panic "Bits.shiftL: negative shift"
    | i >= 8    = Int8 0
    | otherwise = Int8 (mask8 (shlI a i))
  shiftR (Int8 a) i
    | i < 0     = panic "Bits.shiftR: negative shift"
    | i >= 8    = Int8 (if a < 0 then -1 else 0)
    | otherwise = Int8 (mask8 (ashrI a i))
  rotateL (Int8 a) i =
    let u = andI a 255
        k = andI i 7
    in Int8 (mask8 (orI (shlI u k) (shrI u (8 - k))))
  rotateR (Int8 a) i =
    let u = andI a 255
        k = andI i 7
    in Int8 (mask8 (orI (shrI u k) (shlI u (8 - k))))
  popCount (Int8 a) = popCount (andI a 255)

-- Int16
instance Eq Int16 where
  Int16 a == Int16 b = a == b

instance Ord Int16 where
  compare (Int16 a) (Int16 b) = compare a b
  Int16 a <  Int16 b = a < b
  Int16 a <= Int16 b = a <= b
  Int16 a >  Int16 b = a > b
  Int16 a >= Int16 b = a >= b

instance Bounded Int16 where
  minBound = Int16 (-32768)
  maxBound = Int16 32767

instance Enum Int16 where
  fromEnum (Int16 a) = a
  toEnum n = if n < -32768 || n > 32767 then panic "toEnum Int16: out of bounds" else Int16 n

instance Show Int16 where
  showsPrec p (Int16 a) = showsPrec p a

instance Read Int16 where
  readsPrec d s = map (\(x, r) -> (Int16 (mask16 x), r)) (readsPrec d s)

instance Num Int16 where
  Int16 a + Int16 b = Int16 (mask16 (a + b))
  Int16 a - Int16 b = Int16 (mask16 (a - b))
  Int16 a * Int16 b = Int16 (mask16 (a * b))
  negate (Int16 a) = Int16 (mask16 (negate a))
  abs (Int16 a) = Int16 (mask16 (abs a))
  signum (Int16 a) = Int16 (signum a)
  fromInteger n = Int16 (mask16 (integerToInt n))

instance Real Int16 where
  toRational (Int16 a) = toRational a

instance Integral Int16 where
  quot (Int16 a) (Int16 b) = Int16 (mask16 (quot a b))
  rem  (Int16 a) (Int16 b) = Int16 (mask16 (rem a b))
  toInteger (Int16 a) = fromInt a

instance Bits Int16 where
  Int16 a .&. Int16 b = Int16 (andI a b)
  Int16 a .|. Int16 b = Int16 (orI a b)
  xor (Int16 a) (Int16 b) = Int16 (xorI a b)
  complement (Int16 a) = Int16 (mask16 (xorI a (-1)))
  zeroBits = Int16 0
  bit i = if i < 0 || i >= 16 then Int16 0 else Int16 (mask16 (shlI 1 i))
  bitSizeMaybe _ = Just 16
  isSigned _ = True
  shiftL (Int16 a) i
    | i < 0     = panic "Bits.shiftL: negative shift"
    | i >= 16   = Int16 0
    | otherwise = Int16 (mask16 (shlI a i))
  shiftR (Int16 a) i
    | i < 0     = panic "Bits.shiftR: negative shift"
    | i >= 16   = Int16 (if a < 0 then -1 else 0)
    | otherwise = Int16 (mask16 (ashrI a i))
  rotateL (Int16 a) i =
    let u = andI a 65535
        k = andI i 15
    in Int16 (mask16 (orI (shlI u k) (shrI u (16 - k))))
  rotateR (Int16 a) i =
    let u = andI a 65535
        k = andI i 15
    in Int16 (mask16 (orI (shrI u k) (shlI u (16 - k))))
  popCount (Int16 a) = popCount (andI a 65535)

-- Int32
instance Eq Int32 where
  Int32 a == Int32 b = a == b

instance Ord Int32 where
  compare (Int32 a) (Int32 b) = compare a b
  Int32 a <  Int32 b = a < b
  Int32 a <= Int32 b = a <= b
  Int32 a >  Int32 b = a > b
  Int32 a >= Int32 b = a >= b

instance Bounded Int32 where
  minBound = Int32 (-2147483648)
  maxBound = Int32 2147483647

instance Enum Int32 where
  fromEnum (Int32 a) = a
  toEnum n = if n < -2147483648 || n > 2147483647 then panic "toEnum Int32: out of bounds" else Int32 n

instance Show Int32 where
  showsPrec p (Int32 a) = showsPrec p a

instance Read Int32 where
  readsPrec d s = map (\(x, r) -> (Int32 (mask32 x), r)) (readsPrec d s)

instance Num Int32 where
  Int32 a + Int32 b = Int32 (mask32 (a + b))
  Int32 a - Int32 b = Int32 (mask32 (a - b))
  Int32 a * Int32 b = Int32 (mask32 (a * b))
  negate (Int32 a) = Int32 (mask32 (negate a))
  abs (Int32 a) = Int32 (mask32 (abs a))
  signum (Int32 a) = Int32 (signum a)
  fromInteger n = Int32 (mask32 (integerToInt n))

instance Real Int32 where
  toRational (Int32 a) = toRational a

instance Integral Int32 where
  quot (Int32 a) (Int32 b) = Int32 (mask32 (quot a b))
  rem  (Int32 a) (Int32 b) = Int32 (mask32 (rem a b))
  toInteger (Int32 a) = fromInt a

instance Bits Int32 where
  Int32 a .&. Int32 b = Int32 (andI a b)
  Int32 a .|. Int32 b = Int32 (orI a b)
  xor (Int32 a) (Int32 b) = Int32 (xorI a b)
  complement (Int32 a) = Int32 (mask32 (xorI a (-1)))
  zeroBits = Int32 0
  bit i = if i < 0 || i >= 32 then Int32 0 else Int32 (mask32 (shlI 1 i))
  bitSizeMaybe _ = Just 32
  isSigned _ = True
  shiftL (Int32 a) i
    | i < 0     = panic "Bits.shiftL: negative shift"
    | i >= 32   = Int32 0
    | otherwise = Int32 (mask32 (shlI a i))
  shiftR (Int32 a) i
    | i < 0     = panic "Bits.shiftR: negative shift"
    | i >= 32   = Int32 (if a < 0 then -1 else 0)
    | otherwise = Int32 (mask32 (ashrI a i))
  rotateL (Int32 a) i =
    let u = andI a 4294967295
        k = andI i 31
    in Int32 (mask32 (orI (shlI u k) (shrI u (32 - k))))
  rotateR (Int32 a) i =
    let u = andI a 4294967295
        k = andI i 31
    in Int32 (mask32 (orI (shrI u k) (shlI u (32 - k))))
  popCount (Int32 a) = popCount (andI a 4294967295)

-- Int64
instance Eq Int64 where
  Int64 a == Int64 b = a == b

instance Ord Int64 where
  compare (Int64 a) (Int64 b) = compare a b
  Int64 a <  Int64 b = a < b
  Int64 a <= Int64 b = a <= b
  Int64 a >  Int64 b = a > b
  Int64 a >= Int64 b = a >= b

instance Bounded Int64 where
  minBound = Int64 minBound
  maxBound = Int64 maxBound

instance Enum Int64 where
  fromEnum (Int64 a) = a
  toEnum = Int64

instance Show Int64 where
  showsPrec p (Int64 a) = showsPrec p a

instance Read Int64 where
  readsPrec d s = map (\(x, r) -> (Int64 x, r)) (readsPrec d s)

instance Num Int64 where
  Int64 a + Int64 b = Int64 (a + b)
  Int64 a - Int64 b = Int64 (a - b)
  Int64 a * Int64 b = Int64 (a * b)
  negate (Int64 a) = Int64 (negate a)
  abs (Int64 a) = Int64 (abs a)
  signum (Int64 a) = Int64 (signum a)
  fromInteger n = Int64 (integerToInt n)

instance Real Int64 where
  toRational (Int64 a) = toRational a

instance Integral Int64 where
  quot (Int64 a) (Int64 b) = Int64 (quot a b)
  rem  (Int64 a) (Int64 b) = Int64 (rem a b)
  toInteger (Int64 a) = fromInt a

instance Bits Int64 where
  Int64 a .&. Int64 b = Int64 (a .&. b)
  Int64 a .|. Int64 b = Int64 (a .|. b)
  xor (Int64 a) (Int64 b) = Int64 (xor a b)
  complement (Int64 a) = Int64 (complement a)
  zeroBits = Int64 0
  bit i = Int64 (bit i)
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL (Int64 a) i = Int64 (shiftL a i)
  shiftR (Int64 a) i = Int64 (shiftR a i)
  rotateL (Int64 a) i = Int64 (rotateL a i)
  rotateR (Int64 a) i = Int64 (rotateR a i)
  popCount (Int64 a) = popCount a
