-- Native two's-complement and unsigned integers, both modulo 2^128.
-- The public word-pair conversion preserves all 64 bits of each Int.
module Data.Wide
  ( Int128, Word128
  , int128, word128
  , int128Words, word128Words
  ) where

import Data.Bits

newtype Int128 = I128 Bits128
newtype Word128 = W128 Bits128

int128 :: Int -> Int -> Int128
int128 h l = I128 (primWidePack h l)

word128 :: Int -> Int -> Word128
word128 h l = W128 (primWidePack h l)

int128Words :: Int128 -> (Int, Int)
int128Words (I128 a) = (primWideHi a, primWideLo a)

word128Words :: Word128 -> (Int, Int)
word128Words (W128 a) = (primWideHi a, primWideLo a)

-- Only conversions to and from arbitrary-precision Integer need limbs.
wideFromInteger :: Integer -> Bits128
wideFromInteger (Integer neg limbs) =
  let zero = primWidePack 0 0
      base = primWidePack 0 limbBase
      step d acc = primWideAdd (primWideMul acc base) (primWidePack 0 d)
      mag = foldr step zero limbs
  in if neg then primWideSub zero mag else mag

two64 :: Integer
two64 = integerFromStr "18446744073709551616"

unsignedLimb :: Int -> Integer
unsignedLimb a = if a < 0 then fromInt a + two64 else fromInt a

wideRotate :: Bits128 -> Int -> Bits128
wideRotate a i = primWideOr (primWideShl a i) (primWideLshr a (negate i))

instance Eq Int128 where
  I128 a == I128 b = primWideEq a b

instance Ord Int128 where
  I128 a < I128 b = primWideSlt a b
  compare a b = if a < b then LT else if a == b then EQ else GT

instance Bounded Int128 where
  minBound = int128 minBound 0
  maxBound = int128 maxBound (-1)

instance Enum Int128 where
  toEnum n = int128 (ashrI n 63) n
  fromEnum (I128 a) = primWideLo a

instance Num Int128 where
  I128 a + I128 b = I128 (primWideAdd a b)
  I128 a - I128 b = I128 (primWideSub a b)
  I128 a * I128 b = I128 (primWideMul a b)
  negate x = 0 - x
  abs x = if x < 0 then negate x else x
  signum x = if x < 0 then -1 else if x == 0 then 0 else 1
  fromInteger n = I128 (wideFromInteger n)

instance Real Int128 where
  toRational a = toRational (toInteger a)

instance Integral Int128 where
  quot (I128 a) (I128 b) = I128 (primWideSdiv a b)
  rem (I128 a) (I128 b) = I128 (primWideSrem a b)
  toInteger (I128 a) = fromInt (primWideHi a) * two64 + unsignedLimb (primWideLo a)

instance Show Int128 where
  showsPrec p n = showsPrec p (toInteger n)

instance Read Int128 where
  readsPrec p s = map (\(x,r) -> (fromInteger x,r)) (readsPrec p s)

instance Bits Int128 where
  I128 a .&. I128 b = I128 (primWideAnd a b)
  I128 a .|. I128 b = I128 (primWideOr a b)
  xor (I128 a) (I128 b) = I128 (primWideXor a b)
  complement a = xor a (-1)
  zeroBits = 0
  bit i = if i < 0 || i >= 128 then 0 else shiftL 1 i
  bitSizeMaybe _ = Just 128
  isSigned _ = True
  shiftL (I128 a) i
    | i < 0 = panic "Bits.shiftL: negative shift"
    | i >= 128 = 0
    | otherwise = I128 (primWideShl a i)
  shiftR (I128 a) i
    | i < 0 = panic "Bits.shiftR: negative shift"
    | otherwise = I128 (primWideAshr a (min 127 i))
  rotateL (I128 a) i = I128 (wideRotate a i)
  rotateR (I128 a) i = I128 (wideRotate a (negate i))
  popCount (I128 a) = primPopCount (primWideHi a) + primPopCount (primWideLo a)

instance Eq Word128 where
  W128 a == W128 b = primWideEq a b

instance Ord Word128 where
  W128 a < W128 b = primWideUlt a b
  compare a b = if a < b then LT else if a == b then EQ else GT

instance Bounded Word128 where
  minBound = word128 0 0
  maxBound = word128 (-1) (-1)

instance Enum Word128 where
  toEnum n = word128 (ashrI n 63) n
  fromEnum (W128 a) = primWideLo a

instance Num Word128 where
  W128 a + W128 b = W128 (primWideAdd a b)
  W128 a - W128 b = W128 (primWideSub a b)
  W128 a * W128 b = W128 (primWideMul a b)
  negate x = 0 - x
  abs x = x
  signum x = if x == 0 then 0 else 1
  fromInteger n = W128 (wideFromInteger n)

instance Real Word128 where
  toRational a = toRational (toInteger a)

instance Integral Word128 where
  quot (W128 a) (W128 b) = W128 (primWideUdiv a b)
  rem (W128 a) (W128 b) = W128 (primWideUrem a b)
  div = quot
  mod = rem
  toInteger (W128 a) = unsignedLimb (primWideHi a) * two64 + unsignedLimb (primWideLo a)

instance Show Word128 where
  showsPrec p n = showsPrec p (toInteger n)

instance Read Word128 where
  readsPrec p s = map (\(x,r) -> (fromInteger x,r)) (readsPrec p s)

instance Bits Word128 where
  W128 a .&. W128 b = W128 (primWideAnd a b)
  W128 a .|. W128 b = W128 (primWideOr a b)
  xor (W128 a) (W128 b) = W128 (primWideXor a b)
  complement a = xor a (-1)
  zeroBits = 0
  bit i = if i < 0 || i >= 128 then 0 else shiftL 1 i
  bitSizeMaybe _ = Just 128
  isSigned _ = False
  shiftL (W128 a) i
    | i < 0 = panic "Bits.shiftL: negative shift"
    | i >= 128 = 0
    | otherwise = W128 (primWideShl a i)
  shiftR (W128 a) i
    | i < 0 = panic "Bits.shiftR: negative shift"
    | i >= 128 = 0
    | otherwise = W128 (primWideLshr a i)
  rotateL (W128 a) i = W128 (wideRotate a i)
  rotateR (W128 a) i = W128 (wideRotate a (negate i))
  popCount (W128 a) = primPopCount (primWideHi a) + primPopCount (primWideLo a)
