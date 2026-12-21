module Data.Word
  ( Word
  , Word8
  , Word16
  , Word32
  , Word64
  , Word128
  ) where
import Data.Wide (Word128)
import Data.Bits

newtype Word   = Word   Int
newtype Word8  = Word8  Int
newtype Word16 = Word16 Int
newtype Word32 = Word32 Int
newtype Word64 = Word64 Int

maskW8 :: Int -> Int
maskW8 x = andI x 255

maskW16 :: Int -> Int
maskW16 x = andI x 65535

maskW32 :: Int -> Int
maskW32 x = andI x 4294967295

showUnsigned64 :: Int -> String
showUnsigned64 n0 =
  if n0 == 0 then "0"
  else
    let go 0 acc = acc
        go n acc = go (uquotI n 10) (chr (ord '0' + uremI n 10) : acc)
    in go n0 []

readUnsigned64 :: ReadS Int
readUnsigned64 s0 =
  let s = skipSpacesChars s0
      go (c:cs) acc | isDigit c = go cs (acc * 10 + (ord c - ord '0'))
      go cs     acc             = (acc, cs)
  in case s of
       (c:_) | isDigit c ->
         let (val, rest) = go s 0
         in [(val, rest)]
       _ -> []

u64ToInteger :: Int -> Integer
u64ToInteger a =
  if a >= 0 then fromInt a
  else fromInt (andI a 9223372036854775807) + integerFromStr "9223372036854775808"

cmpU64 :: Int -> Int -> Ordering
cmpU64 a b =
  if a == b then EQ
  else if ultI a b then LT
  else GT

-- Word8
instance Eq Word8 where
  Word8 a == Word8 b = a == b

instance Ord Word8 where
  compare (Word8 a) (Word8 b) = compare a b
  Word8 a <  Word8 b = a < b
  Word8 a <= Word8 b = a <= b
  Word8 a >  Word8 b = a > b
  Word8 a >= Word8 b = a >= b

instance Bounded Word8 where
  minBound = Word8 0
  maxBound = Word8 255

instance Enum Word8 where
  fromEnum (Word8 a) = a
  toEnum n = if n < 0 || n > 255 then panic "toEnum Word8: out of bounds" else Word8 n

instance Show Word8 where
  show (Word8 a) = show a

instance Read Word8 where
  readsPrec _ = readParen False (\s -> map (\(x, r) -> (Word8 (maskW8 x), r)) (readUnsigned64 s))

instance Num Word8 where
  Word8 a + Word8 b = Word8 (maskW8 (a + b))
  Word8 a - Word8 b = Word8 (maskW8 (a - b))
  Word8 a * Word8 b = Word8 (maskW8 (a * b))
  negate (Word8 a) = Word8 (maskW8 (negate a))
  abs w = w
  signum (Word8 a) = Word8 (if a == 0 then 0 else 1)
  fromInteger n = Word8 (maskW8 (integerToInt n))

instance Real Word8 where
  toRational (Word8 a) = toRational a

instance Integral Word8 where
  quot (Word8 a) (Word8 b) = Word8 (uquotI a b)
  rem  (Word8 a) (Word8 b) = Word8 (uremI a b)
  div  (Word8 a) (Word8 b) = Word8 (uquotI a b)
  mod  (Word8 a) (Word8 b) = Word8 (uremI a b)
  toInteger (Word8 a) = fromInt a

instance Bits Word8 where
  Word8 a .&. Word8 b = Word8 (andI a b)
  Word8 a .|. Word8 b = Word8 (orI a b)
  xor (Word8 a) (Word8 b) = Word8 (xorI a b)
  complement (Word8 a) = Word8 (maskW8 (xorI a (-1)))
  zeroBits = Word8 0
  bit i = if i < 0 || i >= 8 then Word8 0 else Word8 (maskW8 (shlI 1 i))
  bitSizeMaybe _ = Just 8
  isSigned _ = False
  shiftL (Word8 a) i
    | i < 0     = panic "Bits.shiftL: negative shift"
    | i >= 8    = Word8 0
    | otherwise = Word8 (maskW8 (shlI a i))
  shiftR (Word8 a) i
    | i < 0     = panic "Bits.shiftR: negative shift"
    | i >= 8    = Word8 0
    | otherwise = Word8 (shrI a i)
  rotateL (Word8 a) i =
    let k = andI i 7
    in Word8 (maskW8 (orI (shlI a k) (shrI a (8 - k))))
  rotateR (Word8 a) i =
    let k = andI i 7
    in Word8 (maskW8 (orI (shrI a k) (shlI a (8 - k))))
  popCount (Word8 a) = popCount a

-- Word16
instance Eq Word16 where
  Word16 a == Word16 b = a == b

instance Ord Word16 where
  compare (Word16 a) (Word16 b) = compare a b
  Word16 a <  Word16 b = a < b
  Word16 a <= Word16 b = a <= b
  Word16 a >  Word16 b = a > b
  Word16 a >= Word16 b = a >= b

instance Bounded Word16 where
  minBound = Word16 0
  maxBound = Word16 65535

instance Enum Word16 where
  fromEnum (Word16 a) = a
  toEnum n = if n < 0 || n > 65535 then panic "toEnum Word16: out of bounds" else Word16 n

instance Show Word16 where
  show (Word16 a) = show a

instance Read Word16 where
  readsPrec _ = readParen False (\s -> map (\(x, r) -> (Word16 (maskW16 x), r)) (readUnsigned64 s))

instance Num Word16 where
  Word16 a + Word16 b = Word16 (maskW16 (a + b))
  Word16 a - Word16 b = Word16 (maskW16 (a - b))
  Word16 a * Word16 b = Word16 (maskW16 (a * b))
  negate (Word16 a) = Word16 (maskW16 (negate a))
  abs w = w
  signum (Word16 a) = Word16 (if a == 0 then 0 else 1)
  fromInteger n = Word16 (maskW16 (integerToInt n))

instance Real Word16 where
  toRational (Word16 a) = toRational a

instance Integral Word16 where
  quot (Word16 a) (Word16 b) = Word16 (uquotI a b)
  rem  (Word16 a) (Word16 b) = Word16 (uremI a b)
  div  (Word16 a) (Word16 b) = Word16 (uquotI a b)
  mod  (Word16 a) (Word16 b) = Word16 (uremI a b)
  toInteger (Word16 a) = fromInt a

instance Bits Word16 where
  Word16 a .&. Word16 b = Word16 (andI a b)
  Word16 a .|. Word16 b = Word16 (orI a b)
  xor (Word16 a) (Word16 b) = Word16 (xorI a b)
  complement (Word16 a) = Word16 (maskW16 (xorI a (-1)))
  zeroBits = Word16 0
  bit i = if i < 0 || i >= 16 then Word16 0 else Word16 (maskW16 (shlI 1 i))
  bitSizeMaybe _ = Just 16
  isSigned _ = False
  shiftL (Word16 a) i
    | i < 0     = panic "Bits.shiftL: negative shift"
    | i >= 16   = Word16 0
    | otherwise = Word16 (maskW16 (shlI a i))
  shiftR (Word16 a) i
    | i < 0     = panic "Bits.shiftR: negative shift"
    | i >= 16   = Word16 0
    | otherwise = Word16 (shrI a i)
  rotateL (Word16 a) i =
    let k = andI i 15
    in Word16 (maskW16 (orI (shlI a k) (shrI a (16 - k))))
  rotateR (Word16 a) i =
    let k = andI i 15
    in Word16 (maskW16 (orI (shrI a k) (shlI a (16 - k))))
  popCount (Word16 a) = popCount a

-- Word32
instance Eq Word32 where
  Word32 a == Word32 b = a == b

instance Ord Word32 where
  compare (Word32 a) (Word32 b) = compare a b
  Word32 a <  Word32 b = a < b
  Word32 a <= Word32 b = a <= b
  Word32 a >  Word32 b = a > b
  Word32 a >= Word32 b = a >= b

instance Bounded Word32 where
  minBound = Word32 0
  maxBound = Word32 4294967295

instance Enum Word32 where
  fromEnum (Word32 a) = a
  toEnum n = if n < 0 || n > 4294967295 then panic "toEnum Word32: out of bounds" else Word32 n

instance Show Word32 where
  show (Word32 a) = show a

instance Read Word32 where
  readsPrec _ = readParen False (\s -> map (\(x, r) -> (Word32 (maskW32 x), r)) (readUnsigned64 s))

instance Num Word32 where
  Word32 a + Word32 b = Word32 (maskW32 (a + b))
  Word32 a - Word32 b = Word32 (maskW32 (a - b))
  Word32 a * Word32 b = Word32 (maskW32 (a * b))
  negate (Word32 a) = Word32 (maskW32 (negate a))
  abs w = w
  signum (Word32 a) = Word32 (if a == 0 then 0 else 1)
  fromInteger n = Word32 (maskW32 (integerToInt n))

instance Real Word32 where
  toRational (Word32 a) = toRational a

instance Integral Word32 where
  quot (Word32 a) (Word32 b) = Word32 (uquotI a b)
  rem  (Word32 a) (Word32 b) = Word32 (uremI a b)
  div  (Word32 a) (Word32 b) = Word32 (uquotI a b)
  mod  (Word32 a) (Word32 b) = Word32 (uremI a b)
  toInteger (Word32 a) = fromInt a

instance Bits Word32 where
  Word32 a .&. Word32 b = Word32 (andI a b)
  Word32 a .|. Word32 b = Word32 (orI a b)
  xor (Word32 a) (Word32 b) = Word32 (xorI a b)
  complement (Word32 a) = Word32 (maskW32 (xorI a (-1)))
  zeroBits = Word32 0
  bit i = if i < 0 || i >= 32 then Word32 0 else Word32 (maskW32 (shlI 1 i))
  bitSizeMaybe _ = Just 32
  isSigned _ = False
  shiftL (Word32 a) i
    | i < 0     = panic "Bits.shiftL: negative shift"
    | i >= 32   = Word32 0
    | otherwise = Word32 (maskW32 (shlI a i))
  shiftR (Word32 a) i
    | i < 0     = panic "Bits.shiftR: negative shift"
    | i >= 32   = Word32 0
    | otherwise = Word32 (shrI a i)
  rotateL (Word32 a) i =
    let k = andI i 31
    in Word32 (maskW32 (orI (shlI a k) (shrI a (32 - k))))
  rotateR (Word32 a) i =
    let k = andI i 31
    in Word32 (maskW32 (orI (shrI a k) (shlI a (32 - k))))
  popCount (Word32 a) = popCount a

-- Word64
instance Eq Word64 where
  Word64 a == Word64 b = a == b

instance Ord Word64 where
  compare (Word64 a) (Word64 b) = cmpU64 a b
  Word64 a <  Word64 b = ultI a b
  Word64 a <= Word64 b = uleI a b
  Word64 a >  Word64 b = ugtI a b
  Word64 a >= Word64 b = ugeI a b

instance Bounded Word64 where
  minBound = Word64 0
  maxBound = Word64 (-1)

instance Enum Word64 where
  fromEnum (Word64 a) = a
  toEnum = Word64

instance Show Word64 where
  show (Word64 a) = showUnsigned64 a

instance Read Word64 where
  readsPrec _ = readParen False (\s -> map (\(x, r) -> (Word64 x, r)) (readUnsigned64 s))

instance Num Word64 where
  Word64 a + Word64 b = Word64 (a + b)
  Word64 a - Word64 b = Word64 (a - b)
  Word64 a * Word64 b = Word64 (a * b)
  negate (Word64 a) = Word64 (negate a)
  abs w = w
  signum (Word64 a) = Word64 (if a == 0 then 0 else 1)
  fromInteger n = Word64 (integerToInt n)

instance Real Word64 where
  toRational (Word64 a) = toRational (u64ToInteger a)

instance Integral Word64 where
  quot (Word64 a) (Word64 b) = Word64 (uquotI a b)
  rem  (Word64 a) (Word64 b) = Word64 (uremI a b)
  div  (Word64 a) (Word64 b) = Word64 (uquotI a b)
  mod  (Word64 a) (Word64 b) = Word64 (uremI a b)
  toInteger (Word64 a) = u64ToInteger a

instance Bits Word64 where
  Word64 a .&. Word64 b = Word64 (andI a b)
  Word64 a .|. Word64 b = Word64 (orI a b)
  xor (Word64 a) (Word64 b) = Word64 (xorI a b)
  complement (Word64 a) = Word64 (xorI a (-1))
  zeroBits = Word64 0
  bit i = if i < 0 || i >= 64 then Word64 0 else Word64 (shlI 1 i)
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (Word64 a) i
    | i < 0     = panic "Bits.shiftL: negative shift"
    | i >= 64   = Word64 0
    | otherwise = Word64 (shlI a i)
  shiftR (Word64 a) i
    | i < 0     = panic "Bits.shiftR: negative shift"
    | i >= 64   = Word64 0
    | otherwise = Word64 (shrI a i)
  rotateL (Word64 a) i = Word64 (rotateL a i)
  rotateR (Word64 a) i = Word64 (rotateR a i)
  popCount (Word64 a) = popCount a

-- Word (64-bit platform word)
instance Eq Word where
  Word a == Word b = a == b

instance Ord Word where
  compare (Word a) (Word b) = cmpU64 a b
  Word a <  Word b = ultI a b
  Word a <= Word b = uleI a b
  Word a >  Word b = ugtI a b
  Word a >= Word b = ugeI a b

instance Bounded Word where
  minBound = Word 0
  maxBound = Word (-1)

instance Enum Word where
  fromEnum (Word a) = a
  toEnum = Word

instance Show Word where
  show (Word a) = showUnsigned64 a

instance Read Word where
  readsPrec _ = readParen False (\s -> map (\(x, r) -> (Word x, r)) (readUnsigned64 s))

instance Num Word where
  Word a + Word b = Word (a + b)
  Word a - Word b = Word (a - b)
  Word a * Word b = Word (a * b)
  negate (Word a) = Word (negate a)
  abs w = w
  signum (Word a) = Word (if a == 0 then 0 else 1)
  fromInteger n = Word (integerToInt n)

instance Real Word where
  toRational (Word a) = toRational (u64ToInteger a)

instance Integral Word where
  quot (Word a) (Word b) = Word (uquotI a b)
  rem  (Word a) (Word b) = Word (uremI a b)
  div  (Word a) (Word b) = Word (uquotI a b)
  mod  (Word a) (Word b) = Word (uremI a b)
  toInteger (Word a) = u64ToInteger a

instance Bits Word where
  Word a .&. Word b = Word (andI a b)
  Word a .|. Word b = Word (orI a b)
  xor (Word a) (Word b) = Word (xorI a b)
  complement (Word a) = Word (xorI a (-1))
  zeroBits = Word 0
  bit i = if i < 0 || i >= 64 then Word 0 else Word (shlI 1 i)
  bitSizeMaybe _ = Just 64
  isSigned _ = False
  shiftL (Word a) i
    | i < 0     = panic "Bits.shiftL: negative shift"
    | i >= 64   = Word 0
    | otherwise = Word (shlI a i)
  shiftR (Word a) i
    | i < 0     = panic "Bits.shiftR: negative shift"
    | i >= 64   = Word 0
    | otherwise = Word (shrI a i)
  rotateL (Word a) i = Word (rotateL a i)
  rotateR (Word a) i = Word (rotateR a i)
  popCount (Word a) = popCount a
