module Data.Bits
  ( Bits(..)
  ) where

infixl 8 `shift`, `rotate`, `shiftL`, `shiftR`, `rotateL`, `rotateR`
infixl 7 .&.
infixl 6 `xor`
infixl 5 .|.

class Eq a => Bits a where
  (.&.)         :: a -> a -> a
  (.|.)         :: a -> a -> a
  xor           :: a -> a -> a
  complement    :: a -> a
  shift         :: a -> Int -> a
  rotate        :: a -> Int -> a
  zeroBits      :: a
  bit           :: Int -> a
  setBit        :: a -> Int -> a
  clearBit      :: a -> Int -> a
  complementBit :: a -> Int -> a
  testBit       :: a -> Int -> Bool
  bitSize       :: a -> Int
  bitSizeMaybe  :: a -> Maybe Int
  isSigned      :: a -> Bool
  shiftL        :: a -> Int -> a
  shiftR        :: a -> Int -> a
  rotateL       :: a -> Int -> a
  rotateR       :: a -> Int -> a
  popCount      :: a -> Int

  shift x i
    | i < 0     = if i == minBound then shiftR (shiftR x 1) maxBound else shiftR x (negate i)
    | i > 0     = shiftL x i
    | otherwise = x

  rotate x i
    | i < 0     = if i == minBound then rotateR (rotateR x 1) maxBound else rotateR x (negate i)
    | i > 0     = rotateL x i
    | otherwise = x

  setBit x i = x .|. bit i
  clearBit x i = x .&. complement (bit i)
  complementBit x i = x `xor` bit i
  testBit x i = (x .&. bit i) /= zeroBits
  bitSize x = case bitSizeMaybe x of
    Just n  -> n
    Nothing -> panic "Bits.bitSize: unbounded type"

instance Bits Int where
  (.&.) = andI
  (.|.) = orI
  xor = xorI
  complement x = xorI x (-1)
  zeroBits = 0
  bit i = if i < 0 || i >= 64 then 0 else shlI 1 i
  bitSizeMaybe _ = Just 64
  isSigned _ = True
  shiftL x i
    | i < 0     = panic "Bits.shiftL: negative shift"
    | i >= 64   = 0
    | otherwise = shlI x i
  shiftR x i
    | i < 0     = panic "Bits.shiftR: negative shift"
    | i >= 64   = if x < 0 then -1 else 0
    | otherwise = ashrI x i
  rotateL x i =
    let k = andI i 63
    in if k == 0 then x else orI (shlI x k) (shrI x (64 - k))
  rotateR x i =
    let k = andI i 63
    in if k == 0 then x else orI (shrI x k) (shlI x (64 - k))
  popCount = primPopCount

instance Bits Integer where
  0    .&. _    = 0
  _    .&. 0    = 0
  (-1) .&. y    = y
  x    .&. (-1) = x
  x    .&. y    =
    let (qx, rx) = divMod x 2
        (qy, ry) = divMod y 2
    in (qx .&. qy) * 2 + (if rx == 1 && ry == 1 then 1 else 0)

  0    .|. y    = y
  x    .|. 0    = x
  (-1) .|. _    = -1
  _    .|. (-1) = -1
  x    .|. y    =
    let (qx, rx) = divMod x 2
        (qy, ry) = divMod y 2
    in (qx .|. qy) * 2 + (if rx == 1 || ry == 1 then 1 else 0)

  xor 0    y    = y
  xor x    0    = x
  xor (-1) y    = complement y
  xor x    (-1) = complement x
  xor x    y    =
    let (qx, rx) = divMod x 2
        (qy, ry) = divMod y 2
    in xor qx qy * 2 + (if rx /= ry then 1 else 0)

  complement x = negate x - 1
  zeroBits = 0
  bit i = if i < 0 then 0 else shiftL 1 i
  bitSizeMaybe _ = Nothing
  isSigned _ = True
  shiftL (Integer _ []) _ = 0
  shiftL x i
    | i < 0     = shift x i
    | otherwise = x * (2 ^ i)
  shiftR (Integer _ []) _ = 0
  shiftR x@(Integer negative limbs) i
    | i == minBound = panic "Bits.shiftR: Integer result too large"
    | i < 0     = shiftL x (negate i)
    -- A base-10^9 limb takes at most 30 bits. Compare by division so
    -- even maxBound never overflows or forces an enormous power of two.
    | quot i 30 >= length limbs = if negative then -1 else 0
    | otherwise = div x (2 ^ i)
  rotateL = shiftL
  rotateR = shiftR
  popCount x0
    | x0 < 0    = negate (popCount (complement x0))
    | otherwise =
        let go 0 acc = acc
            go n acc =
              let (q, r) = quotRem n 2
              in go q (if r == 0 then acc else acc + 1)
        in go x0 0
