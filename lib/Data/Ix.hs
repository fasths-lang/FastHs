module Data.Ix
  ( Ix(range, index, inRange, rangeSize)
  , unsafeIndex
  , unsafeRangeSize
  ) where

import FastPrelude
import Data.Int (Int8, Int16, Int32, Int64)
import Data.Word (Word, Word8, Word16, Word32, Word64)

class Ord a => Ix a where
  range :: (a, a) -> [a]
  index :: (a, a) -> a -> Int
  unsafeIndex :: (a, a) -> a -> Int
  inRange :: (a, a) -> a -> Bool
  rangeSize :: (a, a) -> Int
  unsafeRangeSize :: (a, a) -> Int

  index b i
    | inRange b i = unsafeIndex b i
    | otherwise   = error "Data.Ix.index: index out of range"
  unsafeIndex = index
  rangeSize b@(_, h)
    | inRange b h = unsafeIndex b h + 1
    | otherwise   = 0
  unsafeRangeSize b@(_, h) = unsafeIndex b h + 1

instance Ix () where
  range ((), ()) = [()]
  unsafeIndex ((), ()) () = 0
  inRange ((), ()) () = True

instance Ix Bool where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromEnum x - fromEnum l
  inRange (l, u) x = l <= x && x <= u

instance Ix Ordering where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromEnum x - fromEnum l
  inRange (l, u) x = l <= x && x <= u

instance Ix Char where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = ord x - ord l
  inRange (l, u) x = l <= x && x <= u

instance Ix Int where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = x - l
  inRange (l, u) x = l <= x && x <= u

instance Ix Int8 where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromEnum x - fromEnum l
  inRange (l, u) x = l <= x && x <= u

instance Ix Int16 where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromEnum x - fromEnum l
  inRange (l, u) x = l <= x && x <= u

instance Ix Int32 where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromEnum x - fromEnum l
  inRange (l, u) x = l <= x && x <= u

instance Ix Int64 where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromEnum x - fromEnum l
  inRange (l, u) x = l <= x && x <= u

instance Ix Word where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromIntegral (x - l)
  inRange (l, u) x = l <= x && x <= u

instance Ix Word8 where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromEnum x - fromEnum l
  inRange (l, u) x = l <= x && x <= u

instance Ix Word16 where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromEnum x - fromEnum l
  inRange (l, u) x = l <= x && x <= u

instance Ix Word32 where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromEnum x - fromEnum l
  inRange (l, u) x = l <= x && x <= u

instance Ix Word64 where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = fromIntegral (x - l)
  inRange (l, u) x = l <= x && x <= u

instance Ix Integer where
  range (l, u) = enumFromTo l u
  unsafeIndex (l, _) x = integerToInt (x - l)
  inRange (l, u) x = l <= x && x <= u

instance (Ix a, Ix b) => Ix (a, b) where
  range ((l1, l2), (u1, u2)) =
    concatMap (\i1 -> map (\i2 -> (i1, i2)) (range (l2, u2))) (range (l1, u1))
  unsafeIndex ((l1, l2), (u1, u2)) (i1, i2) =
    unsafeIndex (l1, u1) i1 * unsafeRangeSize (l2, u2) + unsafeIndex (l2, u2) i2
  inRange ((l1, l2), (u1, u2)) (i1, i2) =
    inRange (l1, u1) i1 && inRange (l2, u2) i2

instance (Ix a, Ix b, Ix c) => Ix (a, b, c) where
  range ((l1, l2, l3), (u1, u2, u3)) =
    concatMap (\i1 -> concatMap (\i2 -> map (\i3 -> (i1, i2, i3)) (range (l3, u3))) (range (l2, u2))) (range (l1, u1))
  unsafeIndex ((l1, l2, l3), (u1, u2, u3)) (i1, i2, i3) =
    unsafeIndex (l3, u3) i3 + unsafeRangeSize (l3, u3) *
      (unsafeIndex (l2, u2) i2 + unsafeRangeSize (l2, u2) * unsafeIndex (l1, u1) i1)
  inRange ((l1, l2, l3), (u1, u2, u3)) (i1, i2, i3) =
    inRange (l1, u1) i1 && inRange (l2, u2) i2 && inRange (l3, u3) i3

instance (Ix a, Ix b, Ix c, Ix d) => Ix (a, b, c, d) where
  range ((l1, l2, l3, l4), (u1, u2, u3, u4)) =
    concatMap (\i1 -> concatMap (\i2 -> concatMap (\i3 -> map (\i4 -> (i1, i2, i3, i4)) (range (l4, u4))) (range (l3, u3))) (range (l2, u2))) (range (l1, u1))
  unsafeIndex ((l1, l2, l3, l4), (u1, u2, u3, u4)) (i1, i2, i3, i4) =
    unsafeIndex (l4, u4) i4 + unsafeRangeSize (l4, u4) *
      (unsafeIndex (l3, u3) i3 + unsafeRangeSize (l3, u3) *
        (unsafeIndex (l2, u2) i2 + unsafeRangeSize (l2, u2) * unsafeIndex (l1, u1) i1))
  inRange ((l1, l2, l3, l4), (u1, u2, u3, u4)) (i1, i2, i3, i4) =
    inRange (l1, u1) i1 && inRange (l2, u2) i2 && inRange (l3, u3) i3 && inRange (l4, u4) i4

instance (Ix a, Ix b, Ix c, Ix d, Ix e) => Ix (a, b, c, d, e) where
  range ((l1, l2, l3, l4, l5), (u1, u2, u3, u4, u5)) =
    concatMap (\i1 -> concatMap (\i2 -> concatMap (\i3 -> concatMap (\i4 -> map (\i5 -> (i1, i2, i3, i4, i5)) (range (l5, u5))) (range (l4, u4))) (range (l3, u3))) (range (l2, u2))) (range (l1, u1))
  unsafeIndex ((l1, l2, l3, l4, l5), (u1, u2, u3, u4, u5)) (i1, i2, i3, i4, i5) =
    unsafeIndex (l5, u5) i5 + unsafeRangeSize (l5, u5) *
      (unsafeIndex (l4, u4) i4 + unsafeRangeSize (l4, u4) *
        (unsafeIndex (l3, u3) i3 + unsafeRangeSize (l3, u3) *
          (unsafeIndex (l2, u2) i2 + unsafeRangeSize (l2, u2) * unsafeIndex (l1, u1) i1)))
  inRange ((l1, l2, l3, l4, l5), (u1, u2, u3, u4, u5)) (i1, i2, i3, i4, i5) =
    inRange (l1, u1) i1 && inRange (l2, u2) i2 && inRange (l3, u3) i3 && inRange (l4, u4) i4 && inRange (l5, u5) i5
