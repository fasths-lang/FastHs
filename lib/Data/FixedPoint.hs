-- Unit tags are phantom parameters. Clients choose their own distinct
-- unit types. The only conversion between units uses an explicit rate.
module Data.FixedPoint
  ( Fixed, Rate, fixed, value, rate, add, difference, times, convert
  , Precision, Whole, Hundredth, TenThousandth, whole, hundredth, tenThousandth
  , Quantized, roundTo, unscale, plus ) where

import qualified Data.Decimal as D

newtype Fixed unit = Fixed D.Decimal deriving (Eq, Ord)
newtype Rate src dst = Rate D.Decimal

fixed :: D.Decimal -> Fixed u
fixed = Fixed

value :: Fixed u -> D.Decimal
value (Fixed n) = n

rate :: D.Decimal -> Rate a b
rate = Rate

add :: Fixed u -> Fixed u -> Maybe (Fixed u)
add (Fixed x) (Fixed y) = fmap Fixed (D.add x y)

difference :: Fixed u -> Fixed u -> Maybe (Fixed u)
difference (Fixed x) (Fixed y) = fmap Fixed (D.subtract x y)

times :: Fixed u -> Int -> Maybe (Fixed u)
times (Fixed x) n = fmap Fixed (D.multiply D.TowardZero x (D.fromInt64 n))

convert :: D.Rounding -> Rate a b -> Fixed a -> Maybe (Fixed b)
convert m (Rate r) (Fixed n) = fmap Fixed (D.multiply m n r)

-- The step is stored in coefficient units. A quantized result cannot be
-- constructed directly or mixed with a different unit or resolution.
data Whole = Whole
data Hundredth = Hundredth
data TenThousandth = TenThousandth
newtype Precision p = Step Int
newtype Quantized u p = Amount D.Decimal deriving (Eq, Ord)

whole :: Precision Whole
whole = Step 1000000000000

hundredth :: Precision Hundredth
hundredth = Step 10000000000

tenThousandth :: Precision TenThousandth
tenThousandth = Step 100000000

roundTo :: D.Rounding -> Precision p -> Fixed u -> Maybe (Quantized u p)
roundTo mode (Step n) (Fixed x) =
  case D.fromCoefficient (fromIntegral n) of
    Just step -> fmap Amount (D.quantize mode x step)
    Nothing -> Nothing

unscale :: Quantized u p -> Fixed u
unscale (Amount x) = Fixed x

plus :: Quantized u p -> Quantized u p -> Maybe (Quantized u p)
plus (Amount a) (Amount b) = fmap Amount (D.add a b)
