module Data.Ratio
  ( Ratio
  , Rational
  , (%)
  , numerator
  , denominator
  , approxRational
  ) where

import FastPrelude

instance (Integral a, Read a) => Read (Ratio a) where
  readsPrec p =
    readParen (p > 7) (\r ->
      let step (n, s1) =
            case dropWhile isSpace s1 of
              ('%':s2) -> map (\(d, s3) -> (reduce n d, s3)) (readsPrec 8 s2)
              _        -> []
      in concatMap step (readsPrec 8 r))

instance Integral a => Enum (Ratio a) where
  succ x = x + 1
  pred x = x - 1
  toEnum n = fromIntegral n
  fromEnum x = fromIntegral (truncate x :: Integer)

-- Haskell 2010 Ch. 22.1 simplest rational approximation within epsilon
approxRational :: RealFrac a => a -> a -> Rational
approxRational rat eps = simplest (toRational (rat - eps)) (toRational (rat + eps))
  where
    simplest x y
      | y < x     = simplest y x
      | x == y    = x
      | x > 0     = simplest' (numerator x) (denominator x) (numerator y) (denominator y)
      | y < 0     = negate (simplest' (negate (numerator y)) (denominator y) (negate (numerator x)) (denominator x))
      | otherwise = 0 % 1
    simplest' n d n' d' =
      let (q, r)   = quotRem n d
          (q', r') = quotRem n' d'
      in if r == 0 then q % 1
         else if q /= q' then (q + 1) % 1
         else let rr = simplest' d' r' d r
              in (q * numerator rr + denominator rr) % numerator rr
