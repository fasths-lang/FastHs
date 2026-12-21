-- Checked signed NUMERIC(38,12). The private coefficient has |x| < 10^38.
module Data.Decimal
  ( Decimal, Rounding(..), coefficient, fromCoefficient, fromInt64
  , parse, format, add, subtract, multiply, divide, quantize ) where

import FastPrelude hiding (subtract)
import Data.Wide
import Data.Bits (shiftR)

newtype Decimal = D Int128 deriving (Eq, Ord)
data Rounding = TowardZero | Down | Up | HalfEven deriving (Eq)

scale :: Int128
scale = 1000000000000

limit :: Int128
limit = let p = 1000000000000000000 in p * p * 100

coefficient :: Decimal -> Int128
coefficient (D n) = n

fromCoefficient :: Int128 -> Maybe Decimal
fromCoefficient n = if n > negate limit && n < limit then Just (D n) else Nothing

fromInt64 :: Int -> Decimal
fromInt64 n = D (fromIntegral n * scale)

add :: Decimal -> Decimal -> Maybe Decimal
add (D x) (D y) =
  if (y > 0 && x >= limit - y) || (y < 0 && x <= negate limit - y)
  then Nothing else Just (D (x + y))

subtract :: Decimal -> Decimal -> Maybe Decimal
subtract x (D y) = add x (D (negate y))

magnitude :: Int128 -> Word128
magnitude n = let (hi,lo) = int128Words (abs n) in word128 hi lo

-- For wide products keep (quotient,remainder) of the consumed binary
-- prefix times b. Both temporaries stay below 3*10^38 + 2 < 2^128.
mulDiv :: Word128 -> Word128 -> Word128 -> Maybe (Word128, Word128)
mulDiv a b d
  | a == 0 || b == 0 = Just (0,0)
  | a <= quot maxBound b = Just (quot (a*b) d, rem (a*b) d)
  | otherwise =
      let whole = quot b d
          part = rem b d
          go i q r =
            if i < 0 then Just (q,r)
            else
              let one = rem (shiftR a i) 2 /= 0
                  t = r+r + (if one then part else 0)
                  carry = if t >= d+d then 2 else if t >= d then 1 else 0
                  next = q+q + (if one then whole else 0) + carry
              in if next >= magnitude limit then Nothing else go (i-1) next (t-carry*d)
      in go 127 0 0

roundUp :: Rounding -> Bool -> Word128 -> Word128 -> Word128 -> Bool
roundUp mode neg q r d = case mode of
  TowardZero -> False
  Down -> neg && r /= 0
  Up -> not neg && r /= 0
  HalfEven -> r > d-r || (r == d-r && rem q 2 /= 0)

scaled :: Rounding -> Bool -> Word128 -> Word128 -> Word128 -> Word128 -> Maybe Decimal
scaled mode neg a b d unit =
  if d == 0 then Nothing else
  case mulDiv a b d of
    Nothing -> Nothing
    Just (q,r) ->
      if q >= magnitude limit then Nothing else
      let n = if roundUp mode neg q r d then q+1 else q
      in if n > quot (magnitude limit - 1) unit then Nothing else
         let (hi,lo) = word128Words (n*unit)
             v = int128 hi lo
         in Just (D (if neg then negate v else v))

multiply :: Rounding -> Decimal -> Decimal -> Maybe Decimal
multiply m (D a) (D b) =
  scaled m ((a < 0) /= (b < 0)) (magnitude a) (magnitude b) (magnitude scale) 1

divide :: Rounding -> Decimal -> Decimal -> Maybe Decimal
divide m (D a) (D b) =
  scaled m ((a < 0) /= (b < 0)) (magnitude a) (magnitude scale) (magnitude b) 1

quantize :: Rounding -> Decimal -> Decimal -> Maybe Decimal
quantize m (D x) (D step) =
  if step <= 0 then Nothing else scaled m (x < 0) (magnitude x) 1 (magnitude step) (magnitude step)

-- Strict decimal wire grammar, no exponent, truncation or whitespace.
parse :: String -> Maybe Decimal
parse text =
  let (neg,ds) = case text of
        ('-':xs) -> (True,xs)
        ('+':xs) -> (False,xs)
        _ -> (False,text)
      pad n k = if k == 0 then Just (D (if neg then negate n else n))
                else if n >= quot limit 10 then Nothing else pad (n*10) (k-1)
      go [] n f = if f == 0 then Nothing else pad n (12 - max 0 f)
      go (c:cs) n f =
        if c == '.' && f == -1 then go cs n 0
        else if c < '0' || c > '9' || f == 12 || n >= quot limit 10 then Nothing
        else go cs (n*10 + fromIntegral (ord c-48)) (if f < 0 then f else f+1)
  in case ds of
       [] -> Nothing
       ('.':_) -> Nothing
       _ -> go ds 0 (-1)

format :: Decimal -> String
format (D n) =
  let v = abs n
      frac = show (rem v scale)
  in (if n < 0 then "-" else "") ++ show (quot v scale) ++ "." ++ replicate (12 - length frac) '0' ++ frac
