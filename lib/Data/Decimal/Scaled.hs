-- Explicit decimal storage boundaries and exact wide intermediate sums.
module Data.Decimal.Scaled
  ( Format, Value, Sum, format, parse, render, convert, zero, accumulate, finish, productSum ) where
import Data.Decimal (Rounding(..))

data Format = Format Int Int
data Value unit = Value Integer Int deriving (Eq)
data Sum unit = Total Integer Int

format :: Int -> Int -> Maybe Format
format p s = if p < 1 || p > 76 || s < 0 || s > p then Nothing else Just (Format p s)

power :: Int -> Integer
power n = let go k x = if k == 0 then x else go (k-1) (x * 10) in go n 1

parse :: Format -> String -> Maybe (Value unit)
parse (Format p s) input =
  let neg = take 1 input == "-"
      text = if neg || take 1 input == "+" then drop 1 input else input
      (whole,rest) = break (== '.') text
      frac = drop 1 rest
      ds = whole ++ frac
      digit c = c >= '0' && c <= '9'
  in if null whole || length text > 154 || (not (null rest) && null frac) ||
        length frac > s || not (all digit ds) || length (dropWhile (== '0') whole) > p-s then Nothing
     else let n = foldl (\v c -> v*10 + fromIntegral (ord c-48)) 0 ds * power (s-length frac)
          in Just (Value (if neg then negate n else n) s)

render :: Value unit -> String
render (Value n s) =
  let text = show (abs n)
      ds = replicate (max 0 (s+1-length text)) '0' ++ text
      point = length ds - s
  in (if n < 0 then "-" else "") ++ take point ds ++ (if s == 0 then "" else "." ++ drop point ds)

zero :: Sum unit
zero = Total 0 0

align :: Sum unit -> Integer -> Int -> Sum unit
align (Total a x) b y =
  if x >= y then Total (a + b * power (x-y)) x else Total (a * power (y-x) + b) y

accumulate :: Sum unit -> Value unit -> Sum unit
accumulate total (Value n s) = align total n s

productSum :: Sum unit -> Value unit -> Int -> Sum unit
productSum total (Value n s) quantity = align total (n * fromIntegral quantity) s

finish :: Format -> Rounding -> Sum unit -> Maybe (Value unit)
finish (Format p s) mode (Total n from) =
  let divisor = power (max 0 (from-s))
      (q,r) = quotRem (abs n * power (max 0 (s-from))) divisor
      up = case mode of
        TowardZero -> False
        Down -> n < 0 && r /= 0
        Up -> n > 0 && r /= 0
        HalfEven -> r > divisor-r || (r == divisor-r && rem q 2 /= 0)
      rounded = if up then q+1 else q
  in if rounded >= power p then Nothing else Just (Value (if n < 0 then negate rounded else rounded) s)

convert :: Format -> Rounding -> Value unit -> Maybe (Value unit)
convert f mode v = finish f mode (accumulate zero v)
