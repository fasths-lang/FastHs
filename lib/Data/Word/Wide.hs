module Data.Word.Wide
  ( mulHigh64
  , mul64
  , mulSigned64
  ) where

import FastPrelude

-- Int carries a 64-bit word. Results are (high, low), not a narrowing
-- conversion. The low word is the same for both interpretations.
mulHigh64 :: Int -> Int -> Int
mulHigh64 = primUMulHigh

-- Treat both arguments as unsigned bit patterns.
mul64 :: Int -> Int -> (Int, Int)
mul64 a b = (mulHigh64 a b, a * b)

-- Signed two's complement product. Sign extension subtracts the other
-- word from the high half for each negative input.
mulSigned64 :: Int -> Int -> (Int, Int)
mulSigned64 a b =
  let hi = mulHigh64 a b - (if a < 0 then b else 0) - (if b < 0 then a else 0)
  in (hi, a * b)
