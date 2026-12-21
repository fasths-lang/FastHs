module Arith where

b2i :: Bool -> Int
b2i True  = 1
b2i False = 0

main :: IO ()
main = do
  printInt (3 + 4 * 5)
  printInt (10 - 25)
  printInt (negate 42)
  printInt (-7)
  printInt (17 `quot` 5)
  printInt (17 `rem` 5)
  printInt ((-7) `quot` 2)
  printInt ((-7) `rem` 2)
  printInt (7 `quot` (-2))
  printInt (7 `rem` (-2))
  printInt (max 10 20)
  printInt (min 10 20)
  printInt (b2i (5 == 5))
  printInt (b2i (5 /= 5))
  printInt (b2i (3 < 5))
  printInt (b2i (5 <= 5))
  printInt (b2i (6 > 5))
  printInt (b2i (4 >= 5))
  let maxI = 9223372036854775807
      minI = (-9223372036854775807) - 1
  printInt (b2i (maxI + 1 == minI))
  printInt (minI `rem` (-1))
