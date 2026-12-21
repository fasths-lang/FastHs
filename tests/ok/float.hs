module Floating where

data Pair = Pair Float Double

twice :: Num a => a -> a
twice x = x * 2

half x = x / 2

which :: Float -> Int
which (-1.25) = 7
which 3.5     = 9
which _       = 0

main :: IO ()
main = do
  printDouble (1 + 2.5 * 2)
  printFloat (half 12.5)
  printFloat ((16777216.0 + 1) - 16777216.0)
  printDouble ((16777216.0 + 1) - 16777216.0)
  printFloat 1.000000059604644775390625
  printFloat 1.0000000596046447753906250000000000000000000001
  printDouble 4.9406564584124654e-324
  printDouble (-0.0)
  printFloat (1 / (-0.0))
  printFloat (abs (-0.0))
  printDouble (0.0 / 0.0)
  let nan = (0 / 0 :: Double)
  printInt (if nan /= nan && not (nan == nan) && not (nan < 1) && not (nan >= 1) then 1 else 0)
  printInt (which (-1.25) + which 3.5 + which 1.0)
  printInt (truncateDouble (-9.9))
  printInt (truncateFloat (twice 3.5))
  printFloat (doubleToFloat (floatToDouble 0.125))
  printInt (if 2.5 < 3 then 1 else 0)
  f <- readFloat
  d <- readDouble
  r <- withRegion 8192 $ do
    cell <- newRef (Pair f d)
    Pair x y <- readRef cell
    putStrLn (showFloat x)
    putStrLn (showDouble y)
    printFloat (sum [x, 0.25])
    printInt (sum [1..3])
    return (twice y + floatToDouble x)
  printDouble r
