module NumericReadTest where
import Data.Bits
import Data.Int
import Data.Word
import Data.Integer
import Data.Ratio

infixl 6 :+:

data Expr
  = Lit Int
  | Expr :+: Expr
  deriving (Eq, Show, Read)

data Point = Point { px :: Int, py :: Int } deriving (Eq, Show, Read)

data Tree a = Leaf | Node (Tree a) a (Tree a) deriving (Eq, Show, Read)

nearD :: Double -> Double -> Bool
nearD a b = abs (a - b) < 1.0e-11

nearF :: Float -> Float -> Bool
nearF a b = abs (a - b) < 1.0e-5

factBig :: Integer -> Integer
factBig n =
  let go k acc = if k <= 1 then acc else go (k - 1) (acc * k)
  in go n 1

main :: IO ()
main = withRegion (4 * 1024 * 1024) $ do
  -- Distinct Char type & instances
  putStrLn (show 'a')
  putStrLn (show '\n')
  putStrLn (show ['a'..'e'])
  print (ord 'A', chr 65, (minBound :: Char) == '\0')
  print (read "'z'" :: Char, read "'\\n'" :: Char, read "\"hi\\n!\"" :: Str)

  -- Integral: quot/rem vs div/mod, gcd, lcm, ^, ^^, even/odd, fromIntegral
  print (divMod 7 3 :: (Int, Int), divMod (-7) 3 :: (Int, Int), divMod 7 (-3) :: (Int, Int), divMod (-7) (-3) :: (Int, Int))
  print (gcd 48 18 :: Int, lcm 12 18 :: Int, even (4 :: Int), odd (5 :: Int))
  print ((2 :: Int) ^ (10 :: Int), (2.0 :: Double) ^^ (-2 :: Int))
  print (signum (-5 :: Int), signum (0 :: Int), signum (9 :: Int), recip (4.0 :: Double))

  -- RealFrac: truncate, floor, ceiling, round (banker's rounding)
  print (truncate (2.7 :: Double) :: Int, floor (2.7 :: Double) :: Int, ceiling (2.7 :: Double) :: Int)
  print (truncate (-2.7 :: Double) :: Int, floor (-2.7 :: Double) :: Int, ceiling (-2.7 :: Double) :: Int)
  print (round (2.5 :: Double) :: Int, round (3.5 :: Double) :: Int, round (-2.5 :: Double) :: Int, round (-3.5 :: Double) :: Int)

  -- Floating (Double & Float, zero libm!)
  let okD = nearD (sqrt 2.0) 1.4142135623730951
         && nearD (exp 1.0) 2.718281828459045
         && nearD (log (exp 3.5)) 3.5
         && nearD (sin (pi / 6.0)) 0.5
         && nearD (cos (pi / 3.0)) 0.5
         && nearD (tan (pi / 4.0)) 1.0
         && nearD (asin 0.5) (pi / 6.0)
         && nearD (acos 0.5) (pi / 3.0)
         && nearD (atan 1.0) (pi / 4.0)
         && nearD (sinh 0.0) 0.0
         && nearD (cosh 0.0) 1.0
         && nearD (asinh (sinh 1.2)) 1.2
         && nearD (acosh (cosh 1.2)) 1.2
         && nearD (atanh (tanh 0.7)) 0.7
         && nearD (2.0 ** 0.5) (sqrt 2.0)
         && nearD (logBase 2.0 32.0) 5.0
      okF = nearF (sqrt (9.0 :: Float)) 3.0
         && nearF (sin (pi / 2.0 :: Float)) 1.0
         && nearF (exp (log (5.0 :: Float))) 5.0
  print (okD, okF)

  -- ShowS combinators
  putStrLn ((showString "v=" . shows (42 :: Int) . showChar '!') "")

  -- Read & deriving Read
  print (read "-42" :: Int, read "((True))" :: Bool, read "()" :: (), read "(1, True, \"ok\")" :: (Int, Bool, Str))
  print (read "[1, 2, -3]" :: [Int])
  print (read "Just (Just (-7))" :: Maybe (Maybe Int))
  let t0 = Node (Node Leaf 1 Leaf) 2 (Node Leaf 3 Leaf)
      p0 = Point { px = 10, py = -20 }
      e0 = (Lit 1 :+: Lit 2) :+: Lit 3
  print ((read (show t0) :: Tree Int) == t0)
  print ((read (show p0) :: Point) == p0)
  print ((read (show e0) :: Expr) == e0)
  print (readMaybe "123" :: Maybe Int, readMaybe "nope" :: Maybe Int)

  -- Data.Int, Data.Word, Data.Bits
  let i8 = (127 :: Int8) + 1
      w8 = (255 :: Word8) + 1
      w64 = maxBound :: Word64
  print (i8, w8, w64, w64 > (100 :: Word64), quot w64 10)
  print (popCount (0xFF0F :: Int), shiftL (1 :: Int) 5, shiftR (-16 :: Int) 2, testBit (8 :: Int) 3, setBit (0 :: Int) 4, clearBit (15 :: Int) 1)

  -- Data.Integer (region-allocated arbitrary precision)
  let f50 = factBig 50
  putStrLn (show f50)
  let bigA = read "1234567890123456789012345678901234567890" :: Integer
      bigB = read "98765432109876543210" :: Integer
      (bq, br) = quotRem bigA bigB
  print (bq * bigB + br == bigA, br >= 0 && br < bigB, (-bigA) + bigA == 0)

  -- Data.Ratio & Rational exact decimal arithmetic
  let r1 = (1 % 3) + (1 % 6) :: Rational
      r2 = (0.1 + 0.2) :: Rational
  print (r1, r2 == (3 % 10), numerator r2, denominator r2, recip (2 % 5 :: Rational))
  print (properFraction (7 % 3 :: Rational) :: (Int, Rational))
