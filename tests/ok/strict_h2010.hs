module StrictH2010 where

import Prelude
import qualified FastPrelude as FP
import Data.Array
import Data.Bits
import Data.Char
import Data.Complex
import Data.Int
import Data.Ix
import Data.Ratio
import Data.Word
import Foreign
import Foreign.C
import Numeric
import System.Environment
import System.IO
import System.IO.Error
import StrictH2010Support.Even
import StrictH2010Support.Odd

default (Double, Int)

-- Datatype context (H2010 Ch. 4.2.1)
data Eq a => EqBox a = EqBox a

sameBox :: Eq a => EqBox a -> EqBox a -> Bool
sameBox (EqBox x) (EqBox y) = x == y

-- Top-level pattern bindings (H2010 Ch. 4.4.3)
(topA, topB) = (10 :: Int, 20 :: Int)
Just (topX, topY) = Just (3 :: Int, 4 :: Int)

-- deriving Ix for both enum and single-constructor product (H2010 Ch. 11 & 19.2)
data Dir = North | East | South | West deriving (Eq, Ord, Enum, Bounded, Ix, Show)
data Coord = Coord Dir Int deriving (Eq, Ord, Ix, Show)

-- Unicode identifiers and operators
(⊕) :: Int -> Int -> Int
x ⊕ y = x * 10 + y

α :: Int
α = 4 ⊕ 2

main :: IO ()
main = withRegion 16777216 $ do
  -- 1. Cyclic modules
  print (isEven 10, isOdd 11, isEven 7)

  -- 2. default (Double, Int)
  print (1 + 2)

  -- 3. Datatype context & top-level pattern bindings
  print (sameBox (EqBox (5 :: Int)) (EqBox 5), topA + topB + topX * topY)

  -- 4. Polymorphic local bindings (inferred, signed, constrained, recursive)
  let polyId x = x
      polyPair :: a -> b -> (b, a)
      polyPair x y = (y, x)
      polyEq :: Eq a => a -> a -> Bool
      polyEq x y = x == y
      polyLen :: [a] -> Int
      polyLen []     = 0
      polyLen (_:xs) = 1 + polyLen xs
  print (polyId (7 :: Int), polyId True, polyPair 'a' (3 :: Int), polyEq (1 :: Int) 1, polyEq True False, polyLen [1 :: Int, 2, 3] + polyLen "hi")

  -- 5. Arbitrary-precision Integer literals, Ratio/Rational, RealFloat
  let big = 123456789012345678901234567890 :: Integer
      bigHex = 0x10000000000000000 :: Integer
      rat = 3 % 4 + (1 % 6 :: Rational)
      (m, e) = decodeFloat (1.5 :: Double)
  print (big + 1)
  print (bigHex == (2 :: Integer) ^ (64 :: Int))
  print (rat, toRational (0.75 :: Double), fromRational (5 % 8) :: Double, approxRational (3.14159265358979 :: Double) 0.00001)
  print (floatRadix (undefined :: Double), floatDigits (undefined :: Double), floatRange (undefined :: Double), encodeFloat m e :: Double, scaleFloat 2 (1.5 :: Double), isIEEE (undefined :: Float), isNaN ((0.0 :: Double) / 0.0), isInfinite ((1.0 :: Double) / 0.0), isNegativeZero (-0.0 :: Double))

  -- 6. deriving Ix, Data.Ix, Data.Array, Data.Complex, Numeric
  let arr = array (Coord North 0, Coord East 2) [(Coord d i, fromEnum d * 10 + i) | d <- [North..East], i <- [0..2]]
      arr2 = arr // [(Coord East 1, 99)]
      z = (3.0 :: Double) :+ 4.0
  print (range (North, South), index (Coord North 0, Coord East 2) (Coord East 1), arr ! Coord North 2, arr2 ! Coord East 1)
  print (magnitude z, realPart (z * conjugate z))
  putStrLn (showHex (255 :: Int) "" ++ "," ++ showFFloat (Just 2) (3.14159 :: Double) "" ++ "," ++ show (fst (head (readHex "ff" :: [(Int, String)]))))

  -- 7. Unicode & Data.Char
  print (α, length "你好λ", generalCategory 'A', generalCategory 'λ', generalCategory '3', showLitChar '\n' "", fst (head (readLitChar "\\n")))

  -- 8. Data.Bits (bitSize + Bits Integer)
  print (bitSize (undefined :: Word32), (255 :: Integer) .&. 15, ((-5) :: Integer) .&. 3, popCount (255 :: Integer))

  -- 9. System.IO, System.IO.Error (catchIOError/tryIOError), System.Environment.getProgName
  prog <- getProgName
  print (not (null prog))
  mdir <- FP.getEnv "TMPDIR"
  let dir = case mdir of { Just d -> FP.strToChars d; Nothing -> "/tmp" }
      path = dir ++ "/fasths_h2010_io.txt"
  withFile path WriteMode $ \h -> do
    hPutStrLn h "alpha"
    hPutStrLn h "beta"
    hFlush h
  withFile path ReadMode $ \h -> do
    sz <- hFileSize h
    c0 <- hLookAhead h
    l1 <- hGetLine h
    pos <- hTell h
    hSeek h AbsoluteSeek 0
    l1b <- hGetLine h
    l2 <- hGetLine h
    eof <- hIsEOF h
    eRes <- tryIOError (hGetChar h)
    let gotEof = case eRes of { Left err -> isEOFError err; Right _ -> False }
    print (sz, c0, l1 == l1b, l2, pos, eof, gotEof)
  missRes <- tryIOError (openFile (dir ++ "/no_such_h2010_file_xyz") ReadMode)
  let gotDne = case missRes of { Left err -> isDoesNotExistError err; Right _ -> False }
  userRes <- tryIOError (ioError (userError "boom"))
  let gotUser = case userRes of { Left err -> isUserError err && ioeGetErrorString err == "boom"; Right _ -> False }
  print (gotDne, gotUser)

  -- 10. Region-backed Foreign.* (zero external symbols)
  s1 <- withCString "你好λ" peekCString
  s2 <- withCWString "Hiλ" peekCWString
  xs <- withArray ([5, 10, 15] :: [CInt]) (peekArray 3)
  sp <- newStablePtr (77 :: Int)
  sv <- deRefStablePtr sp
  freeStablePtr sp
  print (s1 == "你好λ", s2 == "Hiλ", xs, sv, sizeOf (undefined :: CInt), alignment (undefined :: CDouble))
