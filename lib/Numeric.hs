module Numeric
  ( showSigned
  , showIntAtBase
  , showInt
  , showHex
  , showOct
  , readSigned
  , readInt
  , readDec
  , readOct
  , readHex
  , showEFloat
  , showFFloat
  , showGFloat
  , showFloat
  , floatToDigits
  , readFloat
  , lexDigits
  , fromRat
  ) where

import FastPrelude hiding (showInt, showFloat, readFloat)
import qualified FastPrelude as FP
import Data.Char (intToDigit, digitToInt, isOctDigit, isHexDigit)
import Data.Ratio

showSigned :: Real a => (a -> ShowS) -> Int -> a -> ShowS
showSigned showPos p x r
  | x < 0     = showParen (p > 6) (showChar '-' . showPos (negate x)) r
  | otherwise = showPos x r

showIntAtBase :: Integral a => a -> (Int -> Char) -> a -> ShowS
showIntAtBase base toChr n0 r0
  | base <= 1 = error "Numeric.showIntAtBase: base must be > 1"
  | n0 < 0    = error "Numeric.showIntAtBase: applied to negative number"
  | otherwise =
      let go n r =
            let (q, d) = quotRem n base
                c = toChr (fromIntegral d)
                r' = c : r
            in if q == 0 then r' else go q r'
      in go n0 r0

showInt :: Integral a => a -> ShowS
showInt = showIntAtBase 10 intToDigit

showHex :: Integral a => a -> ShowS
showHex = showIntAtBase 16 intToDigit

showOct :: Integral a => a -> ShowS
showOct = showIntAtBase 8 intToDigit

lexDigits :: ReadS String
lexDigits s =
  let (ds, r) = span isDigit s
  in if null ds then [] else [(ds, r)]

readInt :: Num a => a -> (Char -> Bool) -> (Char -> Int) -> ReadS a
readInt radix isDig digToInt s =
  let (ds, r) = span isDig s
      val = foldl (\acc c -> acc * radix + fromIntegral (digToInt c)) 0 ds
  in if null ds then [] else [(val, r)]

readDec :: (Eq a, Num a) => ReadS a
readDec = readInt 10 isDigit digitToInt

readOct :: (Eq a, Num a) => ReadS a
readOct = readInt 8 isOctDigit digitToInt

readHex :: (Eq a, Num a) => ReadS a
readHex = readInt 16 isHexDigit digitToInt

readSigned :: Real a => ReadS a -> ReadS a
readSigned readPos = readParen False read'
  where
    read' r0 =
      let r = dropWhile isSpace r0
      in case r of
           ('-':s) -> map (\(x, t) -> (negate x, t)) (readPos s)
           _       -> readPos r

readFloat :: RealFrac a => ReadS a
readFloat s0 =
  let s = dropWhile isSpace s0
      (d1, r1) = span isDigit s
      (d2, r2) = case r1 of
                   ('.':rest) -> let (f, r') = span isDigit rest in (f, r')
                   _          -> ([], r1)
      (expVal, r3) =
        case r2 of
          (e:rest) | e == 'e' || e == 'E' ->
            let (negE, rest1) = case rest of
                                  ('-':t) -> (True, t)
                                  ('+':t) -> (False, t)
                                  _       -> (False, rest)
                (ed, r') = span isDigit rest1
                ev = foldl (\a c -> a * 10 + digitToInt c) 0 ed
            in if null ed then (0, r2) else (if negE then negate ev else ev, r')
          _ -> (0, r2)
  in if null d1 then []
     else
       let mant = foldl (\a c -> a * 10 + fromIntegral (digitToInt c)) (0 :: Integer) (d1 ++ d2)
           netE = expVal - length d2
           rat = if netE >= 0 then (mant * (10 ^ netE)) % 1
                 else mant % (10 ^ negate netE)
       in [(fromRational rat, r3)]

-- Convert positive RealFloat value to (digits in base, exponent)
floatToDigits :: RealFloat a => Integer -> a -> ([Int], Int)
floatToDigits _ 0 = ([0], 0)
floatToDigits base x0 =
  let x = abs x0
      (m, e) = decodeFloat x
      rat = if e >= 0 then (m * (floatRadix x ^ e)) % 1
            else m % (floatRadix x ^ negate e)
      b = base
      -- Normalize rat into [1/b, 1) and track exponent k so x = rat' * b^k
      scaleUp r k =
        if numerator r * b < denominator r then scaleUp (r * (b % 1)) (k - 1)
        else (r, k)
      scaleDown r k =
        if numerator r >= denominator r then scaleDown (r / (b % 1)) (k + 1)
        else (r, k)
      (rNorm, kExp) =
        if numerator rat >= denominator rat then scaleDown rat 0
        else scaleUp rat 0
      maxDigs = if floatDigits x <= 24 then 9 else 17
      extract 0 _ acc = reverse acc
      extract remD r acc =
        let r1 = r * (b % 1)
            (q, remN) = quotRem (numerator r1) (denominator r1)
            d = integerToInt q
        in if remN == 0 then reverse (d : acc)
           else extract (remD - 1) (remN % denominator r1) (d : acc)
      ds0 = extract maxDigs rNorm []
      ds = reverse (dropWhile (== 0) (reverse ds0))
  in (if null ds then [0] else ds, kExp)

roundDigits :: Int -> [Int] -> Int -> ([Int], Int)
roundDigits n ds0 e0 =
  let pad = n + 1 - length ds0
      ds = if pad > 0 then ds0 ++ replicate pad 0 else ds0
      (keep, rest) = splitAt n ds
      carry0 = case rest of
                 (d:_) -> if d >= 5 then 1 else 0
                 []    -> 0
      addCarry [] c acc = if c == 0 then (acc, e0) else (1 : init (acc ++ [0]), e0 + 1)
      addCarry (d:rs) c acc =
        let s = d + c
        in if s >= 10 then addCarry rs 1 (0 : acc)
           else addCarry rs 0 (s : acc)
  in if n <= 0 then
       let c = case ds of { (d:_) -> if d >= 5 then 1 else 0; [] -> 0 }
       in ([c], e0 + (if c == 1 then 1 else 0))
     else addCarry (reverse keep) carry0 []

showFixed :: RealFloat a => Maybe Int -> a -> ShowS
showFixed mDecs x
  | isNaN x      = showString "NaN"
  | isInfinite x = showString (if x < 0 then "-Infinity" else "Infinity")
  | x < 0 || isNegativeZero x = showChar '-' . showFixed mDecs (abs x)
  | otherwise =
      let (ds0, e0) = floatToDigits 10 x
          ds = if x == 0 then [0] else ds0
          e  = if x == 0 then 0 else e0
      in case mDecs of
           Nothing ->
             if e <= 0 then
               showString "0." . showString (replicate (negate e) '0') . showString (map intToDigit ds)
             else if e >= length ds then
               showString (map intToDigit ds) . showString (replicate (e - length ds) '0') . showString ".0"
             else
               let (iP, fP) = splitAt e ds
               in showString (map intToDigit iP) . showChar '.' . showString (map intToDigit fP)
           Just d ->
             let (rds, re) = if e + d <= 0 then ([0], 0) else roundDigits (e + d) ds e
                 allDigs = if re <= 0 then replicate (negate re) 0 ++ rds else rds
                 (iP, fP0) = if re <= 0 then ([0], allDigs) else splitAt re (allDigs ++ replicate (max 0 (re + d - length allDigs)) 0)
                 fP = take d (fP0 ++ replicate d 0)
             in if d == 0 then showString (map intToDigit iP)
                else showString (map intToDigit iP) . showChar '.' . showString (map intToDigit fP)

showExpFmt :: RealFloat a => Maybe Int -> a -> ShowS
showExpFmt mDecs x
  | isNaN x      = showString "NaN"
  | isInfinite x = showString (if x < 0 then "-Infinity" else "Infinity")
  | x < 0 || isNegativeZero x = showChar '-' . showExpFmt mDecs (abs x)
  | x == 0 =
      case mDecs of
        Nothing -> showString "0.0e0"
        Just 0  -> showString "0e0"
        Just d  -> showString "0." . showString (replicate d '0') . showString "e0"
  | otherwise =
      let (ds0, e0) = floatToDigits 10 x
          (ds, e) = case mDecs of
                      Nothing -> (ds0, e0)
                      Just d  -> roundDigits (d + 1) ds0 e0
          hd = head ds
          tl = tail ds
          tlStr = case mDecs of
                    Nothing -> if null tl then "0" else map intToDigit tl
                    Just 0  -> ""
                    Just d  -> map intToDigit (take d (tl ++ replicate d 0))
          dotPart = if null tlStr then id else showChar '.' . showString tlStr
      in showChar (intToDigit hd) . dotPart . showChar 'e' . shows (e - 1)

showFFloat :: RealFloat a => Maybe Int -> a -> ShowS
showFFloat = showFixed

showEFloat :: RealFloat a => Maybe Int -> a -> ShowS
showEFloat = showExpFmt

showGFloat :: RealFloat a => Maybe Int -> a -> ShowS
showGFloat mDecs x
  | isNaN x || isInfinite x = showFixed mDecs x
  | otherwise =
      let ax = abs x
      in if ax /= 0 && (ax < 0.1 || ax >= 1.0e7)
         then showExpFmt mDecs x
         else showFixed mDecs x

showFloat :: RealFloat a => a -> ShowS
showFloat = showGFloat Nothing

fromRat :: RealFloat a => Rational -> a
fromRat = fromRational
