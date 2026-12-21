module Data.Time.Calendar
  ( Date(..)
  , DateTime(..)
  , DayOfWeek(..)
  , isLeapYear
  , daysInMonth
  , isValidDate
  , daysFromCivil
  , civilFromDays
  , dayOfWeek
  , addDays
  , diffDays
  , epochToUtc
  , utcToEpoch
  , getCurrentUtc
  , formatDate
  , parseDate
  , formatIso8601
  , parseIso8601
  ) where

import FastPrelude
import qualified System.Time as Tm

-- Howard Hinnant's O(1) proleptic Gregorian calendar, Unix epoch <-> UTC DateTime,
-- and ISO-8601 / RFC 3339 date-time formatting and parsing.

data Date = Date Int Int Int deriving (Eq, Ord, Show)
data DateTime = DateTime Int Int Int Int Int Int deriving (Eq, Ord, Show)
data DayOfWeek = Sun | Mon | Tue | Wed | Thu | Fri | Sat deriving (Eq, Ord, Show, Enum, Bounded)

isLeapYear :: Int -> Bool
isLeapYear y = (rem y 4 == 0 && rem y 100 /= 0) || rem y 400 == 0

daysInMonth :: Int -> Int -> Int
daysInMonth y m
  | m == 2 = if isLeapYear y then 29 else 28
  | m == 4 || m == 6 || m == 9 || m == 11 = 30
  | m >= 1 && m <= 12 = 31
  | otherwise = 0

isValidDate :: Date -> Bool
isValidDate (Date y m d) = m >= 1 && m <= 12 && d >= 1 && d <= daysInMonth y m

floorDiv :: Int -> Int -> Int
floorDiv a b =
  let q = quot a b
      r = rem a b
  in if r < 0 then q - 1 else q

floorMod :: Int -> Int -> Int
floorMod a b =
  let r = rem a b
  in if r < 0 then r + b else r

-- Days since 1970-01-01 (can be negative for dates before 1970).
daysFromCivil :: Date -> Int
daysFromCivil (Date y0 m d) =
  let y   = if m <= 2 then y0 - 1 else y0
      era = floorDiv y 400
      yoe = y - era * 400
      mp  = if m > 2 then m - 3 else m + 9
      doy = quot (153 * mp + 2) 5 + d - 1
      doe = yoe * 365 + quot yoe 4 - quot yoe 100 + doy
  in era * 146097 + doe - 719468

civilFromDays :: Int -> Date
civilFromDays z0 =
  let z   = z0 + 719468
      era = floorDiv z 146097
      doe = z - era * 146097
      yoe = quot (doe - quot doe 1460 + quot doe 36524 - quot doe 146096) 365
      y   = yoe + era * 400
      doy = doe - (365 * yoe + quot yoe 4 - quot yoe 100)
      mp  = quot (5 * doy + 2) 153
      d   = doy - quot (153 * mp + 2) 5 + 1
      m   = if mp < 10 then mp + 3 else mp - 9
      y'  = if m <= 2 then y + 1 else y
  in Date y' m d

dayOfWeek :: Date -> DayOfWeek
dayOfWeek dt =
  -- 1970-01-01 was Thursday (index 4 where Sun=0)
  toEnum (floorMod (daysFromCivil dt + 4) 7)

addDays :: Int -> Date -> Date
addDays n dt = civilFromDays (daysFromCivil dt + n)

diffDays :: Date -> Date -> Int
diffDays a b = daysFromCivil a - daysFromCivil b

epochToUtc :: Int -> DateTime
epochToUtc secs =
  let days = floorDiv secs 86400
      remS = floorMod secs 86400
      Date y m d = civilFromDays days
      hh = quot remS 3600
      remM = rem remS 3600
      mm = quot remM 60
      ss = rem remM 60
  in DateTime y m d hh mm ss

utcToEpoch :: DateTime -> Int
utcToEpoch (DateTime y m d hh mm ss) =
  daysFromCivil (Date y m d) * 86400 + hh * 3600 + mm * 60 + ss

getCurrentUtc :: IO DateTime
getCurrentUtc = do
  ep <- Tm.getEpochSeconds
  return (epochToUtc ep)

padN :: Int -> Int -> String
padN width n =
  let s = show n
      need = width - length s
  in if need <= 0 then s else replicate need '0' ++ s

formatDate :: Date -> String
formatDate (Date y m d) =
  let ys = if y < 0 then '-' : padN 4 (negate y) else padN 4 y
  in ys ++ "-" ++ padN 2 m ++ "-" ++ padN 2 d

formatIso8601 :: DateTime -> String
formatIso8601 (DateTime y m d hh mm ss) =
  formatDate (Date y m d) ++ "T" ++ padN 2 hh ++ ":" ++ padN 2 mm ++ ":" ++ padN 2 ss ++ "Z"

parseDigits :: Int -> String -> Maybe (Int, String)
parseDigits k s0 = go k s0 0
  where
    go 0 rest acc = Just (acc, rest)
    go n (c:rs) acc | isDigit c = go (n - 1) rs (acc * 10 + (ord c - ord '0'))
    go _ _ _ = Nothing

expectChar :: Char -> String -> Maybe String
expectChar ch (c:rs) | c == ch = Just rs
expectChar _  _                = Nothing

parseDate :: String -> Maybe Date
parseDate s0 = do
  (y, r1) <- parseDigits 4 s0
  r2 <- expectChar '-' r1
  (m, r3) <- parseDigits 2 r2
  r4 <- expectChar '-' r3
  (d, r5) <- parseDigits 2 r4
  if null r5 && isValidDate (Date y m d) then Just (Date y m d) else Nothing

parseIso8601 :: String -> Maybe DateTime
parseIso8601 s0 = do
  (y, r1) <- parseDigits 4 s0
  r2 <- expectChar '-' r1
  (m, r3) <- parseDigits 2 r2
  r4 <- expectChar '-' r3
  (d, r5) <- parseDigits 2 r4
  r6 <- case r5 of
          ('T':rs) -> Just rs
          ('t':rs) -> Just rs
          (' ':rs) -> Just rs
          _        -> Nothing
  (hh, r7) <- parseDigits 2 r6
  r8 <- expectChar ':' r7
  (mm, r9) <- parseDigits 2 r8
  r10 <- expectChar ':' r9
  (ss, r11) <- parseDigits 2 r10
  let validTime = isValidDate (Date y m d) && hh >= 0 && hh <= 23 && mm >= 0 && mm <= 59 && ss >= 0 && ss <= 59
  if not validTime then Nothing
  else case r11 of
         ""    -> Just (DateTime y m d hh mm ss)
         "Z"   -> Just (DateTime y m d hh mm ss)
         "z"   -> Just (DateTime y m d hh mm ss)
         (sg:rs) | sg == '+' || sg == '-' -> do
           (oh, r12) <- parseDigits 2 rs
           r13 <- expectChar ':' r12
           (om, r14) <- parseDigits 2 r13
           if not (null r14) || oh > 23 || om > 59 then Nothing
           else
             let offSecs = (oh * 60 + om) * 60
                 ep = utcToEpoch (DateTime y m d hh mm ss)
                 epUtc = if sg == '+' then ep - offSecs else ep + offSecs
             in Just (epochToUtc epUtc)
         _ -> Nothing
