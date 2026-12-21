module Finance.Calendar
  ( Basis(..), Convention(..), yearFraction, businessDay, adjust, advance ) where

import FastPrelude
import Data.Time.Calendar

data Basis = Actual360 | Actual365Fixed | ActualActualISDA | ThirtyE360 deriving (Eq,Show)
data Convention = Following | Preceding | ModifiedFollowing deriving (Eq,Show)

valid :: Date -> Bool
valid dt@(Date y _ _) = y >= 1 && y <= 9999 && isValidDate dt

yearFraction :: Basis -> Date -> Date -> Maybe Double
yearFraction basis a@(Date y m d) b@(Date z n e)
  | not (valid a && valid b) = Nothing
  | b < a = fmap negate (yearFraction basis b a)
  | otherwise =
      let days = fromIntegral (diffDays b a) :: Double
          yearLen k = if isLeapYear k then 366.0 else 365.0
      in Just (case basis of
        Actual360 -> days/360
        Actual365Fixed -> days/365
        ThirtyE360 -> fromIntegral (360*(z-y)+30*(n-m)+min e 30-min d 30)/360
        ActualActualISDA ->
          if y == z then days/yearLen y
          else fromIntegral (diffDays (Date (y+1) 1 1) a) / yearLen y +
               fromIntegral (z-y-1) + fromIntegral (diffDays b (Date z 1 1)) / yearLen z)

businessDay :: [Date] -> Date -> Bool
businessDay holidays dt =
  valid dt && dayOfWeek dt /= Sat && dayOfWeek dt /= Sun && notElem dt holidays

adjust :: Convention -> [Date] -> Date -> Maybe Date
adjust convention holidays date@(Date year month _) =
  let seek step dt = if not (valid dt) then Nothing
                     else if businessDay holidays dt then Just dt
                     else seek step (addDays step dt)
  in case convention of
       Following -> seek 1 date
       Preceding -> seek (-1) date
       ModifiedFollowing -> case seek 1 date of
         Just x@(Date y m _) | y == year && m == month -> Just x
         _ -> seek (-1) date

-- Signed business days, excluding the initial date. Zero leaves it intact.
advance :: [Date] -> Int -> Date -> Maybe Date
advance holidays n date =
  let step = if n < 0 then -1 else 1
      go k dt =
        if not (valid dt) then Nothing
        else if k == 0 then Just dt
        else let next = addDays step dt
             in go (if businessDay holidays next then k-step else k) next
  in if n > 3660000 || n < -3660000 then Nothing else go n date
