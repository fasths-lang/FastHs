-- Exact decimal amounts, checked arithmetic, explicit tick and cash steps.
module Finance.Money
  ( validLot, onTick, roundPrice, notional, commission, cashChange, averageFill ) where

import FastPrelude
import qualified Data.Decimal as D

validLot :: Int -> Int -> Bool
validLot lot quantity = lot > 0 && quantity > 0 && rem quantity lot == 0

onTick :: D.Decimal -> D.Decimal -> Bool
onTick tick px = D.quantize D.TowardZero px tick == Just px

roundPrice :: D.Rounding -> D.Decimal -> D.Decimal -> Maybe D.Decimal
roundPrice rounding tick px = D.quantize rounding px tick

notional :: D.Decimal -> Int -> Maybe D.Decimal
notional px qty =
  if qty <= 0 then Nothing else D.multiply D.TowardZero px (D.fromInt64 qty)

-- Round the fee product to 12 decimal places, apply the minimum, then
-- quantize to the requested cash increment. All three inputs are amounts
-- in one currency except for the proportional rate.
commission :: D.Rounding -> D.Decimal -> D.Decimal -> D.Decimal -> D.Decimal -> Maybe D.Decimal
commission rounding step rate minimumFee gross =
  if any (< D.fromInt64 0) [rate,minimumFee,gross] then Nothing
  else case D.multiply rounding gross rate of
    Nothing -> Nothing
    Just fee -> D.quantize rounding (max minimumFee fee) step

-- A positive signed quantity denotes a purchase. Fees always reduce cash.
cashChange :: D.Decimal -> Int -> D.Decimal -> Maybe D.Decimal
cashChange px signedQty fee =
  if fee < D.fromInt64 0 || signedQty == 0 then Nothing
  else case D.multiply D.TowardZero px (D.fromInt64 signedQty) of
    Nothing -> Nothing
    Just amount -> case D.subtract (D.fromInt64 0) amount of
      Nothing -> Nothing
      Just cash -> D.subtract cash fee

averageFill :: D.Rounding -> [(D.Decimal,Int)] -> Maybe D.Decimal
averageFill rounding trades =
  let go [] amount count = D.divide rounding amount count
      go ((px,qty):rest) amount count =
        case (notional px qty,D.add count (D.fromInt64 qty)) of
          (Just trade,Just n) -> case D.add amount trade of
            Just total -> go rest total n
            Nothing -> Nothing
          _ -> Nothing
  in go trades (D.fromInt64 0) (D.fromInt64 0)
