module Main where
import qualified Data.FixedPoint as F
import qualified Data.Decimal as D
data Price = Price
data Quantity = Quantity
main :: IO ()
main =
  let p = F.fixed (D.fromInt64 1) :: F.Fixed Price
      q = F.fixed (D.fromInt64 2) :: F.Fixed Quantity
  in printInt (case F.add p q of { Nothing -> 0; Just _ -> 1 })
