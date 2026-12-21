module Main where

import qualified Data.Decimal as D
import Finance.Money (cashChange)
import Finance.Cashflow (irr)
import Finance.Options (Side(..), market, premium, greeks)
import Finance.Risk (maxDrawdown)
import Finance.Portfolio (minimumVariance)
import Numeric.LinearAlgebra (identity)

main :: IO ()
main = withRegion 1048576 $ do
  case (D.parse "10.025",D.parse "5.00") of
    (Just price,Just fee) -> print (fmap D.format (cashChange price 200 fee))
    _ -> panic "decimal parse failed"
  print (irr [-100.0,60,60] 0 1)
  case market 100 100 1 0.05 0 of
    Just m -> do
      print (premium Call m 0.2)
      print (greeks Call m 0.2)
    Nothing -> panic "market parameters"
  print (maxDrawdown [100,120,90,110])
  print (minimumVariance (identity 2))
