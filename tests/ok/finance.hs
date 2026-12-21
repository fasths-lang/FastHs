module Main where

import qualified Data.Decimal as D
import Data.Time.Calendar (Date(..))
import Finance.Calendar
import Finance.Cashflow
import qualified Finance.FixedIncome as F
import Finance.Money
import Finance.Options
import Finance.Portfolio
import Finance.Risk
import Finance.Series
import Numeric.LinearAlgebra (identity)

close :: Double -> Double -> Bool
close x y = abs (x-y) < 1.0e-9

near :: Maybe Double -> Double -> Bool
near (Just x) y = close x y
near _ _ = False

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "finance test"

dec :: String -> D.Decimal
dec s = case D.parse s of
  Just x -> x
  Nothing -> panic "bad decimal"

main :: IO ()
main = withRegion (32*1024*1024) $ do
  let start = Date 2023 1 1
      end = Date 2024 1 1
      friday = Date 2024 3 29
      holidays = [Date 2024 4 1]
  check (near (yearFraction Actual365Fixed start end) 1 &&
         near (yearFraction Actual360 end start) (negate 365/360) &&
         near (yearFraction ActualActualISDA start (Date 2024 7 2)) 1.5 &&
         near (yearFraction ThirtyE360 (Date 2024 1 31) (Date 2024 3 31)) (1/6))
  check (adjust ModifiedFollowing holidays (Date 2024 3 31) == Just friday &&
         advance holidays 1 friday == Just (Date 2024 4 2) &&
         advance holidays (-1) (Date 2024 4 2) == Just friday &&
         yearFraction Actual360 start (Date 2023 2 29) == Nothing)
  check (near (futureValue 0.1 2 100) 121 && near (presentValue 0.1 2 121) 100 &&
         near (payment 0 12 1200) 100 && near (payment 0.1 1 100) 110 && payment (-1) 1 5 == Nothing)
  let flows = [-100.0,60,60]
      dated = [(start,-100.0),(end,110.0)]
  check (near (npv 0.1 flows) 4.13223140495867 && near (irr flows 0 1) 0.1306623862918075 &&
         irr [1,2,3] 0 1 == Nothing && irr flows 0.5 0.6 == Nothing)
  check (near (xnpv Actual365Fixed 0.1 dated) 0 && near (xirr Actual365Fixed dated 0 1) 0.1 &&
         xnpv Actual360 0 (reverse dated) == Nothing)
  check (case F.bond 100 0.05 2 10 of
    Just b -> near (F.price b 0.05) 100 && near (F.yieldToMaturity b 100 0 1) 0.05 &&
              near (F.macaulayDuration b 0.05) 4.48543276462261 &&
              near (F.modifiedDuration b 0.05) 4.37603196548545
    _ -> False)
  check (case F.bond 100 0 1 2 of
    Just b -> near (F.price b 0.1) (100/1.21) && near (F.convexity b 0.1) (6/1.21)
    _ -> False)
  check (case market 100 100 1 0.05 0 of
    Just m -> near (premium Call m 0.2) 10.45058357218557 &&
              near (premium Put m 0.2) 5.57352602225697 &&
              near (impliedVolatility Call m 10.45058357218557 3) 0.2 &&
              impliedVolatility Put m 100 3 == Nothing &&
              (case greeks Call m 0.2 of
                Just (Greeks d g v t r) -> close d 0.636830651175619 && close g 0.018762017345847 &&
                  close v 37.5240346916938 && close t (-6.4140275464382) && close r 53.2324815453763
                _ -> False)
    _ -> False)
  check (case market 90 100 0 0 0 of
    Just m -> premium Put m 0.1 == Just 10 && greeks Put m 0.1 == Nothing &&
              impliedVolatility Put m 10 2 == Nothing
    _ -> False)
  check (returns [2,3,6] == Just [0.5,1] && returns [0,1] == Nothing &&
         (case logReturns [1,2] of
           Just [x] -> close x (log 2)
           _ -> False))
  check (near (annualVolatility 4 [1,2,3]) 2 && near (sharpe 4 1 [1,2,3]) 2 &&
         near (beta [2,4,6] [1,2,3]) 2 && sharpe 12 0 [1,1] == Nothing)
  check (near (maxDrawdown [1,2,1.5,3,2]) (1/3) &&
         near (portfolioVariance (identity 2) [0.5,0.5]) 0.5 &&
         near (historicalVaR 0.625 [4,2,1,3]) 3 && near (expectedShortfall 0.625 [4,2,1,3]) (11/3))
  check (sma 2 [1,2,3] == Just [1.5,2.5] && ema 3 [1,2,3,4] == Just [2,3] &&
         rsi 2 [1,1,1,1] == Just [50,50] && rsi 2 [1,2,3,4] == Just [100,100] &&
         movingRange 2 [3,2,4] == Just [(2,3),(2,4)] && near (vwap [(10,1),(20,3)]) 17.5)
  let tick = dec "0.01"
      px = dec "10.025"
      fee = dec "5"
  check (validLot 100 200 && not (validLot 0 0) && not (onTick tick px) &&
         roundPrice D.HalfEven tick px == D.parse "10.02" &&
         notional px 200 == D.parse "2005" &&
         commission D.Up tick (dec "0.001") fee (dec "5001") == D.parse "5.01")
  check (cashChange px 200 fee == D.parse "-2010" && cashChange px (-200) fee == D.parse "2000" &&
         averageFill D.HalfEven [(dec "10",100),(dec "12",300)] == D.parse "11.5" &&
         averageFill D.HalfEven [] == Nothing)
  check (minimumVariance (identity 2) == Just [0.5,0.5] && expectedReturn [0.5,0.5] [1,2] == Just 1.5 &&
         targetReturn (identity 2) [1,2] 1.75 == Just [0.25,0.75] &&
         targetReturn (identity 2) [1,1] 1 == Nothing &&
         (case riskContributions (identity 2) [0.5,0.5] of
           Just [u,v] -> close (u+v) (sqrt 0.5)
           _ -> False))
