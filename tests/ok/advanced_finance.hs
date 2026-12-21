module Main where

import Finance.YieldCurve
import Finance.Exotic
import Finance.Options (Side(..))
import Finance.Rebalance
import qualified Numeric.LinearAlgebra as L

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "advanced finance test"

require :: Maybe a -> a
require Nothing = panic "finance domain"
require (Just x) = x

missing :: Maybe a -> Bool
missing Nothing = True
missing _ = False

near :: Double -> Double -> Bool
near a b = abs (a-b) <= 1.0e-10

main :: IO ()
main = withRegion 67108864 $ do
  let flat = require (fromZeroRates [(1,0.03),(5,0.03)])
      c = require (bootstrapPar [(1,0.04),(2,0.05),(3,0.03)])
  check (near (require (zeroRate flat 2)) 0.03 && discount flat 0 == Just 1 &&
         missing (discount flat 6) && missing (fromDiscounts [(1,0.9),(1,0.8)]))
  check (near (require (parSwapRate c [(1,1),(2,1),(3,1)])) 0.03 &&
         near (require (discount c 1)) (1/1.04))
  let coupons = [(1,1),(2,1),(3,1),(4,1)]
      flows = [(1,3),(2.5,3),(5,103)]
      y = require (bootstrap [Deposit 1 1 0.04,Forward 1 2 1 0.045,Swap coupons 0.05,CashBond flows 98])
  check (near (require (discount y 1)) (1/1.04) &&
         near (require (forwardRate y 1 2 1)) 0.045 &&
         near (require (parSwapRate y coupons)) 0.05 &&
         near (require (presentValue y flows)) 98)
  check (missing (bootstrap [Deposit 1 1 (-2)]) && missing (bootstrap [CashBond [] 10]) &&
         missing (bootstrap [Forward 1 3 2 0.04]) && missing (bootstrapPar [(1,1),(1,2)]))
  let m = require (contract 100 100 1 0.05 0 0.2)
      atm = require (contract 100 100 0 0.05 0 0.2)
      v style side = require (tree style side m 100)
  check (near (require (digital Call m)+require (digital Put m)) (exp (-0.05)) &&
         digital Call atm == Just 0 && geometricAsian Put atm == Just 0 &&
         near (require (geometricAsian Call m)) 5.546818633789196)
  check (v American Put > v European Put && near (v American Call) (v European Call) &&
         abs (v European Call-10.450583572185565) < 0.021)
  check (near (v (DownIn 90) Put+v (DownOut 90) Put) (v European Put) &&
         near (v (UpIn 110) Call+v (UpOut 110) Call) (v European Call) &&
         v (UpOut 100) Call == 0 && missing (tree (DownIn (-1)) Call m 3))
  let eye = L.identity 2
      lim = Limit 0.5 (-2) 2 3 0
      solve p q g = require (optimize eye [2,0] [p,q] g 1.0e-12 6)
  check (near (head (solve lim lim 1)) 1 && near (head (solve lim lim 1.4)) 1.2)
  check (near (head (solve (Limit 0.5 0 1 0.1 0) lim 1)) 0.6 &&
         near (head (solve (Limit 0.5 0 1 1 3) lim 1)) 0.5)
  let bad = Limit 0 0 0.2 1 0
  check (missing (optimize eye [0,0] [bad,bad] 1 0.001 5) &&
         missing (optimize eye [0,0] [lim,lim] 0.5 0.001 5) &&
         missing (optimize eye [0,0] [lim,lim] 1 0 0))
  let slice = require (prepareAsian m)
      deep = require (contract 100 250 1 0.05 0 0.2)
  check (asianAt Call slice 100 == geometricAsian Call m &&
         asianAt Put slice 250 == geometricAsian Put deep &&
         missing (asianAt Put slice 0) && missing (asianAt Call slice (0/0)))
