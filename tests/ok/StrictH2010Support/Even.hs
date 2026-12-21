module StrictH2010Support.Even (isEven) where

import StrictH2010Support.Odd (isOdd)

isEven :: Int -> Bool
isEven 0 = True
isEven n = isOdd (n - 1)
