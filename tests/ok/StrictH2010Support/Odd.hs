module StrictH2010Support.Odd (isOdd) where

import StrictH2010Support.Even (isEven)

isOdd :: Int -> Bool
isOdd 0 = False
isOdd n = isEven (n - 1)
