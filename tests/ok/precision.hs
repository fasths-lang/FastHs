module Main where

import Numeric.Precision

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "precision test"

main :: IO ()
main = withRegion 134217728 $ do
  let h = 1 % 100000000000000000000
      a = [[1,1],[1,1+h]]
      b = [2,2+h]
  check (solveAdaptive a b h == Just (Exact,[1,1]))
  check (solveExact [[0,2],[3,1]] [6,9] == Just [2,3] &&
         solveExact [[1,2],[1,2]] [1,1] == Nothing && solveExact [[1,2]] [1] == Nothing)
  check (solveAdaptive [[3]] [1] h == Just (Exact,[1%3]) && solveAdaptive [[1]] [1] (-1) == Nothing)
  check (case solveAdaptive [[3]] [1] (1%1000000000000) of
    Just (Binary64,[x]) -> abs (x-1%3) < 1%10000000000000000
    _ -> False)
  check (solveAdaptive [[2,1],[1,3]] [4,7] 0 == Just (Exact,[1,2]))
