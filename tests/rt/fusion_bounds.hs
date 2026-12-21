module Main where

-- An integer divisor is only a total operation if it cannot be zero or
-- trigger the signed overflow case. A right fold must keep the first trap.
main :: IO ()
main = withRegion 4096 $ printInt
  (foldr (+) 0 (map (\i -> if i == 1 then quot i 0 else quot minBound (-1)) [1..2]))
