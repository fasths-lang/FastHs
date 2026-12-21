module Main where

bad :: Int
bad = panic "global"

main :: IO ()
main = withRegion 4096 $ do
  let xs = map (\i -> if i == 2 then panic "producer" else i) [1..2]
      y = bad
  printInt (sum xs + y)
