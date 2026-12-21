module RegionEscape where

main :: IO ()
main = do
  xs <- withRegion 4096 (return [1, 2, 3])
  printInt (length xs)
