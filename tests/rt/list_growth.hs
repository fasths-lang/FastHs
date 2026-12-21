module ListGrowth where

main :: IO ()
main = withRegion 200 $ do
  let fill i xs = if i == 6 then xs else fill (i + 1) (snoc xs i)
  printInt (length (fill 1 []))
