module FusedBench where
import Control.Concurrent

-- Reuse the same input for packed runs. Range runs construct [lo..hi]
-- directly in the expression. The offset changes on every iteration.
step :: Int -> Int -> Int -> Int -> [Int] -> IO Int
step kind w n k xs = withRegion (384 * 1024 * 1024) $ do
  let f x = x * x + k
  if kind == 0 then return (sum (parMap w f xs))
  else if kind == 1 then return (sum (parMap w f [k..n+k-1]))
  else return (sum (parMap w (\x -> xorI (f x) (shrI x 3)) [k..n+k-1]))

repeatStep :: Int -> Int -> Int -> Int -> [Int] -> Int -> IO Int
repeatStep _ _ _ 0 _ acc = return acc
repeatStep kind w n k xs acc = do
  v <- step kind w n k xs
  repeatStep kind w n (k-1) xs (acc+v)

main :: IO ()
main = withRegion (512 * 1024 * 1024) $ do
  kind <- readInt
  w <- readInt
  n <- readInt
  k <- readInt
  let xs = if kind == 0 then parGenerate 1 n (\i -> i+1) else []
  total <- repeatStep kind w n k xs 0
  printInt total
