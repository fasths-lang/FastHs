module Main where
both :: [Int] -> (Int,Int)
both xs =
  let ys = map (\x -> if x == 4 then panic "producer" else x) xs
  in (sum ys, length ys)
main :: IO ()
main = withRegion 4096 $ print (both [1..5])
