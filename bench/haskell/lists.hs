module Main where

oneRound :: Int -> Int
oneRound n =
  let xs = [1..n]
      ys = map (\x -> x * 3) xs
      zs = filter (\x -> (x `rem` 2) == 0) ys
      rs = reverse zs
  in sumStrict rs 0

sumStrict :: [Int] -> Int -> Int
sumStrict []     acc = acc
sumStrict (x:xs) acc =
  let acc' = acc + x
  in acc' `seq` sumStrict xs acc'

repeatRounds :: Int -> Int -> Int -> Int
repeatRounds 0 _ acc = acc
repeatRounds k n acc =
  let acc' = acc + oneRound n
  in acc' `seq` repeatRounds (k - 1) n acc'

main :: IO ()
main = do
  s <- getLine
  let n = read s :: Int
  print (repeatRounds 40 n 0)
