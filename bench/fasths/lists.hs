module ListsBench where

oneRound :: Int -> IO Int
oneRound n = withRegion (16 * 1024 * 1024) $ do
  let xs = [1..n]
      ys = map (\x -> x * 3) xs
      zs = filter (\x -> (x `rem` 2) == 0) ys
      rs = reverse zs
  return (sum rs)

repeatRounds :: Int -> Int -> Int -> IO Int
repeatRounds 0 _ acc = return acc
repeatRounds k n acc = do
  s <- oneRound n
  repeatRounds (k - 1) n (acc + s)

main :: IO ()
main = do
  n <- readInt
  total <- repeatRounds 40 n 0
  printInt total
