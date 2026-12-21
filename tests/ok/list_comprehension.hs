module ListCompTest where

main :: IO ()
main = withRegion (1024 * 1024) $ do
  let xs = [ x * 2 | x <- [1..5], x > 2 ]
      tri = [ (x, y) | x <- [1..3], y <- [1..x] ]
      justs = [ x + 1 | Just x <- [Nothing, Just 10, Nothing, Just 20, Just 30] ]
      withLet = [ (x, sq) | x <- [1..5], let sq = x * x, sq > 10 ]
      nested = [ [ x + y | y <- [1..2] ] | x <- [10, 20] ]
      onlyGuardT = [ (42 :: Int) | True ]
      onlyGuardF = [ (42 :: Int) | False ]
      halves = [ x / 2 | x <- ([1.0, 2.0, 4.0] :: [Double]) ]
      big = [ x | x <- [1..5000], x `rem` 2 == 0 ]
  putStrLn (show xs)
  putStrLn (show tri)
  putStrLn (show justs)
  putStrLn (show withLet)
  putStrLn (show nested)
  putStrLn (show (onlyGuardT, onlyGuardF))
  putStrLn (show halves)
  printInt (length big)
  printInt (sum big)
