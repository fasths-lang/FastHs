module IoTest where

countdown :: Int -> IO ()
countdown 0 = printInt 0
countdown n = do
  printInt n
  countdown (n - 1)

compute :: Int -> IO Int
compute x = return (x * 2 + 1)

main :: IO ()
main = do
  let a = 3
  b <- compute a
  printInt b
  compute b >>= \c -> printInt c
  countdown 4
