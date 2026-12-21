module Parallel where

import Control.Concurrent

check :: Bool -> IO ()
check True = return ()
check False = panic "parallel result mismatch"

-- Vary both worker count and size. A completed scope must release every
-- borrow before the same tiny region is reused on the next iteration.
reuse :: Int -> IO ()
reuse 0 = return ()
reuse k = do
  ok <- withRegion 4096 $ do
    let n = (k * 37) `rem` 199
        xs = parGenerate (1 + k `rem` 7) n (\i -> i + k)
    return (length xs == n && sum xs == n * k + quot (n * (n - 1)) 2)
  check ok
  reuse (k - 1)

data Triple = Triple Int Int Int

main :: IO ()
main = do
  reuse 200
  withRegion (4 * 1024 * 1024) $ do
    check (null (parGenerate 4 0 (\_ -> panic "empty" :: Int)))
    check (null (parGenerate 2 (-1) (\_ -> 1)))
    check (parGenerate 64 1 (\i -> i + 5) == [5])
    check (parMap 4 (\x -> x * 3) [3, 2, 1] == [9, 6, 3])
    check (parMap 4 (\x -> x + 1) (reverse [1..1001]) == [1002, 1001 .. 2])
    check (null (parMap 2 (\x -> x + 1) []))
    let k = (7, 11)
        f i = fst k * i + snd k
        ys = parGenerate 4 4099 f
    check (ys == map f [0..4098])
    check (parFoldMap 3 127 4099 (+) 0 f == sum ys)
    check (parFoldMap 3 7 0 (+) 0 f == 0)
    let zs = parMap 4 (\x -> Triple x (x + 1) (x + 2)) ys
    check (parMap 3 (\(Triple a b c) -> a + b + c) zs == map (\x -> 3 * x + 3) ys)
    check (parGenerate 4 100 (\i -> i < 50) == replicate 50 True ++ replicate 50 False)
    let ds = parGenerate 2 5 (\i -> fromIntegral i / 2.0 :: Double)
    check (ds == [0.0, 0.5, 1.0, 1.5, 2.0])
    let (a, b) = parPair (\_ -> primPackedAt ys 11) (\_ -> last ds > 1.0)
    check (a == f 11 && b)
    putStrLn "parallel OK"
