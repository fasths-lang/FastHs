module Main where
import Control.Concurrent

check :: Bool -> IO ()
check True = return ()
check False = panic "SIMD or fusion mismatch"

-- Shift masking and vector tails for every width, both list directions
-- and unaligned views. The reference fold is serial.
each :: Int -> IO ()
each 0 = return ()
each k = do
  ok <- withRegion (2 * 1024 * 1024) $ do
    let n = if k < 35 then k else (213 * k) `rem` 4027
        w = 1 + k `rem` 8
        xs = primListSlice (parGenerate w (n+4) (\i -> i-k)) 1 n
        ys = if k `rem` 2 == 1 then reverse xs else xs
        f x = xorI (x * x + k) (shrI x (k + 61))
        poly x = x * x * k + (3-x) * 17
        zs = parMap w f ys
        total = sum (parMap w f ys)
        spanSum = sum (parMap w poly [1-k..n-k])
        cubed = sum (parGenerate w n (\x -> x*x*x + k))
        quart x = x*x*x*x + 13*x - k
        fourth = sum (parMap w quart [1-k..n-k])
        fifth = sum (parGenerate w n (\x -> x*x*x*x*x))
    return (zs == map f ys && total == sum (map f ys) &&
            spanSum == sum (map poly [1-k..n-k]) &&
            fourth == sum (map quart [1-k..n-k]) &&
            fifth == sum (map (\x -> x*x*x*x*x) [0..n-1]) &&
            cubed == sum (map (\x -> x*x*x+k) [0..n-1]))
  check ok
  each (k-1)

data Large = Large Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int

main :: IO ()
main = do
  each 84
  -- Neither the input progression nor the map result fits in this region.
  tiny <- withRegion 64 (return (sum (parMap 4 (\x -> x*x + 3) [1..10000])))
  check (tiny == 333383365000)
  withRegion (4 * 1024 * 1024) $ do
    check (sum (parMap 3 (\x -> x*x) [7..3]) == 0)
    check (sum (parGenerate 4 (-1) (\_ -> panic "empty" :: Int)) == 0)
    check (sum (parMap 1 (\x -> x*x) [maxBound-6..maxBound :: Int]) ==
           sum (map (\x -> x*x) [maxBound-6..maxBound :: Int]))
    check (sum (parMap 2 (\x -> x*x) [minBound..minBound+8 :: Int]) ==
           sum (map (\x -> x*x) [minBound..minBound+8 :: Int]))
    let linked = 3 : 5 : [9..177]
    check (parMap 3 (\x -> x * 5) linked == map (\x -> x * 5) linked)
    let floats = reverse (parGenerate 1 257 (\i -> fromIntegral i :: Float))
        doubles = parGenerate 1 257 (\i -> fromIntegral i :: Double)
    check (parMap 2 (\x -> (x + 1.5)*x) floats == map (\x -> (x + 1.5)*x) floats)
    check (parMap 2 (\x -> x*x - 3.25) doubles == map (\x -> x*x - 3.25) doubles)
    let cancellation = [1.0e20, 1.0, -1.0e20, 2.0] :: [Double]
    check (sum (parMap 3 (\x -> x) cancellation) == 2.0)
    let big = parGenerate 3 140 (\i -> Large i i i i i i i i i i i i i i i i i)
    check (sum (parMap 4 (\(Large a _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ b) -> a+b) big) == 19460)
    let shared = parMap 2 (\x -> x+1) [0..144]
    check (last shared == 145 && sum shared == 10585)
    putStrLn "parallel SIMD OK"
