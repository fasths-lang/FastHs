module Main where

import Data.Vector (Vector, generate, (!))
import Signals

matrix :: Int -> Double -> Vector Double
matrix n seed =
  let width = fromIntegral n :: Double
      scale = seed / width / width
      entry k =
        let i = fromIntegral (k `quot` n) :: Double
            j = fromIntegral (k `rem` n) :: Double
        in scale * (i - j) * (i + j)
  in generate (n * n) entry

-- Preserve the C/Rust reference algorithm, including the explicit
-- transpose, the full result matrix and the left-to-right FP64 sum.
calc :: Int -> Double
calc size =
  let n = size `quot` 2 * 2
      a = matrix n 1.0
      b = matrix n 2.0
      bt = generate (n * n) (\k -> b ! ((k `rem` n) * n + k `quot` n))
      dot x y k acc =
        if k == n then acc
        else dot x y (k + 1) (acc + (a ! (x + k)) * (bt ! (y + k)))
      out = generate (n * n) (\k -> dot (k `quot` n * n) (k `rem` n * n) 0 0.0)
  in out ! ((n `quot` 2) * n + n `quot` 2)

main :: IO ()
main = withRegion (160 * 1024 * 1024) $ do
  args <- getArgs
  let n = case args of
            [s] -> read (strToChars s) :: Int
            _ -> 100
  if abs (calc 101 + 18.67) > 0.1 || n < 2 || n > 2000 then panic "matrix self-test or size" else do
    start
    let answer = calc n
    stop
    putStrLn (showDouble answer)
