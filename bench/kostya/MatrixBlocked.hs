module Main where

import Data.Vector (Vector, generate, (!))
import Signals

matrix :: Int -> Double -> Vector Double
matrix n seed =
  let width = fromIntegral n :: Double
      scale = seed / width / width
      entry k =
        let i = fromIntegral (quot k n) :: Double
            j = fromIntegral (rem k n) :: Double
        in scale * (i - j) * (i + j)
  in generate (n * n) entry

-- Pack B into four-column panels. Eight independent sums allow instruction
-- overlap without changing the order of the n terms in any dot product.
-- The output is fully materialized, with at most two padded columns.
productMatrix :: Int -> Vector Double -> Vector Double -> [Double]
productMatrix n a b =
  let width = quot (n+3) 4 * 4
      pack i =
        let col = quot i (4*n)*4 + rem i 4
            row = rem (quot i 4) n
        in if col < n then b ! (row*n+col) else 0.0
      panel = generate (n*width) pack
      write4 buf i u v w z =
        primListPoke (primListPoke (primListPoke (primListPoke buf i u) (i+1) v) (i+2) w) (i+3) z
      tile ax bx pos buf =
        let dot k t u v w x y z r s =
              if k == n then
                write4 (write4 buf pos u v w x) (pos+width) y z r s
              else
                let m = a ! (ax+k)
                    q = a ! (ax+n+k)
                    b0 = panel ! t
                    b1 = panel ! (t+1)
                    b2 = panel ! (t+2)
                    b3 = panel ! (t+3)
                in dot (k+1) (t+4) (u+m*b0) (v+m*b1) (w+m*b2) (x+m*b3)
                                    (y+q*b0) (z+q*b1) (r+q*b2) (s+q*b3)
        in dot 0 bx 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0
      rows i j buf =
        if i == n then buf
        else if j == width then rows (i+2) 0 buf
        else rows i (j+4) (tile (i*n) (j*n) (i*width+j) buf)
  in rows 0 0 (primListAlloc (width*n))

calc :: Int -> Double
calc size =
  let n = quot size 2 * 2
      width = quot (n+3) 4 * 4
      out = productMatrix n (matrix n 1.0) (matrix n 2.0)
  in primPackedAt out (quot n 2 * width + quot n 2)

-- Check every element against ordinary FP64 multiplication. Exercise the
-- last partial panel as well as full panels, before opening the timer.
check :: Int -> Bool
check n =
  let a = matrix n 1.0
      b = matrix n 2.0
      out = productMatrix n a b
      width = quot (n+3) 4 * 4
      dot i j k acc = if k == n then acc
                      else dot i j (k+1) (acc + (a ! (i*n+k)) * (b ! (k*n+j)))
      go i j =
        if i == n then True
        else if j == n then go (i+1) 0
        else f64ToBits (primPackedAt out (i*width+j)) == f64ToBits (dot i j 0 0.0) && go i (j+1)
  in go 0 0

main :: IO ()
main = withRegion (160 * 1024 * 1024) $ do
  args <- getArgs
  let n = case args of
            [s] -> read (strToChars s) :: Int
            _ -> 100
  if not (check 2 && check 8 && check 14) || abs (calc 101 + 18.67) > 0.1 || n < 2 || n > 2000
    then panic "matrix self-test or size" else do
      start
      let answer = calc n
      stop
      putStrLn (showDouble answer)
