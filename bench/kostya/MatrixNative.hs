module Main where

import qualified Data.Matrix as M
import Signals

matrix :: Int -> Double -> M.Matrix
matrix n seed =
  let width = fromIntegral n :: Double
      scale = seed / width / width
      entry row col =
        let i = fromIntegral row :: Double
            j = fromIntegral col :: Double
        in scale * (i - j) * (i + j)
  in M.generate n n entry

calc :: Int -> Double
calc size =
  let n = quot size 2 * 2
      out = M.multiplyNative (matrix n 1.0) (matrix n 2.0)
  in M.at out (quot n 2) (quot n 2)

main :: IO ()
main = withRegion (160 * 1024 * 1024) $ do
  args <- getArgs
  let n = case args of
            [s] -> read (strToChars s) :: Int
            _ -> 100
  if abs (calc 101 + 18.67) > 0.1 || n < 2 || n > 2000
    then panic "matrix self-test or size" else do
      start
      let answer = calc n
      stop
      putStrLn (showDouble answer)
