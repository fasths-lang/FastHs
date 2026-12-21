module Main where
import Control.Concurrent

kernel :: Int -> Int -> Int
kernel n k =
  let go 0 v = v
      go r v =
        let f i =
#ifdef CONTROL
              let x = xorI i 0
#else
              let x = i
#endif
              in x*x*x*x + r*x*x*x - 3*x + 1
        in go (r-1) (v + sum (parGenerate 4 n f))
  in go k 0

main :: IO ()
main = withRegion 1048576 $ do
  n <- readInt
  k <- readInt
  printInt (kernel n k)
