module Main where
import Data.Sized
import Numeric.Sparse.Sized
bad :: Vec 3 Int -> Vec 1 Int -> Vec 2 Double -> Maybe (CSR 2 2 1)
bad o c v = fromCSR 2 2 o c v

main :: IO ()
main = return ()
