module Main where
import Data.Sized
import Numeric.Sparse.Sized
bad :: Vec 2 Int -> Vec z Int -> Vec z Double -> Maybe (CSR 2 2 z)
bad o c v = fromCSR 2 2 o c v

main :: IO ()
main = return ()
