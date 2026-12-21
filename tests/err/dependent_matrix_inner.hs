module Main where
import Data.Matrix.Sized
bad :: Mat 2 3 -> Mat 4 1 -> Maybe (Mat 2 1)
bad a b = tryMul a b

main :: IO ()
main = return ()
