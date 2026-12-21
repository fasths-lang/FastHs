module Main where
import Data.Sized
raw :: Int -> Ref a
raw x = primAddrToRef x

main :: IO ()
main = return ()
