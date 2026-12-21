module Main where
import Data.Sized
import qualified Foreign.Ptr as P

raw :: P.Ptr Int -> Int
raw p = P.ptrToAddr p

main :: IO ()
main = return ()
