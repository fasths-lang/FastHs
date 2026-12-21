module Main where
import Data.Sized
bad :: (some (m :: Size) | Vec m Int) -> Int
bad p = let x = case p of { Pack k ys -> ys }
        in dot x x

main :: IO ()
main = return ()
