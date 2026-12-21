module Main where
import Data.Sized
apply :: (Vec 3 Int -> Vec 3 Int) -> Vec 3 Int -> Vec 3 Int
apply f x = f x
bad :: Vec 3 Int -> Vec 3 Int
bad = apply (\_ -> tabulate 4 finInt)

main :: IO ()
main = return ()
