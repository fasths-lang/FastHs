module Main where
import Data.Sized
bad :: Vec 3 Int -> Fin 4 -> Int
bad v i = index v i

main :: IO ()
main = return ()
