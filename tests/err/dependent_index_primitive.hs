module Main where
import Data.Sized
bad :: Int -> Fin 0
bad = _primitive "fast.intIdentity"

main :: IO ()
main = return ()
