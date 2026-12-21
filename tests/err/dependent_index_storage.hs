module Main where
import Data.Sized
bad :: Fin 0
bad = head (primListAlloc 1)

main :: IO ()
main = return ()
