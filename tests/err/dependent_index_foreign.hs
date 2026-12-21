module Main where
import Data.Sized
foreign import ccall "supply" bad :: Int -> IO (Fin 0)

main :: IO ()
main = return ()
