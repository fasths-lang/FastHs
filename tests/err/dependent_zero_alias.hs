module Main where
import Data.Sized
fake :: () -> a
fake x = primZeroVal x
bad :: Fin 0
bad = fake ()

main :: IO ()
main = return ()
