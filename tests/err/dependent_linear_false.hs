module Main where
import Data.Sized
bad :: foreach (n :: Size) -> foreach (i :: Size) -> Fin n
bad n i = if leSize i n then fin n i else error "out"

main :: IO ()
main = return ()
