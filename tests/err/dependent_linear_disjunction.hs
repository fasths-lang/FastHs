module Main where
import Data.Sized
bad :: foreach (n :: Size) -> foreach (i :: Size) -> Fin n
bad n i = if ltSize i n || eqSize i n then fin n i else error "outside"

main :: IO ()
main = return ()
