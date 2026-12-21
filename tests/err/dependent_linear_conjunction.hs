module Main where
import Data.Sized
bad :: foreach (n :: Size) -> foreach (i :: Size) -> Fin n
bad n i = if leSize n i && ltSize 0 n then error "outside" else fin n i

main :: IO ()
main = return ()
