module Main where
import Data.Sized
bad :: foreach (n :: Size) -> foreach (i :: Size) -> Fin n
bad n i = if ltSize i n then fin n i else fin n i

main :: IO ()
main = return ()
