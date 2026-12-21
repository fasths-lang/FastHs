module Main where
import Data.Sized hiding (ltSize)
ltSize :: Size -> Size -> Bool
ltSize x y = True
bad :: foreach (n :: Size) -> foreach (i :: Size) -> Fin n
bad n i = if ltSize i n then fin n i else error "out"

main :: IO ()
main = return ()
