module Main where
import Data.Sized hiding (sizeOf)
sizeOf :: Vec n a -> Size
sizeOf xs = 1
bad :: Vec n a -> (some (k :: Size) | Vec k a)
bad v = Pack (sizeOf v) v

main :: IO ()
main = return ()
