module Main where
import Data.Sized
import qualified Data.Vector as V
raw :: Int -> V.Vector a
raw n = V.fromList (primListAlloc n)

main :: IO ()
main = return ()
