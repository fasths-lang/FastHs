module Main where
import qualified Data.Integer.Fast as F
main :: IO ()
main = withRegion 4096 $ print (F.divide 1234567890123 0)
