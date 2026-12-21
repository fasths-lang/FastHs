module Main where
import Data.Sized
import qualified Data.Matrix.Sized as M
columns :: M.Mat m n -> Size
columns a = 1
bad :: M.Mat m n -> Vec n Int
bad a = tabulate (columns a) finInt

main :: IO ()
main = return ()
