module Main where
import Data.Sized
import qualified Data.Matrix.Sized as M
bad :: M.Mat m n -> Vec m Double -> Vec m Double
bad a x = M.mulVec a x

main :: IO ()
main = return ()
