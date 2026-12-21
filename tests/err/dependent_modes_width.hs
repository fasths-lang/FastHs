module Main where
import qualified Data.Matrix.Sized as M
bad :: M.Mat 2 3 -> M.Mat 2 1 -> Maybe (M.Mat 2 1)
bad a b = M.tryMulFast a b

main :: IO ()
main = return ()
