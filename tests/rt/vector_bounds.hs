module Main where
import qualified Data.Vector.Mutable as M

main :: IO ()
main = M.withVector 4096 2 (0 :: Int) $ \v -> M.write v 2 42
