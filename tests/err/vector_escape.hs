module Main where
import qualified Data.Vector.Mutable as M

main :: IO ()
main = withRegion 1024 $ do
  v <- M.withVector 256 4 (0 :: Int) return
  x <- M.read v 0
  printInt x
