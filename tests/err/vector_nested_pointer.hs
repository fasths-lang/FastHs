module Main where
import qualified Data.Vector.Mutable as M

main :: IO ()
main = M.withVector 1024 4 ("a" :: Str) $ \v ->
  withRegion 256 (M.write v 0 (showInt 7))
