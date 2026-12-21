module Main where
import qualified Data.Media.Buffer as B

main :: IO ()
main = B.withBuffer 512 8 (\b -> putStr (B.view (B.Current b)))
