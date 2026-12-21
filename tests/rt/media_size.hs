module Main where
import qualified Data.Media.Buffer as B

main :: IO ()
main = B.withBuffer 512 maxBound (\_ -> return ())
