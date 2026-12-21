module Main where
import Data.Media.Sized
bad :: PCM16 1 -> PCM16 2 -> Maybe (PCM16 1)
bad x y = mix x y

main :: IO ()
main = return ()
