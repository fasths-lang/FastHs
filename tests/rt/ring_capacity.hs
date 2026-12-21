module Main where
import qualified Data.Queue.Ring as Q

main :: IO ()
main = Q.withQueue 4096 0 (0 :: Int) (\q -> printInt (Q.capacity q))
