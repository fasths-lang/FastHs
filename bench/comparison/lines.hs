module Main where
import System.IO
import System.Environment
import Data.Char (ord)

count :: Handle -> Int -> IO Int
count h acc = do
  eof <- hIsEOF h
  if eof then return acc
  else do
    s <- hGetLine h
    let next = acc + length s + ord (last s)
    seq next (count h next)

main :: IO ()
main = do
  [path] <- getArgs
  withFile path ReadMode (\h -> count h 0) >>= print
