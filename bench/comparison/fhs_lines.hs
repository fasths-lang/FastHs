module Main where
import qualified System.IO as H

one :: H.Handle -> IO Int
one h = withRegion 1048576 $ do
  s <- H.hGetLine h
  return (length s + ord (last s))

count :: H.Handle -> Int -> IO Int
count h acc =
  let go total = do
        eof <- H.hIsEOF h
        if eof then return total
        else do
          n <- one h
          go (total+n)
  in go acc

main :: IO ()
main = withRegion 4194304 $ do
  args <- getArgs
  case args of
    [path] -> do
      h <- H.openFile (strToChars path) H.ReadMode
      n <- count h 0
      H.hClose h
      printInt n
    _ -> exitWith 2
