module Main where

import qualified System.IO as H

-- The workload consumes each line as bytes, then uses its length and last
-- byte. Both versions use the public API and produce identical output on UTF-8.
one :: H.Handle -> Bool -> IO Int
one h viaString = withRegion 1048576 $ do
  s <- if viaString then fmap strFromChars (H.hGetLine h) else H.hGetLineStr h
  let n = strLen s
  return (if n == 0 then 1 else n + ord (strAt s (n - 1)))

loop :: H.Handle -> Bool -> Int -> IO Int
loop h viaString acc = do
  done <- H.hIsEOF h
  if done then return acc
  else do
    x <- one h viaString
    loop h viaString (acc + x)

main :: IO ()
main = withRegion (4 * 1024 * 1024) $ do
  args <- getArgs
  case args of
    [path, mode] -> do
      h <- H.openFile (strToChars path) H.ReadMode
      n <- loop h (strEq mode "string") 0
      H.hClose h
      printInt n
    _ -> exitWith 2
