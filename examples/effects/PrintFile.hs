module Main where

withLogging :: Effect e a -> Effect [Console, e] a
withLogging action = do
  putStrLn "Reading file"
  action

printFile :: FilePath -> Effect [FileSystem, Console] ()
printFile path = do
  contents <- readFile path
  putStrLn (contents :: Str)

main :: Effect [Environment, FileSystem, Console] ()
main = withRegion 1048576 $ do
  args <- getArgs
  case args of
    [path] -> withLogging (printFile (strToChars path))
    _ -> putStrLn "Usage: print-file FILE"
