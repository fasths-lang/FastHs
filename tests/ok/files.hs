module FilesTest where

main :: IO ()
main = withRegion (1024 * 1024) $ do
  tmp <- getEnv "TMPDIR"
  let dir = case tmp of
              Just d  -> d
              Nothing -> "/tmp"
      path = strAppend dir "/fasths_roundtrip.txt"
  fd <- openOut path
  hPutStr fd "line1:"
  hPutInt fd 42
  hPutStrLn fd ""
  hPutStrLn fd "line2:ok"
  hClose fd
  ex <- fileExists path
  putStrLn (if ex then "exists" else "missing")
  content <- readFile path
  putStr content
  ex2 <- fileExists "/nonexistent_fasths_xyz_999"
  putStrLn (if ex2 then "bad" else "no-such-file")
