module Main where
import System.FileView
import Data.ByteScan

linesIn :: Str -> Int -> Int
linesIn s _ =
  let n = strLen s
      go i acc =
        if i == n then acc
        else if n-i >= 32 then go (i+32) (acc + population (mask32 s i 10 255))
        else go (i+1) (if strAt s i == '\n' then acc+1 else acc)
  in go 0 0

file :: Int -> Int -> Str -> IO Int
file mode width path =
  if mode == 0 then do
    copy <- readFile path
    return (linesIn copy 0)
  else do
    view <- readFileView path
    case view of
      Nothing -> panic "file"
      Just s ->
        if mode == 1 then return (linesIn s 0)
        else if mode == 2 then foldWindows width (\acc t i -> acc + linesIn t i) 0 s
        else if mode == 3 then parWindowBatches 4 width 1024 linesIn s
        else parWindowBatches 1 width 1024 linesIn s

main :: IO ()
main = withRegion (256*1024*1024) $ do
  mode <- readInt
  width <- readInt
  paths <- getArgs
  let check Nothing = panic "missing"
      check (Just s) = s
      consume acc _ views =
        let batch = map check views
        in return (acc + parWindowSum 4 linesIn batch)
  result <- if mode == 5 then do
              copies <- mapM readFile paths
              return (sum (map (\t -> linesIn t 0) copies))
            else if mode == 6 then foldFileBatches (4*1024*1024) 16 consume 0 paths
            else file mode width (head paths)
  printInt result
