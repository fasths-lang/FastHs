module Main where
import qualified Data.Str.Builder as B

piece :: Str
piece = "0123456789abcdef"

writeBatch :: Int -> Int -> IO ()
writeBatch mode n = withRegion (64 * 1024 * 1024) $ do
  let xs = replicate n piece
  if mode == 0 then putStr (foldl strAppend "" xs)
  else if mode == 1 then putStr (strConcat xs)
  else if mode == 2 then B.putBuilder (foldl (\b s -> B.append b (B.bytes s)) B.empty xs)
  else mapM_ putStr xs

loop :: Int -> Int -> Int -> IO ()
loop _ _ 0 = return ()
loop mode n k = do
  writeBatch mode n
  loop mode n (k - 1)

main :: IO ()
main = withRegion (80 * 1024 * 1024) $ do
  mode <- readInt
  n <- readInt
  k <- readInt
  loop mode n k
