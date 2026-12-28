module Main where
import FastPrelude
import System.Environment (getArgs)
import System.IO.Error (tryIOError)

setup :: (Int, Int -> Int)
setup = (42, \x -> x + 1)

step :: Int -> Int -> IO (Either Str Int)
step i total =
  if i >= total then return (Right i)
  else do
    args <- getArgs
    if length args > 99 then return (Left "too many")
    else do
      putStrLn (showInt i)
      if rem i 7 == 0 then do
        putStrLn "seven"
        step (i + 1) total
      else step (i + 1) total

count :: Ref Int -> Int -> IO (Maybe Int)
count ref n = do
  x <- readRef ref
  if x == n then return (Just x)
  else do
    if x > n then ioError (userError "past end") else writeRef ref (x+1)
    count ref n

main :: IO ()
main = withRegion 65536 $ do
  let (a, f) = setup
  printInt (f a)
  args <- getArgs
  r <- step 0 (length args + 5)
  case r of
    Right n -> printInt n
    Left e -> putStrLn e
  ref <- newRef 0
  result <- count ref 100000
  printInt (case result of { Just i -> i; Nothing -> -1 })
  failed <- tryIOError (count ref 0)
  printInt (case failed of { Left _ -> 1; Right _ -> 0 })
