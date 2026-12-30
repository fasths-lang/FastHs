module Main where
local :: Int -> Effect [State] Int
local n = withRegion 8 $ do
  x <- newRef n
  a <- readRef x
  writeRef x (a+5)
  readRef x
main :: Effect [Console,State] ()
main = do
  n <- readInt
  a <- local n
  printInt a
