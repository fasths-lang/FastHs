module Main where
step :: Int -> Effect [Console] Int
step n = do
  printInt n
  if n == 3 then ioError (userError "stop") else return n

runMap :: (a -> Effect e b) -> [a] -> Effect e [b]
runMap f xs = mapM f xs

main :: Effect [Console] ()
main = withRegion 67108864 $ do
  xs <- runMap (\x -> return (x + 1)) [1..50000 :: Int]
  printInt (head xs)
  printInt (last xs)
  printInt (length xs)
  ys <- runMap step []
  printInt (length ys)
  result <- tryIOError (runMap step [1,2,3,4])
  case result of
    Left _ -> printInt 42
    Right _ -> printInt 0
