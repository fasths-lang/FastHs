module Main where

test :: IO ()
test = do
  let bad :: Effect e e -> Effect e e
      bad x = x
  return ()

main :: IO ()
main = return ()
