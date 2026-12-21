module AllocOutside where

main :: IO ()
main =
  let xs = [1, 2, 3]
  in printInt (length xs)
