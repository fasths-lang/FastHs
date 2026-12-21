module StrBounds where

main :: IO ()
main = do
  let s = "abc"
  printInt (ord (strAt s 5))
