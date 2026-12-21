module CharsTest where

b2i :: Bool -> Int
b2i True  = 1
b2i False = 0

classify :: Char -> Int
classify 'a'  = 1
classify 'Z'  = 2
classify '\n' = 3
classify '0'  = 4
classify _    = 0

main :: IO ()
main = do
  printInt (classify 'a')
  printInt (classify 'Z')
  printInt (classify '\n')
  printInt (classify '0')
  printInt (classify '?')
  printInt (ord 'A')
  printInt (ord (chr 97))
  printInt (b2i (isDigit '5'))
  printInt (b2i (isDigit 'x'))
  printInt (b2i (isUpper 'M'))
  printInt (b2i (isLower 'm'))
  printInt (b2i (isAlpha 'K'))
  printInt (b2i (isAlphaNum '9'))
  printInt (b2i (isSpace '\t'))
  printInt (b2i (isSpace 'a'))
