module Main where
newtype Bad = Bad Bad
foreign import ccall "abi_recursive" readBad :: IO Bad
main :: IO ()
main = do
  b <- readBad
  case b of { Bad _ -> printInt 0 }
