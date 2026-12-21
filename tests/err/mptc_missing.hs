module MptcMissing where

class Convert a b where
  convert :: a -> b

instance Convert Int Str where
  convert = showInt

main :: IO ()
main = putStrLn (convert True)
