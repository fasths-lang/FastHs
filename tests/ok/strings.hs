module StringsTest where

b2i :: Bool -> Int
b2i True  = 1
b2i False = 0

ord2i :: Ordering -> Int
ord2i LT = -1
ord2i EQ = 0
ord2i GT = 1

main :: IO ()
main = withRegion (1024 * 1024) $ do
  let s1 = "hello"
      s2 = " world"
      s3 = strAppend s1 s2
  putStrLn s3
  printInt (strLen s3)
  printInt (ord (strAt s3 0))
  printInt (ord (strAt s3 6))
  putStrLn (strSlice s3 6 5)
  printInt (b2i (strEq s1 "hello"))
  printInt (b2i (strEq s1 "world"))
  printInt (ord2i (strCmp "abc" "abd"))
  printInt (ord2i (strCmp "abc" "abc"))
  printInt (ord2i (strCmp "abd" "abc"))
  putStrLn (strConcat ["a", "-", "bb", "-", "ccc"])
  putStrLn (showInt (-123456))
  putStrLn (showInt 0)
  let cs = strToChars "Az09"
  printInt (length cs)
  putStrLn (strFromChars (reverse cs))
  printInt (b2i (strNull ""))
  printInt (b2i (strNull "x"))
  putStr "esc:\t\"ok\"\\\n"
