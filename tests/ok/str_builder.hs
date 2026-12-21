module Main where
import qualified Data.Str.Builder as B

main :: IO ()
main = withRegion (16 * 1024 * 1024) $ do
  let stem = B.bytes "λ" <> B.char '中' <> B.decimal (-7)
      left = stem <> B.bytes "left"
      right = B.empty <> stem <> B.bytes "right"
      many = foldl (\a i -> B.append a (B.bytes "abcd")) B.empty [1..20000]
      rev = foldl (\a i -> B.append (B.bytes "abcd") a) B.empty [1..20000]
  B.putBuilder (left <> B.char '\n' <> right <> B.char '\n')
  printInt (B.byteLength stem)
  printInt (if strEq (B.build many) (B.build rev) then B.byteLength many else -1)
  printInt (strLen (B.build B.empty))
  let p = B.bytes
      shared = (p "a" <> p "BC") <> (p "def" <> B.char '!')
      prefix = p ">" <> (shared <> B.empty)
      suffix = (B.empty <> shared) <> p "<end>"
      mixed = (prefix <> B.char '|') <> (p "x" <> suffix)
  putStrLn (B.build mixed)
  putStrLn (B.build (suffix <> prefix))
