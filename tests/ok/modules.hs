module ModulesTest where
import FastPrelude hiding (id)
import ModuleSupport.Reexport
import qualified ModuleSupport.Core as C (Color(Green))

id :: Int -> Int
id x = x + 100

main :: IO ()
main = withRegion 65536 $ do
  let s = mkSecret 42
      p = MkPair 7 8
      b = Box { unBox = 123 }
  printInt (reveal s)
  printInt (id 5)
  putStrLn (show (Red, C.Green, Blue))
  printInt (tagOf Red + tagOf C.Green + tagOf Blue)
  printInt (pFst p)
  printInt (unBox b)
  printInt (1 +*+ 2 +*+ 3)
  printInt extra
