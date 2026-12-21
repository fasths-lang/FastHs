-- FLAGS: --max-frame=8192
module Main where

import System.FileView (parWindowSum)

main :: IO ()
main = withRegion 65536 $
  printInt (parWindowSum 2 (\s i -> strLen s + i) ["test"])
