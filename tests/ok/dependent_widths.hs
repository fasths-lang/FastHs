module Main where
import Data.Sized
import qualified Data.Vector as V

main :: IO ()
main = withRegion 65536 $ do
  i <- readInt
  case mkFin 3 i of
    Nothing -> printInt 9
    Just ix -> do
      let flags = tabulate 3 (\j -> finInt j == 1)
          values = tabulate 3 (\j -> if finInt j == 1 then 0.5 else 1.5)
      printInt (if index flags ix then 1 else 0)
      printInt (if index values ix == 0.5 then 2 else 0)
      printInt (if (forget flags V.! i) then 3 else 0)
      printInt (if (forget values V.! i) == 0.5 then 4 else 0)
