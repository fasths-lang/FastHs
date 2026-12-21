module Main where
import Data.Sized
choose :: Bool -> Vec n Int -> Vec m Int -> Int
choose p x y =
  if (if p then ltSize 0 (sizeOf x) else ltSize 0 (sizeOf y)) then first (append x y) else 0
eitherSide :: Vec n Int -> Vec m Int -> Int
eitherSide x y = if ltSize 0 (sizeOf x) || ltSize 0 (sizeOf y) then first (append x y) else 0
neither :: Vec n Int -> Vec m Int -> Int
neither x y = if eqSize (sizeOf x) 0 && eqSize (sizeOf y) 0 then 0 else first (append x y)
different :: Vec n Int -> Vec m Int -> Int
different x y = if eqSize (sizeOf x) (sizeOf y) then 0 else first (append x y)

main :: IO ()
main = withRegion 65536 $ do
  let x = tabulate 2 (\i -> 7)
      y = tabulate 0 (\i -> 1)
  printInt (choose True x y + choose False x y)
  printInt (eitherSide y x + neither x y + different y x)
  printInt (eitherSide y y + neither y y + different x x)
