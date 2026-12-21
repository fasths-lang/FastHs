module Main where
import Data.Sized
import qualified Data.Matrix.Sized as M
import qualified Data.Matrix as Raw
import qualified Data.Vector as V

weighted :: Vec n Int -> Vec n Int -> Int
weighted a b = ifoldl (\acc i x -> acc + x * index b i) 0 a

window :: Vec 5 Int -> Vec 3 Int
window v = slice 1 3 v

main :: IO ()
main = withRegion 1048576 $ do
  offset <- readInt
  len <- readInt
  i <- readInt
  j <- readInt
  let raw = V.fromList (reverse [1,2,3,4,5])
  case fromVector 5 raw of
    Nothing -> printInt (-1)
    Just a -> do
      let x = window a
          y = tabulate 3 (\i -> finInt i + 1)
          none = slice 5 0 a
      printInt (weighted x y)
      printInt (weighted none none)
      printInt (first x)
      printInt (sizeInt (sizeOf none))
      case (toSize offset, toSize len) of
        (Just off, Just k) -> case trySlice off k a of
          Nothing -> printInt (-2)
          Just xs -> printInt (ifoldl (\s ix v -> s + v + finInt ix) 0 xs)
        _ -> printInt (-3)
      printInt (V.length (V.slice offset len raw))
  case M.generate 2 3 (\i j -> if i == 1 && j == 2 then 23.0 else 9.0) of
    Nothing -> printInt (-1)
    Just a -> do
      case (mkFin 2 i, mkFin 3 j) of
        (Just row, Just column) -> printInt (if M.at a row column == 23.0 then 23 else 9)
        _ -> printInt (-4)
      printInt (if Raw.at (M.forget a) i j == 23.0 then 23 else 9)
