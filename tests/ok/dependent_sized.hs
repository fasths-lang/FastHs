module Main where
import Data.Sized
import qualified Data.Sized as S
import qualified Data.Vector as V

rep :: foreach (n :: Size) -> a -> Vec n a
rep n x = tabulate n (\_ -> x)

pair :: (foreach (k :: Size) -> Vec k Int) ->
        foreach (n :: Size) -> (Vec n Int, Vec 3 Int)
pair f n = (f n, f 3)

build :: foreach (n :: Size) -> Vec n Int
build n = rep n 2

three :: Vec 3 Int
three = build 3

produce :: Size -> (some (n :: Size) | Vec n Int)
produce n = Pack n (build n)

compareVec :: (some (n :: Size) | Vec n Int) ->
              (some (m :: Size) | Vec m Int) -> Int
compareVec a b =
  case (a,b) of
    (Pack n xs, Pack m ys) ->
      if eqSize n m then dot xs ys else -1

guarded :: (some (a :: Size) | Vec a Int) -> (some (b :: Size) | Vec b Int) -> Int
guarded (Pack n xs) (Pack m ys)
  | eqSize n m = dot xs ys
  | otherwise = -1

test :: Size -> IO ()
test n = do
  let (xs,ys) = pair build n
  printInt (sizeInt n)
  printInt (dot (id ys) three)
  printInt (compareVec (produce n) (withSize (forget xs)))
  printInt (compareVec (produce n) (withSize (forget ys)))
  case mkFin n 1 of
    Just i -> printInt (index xs i + finInt i)
    Nothing -> printInt (-1)
  case mkFin n (sizeInt n) of
    Just _ -> printInt 0
    Nothing -> printInt 1
  printInt (V.length (forget xs))

main :: IO ()
main = withRegion 1048576 $ do
  i <- readInt
  case toSize i of
    Just n -> test n
    Nothing -> printInt (-1)
  test 0
  test 3
  printInt (guarded (produce 2) (produce 2))
  printInt (guarded (produce 2) (produce 1))
  printInt (dot (S.replicate 3 1) three)
  case toSize (-1) of
    Nothing -> printInt 7
    Just _ -> printInt 8
