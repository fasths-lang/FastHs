module Main where
import Data.Sized
import qualified Data.Sized as S
import qualified Data.Vector as V

takeWindow :: forall (n :: Nat) a. foreach (off :: Size) -> foreach (len :: Size) ->
              (2 * off + 2 * len <= 2 * n + 1, 0 < len) => Vec n a -> a
takeWindow i k xs = first (slice i k xs)

transfer :: (m >= 2 * k, k >= 1, n >= m) => Vec n Int -> Vec m Int -> Vec k Int -> Int
transfer x y z = first x + first y + first z

same :: (2 * m == 2 * n) => Vec m Int -> Vec n Int
same xs = xs

half :: Vec (2 * n) Int -> Int
half xs = V.length (forget xs)

lookupAt :: foreach (n :: Size) -> foreach (i :: Size) -> Vec n Int -> Int
lookupAt n i xs = if leSize n i then -1 else index xs (fin n i)

guarded :: foreach (n :: Size) -> Vec n Int -> Int
guarded n xs = if ltSize 0 n then first xs else -1

window :: forall (n :: Nat) a. foreach (i :: Size) -> foreach (k :: Size) ->
          (k <= n - i) => Vec n a -> Vec k a
window i k xs = slice i k xs

both :: foreach (n :: Size) -> foreach (i :: Size) -> Vec n Int -> Int
both n i xs =
  if ltSize i n && not (eqSize n 0) then index xs (fin n i) else -1

outside :: foreach (n :: Size) -> foreach (i :: Size) -> Vec n Int -> Int
outside n i xs =
  if leSize n i || eqSize n 0 then -1 else index xs (fin n i)

probe :: Vec 4 Int -> Int
probe xs = index xs (fin 4 2)

plusTwo :: Int -> Effect [] Int
plusTwo x = return (x+2)

main :: IO ()
main = withRegion 1048576 $ do
  let xs = tabulate 4 (\i -> finInt i + 3)
      ys = slice 1 2 xs
      zs = slice 0 1 xs
  printInt (takeWindow 1 2 xs)
  printInt (transfer xs ys zs)
  printInt (half xs)
  printInt (lookupAt 4 3 xs)
  printInt (lookupAt 4 4 xs)
  printInt (guarded 0 (S.replicate 0 1))
  printInt (guarded 4 xs)
  printInt (probe (S.map (+1) xs))
  printInt (first (S.zipWith (+) xs xs))
  printInt (dot xs (same xs))
  case finFor ys 1 of
    Nothing -> printInt (-1)
    Just ix -> printInt (index ys ix)
  case trySlice 4 0 xs of
    Just v -> printInt (V.length (forget v))
    Nothing -> printInt (-1)
  case trySlice 9223372036854775807 1 xs of
    Nothing -> printInt 7
    Just _ -> printInt (-1)
  case withSize (V.fromList (reverse [1,2,3,4])) of
    Pack n rev -> printInt (lookupAt n 2 rev)
  vs <- S.mapM plusTwo xs
  printInt (probe vs)
  printInt (first (window 2 2 xs))
  printInt (both 4 1 xs)
  printInt (both 4 4 xs)
  printInt (outside 4 3 xs)
  printInt (outside 4 4 xs)
  printInt (sizeInt (sizeOf xs))
  let rev = V.fromList (reverse (V.toList (forget xs)))
  case fromVector 4 rev of
    Nothing -> printInt (-1)
    Just back -> printInt (dot xs back)
  printInt (rev V.! 0)
  printInt (rev V.! 3)
