module Main where
import Data.Sized
import qualified Data.Sized as S

type family Toggle (b :: Bool) :: Bool where
  Toggle True = False
  Toggle False = True

type family Even (n :: Nat) :: Bool where
  Even 0 = True
  Even (k + 1) = Toggle (Even k)

type family SumTo (n :: Nat) :: Nat where
  SumTo 0 = 0
  SumTo (k + 1) = k + 1 + SumTo k

type family Next (n :: Nat) :: Nat where
  Next n = n + 1

data Flag (b :: Bool) where
  Set :: Flag True
  Clear :: Flag False

flag :: Flag (Even 7) -> Int
flag Clear = 7

slot :: forall (n :: Nat) a. foreach (i :: Size) -> (Next i <= n) => Vec n a -> a
slot i v = let n = sizeOf v in index v (fin n i)

lastSum :: Vec (SumTo 5) Int -> Int
lastSum v = slot 14 v

main :: IO ()
main = withRegion 1048576 $ do
  printInt (flag Clear)
  printInt (lastSum (tabulate 15 finInt))
  printInt (sizeInt (sizeOf (S.replicate 0 1)))
