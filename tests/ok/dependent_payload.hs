module Main where
import Data.Sized

data Cell (v :: Maybe Nat) where
  Empty :: Cell Nothing
  Full :: Vec n Int -> Cell (Just n)

data Choice a = None | LeftN a | RightN a

newtype Label (c :: Choice Nat) = Label Int

type family Wrap (x :: Nat) :: Maybe Nat where
  Wrap x = Just (x + 1)

type family Default (m :: Maybe Nat) (fallback :: Nat) :: Nat where
  Default Nothing k = k
  Default (Just v) k = v

type family Count (flag :: Bool) (n :: Nat) :: Nat where
  Count b 0 = 0
  Count True (k + 1) = 2 + Count False k
  Count False (k + 1) = 1 + Count True k

type family Pick (v :: Choice Nat) (f :: Bool) :: Nat where
  Pick None f = 0
  Pick (LeftN x) True = x
  Pick (LeftN x) False = 0
  Pick (RightN x) f = x + 1

get :: Cell (Just n) -> Vec n Int
get (Full v) = v

read3 :: Cell (Just 3) -> Int
read3 c = index (get c) (fin 3 2)

source :: Cell (Wrap 2)
source = Full (tabulate 3 finInt)

use :: Label (RightN n) -> Int
use (Label i) = i

right :: Label (RightN 2)
right = Label 17

fromDefault :: Vec (Default (Just n) 5) Int -> Vec n Int
fromDefault x = x

check :: Vec (Count True 3) Int -> Vec (Pick (RightN 4) False) Int
check x = x

main :: IO ()
main = withRegion 65536 $ do
  printInt (read3 source)
  printInt (use right)
  printInt (sizeInt (sizeOf (fromDefault (check (tabulate 5 finInt)))))
