module Main where
import Data.Sized
import qualified Data.Sized as S

data Format = Pixels | Samples

type family Stride (f :: Format) :: Nat where
  Stride Pixels = 4
  Stride Samples = 2

type family Flip (f :: Format) :: Format where
  Flip Pixels = Samples
  Flip Samples = Pixels

type family Pow2 (n :: Nat) :: Nat where
  Pow2 0 = 1
  Pow2 (n + 1) = 2 * Pow2 n

type family Bytes (f :: Format) (n :: Nat) :: Nat where
  Bytes f n = Stride f * n

-- This recurrence also reduces when the input length is still unknown.
type family Padded (n :: Nat) (base :: Nat) :: Nat where
  Padded 0 base = base
  Padded (k + 1) base = Padded k base + 4

data Block (f :: Format) (n :: Nat) where
  Image :: Vec (Bytes Pixels n) Int -> Block Pixels n
  Audio :: Vec (Bytes Samples n) Int -> Block Samples n

lastByte :: Vec (Bytes (Flip Samples) (Pow2 2)) Int -> Int
lastByte xs = index xs (fin 16 15)

payload :: Block Pixels (Pow2 2) -> Int
payload (Image bytes) = lastByte bytes

layout :: forall (n :: Nat). Vec (Padded n 8) Int -> Vec (4 * n + 8) Int
layout xs = xs

main :: IO ()
main = withRegion 65536 $ do
  printInt (payload (Image (tabulate 16 finInt)))
  printInt (sizeInt (sizeOf (layout (S.replicate 20 0))))
