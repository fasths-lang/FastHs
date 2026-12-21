-- The callback borrows a fresh, fully initialized packed buffer. The
-- constructor and writable list stay private. MirCheck rejects region
-- escape and the Ref for reset restricts elements to region-free values.
module Data.Vector.Mutable
  ( MVector, withVector, length, read, write, modify, swap, reset, freeze ) where

import FastPrelude hiding (length, read)
import qualified Data.Vector as V

data MVector a = MV Int [a] (Ref a)

-- The byte budget covers the buffer, the reset value and callback scratch.
withVector :: Int -> Int -> a -> (MVector a -> IO r) -> IO r
withVector bytes n initial action = withRegion bytes $ do
  seed <- newRef initial
  let xs = V.toList (V.replicate n initial)
  action (MV n xs seed)

length :: MVector a -> Int
length (MV n _ _) = n

read :: MVector a -> Int -> IO a
read (MV _ xs _) i = IO (\_ -> primPackedAt xs i)

write :: MVector a -> Int -> a -> IO ()
write (MV _ xs _) i x = IO (\_ -> let _ = primListPoke xs i x in ())

modify :: MVector a -> Int -> (a -> a) -> IO ()
modify v i f = do
  x <- read v i
  write v i (f x)

swap :: MVector a -> Int -> Int -> IO ()
swap v i j = do
  x <- read v i
  y <- read v j
  write v i y
  write v j x

reset :: MVector a -> IO ()
reset v@(MV n _ seed) = do
  x <- readRef seed
  let go i = if i == n then return () else write v i x >> go (i + 1)
  go 0

-- A snapshot never aliases later writes. It belongs to the callback region.
freeze :: MVector a -> IO (V.Vector a)
freeze (MV n xs _) = IO (\_ -> V.generate n (primPackedAt xs))
