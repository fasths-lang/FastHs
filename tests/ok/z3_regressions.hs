module Main where

import FastPrelude
import Data.Bits
import Data.Int (Int8, Int16, Int32, Int64)
import Data.Word (Word64)
import Data.Wide (Int128)
import qualified Data.DList as DL
import qualified Data.Traversable as Trav
import qualified Control.Applicative as App
import Foreign.Marshal.Utils (with, withMany)
import Foreign.Storable (peek)

main :: IO ()
main = withRegion 262144 $ do
  -- Bug #1: Integral.mod on minBound (-1) must return 0 without triggering quot overflow
  printInt (mod (minBound :: Int) (-1))
  putStrLn (show (mod (minBound :: Int8) (-1)))
  putStrLn (show (mod (minBound :: Int16) (-1)))
  putStrLn (show (mod (minBound :: Int32) (-1)))
  putStrLn (show (mod (minBound :: Int64) (-1)))
  putStrLn (show (mod (minBound :: Int128) (-1)))
  putStrLn (show (mod (-7 :: Int) 3, mod (7 :: Int) (-3), mod (-7 :: Int) (-3)))

  -- Bug #2: Bits.shift / Bits.rotate with minBound :: Int must not panic on negate minBound
  printInt (shift (5 :: Int) minBound)
  printInt (shift (-5 :: Int) minBound)
  putStrLn (show (shift (5 :: Word64) minBound))
  printInt (rotate (5 :: Int) minBound)
  putStrLn (show (rotate (0x123456789ABCDEF0 :: Word64) minBound == 0x123456789ABCDEF0))

  -- Bug #3: Foreign.Marshal.Utils.withMany compiles cleanly and preserves exact FIFO order
  xs <- withMany with [10 :: Int, 20, 30] (\ps -> mapM peek ps)
  putStrLn (show xs)

  -- Bug #4: Data.DList Monad (>>=) compiles cleanly in first-order FastHs
  putStrLn (show (DL.toList (DL.fromList [1 :: Int, 2, 3] >>= (\x -> DL.fromList [x, x * 10]))))

  -- Bug #5: Data.Traversable mapAccumL / mapAccumR compile cleanly via first-order liftA2
  putStrLn (show (Trav.mapAccumL (\s x -> (s + x, s * 10 + x)) (0 :: Int) [1, 2, 3]))
  putStrLn (show (Trav.mapAccumR (\s x -> (s + x, s * 10 + x)) (0 :: Int) [1, 2, 3]))

  -- Bug #6: Control.Applicative liftA / liftA3 compile cleanly on first-order Maybe
  putStrLn (show (App.liftA (+ 1) (Just (41 :: Int))))
  putStrLn (show (App.liftA3 (\a b c -> a * 100 + b * 10 + c) (Just (1 :: Int)) (Just 2) (Just 3)))
  putStrLn (show (App.liftA3 (\a b c -> a + b + c) (Just (1 :: Int)) Nothing (Just 3)))

  -- Integer uses base-10^9 limbs. The first negative shift must saturate
  -- without materializing a power with maxBound bits.
  print (shift (5 :: Integer) minBound, rotate (-5 :: Integer) minBound)
  print (shiftL (-1 :: Integer) minBound, shiftR (0 :: Integer) minBound, shiftR (5 :: Integer) maxBound)
  print (shiftR (999999999 :: Integer) 29, shiftR (999999999 :: Integer) 30)
  print (shiftR (-999999999 :: Integer) 29, shiftR (-999999999 :: Integer) 30)
  print (shiftR (1073741824 :: Integer) 30, shiftR (-1073741825 :: Integer) 30)
  print (shiftR (7 :: Integer) (-2), shiftL (-7 :: Integer) (-2))
  -- withMany must nest callbacks, keep FIFO results and unwind in LIFO order.
  let wrap x k = x : k (10 * x) ++ [negate x]
  print (withMany wrap [1 :: Int, 2, 3] id)
  print (withMany wrap [] (\ys -> (42 :: Int) : ys))
  print (DL.apply (DL.fromList [1 :: Int, 2, 3] >>= (\x -> if x == 2 then DL.empty else DL.singleton x)) [9])
  print (Trav.mapAccumR (\s x -> (s * 10 + x, s)) (0 :: Int) [1, 2, 3])
  print (App.liftA3 (\a b c -> a * 100 + b * 10 + c) [1 :: Int, 2] [3, 4] [5])
  -- The generic list mapM still uses the selected monad's bind.
  print (mapM (\n -> Just (n + 1)) [1,2,3 :: Int])
  print (mapM (\n -> if n == 2 then Nothing else Just n) [1,2,3 :: Int])
