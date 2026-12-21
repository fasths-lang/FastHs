-- The size and vector representations are private. Data.Sized is the
-- installed boundary for checked conversion, packed storage and Size tests.
module Data.Sized
  ( Size, toSize, sizeInt, eqSize, Package(Pack), Vec, Fin,
    ltSize, leSize, fitsSlice, tabulate, replicate, withSize, sizeOf, fromVector, forget,
    mkFin, finFor, fin, finInt, index, first, slice, trySlice,
    append, map, zipWith, mapM, ifoldl, sumInt, minimumInt, maximumInt, xorInt, orInt, andInt, dot ) where

import FastPrelude hiding (replicate, map, zipWith, mapM)
import qualified FastPrelude as P
import qualified Data.Vector as V

newtype Size = Count Int
newtype Vec (n :: Nat) a = Sized (V.Vector a)
newtype Fin (n :: Nat) = Position Int
data Package w a = Pack w a

toSize :: Int -> Maybe Size
toSize n = if n < 0 then Nothing else Just (Count n)

sizeInt :: Size -> Int
sizeInt (Count n) = n

eqSize :: Size -> Size -> Bool
eqSize (Count n) (Count m) = n == m

ltSize :: Size -> Size -> Bool
ltSize (Count n) (Count m) = n < m

leSize :: Size -> Size -> Bool
leSize (Count n) (Count m) = n <= m

-- This is also the dynamic guard recognized by the type checker.
fitsSlice :: Size -> Size -> Size -> Bool
fitsSlice (Count off) (Count len) (Count n) = off <= n && len <= n - off

-- Integer's constructor is public. Comparison assumes normalized base-10^9
-- limbs, so comparing first and narrowing afterwards does not validate an
-- arbitrary Integer. Check the digit and the next multiply-add together.
-- A negative result is sticky and can never become a Count.
pushLimb :: Int -> Int -> Int
pushLimb acc d =
  if acc < 0 || d < 0 || d >= limbBase ||
     acc > quot maxBound limbBase ||
     (acc == quot maxBound limbBase && d > rem maxBound limbBase)
  then -1
  else acc * limbBase + d

-- Every nonnegative Int has at most three limbs, least significant first.
checked :: Integer -> Size
checked (Integer neg digits) =
  let n = case digits of
            [] -> 0
            [a] -> pushLimb 0 a
            [a,b] -> pushLimb (pushLimb 0 b) a
            [a,b,c] -> pushLimb (pushLimb (pushLimb 0 c) b) a
            _ -> -1
  in if neg || n < 0 then error "Size out of range" else Count n

instance Num Size where
  fromInteger n = checked n
  Count x + Count y = checked (fromInt x + fromInt y)
  Count x - Count y = checked (fromInt x - fromInt y)
  Count x * Count y = checked (fromInt x * fromInt y)
  negate (Count x) = checked (negate (fromInt x))
  abs x = x
  signum (Count x) = checked (fromInt (signum x))

tabulate :: foreach (n :: Size) -> (Fin n -> a) -> Vec n a
tabulate (Count n) f = Sized (V.generate n (\i -> f (Position i)))

replicate :: foreach (n :: Size) -> a -> Vec n a
replicate n x = tabulate n (\_ -> x)

withSize :: V.Vector a -> (some (n :: Size) | Vec n a)
withSize v = Pack (Count (V.length v)) (Sized v)

sizeOf :: Vec n a -> Size
sizeOf (Sized xs) = Count (V.length xs)

fromVector :: foreach (n :: Size) -> V.Vector a -> Maybe (Vec n a)
fromVector n xs =
  case withSize xs of
    Pack k ys -> if eqSize n k then Just ys else Nothing

forget :: Vec n a -> V.Vector a
forget (Sized v) = v

mkFin :: foreach (n :: Size) -> Int -> Maybe (Fin n)
mkFin (Count n) i =
  if i >= 0 && i < n then Just (Position i) else Nothing

finFor :: Vec n a -> Int -> Maybe (Fin n)
finFor (Sized v) i =
  if i >= 0 && i < V.length v then Just (Position i) else Nothing

fin :: foreach (n :: Size) -> foreach (i :: Size) -> (i < n) => Fin n
fin (Count _) (Count i) = Position i

finInt :: Fin n -> Int
finInt (Position i) = i

index :: Vec n a -> Fin n -> a
index (Sized v) (Position i) = v V.! i

first :: (0 < n) => Vec n a -> a
first xs = index xs (start xs)

start :: (0 < n) => Vec n a -> Fin n
start _ = Position 0

slice :: forall (n :: Nat) a. foreach (off :: Size) -> foreach (len :: Size) ->
         (off + len <= n) => Vec n a -> Vec len a
slice (Count off) (Count len) (Sized v) = Sized (V.slice off len v)

trySlice :: foreach (off :: Size) -> foreach (len :: Size) -> Vec n a -> Maybe (Vec len a)
trySlice off len xs =
  case withSize (forget xs) of
    Pack n ys -> if fitsSlice off len n then Just (slice off len ys) else Nothing

-- The checked Size addition happens before allocation. Each read is
-- relative to its own view, including when either view is reversed.
append :: Vec n a -> Vec m a -> Vec (n + m) a
append xs ys =
  let left = sizeOf xs
      read ix =
        let i = finInt ix
        in if i < sizeInt left then forget xs V.! i
           else forget ys V.! (i - sizeInt left)
  in tabulate (left + sizeOf ys) read

generateLike :: Vec n a -> (Fin n -> b) -> Vec n b
generateLike (Sized xs) f = Sized (V.generate (V.length xs) (\i -> f (Position i)))

map :: (a -> b) -> Vec n a -> Vec n b
map f xs = generateLike xs (\i -> f (index xs i))

zipWith :: (a -> b -> c) -> Vec n a -> Vec n b -> Vec n c
zipWith f xs ys = generateLike xs (\i -> f (index xs i) (index ys i))

mapM :: (a -> Effect e b) -> Vec n a -> Effect e (Vec n b)
mapM f (Sized xs) = do
  ys <- P.mapM f (V.toList xs)
  return (Sized (V.fromList ys))

-- The callback can reuse its checked position with any Vec n. No
-- additional check is needed for a second view of the same length.
ifoldl :: (b -> Fin n -> a -> b) -> b -> Vec n a -> b
ifoldl step initial xs =
  let go i acc =
        case finFor xs i of
          Nothing -> acc
          Just j -> go (i+1) (step acc j (index xs j))
  in go 0 initial

-- Modular Int addition permits regrouping even on reversed views.
sumInt :: Vec n Int -> Int
sumInt xs = ifoldl (\acc _ x -> acc + x) 0 xs

-- Signed comparisons, with identity seeds. The nonempty premise is
-- required by the packed reduction, whose empty case is not an extremum.
minimumInt :: (0 < n) => Vec n Int -> Int
minimumInt xs = ifoldl (\acc _ x -> if x < acc then x else acc) maxBound xs

maximumInt :: (0 < n) => Vec n Int -> Int
maximumInt xs = ifoldl (\acc _ x -> if x > acc then x else acc) minBound xs

-- Empty inputs return the identity for the selected bit operation.
xorInt :: Vec n Int -> Int
xorInt xs = ifoldl (\acc _ x -> xorI acc x) 0 xs

orInt :: Vec n Int -> Int
orInt xs = ifoldl (\acc _ x -> orI acc x) 0 xs

andInt :: Vec n Int -> Int
andInt xs = ifoldl (\acc _ x -> andI acc x) (-1) xs

dot :: Num a => Vec n a -> Vec n a -> a
dot a b =
  -- Both views have the same bound, even when their directions differ.
  let go i acc =
        case finFor a i of
          Nothing -> acc
          Just j -> go (i+1) (acc + index a j * index b j)
  in go 0 0
