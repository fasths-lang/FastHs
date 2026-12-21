module Data.Sequence
  ( Seq
  , ViewL(..)
  , ViewR(..)
  , empty
  , singleton
  , (<|)
  , (|>)
  , (><)
  , null
  , length
  , viewl
  , viewr
  , index
  , update
  , take
  , drop
  , reverse
  , fromList
  , toList
  ) where

import FastPrelude hiding (null, length, take, drop, reverse)
import qualified FastPrelude as P

infixr 5 <|
infixl 5 |>
infixr 5 ><

-- Banker's persistent double-ended queue with O(1) amortized push/pop on both ends.
data Seq a = Seq Int [a] [a]

data ViewL a = EmptyL | a :< Seq a
data ViewR a = EmptyR | Seq a :> a

empty :: Seq a
empty = Seq 0 [] []

singleton :: a -> Seq a
singleton x = Seq 1 [x] []

null :: Seq a -> Bool
null (Seq n _ _) = n == 0

length :: Seq a -> Int
length (Seq n _ _) = n

(<|) :: a -> Seq a -> Seq a
x <| Seq n f b = Seq (n + 1) (x : f) b

(|>) :: Seq a -> a -> Seq a
Seq n f b |> x = Seq (n + 1) f (x : b)

(><) :: Seq a -> Seq a -> Seq a
s1 >< s2 = fromList (toList s1 ++ toList s2)

viewl :: Seq a -> ViewL a
viewl (Seq 0 _ _) = EmptyL
viewl (Seq n (x:xs) b) = x :< Seq (n - 1) xs b
viewl (Seq n [] b) =
  case P.reverse b of
    []     -> EmptyL
    (x:xs) -> x :< Seq (n - 1) xs []

viewr :: Seq a -> ViewR a
viewr (Seq 0 _ _) = EmptyR
viewr (Seq n f (x:xs)) = Seq (n - 1) f xs :> x
viewr (Seq n f []) =
  case P.reverse f of
    []     -> EmptyR
    (x:xs) -> Seq (n - 1) [] xs :> x

toList :: Seq a -> [a]
toList (Seq _ f b) = f ++ P.reverse b

fromList :: [a] -> Seq a
fromList xs = Seq (P.length xs) xs []

index :: Seq a -> Int -> a
index s i =
  let xs = toList s
  in if i < 0 || i >= length s then panic "Data.Sequence.index: out of bounds"
     else xs !! i

update :: Int -> a -> Seq a -> Seq a
update i x s =
  if i < 0 || i >= length s then s
  else let xs = toList s
       in fromList (P.take i xs ++ (x : P.drop (i + 1) xs))

take :: Int -> Seq a -> Seq a
take k s = fromList (P.take k (toList s))

drop :: Int -> Seq a -> Seq a
drop k s = fromList (P.drop k (toList s))

reverse :: Seq a -> Seq a
reverse (Seq n f b) = Seq n b f

instance Eq a => Eq (Seq a) where
  a == b = length a == length b && toList a == toList b

instance Ord a => Ord (Seq a) where
  compare a b = compare (toList a) (toList b)

instance Show a => Show (Seq a) where
  showsPrec p s = showParen (p > 10) (showString "fromList " . shows (toList s))

instance Functor Seq where
  fmap f (Seq n a b) = Seq n (map f a) (map f b)

instance Foldable Seq where
  foldr f z s = foldr f z (toList s)
  foldl f z s = foldl f z (toList s)

instance Semigroup (Seq a) where
  (<>) = (><)

instance Monoid (Seq a) where
  mempty = empty
