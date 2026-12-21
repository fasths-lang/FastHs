module DerivingSupport.Models where
import FastPrelude
import qualified FastPrelude as P

data Tree a = Leaf a | Branch (Tree a) (Tree a) deriving (P.Eq, P.Ord, P.Show)
data Color = Red | Green | Blue deriving (Eq, Ord, Show, Enum, Bounded)
newtype Age = Age Int deriving (Eq, Ord, Show, Bounded)
data Phantom a = Phantom deriving (Eq, Show)
data Nested a = Nested (Phantom a) deriving Eq
data First a b = First (Second b a) deriving Eq
data Second a b = Stop a | More (First b a) deriving Eq
data Dormant = HiddenConstructor Int deriving (Eq, Ord, Show)
data EmptyClause = EmptyClause deriving ()
