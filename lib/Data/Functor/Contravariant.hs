module Data.Functor.Contravariant
  ( Contravariant(..)
  , (>$<)
  , (>$$<)
  , ($<)
  , phantom
  , Predicate(..)
  , Comparison(..)
  , defaultComparison
  , Equivalence(..)
  , defaultEquivalence
  , comparisonEquivalence
  , Op(..)
  ) where

infixl 4 >$, $<, >$<, >$$<

class Contravariant f where
  contramap :: (a -> b) -> f b -> f a
  (>$) :: b -> f b -> f a
  x >$ fb = contramap (\_ -> x) fb

($<) :: Contravariant f => f b -> b -> f a
($<) = flip (>$)

(>$<) :: Contravariant f => (a -> b) -> f b -> f a
(>$<) = contramap

(>$$<) :: Contravariant f => f b -> (a -> b) -> f a
(>$$<) = flip contramap

phantom :: (Functor f, Contravariant f) => f a -> f b
phantom x = () >$ (() <$ x)

newtype Predicate a = Predicate { getPredicate :: a -> Bool }
instance Contravariant Predicate where
  contramap f (Predicate p) = Predicate (p . f)
instance Semigroup (Predicate a) where
  Predicate p <> Predicate q = Predicate (\a -> p a && q a)
instance Monoid (Predicate a) where
  mempty = Predicate (\_ -> True)

newtype Comparison a = Comparison { getComparison :: a -> a -> Ordering }
instance Contravariant Comparison where
  contramap f (Comparison g) = Comparison (\a b -> g (f a) (f b))
instance Semigroup (Comparison a) where
  Comparison p <> Comparison q = Comparison (\a b -> p a b <> q a b)
instance Monoid (Comparison a) where
  mempty = Comparison (\_ _ -> EQ)

defaultComparison :: Ord a => Comparison a
defaultComparison = Comparison compare

newtype Equivalence a = Equivalence { getEquivalence :: a -> a -> Bool }
instance Contravariant Equivalence where
  contramap f (Equivalence g) = Equivalence (\a b -> g (f a) (f b))
instance Semigroup (Equivalence a) where
  Equivalence p <> Equivalence q = Equivalence (\a b -> p a b && q a b)
instance Monoid (Equivalence a) where
  mempty = Equivalence (\_ _ -> True)

defaultEquivalence :: Eq a => Equivalence a
defaultEquivalence = Equivalence (==)

comparisonEquivalence :: Comparison a -> Equivalence a
comparisonEquivalence (Comparison p) = Equivalence (\a b -> p a b == EQ)

newtype Op a b = Op { getOp :: b -> a }
instance Contravariant (Op a) where
  contramap f (Op g) = Op (g . f)
instance Semigroup a => Semigroup (Op a b) where
  Op f <> Op g = Op (\x -> f x <> g x)
instance Monoid a => Monoid (Op a b) where
  mempty = Op (\_ -> mempty)
