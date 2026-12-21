module Data.Semigroup
  ( Semigroup(..)
  , stimesMonoid
  , stimesIdempotent
  , stimesIdempotentMonoid
  , mtimesDefault
  , Min(..)
  , Max(..)
  , First(..)
  , Last(..)
  , WrappedMonoid(..)
  , Dual(..)
  , Endo(..)
  , All(..)
  , Any(..)
  , Sum(..)
  , Product(..)
  , Option(..)
  , option
  ) where

stimesMonoid :: (Integral b, Monoid a) => b -> a -> a
stimesMonoid n0 x0 =
  case compare n0 0 of
    LT -> error "stimesMonoid: negative multiplier"
    EQ -> mempty
    GT ->
      let go x n
            | n == 1    = x
            | even n    = go (mappend x x) (quot n 2)
            | otherwise = mappend x (go (mappend x x) (quot n 2))
      in go x0 n0

stimesIdempotent :: Integral b => b -> a -> a
stimesIdempotent n x =
  if n <= 0 then error "stimesIdempotent: positive multiplier expected"
  else x

stimesIdempotentMonoid :: (Integral b, Monoid a) => b -> a -> a
stimesIdempotentMonoid n x =
  case compare n 0 of
    LT -> error "stimesIdempotentMonoid: negative multiplier"
    EQ -> mempty
    GT -> x

mtimesDefault :: (Integral b, Monoid a) => b -> a -> a
mtimesDefault = stimesMonoid

newtype Min a = Min { getMin :: a } deriving (Eq, Ord, Show, Read, Bounded)
instance Ord a => Semigroup (Min a) where
  Min a <> Min b = Min (min a b)
instance (Ord a, Bounded a) => Monoid (Min a) where
  mempty = Min maxBound

newtype Max a = Max { getMax :: a } deriving (Eq, Ord, Show, Read, Bounded)
instance Ord a => Semigroup (Max a) where
  Max a <> Max b = Max (max a b)
instance (Ord a, Bounded a) => Monoid (Max a) where
  mempty = Max minBound

newtype First a = First { getFirst :: a } deriving (Eq, Ord, Show, Read, Bounded)
instance Semigroup (First a) where
  a <> _ = a

newtype Last a = Last { getLast :: a } deriving (Eq, Ord, Show, Read, Bounded)
instance Semigroup (Last a) where
  _ <> b = b

newtype WrappedMonoid m = WrapMonoid { unwrapMonoid :: m } deriving (Eq, Ord, Show, Read, Bounded)
instance Monoid m => Semigroup (WrappedMonoid m) where
  WrapMonoid a <> WrapMonoid b = WrapMonoid (mappend a b)
instance Monoid m => Monoid (WrappedMonoid m) where
  mempty = WrapMonoid mempty

newtype Dual a = Dual { getDual :: a } deriving (Eq, Ord, Show, Read, Bounded)
instance Semigroup a => Semigroup (Dual a) where
  Dual a <> Dual b = Dual (b <> a)
instance Monoid a => Monoid (Dual a) where
  mempty = Dual mempty
instance Functor Dual where
  fmap f (Dual a) = Dual (f a)
instance Applicative Dual where
  pure = Dual
  Dual f <*> Dual a = Dual (f a)
instance Monad Dual where
  Dual a >>= k = k a

newtype Endo a = Endo { appEndo :: a -> a }
instance Semigroup (Endo a) where
  Endo f <> Endo g = Endo (f . g)
instance Monoid (Endo a) where
  mempty = Endo id

newtype All = All { getAll :: Bool } deriving (Eq, Ord, Show, Read, Bounded)
instance Semigroup All where
  All a <> All b = All (a && b)
instance Monoid All where
  mempty = All True

newtype Any = Any { getAny :: Bool } deriving (Eq, Ord, Show, Read, Bounded)
instance Semigroup Any where
  Any a <> Any b = Any (a || b)
instance Monoid Any where
  mempty = Any False

newtype Sum a = Sum { getSum :: a } deriving (Eq, Ord, Show, Read, Bounded)
instance Num a => Semigroup (Sum a) where
  Sum a <> Sum b = Sum (a + b)
instance Num a => Monoid (Sum a) where
  mempty = Sum 0
instance Functor Sum where
  fmap f (Sum a) = Sum (f a)
instance Applicative Sum where
  pure = Sum
  Sum f <*> Sum a = Sum (f a)
instance Monad Sum where
  Sum a >>= k = k a

newtype Product a = Product { getProduct :: a } deriving (Eq, Ord, Show, Read, Bounded)
instance Num a => Semigroup (Product a) where
  Product a <> Product b = Product (a * b)
instance Num a => Monoid (Product a) where
  mempty = Product 1
instance Functor Product where
  fmap f (Product a) = Product (f a)
instance Applicative Product where
  pure = Product
  Product f <*> Product a = Product (f a)
instance Monad Product where
  Product a >>= k = k a

newtype Option a = Option { getOption :: Maybe a } deriving (Eq, Ord, Show, Read)
option :: b -> (a -> b) -> Option a -> b
option d f (Option m) = maybe d f m
instance Semigroup a => Semigroup (Option a) where
  Option a <> Option b = Option (a <> b)
instance Semigroup a => Monoid (Option a) where
  mempty = Option Nothing
