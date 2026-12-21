module Data.Functor.Identity
  ( Identity(..)
  ) where
import Control.Monad.Fix (MonadFix(..))
import Control.Monad.Zip (MonadZip(..))
import Data.Functor.Classes

newtype Identity a = Identity { runIdentity :: a } deriving (Eq, Ord, Bounded)

instance Enum a => Enum (Identity a) where
  fromEnum (Identity x) = fromEnum x
  toEnum n = Identity (toEnum n)
  succ (Identity x) = Identity (succ x)
  pred (Identity x) = Identity (pred x)

instance Eq1 Identity where
  liftEq eq (Identity x) (Identity y) = eq x y

instance Ord1 Identity where
  liftCompare comp (Identity x) (Identity y) = comp x y

instance Read1 Identity where
  liftReadsPrec rp _ = readsData (readsUnaryWith rp "Identity" Identity)

instance Show1 Identity where
  liftShowsPrec sp _ d (Identity x) = showsUnaryWith sp "Identity" d x

instance Read a => Read (Identity a) where
  readsPrec = readsPrec1

instance Show a => Show (Identity a) where
  showsPrec = showsPrec1

instance Semigroup a => Semigroup (Identity a) where
  Identity a <> Identity b = Identity (a <> b)

instance Monoid a => Monoid (Identity a) where
  mempty = Identity mempty

instance Functor Identity where
  fmap f (Identity x) = Identity (f x)

instance Applicative Identity where
  pure = Identity
  Identity f <*> Identity x = Identity (f x)
  liftA2 f (Identity x) (Identity y) = Identity (f x y)

instance Monad Identity where
  Identity x >>= k = k x

instance MonadFix Identity where
  mfix _ = error "Identity.mfix: strict dialect does not support value recursion"

instance MonadZip Identity where
  mzipWith f (Identity a) (Identity b) = Identity (f a b)

instance Foldable Identity where
  foldMap f (Identity x) = f x
  foldr f z (Identity x) = f x z
  foldl f z (Identity x) = f z x
  null _ = False
  length _ = 1
  toList (Identity x) = [x]

instance Traversable Identity where
  traverse f (Identity x) = fmap Identity (f x)
