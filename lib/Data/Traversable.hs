module Data.Traversable
  ( Traversable(..)
  , for
  , forM
  , mapAccumL
  , mapAccumR
  , fmapDefault
  , foldMapDefault
  ) where
import Control.Applicative (Const(..))
import Data.Functor.Identity (Identity(..))

for :: (Traversable t, Applicative f) => t a -> (a -> f b) -> f (t b)
for = flip traverse

newtype StateL s a = StateL { runStateL :: s -> (s, a) }
instance Functor (StateL s) where
  fmap f (StateL k) = StateL (\s -> let (s', v) = k s in (s', f v))
instance Applicative (StateL s) where
  pure x = StateL (\s -> (s, x))
  liftA2 f (StateL ka) (StateL kb) =
    StateL (\s -> let (s', a) = ka s; (s'', b) = kb s' in (s'', f a b))
  StateL kf <*> StateL kv = StateL (\s -> let (s', f) = kf s; (s'', v) = kv s' in (s'', f v))

newtype StateR s a = StateR { runStateR :: s -> (s, a) }
instance Functor (StateR s) where
  fmap f (StateR k) = StateR (\s -> let (s', v) = k s in (s', f v))
instance Applicative (StateR s) where
  pure x = StateR (\s -> (s, x))
  liftA2 f (StateR ka) (StateR kb) =
    StateR (\s -> let (s', b) = kb s; (s'', a) = ka s' in (s'', f a b))
  StateR kf <*> StateR kv = StateR (\s -> let (s', v) = kv s; (s'', f) = kf s' in (s'', f v))

mapAccumL :: Traversable t => (a -> b -> (a, c)) -> a -> t b -> (a, t c)
mapAccumL f s t = runStateL (traverse (\b -> StateL (\a -> f a b)) t) s

mapAccumR :: Traversable t => (a -> b -> (a, c)) -> a -> t b -> (a, t c)
mapAccumR f s t = runStateR (traverse (\b -> StateR (\a -> f a b)) t) s

fmapDefault :: Traversable t => (a -> b) -> t a -> t b
fmapDefault f = runIdentity . traverse (Identity . f)

foldMapDefault :: (Traversable t, Monoid m) => (a -> m) -> t a -> m
foldMapDefault f = getConst . traverse (Const . f)
