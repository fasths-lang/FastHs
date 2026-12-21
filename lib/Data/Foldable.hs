module Data.Foldable
  ( Foldable(..)
  , foldrM
  , foldlM
  , traverse_
  , for_
  , sequenceA_
  , asum
  , msum
  , mapM_
  , forM_
  , sequence_
  , concat
  , concatMap
  , and
  , or
  , any
  , all
  , maximumBy
  , minimumBy
  , notElem
  , find
  ) where
import FastPrelude hiding (concat, concatMap)
import qualified FastPrelude as FP

foldrM :: (Foldable t, Monad m) => (a -> b -> m b) -> b -> t a -> m b
foldrM f z0 xs =
  let go []     z = return z
      go (x:rs) z = f x z >>= go rs
  in go (reverse (toList xs)) z0

foldlM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldlM f z0 xs =
  let go []     z = return z
      go (x:rs) z = f z x >>= go rs
  in go (toList xs) z0

traverse_ :: (Foldable t, Applicative f) => (a -> f b) -> t a -> f ()
traverse_ f t =
  let go []     = pure ()
      go (x:xs) = f x *> go xs
  in go (toList t)

for_ :: (Foldable t, Applicative f) => t a -> (a -> f b) -> f ()
for_ = flip traverse_

sequenceA_ :: (Foldable t, Applicative f) => t (f a) -> f ()
sequenceA_ = traverse_ id

asum :: (Foldable t, Alternative f) => t (f a) -> f a
asum = foldr (<|>) empty

msum :: (Foldable t, MonadPlus m) => t (m a) -> m a
msum = asum

concat :: Foldable t => t [a] -> [a]
concat t = FP.concat (toList t)

concatMap :: Foldable t => (a -> [b]) -> t a -> [b]
concatMap f t = FP.concat (map f (toList t))

maximumBy :: Foldable t => (a -> a -> Ordering) -> t a -> a
maximumBy cmp t =
  case toList t of
    []     -> error "Data.Foldable.maximumBy: empty structure"
    (x:xs) -> FP.foldl (\best y -> case cmp best y of { LT -> y; _ -> best }) x xs

minimumBy :: Foldable t => (a -> a -> Ordering) -> t a -> a
minimumBy cmp t =
  case toList t of
    []     -> error "Data.Foldable.minimumBy: empty structure"
    (x:xs) -> FP.foldl (\best y -> case cmp best y of { GT -> y; _ -> best }) x xs

find :: Foldable t => (a -> Bool) -> t a -> Maybe a
find p t =
  let go []     = Nothing
      go (x:xs) = if p x then Just x else go xs
  in go (toList t)
