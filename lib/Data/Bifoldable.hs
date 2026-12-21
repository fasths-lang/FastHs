module Data.Bifoldable
  ( Bifoldable(..)
  , bifoldr'
  , bifoldl'
  , bifoldr1
  , bifoldl1
  , bitraverse_
  , bifor_
  , bisequenceA_
  , bimapM_
  , biforM_
  , bisequence_
  ) where

class Bifoldable p where
  bifold :: Monoid m => p m m -> m
  bifoldMap :: Monoid m => (a -> m) -> (b -> m) -> p a b -> m
  bifoldr :: (a -> c -> c) -> (b -> c -> c) -> c -> p a b -> c
  bifoldl :: (c -> a -> c) -> (c -> b -> c) -> c -> p a b -> c
  bifold = bifoldMap id id
  bifoldMap f g = bifoldr (\a c -> mappend (f a) c) (\b c -> mappend (g b) c) mempty
  bifoldr f g z p = foldr (\e acc -> either (\a -> f a acc) (\b -> g b acc) e) z (bifoldMap (\a -> [Left a]) (\b -> [Right b]) p)
  bifoldl f g z p = foldl (\acc e -> either (f acc) (g acc) e) z (bifoldMap (\a -> [Left a]) (\b -> [Right b]) p)

bifoldr' :: Bifoldable p => (a -> c -> c) -> (b -> c -> c) -> c -> p a b -> c
bifoldr' = bifoldr

bifoldl' :: Bifoldable p => (c -> a -> c) -> (c -> b -> c) -> c -> p a b -> c
bifoldl' = bifoldl

bifoldr1 :: Bifoldable p => (a -> a -> a) -> p a a -> a
bifoldr1 f p = foldr1 f (bifoldMap (\a -> [a]) (\b -> [b]) p)

bifoldl1 :: Bifoldable p => (a -> a -> a) -> p a a -> a
bifoldl1 f p = foldl1 f (bifoldMap (\a -> [a]) (\b -> [b]) p)

bitraverse_ :: (Bifoldable t, Applicative f) => (a -> f c) -> (b -> f d) -> t a b -> f ()
bitraverse_ f g t =
  let go []           = pure ()
      go (Left a:xs)  = f a *> go xs
      go (Right b:xs) = g b *> go xs
  in go (bifoldMap (\a -> [Left a]) (\b -> [Right b]) t)

bifor_ :: (Bifoldable t, Applicative f) => t a b -> (a -> f c) -> (b -> f d) -> f ()
bifor_ t f g = bitraverse_ f g t

bisequenceA_ :: (Bifoldable t, Applicative f) => t (f a) (f b) -> f ()
bisequenceA_ = bitraverse_ id id

bimapM_ :: (Bifoldable t, Monad m) => (a -> m c) -> (b -> m d) -> t a b -> m ()
bimapM_ f g t =
  let go []           = return ()
      go (Left a:xs)  = f a >> go xs
      go (Right b:xs) = g b >> go xs
  in go (bifoldMap (\a -> [Left a]) (\b -> [Right b]) t)

biforM_ :: (Bifoldable t, Monad m) => t a b -> (a -> m c) -> (b -> m d) -> m ()
biforM_ t f g = bimapM_ f g t

bisequence_ :: (Bifoldable t, Monad m) => t (m a) (m b) -> m ()
bisequence_ = bimapM_ id id

instance Bifoldable (,) where
  bifoldMap f g (a, b) = mappend (f a) (g b)
  bifoldr f g z (a, b) = f a (g b z)
  bifoldl f g z (a, b) = g (f z a) b

instance Bifoldable Either where
  bifoldMap f _ (Left a)  = f a
  bifoldMap _ g (Right b) = g b
  bifoldr f _ z (Left a)  = f a z
  bifoldr _ g z (Right b) = g b z
  bifoldl f _ z (Left a)  = f z a
  bifoldl _ g z (Right b) = g z b
