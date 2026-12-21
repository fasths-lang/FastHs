module Control.Monad
  ( Functor(..)
  , (<$>)
  , Applicative(..)
  , Alternative(..)
  , Monad(..)
  , MonadFail(..)
  , MonadPlus(..)
  , (=<<)
  , (>=>)
  , (<=<)
  , (<$!>)
  , mapM
  , mapM_
  , forM
  , forM_
  , sequence
  , sequence_
  , when
  , unless
  , guard
  , msum
  , mfilter
  , void
  , join
  , ap
  , liftM
  , liftM2
  , liftM3
  , liftM4
  , liftM5
  , filterM
  , foldM
  , foldM_
  , replicateM
  , replicateM_
  , zipWithM
  , zipWithM_
  ) where

infixr 1 >=>, <=<
infixl 4 <$!>

(<$!>) :: Monad m => (a -> b) -> m a -> m b
f <$!> m = m >>= (\x -> seq x (return (f x)))

guard :: Alternative f => Bool -> f ()
guard True  = pure ()
guard False = empty

msum :: (Foldable t, MonadPlus m) => t (m a) -> m a
msum = foldr mplus mzero

mfilter :: MonadPlus m => (a -> Bool) -> m a -> m a
mfilter p ma = ma >>= (\a -> if p a then return a else mzero)

liftM4 :: Monad m => (a -> b -> c -> d -> e) -> m a -> m b -> m c -> m d -> m e
liftM4 f ma mb mc md = do
  a <- ma
  b <- mb
  c <- mc
  d <- md
  return (f a b c d)

liftM5 :: Monad m => (a -> b -> c -> d -> e -> r) -> m a -> m b -> m c -> m d -> m e -> m r
liftM5 f ma mb mc md me = do
  a <- ma
  b <- mb
  c <- mc
  d <- md
  e <- me
  return (f a b c d e)

(>=>) :: Monad m => (a -> m b) -> (b -> m c) -> a -> m c
(f >=> g) x = f x >>= g

(<=<) :: Monad m => (b -> m c) -> (a -> m b) -> a -> m c
(<=<) = flip (>=>)

join :: Monad m => m (m a) -> m a
join m = m >>= id

ap :: Monad m => m (a -> b) -> m a -> m b
ap mf ma = do
  f <- mf
  a <- ma
  return (f a)

liftM :: Monad m => (a -> b) -> m a -> m b
liftM f ma = do
  a <- ma
  return (f a)

liftM2 :: Monad m => (a -> b -> c) -> m a -> m b -> m c
liftM2 f ma mb = do
  a <- ma
  b <- mb
  return (f a b)

liftM3 :: Monad m => (a -> b -> c -> d) -> m a -> m b -> m c -> m d
liftM3 f ma mb mc = do
  a <- ma
  b <- mb
  c <- mc
  return (f a b c)

filterM :: Monad m => (a -> m Bool) -> [a] -> m [a]
filterM p xs0 =
  let go []     acc = return (reverse acc)
      go (x:xs) acc = do
        keep <- p x
        go xs (if keep then x : acc else acc)
  in go xs0 []

foldM :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldM _ z []     = return z
foldM f z (x:xs) = f z x >>= (\z' -> foldM f z' xs)

foldM_ :: Monad m => (b -> a -> m b) -> b -> [a] -> m ()
foldM_ f z xs = foldM f z xs >> return ()

replicateM :: Monad m => Int -> m a -> m [a]
replicateM n0 act =
  let go k acc
        | k <= 0    = return (reverse acc)
        | otherwise = act >>= (\x -> go (k - 1) (x : acc))
  in go n0 []

replicateM_ :: Monad m => Int -> m a -> m ()
replicateM_ n0 act =
  let go k
        | k <= 0    = return ()
        | otherwise = act >> go (k - 1)
  in go n0

zipWithM :: Monad m => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM f xs0 ys0 =
  let go (x:xs) (y:ys) acc = f x y >>= (\z -> go xs ys (z : acc))
      go _      _      acc = return (reverse acc)
  in go xs0 ys0 []

zipWithM_ :: Monad m => (a -> b -> m c) -> [a] -> [b] -> m ()
zipWithM_ f xs ys = zipWithM f xs ys >> return ()
