module Control.Monad.Trans.Maybe
  ( MaybeT(..)
  , mapMaybeT
  , hoistMaybe
  ) where

import Control.Monad.Trans.Class
import Control.Monad.IO.Class

newtype MaybeT m a = MaybeT { runMaybeT :: m (Maybe a) }

mapMaybeT :: (m (Maybe a) -> n (Maybe b)) -> MaybeT m a -> MaybeT n b
mapMaybeT f m = MaybeT (f (runMaybeT m))

hoistMaybe :: Applicative m => Maybe a -> MaybeT m a
hoistMaybe = MaybeT . pure

instance Functor m => Functor (MaybeT m) where
  fmap f m = MaybeT (fmap (fmap f) (runMaybeT m))

instance Monad m => Applicative (MaybeT m) where
  pure a = MaybeT (return (Just a))
  mf <*> mx = MaybeT (do
    rf <- runMaybeT mf
    case rf of
      Nothing -> return Nothing
      Just f  -> do
        rx <- runMaybeT mx
        case rx of
          Nothing -> return Nothing
          Just x  -> return (Just (f x)))

instance Monad m => Monad (MaybeT m) where
  m >>= k = MaybeT (do
    r <- runMaybeT m
    case r of
      Nothing -> return Nothing
      Just a  -> runMaybeT (k a))

instance Monad m => Alternative (MaybeT m) where
  empty = MaybeT (return Nothing)
  a <|> b = MaybeT (do
    r <- runMaybeT a
    case r of
      Nothing -> runMaybeT b
      Just x  -> return (Just x))

instance MonadTrans MaybeT where
  lift m = MaybeT (fmap Just m)

instance MonadIO m => MonadIO (MaybeT m) where
  liftIO = lift . liftIO
