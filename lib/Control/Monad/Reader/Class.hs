module Control.Monad.Reader.Class
  ( MonadReader(..)
  , asks
  ) where

class Monad m => MonadReader r m | m -> r where
  ask :: m r
  local :: (r -> r) -> m a -> m a
  reader :: (r -> a) -> m a
  ask = reader id
  reader f = fmap f ask

asks :: MonadReader r m => (r -> a) -> m a
asks = reader
