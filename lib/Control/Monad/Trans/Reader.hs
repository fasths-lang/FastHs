module Control.Monad.Trans.Reader
  ( ReaderT(..)
  , Reader
  , runReader
  , mapReaderT
  , withReaderT
  , ask
  , asks
  , local
  , reader
  ) where

import Control.Monad.Trans.Class
import Control.Monad.IO.Class
import Control.Monad.Reader.Class (MonadReader)
import qualified Control.Monad.Reader.Class as MR
import Data.Functor.Identity

newtype ReaderT r m a = ReaderT { runReaderT :: r -> m a }

type Reader r = ReaderT r Identity

runReader :: Reader r a -> r -> a
runReader m r = runIdentity (runReaderT m r)

mapReaderT :: (m a -> n b) -> ReaderT r m a -> ReaderT r n b
mapReaderT f m = ReaderT (\r -> f (runReaderT m r))

withReaderT :: (r' -> r) -> ReaderT r m a -> ReaderT r' m a
withReaderT f m = ReaderT (\r' -> runReaderT m (f r'))

ask :: Monad m => ReaderT r m r
ask = ReaderT return

asks :: Monad m => (r -> a) -> ReaderT r m a
asks f = ReaderT (\r -> return (f r))

local :: (r -> r) -> ReaderT r m a -> ReaderT r m a
local = withReaderT

reader :: Monad m => (r -> a) -> ReaderT r m a
reader = asks

instance Functor m => Functor (ReaderT r m) where
  fmap f m = ReaderT (\r -> fmap f (runReaderT m r))

instance Applicative m => Applicative (ReaderT r m) where
  pure a = ReaderT (\_ -> pure a)
  mf <*> mx = ReaderT (\r -> runReaderT mf r <*> runReaderT mx r)

instance Monad m => Monad (ReaderT r m) where
  m >>= k = ReaderT (\r -> runReaderT m r >>= \a -> runReaderT (k a) r)

instance MonadTrans (ReaderT r) where
  lift m = ReaderT (\_ -> m)

instance MonadIO m => MonadIO (ReaderT r m) where
  liftIO = lift . liftIO

instance Monad m => MonadReader r (ReaderT r m) where
  ask = Control.Monad.Trans.Reader.ask
  local = Control.Monad.Trans.Reader.local
  reader = Control.Monad.Trans.Reader.reader
