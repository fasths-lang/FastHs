module Control.Monad.Trans.Except
  ( ExceptT(..)
  , Except
  , except
  , runExcept
  , mapExceptT
  , withExceptT
  , throwE
  , catchE
  ) where

import Control.Monad.Trans.Class
import Control.Monad.IO.Class
import Control.Monad.Error.Class (MonadError)
import qualified Control.Monad.Error.Class as ME
import Data.Functor.Identity

newtype ExceptT e m a = ExceptT { runExceptT :: m (Either e a) }

type Except e = ExceptT e Identity

except :: Monad m => Either e a -> ExceptT e m a
except = ExceptT . return

runExcept :: Except e a -> Either e a
runExcept m = runIdentity (runExceptT m)

mapExceptT :: (m (Either e a) -> n (Either e' b)) -> ExceptT e m a -> ExceptT e' n b
mapExceptT f m = ExceptT (f (runExceptT m))

withExceptT :: Functor m => (e -> e') -> ExceptT e m a -> ExceptT e' m a
withExceptT f = mapExceptT (fmap (\r -> case r of { Left e -> Left (f e); Right a -> Right a }))

throwE :: Monad m => e -> ExceptT e m a
throwE = ExceptT . return . Left

catchE :: Monad m => ExceptT e m a -> (e -> ExceptT e' m a) -> ExceptT e' m a
catchE m h = ExceptT (do
  r <- runExceptT m
  case r of
    Left e  -> runExceptT (h e)
    Right a -> return (Right a))

instance Functor m => Functor (ExceptT e m) where
  fmap f m = ExceptT (fmap (fmap f) (runExceptT m))

instance Monad m => Applicative (ExceptT e m) where
  pure a = ExceptT (return (Right a))
  mf <*> mx = ExceptT (do
    rf <- runExceptT mf
    case rf of
      Left e  -> return (Left e)
      Right f -> do
        rx <- runExceptT mx
        case rx of
          Left e  -> return (Left e)
          Right x -> return (Right (f x)))

instance Monad m => Monad (ExceptT e m) where
  m >>= k = ExceptT (do
    r <- runExceptT m
    case r of
      Left e  -> return (Left e)
      Right a -> runExceptT (k a))

instance MonadTrans (ExceptT e) where
  lift m = ExceptT (fmap Right m)

instance MonadIO m => MonadIO (ExceptT e m) where
  liftIO = lift . liftIO

instance Monad m => MonadError e (ExceptT e m) where
  throwError = throwE
  catchError = catchE
