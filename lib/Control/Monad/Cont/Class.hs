module Control.Monad.Cont.Class
  ( MonadCont(..)
  ) where

class Monad m => MonadCont m where
  callCC :: ((a -> m b) -> m a) -> m a
