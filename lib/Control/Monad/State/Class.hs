module Control.Monad.State.Class
  ( MonadState(..)
  , modify
  , modify'
  , gets
  ) where

class Monad m => MonadState s m | m -> s where
  get :: m s
  put :: s -> m ()
  state :: (s -> (a, s)) -> m a
  get = state (\s -> (s, s))
  put s = state (\_ -> ((), s))
  state f = do
    s <- get
    let (a, s') = f s
    put s'
    return a

modify :: MonadState s m => (s -> s) -> m ()
modify f = state (\s -> ((), f s))

modify' :: MonadState s m => (s -> s) -> m ()
modify' f = do
  s' <- get
  put $! f s'

gets :: MonadState s m => (s -> a) -> m a
gets f = do
  s <- get
  return (f s)
