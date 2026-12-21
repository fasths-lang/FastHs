module Control.Monad.Trans.State
  ( StateT(..)
  , State
  , runState
  , evalState
  , execState
  , evalStateT
  , execStateT
  , mapStateT
  , withStateT
  , state
  , get
  , gets
  , put
  , modify
  , modify'
  ) where

import Control.Monad.Trans.Class
import Control.Monad.IO.Class
import Control.Monad.State.Class (MonadState)
import qualified Control.Monad.State.Class as MS
import Data.Functor.Identity

newtype StateT s m a = StateT { runStateT :: s -> m (a, s) }

type State s = StateT s Identity

runState :: State s a -> s -> (a, s)
runState m s = runIdentity (runStateT m s)

evalState :: State s a -> s -> a
evalState m s = fst (runState m s)

execState :: State s a -> s -> s
execState m s = snd (runState m s)

evalStateT :: Monad m => StateT s m a -> s -> m a
evalStateT m s = do
  (a, _) <- runStateT m s
  return a

execStateT :: Monad m => StateT s m a -> s -> m s
execStateT m s = do
  (_, s') <- runStateT m s
  return s'

mapStateT :: (m (a, s) -> n (b, s)) -> StateT s m a -> StateT s n b
mapStateT f m = StateT (\s -> f (runStateT m s))

withStateT :: (s -> s) -> StateT s m a -> StateT s m a
withStateT f m = StateT (\s -> runStateT m (f s))

state :: Monad m => (s -> (a, s)) -> StateT s m a
state f = StateT (\s -> return (f s))

get :: Monad m => StateT s m s
get = state (\s -> (s, s))

gets :: Monad m => (s -> a) -> StateT s m a
gets f = state (\s -> (f s, s))

put :: Monad m => s -> StateT s m ()
put s = state (\_ -> ((), s))

modify :: Monad m => (s -> s) -> StateT s m ()
modify f = state (\s -> ((), f s))

modify' :: Monad m => (s -> s) -> StateT s m ()
modify' = modify

instance Functor m => Functor (StateT s m) where
  fmap f m = StateT (\s -> fmap (\(a, s') -> (f a, s')) (runStateT m s))

instance Monad m => Applicative (StateT s m) where
  pure a = StateT (\s -> return (a, s))
  mf <*> mx = StateT (\s -> do
    (f, s1) <- runStateT mf s
    (x, s2) <- runStateT mx s1
    return (f x, s2))

instance Monad m => Monad (StateT s m) where
  m >>= k = StateT (\s -> do
    (a, s1) <- runStateT m s
    runStateT (k a) s1)

instance MonadTrans (StateT s) where
  lift m = StateT (\s -> do
    a <- m
    return (a, s))

instance MonadIO m => MonadIO (StateT s m) where
  liftIO = lift . liftIO

instance Monad m => MonadState s (StateT s m) where
  get = Control.Monad.Trans.State.get
  put = Control.Monad.Trans.State.put
  state = Control.Monad.Trans.State.state
