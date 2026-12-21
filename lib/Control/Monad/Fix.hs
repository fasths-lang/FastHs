module Control.Monad.Fix
  ( MonadFix(..)
  , fix
  ) where
import Data.Function (fix)

class Monad m => MonadFix m where
  mfix :: (a -> m a) -> m a

instance MonadFix Maybe where
  mfix _ = error "Control.Monad.Fix.mfix: strict dialect does not support value recursion"

instance MonadFix [] where
  mfix _ = error "Control.Monad.Fix.mfix: strict dialect does not support value recursion"

instance MonadFix IO where
  mfix _ = error "Control.Monad.Fix.mfix: strict dialect does not support value recursion"

instance MonadFix (Either e) where
  mfix _ = error "Control.Monad.Fix.mfix: strict dialect does not support value recursion"

instance MonadFix ((->) r) where
  mfix _ = error "Control.Monad.Fix.mfix: strict dialect does not support value recursion"
