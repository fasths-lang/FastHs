module Data.Typeable
  ( Typeable
  ) where

class Typeable a

instance Typeable ()
instance Typeable Bool
instance Typeable Char
instance Typeable Int
instance Typeable Float
instance Typeable Double
instance Typeable Str
instance Typeable Ordering
instance Typeable [a]
instance Typeable (Maybe a)
instance Typeable (Either a b)
instance Typeable (a, b)
instance Typeable (a, b, c)
instance Typeable (IO a)
instance Typeable (a -> b)
