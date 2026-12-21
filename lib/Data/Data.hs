module Data.Data
  ( Data
  , Typeable
  ) where
import Data.Typeable (Typeable)

class Typeable a => Data a

instance Data ()
instance Data Bool
instance Data Char
instance Data Int
instance Data Float
instance Data Double
instance Data Str
instance Data Ordering
instance Data a => Data [a]
instance Data a => Data (Maybe a)
instance (Data a, Data b) => Data (Either a b)
instance (Data a, Data b) => Data (a, b)
