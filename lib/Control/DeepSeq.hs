module Control.DeepSeq
  ( NFData(..)
  , deepseq
  , ($!!)
  , force
  ) where

infixr 0 $!!

class NFData a where
  rnf :: a -> ()
  rnf x = seq x ()

deepseq :: NFData a => a -> b -> b
deepseq a b = seq (rnf a) b

($!!) :: NFData a => (a -> b) -> a -> b
f $!! x = seq (rnf x) (f x)

force :: NFData a => a -> a
force x = deepseq x x

instance NFData ()
instance NFData Bool
instance NFData Char
instance NFData Int
instance NFData Float
instance NFData Double
instance NFData Str
instance NFData Ordering

instance NFData a => NFData [a] where
  rnf []     = ()
  rnf (x:xs) = seq (rnf x) (rnf xs)

instance NFData a => NFData (Maybe a) where
  rnf Nothing  = ()
  rnf (Just x) = rnf x

instance (NFData a, NFData b) => NFData (Either a b) where
  rnf (Left a)  = rnf a
  rnf (Right b) = rnf b

instance (NFData a, NFData b) => NFData (a, b) where
  rnf (a, b) = seq (rnf a) (rnf b)

instance (NFData a, NFData b, NFData c) => NFData (a, b, c) where
  rnf (a, b, c) = seq (rnf a) (seq (rnf b) (rnf c))

instance NFData a => NFData (NonEmpty a) where
  rnf (a :| as) = seq (rnf a) (rnf as)
