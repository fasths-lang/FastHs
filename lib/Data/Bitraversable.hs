module Data.Bitraversable
  ( Bitraversable(..)
  , bisequence
  , bimapM
  , bifor
  , biforM
  ) where
import Data.Bifunctor
import Data.Bifoldable

class (Bifunctor t, Bifoldable t) => Bitraversable t where
  bitraverse :: Applicative f => (a -> f c) -> (b -> f d) -> t a b -> f (t c d)
  bisequenceA :: Applicative f => t (f a) (f b) -> f (t a b)
  bitraverse f g = bisequenceA . bimap f g
  bisequenceA = bitraverse id id

bisequence :: (Bitraversable t, Applicative f) => t (f a) (f b) -> f (t a b)
bisequence = bisequenceA

bimapM :: (Bitraversable t, Applicative f) => (a -> f c) -> (b -> f d) -> t a b -> f (t c d)
bimapM = bitraverse

bifor :: (Bitraversable t, Applicative f) => t a b -> (a -> f c) -> (b -> f d) -> f (t c d)
bifor t f g = bitraverse f g t

biforM :: (Bitraversable t, Applicative f) => t a b -> (a -> f c) -> (b -> f d) -> f (t c d)
biforM = bifor

instance Bitraversable (,) where
  bitraverse f g (a, b) = liftA2 (\x y -> (x, y)) (f a) (g b)

instance Bitraversable Either where
  bitraverse f _ (Left a)  = fmap Left (f a)
  bitraverse _ g (Right b) = fmap Right (g b)
