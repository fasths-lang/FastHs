module ModuleSupport.Core
  ( Secret
  , mkSecret
  , reveal
  , Color(..)
  , Pair(MkPair, pFst)
  , Box(..)
  , Tagable(..)
  , (+*+)
  ) where

infixl 6 +*+

newtype Secret = Secret Int deriving Eq

mkSecret :: Int -> Secret
mkSecret = Secret

reveal :: Secret -> Int
reveal (Secret n) = n

data Color = Red | Green | Blue deriving (Eq, Show)

data Pair a b = MkPair { pFst :: a, pSnd :: b } deriving (Eq, Show)

data Box a = Box { unBox :: a } deriving (Eq, Show)

class Tagable a where
  tagOf :: a -> Int

instance Tagable Color where
  tagOf Red   = 1
  tagOf Green = 2
  tagOf Blue  = 3

(+*+) :: Int -> Int -> Int
a +*+ b = a * 10 + b

privateHelper :: Int
privateHelper = 999
