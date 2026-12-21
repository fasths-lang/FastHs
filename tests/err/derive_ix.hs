module DeriveIxErr where

import Data.Ix

data Bad = A Int | B Bool deriving (Eq, Ord, Ix)

main :: IO ()
main = printInt 0
