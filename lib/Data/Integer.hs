module Data.Integer
  ( Integer
  , fromInt
  , integerFromStr
  ) where

import FastPrelude hiding (integerFromStr)

integerFromStr :: Str -> Maybe Integer
integerFromStr s = readMaybe (strToChars s)
