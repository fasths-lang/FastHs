module Text.Read
  ( Read(..)
  , ReadS
  , reads
  , read
  , readMaybe
  , readParen
  , ReadPrec
  , Lexeme(..)
  , lexP
  , parens
  , prec
  , step
  , reset
  , minPrec
  , lift
  , readPrec_to_S
  , readS_to_Prec
  , readListDefault
  , readListPrecDefault
  ) where

lift :: ReadS a -> ReadPrec a
lift f = readS_to_Prec (\_ -> f)
