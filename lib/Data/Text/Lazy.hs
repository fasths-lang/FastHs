module Data.Text.Lazy
  ( Text(..)
  , pack
  , unpack
  , fromStr
  , toStrLText
  , uncons
  , empty
  , null
  , length
  ) where
import FastPrelude hiding (empty, null, length)

data Text = LazyText Str Int Int

pack :: String -> Text
pack cs =
  let s = strFromChars cs
  in LazyText s 0 (strLen s)

fromStr :: Str -> Text
fromStr s = LazyText s 0 (strLen s)

toStrLText :: Text -> Str
toStrLText (LazyText s off len) = strSlice s off len

unpack :: Text -> String
unpack t = strToChars (toStrLText t)

uncons :: Text -> Maybe (Char, Text)
uncons (LazyText s off len) =
  if len <= 0 then Nothing
  else Just (strAt s off, LazyText s (off + 1) (len - 1))

empty :: Text
empty = LazyText "" 0 0

null :: Text -> Bool
null (LazyText _ _ len) = len <= 0

length :: Text -> Int
length (LazyText _ _ len) = len

instance Eq Text where
  a == b = strEq (toStrLText a) (toStrLText b)

instance Ord Text where
  compare a b = strCmp (toStrLText a) (toStrLText b)

instance Show Text where
  showsPrec p t = showsPrec p (toStrLText t)

instance Semigroup Text where
  a <> b = fromStr (strAppend (toStrLText a) (toStrLText b))

instance Monoid Text where
  mempty = empty

instance IsString Text where
  fromString = pack
  fromStrLit = fromStr
