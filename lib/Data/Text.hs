module Data.Text
  ( Text(..)
  , pack
  , unpack
  , fromStr
  , toStrText
  , uncons
  , empty
  , null
  , length
  ) where
import FastPrelude hiding (empty, null, length)

-- Zero-copy O(1)-uncons slice representation over FastHs Str!
data Text = Text Str Int Int

pack :: String -> Text
pack cs =
  let s = strFromChars cs
  in Text s 0 (strLen s)

fromStr :: Str -> Text
fromStr s = Text s 0 (strLen s)

toStrText :: Text -> Str
toStrText (Text s off len) = strSlice s off len

unpack :: Text -> String
unpack t = strToChars (toStrText t)

uncons :: Text -> Maybe (Char, Text)
uncons (Text s off len) =
  if len <= 0 then Nothing
  else Just (strAt s off, Text s (off + 1) (len - 1))

empty :: Text
empty = Text "" 0 0

null :: Text -> Bool
null (Text _ _ len) = len <= 0

length :: Text -> Int
length (Text _ _ len) = len

instance Eq Text where
  a == b = strEq (toStrText a) (toStrText b)

instance Ord Text where
  compare a b = strCmp (toStrText a) (toStrText b)

instance Show Text where
  showsPrec p t = showsPrec p (toStrText t)

instance Semigroup Text where
  a <> b = fromStr (strAppend (toStrText a) (toStrText b))

instance Monoid Text where
  mempty = empty

instance IsString Text where
  fromString = pack
  fromStrLit = fromStr
