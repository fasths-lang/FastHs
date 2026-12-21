module Data.ByteString.Lazy.Char8
  ( ByteString(..)
  , pack
  , unpack
  , fromStr
  , toStrLBS
  , uncons
  , empty
  , null
  , length
  , readFile
  ) where
import FastPrelude hiding (empty, null, length, readFile)
import qualified FastPrelude as FP

data ByteString = LazyByteString Str Int Int

pack :: String -> ByteString
pack cs =
  let s = strFromChars cs
  in LazyByteString s 0 (strLen s)

fromStr :: Str -> ByteString
fromStr s = LazyByteString s 0 (strLen s)

toStrLBS :: ByteString -> Str
toStrLBS (LazyByteString s off len) = strSlice s off len

unpack :: ByteString -> String
unpack bs = strToChars (toStrLBS bs)

uncons :: ByteString -> Maybe (Char, ByteString)
uncons (LazyByteString s off len) =
  if len <= 0 then Nothing
  else Just (strAt s off, LazyByteString s (off + 1) (len - 1))

empty :: ByteString
empty = LazyByteString "" 0 0

null :: ByteString -> Bool
null (LazyByteString _ _ len) = len <= 0

length :: ByteString -> Int
length (LazyByteString _ _ len) = len

readFile :: FilePath -> IO ByteString
readFile fp = fmap fromStr (FP.readFile (strFromChars fp))

instance Eq ByteString where
  a == b = strEq (toStrLBS a) (toStrLBS b)

instance Ord ByteString where
  compare a b = strCmp (toStrLBS a) (toStrLBS b)

instance Show ByteString where
  showsPrec p bs = showsPrec p (toStrLBS bs)

instance Semigroup ByteString where
  a <> b = fromStr (strAppend (toStrLBS a) (toStrLBS b))

instance Monoid ByteString where
  mempty = empty

instance IsString ByteString where
  fromString = pack
  fromStrLit = fromStr
