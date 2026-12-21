module Data.ByteString.Char8
  ( ByteString(..)
  , pack
  , unpack
  , fromStr
  , toStrBS
  , uncons
  , empty
  , null
  , length
  , readFile
  ) where
import FastPrelude hiding (empty, null, length, readFile)
import qualified FastPrelude as FP

-- Zero-copy slice representation over FastHs Str (O(1) uncons!)
data ByteString = ByteString Str Int Int

pack :: String -> ByteString
pack cs =
  let s = strFromChars cs
  in ByteString s 0 (strLen s)

fromStr :: Str -> ByteString
fromStr s = ByteString s 0 (strLen s)

toStrBS :: ByteString -> Str
toStrBS (ByteString s off len) = strSlice s off len

unpack :: ByteString -> String
unpack bs = strToChars (toStrBS bs)

uncons :: ByteString -> Maybe (Char, ByteString)
uncons (ByteString s off len) =
  if len <= 0 then Nothing
  else Just (strAt s off, ByteString s (off + 1) (len - 1))

empty :: ByteString
empty = ByteString "" 0 0

null :: ByteString -> Bool
null (ByteString _ _ len) = len <= 0

length :: ByteString -> Int
length (ByteString _ _ len) = len

readFile :: FilePath -> IO ByteString
readFile fp = fmap fromStr (FP.readFile (strFromChars fp))

instance Eq ByteString where
  a == b = strEq (toStrBS a) (toStrBS b)

instance Ord ByteString where
  compare a b = strCmp (toStrBS a) (toStrBS b)

instance Show ByteString where
  showsPrec p bs = showsPrec p (toStrBS bs)

instance Semigroup ByteString where
  a <> b = fromStr (strAppend (toStrBS a) (toStrBS b))

instance Monoid ByteString where
  mempty = empty

instance IsString ByteString where
  fromString = pack
  fromStrLit = fromStr
