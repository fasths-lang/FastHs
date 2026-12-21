module Foreign.C.String
  ( CString
  , CStringLen
  , peekCString
  , peekCStringLen
  , newCString
  , newCStringLen
  , withCString
  , withCStringLen
  , charIsRepresentable
  , castCharToCChar
  , castCCharToChar
  , castCharToCUChar
  , castCUCharToChar
  , castCharToCSChar
  , castCSCharToChar
  , peekCAString
  , peekCAStringLen
  , newCAString
  , newCAStringLen
  , withCAString
  , withCAStringLen
  , CWString
  , CWStringLen
  , peekCWString
  , peekCWStringLen
  , newCWString
  , newCWStringLen
  , withCWString
  , withCWStringLen
  ) where

import FastPrelude
import Data.Int (Int8)
import Data.Word (Word8)
import Foreign.Ptr
import Foreign.Storable
import Foreign.Marshal.Alloc
import Foreign.Marshal.Array
import Foreign.Marshal.Utils (copyStrToPtr, copyPtrToStr)
import Foreign.C.Types

type CString    = Ptr CChar
type CStringLen = (CString, Int)

type CWString    = Ptr CWchar
type CWStringLen = (CWString, Int)

castCharToCChar :: Char -> CChar
castCharToCChar c = fromIntegral (ord c)

castCCharToChar :: CChar -> Char
castCCharToChar ch = chr (andI (fromIntegral ch) 255)

castCharToCUChar :: Char -> CUChar
castCharToCUChar c = fromIntegral (ord c)

castCUCharToChar :: CUChar -> Char
castCUCharToChar ch = chr (fromIntegral ch)

castCharToCSChar :: Char -> CSChar
castCharToCSChar c = fromIntegral (ord c)

castCSCharToChar :: CSChar -> Char
castCSCharToChar ch = chr (andI (fromIntegral ch) 255)

charIsRepresentable :: Char -> IO Bool
charIsRepresentable c = return (ord c >= 0 && ord c <= 1114111)

-- UTF-8 CString marshalling (zero libc malloc; region-backed)

peekCStringLen :: CStringLen -> IO String
peekCStringLen (p, n)
  | n <= 0    = return ""
  | otherwise = fmap strToChars (copyPtrToStr p n)

peekCString :: CString -> IO String
peekCString p = do
  n <- IO (\w -> primCstrLen (ptrToAddr p) w)
  peekCStringLen (p, n)

newCStringLen :: String -> IO CStringLen
newCStringLen s = do
  let bs = strFromChars s
      n  = strLen bs
  p <- mallocBytes (n + 1)
  copyStrToPtr p n bs
  IO (\w -> primPokeI8 (ptrToAddr p + n) 0 w)
  return (p, n)

newCString :: String -> IO CString
newCString s = do
  (p, _) <- newCStringLen s
  return p

withCStringLen :: String -> (CStringLen -> IO a) -> IO a
withCStringLen s f = do
  cl <- newCStringLen s
  f cl

withCString :: String -> (CString -> IO a) -> IO a
withCString s f = withCStringLen s (\(p, _) -> f p)

-- 1-byte Latin-1/ASCII CAString marshalling

peekCAStringLen :: CStringLen -> IO String
peekCAStringLen (p, n) = fmap (map castCCharToChar) (peekArray n p)

peekCAString :: CString -> IO String
peekCAString p = do
  n <- IO (\w -> primCstrLen (ptrToAddr p) w)
  peekCAStringLen (p, n)

newCAStringLen :: String -> IO CStringLen
newCAStringLen s = do
  let cs = map castCharToCChar s
      n  = length cs
  p <- mallocArray0 n
  pokeArray0 0 p cs
  return (p, n)

newCAString :: String -> IO CString
newCAString s = do
  (p, _) <- newCAStringLen s
  return p

withCAStringLen :: String -> (CStringLen -> IO a) -> IO a
withCAStringLen s f = do
  cl <- newCAStringLen s
  f cl

withCAString :: String -> (CString -> IO a) -> IO a
withCAString s f = withCAStringLen s (\(p, _) -> f p)

-- Wide-character CWString (UTF-32 / CWchar = Int32) marshalling

peekCWStringLen :: CWStringLen -> IO String
peekCWStringLen (p, n) = fmap (map (\w -> chr (fromIntegral w))) (peekArray n p)

peekCWString :: CWString -> IO String
peekCWString p = fmap (map (\w -> chr (fromIntegral w))) (peekArray0 0 p)

newCWStringLen :: String -> IO CWStringLen
newCWStringLen s = do
  let ws = map (\c -> fromIntegral (ord c)) s
      n  = length ws
  p <- mallocArray0 n
  pokeArray0 0 p ws
  return (p, n)

newCWString :: String -> IO CWString
newCWString s = do
  (p, _) <- newCWStringLen s
  return p

withCWStringLen :: String -> (CWStringLen -> IO a) -> IO a
withCWStringLen s f = do
  cl <- newCWStringLen s
  f cl

withCWString :: String -> (CWString -> IO a) -> IO a
withCWString s f = withCWStringLen s (\(p, _) -> f p)
