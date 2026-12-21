-- Helpers for the optional native libraries. Native handles are opaque
-- machine words. Every alias observes close via the same region-local Ref.
module Foreign.Native
  ( Cell, openCell, handle, closeCell, withText, withArgs, withNullableArgs, withBytes, receive, validBuffer ) where

import Foreign.C.String (CString, newCString)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (copyStrToPtr, copyPtrToStr)
import Foreign.Ptr (ptrToAddr)

newtype Cell = Cell (Ref Int)

openCell :: (Cell -> a) -> Int -> IO (Either Int a)
openCell wrap raw =
  if raw <= 0 then return (Left raw) else do
    r <- newRef raw
    return (Right (wrap (Cell r)))

handle :: Cell -> IO Int
handle (Cell ref) = readRef ref

closeCell :: Cell -> (Int -> IO Int) -> IO Int
closeCell (Cell ref) release = do
  raw <- readRef ref
  if raw == 0 then return (-9) else do
    writeRef ref 0
    release raw

withText :: String -> (CString -> IO Int) -> IO Int
withText s f = if elem (chr 0) s then return (-22) else newCString s >>= f

-- C argv with trailing NULL. Reject embedded NUL and excessive arity.
withArgs :: [String] -> (Int -> Int -> IO Int) -> IO Int
withArgs xs f =
  let n = length xs
  in if n > 65535 || any (elem (chr 0)) xs then return (-22) else do
    a <- mallocBytes (8*(n+1))
    let addr = ptrToAddr a
        go [] i w = primPokeI64 (addr+8*i) 0 w
        go (s:ss) i w =
          let p = unIO (newCString s) w
              _ = primPokeI64 (addr+8*i) (ptrToAddr p) w
          in go ss (i+1) w
    IO (go xs 0)
    f n addr

-- libpq distinguishes a null pointer from an empty text argument.
withNullableArgs :: [Maybe String] -> (Int -> Int -> IO Int) -> IO Int
withNullableArgs xs f =
  let n = length xs
      invalid Nothing = False
      invalid (Just s) = elem (chr 0) s
  in if n > 65535 || any invalid xs then return (-22) else do
    a <- mallocBytes (8*(n+1))
    let addr = ptrToAddr a
        go [] i w = primPokeI64 (addr+8*i) 0 w
        go (s:ss) i w =
          let p = case s of
                Nothing -> 0
                Just value -> ptrToAddr (unIO (newCString value) w)
              _ = primPokeI64 (addr+8*i) p w
          in go ss (i+1) w
    IO (go xs 0)
    f n addr

withBytes :: Str -> (Int -> Int -> IO Int) -> IO Int
withBytes s f = do
  let n = strLen s
  p <- mallocBytes (max 1 n)
  copyStrToPtr p n s
  f (ptrToAddr p) n

validBuffer :: Int -> Bool
validBuffer cap = cap >= 0 && cap <= 16777216

-- Only the exact number of bytes returned by the native producer is read.
receive :: Int -> (Int -> Int -> IO Int) -> IO (Either Int Str)
receive cap f =
  if not (validBuffer cap) then return (Left (-22)) else do
    p <- mallocBytes (max 1 cap)
    n <- f (ptrToAddr p) cap
    if n < 0 then return (Left n) else if n > cap then return (Left (-75))
    else fmap Right (copyPtrToStr p n)
