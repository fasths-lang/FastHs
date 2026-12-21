module System.Posix (Lock, tryLock, unlock, replaceFile, validMode) where

import qualified Foreign.Native as N
import Foreign.C.String (CString)

foreign import ccall "fhs_lock" cLock :: CString -> IO Int
foreign import ccall "fhs_unlock" cUnlock :: Int -> IO Int
foreign import ccall "fhs_replace" cReplace :: CString -> Int -> Int -> Int -> IO Int

newtype Lock = Lock N.Cell

tryLock :: String -> IO (Either Int Lock)
tryLock path = do
  fd <- N.withText path cLock
  N.openCell Lock fd

unlock :: Lock -> IO Int
unlock (Lock c) = N.closeCell c cUnlock

validMode :: Int -> Bool
validMode mode = mode >= 0 && mode <= 511

-- Write, sync, rename in the same directory, then sync the directory.
replaceFile :: String -> Int -> Str -> IO Int
replaceFile path mode s =
  if not (validMode mode) then return (-22)
  else N.withText path (\p -> N.withBytes s (cReplace p mode))
